// Plotwise desktop shell
// ----------------------
// A small supervisor around the R/Shiny app:
//   1. find R (>= 4.5, see MIN_R) or help the user install it
//   2. run desktop/setup.R to check / install R packages into a private library
//   3. run desktop/launch.R, wait for "PLOTWISE_READY <url>", show that page
//   4. log everything (no user data) and detect crashes; offer a problem report
//   5. check for a new version once a day (see update.rs)
#![cfg_attr(not(debug_assertions), windows_subsystem = "windows")]

use serde::Serialize;
use std::collections::VecDeque;
use std::fs::{self, OpenOptions};
use std::io::{BufRead, BufReader, Write};
use std::path::{Path, PathBuf};
use std::process::{Child, Command, Stdio};
use std::sync::{Arc, Mutex, OnceLock};
use std::thread;
use std::time::{Duration, SystemTime};
use tauri::webview::DownloadEvent;
use tauri::{AppHandle, Emitter, Manager, RunEvent, Url, WebviewUrl, WebviewWindowBuilder};

mod update;

/// Address the R page links to for "Updates"; the shell intercepts it (the R page has no shell access).
const UPDATE_LINK_PATH: &str = "/__plotwise/check-for-updates";

const MIN_R: (u32, u32) = (4, 5); // keep in sync with MIN_R in desktop/r/setup.R
const CRAN: &str = "https://cloud.r-project.org";
// Recipient for problem reports. PLOTWISE_SUPPORT_EMAIL at build time overrides the default.
const SUPPORT_EMAIL: Option<&str> = match option_env!("PLOTWISE_SUPPORT_EMAIL") {
    Some(e) => Some(e),
    None => Some("mbsai.research@gmail.com"),
};

// ---------------------------------------------------------------------------------
// Logging
// ---------------------------------------------------------------------------------
static LOG_DIR: OnceLock<PathBuf> = OnceLock::new();

fn log(level: &str, msg: &str) {
    let Some(dir) = LOG_DIR.get() else { return };
    let now = chrono::Local::now();
    let file = dir.join(format!("plotwise-shell-{}.log", now.format("%Y-%m-%d")));
    if let Ok(mut f) = OpenOptions::new().create(true).append(true).open(file) {
        let _ = writeln!(f, "{} [{}] {}", now.format("%Y-%m-%dT%H:%M:%S%z"), level, msg.replace('\n', " | "));
    }
}

fn cleanup_logs(dir: &Path, keep_days: u64) {
    let cutoff = SystemTime::now() - Duration::from_secs(keep_days * 86_400);
    if let Ok(entries) = fs::read_dir(dir) {
        for e in entries.flatten() {
            let old = e.metadata().and_then(|m| m.modified()).map(|t| t < cutoff).unwrap_or(false);
            if old && e.file_name().to_string_lossy().starts_with("plotwise-") {
                let _ = fs::remove_file(e.path());
            }
        }
    }
}

// ---------------------------------------------------------------------------------
// Shared state and status messages for the setup screen
// ---------------------------------------------------------------------------------
#[derive(Clone, Serialize, Default)]
struct Status {
    stage: String,
    message: String,
    detail: Option<String>,
    progress: Option<(u32, u32)>,
    can_install: bool,
    link: Option<String>,   // where to download R by hand (shown when R is missing or the download did not work)
}

#[derive(Default)]
struct Inner {
    status: Option<Status>,
    started: bool,
    rscript: Option<PathBuf>,
    r_version: Option<String>,
    child: Option<Child>,
    generation: u64,      // increases on every (re)start so old monitors stop
    shutting_down: bool,
    stderr_tail: VecDeque<String>,
    home_url: Option<Url>, // the local setup page, to come back to after a crash
}

#[derive(Clone, Default)]
struct Shared(Arc<Mutex<Inner>>);

fn set_status(app: &AppHandle, s: Status) {
    log("INFO", &format!("status {}: {}", s.stage, s.message));
    if let Some(st) = app.try_state::<Shared>() {
        st.0.lock().unwrap().status = Some(s.clone());
    }
    let _ = app.emit("pw-status", s);
}

fn status(stage: &str, message: impl Into<String>) -> Status {
    Status { stage: stage.into(), message: message.into(), ..Default::default() }
}

/// CRAN page where the user can download R for this system by hand.
fn r_download_page() -> String {
    let os = if cfg!(target_os = "macos") { "macosx/" } else if cfg!(windows) { "windows/base/" } else { "linux/" };
    format!("{CRAN}/bin/{os}")
}

/// The automatic R download did not work: say why, and give the page to download and install R by hand.
fn fail_download(app: &AppHandle, message: &str, detail: Option<String>) {
    log("ERROR", &format!("{} {}", message, detail.clone().unwrap_or_default()));
    set_status(app, Status { detail, link: Some(r_download_page()), ..status("r_download_failed", message) });
}

fn fail(app: &AppHandle, message: &str, detail: Option<String>) {
    log("ERROR", &format!("{} {}", message, detail.clone().unwrap_or_default()));
    set_status(app, Status { detail, ..status("error", message) });
}

// ---------------------------------------------------------------------------------
// Running R
// ---------------------------------------------------------------------------------
/// Command that never flashes a console window on Windows.
fn quiet(program: impl AsRef<std::ffi::OsStr>) -> Command {
    #[allow(unused_mut)]
    let mut cmd = Command::new(program);
    #[cfg(windows)]
    {
        use std::os::windows::process::CommandExt;
        cmd.creation_flags(0x0800_0000); // CREATE_NO_WINDOW
    }
    cmd
}

fn r_command(rscript: &Path) -> Command {
    let mut cmd = quiet(rscript);
    // GUI apps on macOS start without a locale; R warns loudly without one
    if std::env::var("LANG").is_err() {
        cmd.env("LANG", "en_US.UTF-8");
    }
    if let Some(dir) = LOG_DIR.get() {
        cmd.env("PLOTWISE_LOG_DIR", dir);
    }
    if let Some(mail) = SUPPORT_EMAIL {
        cmd.env("PLOTWISE_SUPPORT_EMAIL", mail);
    }
    cmd
}

fn parse_version(s: &str) -> Option<(u32, u32, u32)> {
    let mut it = s.trim().split('.').map(|p| p.trim().parse::<u32>().ok());
    Some((it.next()??, it.next()??, it.next().flatten().unwrap_or(0)))
}

fn r_version(rscript: &Path) -> Option<(u32, u32, u32)> {
    let out = r_command(rscript)
        .args(["--vanilla", "-e", "cat(as.character(getRversion()))"])
        .stdin(Stdio::null())
        .output()
        .ok()?;
    parse_version(&String::from_utf8_lossy(&out.stdout))
}

/// Places R is usually installed, per operating system, plus PATH.
fn r_candidates() -> Vec<PathBuf> {
    let mut c: Vec<PathBuf> = Vec::new();
    let exe = if cfg!(windows) { "Rscript.exe" } else { "Rscript" };
    if cfg!(target_os = "macos") {
        c.push("/Library/Frameworks/R.framework/Resources/bin/Rscript".into());
        c.push("/opt/homebrew/bin/Rscript".into());
        c.push("/usr/local/bin/Rscript".into());
    } else if cfg!(windows) {
        let mut roots: Vec<PathBuf> = Vec::new();
        for var in ["ProgramFiles", "ProgramW6432", "LOCALAPPDATA"] {
            if let Ok(v) = std::env::var(var) {
                roots.push(PathBuf::from(&v).join("R"));
                roots.push(PathBuf::from(&v).join("Programs").join("R"));
            }
        }
        for root in roots {
            if let Ok(entries) = fs::read_dir(&root) {
                let mut dirs: Vec<PathBuf> = entries.flatten().map(|e| e.path()).collect();
                dirs.sort();
                dirs.reverse(); // newest version first
                for d in dirs {
                    c.push(d.join("bin").join(exe));
                }
            }
        }
    } else {
        c.push("/usr/bin/Rscript".into());
        c.push("/usr/local/bin/Rscript".into());
        if let Ok(entries) = fs::read_dir("/opt/R") {
            let mut dirs: Vec<PathBuf> = entries.flatten().map(|e| e.path()).collect();
            dirs.sort();
            dirs.reverse();
            for d in dirs {
                c.push(d.join("bin").join(exe));
            }
        }
    }
    if let Ok(path) = std::env::var("PATH") {
        for p in std::env::split_paths(&path) {
            c.push(p.join(exe));
        }
    }
    c.into_iter().filter(|p| p.is_file()).collect()
}

/// Newest R that meets the minimum version (or the newest found, if none do).
fn find_r() -> Option<(PathBuf, (u32, u32, u32))> {
    let mut best: Option<(PathBuf, (u32, u32, u32))> = None;
    for p in r_candidates() {
        if let Some(v) = r_version(&p) {
            log("INFO", &format!("found R {}.{}.{} at {}", v.0, v.1, v.2, p.display()));
            if best.as_ref().map(|b| v > b.1).unwrap_or(true) {
                best = Some((p, v));
            }
        }
    }
    best
}

fn app_dir(app: &AppHandle) -> PathBuf {
    app.path().resource_dir().unwrap_or_default().join("app")
}

fn lib_dir(app: &AppHandle, v: (u32, u32, u32)) -> PathBuf {
    app.path().app_data_dir().unwrap_or_default().join("R-library").join(format!("{}.{}", v.0, v.1))
}

// ---------------------------------------------------------------------------------
// Main flow
// ---------------------------------------------------------------------------------
fn run_flow(app: AppHandle) {
    set_status(&app, status("checking", "Looking for R on this computer\u{2026}"));
    let Some((rscript, v)) = find_r() else {
        need_r(&app, "Plotwise uses R, a free statistics program, for all its calculations. R was not found on this computer.");
        return;
    };
    if (v.0, v.1) < MIN_R {
        need_r(&app, &format!("R {}.{}.{} is installed, but Plotwise needs R {}.{} or newer.", v.0, v.1, v.2, MIN_R.0, MIN_R.1));
        return;
    }
    {
        let st = app.state::<Shared>();
        let mut g = st.0.lock().unwrap();
        g.rscript = Some(rscript.clone());
        g.r_version = Some(format!("{}.{}.{}", v.0, v.1, v.2));
    }
    log("INFO", &format!("using R {}.{}.{} at {}", v.0, v.1, v.2, rscript.display()));

    set_status(&app, status("checking", "Checking the R packages Plotwise needs\u{2026}"));
    let setup = app_dir(&app).join("desktop").join("setup.R");
    let lib = lib_dir(&app, v);
    let out = r_command(&rscript)
        .arg(&setup)
        .arg(format!("--lib={}", lib.display()))
        .arg("--check-only")
        .stdin(Stdio::null())
        .output();
    let out = match out {
        Ok(o) => o,
        Err(e) => return fail(&app, "Could not run R.", Some(e.to_string())),
    };
    let text = String::from_utf8_lossy(&out.stdout).to_string();
    for l in text.lines() {
        log("R-setup", l);
    }
    if let Some(err) = text.lines().find_map(|l| l.strip_prefix("PLOTWISE_ERROR ")) {
        return fail(&app, err, None);
    }
    let need = text.lines().find_map(|l| l.strip_prefix("PLOTWISE_NEED ")).unwrap_or("0");
    let mut parts = need.splitn(2, ' ');
    let n: u32 = parts.next().unwrap_or("0").trim().parse().unwrap_or(0);
    let names = parts.next().unwrap_or("").trim().replace(',', ", ");
    if !out.status.success() {
        return fail(&app, "Checking the R packages failed.", Some(String::from_utf8_lossy(&out.stderr).chars().take(800).collect()));
    }
    if n > 0 {
        set_status(&app, Status {
            detail: Some(format!(
                "{} package(s) will be downloaded from CRAN and stored only for Plotwise (your other R projects are not changed): {}.\nThis needs an internet connection and may take several minutes.",
                n, names)),
            ..status("need_packages", "Plotwise needs to install some R packages the first time it runs.")
        });
        return;
    }
    start_r(&app);
}

fn need_r(app: &AppHandle, message: &str) {
    let can_install = cfg!(target_os = "macos") || cfg!(windows);
    let detail = if can_install {
        "Plotwise can download the official R installer from CRAN (about 100 MB) and open it for you. Follow the installer, then come back here."
    } else {
        "Install R 4.5 or newer. Ubuntu/Debian: follow https://cran.r-project.org/bin/linux/ubuntu (the R in the standard Ubuntu repositories is too old), then: sudo apt install r-base\nFedora: sudo dnf install R\nThen click the button below."
    };
    set_status(app, Status { detail: Some(detail.into()), can_install, link: Some(r_download_page()), ..status("need_r", message) });
}

fn install_packages_flow(app: AppHandle) {
    let (rscript, ver) = {
        let st = app.state::<Shared>();
        let g = st.0.lock().unwrap();
        (g.rscript.clone(), g.r_version.clone())
    };
    let (Some(rscript), Some(ver)) = (rscript, ver.and_then(|v| parse_version(&v))) else {
        return run_flow(app);
    };
    let setup = app_dir(&app).join("desktop").join("setup.R");
    let mut child = match r_command(&rscript)
        .arg(&setup)
        .arg(format!("--lib={}", lib_dir(&app, ver).display()))
        .stdin(Stdio::null())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
    {
        Ok(c) => c,
        Err(e) => return fail(&app, "Could not run R.", Some(e.to_string())),
    };
    let stderr = child.stderr.take();
    let err_tail = Arc::new(Mutex::new(VecDeque::new()));
    if let Some(se) = stderr {
        let tail = err_tail.clone();
        thread::spawn(move || {
            for l in BufReader::new(se).lines().map_while(Result::ok) {
                log("R-setup-stderr", &l);
                let mut t = tail.lock().unwrap();
                t.push_back(l);
                if t.len() > 15 {
                    t.pop_front();
                }
            }
        });
    }
    let mut error: Option<String> = None;
    if let Some(so) = child.stdout.take() {
        for l in BufReader::new(so).lines().map_while(Result::ok) {
            log("R-setup", &l);
            if let Some(rest) = l.strip_prefix("PLOTWISE_PROGRESS ") {
                let p: Vec<&str> = rest.splitn(3, ' ').collect();
                if p.len() == 3 {
                    let (i, n) = (p[0].parse().unwrap_or(1), p[1].parse().unwrap_or(1));
                    set_status(&app, Status { progress: Some((i, n)), ..status("installing", format!("Installing {}\u{2026}", p[2])) });
                }
            } else if let Some(e) = l.strip_prefix("PLOTWISE_ERROR ") {
                error = Some(e.to_string());
            }
        }
    }
    let ok = child.wait().map(|s| s.success()).unwrap_or(false);
    if !ok || error.is_some() {
        let tail: Vec<String> = err_tail.lock().unwrap().iter().cloned().collect();
        return fail(&app, &error.unwrap_or_else(|| "Installing the R packages failed.".into()), Some(tail.join("\n")));
    }
    start_r(&app);
}

fn start_r(app: &AppHandle) {
    set_status(app, status("starting", "Starting Plotwise\u{2026}"));
    let st = app.state::<Shared>().inner().clone();
    let (rscript, ver) = {
        let g = st.0.lock().unwrap();
        (g.rscript.clone().unwrap(), parse_version(g.r_version.as_deref().unwrap_or("0.0.0")).unwrap())
    };
    let launch = app_dir(app).join("desktop").join("launch.R");
    let child = r_command(&rscript)
        .arg(&launch)
        .arg(format!("--app={}", app_dir(app).display()))
        .arg(format!("--lib={}", lib_dir(app, ver).display()))
        .stdin(Stdio::null())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn();
    let mut child = match child {
        Ok(c) => c,
        Err(e) => return fail(app, "Could not start R.", Some(e.to_string())),
    };
    log("INFO", &format!("R app process started (pid {})", child.id()));
    let stdout = child.stdout.take();
    let stderr = child.stderr.take();
    let generation = {
        let mut g = st.0.lock().unwrap();
        g.generation += 1;
        g.shutting_down = false;
        g.stderr_tail.clear();
        g.child = Some(child);
        g.generation
    };

    if let Some(se) = stderr {
        let st2 = st.clone();
        thread::spawn(move || {
            for l in BufReader::new(se).lines().map_while(Result::ok) {
                log("R-stderr", &l);
                let mut g = st2.0.lock().unwrap();
                g.stderr_tail.push_back(l);
                if g.stderr_tail.len() > 20 {
                    g.stderr_tail.pop_front();
                }
            }
        });
    }
    if let Some(so) = stdout {
        let app2 = app.clone();
        thread::spawn(move || {
            for l in BufReader::new(so).lines().map_while(Result::ok) {
                log("R-stdout", &l);
                if let Some(url) = l.strip_prefix("PLOTWISE_READY ") {
                    match Url::parse(url.trim()) {
                        Ok(u) => {
                            if let Some(w) = app2.get_webview_window("main") {
                                log("INFO", &format!("opening {}", u));
                                let _ = w.navigate(u);
                            }
                        }
                        Err(e) => log("ERROR", &format!("bad ready url {url}: {e}")),
                    }
                }
            }
        });
    }
    // Crash monitor: if R exits while we are not shutting down, report it.
    let app3 = app.clone();
    thread::spawn(move || loop {
        thread::sleep(Duration::from_millis(500));
        let mut g = st.0.lock().unwrap();
        if g.generation != generation || g.shutting_down {
            return;
        }
        let exited = match g.child.as_mut().map(|c| c.try_wait()) {
            Some(Ok(Some(s))) => Some(s),
            Some(Ok(None)) => None,
            _ => return,
        };
        if let Some(code) = exited {
            let tail: Vec<String> = g.stderr_tail.iter().cloned().collect();
            g.child = None;
            let home = g.home_url.clone();
            drop(g);
            log("CRASH", &format!("R process exited unexpectedly ({code}); last output: {}", tail.join(" | ")));
            if let (Some(w), Some(h)) = (app3.get_webview_window("main"), home) {
                let _ = w.navigate(h);
            }
            set_status(&app3, Status {
                detail: Some(tail.iter().rev().take(6).rev().cloned().collect::<Vec<_>>().join("\n")),
                ..status("crashed", "The R engine behind Plotwise stopped. Your last unsaved work may be lost.")
            });
            return;
        }
    });
}

/// Back to the setup screen and through the normal start (after R was stopped for an update
/// that then failed).
fn restart_flow(app: &AppHandle) {
    let home = app.try_state::<Shared>().and_then(|st| st.0.lock().unwrap().home_url.clone());
    if let (Some(w), Some(h)) = (app.get_webview_window("main"), home) {
        let _ = w.navigate(h);
    }
    let app = app.clone();
    thread::spawn(move || run_flow(app));
}

fn stop_r(app: &AppHandle) {
    if let Some(st) = app.try_state::<Shared>() {
        let mut g = st.0.lock().unwrap();
        g.shutting_down = true;
        if let Some(mut c) = g.child.take() {
            log("INFO", &format!("stopping R process (pid {})", c.id()));
            let _ = c.kill();
            let _ = c.wait();
        }
    }
}

// ---------------------------------------------------------------------------------
// Opening files, folders and email
// ---------------------------------------------------------------------------------
fn os_open(target: &str) {
    let r = if cfg!(target_os = "macos") {
        quiet("open").arg(target).spawn()
    } else if cfg!(windows) {
        quiet("rundll32").args(["url.dll,FileProtocolHandler", target]).spawn()
    } else {
        quiet("xdg-open").arg(target).spawn()
    };
    if let Err(e) = r {
        log("ERROR", &format!("could not open {target}: {e}"));
    }
}

fn reveal(path: &Path) {
    if cfg!(target_os = "macos") {
        let _ = quiet("open").arg("-R").arg(path).spawn();
    } else if cfg!(windows) {
        let _ = quiet("explorer").arg(format!("/select,{}", path.display())).spawn();
    } else if let Some(dir) = path.parent() {
        os_open(&dir.display().to_string());
    }
}

fn percent_encode(s: &str) -> String {
    let mut out = String::new();
    for b in s.bytes() {
        if b.is_ascii_alphanumeric() || b"-_.~".contains(&b) {
            out.push(b as char);
        } else {
            out.push_str(&format!("%{:02X}", b));
        }
    }
    out
}

fn unique_path(dir: &Path, name: &str) -> PathBuf {
    let p = dir.join(name);
    if !p.exists() {
        return p;
    }
    let (stem, ext) = match name.rsplit_once('.') {
        Some((s, e)) => (s.to_string(), format!(".{e}")),
        None => (name.to_string(), String::new()),
    };
    (1..1000).map(|i| dir.join(format!("{stem} ({i}){ext}"))).find(|p| !p.exists()).unwrap_or(p)
}

// ---------------------------------------------------------------------------------
// Commands called from the setup screen
// ---------------------------------------------------------------------------------
#[tauri::command]
fn get_status(state: tauri::State<Shared>) -> Option<Status> {
    state.0.lock().unwrap().status.clone()
}

#[tauri::command]
fn start(app: AppHandle, state: tauri::State<Shared>) {
    let mut g = state.0.lock().unwrap();
    if g.started {
        return;
    }
    g.started = true;
    drop(g);
    thread::spawn(move || run_flow(app));
}

#[tauri::command]
fn retry(app: AppHandle) {
    stop_r(&app);
    thread::spawn(move || run_flow(app));
}

#[tauri::command]
fn install_packages(app: AppHandle) {
    thread::spawn(move || install_packages_flow(app));
}

/// The installer file name in a CRAN download page. Handles plain links
/// (`href="sonoma-arm64/base/R-4.6.2-arm64.pkg"`) and the Windows page, which is a redirect:
/// `<META HTTP-EQUIV="Refresh" CONTENT="0; URL=R-4.6.2-win.exe">` (the quoted text there is
/// `0; URL=R-4.6.2-win.exe`, not a file name). Absolute links (older releases in the archive) are skipped.
fn find_installer(page: &str, suffix: &str) -> Option<String> {
    // only quoted values are candidates (link targets, the redirect's CONTENT), never plain page text: the macOS page also
    // names the file in instructions such as `pkgutil --check-signature R-4.6.2-arm64.pkg`, which is not a download link
    page.split(['"', '\''])
        .map(|t| t.rsplit("URL=").next().unwrap_or(t).trim())            // CONTENT="0; URL=R-4.6.2-win.exe" -> R-4.6.2-win.exe
        .filter(|t| t.ends_with(suffix) && !t.starts_with("http") && !t.contains(char::is_whitespace) && t.rsplit('/').next().map_or(false, |f| f.starts_with("R-")))
        .next()
        .map(|t| t.to_string())
}

#[cfg(test)]
mod tests {
    use super::find_installer;

    #[test]
    fn windows_redirect_page() {
        let page = "<!DOCTYPE html>\n<html lang=en>\n<head>\n<META HTTP-EQUIV=\"Refresh\" CONTENT=\"0; URL=R-4.6.2-win.exe\">\n<title>R-release for Windows</title>";
        assert_eq!(find_installer(page, "-win.exe").as_deref(), Some("R-4.6.2-win.exe"));
    }

    #[test]
    fn macos_index_page() {
        let page = r#"<br><tt>pkgutil --check-signature R-4.6.2-arm64.pkg</tt><br><tt>openssl sha1 R-4.6.2-arm64.pkg</tt><br>
<a href="sonoma-arm64/base/R-4.6.2-arm64.pkg">R-4.6.2-arm64.pkg</a> <a href="big-sur-x86_64/base/R-4.6.2-x86_64.pkg">x</a> <a href="base/R-4.2.3.pkg">old</a> <a href="https://cran-archive.r-project.org/bin/macosx/base/R-3.6.3.nn.pkg">o</a>"#;
        assert_eq!(find_installer(page, "-arm64.pkg").as_deref(), Some("sonoma-arm64/base/R-4.6.2-arm64.pkg"));
        assert_eq!(find_installer(page, "-x86_64.pkg").as_deref(), Some("big-sur-x86_64/base/R-4.6.2-x86_64.pkg"));
    }

    #[test]
    fn download_page_is_a_cran_address() {
        let u = super::r_download_page();
        assert!(u.starts_with("https://cloud.r-project.org/bin/") && u.ends_with('/'), "{u}");
    }

    #[test]
    fn nothing_found() {
        assert_eq!(find_installer("<html>maintenance</html>", "-win.exe"), None);
    }
}

#[tauri::command]
fn install_r(app: AppHandle) {
    thread::spawn(move || {
        set_status(&app, status("downloading_r", "Finding the current R installer on CRAN\u{2026}"));
        let (index, pattern, base) = if cfg!(target_os = "macos") {
            let arch = if std::env::consts::ARCH == "aarch64" { "-arm64.pkg" } else { "-x86_64.pkg" };
            (format!("{CRAN}/bin/macosx/"), arch, format!("{CRAN}/bin/macosx/"))
        } else {
            (format!("{CRAN}/bin/windows/base/release.html"), "-win.exe", format!("{CRAN}/bin/windows/base/"))
        };
        let page = quiet("curl").args(["-sL", &index]).output();
        let page = match page {
            Ok(o) if o.status.success() => String::from_utf8_lossy(&o.stdout).to_string(),
            _ => return fail_download(&app, "Could not reach CRAN to download R. Check your internet connection.", None),
        };
        let file = find_installer(&page, pattern);
        let Some(file) = file else {
            return fail_download(&app, "Could not find the R installer on CRAN.", Some(index));
        };
        let url = format!("{base}{file}");
        let name = file.rsplit('/').next().unwrap_or("R-installer").to_string();
        let dest = std::env::temp_dir().join(&name);
        log("INFO", &format!("downloading {url}"));
        set_status(&app, Status {
            detail: Some(format!("{name} from {CRAN} (about 100 MB)")),
            ..status("downloading_r", "Downloading the R installer\u{2026}")
        });
        let ok = quiet("curl")
            .args(["-fL", "-o"])
            .arg(&dest)
            .arg(&url)
            .stdin(Stdio::null())
            .status()
            .map(|s| s.success())
            .unwrap_or(false);
        // a CRAN installer is about 100 MB; anything tiny is an error page, not R
        let size = fs::metadata(&dest).map(|m| m.len()).unwrap_or(0);
        if !ok || size < 10_000_000 {
            let _ = fs::remove_file(&dest);
            return fail_download(&app, "Downloading R failed. Check your internet connection and try again.", Some(url));
        }
        log("INFO", &format!("opening installer {}", dest.display()));
        os_open(&dest.display().to_string());
        set_status(&app, Status {
            detail: Some("Follow the R installer (your computer may ask for your password). When it says the installation was successful, click the button below. If no installer opened, download R from the page below and run it yourself.".into()),
            link: Some(r_download_page()),
            ..status("waiting_r", "The R installer is open.")
        });
    });
}

/// Opens the CRAN download page for this system in the browser (a fixed address, never one from the page).
#[tauri::command]
fn open_r_page() {
    os_open(&r_download_page());
}

#[tauri::command]
fn open_logs() {
    if let Some(d) = LOG_DIR.get() {
        os_open(&d.display().to_string());
    }
}

/// Shell-side problem report (works even when R has crashed): system info and
/// the last 7 days of shell + R logs, written to the Desktop, then email opens.
#[tauri::command]
fn make_report(app: AppHandle, state: tauri::State<Shared>) -> Result<String, String> {
    let dir = LOG_DIR.get().ok_or("no log folder")?;
    let out_dir = app.path().desktop_dir().or_else(|_| app.path().home_dir()).map_err(|e| e.to_string())?;
    let now = chrono::Local::now();
    let out = out_dir.join(format!("plotwise-problem-report-{}.txt", now.format("%Y%m%d-%H%M%S")));
    let r_version = state.0.lock().unwrap().r_version.clone().unwrap_or_else(|| "not found".into());
    let mut body = format!(
        "PLOTWISE PROBLEM REPORT\nCreated: {}\nApp version: {}\nOS: {} {}\nR: {}\n\nLOGS (no data values or file names are recorded)\n",
        now.format("%Y-%m-%d %H:%M:%S %Z"),
        app.package_info().version,
        std::env::consts::OS,
        std::env::consts::ARCH,
        r_version
    );
    let cutoff = SystemTime::now() - Duration::from_secs(7 * 86_400);
    let mut files: Vec<(SystemTime, PathBuf)> = fs::read_dir(dir)
        .map_err(|e| e.to_string())?
        .flatten()
        .filter_map(|e| {
            let t = e.metadata().ok()?.modified().ok()?;
            (e.file_name().to_string_lossy().starts_with("plotwise-") && t >= cutoff).then(|| (t, e.path()))
        })
        .collect();
    files.sort();
    for (_, f) in files {
        let txt = fs::read_to_string(&f).unwrap_or_default();
        let lines: Vec<&str> = txt.lines().collect();
        let start = lines.len().saturating_sub(1500);
        body.push_str(&format!("----- {} -----\n{}\n", f.file_name().unwrap_or_default().to_string_lossy(), lines[start..].join("\n")));
    }
    fs::write(&out, body).map_err(|e| e.to_string())?;
    log("INFO", &format!("report created {}", out.display()));
    let subject = format!("Plotwise problem report ({}, {})", app.package_info().version, std::env::consts::OS);
    let mail_body = format!(
        "Hello,\n\nPlotwise had a problem. Please find the report attached.\n\nIMPORTANT: attach this file before sending:\n{}\n",
        out.display()
    );
    reveal(&out);
    os_open(&format!("mailto:{}?subject={}&body={}", SUPPORT_EMAIL.unwrap_or(""), percent_encode(&subject), percent_encode(&mail_body)));
    Ok(out.display().to_string())
}

// ---------------------------------------------------------------------------------
// macOS menu: Cmd+Z / Shift+Cmd+Z reach the menu before the page, so Undo/Redo are our own
// items that call the page's pwShortcut() (which undoes typing in a text field, or the last
// data change otherwise). Cut/copy/paste/select-all keep their standard behaviour.
#[cfg(target_os = "macos")]
fn install_macos_menu(app: &mut tauri::App) -> tauri::Result<()> {
    use tauri::menu::{MenuBuilder, MenuItemBuilder, SubmenuBuilder};
    let undo = MenuItemBuilder::with_id("pw-undo", "Undo").accelerator("CmdOrCtrl+Z").build(app)?;
    let redo = MenuItemBuilder::with_id("pw-redo", "Redo").accelerator("CmdOrCtrl+Shift+Z").build(app)?;
    let updates = MenuItemBuilder::with_id("pw-updates", "Check for Updates\u{2026}").build(app)?;
    let app_menu = SubmenuBuilder::new(app, "Plotwise")
        .about(None).item(&updates).separator().hide().hide_others().show_all().separator().quit().build()?;
    let edit = SubmenuBuilder::new(app, "Edit")
        .item(&undo).item(&redo).separator().cut().copy().paste().select_all().build()?;
    let window = SubmenuBuilder::new(app, "Window").minimize().fullscreen().close_window().build()?;
    let menu = MenuBuilder::new(app).items(&[&app_menu, &edit, &window]).build()?;
    app.set_menu(menu)?;
    app.on_menu_event(|app, event| {
        let action = match event.id().as_ref() {
            "pw-undo" => "undo",
            "pw-redo" => "redo",
            "pw-updates" => return update::check(app.clone(), true),
            _ => return,
        };
        if let Some(w) = app.get_webview_window("main") {
            let _ = w.eval(&format!("window.pwShortcut && window.pwShortcut('{action}')"));
        }
    });
    Ok(())
}

fn main() {
    tauri::Builder::default()
        .plugin(tauri_plugin_updater::Builder::new().build())
        .plugin(tauri_plugin_dialog::init())
        .manage(Shared::default())
        .invoke_handler(tauri::generate_handler![get_status, start, retry, install_packages, install_r, open_r_page, open_logs, make_report])
        .setup(|app| {
            let log_dir = app.path().app_log_dir().unwrap_or_else(|_| std::env::temp_dir().join("plotwise-logs"));
            let _ = fs::create_dir_all(&log_dir);
            cleanup_logs(&log_dir, 30);
            let _ = LOG_DIR.set(log_dir);
            std::panic::set_hook(Box::new(|info| log("PANIC", &info.to_string())));
            log("INFO", &format!(
                "shell start: Plotwise {} on {} {}",
                app.package_info().version,
                std::env::consts::OS,
                std::env::consts::ARCH
            ));

            let handle = app.handle().clone();
            let nav_handle = app.handle().clone();
            let window = WebviewWindowBuilder::new(app, "main", WebviewUrl::App("index.html".into()))
                .title("Plotwise")
                .inner_size(1360.0, 880.0)
                .min_inner_size(900.0, 600.0)
                .on_navigation(move |url| {
                    // the "Updates" link in the R page: check now instead of navigating
                    if url.host_str() == Some("127.0.0.1") && url.path() == UPDATE_LINK_PATH {
                        update::check(nav_handle.clone(), true);
                        return false;
                    }
                    true
                })
                .on_download(move |_webview, event| {
                    match event {
                        // Save exports (graphs, Excel) straight to the Downloads folder
                        DownloadEvent::Requested { url, destination } => {
                            let name = destination
                                .file_name()
                                .map(|n| n.to_string_lossy().to_string())
                                .filter(|n| !n.is_empty())
                                .unwrap_or_else(|| "plotwise-download".into());
                            let dir = handle.path().download_dir().unwrap_or_else(|_| std::env::temp_dir());
                            *destination = unique_path(&dir, &name);
                            log("INFO", &format!("download {} -> {}", url.path(), destination.display()));
                        }
                        DownloadEvent::Finished { path, success, .. } => {
                            log(if success { "INFO" } else { "ERROR" }, &format!("download finished success={success} {:?}", path));
                            if let (true, Some(p)) = (success, path) {
                                reveal(&p);
                            }
                        }
                        _ => {}
                    }
                    true
                })
                .build()?;
            if let Ok(u) = window.url() {
                app.state::<Shared>().0.lock().unwrap().home_url = Some(u);
            }
            #[cfg(target_os = "macos")]
            install_macos_menu(app)?;
            // daily automatic check, a little after start so it does not compete with R starting
            let upd = app.handle().clone();
            thread::spawn(move || {
                thread::sleep(Duration::from_secs(20));
                update::check(upd, false);
            });
            Ok(())
        })
        .build(tauri::generate_context!())
        .expect("error while building Plotwise")
        .run(|app, event| {
            if let RunEvent::Exit = event {
                log("INFO", "shell exit");
                stop_r(app);
            }
        });
}
