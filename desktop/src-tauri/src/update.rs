// Update check
// ------------
// Once a day at start (and whenever the user asks) Plotwise downloads latest.json from the
// newest GitHub release. If that lists a newer version, a native dialog offers
//   Install now / Later / Skip this version.
// "Install now" downloads the installer, checks its signature against the public key in
// tauri.conf.json (plugins.updater.pubkey), stops R, installs and restarts Plotwise.
// If the automatic route is not possible (no latest.json, Linux .deb/.rpm installs, network
// filters) we fall back to the GitHub release page: the dialog then offers to open it.
// Nothing about the user or their data is sent: these are plain downloads of public files.

use crate::{log, os_open, parse_version, stop_r};
use serde::{Deserialize, Serialize};
use std::fs;
use std::path::PathBuf;
use std::sync::atomic::{AtomicBool, Ordering};
use std::thread;
use tauri::{AppHandle, Manager};
use tauri_plugin_dialog::{DialogExt, MessageDialogButtons, MessageDialogKind, MessageDialogResult};
use tauri_plugin_updater::UpdaterExt;

const RELEASE_PAGE: &str = "https://github.com/mbsai/plotwise/releases/latest";
const RELEASE_API: &str = "https://api.github.com/repos/mbsai/plotwise/releases/latest";
const CHECK_EVERY_SECS: i64 = 86_400;

static RUNNING: AtomicBool = AtomicBool::new(false);

#[derive(Default, Serialize, Deserialize)]
struct CheckState {
    last_check: i64,
    skipped: Option<String>,
}

fn state_file(app: &AppHandle) -> PathBuf {
    app.path().app_data_dir().unwrap_or_default().join("update-check.json")
}

fn load(app: &AppHandle) -> CheckState {
    fs::read_to_string(state_file(app)).ok().and_then(|s| serde_json::from_str(&s).ok()).unwrap_or_default()
}

fn save(app: &AppHandle, st: &CheckState) {
    let f = state_file(app);
    if let Some(d) = f.parent() {
        let _ = fs::create_dir_all(d);
    }
    let _ = fs::write(f, serde_json::to_string(st).unwrap_or_default());
}

/// Start a check in the background. `manual` = the user asked: always check, and say so
/// when there is nothing new or the check fails.
pub fn check(app: AppHandle, manual: bool) {
    if !manual && std::env::var_os("PLOTWISE_NO_UPDATE_CHECK").is_some() {
        return;
    }
    if RUNNING.swap(true, Ordering::SeqCst) {
        return; // one check at a time
    }
    thread::spawn(move || {
        run(&app, manual);
        RUNNING.store(false, Ordering::SeqCst);
    });
}

fn run(app: &AppHandle, manual: bool) {
    let mut st = load(app);
    let now = chrono::Utc::now().timestamp();
    if !manual && now - st.last_check < CHECK_EVERY_SECS {
        return;
    }
    st.last_check = now;
    save(app, &st);
    let current = app.package_info().version.to_string();
    log("INFO", &format!("update check (current {current}, manual {manual})"));

    let stopper = app.clone();
    let found = app
        .updater_builder()
        .on_before_exit(move || stop_r(&stopper)) // Windows: the installer starts and Plotwise exits
        .build()
        .map_err(|e| e.to_string())
        .and_then(|u| tauri::async_runtime::block_on(u.check()).map_err(|e| e.to_string()));

    match found {
        Ok(Some(update)) => {
            log("INFO", &format!("update available: {}", update.version));
            if !manual && st.skipped.as_deref() == Some(update.version.as_str()) {
                return;
            }
            let notes = update.body.clone().unwrap_or_default();
            match ask_install(app, &update.version, &current, &notes) {
                Choice::Install => install(app, update),
                Choice::Skip => {
                    st.skipped = Some(update.version.clone());
                    save(app, &st);
                }
                Choice::Later => {}
            }
        }
        Ok(None) => {
            log("INFO", "no update");
            if manual {
                info(app, "Plotwise is up to date", &format!("You have the latest version ({current})."));
            }
        }
        Err(e) => {
            log("WARN", &format!("automatic update check failed: {e}"));
            fallback(app, &current, manual, &mut st);
        }
    }
}

enum Choice {
    Install,
    Later,
    Skip,
}

fn ask_install(app: &AppHandle, version: &str, current: &str, notes: &str) -> Choice {
    let mut notes: String = notes.trim().chars().take(700).collect();
    if !notes.is_empty() {
        notes = format!("What's new:\n{notes}\n\n");
    }
    let msg = format!(
        "Plotwise {version} is available (you have {current}).\n\n{notes}\
         \"Install now\" downloads the update, closes Plotwise, installs it and opens Plotwise again. \
         Save or export any work you need first. Your settings and installed R packages are kept."
    );
    let res = app
        .dialog()
        .message(msg)
        .title("Update available")
        .kind(MessageDialogKind::Info)
        .buttons(MessageDialogButtons::YesNoCancelCustom("Install now".into(), "Later".into(), "Skip this version".into()))
        .blocking_show_with_result();
    match res {
        MessageDialogResult::Yes | MessageDialogResult::Ok => Choice::Install,
        MessageDialogResult::Custom(s) if s == "Install now" => Choice::Install,
        MessageDialogResult::Custom(s) if s == "Skip this version" => Choice::Skip,
        MessageDialogResult::Cancel => Choice::Later, // closing the dialog = later
        MessageDialogResult::No => Choice::Later,
        MessageDialogResult::Custom(_) => Choice::Later,
    }
}

fn install(app: &AppHandle, update: tauri_plugin_updater::Update) {
    log("INFO", &format!("downloading update {}", update.version));
    let bytes = match tauri::async_runtime::block_on(update.download(|_, _| {}, || {})) {
        Ok(b) => b,
        Err(e) => return install_failed(app, &e.to_string()),
    };
    log("INFO", "installing update");
    stop_r(app);
    if let Err(e) = update.install(bytes) {
        return install_failed(app, &e.to_string());
    }
    // macOS and Linux (AppImage) replace the app in place; Windows has already exited.
    log("INFO", "update installed, restarting");
    app.restart();
}

fn install_failed(app: &AppHandle, err: &str) {
    log("ERROR", &format!("update failed: {err}"));
    let open = app
        .dialog()
        .message(format!(
            "The update could not be installed automatically ({err}).\n\nYou can download the new version from the Plotwise release page and install it over this one."
        ))
        .title("Update not installed")
        .kind(MessageDialogKind::Warning)
        .buttons(MessageDialogButtons::OkCancelCustom("Open download page".into(), "Close".into()))
        .blocking_show();
    if open {
        os_open(RELEASE_PAGE);
    }
    // R was stopped before installing: start the normal flow again so the window works.
    crate::restart_flow(app);
}

/// No usable latest.json: compare with the newest GitHub release and offer the download page.
fn fallback(app: &AppHandle, current: &str, manual: bool, st: &mut CheckState) {
    let latest = crate::quiet("curl")
        .args(["-sfL", "--max-time", "20", "-H", "Accept: application/vnd.github+json", RELEASE_API])
        .stdin(std::process::Stdio::null())
        .output()
        .ok()
        .filter(|o| o.status.success())
        .and_then(|o| serde_json::from_slice::<serde_json::Value>(&o.stdout).ok())
        .and_then(|v| v.get("tag_name").and_then(|t| t.as_str()).map(|t| t.trim_start_matches('v').to_string()));
    let newer = match (&latest, parse_version(current)) {
        (Some(l), Some(c)) => parse_version(l).map(|l| l > c).unwrap_or(false),
        _ => false,
    };
    if newer {
        let v = latest.unwrap_or_default();
        if !manual && st.skipped.as_deref() == Some(v.as_str()) {
            return;
        }
        let res = app
            .dialog()
            .message(format!(
                "Plotwise {v} is available (you have {current}).\n\nDownload the installer from the release page and run it; it replaces this version and keeps your settings and installed R packages."
            ))
            .title("Update available")
            .kind(MessageDialogKind::Info)
            .buttons(MessageDialogButtons::YesNoCancelCustom("Open download page".into(), "Later".into(), "Skip this version".into()))
            .blocking_show_with_result();
        match res {
            MessageDialogResult::Yes | MessageDialogResult::Ok => os_open(RELEASE_PAGE),
            MessageDialogResult::Custom(s) if s == "Open download page" => os_open(RELEASE_PAGE),
            MessageDialogResult::Custom(s) if s == "Skip this version" => {
                st.skipped = Some(v);
                save(app, st);
            }
            _ => {}
        }
    } else if manual {
        if latest.is_some() {
            info(app, "Plotwise is up to date", &format!("You have the latest version ({current})."));
        } else {
            let open = app
                .dialog()
                .message("Plotwise could not check for updates (no internet connection, or GitHub could not be reached).\n\nYou can look for a new version on the release page.")
                .title("Could not check for updates")
                .kind(MessageDialogKind::Warning)
                .buttons(MessageDialogButtons::OkCancelCustom("Open release page".into(), "Close".into()))
                .blocking_show();
            if open {
                os_open(RELEASE_PAGE);
            }
        }
    }
}

fn info(app: &AppHandle, title: &str, msg: &str) {
    app.dialog().message(msg).title(title).kind(MessageDialogKind::Info).buttons(MessageDialogButtons::Ok).blocking_show();
}
