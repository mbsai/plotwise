# Desktop app plan

Goal: a normal installable app for Windows, macOS and Linux. On first run it finds R or
installs it, installs the R packages Plotwise needs, and then opens the app in its own
window.

## Architecture

```
┌──────────────── Desktop shell (Rust + Tauri 2) ────────────────┐
│ 1. Find R (see below). If missing, offer to install it.          │
│ 2. Run  Rscript desktop/r/setup.R --lib=<app data>/R-library/4.x │
│    and show its PLOTWISE_PROGRESS lines as a progress bar.       │
│ 3. Run  Rscript desktop/r/launch.R --app=<bundled app> --lib=... │
│    wait for "PLOTWISE_READY http://127.0.0.1:<port>"             │
│ 4. Show that address in the app window (system webview).         │
│ 5. On window close, stop the R process.                          │
└──────────────────────────────────────────────────────────────────┘
```

The R side is already written and tested:

- `desktop/r/setup.R` checks for R ≥ 4.5. It looks for each required package, in a
  sufficient version, in both the user's normal library and a private Plotwise library.
  Only the missing packages are installed, into the private library, so the user's own R
  projects are never changed. It downloads binary packages: CRAN binaries on Windows and
  macOS, Posit Package Manager binaries on Linux. It prints progress lines that the shell
  can display.
- `desktop/r/launch.R` starts the app on a free port, bound to 127.0.0.1 only so it is
  never reachable from the network, and prints the ready line.

The private library is kept per R minor version
(`<app data>/Plotwise/R-library/4.5`), because packages built for one R version are not
safe to use with another.

## Which R versions

Plotwise supports the **current and the previous R release**: R 4.6 and 4.5 as of November 2026.
These are the versions for which CRAN builds ready-made Windows and macOS packages. The
`r-compat` workflow tests them on every change and once a week:

| R | Result (Nov 2026) |
|---|---|
| 4.6 (release) | passes on Windows, macOS and Linux |
| 4.5 (previous release) | passes on Windows, macOS and Linux |
| 4.4, 4.3, 4.2 | fail: `car` and `rstatix` need `lme4` and `pbkrtest`, which need the current `Matrix`, which needs R ≥ 4.4 (4.4 fails further down the same chain) |
| 4.7 (development) | packages not yet built for it |

**When an older R is found**, Plotwise does not use it. It says "R 4.x is installed, but
Plotwise needs R 4.5 or newer" and, on Windows and macOS, offers to download the current
installer from CRAN.
- On Windows, the new version is installed next to the old one, and Plotwise uses the newest.
- On macOS, the CRAN installer replaces the active R version.
- Other R projects keep their own packages.

**When R is upgraded later** (for example 4.5 → 4.6), Plotwise notices the new version and
installs packages once more into a new private folder (`R-library/4.6`), because packages
built for one R version must not be used with another. Plotwise asks before doing so.

**When R 4.7 is released** (expected in spring 2027), nothing needs to change in Plotwise as
long as the weekly check passes. If a future package needs a newer R, raise `MIN_R` in
`desktop/r/setup.R` and `desktop/src-tauri/src/main.rs` together.

## Finding R

| OS | Where to look |
|---|---|
| All | `Rscript` on `PATH`, then `Rscript --version` to check the version |
| Windows | Registry `HKLM\SOFTWARE\R-core\R` and `HKCU\SOFTWARE\R-core\R` (`InstallPath`); `C:\Program Files\R\R-*\bin\Rscript.exe` |
| macOS | `/Library/Frameworks/R.framework/Resources/bin/Rscript` (CRAN installer); `/opt/homebrew/bin/Rscript` and `/usr/local/bin/Rscript` (Homebrew) |
| Linux | `/usr/bin/Rscript`, `/usr/local/bin/Rscript`, `/opt/R/*/bin/Rscript` (Posit builds) |

If several versions are found, use the newest one that is ≥ 4.5. Let advanced users
choose a different one in Settings.

## Installing R when it is missing

| OS | Method | Admin password? |
|---|---|---|
| Windows | Download the current `R-x.y.z-win.exe` from CRAN and run it silently (Inno Setup flags `/VERYSILENT /NORESTART`). Per-user installation without admin rights still needs to be confirmed on a test machine. | Possibly not |
| macOS | Download the `.pkg` for the right chip (arm64 or x86_64) from CRAN and open it with the macOS Installer | Yes, macOS always asks |
| Linux | Download Posit's prebuilt R for the distribution (`.deb` / `.rpm`, installs to `/opt/R/x.y.z`) and install it via `pkexec`. If the distribution isn't recognised, show manual instructions. | Yes |

Always show the user what will be downloaded (file name, source, size) and ask before
starting. The first run needs internet access and takes a few minutes: R is about
90–100 MB and the packages about 150–250 MB.

Future option: an offline "full" installer that bundles a private copy of R and the
packages (as jamovi does). It is larger, about 250–400 MB, but needs no internet and no
admin rights.

## Rust / Tauri compatibility

| | Windows | macOS | Linux |
|---|---|---|---|
| Minimum version | Windows 10 (version 1803+) and 11 | macOS 10.15 Catalina+ | Distributions with WebKitGTK 4.1: Ubuntu 22.04+, Debian 12+, Fedora 36+ and similar |
| Web engine used | Microsoft Edge WebView2 (built into Windows 11; the installer adds it on Windows 10) | WKWebView (Safari engine, built in) | WebKitGTK |
| Installer formats | `.msi`, `.exe` (NSIS) | `.app` inside `.dmg` | `.deb`, `.rpm`, `.AppImage` |
| CPU | x64, ARM64 | Apple Silicon and Intel (universal build) | x64, ARM64 |
| Without code signing | SmartScreen warning ("unknown publisher") | Gatekeeper blocks the app unless it is signed and notarised (Apple Developer account, US$99/year) | No signing needed |

Things to be aware of:

- **Each OS's installer must be built on that OS.** Use a GitHub Actions matrix with
  Windows, macOS and Ubuntu runners; Tauri provides a ready-made action for this.
- **File downloads.** Shiny's download buttons (graph export, Excel) work in a browser,
  but webviews do not always save files by default. The shell needs a download handler, or
  Plotwise can save through a native "Save as" dialog. Test this first.
- **Look and feel.** The interface is drawn by each OS's own web engine, so small visual
  differences are possible. The Bootstrap-based UI works in all three.
- **Size.** The Tauri shell is about 5–15 MB, compared with 100+ MB for an Electron shell.
  R and its packages make up most of the total.

Tauri is a good fit here because the app's own logic stays in R. The Rust part is a small
supervisor that finds or installs R, runs the scripts and shows the window.

## Building (macOS, current status)

```bash
cd desktop
npm install          # once: installs the Tauri command-line tool
npm run build        # builds Plotwise.app and the .dmg installer
```

`npm run build` runs `scripts/run-tauri.mjs`. On macOS this script deletes the `._` metadata
files that external (exFAT) drives create, because they break Tauri's build. It also keeps
Cargo's build folder on the internal disk, in `~/Library/Caches/plotwise-cargo-target`, and
the finished app is written there under `release/bundle/`. To build elsewhere, set
`CARGO_TARGET_DIR`. Optionally set `PLOTWISE_SUPPORT_EMAIL=you@example.org` when building, so
problem reports are addressed to you.

What the shell does now (`desktop/src-tauri/src/main.rs`):

- It finds R (CRAN framework, Homebrew, PATH; on Windows Program Files and per-user folders;
  on Linux /usr/bin and /opt/R) and uses the newest version that is at least 4.5.
- If R is missing it offers to download the official installer from CRAN (macOS `.pkg` for
  the right chip, Windows `.exe`) and open it. On Linux it shows install instructions.
- It checks the packages, asks before installing any (with a progress bar), and installs them
  into a private library.
- It starts the R app and shows it in the window.
- It saves exported files to Downloads and shows them in Finder or Explorer.
- It writes a shell log (`plotwise-shell-DATE.log`) next to the R log in the OS log folder
  (macOS: `~/Library/Logs/org.plotwise.desktop`) and sets `PLOTWISE_LOG_DIR` for R.
- It detects R crashes and offers Restart, Create problem report and Open log folder.
- When the window closes, it stops R.

Tested on macOS (Apple Silicon):

- build
- startup flow
- connection to the R session
- crash detection
- clean shutdown

Not yet tested:

- clicking inside the window (export to Downloads, the Restart button, report creation)
- first run on a Mac without R or packages
- Windows and Linux builds

## Windows and Linux builds

Tauri builds each installer on its own operating system, so Windows and Linux installers
are built by GitHub Actions (`.github/workflows/build.yml`, which since 17 Dec 2026 runs only when started by hand from the Actions tab; the releases so far were built locally, see docs/HANDOFF.md). Before that, every push to `main` and every
pull request runs two jobs on Windows, Linux (Ubuntu 22.04) and macOS:

- **R setup + tests.** Starts from a bare R installation and runs `desktop/r/setup.R` into an
  empty private library, which is exactly what a tester's computer does on first launch.
  It then runs all the unit tests and checks that `launch.R` starts and serves the app.
- **Installers.** Builds the following and attaches them to the run as downloadable
  artifacts:
  - Windows: `.msi` and a per-user `.exe` installer, which needs no admin rights
  - Linux: `.deb`, `.rpm` and `.AppImage`
  - macOS: a universal `.dmg` for Apple Silicon and Intel

Pushing a tag such as `v0.1.0` also creates a draft GitHub release with all the installers.

Platform notes:

- **Windows:**
  - Helper programs run without flashing console windows.
  - R is found in Program Files or the per-user `AppData\Local\Programs\R`.
  - If R is missing, the official CRAN installer is downloaded and opened.
  - Packages are always installed as ready-built binaries, so Rtools is not needed.
  - The WebView2 runtime, needed to draw the window, is fetched automatically if it is
    missing; it is built into Windows 11.
- **Linux:**
  - R must be installed by the user. The app explains how, and points to CRAN's repository,
    because the R in Ubuntu's standard repositories is older than the 4.5 Plotwise needs.
  - Packages come as binaries from Posit Package Manager. Most desktop systems already have
    the libraries these need, such as fontconfig and freetype.
- The Windows-only Rust code is type-checked on macOS with
  `cargo check --target x86_64-pc-windows-msvc`. Linux has no platform-only Rust code.

## Next steps

1. Install the Rust toolchain and the Tauri CLI on the development machine.
2. Create the `desktop/` Tauri project: a setup screen (progress bar) and the app window.
3. Implement R detection and the R-installer step for macOS first, then Windows and Linux.
4. Fix file downloads inside the webview.
5. Set up a GitHub Actions build matrix to produce the installers.
6. Add code signing for macOS and Windows before public release.
