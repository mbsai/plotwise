// Runs the Tauri CLI after preparing the build environment.
//
// macOS + external/exFAT drives: macOS writes "._name" AppleDouble files next to every
// file. Tauri's build scripts read every file in some folders (capabilities, permissions)
// and fail on these binary files, and they would also be copied into the app bundle.
// So on macOS we (1) delete them from the project folders we build from, and
// (2) keep Cargo's build folder on the internal disk unless CARGO_TARGET_DIR is set.
// On Windows and Linux this script just runs the Tauri CLI.
import { spawnSync } from "node:child_process";
import { readdirSync, rmSync, statSync } from "node:fs";
import { homedir } from "node:os";
import { join, resolve, dirname } from "node:path";
import { fileURLToPath } from "node:url";

const here = dirname(fileURLToPath(import.meta.url));
const desktop = resolve(here, "..");
const project = resolve(desktop, "..");

function removeAppleDouble(dir) {
  let removed = 0;
  let entries;
  try { entries = readdirSync(dir); } catch { return 0; }
  for (const name of entries) {
    const p = join(dir, name);
    if (name.startsWith("._")) { rmSync(p, { force: true }); removed++; continue; }
    if (name === "node_modules" || name === "target" || name === ".git") continue;
    try { if (statSync(p).isDirectory()) removed += removeAppleDouble(p); } catch { /* vanished */ }
  }
  return removed;
}

const env = { ...process.env };
if (process.platform === "darwin") {
  const n = ["desktop", "R", "inst"].reduce((s, d) => s + removeAppleDouble(join(project, d)), 0);
  if (n) console.log(`[plotwise] removed ${n} macOS "._" metadata files`);
  if (!env.CARGO_TARGET_DIR) env.CARGO_TARGET_DIR = join(homedir(), "Library", "Caches", "plotwise-cargo-target");
  console.log(`[plotwise] Cargo build folder: ${env.CARGO_TARGET_DIR}`);
}
const cargoBin = join(homedir(), ".cargo", "bin");
env.PATH = [cargoBin, env.PATH].join(process.platform === "win32" ? ";" : ":");

// Run the CLI's JavaScript entry with this same Node, rather than through the
// node_modules/.bin wrapper. On Windows that wrapper goes through cmd.exe, which can fail to
// find "node" when PATH is very long (as on CI runners once Rust is installed).
const cli = join(desktop, "node_modules", "@tauri-apps", "cli", "tauri.js");
const r = spawnSync(process.execPath, [cli, ...process.argv.slice(2)], { stdio: "inherit", env, cwd: desktop });
process.exit(r.status ?? 1);
