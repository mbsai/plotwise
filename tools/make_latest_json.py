"""Write latest.json for the Plotwise in-app updater (Tauri updater plugin format).

Usage: python3 tools/make_latest_json.py <dist dir> <tag, e.g. v0.2.0> <owner/repo> <output file>

Looks for the update files and their .sig signatures that the CI build produced:
  Windows  *-setup.exe + .sig        -> windows-x86_64
  macOS    *.app.tar.gz + .sig       -> darwin-aarch64 and darwin-x86_64 (one universal app)
  Linux    *.AppImage + .sig         -> linux-x86_64
If no .sig files exist (the TAURI_SIGNING_PRIVATE_KEY secret is not set), nothing is
written and the app falls back to pointing people at the release page.
"""
import datetime
import json
import pathlib
import sys
import urllib.parse

dist, tag, repo, out = pathlib.Path(sys.argv[1]), sys.argv[2], sys.argv[3], pathlib.Path(sys.argv[4])

KINDS = [
    ("-setup.exe", ["windows-x86_64"]),
    (".app.tar.gz", ["darwin-aarch64", "darwin-x86_64"]),
    (".AppImage", ["linux-x86_64"]),
]

platforms = {}
for sig in sorted(dist.rglob("*.sig")):
    target = sig.with_suffix("")  # strip ".sig"
    if not target.exists():
        continue
    for ending, keys in KINDS:
        if target.name.endswith(ending):
            # GitHub stores release assets under their file name (spaces become dots)
            asset = urllib.parse.quote(target.name.replace(" ", "."))
            url = f"https://github.com/{repo}/releases/download/{tag}/{asset}"
            for k in keys:
                platforms[k] = {"signature": sig.read_text().strip(), "url": url}

if not platforms:
    print("No update signatures found; latest.json not written (unsigned build).")
    sys.exit(0)

latest = {
    "version": tag.lstrip("v"),
    "notes": f"See https://github.com/{repo}/releases/tag/{tag}",
    "pub_date": datetime.datetime.now(datetime.timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ"),
    "platforms": platforms,
}
out.write_text(json.dumps(latest, indent=2) + "\n")
print(f"latest.json: {', '.join(sorted(platforms))}")
