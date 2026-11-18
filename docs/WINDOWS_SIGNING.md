# Signing the Windows installers

Without a signature, Windows shows "Windows protected your PC" (SmartScreen) when someone runs the
Plotwise installer, and Smart App Control on Windows 11 can block it. Signing tells Windows who
published the file and that it was not changed.

Checked November 2026. Prices and eligibility change, so confirm on the linked pages before paying.

## What a signature does and does not do

- It replaces "Unknown publisher" with a named publisher and lets the installer pass Smart App Control.
- It does **not** remove the SmartScreen warning on day one. Since 2024, even expensive EV
  certificates no longer give instant reputation; reputation builds up as people download and run
  files signed with the same certificate (Tauri's signing guide). Keep signing every release with
  the same certificate.

## The options

| Option | Cost | Who can use it | Publisher shown | Notes |
|---|---|---|---|---|
| **SignPath Foundation** (recommended) | Free for open-source projects | Open-source projects with an OSI licence, built in CI from a public repository | "SignPath Foundation" | Each release is approved by you in SignPath; the private key never leaves their hardware module |
| Certum "Open Source Code Signing" (cloud) | Paid, roughly EUR 50–70 a year (check the shop) | Individual open-source developers, after identity checks | "Open Source Developer, *your name*" | One-time codes from a phone app; awkward to automate in CI |
| Microsoft Artifact Signing (formerly Trusted Signing) | USD 9.99 a month | Individuals in the USA and Canada only; organisations in the USA, Canada, EU, UK | Your name or organisation | Tauri supports it directly (`artifact-signing-cli`) |
| Commercial OV certificate | About USD 150–300 a year | Anyone, after identity checks | Your name | Since 2023 the key must be on a hardware token or in a cloud HSM |
| Microsoft Store (MSIX) | Free individual account | Anyone | Microsoft signs MSIX packages | Only for Store installs; Tauri does not build MSIX itself, and EXE/MSI submissions must already be signed |
| Self-signed | Free | — | Untrusted | Does not help: Windows does not trust it |

## Recommended: SignPath Foundation (free)

### What you need to decide first

1. **Make the GitHub repository public.** It is private now; the free programme is for open-source
   projects whose binaries are built from public source.
2. **Add a licence file.** `DESCRIPTION` says GPL (>= 3), but the repository has no `LICENSE` file,
   so GitHub shows "no licence". Add the GPL-3.0 text as `LICENSE` (GitHub: *Add file → Create new
   file → name it LICENSE → Choose a license template → GNU GPLv3*).
3. **Turn on two-factor authentication** for everyone with write access to the repository; SignPath
   requires it for the source repository and for SignPath.
4. **Have a released version.** SignPath's terms ask that the project is already released in the
   form that should be signed. A published v0.1.x release with the unsigned installers counts.

### Step by step

1. **Apply.** Go to [signpath.org/apply](https://signpath.org/apply) and fill in the form: project
   name *Plotwise*, the GitHub URL, licence GPL-3.0, what is signed (the Windows installers built by
   GitHub Actions). Approval is manual and can take a while.
2. **Read and accept the terms** at [signpath.org/terms](https://signpath.org/terms). In short: OSI
   licence for all components, no proprietary parts, signed files built automatically from your own
   source, every signing request approved by a trusted team member, product name and version
   consistent, a code signing policy on the project's home page.
3. **Set up the project in SignPath** (after approval, at app.signpath.io):
   Use exactly these slugs, because the workflow refers to them:
   - a *Project* with slug `plotwise`, linked to the GitHub repository (trusted build system:
     GitHub Actions);
   - an *Artifact configuration* with slug `windows-installer`. GitHub hands SignPath a zip that
     contains the NSIS installer, so the configuration is:

     ```xml
     <?xml version="1.0" encoding="utf-8"?>
     <artifact-configuration xmlns="http://signpath.io/artifact-configuration/v1">
       <zip-file>
         <pe-file path="*-setup.exe">
           <authenticode-sign/>
         </pe-file>
       </zip-file>
     </artifact-configuration>
     ```

     (SignPath's editor checks it when you save. If it complains, use the example it offers
     for "zip file containing an exe".)
   - a *Signing policy* with slug `release-signing`, with you as Approver.
4. **Create an API token** in SignPath (a CI user with *Submitter* rights) and copy your
   *Organization ID*.
5. **Add two GitHub secrets** (repository → Settings → Secrets and variables → Actions →
   New repository secret):
   - `SIGNPATH_API_TOKEN`
   - `SIGNPATH_ORGANIZATION_ID`
6. **Add a "Code signing policy" section** to the README (SignPath requires it). Wording used by
   other projects:

   > Free code signing provided by [SignPath.io](https://signpath.io), certificate by
   > [SignPath Foundation](https://signpath.org).
   > Committers and reviewers: *your name*. Approvers: *your name*.
   > Privacy: Plotwise does not send any data anywhere; all analyses run on your computer.

7. **Done in the workflow already.** `.github/workflows/build.yml` signs automatically once the
   two secrets exist (without them it builds unsigned, as before). On a `v*` tag it:
   1. builds the Windows installer (NSIS `setup.exe` only);
   2. uploads it to SignPath with the official action
      (`signpath/github-action-submit-signing-request@v2`);
   3. waits up to 2 hours for your approval (you get an e-mail; approve in SignPath);
   4. replaces the installer with the signed one, re-signs its update signature, and attaches it
      to the draft release.

   Nothing needs to change in `tauri.conf.json` for this: signing happens after Tauri builds the
   installer. If Windows later flags the installed `Plotwise.exe` itself, we can add a second step
   that signs the program before Tauri packs it (`tauri build --no-bundle`, sign, then
   `tauri bundle`), at the cost of a second approval per release.

### The update key (for the in-app update check)

The app checks GitHub once a day for a newer version and can install it. Updates are only
accepted when they are signed with Plotwise's own update key (separate from Windows signing,
free, no third party):

- the **public** key is in `desktop/src-tauri/tauri.conf.json` (`plugins > updater > pubkey`);
- the **private** key is on your Mac at `~/.tauri/plotwise-updater.key`. Back it up somewhere safe
  (a password manager). If it is lost, installed copies can no longer update automatically and
  people must download the next version by hand once.
- Add it as a GitHub secret named `TAURI_SIGNING_PRIVATE_KEY` (the whole file content). It has no
  password, so `TAURI_SIGNING_PRIVATE_KEY_PASSWORD` is not needed.

With the secret set, each tagged build also produces `latest.json`, which the app reads from
`https://github.com/mbsai/plotwise/releases/latest/download/latest.json`. That address only works
once the repository is public and the release is published (not a draft).

### What users will see

- The installer's publisher shows **SignPath Foundation**, not Plotwise or your name. That is how the
  free programme works: the Foundation vouches that the file was built from your public source.
- SmartScreen may still warn for the first releases until reputation builds.

## If you prefer a certificate in your own name

- **USA or Canada:** Microsoft Artifact Signing (USD 9.99/month). Tauri config:
  `"signCommand": "artifact-signing-cli -e <endpoint> -a <account> -c <profile> -d Plotwise %1"`
  under `bundle > windows`, with `AZURE_CLIENT_ID`, `AZURE_CLIENT_SECRET`, `AZURE_TENANT_ID` as
  GitHub secrets.
- **Elsewhere:** Certum Open Source Code Signing (cloud) is the cheapest certificate in your own
  name. Signing uses Certum's SimplySign app with one-time codes, so it is easiest to sign the
  installers on your own Windows computer after CI builds them (`signtool sign /fd sha256
  /tr http://time.certum.pl /td sha256 /a Plotwise_*.exe`).

## Sources

- Tauri v2, Windows code signing: <https://v2.tauri.app/distribute/sign/windows/>
- SignPath Foundation terms: <https://signpath.org/terms>; application: <https://signpath.org/apply>
- Microsoft Artifact Signing quickstart (eligibility): <https://learn.microsoft.com/azure/trusted-signing/quickstart>;
  pricing: <https://azure.microsoft.com/pricing/details/artifact-signing/>
- Microsoft code signing options for Windows apps (Store, MSIX, EXE/MSI signing):
  <https://learn.microsoft.com/en-us/windows/apps/package-and-deploy/code-signing-options>
- Certum open source code signing: <https://shop.certum.eu/open-source-code-signing-on-simplysign.html>
