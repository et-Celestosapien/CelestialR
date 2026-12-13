# Celestial R — Install & Launch Scripts

These scripts find an existing **R >= 4.1** installation, install base R automatically if none is found, install any missing core R packages (`scripts/install-dependencies.R <approot> core`), and launch Celestial R on `http://127.0.0.1:3838` with `CELESTIAL_ALLOW_INSTALL=false`.

All scripts handle folder paths containing spaces and write detailed logs to your user log directory.

## Platform Summary & Password Prompts

| Platform | Script | Password / Admin Required? | User Log Directory |
| --- | --- | --- | --- |
| **Windows** | `install/windows.cmd` (runs `install/windows.ps1`) | **No** — installs R per-user into `%LOCALAPPDATA%\Programs\R` without elevation | `%LOCALAPPDATA%\Celestial R\logs` |
| **macOS** | `install/macos.command` | **Yes (once, only if R >= 4.1 is missing)** — prompts for your administrator password for `sudo installer` | `~/Library/Logs/Celestial R` |
| **Linux** | `install/linux.sh` | **Yes (only if R >= 4.1 is missing and not running as `root`)** — prompts for your `sudo` password to install R and CRAN build libraries | `${XDG_STATE_HOME:-~/.local/state}/celestial-r/logs` |

> If R >= 4.1 is already installed on your machine, **none** of the scripts ask for a password.

---

## How to Run

### Windows

- **Double-click** `install\windows.cmd` in File Explorer, **or**
- Run from Command Prompt or PowerShell:
  ```powershell
  .\install\windows.cmd
  ```
  (Or run PowerShell directly: `powershell -NoProfile -ExecutionPolicy Bypass -File ".\install\windows.ps1"`.)

What it does:
- Checks `PATH`, `%LOCALAPPDATA%\Programs\R`, and `Program Files\R` for R >= 4.1.
- If missing, downloads the latest `R-x.y.z-win.exe` from CRAN, verifies its Authenticode digital signature is `Valid`, and installs silently for the current user (`/VERYSILENT /SUPPRESSMSGBOXES /NORESTART /CURRENTUSER`).
- Installs missing core R packages and launches Celestial R in your browser.

### macOS

1. If downloaded from the internet or cloned without execute permissions, mark the script executable once:
   ```bash
   chmod +x install/macos.command
   ```
2. **Double-click** `install/macos.command` in Finder (if Gatekeeper warns on first run, right-click → **Open**), **or** run from Terminal:
   ```bash
   ./install/macos.command
   ```

What it does:
- Checks `PATH`, `/usr/local/bin`, and `/Library/Frameworks/R.framework/Resources/bin` for R >= 4.1.
- If missing, detects Apple Silicon (`arm64`) vs Intel (`x86_64`), downloads the latest matching `.pkg` from CRAN, verifies its signature with `pkgutil --check-signature`, and installs via `sudo installer -pkg ... -target /` (one password prompt).
- Installs missing core R packages and launches Celestial R in your browser.

### Linux

Run from a terminal:
```bash
chmod +x install/linux.sh
./install/linux.sh
```
(Or run directly with `bash install/linux.sh`.)

What it does:
- Checks `PATH`, `/usr/local/bin`, `/usr/bin`, and `/opt/R/*/bin` for R >= 4.1.
- If missing, detects `apt-get`, `dnf`, `pacman`, or `zypper` and installs R along with the C/C++/Fortran build tools and development libraries required by CRAN packages (`curl`, `ssl`, `xml2`, `fontconfig`, `harfbuzz`, `fribidi`, `freetype`, `png`, `tiff`, `jpeg`) non-interactively, using `sudo` only when not already `root`.
- If your distribution's repository only provides R older than 4.1, the script stops with a clear message pointing to CRAN Linux repositories.
- Installs missing core R packages and launches Celestial R in your browser.
