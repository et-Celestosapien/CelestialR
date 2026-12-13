#!/usr/bin/env bash
# Celestial R — Linux installer and launcher
#
# 1. Finds an existing R >= 4.1 (PATH and standard Linux locations).
# 2. If none, detects apt-get, dnf, pacman, or zypper and installs R plus
#    CRAN build tools and development libraries non-interactively (using sudo
#    only when not root). Stops with a clear error if the distro R is < 4.1.
# 3. Installs missing core R packages via scripts/install-dependencies.R.
# 4. Launches scripts/launch-app.R on 127.0.0.1:3838 with CELESTIAL_ALLOW_INSTALL=false.

set -euo pipefail

APP_NAME="Celestial R"
HOST_ADDR="127.0.0.1"
PORT="3838"
OPEN_BROWSER="TRUE"

SCRIPT_DIR="$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)"
APP_ROOT="$(cd -- "${SCRIPT_DIR}/.." && pwd)"

LOG_BASE="${XDG_STATE_HOME:-${HOME}/.local/state}"
LOG_DIR="${LOG_BASE}/celestial-r/logs"
mkdir -p "${LOG_DIR}"
LOG_FILE="${LOG_DIR}/install-$(date +%Y%m%d-%H%M%S).log"

log() {
  local level="${1}"
  shift
  local msg="$*"
  local stamp
  stamp="$(date '+%Y-%m-%d %H:%M:%S')"
  printf '[%s] [%s] %s\n' "${stamp}" "${level}" "${msg}" >> "${LOG_FILE}"
  if [[ "${level}" == "ERROR" ]]; then
    printf '%s\n' "${msg}" >&2
  else
    printf '%s\n' "${msg}"
  fi
}

fail() {
  log "ERROR" "ERROR: $*"
  log "ERROR" "See log file for details: ${LOG_FILE}"
  exit 1
}

get_r_version() {
  local rscript_bin="${1}"
  [[ -x "${rscript_bin}" ]] || return 1
  local ver
  ver="$("${rscript_bin}" --vanilla -e "cat(as.character(getRversion()))" 2>/dev/null || true)"
  if [[ "${ver}" =~ ^([0-9]+)\.([0-9]+)(\.([0-9]+))? ]]; then
    printf '%s\n' "${BASH_REMATCH[1]}.${BASH_REMATCH[2]}.${BASH_REMATCH[4]:-0}"
    return 0
  fi
  return 1
}

version_ge_4_1() {
  local ver="${1}"
  local major minor
  IFS='.' read -r major minor _ <<< "${ver}"
  [[ "${major}" =~ ^[0-9]+$ && "${minor}" =~ ^[0-9]+$ ]] || return 1
  if (( major > 4 )) || (( major == 4 && minor >= 1 )); then
    return 0
  fi
  return 1
}

RSCRIPT_BIN=""
RSCRIPT_VER=""
FOUND_OLD_BIN=""
FOUND_OLD_VER=""

find_existing_r() {
  RSCRIPT_BIN=""
  RSCRIPT_VER=""
  FOUND_OLD_BIN=""
  FOUND_OLD_VER=""

  local candidates=()
  local path_rscript
  path_rscript="$(command -v Rscript 2>/dev/null || true)"
  if [[ -n "${path_rscript}" ]]; then
    candidates+=("${path_rscript}")
  fi
  candidates+=(
    "/usr/local/bin/Rscript"
    "/usr/bin/Rscript"
  )

  # Also check /opt/R/*/bin/Rscript (common for prebuilt Posit/CRAN Linux R installs)
  local opt_bin
  if [[ -d "/opt/R" ]]; then
    while IFS= read -r opt_bin; do
      [[ -n "${opt_bin}" ]] && candidates+=("${opt_bin}")
    done < <(find /opt/R -maxdepth 3 -path '/opt/R/*/bin/Rscript' -type f 2>/dev/null | sort -r)
  fi

  local cand ver
  for cand in "${candidates[@]}"; do
    [[ -x "${cand}" ]] || continue
    ver="$(get_r_version "${cand}" || true)"
    if [[ -n "${ver}" ]]; then
      log "INFO" "Found Rscript: ${cand} (R ${ver})"
      if version_ge_4_1 "${ver}"; then
        RSCRIPT_BIN="${cand}"
        RSCRIPT_VER="${ver}"
        return 0
      else
        if [[ -z "${FOUND_OLD_VER}" ]]; then
          FOUND_OLD_BIN="${cand}"
          FOUND_OLD_VER="${ver}"
        fi
        log "WARN" "Skipping ${cand}: R ${ver} is older than required 4.1.0."
      fi
    fi
  done
  return 1
}

run_as_root() {
  if [[ "${EUID:-$(id -u)}" -eq 0 ]]; then
    "$@"
  else
    sudo "$@"
  fi
}

install_base_r_linux() {
  if [[ "${EUID:-$(id -u)}" -ne 0 ]]; then
    if command -v sudo >/dev/null 2>&1; then
      log "INFO" "Administrator privileges via sudo are required to install R and system build libraries."
    else
      fail "Root privileges are required to install R and system libraries, but 'sudo' is not installed. Re-run as root or install sudo."
    fi
  else
    log "INFO" "Running as root; installing R and system libraries directly without sudo."
  fi

  if command -v apt-get >/dev/null 2>&1; then
    log "INFO" "Detected package manager: apt-get"
    local pkgs=(
      r-base r-base-dev
      build-essential gfortran pkg-config
      libcurl4-openssl-dev libssl-dev libxml2-dev
      libfontconfig1-dev libharfbuzz-dev libfribidi-dev
      libfreetype6-dev libpng-dev libtiff-dev libjpeg-dev
    )
    if ! run_as_root env DEBIAN_FRONTEND=noninteractive bash -c \
      'apt-get update -y && apt-get install -y "$@"' _ "${pkgs[@]}" 2>&1 | tee -a "${LOG_FILE}"; then
      fail "apt-get installation of R and system libraries failed."
    fi

  elif command -v dnf >/dev/null 2>&1; then
    log "INFO" "Detected package manager: dnf"
    local pkgs=(
      R
      gcc gcc-c++ gcc-gfortran make pkgconf-pkg-config
      libcurl-devel openssl-devel libxml2-devel
      fontconfig-devel harfbuzz-devel fribidi-devel
      freetype-devel libpng-devel libtiff-devel libjpeg-turbo-devel
    )
    if ! run_as_root dnf install -y "${pkgs[@]}" 2>&1 | tee -a "${LOG_FILE}"; then
      fail "dnf installation of R and system libraries failed. On RHEL/Rocky/AlmaLinux, ensure EPEL and CRB repositories are enabled."
    fi

  elif command -v pacman >/dev/null 2>&1; then
    log "INFO" "Detected package manager: pacman"
    local pkgs=(
      r
      base-devel gcc-fortran pkgconf
      curl openssl libxml2
      fontconfig harfbuzz fribidi
      freetype2 libpng libtiff libjpeg-turbo
    )
    if ! run_as_root pacman -Sy --noconfirm --needed "${pkgs[@]}" 2>&1 | tee -a "${LOG_FILE}"; then
      fail "pacman installation of R and system libraries failed."
    fi

  elif command -v zypper >/dev/null 2>&1; then
    log "INFO" "Detected package manager: zypper"
    local pkgs=(
      R-base R-base-devel
      gcc gcc-c++ gcc-fortran make pkg-config
      libcurl-devel libopenssl-devel libxml2-devel
      fontconfig-devel harfbuzz-devel fribidi-devel
      freetype2-devel libpng16-devel libtiff-devel libjpeg8-devel
    )
    if ! run_as_root bash -c \
      'zypper --non-interactive refresh && zypper --non-interactive install "$@"' _ "${pkgs[@]}" 2>&1 | tee -a "${LOG_FILE}"; then
      fail "zypper installation of R and system libraries failed."
    fi

  else
    fail "No supported Linux package manager found (expected apt-get, dnf, pacman, or zypper). Please install R >= 4.1 and CRAN build libraries manually."
  fi

  log "INFO" "System package installation finished."
}

check_core_packages() {
  "${1}" --vanilla "${APP_ROOT}/scripts/check-environment.R" "${APP_ROOT}" >> "${LOG_FILE}" 2>&1
}

main() {
  log "INFO" "=== ${APP_NAME} Installer & Launcher (Linux) ==="
  log "INFO" "App root: ${APP_ROOT}"
  log "INFO" "Log file: ${LOG_FILE}"

  local install_script="${APP_ROOT}/scripts/install-dependencies.R"
  local launch_script="${APP_ROOT}/scripts/launch-app.R"
  [[ -f "${launch_script}" ]] || fail "Launch script not found: ${launch_script}"

  # 1. Locate existing R >= 4.1
  if ! find_existing_r; then
    log "INFO" "No R >= 4.1 installation found. Installing R and build dependencies via distro package manager..."
    # 2. Install base R and build dependencies non-interactively
    install_base_r_linux
    if ! find_existing_r; then
      if [[ -n "${FOUND_OLD_VER}" ]]; then
        fail "Installed distribution R is version ${FOUND_OLD_VER} (${FOUND_OLD_BIN}), which is older than the required R 4.1.0. Please install R >= 4.1 from CRAN (https://cran.r-project.org/bin/linux/) or Posit prebuilt binaries and re-run this script."
      fi
      fail "R installation completed, but Rscript could not be found on PATH or standard Linux locations."
    fi
  fi
  log "INFO" "Using R ${RSCRIPT_VER}: ${RSCRIPT_BIN}"

  # 3. Install core R packages if missing
  log "INFO" "Checking core R packages..."
  if ! check_core_packages "${RSCRIPT_BIN}"; then
    [[ -f "${install_script}" ]] || fail "Dependency installer script not found: ${install_script}"
    log "INFO" "Installing core R packages (this may take several minutes on first run)..."
    if ! "${RSCRIPT_BIN}" "${install_script}" "${APP_ROOT}" core 2>&1 | tee -a "${LOG_FILE}"; then
      fail "Core R package installation failed."
    fi
    log "INFO" "Core R packages installed successfully."
  else
    log "INFO" "Core R packages are already installed."
  fi

  # 4. Launch Celestial R
  log "INFO" "Launching ${APP_NAME} at http://${HOST_ADDR}:${PORT}/ ..."
  if ! CELESTIAL_ALLOW_INSTALL=false "${RSCRIPT_BIN}" "${launch_script}" "${APP_ROOT}" "${HOST_ADDR}" "${PORT}" "${OPEN_BROWSER}" 2>&1 | tee -a "${LOG_FILE}"; then
    fail "${APP_NAME} exited with an error."
  fi
  log "INFO" "${APP_NAME} exited cleanly."
}

main "$@"
