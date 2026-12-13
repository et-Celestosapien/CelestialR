#!/usr/bin/env bash
# Celestial R — macOS installer and launcher
# Compatible with macOS default /bin/bash (3.2+).
#
# 1. Finds an existing R >= 4.1 (PATH, /usr/local/bin, /Library/Frameworks/R.framework/Resources/bin).
# 2. If none, downloads the matching arm64 or x86_64 .pkg from CRAN, verifies
#    its signature via pkgutil --check-signature, and installs with sudo installer.
# 3. Installs missing core R packages via scripts/install-dependencies.R.
# 4. Launches scripts/launch-app.R on 127.0.0.1:3838 with CELESTIAL_ALLOW_INSTALL=false.

set -euo pipefail

APP_NAME="Celestial R"
CRAN_MACOS_URL="https://cran.r-project.org/bin/macosx/"
HOST_ADDR="127.0.0.1"
PORT="3838"
OPEN_BROWSER="TRUE"

SCRIPT_DIR="$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)"
APP_ROOT="$(cd -- "${SCRIPT_DIR}/.." && pwd)"

LOG_DIR="${HOME}/Library/Logs/Celestial R"
mkdir -p "${LOG_DIR}"
LOG_FILE="${LOG_DIR}/install-$(date +%Y%m%d-%H%M%S).log"

TMP_DIR=""
cleanup() {
  if [[ -n "${TMP_DIR}" && -d "${TMP_DIR}" ]]; then
    rm -rf -- "${TMP_DIR}"
  fi
}
trap cleanup EXIT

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

find_existing_r() {
  RSCRIPT_BIN=""
  RSCRIPT_VER=""

  local candidates=()
  local path_rscript
  path_rscript="$(command -v Rscript 2>/dev/null || true)"
  if [[ -n "${path_rscript}" ]]; then
    candidates+=("${path_rscript}")
  fi
  candidates+=(
    "/usr/local/bin/Rscript"
    "/Library/Frameworks/R.framework/Resources/bin/Rscript"
    "/opt/homebrew/bin/Rscript"
  )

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
        log "WARN" "Skipping ${cand}: R ${ver} is older than required 4.1.0."
      fi
    fi
  done
  return 1
}

detect_macos_arch() {
  local arch
  arch="$(uname -m)"
  # If running under Rosetta 2 on Apple Silicon, prefer native arm64 R
  if [[ "${arch}" == "x86_64" ]]; then
    local translated
    translated="$(sysctl -n sysctl.proc_translated 2>/dev/null || printf '0')"
    if [[ "${translated}" == "1" ]]; then
      arch="arm64"
    fi
  fi
  case "${arch}" in
    arm64|x86_64)
      printf '%s\n' "${arch}"
      ;;
    *)
      fail "Unsupported macOS architecture: ${arch} (expected arm64 or x86_64)."
      ;;
  esac
}

resolve_cran_macos_pkg_url() {
  local arch="${1}"
  log "INFO" "Checking CRAN macOS index for latest ${arch} installer: ${CRAN_MACOS_URL}"

  local html
  if ! html="$(curl -fsSL --retry 3 --connect-timeout 20 "${CRAN_MACOS_URL}")"; then
    fail "Failed to fetch CRAN macOS download page (${CRAN_MACOS_URL}). Check your internet connection."
  fi

  local best_href
  best_href="$(
    printf '%s\n' "${html}" \
      | grep -Eo "href=[\"']?[^\"' >]*R-[0-9]+\.[0-9]+\.[0-9]+-${arch}\.pkg" \
      | sed -E "s/^href=[\"']?//" \
      | grep -Ev '(^|/)old/' \
      | awk -v arch="${arch}" '
          {
            href = $0
            if (match(href, "R-[0-9]+\\.[0-9]+\\.[0-9]+-" arch "\\.pkg$")) {
              fname = substr(href, RSTART, RLENGTH)
              sub(/^R-/, "", fname)
              sub("-" arch "\\.pkg$", "", fname)
              split(fname, v, ".")
              if ((v[1] + 0) > 4 || ((v[1] + 0) == 4 && (v[2] + 0) >= 1)) {
                printf "%05d %05d %05d %s\n", v[1] + 0, v[2] + 0, v[3] + 0, href
              }
            }
          }
        ' \
      | sort -k1,1nr -k2,2nr -k3,3nr \
      | awk 'NR == 1 { print $4 }' || true
  )"

  if [[ -z "${best_href}" ]]; then
    fail "Could not find a macOS ${arch} R .pkg installer link on ${CRAN_MACOS_URL}."
  fi

  case "${best_href}" in
    http://*|https://*)
      printf '%s\n' "${best_href}"
      ;;
    /*)
      printf 'https://cran.r-project.org%s\n' "${best_href}"
      ;;
    *)
      printf '%s%s\n' "${CRAN_MACOS_URL}" "${best_href}"
      ;;
  esac
}

install_base_r_macos() {
  command -v curl >/dev/null 2>&1 || fail "'curl' is required to download R."
  command -v pkgutil >/dev/null 2>&1 || fail "'pkgutil' is required to verify the R installer."
  command -v installer >/dev/null 2>&1 || fail "macOS 'installer' tool not found."

  local arch pkg_url pkg_name pkg_path
  arch="$(detect_macos_arch)"
  pkg_url="$(resolve_cran_macos_pkg_url "${arch}")"
  pkg_name="$(basename -- "${pkg_url}")"

  TMP_DIR="$(mktemp -d "${TMPDIR:-/tmp}/celestial-r-install.XXXXXX")"
  pkg_path="${TMP_DIR}/${pkg_name}"

  log "INFO" "Downloading ${pkg_url}"
  if ! curl -fL --progress-bar --retry 3 --connect-timeout 20 -o "${pkg_path}" "${pkg_url}"; then
    fail "Failed to download R installer from ${pkg_url}."
  fi
  log "INFO" "Download complete: ${pkg_path}"

  log "INFO" "Verifying installer signature with pkgutil --check-signature..."
  local sig_output sig_status
  set +e
  sig_output="$(pkgutil --check-signature "${pkg_path}" 2>&1)"
  sig_status=$?
  set -e
  printf '%s\n' "${sig_output}" >> "${LOG_FILE}"

  if [[ "${sig_status}" -ne 0 ]] \
    || ! printf '%s\n' "${sig_output}" | grep -q 'Status: signed' \
    || printf '%s\n' "${sig_output}" | grep -Eqi 'invalid|untrusted|expired'; then
    fail "Package signature verification failed for ${pkg_name}. Refusing to install."
  fi
  log "INFO" "Package signature verified."

  log "INFO" "Installing ${pkg_name} system-wide (administrator password required once)..."
  if ! sudo installer -pkg "${pkg_path}" -target / 2>&1 | tee -a "${LOG_FILE}"; then
    fail "R .pkg installation failed."
  fi
  log "INFO" "Base R installation finished."
}

check_core_packages() {
  "${1}" --vanilla "${APP_ROOT}/scripts/check-environment.R" "${APP_ROOT}" >> "${LOG_FILE}" 2>&1
}

main() {
  log "INFO" "=== ${APP_NAME} Installer & Launcher (macOS) ==="
  log "INFO" "App root: ${APP_ROOT}"
  log "INFO" "Log file: ${LOG_FILE}"

  local install_script="${APP_ROOT}/scripts/install-dependencies.R"
  local launch_script="${APP_ROOT}/scripts/launch-app.R"
  [[ -f "${launch_script}" ]] || fail "Launch script not found: ${launch_script}"

  # 1. Locate existing R >= 4.1
  if ! find_existing_r; then
    log "INFO" "No R >= 4.1 installation found. Installing base R from CRAN..."
    # 2. Download, verify, and install base R
    install_base_r_macos
    if ! find_existing_r; then
      fail "R installation completed, but Rscript (>= 4.1) could not be found in PATH, /usr/local/bin, or /Library/Frameworks/R.framework/Resources/bin."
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
