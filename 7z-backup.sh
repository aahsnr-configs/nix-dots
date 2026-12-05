#!/usr/bin/env bash
#
# Compress all 123 specified folders and files under /var/home/ahsan/
# (18 top-level / .local items, 50 explicit .config/ items, and 55 explicit .cache/ items)
# into one AES-256 encrypted .7z archive (with encrypted headers: -p -mhe=on).
#
# Default mode creates a .tar.7z archive (tar piped into 7-Zip) so POSIX
# permissions (.ssh, .gnupg), ownership, and symlinks (.nix-profile, .cache/*)
# are preserved without dereferencing targets. Pass --raw-7z for a plain .7z.

set -Eeuo pipefail
IFS=$'\n\t'

# Ensure newly created staging dirs and archives are owner-only (0700 / 0600),
# since targets include sensitive directories (.mozilla, .config, etc.).
umask 077

# 123 targets total under /var/home/ahsan/:
#   - 18 home items (.local scoped to .local/share & .local/state; .config and .cache expanded below)
#   - 50 explicit .config/ items
#   - 55 explicit .cache/ items
readonly -a ITEMS=(
  "/var/home/ahsan/.agents"
  "/var/home/ahsan/.atuin"
  "/var/home/ahsan/.bin"
  "/var/home/ahsan/.gemini"
  "/var/home/ahsan/.local/share"
  "/var/home/ahsan/.local/state"
  "/var/home/ahsan/.mozilla"
  "/var/home/ahsan/.vscode"
  "/var/home/ahsan/.vscode-shared"
  "/var/home/ahsan/Desktop"
  "/var/home/ahsan/Documents"
  "/var/home/ahsan/Git"
  "/var/home/ahsan/Pictures/Wallpapers/"
  "/var/home/ahsan/Projects"
  "/var/home/ahsan/tmp.notes"
  "/var/home/ahsan/Zotero"
  "/var/home/ahsan/.zshrc"
  "/var/home/ahsan/.config/antigravity"
  "/var/home/ahsan/.config/atuin"
  "/var/home/ahsan/.config/bat"
  "/var/home/ahsan/.config/BraveSoftware"
  "/var/home/ahsan/.config/btop"
  "/var/home/ahsan/.config/cava"
  "/var/home/ahsan/.config/Code"
  "/var/home/ahsan/.config/emacs"
  "/var/home/ahsan/.config/fd"
  "/var/home/ahsan/.config/fzf"
  "/var/home/ahsan/.config/home-manager"
  "/var/home/ahsan/.config/hypr"
  "/var/home/ahsan/.config/imv"
  "/var/home/ahsan/.config/kitty"
  "/var/home/ahsan/.config/lazygit"
  "/var/home/ahsan/.config/mozilla"
  "/var/home/ahsan/.config/nautilus"
  "/var/home/ahsan/.config/swappy"
  "/var/home/ahsan/.config/tealdeer"
  "/var/home/ahsan/.config/zathura"
  "/var/home/ahsan/.config/zed"
  "/var/home/ahsan/.config/zellij"
  "/var/home/ahsan/.config/zen"
  "/var/home/ahsan/.config/copr"
  "/var/home/ahsan/.config/electron-flags.conf"
  "/var/home/ahsan/.config/user-dirs.dirs"
  "/var/home/ahsan/.config/user-dirs.locale"
  "/var/home/ahsan/.cache/antigravity"
  "/var/home/ahsan/.cache/bat"
  "/var/home/ahsan/.cache/BraveSoftware"
  "/var/home/ahsan/.cache/bun"
  "/var/home/ahsan/.cache/Microsoft"
  "/var/home/ahsan/.cache/mozilla"
  "/var/home/ahsan/.cache/nix"
  "/var/home/ahsan/.cache/nix-emacs-upstream"
)

# Defaults
OUTPUT_ARCHIVE=""
COMPRESSION_LEVEL="5"
MODE="tar7z" # "tar7z" (recommended for Linux) or "raw7z"
ENCRYPT=1    # 1 = AES-256 data + header encryption (-p -mhe=on); 0 = unencrypted
STRICT_MISSING=0
VERIFY_ARCHIVE=1
TEMP_DIR=""
ARCHIVE_PASSWORD=""

log_info() {
  printf '[INFO]  %s\n' "$*"
}

log_warn() {
  printf '[WARN]  %s\n' "$*" >&2
}

log_err() {
  printf '[ERROR] %s\n' "$*" >&2
}

usage() {
  cat <<EOF
Usage: 7z-backup-v2.sh [OPTIONS]

Compress all ${#ITEMS[@]} specified folders and files under /var/home/ahsan/ into one
AES-256 encrypted .7z archive (with header encryption enabled via -p -mhe=on).

Options:
  -o, --output FILE      Output archive path (default: ./home-backup-<timestamp>.tar.7z
                         or .7z in --raw-7z mode)
  -l, --level LEVEL      Compression level: 0, 1, 3, 5, 7, or 9 (default: 5)
      --no-encrypt       Disable AES-256 password and header encryption (-p -mhe=on)
      --raw-7z           Create a plain .7z directly without tar (does NOT preserve
                         Unix permissions/ownership and may follow symlinks)
      --strict           Abort if any listed file or folder is missing
      --no-verify        Skip post-creation integrity test (7z t)
  -h, --help             Show this help message
EOF
}

cleanup() {
  ARCHIVE_PASSWORD=""
  unset ARCHIVE_PASSWORD
  if [[ -n "${TEMP_DIR}" && -d "${TEMP_DIR}" ]]; then
    rm -rf -- "${TEMP_DIR}"
  fi
}

trap cleanup EXIT
trap 'exit 130' INT
trap 'exit 143' TERM

find_sevenzip() {
  local bin
  for bin in 7zz 7z 7za; do
    if command -v "${bin}" >/dev/null 2>&1; then
      printf '%s\n' "${bin}"
      return 0
    fi
  done
  return 1
}

prompt_password() {
  local pass1="" pass2=""
  if [[ ! -r /dev/tty ]]; then
    log_err "An interactive terminal (/dev/tty) is required for password entry. Pass --no-encrypt to disable encryption."
    exit 1
  fi

  printf 'Enter archive password (AES-256 + encrypted headers): ' >/dev/tty
  IFS= read -r -s pass1 </dev/tty
  printf '\n' >/dev/tty

  if [[ -z "${pass1}" ]]; then
    log_err "Password cannot be empty."
    exit 1
  fi

  printf 'Verify archive password: ' >/dev/tty
  IFS= read -r -s pass2 </dev/tty
  printf '\n' >/dev/tty

  if [[ "${pass1}" != "${pass2}" ]]; then
    log_err "Passwords do not match."
    exit 1
  fi

  ARCHIVE_PASSWORD="${pass1}"
  pass1=""
  pass2=""
}

parse_args() {
  while [[ $# -gt 0 ]]; do
    case "$1" in
    -o | --output)
      [[ $# -ge 2 ]] || {
        log_err "Option $1 requires an argument."
        exit 2
      }
      OUTPUT_ARCHIVE="$2"
      shift 2
      ;;
    -l | --level)
      [[ $# -ge 2 ]] || {
        log_err "Option $1 requires an argument."
        exit 2
      }
      COMPRESSION_LEVEL="$2"
      shift 2
      ;;
    --no-encrypt)
      ENCRYPT=0
      shift
      ;;
    --raw-7z)
      MODE="raw7z"
      shift
      ;;
    --strict)
      STRICT_MISSING=1
      shift
      ;;
    --no-verify)
      VERIFY_ARCHIVE=0
      shift
      ;;
    -h | --help)
      usage
      exit 0
      ;;
    --)
      shift
      break
      ;;
    *)
      log_err "Unknown option: $1"
      usage >&2
      exit 2
      ;;
    esac
  done

  if [[ $# -gt 0 ]]; then
    log_err "Unexpected positional arguments: $*"
    usage >&2
    exit 2
  fi
}

main() {
  parse_args "$@"

  # Validate compression level (documented 7-Zip levels)
  case "${COMPRESSION_LEVEL}" in
  0 | 1 | 3 | 5 | 7 | 9) ;;
  *)
    log_err "Invalid compression level '${COMPRESSION_LEVEL}'. Use one of: 0, 1, 3, 5, 7, 9."
    exit 2
    ;;
  esac

  # Locate 7-Zip binary (prefer official Linux 7zz, fall back to 7z / 7za)
  local sevenzip_bin
  if ! sevenzip_bin="$(find_sevenzip)"; then
    log_err "No 7-Zip binary found (tried: 7zz, 7z, 7za). Install '7zip' or 'p7zip'."
    exit 1
  fi

  if [[ "${MODE}" == "tar7z" ]] && ! command -v tar >/dev/null 2>&1; then
    log_err "'tar' is required for default mode. Install tar or use --raw-7z."
    exit 1
  fi

  # Build default output path if omitted
  local timestamp
  timestamp="$(date +%Y%m%d-%H%M%S)"
  if [[ -z "${OUTPUT_ARCHIVE}" ]]; then
    if [[ "${MODE}" == "tar7z" ]]; then
      OUTPUT_ARCHIVE="${PWD}/home-backup-${timestamp}.tar.7z"
    else
      OUTPUT_ARCHIVE="${PWD}/home-backup-${timestamp}.7z"
    fi
  fi

  # Validate output parent directory and resolve canonical absolute path
  local output_parent output_dir archive_basename
  output_parent="$(dirname -- "${OUTPUT_ARCHIVE}")"
  if [[ ! -d "${output_parent}" ]]; then
    log_err "Output directory does not exist: ${output_parent}"
    exit 1
  fi
  if [[ ! -w "${output_parent}" ]]; then
    log_err "Output directory is not writable: ${output_parent}"
    exit 1
  fi
  output_dir="$(cd -- "${output_parent}" && pwd -P)"
  archive_basename="$(basename -- "${OUTPUT_ARCHIVE}")"
  OUTPUT_ARCHIVE="${output_dir}/${archive_basename}"

  # Refuse to overwrite/append to an existing file (7z 'a' appends if file exists)
  if [[ -e "${OUTPUT_ARCHIVE}" || -L "${OUTPUT_ARCHIVE}" ]]; then
    log_err "Output path already exists: ${OUTPUT_ARCHIVE}"
    exit 1
  fi

  # Pre-flight check: verify absolute paths, detect if output_dir is inside an
  # archived target, and classify items into folders, files, and symlinks.
  local -a existing_rel_items=()
  local -a missing_items=()
  local dir_count=0 file_count=0 symlink_count=0 other_count=0
  local output_inside_target=0
  local containing_target=""
  local item item_norm
  for item in "${ITEMS[@]}"; do
    if [[ "${item}" != /* ]]; then
      log_err "Expected absolute path in ITEMS, got: ${item}"
      exit 1
    fi

    item_norm="${item%/}"
    if [[ -n "${item_norm}" && ("${output_dir}" == "${item_norm}" || "${output_dir}" == "${item_norm}"/*) ]]; then
      output_inside_target=1
      containing_target="${item}"
    fi

    if [[ -L "${item}" ]]; then
      existing_rel_items+=("${item#/}")
      symlink_count=$((symlink_count + 1))
    elif [[ -d "${item}" ]]; then
      existing_rel_items+=("${item#/}")
      dir_count=$((dir_count + 1))
    elif [[ -f "${item}" ]]; then
      existing_rel_items+=("${item#/}")
      file_count=$((file_count + 1))
    elif [[ -e "${item}" ]]; then
      existing_rel_items+=("${item#/}")
      other_count=$((other_count + 1))
    else
      missing_items+=("${item}")
    fi
  done

  if [[ ${#missing_items[@]} -gt 0 ]]; then
    log_warn "${#missing_items[@]} item(s) not found:"
    printf '  - %s\n' "${missing_items[@]}" >&2
    if [[ "${STRICT_MISSING}" -eq 1 ]]; then
      log_err "Aborting because --strict was specified."
      exit 1
    fi
  fi

  if [[ ${#existing_rel_items[@]} -eq 0 ]]; then
    log_err "None of the listed files or folders exist."
    exit 1
  fi

  # Prompt for password up front (before tar/7z pipeline starts) so it never
  # conflicts with -si stdin and only needs to be entered once for create + test.
  if [[ "${ENCRYPT}" -eq 1 ]]; then
    prompt_password
  fi

  # Create staging directory on the SAME filesystem as OUTPUT_ARCHIVE
  # so the final mv is atomic and 7z creates a brand-new file (not 0-byte).
  TEMP_DIR="$(mktemp -d "${output_dir}/.7z-staging.XXXXXX")"
  local temp_archive="${TEMP_DIR}/${archive_basename}"
  local temp_rel="${TEMP_DIR#/}"

  if [[ "${output_inside_target}" -eq 1 ]]; then
    log_warn "Output directory (${output_dir}) is inside archived target (${containing_target})."
    log_warn "Automatically excluding staging dir (${TEMP_DIR}) so the archive does not include itself."
    log_warn "Tip: pass a path outside archived folders (e.g. -o ~/${archive_basename}) so older backups in ${output_dir} are not re-archived."
  fi

  local enc_status="AES-256 + headers (-p -mhe=on)"
  if [[ "${ENCRYPT}" -eq 0 ]]; then
    enc_status="disabled (--no-encrypt)"
  fi

  log_info "Using archiver : ${sevenzip_bin} (mode: ${MODE}, level: -mx=${COMPRESSION_LEVEL}, encryption: ${enc_status})"
  log_info "Items included : ${#existing_rel_items[@]} / ${#ITEMS[@]} (${dir_count} folders, ${file_count} files, ${symlink_count} symlinks, ${other_count} other)"
  log_info "Output archive : ${OUTPUT_ARCHIVE}"

  local -a sz_args=(a -t7z -m0=lzma2 "-mx=${COMPRESSION_LEVEL}" -mmt=on)
  if [[ "${ENCRYPT}" -eq 1 ]]; then
    sz_args+=(-mhe=on "-p${ARCHIVE_PASSWORD}")
  fi

  local tar_rc=0 sz_rc=0

  if [[ "${MODE}" == "tar7z" ]]; then
    local tar_inner_name="${archive_basename%.7z}"
    if [[ "${tar_inner_name}" != *.tar ]]; then
      tar_inner_name="${tar_inner_name}.tar"
    fi

    # Archive from / with leading '/' stripped so members are stored safely as
    # var/home/ahsan/... without triggering tar's "Removing leading '/'" warning.
    local -a tar_args=()
    if tar --version 2>/dev/null | grep -q 'GNU tar'; then
      # Quietly ignore live Unix domain sockets (e.g., in .gnupg/.var/.local/.config/.cache)
      tar_args+=(--warning=no-file-ignored)
    fi
    if [[ "${output_inside_target}" -eq 1 ]]; then
      tar_args+=("--exclude=${temp_rel}")
    fi
    tar_args+=(-cf - -C /)

    local -a pipe_rc=()
    set +e
    tar "${tar_args[@]}" -- "${existing_rel_items[@]}" |
      "${sevenzip_bin}" "${sz_args[@]}" "-si${tar_inner_name}" -y -- "${temp_archive}"
    pipe_rc=("${PIPESTATUS[@]}")
    set -e

    tar_rc="${pipe_rc[0]}"
    sz_rc="${pipe_rc[1]}"

    # GNU tar exit codes: 0=ok, 1=some files changed while reading, >=2=fatal
    if [[ "${tar_rc}" -eq 1 ]]; then
      log_warn "tar exited with code 1 (some files changed while being read; e.g., open apps in .cache/.config/.mozilla/.vscode)."
    elif [[ "${tar_rc}" -ge 2 ]]; then
      log_err "tar failed with fatal exit code ${tar_rc}."
      exit "${tar_rc}"
    fi
  else
    log_warn "Running in --raw-7z mode: Unix permissions/ownership are not preserved and symlinks (like .nix-profile or .cache/*) may be dereferenced."
    if [[ "${output_inside_target}" -eq 1 ]]; then
      sz_args+=("-x!${temp_rel}" "-x!${temp_rel}/*")
    fi
    # Run from / with leading '/' stripped so 7z preserves full var/home/ahsan/...
    # paths and avoids basename collisions (e.g., go vs .config/go).
    set +e
    (
      cd / || exit 2
      "${sevenzip_bin}" "${sz_args[@]}" -y -- "${temp_archive}" "${existing_rel_items[@]}"
    )
    sz_rc=$?
    set -e
  fi

  # 7-Zip exit codes: 0=ok, 1=non-fatal warning, >=2=fatal error
  if [[ "${sz_rc}" -eq 1 ]]; then
    log_warn "${sevenzip_bin} completed with warnings (exit code 1). Some files may have been unreadable."
  elif [[ "${sz_rc}" -ne 0 ]]; then
    log_err "${sevenzip_bin} failed with exit code ${sz_rc}."
    exit "${sz_rc}"
  fi

  if [[ "${VERIFY_ARCHIVE}" -eq 1 ]]; then
    log_info "Verifying archive integrity..."
    local -a sz_test_args=(t)
    if [[ "${ENCRYPT}" -eq 1 ]]; then
      sz_test_args+=("-p${ARCHIVE_PASSWORD}")
    fi
    sz_test_args+=(-y -- "${temp_archive}")
    "${sevenzip_bin}" "${sz_test_args[@]}"
  fi

  # Clear password from memory as soon as 7-Zip calls finish
  ARCHIVE_PASSWORD=""

  # Re-check collision just before atomic move
  if [[ -e "${OUTPUT_ARCHIVE}" || -L "${OUTPUT_ARCHIVE}" ]]; then
    log_err "Output path appeared during run; refusing to overwrite: ${OUTPUT_ARCHIVE}"
    exit 1
  fi

  mv -- "${temp_archive}" "${OUTPUT_ARCHIVE}"

  local final_size
  final_size="$(du -h -- "${OUTPUT_ARCHIVE}" | cut -f1)"
  log_info "Done: ${OUTPUT_ARCHIVE} (${final_size})"
}

main "$@"
