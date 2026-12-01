#!/usr/bin/env bash

set -euo pipefail

DEFAULT_PREFIX="/usr/local"
APP_NAME="ignis"

if [[ -t 1 ]]; then
  RED='\033[0;31m'
  GREEN='\033[0;32m'
  YELLOW='\033[1;33m'
  BLUE='\033[0;34m'
  NC='\033[0m'
else
  RED=''
  GREEN=''
  YELLOW=''
  BLUE=''
  NC=''
fi

DRY_RUN=false
FORCE=false
PREFIX="$DEFAULT_PREFIX"
PROFILE_START_MARK="# >>> ignis >>>"
PROFILE_END_MARK="# <<< ignis <<<"

info() { echo -e "${GREEN}[INFO]${NC} $1" >&2; }
warn() { echo -e "${YELLOW}[WARN]${NC} $1" >&2; }
error() { echo -e "${RED}[ERROR]${NC} $1" >&2; }
step() { echo -e "${BLUE}==>${NC} $1" >&2; }

usage() {
  cat << EOF
Usage: $0 [OPTIONS]

Uninstall Ignis from your Linux system.

OPTIONS:
  --prefix PATH   Installation prefix (default: $DEFAULT_PREFIX)
  --force         Skip confirmation prompt
  --dry-run       Show what would be removed without changing files
  --help          Show this help message

Also removes the marked ignis block from your shell profile (IGNIS_PROFILE_FILE
overrides the file, otherwise it is chosen from \$SHELL like the installer does).
EOF
  exit 1
}

while [[ $# -gt 0 ]]; do
  case $1 in
    --prefix)
      PREFIX="$2"
      shift 2
      ;;
    --force|-f)
      FORCE=true
      shift
      ;;
    --dry-run)
      DRY_RUN=true
      shift
      ;;
    --help|-h)
      usage
      ;;
    *)
      error "Unknown option: $1"
      usage
      ;;
  esac
done

check_prefix_writable() {
  if [[ "$DRY_RUN" == "true" ]]; then
    return 0
  fi

  local test_dir="$PREFIX/.ignis_write_test_$$"
  if mkdir -p "$test_dir" 2>/dev/null; then
    rm -rf "$test_dir" 2>/dev/null || true
    return 0
  fi

  rm -rf "$test_dir" 2>/dev/null || true

  if [[ $EUID -ne 0 ]]; then
    error "Prefix '$PREFIX' is not writable"
    echo "Try: sudo $0 --prefix $PREFIX"
    exit 1
  fi
}

rm_safe() {
  local path="$1"

  if [[ ! -e "$path" ]]; then
    return
  fi

  if [[ "$DRY_RUN" == "true" ]]; then
    echo "[DRY-RUN] rm -f $path"
  else
    rm -f "$path"
    info "Removed: $path"
  fi
}

rm_rf_safe() {
  local path="$1"

  if [[ ! -e "$path" ]]; then
    return
  fi

  if [[ "$DRY_RUN" == "true" ]]; then
    echo "[DRY-RUN] rm -rf $path"
  else
    rm -rf "$path"
    info "Removed: $path"
  fi
}

rmdir_safe() {
  local path="$1"

  if [[ "$DRY_RUN" == "true" ]]; then
    echo "[DRY-RUN] rmdir $path (if empty)"
  else
    rmdir "$path" 2>/dev/null || true
  fi
}

# Same profile detection as install.sh.
detect_profile() {
  local shell_name
  shell_name="$(basename "${SHELL:-}")"
  PROFILE_FLAVOR="posix"
  # Only the installer's own conf.d/ignis.fish is written or deleted whole;
  # any other profile gets just its marked block replaced or removed.
  PROFILE_OWNED="false"

  case "$shell_name" in
    bash) PROFILE_FILE="$HOME/.bashrc" ;;
    zsh) PROFILE_FILE="${ZDOTDIR:-$HOME}/.zshrc" ;;
    fish)
      PROFILE_FILE="$HOME/.config/fish/conf.d/ignis.fish"
      PROFILE_FLAVOR="fish"
      PROFILE_OWNED="true"
      ;;
    *) PROFILE_FILE="$HOME/.profile" ;;
  esac

  if [[ -n "${IGNIS_PROFILE_FILE:-}" ]]; then
    PROFILE_FILE="$IGNIS_PROFILE_FILE"
    PROFILE_OWNED="false"
  fi
}

profile_markers_balanced() {
  awk -v start="$PROFILE_START_MARK" -v end="$PROFILE_END_MARK" '
    $0 == start { if (open) bad = 1; open = 1; next }
    $0 == end { if (!open) bad = 1; open = 0; next }
    END { exit (bad || open) ? 1 : 0 }
  ' "$1"
}

# Whether the profile holds an ignis block we would act on.
profile_has_block() {
  detect_profile
  [[ -f "$PROFILE_FILE" ]] && grep -qxF "$PROFILE_START_MARK" "$PROFILE_FILE"
}

# Running as root through sudo: root's profile is not the user's, never edited.
profile_skipped_for_sudo() {
  [[ -z "${IGNIS_PROFILE_FILE:-}" ]] && [[ ${EUID:-$(id -u)} -eq 0 ]] && [[ -n "${SUDO_USER:-}" ]]
}

# Replaces the profile with the content of $2 without truncating it in place:
# the new text is written next to the real file (a symlinked profile keeps its
# link), takes the old file's mode, and is renamed over it. A failed write
# leaves the original profile untouched.
write_profile_atomically() {
  local target="$1"
  local content_file="$2"
  local real
  real="$(readlink -f -- "$target" 2>/dev/null)" || real="$target"
  [[ -n "$real" ]] || real="$target"

  local tmp
  tmp="$(mktemp "$(dirname -- "$real")/.ignis-profile.XXXXXX")" || return 1
  if ! cat "$content_file" > "$tmp"; then
    rm -f "$tmp"
    return 1
  fi
  if [[ -e "$real" ]]; then
    chmod --reference="$real" "$tmp" 2>/dev/null || true
  fi
  if ! mv -f -- "$tmp" "$real"; then
    rm -f "$tmp"
    return 1
  fi
}

remove_profile_block() {
  if profile_skipped_for_sudo; then
    warn "Running as root through sudo: not editing a shell profile"
    echo "Remove the '$PROFILE_START_MARK' ... '$PROFILE_END_MARK' block from your own profile by hand." >&2
    return 0
  fi

  if ! profile_has_block; then
    return 0
  fi

  if [[ "$PROFILE_OWNED" != "true" ]] && ! profile_markers_balanced "$PROFILE_FILE"; then
    warn "$PROFILE_FILE has an unbalanced ignis marker: leaving it untouched"
    return 0
  fi

  if [[ "$DRY_RUN" == "true" ]]; then
    echo "[DRY-RUN] remove the ignis block from $PROFILE_FILE"
    return 0
  fi

  if [[ "$PROFILE_OWNED" == "true" ]]; then
    rm -f "$PROFILE_FILE"
  else
    local tmp_profile
    tmp_profile="$(mktemp)"
    awk -v start="$PROFILE_START_MARK" -v end="$PROFILE_END_MARK" '
      $0 == start { skip = 1; pending = 0; next }
      skip && $0 == end { skip = 0; next }
      skip { next }
      $0 == "" { pending++; next }
      { for (i = 0; i < pending; i++) print ""; pending = 0; print }
      END { for (i = 0; i < pending; i++) print "" }
    ' "$PROFILE_FILE" > "$tmp_profile"
    if ! write_profile_atomically "$PROFILE_FILE" "$tmp_profile"; then
      rm -f "$tmp_profile"
      warn "Could not update $PROFILE_FILE; remove the ignis block by hand"
      return 0
    fi
    rm -f "$tmp_profile"
  fi
  info "Removed the ignis block from $PROFILE_FILE"
}

main() {
  echo
  echo "  ======================================"
  echo "       Ignis Linux Uninstaller"
  echo "  ======================================"
  echo

  check_prefix_writable

  local installed=()
  [[ -f "$PREFIX/bin/$APP_NAME" ]] && installed+=("$PREFIX/bin/$APP_NAME")
  [[ -f "$PREFIX/lib/ignis/ignis-bin" ]] && installed+=("$PREFIX/lib/ignis/ignis-bin")
  [[ -d "$PREFIX/share/ignis/std" ]] && installed+=("$PREFIX/share/ignis/std")

  if ! profile_skipped_for_sudo && profile_has_block; then
    installed+=("the ignis block in $PROFILE_FILE")
  fi

  if [[ ${#installed[@]} -eq 0 ]]; then
    error "No Ignis installation found under '$PREFIX'"
    exit 1
  fi

  info "Found installation files:"
  for item in "${installed[@]}"; do
    echo "  - $item"
  done
  echo

  if [[ "$FORCE" == "false" ]] && [[ -t 0 ]]; then
    read -r -p "Proceed with uninstall? [y/N] " reply
    if [[ ! "$reply" =~ ^[Yy]$ ]]; then
      info "Uninstall cancelled"
      exit 0
    fi
  fi

  step "Removing files"
  rm_safe "$PREFIX/bin/$APP_NAME"
  # Wrapper-era layout: only the binary in lib/ignis is ours.
  rm_safe "$PREFIX/lib/ignis/ignis-bin"
  rm_rf_safe "$PREFIX/share/ignis/std"

  remove_profile_block

  rmdir_safe "$PREFIX/lib/ignis"
  rmdir_safe "$PREFIX/share/ignis"
  rmdir_safe "$PREFIX/lib"
  rmdir_safe "$PREFIX/share"

  echo
  if [[ "$DRY_RUN" == "true" ]]; then
    info "Dry-run completed. No files were changed."
  else
    info "Ignis uninstalled successfully"
  fi
}

main "$@"
