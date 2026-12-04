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

Also removes the marked ignis block of this prefix from your shell profile
(blocks of other prefixes stay). IGNIS_PROFILE_FILE overrides the file,
otherwise it is chosen from \$SHELL like the installer does.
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

if [[ "$PREFIX" == *$'\n'* ]] || [[ "$PREFIX" == *$'\r'* ]]; then
  error "The prefix must not contain a newline or carriage return"
  exit 1
fi

# Strips trailing slashes from the prefix and, when the directory exists,
# resolves it to its canonical absolute path, so every spelling of one prefix
# builds and matches the same profile block.
normalize_prefix() {
  local trimmed="$PREFIX" resolved
  PREFIX_TYPED="${PREFIX_TYPED-$PREFIX}"
  while [[ "$trimmed" == */ ]] && [[ "$trimmed" != "/" ]]; do
    trimmed="${trimmed%/}"
  done
  PREFIX_TRIMMED="${PREFIX_TRIMMED-$trimmed}"
  if [[ -d "$trimmed" ]] && resolved="$(cd -P -- "$trimmed" 2>/dev/null && pwd -P)" && [[ -n "$resolved" ]]; then
    trimmed="$resolved"
  fi
  PREFIX="$trimmed"
  if [[ "$PREFIX" == *$'\n'* ]] || [[ "$PREFIX" == *$'\r'* ]]; then
    error "The prefix must not contain a newline or carriage return"
    exit 1
  fi
}

normalize_prefix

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

# Same profile detection as install.sh, except that bash scans every file the
# installer may have written (~/.bashrc and any of the login files), since which
# login file was chosen depends on what existed at install time.
detect_profile() {
  local shell_name
  shell_name="$(basename "${SHELL:-}")"
  PROFILE_FLAVOR="posix"
  # Only the installer's own conf.d/ignis.fish is deleted once it holds no
  # other block.
  PROFILE_OWNED_FILE=""

  case "$shell_name" in
    bash) PROFILE_FILES=("$HOME/.bashrc" "$HOME/.bash_profile" "$HOME/.bash_login" "$HOME/.profile") ;;
    zsh) PROFILE_FILES=("${ZDOTDIR:-$HOME}/.zshrc") ;;
    fish)
      PROFILE_FILES=("$HOME/.config/fish/conf.d/ignis.fish")
      PROFILE_FLAVOR="fish"
      PROFILE_OWNED_FILE="$HOME/.config/fish/conf.d/ignis.fish"
      ;;
    *) PROFILE_FILES=("$HOME/.profile") ;;
  esac

  if [[ -n "${IGNIS_PROFILE_FILE:-}" ]]; then
    PROFILE_FILES=("$IGNIS_PROFILE_FILE")
    PROFILE_OWNED_FILE=""
  fi
}

# Fails when the profile belongs to another user: replacing it would hand the
# file to the user running the uninstaller, e.g. root through IGNIS_PROFILE_FILE.
profile_owner_ok() {
  local real owner
  real="$(readlink -f -- "$1" 2>/dev/null)" || real="$1"
  [[ -n "$real" ]] || real="$1"
  [[ -e "$real" ]] || return 0
  owner="$(ls -nd -- "$real" | awk '{print $3}')"
  [[ -z "$owner" || "$owner" == "$(id -u)" ]]
}

profile_start_mark() { echo "# >>> ignis [$PREFIX] >>>"; }

# Prints $1 with the blocks written under this prefix's other spellings (the
# prefix as typed, or without trailing slashes) rewritten to the canonical
# prefix, so the matching below sees one spelling.
canonical_spelling() {
  IGNIS_AWK_CANON="$PREFIX" IGNIS_AWK_ALIASES="$PREFIX_TYPED"$'\n'"$PREFIX_TRIMMED" awk '
    BEGIN { canon = ENVIRON["IGNIS_AWK_CANON"]; count = split(ENVIRON["IGNIS_AWK_ALIASES"], alias, "\n") }
    {
      for (i = 1; i <= count; i++) {
        if ($0 == "# >>> ignis [" alias[i] "] >>>") $0 = "# >>> ignis [" canon "] >>>"
        else if ($0 == "export IGNIS_STD_PATH=\"" alias[i] "/share/ignis/std\"") $0 = "export IGNIS_STD_PATH=\"" canon "/share/ignis/std\""
        else if ($0 == "set -gx IGNIS_STD_PATH \"" alias[i] "/share/ignis/std\"") $0 = "set -gx IGNIS_STD_PATH \"" canon "/share/ignis/std\""
      }
      print
    }
  ' "$1"
}

# Print $1 without this prefix's block (and the blank lines before it); the
# exit status is 0 when such a block was found and 3 when not. A block with the
# previous installer's unprefixed markers counts as this prefix's when its
# IGNIS_STD_PATH names this prefix; any other block is kept.
strip_profile_block() {
  canonical_spelling "$1" | IGNIS_AWK_START="$(profile_start_mark)" \
    IGNIS_AWK_STD_POSIX="export IGNIS_STD_PATH=\"$PREFIX/share/ignis/std\"" \
    IGNIS_AWK_STD_FISH="set -gx IGNIS_STD_PATH \"$PREFIX/share/ignis/std\"" \
    awk '
    function is_end(line) {
      return line == "# <<< ignis <<<" || (index(line, "# <<< ignis [") == 1 && substr(line, length(line) - 4) == "] <<<")
    }
    function flush_pending(   i) { for (i = 0; i < pending; i++) print ""; pending = 0 }
    BEGIN {
      start = ENVIRON["IGNIS_AWK_START"]
      std_posix = ENVIRON["IGNIS_AWK_STD_POSIX"]
      std_fish = ENVIRON["IGNIS_AWK_STD_FISH"]
    }
    buffering {
      buffer = buffer $0 "\n"
      if ($0 == std_posix || $0 == std_fish) ours = 1
      if (is_end($0)) {
        buffering = 0
        if (ours) { found = 1; pending = 0 } else { flush_pending(); printf "%s", buffer }
      }
      next
    }
    $0 == start { skip = 1; found = 1; pending = 0; next }
    skip { if (is_end($0)) skip = 0; next }
    $0 == "# >>> ignis >>>" { buffering = 1; ours = 0; buffer = $0 "\n"; next }
    $0 == "" { pending++; next }
    { flush_pending(); print }
    END { if (buffering) printf "%s", buffer; flush_pending(); exit found ? 0 : 3 }
  '
}

profile_markers_balanced() {
  awk '
    function is_start(line) {
      return line == "# >>> ignis >>>" || (index(line, "# >>> ignis [") == 1 && substr(line, length(line) - 4) == "] >>>")
    }
    function is_end(line) {
      return line == "# <<< ignis <<<" || (index(line, "# <<< ignis [") == 1 && substr(line, length(line) - 4) == "] <<<")
    }
    is_start($0) { if (open) bad = 1; open = 1; next }
    is_end($0) { if (!open) bad = 1; open = 0; next }
    END { exit (bad || open) ? 1 : 0 }
  ' "$1"
}

# Names (one per line) the prefix of every ignis block in $1 that is not this
# prefix's: a block with another prefix's markers, or a block with the previous
# installer's unprefixed markers that does not name this prefix. A legacy block
# is attributed through its IGNIS_STD_PATH line, "(unknown)" without one.
foreign_profile_blocks() {
  canonical_spelling "$1" | IGNIS_AWK_START="$(profile_start_mark)" \
    IGNIS_AWK_STD_POSIX="export IGNIS_STD_PATH=\"$PREFIX/share/ignis/std\"" \
    IGNIS_AWK_STD_FISH="set -gx IGNIS_STD_PATH \"$PREFIX/share/ignis/std\"" \
    awk '
    function is_end(line) {
      return line == "# <<< ignis <<<" || (index(line, "# <<< ignis [") == 1 && substr(line, length(line) - 4) == "] <<<")
    }
    function std_prefix(line,   value) {
      if (index(line, "export IGNIS_STD_PATH=\"") == 1) value = substr(line, 24)
      else if (index(line, "set -gx IGNIS_STD_PATH \"") == 1) value = substr(line, 25)
      else return ""
      sub(/"$/, "", value)
      sub(/\/share\/ignis\/std$/, "", value)
      return value
    }
    BEGIN {
      start = ENVIRON["IGNIS_AWK_START"]
      std_posix = ENVIRON["IGNIS_AWK_STD_POSIX"]
      std_fish = ENVIRON["IGNIS_AWK_STD_FISH"]
    }
    buffering {
      if ($0 == std_posix || $0 == std_fish) ours = 1
      if (std_prefix($0) != "") named = std_prefix($0)
      if (is_end($0)) {
        buffering = 0
        if (!ours) print (named == "" ? "(unknown)" : named)
      }
      next
    }
    $0 == start { skip = 1; next }
    skip { if (is_end($0)) skip = 0; next }
    $0 == "# >>> ignis >>>" { buffering = 1; ours = 0; named = ""; next }
    index($0, "# >>> ignis [") == 1 && substr($0, length($0) - 4) == "] >>>" {
      print substr($0, 14, length($0) - 18); skip = 1; next
    }
  '
}

# Warns, naming the profile and the block's prefix, about each ignis block in
# $1 that this run leaves alone.
warn_foreign_blocks() {
  local file="$1" other
  [[ -f "$file" ]] || return 0
  while IFS= read -r other; do
    warn "$file also holds an ignis block for prefix $other: leaving it alone"
  done < <(foreign_profile_blocks "$file")
}

# Whether profile $1 holds this prefix's block.
profile_has_block() {
  [[ -f "$1" ]] && strip_profile_block "$1" >/dev/null
}

# Profiles (of PROFILE_FILES) that hold this prefix's block, in PROFILE_WITH_BLOCK.
find_profile_blocks() {
  detect_profile
  PROFILE_WITH_BLOCK=()
  local file
  for file in "${PROFILE_FILES[@]}"; do
    if profile_has_block "$file"; then
      PROFILE_WITH_BLOCK+=("$file")
    fi
  done
}

# Running as root through sudo: root's profile is not the user's, never edited.
profile_skipped_for_sudo() {
  [[ -z "${IGNIS_PROFILE_FILE:-}" ]] && [[ ${EUID:-$(id -u)} -eq 0 ]] && [[ -n "${SUDO_USER:-}" ]]
}

# Replaces the profile with the content of $2 without truncating it in place:
# the new text is written next to the real file (a symlinked profile keeps its
# link), starts as a copy of the old file so it keeps its mode (and owner, for
# root), and is renamed over it. A failed step leaves the original untouched.
write_profile_atomically() {
  local target="$1"
  local content_file="$2"
  local real
  real="$(readlink -f -- "$target" 2>/dev/null)" || real="$target"
  [[ -n "$real" ]] || real="$target"

  local tmp
  tmp="$(mktemp "$(dirname -- "$real")/.ignis-profile.XXXXXX")" || return 1
  if [[ -e "$real" ]] && ! cp -p -- "$real" "$tmp"; then
    rm -f "$tmp"
    return 1
  fi
  if ! cat "$content_file" > "$tmp"; then
    rm -f "$tmp"
    return 1
  fi
  if ! mv -f -- "$tmp" "$real"; then
    rm -f "$tmp"
    return 1
  fi
}

remove_profile_block_from() {
  local file="$1"

  if ! profile_owner_ok "$file"; then
    warn "$file is owned by another user: not editing it; remove the ignis block for '$PREFIX' by hand"
    return 0
  fi

  if ! profile_markers_balanced "$file"; then
    warn "$file has an unbalanced ignis marker: leaving it untouched"
    return 0
  fi

  if [[ "$DRY_RUN" == "true" ]]; then
    echo "[DRY-RUN] remove the ignis block from $file"
    return 0
  fi

  warn_foreign_blocks "$file"

  local tmp_profile
  tmp_profile="$(mktemp)"
  strip_profile_block "$file" > "$tmp_profile" || true
  if [[ -n "$PROFILE_OWNED_FILE" ]] && [[ "$file" == "$PROFILE_OWNED_FILE" ]] && ! grep -q '[^[:space:]]' "$tmp_profile"; then
    rm -f "$file"
  elif ! write_profile_atomically "$file" "$tmp_profile"; then
    rm -f "$tmp_profile"
    warn "Could not update $file; remove the ignis block by hand"
    return 0
  fi
  rm -f "$tmp_profile"
  info "Removed the ignis block from $file"
}

remove_profile_block() {
  if profile_skipped_for_sudo; then
    warn "Running as root through sudo: not editing a shell profile"
    echo "Remove the '# >>> ignis [$PREFIX] >>>' ... '# <<< ignis [$PREFIX] <<<' block from your own profile by hand." >&2
    return 0
  fi

  local file
  for file in "${PROFILE_WITH_BLOCK[@]+"${PROFILE_WITH_BLOCK[@]}"}"; do
    remove_profile_block_from "$file"
  done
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

  find_profile_blocks
  if ! profile_skipped_for_sudo; then
    local profile_with_block
    for profile_with_block in "${PROFILE_WITH_BLOCK[@]+"${PROFILE_WITH_BLOCK[@]}"}"; do
      installed+=("the ignis block in $profile_with_block")
    done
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
