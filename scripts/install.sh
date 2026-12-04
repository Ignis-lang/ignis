#!/usr/bin/env bash

set -euo pipefail

REPO_URL="https://github.com/Ignis-lang/ignis"
DEFAULT_PREFIX="/usr/local"

SCRIPT_PATH="${BASH_SOURCE[0]:-}"
if [[ -n "$SCRIPT_PATH" ]] && [[ -f "$SCRIPT_PATH" ]] && [[ "$SCRIPT_PATH" != /dev/fd/* ]] && [[ "$SCRIPT_PATH" != /proc/self/fd/* ]]; then
  SCRIPT_DIR="$(cd "$(dirname "$SCRIPT_PATH")" && pwd)"
  PROJECT_ROOT="$(dirname "$SCRIPT_DIR")"
  REMOTE_MODE=false
else
  SCRIPT_DIR=""
  PROJECT_ROOT=""
  REMOTE_MODE=true
fi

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
PREFIX="$DEFAULT_PREFIX"
VERSION="latest"
BUILD_FROM_SOURCE=false
MODIFY_PATH=true
PROFILE_UPDATED=()
PROFILE_SKIPPED=()
PROFILE_STATE=""

info() { echo -e "${GREEN}[INFO]${NC} $1" >&2; }
warn() { echo -e "${YELLOW}[WARN]${NC} $1" >&2; }
error() { echo -e "${RED}[ERROR]${NC} $1" >&2; }
step() { echo -e "${BLUE}==>${NC} $1" >&2; }

usage() {
  cat << EOF
Usage: $0 [OPTIONS]

Install Ignis on Linux.

OPTIONS:
  --prefix PATH       Installation prefix (default: $DEFAULT_PREFIX)
  --version VERSION   Install a specific version tag (example: v0.3.0)
  --build             Build from source (the committed C seed, then the compiler
                      sources) instead of downloading a release artifact
  --no-modify-path    Do not edit the shell profile; print the lines to add instead
  --dry-run           Show what would be done without changing files
  --help              Show this help message

ENVIRONMENT:
  IGNIS_INSTALL_PACKAGE_DIR  Install from this extracted package directory
                             (holding 'ignis' and 'std/') instead of downloading
  IGNIS_PROFILE_FILE         Shell profile file to edit (default, chosen from \$SHELL:
                             bash ~/.bashrc and its login file, the first of
                             ~/.bash_profile, ~/.bash_login, ~/.profile; zsh
                             \$ZDOTDIR/.zshrc; fish ~/.config/fish/conf.d/ignis.fish;
                             otherwise ~/.profile)

By default the installer appends one marked block per prefix to your shell
profile that exports IGNIS_STD_PATH and IGNIS_HOME and puts PREFIX/bin on PATH;
re-running replaces that prefix's block, another prefix's block is kept. The
compiler also finds the std next to its binary without any profile.

EXAMPLES:
  # Install latest release to /usr/local
  curl -fsSL $REPO_URL/raw/main/scripts/install.sh | sudo bash

  # Install latest release to ~/.local
  curl -fsSL $REPO_URL/raw/main/scripts/install.sh | bash -s -- --prefix ~/.local

  # Build from source
  curl -fsSL $REPO_URL/raw/main/scripts/install.sh | bash -s -- --build
EOF
  exit 1
}

while [[ $# -gt 0 ]]; do
  case $1 in
    --prefix)
      PREFIX="$2"
      shift 2
      ;;
    --version)
      VERSION="$2"
      shift 2
      ;;
    --build)
      BUILD_FROM_SOURCE=true
      shift
      ;;
    --no-modify-path)
      MODIFY_PATH=false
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

normalize_version() {
  local input="$1"
  if [[ "$input" == "latest" ]]; then
    echo "latest"
  elif [[ "$input" == v* ]]; then
    echo "$input"
  else
    echo "v$input"
  fi
}

detect_arch() {
  local arch
  arch="$(uname -m)"

  case "$arch" in
    x86_64|amd64)
      echo "linux-amd64"
      ;;
    *)
      error "Unsupported architecture: $arch"
      error "This installer currently supports Linux amd64 artifacts only."
      exit 1
      ;;
  esac
}

detect_os() {
  local os
  os="$(uname -s)"

  case "$os" in
    Linux)
      return 0
      ;;
    *)
      error "Unsupported operating system: $os"
      exit 1
      ;;
  esac
}

download() {
  local url="$1"
  local output="$2"

  if command -v curl >/dev/null 2>&1; then
    curl -fsSL "$url" -o "$output"
  elif command -v wget >/dev/null 2>&1; then
    wget -q "$url" -O "$output"
  else
    error "Neither curl nor wget is installed"
    exit 1
  fi
}

check_requirements() {
  local missing=()

  if ! command -v gcc >/dev/null 2>&1; then
    missing+=("gcc")
  fi
  if ! command -v ar >/dev/null 2>&1; then
    missing+=("ar")
  fi
  if ! command -v make >/dev/null 2>&1; then
    missing+=("make")
  fi

  if [[ "$BUILD_FROM_SOURCE" == "true" ]]; then
    if ! command -v xz >/dev/null 2>&1; then
      missing+=("xz")
    fi
    if ! command -v sha256sum >/dev/null 2>&1; then
      missing+=("sha256sum")
    fi
    if ! command -v git >/dev/null 2>&1; then
      missing+=("git")
    fi
  else
    if ! command -v tar >/dev/null 2>&1; then
      missing+=("tar")
    fi
    if ! command -v sha256sum >/dev/null 2>&1; then
      missing+=("sha256sum")
    fi
    if ! command -v curl >/dev/null 2>&1 && ! command -v wget >/dev/null 2>&1; then
      missing+=("curl-or-wget")
    fi
  fi

  if [[ ${#missing[@]} -gt 0 ]]; then
    error "Missing required tools: ${missing[*]}"
    exit 1
  fi
}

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
    error "Installation prefix '$PREFIX' is not writable"
    echo "Try: sudo $0 --prefix $PREFIX"
    echo "Or : $0 --prefix ~/.local"
    exit 1
  fi
}

mkdir_safe() {
  if [[ "$DRY_RUN" == "true" ]]; then
    echo "[DRY-RUN] mkdir -p $1"
  else
    mkdir -p "$1"
  fi
}

cp_safe() {
  if [[ "$DRY_RUN" == "true" ]]; then
    echo "[DRY-RUN] cp $1 $2"
  else
    cp "$1" "$2"
  fi
}

get_latest_version() {
  local api_url="https://api.github.com/repos/Ignis-lang/ignis/releases/latest"
  local tag=""

  if command -v curl >/dev/null 2>&1; then
    tag="$(curl -fsSL "$api_url" | grep '"tag_name"' | sed -E 's/.*"([^"]+)".*/\1/')"
  elif command -v wget >/dev/null 2>&1; then
    tag="$(wget -qO- "$api_url" | grep '"tag_name"' | sed -E 's/.*"([^"]+)".*/\1/')"
  fi

  if [[ -z "$tag" ]]; then
    error "Failed to fetch latest release version"
    exit 1
  fi

  echo "$tag"
}

download_release() {
  local arch="$1"
  local version_tag="$2"
  local tmp_dir="$3"

  local tar_name="ignis-${arch}.tar.gz"
  local checksum_name="${tar_name}.sha256"
  local release_base="$REPO_URL/releases/download/$version_tag"

  local tar_url="$release_base/$tar_name"
  local checksum_url="$release_base/$checksum_name"

  local tar_path="$tmp_dir/$tar_name"
  local checksum_path="$tmp_dir/$checksum_name"

  step "Downloading Ignis $version_tag ($arch)..."
  if [[ "$DRY_RUN" == "true" ]]; then
    echo "[DRY-RUN] download $tar_url"
    echo "[DRY-RUN] download $checksum_url"
    return 0
  fi

  download "$tar_url" "$tar_path"
  download "$checksum_url" "$checksum_path"

  step "Verifying checksum..."
  (
    cd "$tmp_dir"
    sha256sum -c "$checksum_name" >/dev/null
  )
  info "Checksum OK"

  mkdir -p "$tmp_dir/pkg"
  tar -xzf "$tar_path" -C "$tmp_dir/pkg"
}

# Compile the compiler project ($1) with $2 into $3/ignis, the way
# scripts/bootstrap.sh builds a stage. The project directory is passed rather
# than ignis/main.ign, which would be compiled on its own without ignis.toml,
# and `--out-dir` keeps the emitted C and object file inside the stage
# directory.
compile_compiler_stage() {
  local repo_dir="$1"
  local compiler="$2"
  local stage_dir="$3"

  mkdir -p "$stage_dir"

  if ! (
    cd "$stage_dir"
    IGNIS_STD_PATH="$repo_dir/std" "$compiler" "$repo_dir" --out-dir "$stage_dir/out" -o "$stage_dir/ignis" >"$stage_dir/log.txt" 2>&1
  ) || [[ ! -x "$stage_dir/ignis" ]]; then
    error "Compiling the compiler sources with $compiler failed:"
    tail -n 20 "$stage_dir/log.txt" >&2
    exit 1
  fi
}

# Build the compiler from the C seed committed under bootstrap/seed, with no
# prebuilt compiler: the seed gives a stage0, stage0 compiles the checked-out
# sources into stage1, and stage1 compiles them again into stage2, which is the
# binary a release ships.
build_from_source() {
  local tmp_dir="$1"
  local version_tag="$2"
  local repo_dir="$tmp_dir/ignis"

  if [[ -n "$PROJECT_ROOT" ]] && [[ -f "$PROJECT_ROOT/bootstrap/seed/manifest.json" ]]; then
    repo_dir="$PROJECT_ROOT"
    info "Using local repository at $repo_dir"
  else
    step "Cloning repository..."
    if [[ "$DRY_RUN" == "true" ]]; then
      echo "[DRY-RUN] git clone $REPO_URL.git $repo_dir"
      return 0
    fi

    git clone --depth 1 "$REPO_URL.git" "$repo_dir"

    if [[ "$version_tag" != "latest" ]]; then
      (
        cd "$repo_dir"
        git fetch --depth 1 origin "tag" "$version_tag"
        git checkout "$version_tag"
      )
    fi
  fi

  local build_dir="$tmp_dir/bootstrap"
  local stage0="$build_dir/stage0/ignis"

  if [[ ! -f "$repo_dir/bootstrap/seed/manifest.json" ]]; then
    error "No C seed at $repo_dir/bootstrap/seed: $version_tag cannot be built from source by this installer"
    error "Install the release archive instead (omit --build)"
    exit 1
  fi

  step "Building Ignis from the C seed (this takes several minutes)..."
  if [[ "$DRY_RUN" == "true" ]]; then
    echo "[DRY-RUN] $repo_dir/scripts/build_from_seed.sh --seed $repo_dir/bootstrap/seed -o $stage0"
    echo "[DRY-RUN] compile $repo_dir/ignis/main.ign with stage0 -> $build_dir/stage1/ignis"
    echo "[DRY-RUN] compile $repo_dir/ignis/main.ign with stage1 -> $build_dir/stage2/ignis"
    return 0
  fi

  "$repo_dir/scripts/build_from_seed.sh" --seed "$repo_dir/bootstrap/seed" -o "$stage0" >/dev/null

  if [[ ! -f "$stage0" ]] || [[ ! -x "$stage0" ]]; then
    error "The C seed build produced no executable at $stage0"
    exit 1
  fi

  step "Compiling the compiler sources with the seed compiler (stage1)..."
  compile_compiler_stage "$repo_dir" "$stage0" "$build_dir/stage1"

  step "Compiling the compiler sources with stage1 (stage2)..."
  compile_compiler_stage "$repo_dir" "$build_dir/stage1/ignis" "$build_dir/stage2"

  mkdir -p "$tmp_dir/pkg"
  cp "$build_dir/stage2/ignis" "$tmp_dir/pkg/ignis"
  cp -r "$repo_dir/std" "$tmp_dir/pkg/std"
}

install_files() {
  local source_dir="$1"

  if [[ "$DRY_RUN" == "true" ]]; then
    step "Installing to $PREFIX"
    echo "[DRY-RUN] install -m 755 $source_dir/ignis $PREFIX/bin/ignis"
    echo "[DRY-RUN] cp -r $source_dir/std $PREFIX/share/ignis/std"
    if [[ -f "$PREFIX/lib/ignis/ignis-bin" ]]; then
      echo "[DRY-RUN] rm -f $PREFIX/lib/ignis/ignis-bin (wrapper-era layout)"
    fi
    return 0
  fi

  if [[ ! -f "$source_dir/ignis" ]]; then
    error "Binary not found: $source_dir/ignis"
    exit 1
  fi

  if [[ ! -d "$source_dir/std" ]]; then
    error "Standard library not found: $source_dir/std"
    exit 1
  fi

  step "Installing to $PREFIX"

  mkdir_safe "$PREFIX/bin"
  mkdir_safe "$PREFIX/share/ignis"

  # The compiler finds PREFIX/share/ignis/std next to itself; no wrapper needed.
  # `install` replaces the file instead of writing into a running binary.
  install -m 755 "$source_dir/ignis" "$PREFIX/bin/ignis"
  rm -rf "$PREFIX/share/ignis/std"
  cp -r "$source_dir/std" "$PREFIX/share/ignis/std"

  # Older installs put the binary in lib/ignis behind a wrapper script. It goes
  # only once the new binary is in place, so a failed install keeps the old one,
  # and only the binary goes: anything else in lib/ignis is not ours.
  if [[ -f "$PREFIX/lib/ignis/ignis-bin" ]]; then
    info "Removing the previous wrapper layout: $PREFIX/lib/ignis/ignis-bin"
    rm -f "$PREFIX/lib/ignis/ignis-bin"
    rmdir "$PREFIX/lib/ignis" 2>/dev/null || true
  fi
}

# The profile files the installer edits (PROFILE_FILES) and the shell flavor of
# their content ("fish" or "posix"). IGNIS_PROFILE_FILE overrides the files.
# A bash login shell reads the first of ~/.bash_profile, ~/.bash_login and
# ~/.profile instead of ~/.bashrc, so bash gets the block in both.
detect_profile() {
  local shell_name
  shell_name="$(basename "${SHELL:-}")"
  PROFILE_FLAVOR="posix"
  # Only the installer's own conf.d/ignis.fish is deleted by the uninstaller
  # once it holds no other block.
  PROFILE_OWNED_FILE=""

  case "$shell_name" in
    bash)
      local login_file="$HOME/.profile" candidate
      for candidate in "$HOME/.bash_profile" "$HOME/.bash_login" "$HOME/.profile"; do
        if [[ -e "$candidate" ]]; then
          login_file="$candidate"
          break
        fi
      done
      PROFILE_FILES=("$HOME/.bashrc" "$login_file")
      ;;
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

# Fails when the profile (or, for a file that does not exist yet and a root
# user, its directory) belongs to another user: replacing it would hand the
# file to the installing user, e.g. root through IGNIS_PROFILE_FILE.
profile_owner_ok() {
  local real owner
  real="$(readlink -f -- "$1" 2>/dev/null)" || real="$1"
  [[ -n "$real" ]] || real="$1"
  if [[ ! -e "$real" ]]; then
    [[ ${EUID:-$(id -u)} -eq 0 ]] || return 0
    real="$(dirname -- "$real")"
    [[ -e "$real" ]] || return 0
  fi
  owner="$(ls -nd -- "$real" | awk '{print $3}')"
  [[ -z "$owner" || "$owner" == "$(id -u)" ]]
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

# One block per install prefix: the markers name the prefix, so installing a
# second prefix adds a block and uninstalling one prefix removes only its own.
profile_start_mark() { echo "# >>> ignis [$PREFIX] >>>"; }
profile_end_mark() { echo "# <<< ignis [$PREFIX] <<<"; }

profile_block() {
  local bin_dir="$PREFIX/bin"
  local home_dir="$PREFIX/share/ignis"
  local std_dir="$PREFIX/share/ignis/std"

  profile_start_mark
  if [[ "$PROFILE_FLAVOR" == "fish" ]]; then
    echo "set -gx IGNIS_STD_PATH \"$std_dir\""
    echo "set -gx IGNIS_HOME \"$home_dir\""
    echo "fish_add_path \"$bin_dir\""
  else
    echo "export IGNIS_STD_PATH=\"$std_dir\""
    echo "export IGNIS_HOME=\"$home_dir\""
    echo "case \":\$PATH:\" in *\":$bin_dir:\"*) ;; *) export PATH=\"$bin_dir:\$PATH\" ;; esac"
  fi
  profile_end_mark
}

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

# Print $1 without this prefix's block (and the blank lines before it). A block
# with the previous installer's unprefixed markers counts as this prefix's when
# its IGNIS_STD_PATH names this prefix; any other block is kept.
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
        if (ours) { pending = 0 } else { flush_pending(); printf "%s", buffer }
      }
      next
    }
    $0 == start { skip = 1; pending = 0; next }
    skip { if (is_end($0)) skip = 0; next }
    $0 == "# >>> ignis >>>" { buffering = 1; ours = 0; buffer = $0 "\n"; next }
    $0 == "" { pending++; next }
    { flush_pending(); print }
    END { if (buffering) printf "%s", buffer; flush_pending() }
  '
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

print_manual_profile_lines() {
  echo "Add these lines to your shell profile:" >&2
  profile_block | sed 's/^/  /' >&2
}

# Succeeds when $1 has no ignis markers or every start marker is followed by
# an end marker. An unbalanced file is never rewritten: stripping it would
# delete everything after a stray start marker.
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

# Prints why profile $1 must not be edited (and succeeds), or fails when it
# can be edited.
profile_edit_blocker() {
  if ! profile_owner_ok "$1"; then
    echo "$1 is owned by another user: not editing it (the installer will not change its owner)"
    return 0
  fi
  if [[ -f "$1" ]] && ! profile_markers_balanced "$1"; then
    echo "$1 has an unbalanced ignis marker: not editing it"
    return 0
  fi
  return 1
}

# Writes this prefix's block into profile $1 (replacing its previous block).
# On success appends to PROFILE_UPDATED; when the file cannot be edited safely
# it warns and appends to PROFILE_SKIPPED, never aborting the install.
update_profile_file() {
  local file="$1"

  local blocker
  if blocker="$(profile_edit_blocker "$file")"; then
    warn "$blocker"
    PROFILE_SKIPPED+=("$file")
    return 0
  fi

  warn_foreign_blocks "$file"

  if ! mkdir -p "$(dirname -- "$file")" 2>/dev/null; then
    warn "Could not update $file; it was left unchanged"
    PROFILE_SKIPPED+=("$file")
    return 0
  fi

  local tmp_profile
  tmp_profile="$(mktemp)"
  if [[ -f "$file" ]]; then
    strip_profile_block "$file" > "$tmp_profile"
  fi
  if [[ -s "$tmp_profile" ]]; then
    echo >> "$tmp_profile"
  fi
  profile_block >> "$tmp_profile"
  if ! write_profile_atomically "$file" "$tmp_profile"; then
    rm -f "$tmp_profile"
    warn "Could not update $file; it was left unchanged"
    PROFILE_SKIPPED+=("$file")
    return 0
  fi
  rm -f "$tmp_profile"
  PROFILE_UPDATED+=("$file")
}

# Sets PROFILE_STATE to "updated" (every profile written), "manual" (the user
# adds the lines, at least for some profile) or "unsafe" (the prefix cannot be
# quoted safely, nothing is printed or written).
update_profile() {
  detect_profile
  PROFILE_UPDATED=()
  PROFILE_SKIPPED=()

  if [[ "$PREFIX" == *[\"\$\`\\]* ]]; then
    warn "The prefix contains \", \$, \` or \\: not editing the shell profile"
    warn "Set IGNIS_STD_PATH, IGNIS_HOME and PATH yourself, or install under a plainer prefix"
    PROFILE_STATE="unsafe"
    return 0
  fi

  if [[ "$MODIFY_PATH" == "false" ]]; then
    PROFILE_STATE="manual"
  elif [[ -z "${IGNIS_PROFILE_FILE:-}" ]] && [[ ${EUID:-$(id -u)} -eq 0 ]] && [[ -n "${SUDO_USER:-}" ]]; then
    warn "Running as root through sudo: not editing root's shell profile"
    PROFILE_STATE="manual"
  fi

  if [[ "$PROFILE_STATE" == "manual" ]]; then
    if [[ "$DRY_RUN" == "true" ]]; then
      print_manual_profile_lines
    fi
    return 0
  fi

  if [[ "$DRY_RUN" == "true" ]]; then
    local dry_file dry_blocker dry_blocked=false
    for dry_file in "${PROFILE_FILES[@]}"; do
      if dry_blocker="$(profile_edit_blocker "$dry_file")"; then
        warn "$dry_blocker"
        dry_blocked=true
        continue
      fi
      warn_foreign_blocks "$dry_file"
      echo "[DRY-RUN] write to $dry_file:"
      profile_block | sed 's/^/[DRY-RUN]   /'
    done
    if [[ "$dry_blocked" == "true" ]]; then
      print_manual_profile_lines
    fi
    return 0
  fi

  local file
  for file in "${PROFILE_FILES[@]}"; do
    update_profile_file "$file"
  done

  if [[ ${#PROFILE_SKIPPED[@]} -gt 0 ]]; then
    PROFILE_STATE="manual"
  else
    PROFILE_STATE="updated"
  fi
}

# The binary `scripts/bootstrap.sh stage2` writes in a local checkout.
LOCAL_LADDER_BIN="build/bootstrap/stage2/ignis"

check_existing_installation() {
  if [[ -x "$PREFIX/bin/ignis" ]] && [[ -t 0 ]]; then
    warn "Ignis already exists at $PREFIX/bin/ignis"
    read -r -p "Overwrite existing installation? [y/N] " reply
    if [[ ! "$reply" =~ ^[Yy]$ ]]; then
      info "Installation cancelled"
      exit 0
    fi
  fi
}

print_success() {
  echo
  info "Ignis installed successfully"
  echo

  if [[ ${#PROFILE_UPDATED[@]} -gt 0 ]]; then
    info "Updated ${PROFILE_UPDATED[*]} (IGNIS_STD_PATH, IGNIS_HOME and PATH)"
    echo "Open a new shell or run: source ${PROFILE_UPDATED[0]}"
    echo
  fi
  if [[ "$PROFILE_STATE" == "manual" ]]; then
    print_manual_profile_lines
    echo
  fi

  echo "Run: ignis --help"
  echo
  echo "To uninstall:"
  if [[ "$REMOTE_MODE" == "true" ]]; then
    echo "  curl -fsSL $REPO_URL/raw/main/scripts/uninstall.sh | bash -s -- --prefix $PREFIX"
  else
    echo "  $SCRIPT_DIR/uninstall.sh --prefix $PREFIX"
  fi
}

main() {
  echo
  echo "  ======================================"
  echo "        Ignis Linux Installer"
  echo "  ======================================"
  echo

  detect_os
  local arch
  arch="$(detect_arch)"
  info "Detected artifact: $arch"

  check_requirements
  check_prefix_writable

  VERSION="$(normalize_version "$VERSION")"
  if [[ "$VERSION" == "latest" ]] && [[ "$BUILD_FROM_SOURCE" == "false" ]] && [[ -z "${IGNIS_INSTALL_PACKAGE_DIR:-}" ]]; then
    step "Resolving latest release..."
    VERSION="$(get_latest_version)"
  fi
  info "Version: $VERSION"

  check_existing_installation

  # Global on purpose: the EXIT trap runs after main has returned, when a
  # local would already be gone and the directory would leak.
  INSTALL_TMP_DIR="$(mktemp -d)"
  trap 'if [[ -n "${INSTALL_TMP_DIR:-}" ]]; then rm -rf "$INSTALL_TMP_DIR"; fi' EXIT
  local tmp_dir="$INSTALL_TMP_DIR"

  if [[ -n "${IGNIS_INSTALL_PACKAGE_DIR:-}" ]]; then
    info "Using package directory $IGNIS_INSTALL_PACKAGE_DIR"
    if [[ "$BUILD_FROM_SOURCE" == "true" ]]; then
      warn "IGNIS_INSTALL_PACKAGE_DIR is set: ignoring --build"
    fi
    if [[ "$VERSION" != "latest" ]]; then
      warn "IGNIS_INSTALL_PACKAGE_DIR is set: ignoring --version $VERSION"
    fi
    install_files "$IGNIS_INSTALL_PACKAGE_DIR"
  elif [[ "$BUILD_FROM_SOURCE" == "true" ]]; then
    build_from_source "$tmp_dir" "$VERSION"
    install_files "$tmp_dir/pkg"
  elif [[ "$REMOTE_MODE" == "false" ]] && [[ -f "$PROJECT_ROOT/ignis" ]] && [[ -d "$PROJECT_ROOT/std" ]]; then
    info "Using local extracted release package"
    install_files "$PROJECT_ROOT"
  elif [[ "$REMOTE_MODE" == "false" ]] && [[ -f "$PROJECT_ROOT/$LOCAL_LADDER_BIN" ]] && [[ -d "$PROJECT_ROOT/std" ]]; then
    info "Using the local bootstrap ladder's stage2 build"
    mkdir -p "$tmp_dir/pkg"
    cp "$PROJECT_ROOT/$LOCAL_LADDER_BIN" "$tmp_dir/pkg/ignis"
    cp -r "$PROJECT_ROOT/std" "$tmp_dir/pkg/std"
    install_files "$tmp_dir/pkg"
  elif [[ "$REMOTE_MODE" == "false" ]] && [[ -f "$PROJECT_ROOT/bootstrap/seed/manifest.json" ]]; then
    info "No local release artifact found, building from source"
    build_from_source "$tmp_dir" "$VERSION"
    install_files "$tmp_dir/pkg"
  else
    download_release "$arch" "$VERSION" "$tmp_dir"
    install_files "$tmp_dir/pkg"
  fi

  normalize_prefix
  update_profile

  if [[ "$DRY_RUN" == "true" ]]; then
    echo
    info "Dry-run completed. No files were changed."
  else
    print_success
  fi
}

main "$@"
