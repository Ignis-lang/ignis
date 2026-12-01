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
PROFILE_UPDATED=""
PROFILE_STATE=""
PROFILE_START_MARK="# >>> ignis >>>"
PROFILE_END_MARK="# <<< ignis <<<"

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
  IGNIS_PROFILE_FILE         Shell profile file to edit (default: ~/.bashrc, the zsh
                             .zshrc, ~/.config/fish/conf.d/ignis.fish or ~/.profile,
                             chosen from \$SHELL)

By default the installer appends one marked block to your shell profile that
exports IGNIS_STD_PATH and puts PREFIX/bin on PATH; re-running replaces it.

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

# The profile file the installer edits, and the shell flavor of its content
# ("fish" or "posix"). IGNIS_PROFILE_FILE overrides the file only.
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

profile_block() {
  local bin_dir="$PREFIX/bin"
  local std_dir="$PREFIX/share/ignis/std"

  echo "$PROFILE_START_MARK"
  if [[ "$PROFILE_FLAVOR" == "fish" ]]; then
    echo "set -gx IGNIS_STD_PATH \"$std_dir\""
    echo "fish_add_path \"$bin_dir\""
  else
    echo "export IGNIS_STD_PATH=\"$std_dir\""
    echo "case \":\$PATH:\" in *\":$bin_dir:\"*) ;; *) export PATH=\"$bin_dir:\$PATH\" ;; esac"
  fi
  echo "$PROFILE_END_MARK"
}

# Print $1 without any marked ignis block (and the blank lines before it).
strip_profile_block() {
  awk -v start="$PROFILE_START_MARK" -v end="$PROFILE_END_MARK" '
    $0 == start { skip = 1; pending = 0; next }
    skip && $0 == end { skip = 0; next }
    skip { next }
    $0 == "" { pending++; next }
    { for (i = 0; i < pending; i++) print ""; pending = 0; print }
    END { for (i = 0; i < pending; i++) print "" }
  ' "$1"
}

print_manual_profile_lines() {
  echo "Add these lines to your shell profile:" >&2
  profile_block | sed 's/^/  /' >&2
}

# Succeeds when $1 has no ignis markers or every start marker is followed by
# its end marker. An unbalanced file is never rewritten: stripping it would
# delete everything after a stray start marker.
profile_markers_balanced() {
  awk -v start="$PROFILE_START_MARK" -v end="$PROFILE_END_MARK" '
    $0 == start { if (open) bad = 1; open = 1; next }
    $0 == end { if (!open) bad = 1; open = 0; next }
    END { exit (bad || open) ? 1 : 0 }
  ' "$1"
}

# Sets PROFILE_STATE to "updated", "manual" (the user adds the lines) or
# "unsafe" (the prefix cannot be quoted safely, nothing is printed or written).
update_profile() {
  detect_profile

  if [[ "$PREFIX" == *[\"\$\`\\]* ]]; then
    warn "The prefix contains \", \$, \` or \\: not editing the shell profile"
    warn "Set IGNIS_STD_PATH and PATH yourself, or install under a plainer prefix"
    PROFILE_STATE="unsafe"
    return 0
  fi

  if [[ "$MODIFY_PATH" == "false" ]]; then
    PROFILE_STATE="manual"
  elif [[ -z "${IGNIS_PROFILE_FILE:-}" ]] && [[ ${EUID:-$(id -u)} -eq 0 ]] && [[ -n "${SUDO_USER:-}" ]]; then
    warn "Running as root through sudo: not editing root's shell profile"
    PROFILE_STATE="manual"
  elif [[ "$PROFILE_OWNED" != "true" ]] && [[ -f "$PROFILE_FILE" ]] && ! profile_markers_balanced "$PROFILE_FILE"; then
    warn "$PROFILE_FILE has an unbalanced '$PROFILE_START_MARK' / '$PROFILE_END_MARK' marker: not editing it"
    PROFILE_STATE="manual"
  fi

  if [[ "$PROFILE_STATE" == "manual" ]]; then
    if [[ "$DRY_RUN" == "true" ]]; then
      print_manual_profile_lines
    fi
    return 0
  fi

  if [[ "$DRY_RUN" == "true" ]]; then
    echo "[DRY-RUN] write to $PROFILE_FILE:"
    profile_block | sed 's/^/[DRY-RUN]   /'
    return 0
  fi

  mkdir -p "$(dirname "$PROFILE_FILE")"

  if [[ "$PROFILE_OWNED" == "true" ]]; then
    profile_block > "$PROFILE_FILE"
  else
    local tmp_profile
    tmp_profile="$(mktemp)"
    if [[ -f "$PROFILE_FILE" ]]; then
      strip_profile_block "$PROFILE_FILE" > "$tmp_profile"
    fi
    if [[ -s "$tmp_profile" ]]; then
      echo >> "$tmp_profile"
    fi
    profile_block >> "$tmp_profile"
    if ! write_profile_atomically "$PROFILE_FILE" "$tmp_profile"; then
      rm -f "$tmp_profile"
      warn "Could not update $PROFILE_FILE; it was left unchanged"
      PROFILE_STATE="manual"
      return 0
    fi
    rm -f "$tmp_profile"
  fi

  PROFILE_STATE="updated"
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

  if [[ "$PROFILE_STATE" == "updated" ]]; then
    info "Updated $PROFILE_FILE (IGNIS_STD_PATH and PATH)"
    echo "Open a new shell or run: source $PROFILE_FILE"
    echo
  elif [[ "$PROFILE_STATE" == "manual" ]]; then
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

  local tmp_dir
  tmp_dir="$(mktemp -d)"
  trap 'if [[ -n "${tmp_dir:-}" ]]; then rm -rf "$tmp_dir"; fi' EXIT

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

  update_profile

  if [[ "$DRY_RUN" == "true" ]]; then
    echo
    info "Dry-run completed. No files were changed."
  else
    print_success
  fi
}

main "$@"
