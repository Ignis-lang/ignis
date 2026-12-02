#!/usr/bin/env bash
# Tests scripts/install.sh and scripts/uninstall.sh in a sandbox: fake HOME, a
# profile file inside it (IGNIS_PROFILE_FILE) and a fake extracted package
# (IGNIS_INSTALL_PACKAGE_DIR). Never touches the real shell profile.
set -uo pipefail

SCRIPTS_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
INSTALL="$SCRIPTS_DIR/install.sh"
UNINSTALL="$SCRIPTS_DIR/uninstall.sh"

SANDBOX="$(mktemp -d)"
trap 'rm -rf "$SANDBOX"' EXIT

export HOME="$SANDBOX/home"
export SHELL=/bin/bash
export IGNIS_PROFILE_FILE="$HOME/.bashrc"
export IGNIS_INSTALL_PACKAGE_DIR="$SANDBOX/pkg"
unset ZDOTDIR SUDO_USER
PREFIX="$SANDBOX/prefix"
STUB_TEXT='#!/bin/sh
echo ignis-stub'

mkdir -p "$HOME" "$IGNIS_INSTALL_PACKAGE_DIR/std"
printf '%s\n' "$STUB_TEXT" > "$IGNIS_INSTALL_PACKAGE_DIR/ignis"
chmod 755 "$IGNIS_INSTALL_PACKAGE_DIR/ignis"
echo '[modules]' > "$IGNIS_INSTALL_PACKAGE_DIR/std/manifest.toml"

FAILED=0
pass() { echo "PASS: $1"; }
fail() { echo "FAIL: $1"; FAILED=1; }
check() { # check <name> <command...>
  local name="$1"; shift
  if "$@" >/dev/null 2>&1; then pass "$name"; else fail "$name"; fi
}

reset() {
  rm -rf "$PREFIX"
  printf 'export FOO=1\nalias ll="ls -l"\n' > "$IGNIS_PROFILE_FILE"
}
run_install() { bash "$INSTALL" --prefix "$PREFIX" "$@" </dev/null >"$SANDBOX/out.txt" 2>&1; }
blocks() { grep -c '^# >>> ignis >>>$' "$IGNIS_PROFILE_FILE"; }

reset
if run_install; then pass "install exits 0"; else fail "install exits 0"; cat "$SANDBOX/out.txt"; fi
check "binary is the stub, not a wrapper" cmp "$PREFIX/bin/ignis" "$IGNIS_INSTALL_PACKAGE_DIR/ignis"
check "std manifest installed" test -f "$PREFIX/share/ignis/std/manifest.toml"
check "no lib/ignis created" test ! -e "$PREFIX/lib/ignis"
check "one block" test "$(blocks)" = 1
check "block exports IGNIS_STD_PATH" grep -qxF "export IGNIS_STD_PATH=\"$PREFIX/share/ignis/std\"" "$IGNIS_PROFILE_FILE"
check "block prepends bin to PATH" grep -qF "case \":\$PATH:\" in *\":$PREFIX/bin:\"*) ;; *) export PATH=\"$PREFIX/bin:\$PATH\" ;; esac" "$IGNIS_PROFILE_FILE"
check "block ends with marker" grep -qx '# <<< ignis <<<' "$IGNIS_PROFILE_FILE"
check "existing profile lines kept" grep -qxF 'export FOO=1' "$IGNIS_PROFILE_FILE"
check "success output names the profile" grep -qF "$IGNIS_PROFILE_FILE" "$SANDBOX/out.txt"

run_install
check "re-run keeps exactly one block" test "$(blocks)" = 1
check "re-run keeps the profile stable" bash -c "[ \"\$(grep -c 'export FOO=1' '$IGNIS_PROFILE_FILE')\" = 1 ]"

reset
before="$(cat "$IGNIS_PROFILE_FILE")"
run_install --no-modify-path
check "--no-modify-path leaves the profile unchanged" test "$(cat "$IGNIS_PROFILE_FILE")" = "$before"
check "--no-modify-path still installs" test -x "$PREFIX/bin/ignis"
check "--no-modify-path prints the lines" grep -qF 'export IGNIS_STD_PATH=' "$SANDBOX/out.txt"

reset
run_install --dry-run
check "--dry-run leaves the profile unchanged" test "$(cat "$IGNIS_PROFILE_FILE")" = "$before"
check "--dry-run creates no prefix" test ! -e "$PREFIX"
check "--dry-run prints the block" grep -qF '# >>> ignis >>>' "$SANDBOX/out.txt"

reset
mkdir -p "$PREFIX/bin" "$PREFIX/lib/ignis"
printf '#!/bin/sh\nexec old\n' > "$PREFIX/bin/ignis"
printf 'old' > "$PREFIX/lib/ignis/ignis-bin"
run_install
check "wrapper-era lib/ignis removed" test ! -e "$PREFIX/lib/ignis"
check "wrapper replaced by the binary" cmp "$PREFIX/bin/ignis" "$IGNIS_INSTALL_PACKAGE_DIR/ignis"

# fish: the default conf.d/ignis.fish is the installer's own file
FISH="$HOME/.config/fish/conf.d/ignis.fish"
SHELL=/usr/bin/fish env -u IGNIS_PROFILE_FILE bash "$INSTALL" --prefix "$PREFIX" </dev/null >/dev/null 2>&1
check "fish uses set -gx" grep -qxF "set -gx IGNIS_STD_PATH \"$PREFIX/share/ignis/std\"" "$FISH"
check "fish uses fish_add_path" grep -qxF "fish_add_path \"$PREFIX/bin\"" "$FISH"
SHELL=/usr/bin/fish env -u IGNIS_PROFILE_FILE bash "$UNINSTALL" --prefix "$PREFIX" --force </dev/null >/dev/null 2>&1
check "fish uninstall deletes its own file" test ! -e "$FISH"

# fish: a user-chosen fish file keeps its own lines
reset
USER_FISH="$SANDBOX/config.fish"
printf 'set -gx EDITOR vim\nalias ll "ls -l"\n' > "$USER_FISH"
SHELL=/usr/bin/fish IGNIS_PROFILE_FILE="$USER_FISH" bash "$INSTALL" --prefix "$PREFIX" </dev/null >/dev/null 2>&1
check "user fish file keeps its lines on install" grep -qxF 'set -gx EDITOR vim' "$USER_FISH"
check "user fish file gets the block" grep -qxF "fish_add_path \"$PREFIX/bin\"" "$USER_FISH"
SHELL=/usr/bin/fish IGNIS_PROFILE_FILE="$USER_FISH" bash "$UNINSTALL" --prefix "$PREFIX" --force </dev/null >/dev/null 2>&1
check "user fish file survives uninstall" grep -qxF 'alias ll "ls -l"' "$USER_FISH"
check "user fish file loses the block" sh -c "! grep -qF 'fish_add_path' '$USER_FISH'"

reset
run_install
bash "$UNINSTALL" --prefix "$PREFIX" --force </dev/null >"$SANDBOX/out.txt" 2>&1
check "uninstall removes the binary" test ! -e "$PREFIX/bin/ignis"
check "uninstall removes share/ignis" test ! -e "$PREFIX/share/ignis"
check "uninstall removes the block" test "$(blocks)" = 0
check "uninstall keeps other profile lines" test "$(cat "$IGNIS_PROFILE_FILE")" = "$before"

# --- regressions -------------------------------------------------------------

run_uninstall() { bash "$UNINSTALL" --prefix "$PREFIX" --force "$@" </dev/null >"$SANDBOX/out.txt" 2>&1; }
snapshot() { cksum < "$IGNIS_PROFILE_FILE"; }

# unterminated block: neither script may touch the file
reset
printf '# >>> ignis >>>\nexport KEEP_ME=1\nalias after=1\n' >> "$IGNIS_PROFILE_FILE"
before="$(snapshot)"
run_install
check "install keeps a profile with an unterminated block" test "$(snapshot)" = "$before"
check "install still installs files then" test -x "$PREFIX/bin/ignis"
check "install prints the manual lines then" grep -qF 'export IGNIS_STD_PATH=' "$SANDBOX/out.txt"
run_uninstall
check "uninstall keeps a profile with an unterminated block" test "$(snapshot)" = "$before"

reset
printf 'export A=1\n# <<< ignis <<<\nexport B=2\n' > "$IGNIS_PROFILE_FILE"
before="$(snapshot)"
run_install
check "install keeps a profile with a stray end marker" test "$(snapshot)" = "$before"

# re-run is byte-identical
reset
run_install
first="$(snapshot)"
run_install
check "re-run is byte-identical" test "$(snapshot)" = "$first"

# prefix with spaces still resolves ignis from a clean shell
reset
SPACED="$SANDBOX/my prefix"
bash "$INSTALL" --prefix "$SPACED" </dev/null >/dev/null 2>&1
check "sourced profile finds ignis under a prefix with spaces" test "$(env -i HOME="$HOME" PATH=/usr/bin:/bin "$BASH" -c ". '$IGNIS_PROFILE_FILE' && command -v ignis")" = "$SPACED/bin/ignis"
check "sourced profile exports IGNIS_STD_PATH" test "$(env -i HOME="$HOME" PATH=/usr/bin:/bin "$BASH" -c ". '$IGNIS_PROFILE_FILE' && echo \"\$IGNIS_STD_PATH\"")" = "$SPACED/share/ignis/std"

# uninstall --dry-run keeps everything
reset
run_install
before="$(snapshot)"
run_uninstall --dry-run
check "uninstall --dry-run keeps the profile" test "$(snapshot)" = "$before"
check "uninstall --dry-run keeps the binary" test -x "$PREFIX/bin/ignis"
check "uninstall --dry-run keeps share/ignis" test -d "$PREFIX/share/ignis/std"

# non-wrapper lib/ignis survives install and uninstall
reset
mkdir -p "$PREFIX/lib/ignis"
echo mine > "$PREFIX/lib/ignis/other.so"
run_install
check "install keeps a non-wrapper lib/ignis" test -f "$PREFIX/lib/ignis/other.so"
run_uninstall
check "uninstall keeps a non-wrapper lib/ignis" test -f "$PREFIX/lib/ignis/other.so"

# share/ignis/other survives uninstall
reset
run_install
echo mine > "$PREFIX/share/ignis/other"
run_uninstall
check "uninstall keeps share/ignis/other" test -f "$PREFIX/share/ignis/other"
check "uninstall still removes share/ignis/std" test ! -e "$PREFIX/share/ignis/std"

# block removed when the files are already gone
reset
run_install
rm -rf "$PREFIX/bin" "$PREFIX/share"
run_uninstall
check "uninstall removes the block when files are gone" test "$(blocks)" = 0
check "uninstall keeps other lines when files are gone" grep -qxF 'export FOO=1' "$IGNIS_PROFILE_FILE"
reset
run_uninstall
check "uninstall fails with neither files nor block" grep -q 'No Ignis installation' "$SANDBOX/out.txt"

# --dry-run --no-modify-path prints the manual lines
reset
before="$(snapshot)"
run_install --dry-run --no-modify-path
check "--dry-run --no-modify-path prints the IGNIS_STD_PATH line" grep -qF "export IGNIS_STD_PATH=\"$PREFIX/share/ignis/std\"" "$SANDBOX/out.txt"
check "--dry-run --no-modify-path leaves the profile" test "$(snapshot)" = "$before"

# unsafe prefixes: files installed, profile untouched, nothing printed unescaped
for name in 'dollar$HOME' 'quote"x' 'back`tick' 'back\\slash'; do
  reset
  before="$(snapshot)"
  UNSAFE="$SANDBOX/$name"
  bash "$INSTALL" --prefix "$UNSAFE" </dev/null >"$SANDBOX/out.txt" 2>&1
  check "unsafe prefix ($name) leaves the profile unchanged" test "$(snapshot)" = "$before"
  check "unsafe prefix ($name) still installs the binary" test -x "$UNSAFE/bin/ignis"
  check "unsafe prefix ($name) prints no export line" bash -c "! grep -q 'export IGNIS_STD_PATH' '$SANDBOX/out.txt'"
done

# sudo guard (no IGNIS_PROFILE_FILE override): only observable as root
if [[ "$(id -u)" -eq 0 ]]; then
  reset
  before="$(snapshot)"
  env -u IGNIS_PROFILE_FILE SUDO_USER=someone bash "$INSTALL" --prefix "$PREFIX" </dev/null >"$SANDBOX/out.txt" 2>&1
  check "sudo install does not edit the profile" test "$(blocks)" = 0
  check "sudo install prints the lines" grep -qF 'export IGNIS_STD_PATH=' "$SANDBOX/out.txt"
fi

# T6: the profile is replaced by a rename next to the real file, never
# truncated in place, so a failed write cannot leave it half written
reset
chmod 640 "$IGNIS_PROFILE_FILE"
inode_before="$(stat -c %i "$IGNIS_PROFILE_FILE")"
run_install
check "profile replaced by rename (new inode)" test "$(stat -c %i "$IGNIS_PROFILE_FILE")" != "$inode_before"
check "profile mode kept" test "$(stat -c %a "$IGNIS_PROFILE_FILE")" = 640
check "no temporary profile left behind" sh -c "! ls -A '$(dirname "$IGNIS_PROFILE_FILE")' | grep -q '^\.ignis-profile\.'"
REAL_PROFILE="$SANDBOX/dotfiles/bashrc"
mkdir -p "$SANDBOX/dotfiles"
printf 'export BAR=1\n' > "$REAL_PROFILE"
ln -sf "$REAL_PROFILE" "$IGNIS_PROFILE_FILE"
run_install
check "symlinked profile stays a symlink" test -L "$IGNIS_PROFILE_FILE"
check "symlink target gets the block" grep -qxF '# >>> ignis >>>' "$REAL_PROFILE"
check "symlink target keeps its lines" grep -qxF 'export BAR=1' "$REAL_PROFILE"
bash "$UNINSTALL" --prefix "$PREFIX" --force </dev/null >/dev/null 2>&1
check "uninstall keeps the symlink" test -L "$IGNIS_PROFILE_FILE"
check "uninstall strips the block from the target" sh -c "! grep -qF '# >>> ignis >>>' '$REAL_PROFILE'"
rm -f "$IGNIS_PROFILE_FILE"

# T6: the wrapper-era binary goes, other files in lib/ignis stay
reset
mkdir -p "$PREFIX/lib/ignis"
echo old > "$PREFIX/lib/ignis/ignis-bin"
echo mine > "$PREFIX/lib/ignis/plugin"
run_install
check "wrapper-era ignis-bin removed" test ! -e "$PREFIX/lib/ignis/ignis-bin"
check "other lib/ignis files kept by install" test -f "$PREFIX/lib/ignis/plugin"
echo old > "$PREFIX/lib/ignis/ignis-bin"
bash "$UNINSTALL" --prefix "$PREFIX" --force </dev/null >/dev/null 2>&1
check "uninstall removes wrapper-era ignis-bin" test ! -e "$PREFIX/lib/ignis/ignis-bin"
check "other lib/ignis files kept by uninstall" test -f "$PREFIX/lib/ignis/plugin"

# T6: a failed binary install keeps the previous wrapper-era install working
if [[ ${EUID:-$(id -u)} -ne 0 ]]; then
  reset
  mkdir -p "$PREFIX/lib/ignis" "$PREFIX/bin"
  echo old > "$PREFIX/lib/ignis/ignis-bin"
  chmod 555 "$PREFIX/bin"
  run_install
  chmod 755 "$PREFIX/bin"
  check "failed install keeps the wrapper-era binary" test -f "$PREFIX/lib/ignis/ignis-bin"
fi

# T6: flags the package directory overrides are named, not silently dropped
reset
run_install --version v9.9.9
check "package dir warns about ignored --version" grep -qF -- "--version" "$SANDBOX/out.txt"
run_install --build
check "package dir warns about ignored --build" grep -qF -- "--build" "$SANDBOX/out.txt"

exit "$FAILED"
