#!/usr/bin/env bash
# Tests scripts/install.sh and scripts/uninstall.sh in a sandbox: fake HOME, a
# profile file inside it (IGNIS_PROFILE_FILE) and a fake extracted package
# (IGNIS_INSTALL_PACKAGE_DIR). Never touches the real shell profile.
set -uo pipefail

SCRIPTS_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
INSTALL="$SCRIPTS_DIR/install.sh"
UNINSTALL="$SCRIPTS_DIR/uninstall.sh"

# Canonical, so the paths the tests expect are the ones the installer resolves
# when TMPDIR sits behind a symlink.
SANDBOX="$(cd -P -- "$(mktemp -d)" && pwd -P)"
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
blocks() { grep -c '^# >>> ignis ' "$IGNIS_PROFILE_FILE"; }
# Portable file facts (no GNU stat): mode string and inode from ls.
mode_of() { ls -ld -- "$1" | cut -c1-10; }
inode_of() { ls -di -- "$1" | awk '{print $1}'; }

reset
if run_install; then pass "install exits 0"; else fail "install exits 0"; cat "$SANDBOX/out.txt"; fi
check "binary is the stub, not a wrapper" cmp "$PREFIX/bin/ignis" "$IGNIS_INSTALL_PACKAGE_DIR/ignis"
check "std manifest installed" test -f "$PREFIX/share/ignis/std/manifest.toml"
check "no lib/ignis created" test ! -e "$PREFIX/lib/ignis"
check "one block" test "$(blocks)" = 1
check "block exports IGNIS_STD_PATH" grep -qxF "export IGNIS_STD_PATH=\"$PREFIX/share/ignis/std\"" "$IGNIS_PROFILE_FILE"
check "block prepends bin to PATH" grep -qF "case \":\$PATH:\" in *\":$PREFIX/bin:\"*) ;; *) export PATH=\"$PREFIX/bin:\$PATH\" ;; esac" "$IGNIS_PROFILE_FILE"
check "block ends with marker" grep -qx "# <<< ignis \[$PREFIX\] <<<" "$IGNIS_PROFILE_FILE"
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
check "--dry-run prints the block" grep -qF '# >>> ignis ' "$SANDBOX/out.txt"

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
inode_before="$(inode_of "$IGNIS_PROFILE_FILE")"
run_install
check "profile replaced by rename (new inode)" test "$(inode_of "$IGNIS_PROFILE_FILE")" != "$inode_before"
check "profile mode kept" test "$(mode_of "$IGNIS_PROFILE_FILE")" = "-rw-r-----"
check "no temporary profile left behind" sh -c "! ls -A '$(dirname "$IGNIS_PROFILE_FILE")' | grep -q '^\.ignis-profile\.'"
REAL_PROFILE="$SANDBOX/dotfiles/bashrc"
mkdir -p "$SANDBOX/dotfiles"
printf 'export BAR=1\n' > "$REAL_PROFILE"
ln -sf "$REAL_PROFILE" "$IGNIS_PROFILE_FILE"
run_install
check "symlinked profile stays a symlink" test -L "$IGNIS_PROFILE_FILE"
check "symlink target gets the block" grep -qF '# >>> ignis ' "$REAL_PROFILE"
check "symlink target keeps its lines" grep -qxF 'export BAR=1' "$REAL_PROFILE"
bash "$UNINSTALL" --prefix "$PREFIX" --force </dev/null >/dev/null 2>&1
check "uninstall keeps the symlink" test -L "$IGNIS_PROFILE_FILE"
check "uninstall strips the block from the target" sh -c "! grep -qF '# >>> ignis ' '$REAL_PROFILE'"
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
  echo oldbin > "$PREFIX/bin/ignis"
  chmod 555 "$PREFIX/bin"
  run_install
  failed_status=$?
  chmod 755 "$PREFIX/bin"
  check "failed install exits non-zero" test "$failed_status" -ne 0
  check "failed install keeps the bin entry unchanged" test "$(cat "$PREFIX/bin/ignis")" = oldbin
  check "failed install keeps the wrapper-era binary" test -f "$PREFIX/lib/ignis/ignis-bin"
fi

# T6: flags the package directory overrides are named, not silently dropped
reset
run_install --version v9.9.9
check "package dir warns about ignored --version" grep -qF -- "--version" "$SANDBOX/out.txt"
run_install --build
check "package dir warns about ignored --build" grep -qF -- "--build" "$SANDBOX/out.txt"

# --- S37 advisories ----------------------------------------------------------

REAL_LS="$(command -v ls)"
REAL_CP="$(command -v cp)"
REAL_CHMOD="$(command -v chmod)"
SHIMS="$SANDBOX/shims"
mkdir -p "$SHIMS"
install_as() { # install_as <shell> <home> <args...>: default profile selection
  local shell_path="$1" home_dir="$2"; shift 2
  env -u IGNIS_PROFILE_FILE HOME="$home_dir" SHELL="$shell_path" bash "$INSTALL" "$@" </dev/null >"$SANDBOX/out.txt" 2>&1
}
uninstall_as() {
  local shell_path="$1" home_dir="$2"; shift 2
  env -u IGNIS_PROFILE_FILE HOME="$home_dir" SHELL="$shell_path" bash "$UNINSTALL" --force "$@" </dev/null >"$SANDBOX/out.txt" 2>&1
}
fresh_home() { rm -rf "$SANDBOX/h"; mkdir -p "$SANDBOX/h"; }
count_in() { grep -c "$1" "$2" 2>/dev/null; }

# R1: a newline or carriage return in --prefix cannot inject profile lines
for name in newline cr; do
  reset
  before="$(snapshot)"
  if [[ "$name" == newline ]]; then BAD_PREFIX="$SANDBOX/bad"$'\n'"export EVIL=1"; else BAD_PREFIX="$SANDBOX/bad"$'\r'"x"; fi
  bash "$INSTALL" --prefix "$BAD_PREFIX" </dev/null >"$SANDBOX/out.txt" 2>&1
  status=$?
  check "$name in --prefix: install exits non-zero" test "$status" -ne 0
  check "$name in --prefix: profile unchanged" test "$(snapshot)" = "$before"
  check "$name in --prefix: nothing installed" test ! -e "$BAD_PREFIX/bin/ignis"
  bash "$UNINSTALL" --prefix "$BAD_PREFIX" --force </dev/null >"$SANDBOX/out.txt" 2>&1
  status=$?
  check "$name in --prefix: uninstall exits non-zero" test "$status" -ne 0
done

# R1: a profile that belongs to another user is refused, never re-owned
cat > "$SHIMS/ls" <<EOF
#!/bin/sh
for last; do :; done
if [ "\$1" = -nd ] && [ "\$last" = "\$FAKE_OWNED_PATH" ]; then
  echo "-rw-r--r-- 1 4242 4242 0 Jan  1 00:00 \$last"
  exit 0
fi
exec "$REAL_LS" "\$@"
EOF
"$REAL_CHMOD" 755 "$SHIMS/ls"
reset
FOREIGN="$SANDBOX/foreign_rc"
printf 'export THEIRS=1\n' > "$FOREIGN"
before="$(cksum < "$FOREIGN")"
FAKE_OWNED_PATH="$FOREIGN" PATH="$SHIMS:$PATH" IGNIS_PROFILE_FILE="$FOREIGN" bash "$INSTALL" --prefix "$PREFIX" </dev/null >"$SANDBOX/out.txt" 2>&1
status=$?
check "foreign-owned profile: install exits 0" test "$status" -eq 0
check "foreign-owned profile: left unchanged" test "$(cksum < "$FOREIGN")" = "$before"
check "foreign-owned profile: says why" grep -qi 'owned by another user' "$SANDBOX/out.txt"
check "foreign-owned profile: prints the manual lines" grep -qF 'export IGNIS_STD_PATH=' "$SANDBOX/out.txt"
check "foreign-owned profile: still installs" test -x "$PREFIX/bin/ignis"
IGNIS_PROFILE_FILE="$FOREIGN" bash "$INSTALL" --prefix "$PREFIX" </dev/null >/dev/null 2>&1
before="$(cksum < "$FOREIGN")"
FAKE_OWNED_PATH="$FOREIGN" PATH="$SHIMS:$PATH" IGNIS_PROFILE_FILE="$FOREIGN" bash "$UNINSTALL" --prefix "$PREFIX" --force </dev/null >"$SANDBOX/out.txt" 2>&1
check "foreign-owned profile: uninstall leaves it unchanged" test "$(cksum < "$FOREIGN")" = "$before"
check "foreign-owned profile: uninstall says why" grep -qi 'owned by another user' "$SANDBOX/out.txt"
check "foreign-owned profile: uninstall still removes files" test ! -e "$PREFIX/bin/ignis"

# R3: bash login shells read ~/.bash_profile (else ~/.bash_login, else ~/.profile)
login_ignis() { env -i HOME="$1" PATH=/usr/bin:/bin "$BASH" --login -c 'command -v ignis' 2>/dev/null; }
reset
fresh_home
printf 'export P=1\n' > "$SANDBOX/h/.profile"
install_as /bin/bash "$SANDBOX/h" --prefix "$PREFIX"
check "bash: .bashrc gets the block" grep -qF '# >>> ignis ' "$SANDBOX/h/.bashrc"
check "bash: ~/.profile gets the block when it is the login file" grep -qF '# >>> ignis ' "$SANDBOX/h/.profile"
check "bash: ~/.profile keeps its lines" grep -qxF 'export P=1' "$SANDBOX/h/.profile"
check "bash: a login shell finds ignis" test "$(login_ignis "$SANDBOX/h")" = "$PREFIX/bin/ignis"
check "bash: the message names the login file" grep -qF "$SANDBOX/h/.profile" "$SANDBOX/out.txt"
uninstall_as /bin/bash "$SANDBOX/h" --prefix "$PREFIX"
check "bash: uninstall cleans .bashrc and the login file" test "$(count_in '# >>> ignis' "$SANDBOX/h/.bashrc")$(count_in '# >>> ignis' "$SANDBOX/h/.profile")" = 00
check "bash: uninstall keeps the login file lines" grep -qxF 'export P=1' "$SANDBOX/h/.profile"
reset
fresh_home
printf 'export BP=1\n' > "$SANDBOX/h/.bash_profile"
printf 'export P=1\n' > "$SANDBOX/h/.profile"
install_as /bin/bash "$SANDBOX/h" --prefix "$PREFIX"
check "bash: ~/.bash_profile wins over ~/.profile" grep -qF '# >>> ignis ' "$SANDBOX/h/.bash_profile"
check "bash: the shadowed ~/.profile is left alone" test "$(cat "$SANDBOX/h/.profile")" = 'export P=1'
check "bash: a login shell finds ignis via .bash_profile" test "$(login_ignis "$SANDBOX/h")" = "$PREFIX/bin/ignis"
reset
fresh_home
install_as /bin/bash "$SANDBOX/h" --prefix "$PREFIX"
check "bash: no login file yet -> ~/.profile is created" grep -qF '# >>> ignis ' "$SANDBOX/h/.profile"
check "bash: a login shell finds ignis with a created ~/.profile" test "$(login_ignis "$SANDBOX/h")" = "$PREFIX/bin/ignis"

# R3/R4: permissions are preserved without GNU-only chmod --reference, and a
# failing copy is reported instead of silenced
cat > "$SHIMS/cp" <<EOF
#!/bin/sh
if [ "\$1" = -p ]; then echo "cp: simulated failure" >&2; exit 1; fi
exec "$REAL_CP" "\$@"
EOF
"$REAL_CHMOD" 755 "$SHIMS/cp"
NO_REFERENCE="$SANDBOX/shims_chmod"
mkdir -p "$NO_REFERENCE"
cat > "$NO_REFERENCE/chmod" <<EOF
#!/bin/sh
case "\$1" in --reference*) echo "chmod: unrecognized option '\$1'" >&2; exit 1 ;; esac
exec "$REAL_CHMOD" "\$@"
EOF
"$REAL_CHMOD" 755 "$NO_REFERENCE/chmod"
reset
chmod 640 "$IGNIS_PROFILE_FILE"
PATH="$NO_REFERENCE:$PATH" run_install
check "no chmod --reference: mode kept" test "$(mode_of "$IGNIS_PROFILE_FILE")" = "-rw-r-----"
check "no chmod --reference: block written" test "$(blocks)" = 1
chmod 600 "$IGNIS_PROFILE_FILE"
PATH="$NO_REFERENCE:$PATH" bash "$UNINSTALL" --prefix "$PREFIX" --force </dev/null >/dev/null 2>&1
check "no chmod --reference: uninstall keeps the mode" test "$(mode_of "$IGNIS_PROFILE_FILE")" = "-rw-------"
reset
run_install
before="$(snapshot)"
PATH="$SHIMS:$PATH" run_install --prefix "$SANDBOX/prefix2"
status=$?
check "failing mode copy: install still exits 0" test "$status" -eq 0
check "failing mode copy: profile left unchanged" test "$(snapshot)" = "$before"
check "failing mode copy: warns" grep -q 'Could not update' "$SANDBOX/out.txt"
check "failing mode copy: prints the manual lines" grep -qF 'export IGNIS_STD_PATH=' "$SANDBOX/out.txt"
PATH="$SHIMS:$PATH" bash "$UNINSTALL" --prefix "$PREFIX" --force </dev/null >"$SANDBOX/out.txt" 2>&1
check "failing mode copy: uninstall leaves the profile unchanged" test "$(snapshot)" = "$before"
check "failing mode copy: uninstall warns" grep -q 'Could not update' "$SANDBOX/out.txt"

# R3/R4: fish writes atomically with the same writer and falls back like POSIX
fresh_home
FISH_H="$SANDBOX/h/.config/fish/conf.d/ignis.fish"
install_as /usr/bin/fish "$SANDBOX/h" --prefix "$PREFIX"
check "fish: no temporary profile left behind" sh -c "! ls -A '$(dirname "$FISH_H")' | grep -q '^\.ignis-profile\.'"
inode_before="$(inode_of "$FISH_H")"
install_as /usr/bin/fish "$SANDBOX/h" --prefix "$PREFIX"
check "fish: re-install replaces the file by rename" test "$(inode_of "$FISH_H")" != "$inode_before"
check "fish: re-install keeps one block" test "$(count_in '^# >>> ignis ' "$FISH_H")" = 1
if [[ ${EUID:-$(id -u)} -ne 0 ]]; then
  fresh_home
  mkdir -p "$SANDBOX/h/.config/fish/conf.d"
  chmod 555 "$SANDBOX/h/.config/fish/conf.d"
  install_as /usr/bin/fish "$SANDBOX/h" --prefix "$PREFIX"
  status=$?
  chmod 755 "$SANDBOX/h/.config/fish/conf.d"
  check "fish write failure: install exits 0" test "$status" -eq 0
  check "fish write failure: binary installed" test -x "$PREFIX/bin/ignis"
  check "fish write failure: warns" grep -q 'Could not update' "$SANDBOX/out.txt"
  check "fish write failure: prints the fish lines" grep -qF 'set -gx IGNIS_STD_PATH' "$SANDBOX/out.txt"
fi
fresh_home
printf 'not a directory\n' > "$SANDBOX/h/.config"
install_as /usr/bin/fish "$SANDBOX/h" --prefix "$PREFIX"
status=$?
check "fish mkdir failure: install exits 0" test "$status" -eq 0
check "fish mkdir failure: warns" grep -q 'Could not update' "$SANDBOX/out.txt"
check "fish mkdir failure: prints the fish lines" grep -qF 'fish_add_path' "$SANDBOX/out.txt"

# R3: IGNIS_HOME is exported again (profile block and manual lines)
reset
run_install
check "block exports IGNIS_HOME" grep -qxF "export IGNIS_HOME=\"$PREFIX/share/ignis\"" "$IGNIS_PROFILE_FILE"
check "sourced profile exports IGNIS_HOME" test "$(env -i HOME="$HOME" PATH=/usr/bin:/bin "$BASH" -c ". '$IGNIS_PROFILE_FILE' && echo \"\$IGNIS_HOME\"")" = "$PREFIX/share/ignis"
run_install --no-modify-path
check "manual lines export IGNIS_HOME" grep -qF "export IGNIS_HOME=\"$PREFIX/share/ignis\"" "$SANDBOX/out.txt"
fresh_home
install_as /usr/bin/fish "$SANDBOX/h" --prefix "$PREFIX"
check "fish block exports IGNIS_HOME" grep -qxF "set -gx IGNIS_HOME \"$PREFIX/share/ignis\"" "$FISH_H"

# R3: one block per prefix
reset
PREFIX_A="$SANDBOX/prefixA"
PREFIX_B="$SANDBOX/prefixB"
run_install --prefix "$PREFIX_A"
run_install --prefix "$PREFIX_B"
check "second prefix adds its own block" test "$(blocks)" = 2
check "first prefix block survives the second install" grep -qF "$PREFIX_A/bin" "$IGNIS_PROFILE_FILE"
run_install --prefix "$PREFIX_A"
check "re-install of a prefix replaces only its own block" test "$(blocks)" = 2
bash "$UNINSTALL" --prefix "$PREFIX_A" --force </dev/null >/dev/null 2>&1
check "uninstall of A leaves one block" test "$(blocks)" = 1
check "uninstall of A leaves B's block" grep -qF "$PREFIX_B/bin" "$IGNIS_PROFILE_FILE"
check "uninstall of A removes A's block" sh -c "! grep -qF '$PREFIX_A/bin' '$IGNIS_PROFILE_FILE'"
check "uninstall of A keeps other profile lines" grep -qxF 'export FOO=1' "$IGNIS_PROFILE_FILE"
bash "$UNINSTALL" --prefix "$PREFIX_B" --force </dev/null >/dev/null 2>&1
check "uninstall of B removes the last block" test "$(blocks)" = 0
# a block written by the previous installer (unprefixed markers) belongs to the
# prefix its IGNIS_STD_PATH names
reset
run_install --prefix "$PREFIX_A"
printf '# >>> ignis >>>\nexport IGNIS_STD_PATH="%s/share/ignis/std"\n# <<< ignis <<<\n' "$PREFIX_B" >> "$IGNIS_PROFILE_FILE"
bash "$UNINSTALL" --prefix "$PREFIX_A" --force </dev/null >/dev/null 2>&1
check "legacy block of another prefix survives an uninstall" grep -qF "$PREFIX_B/share/ignis/std" "$IGNIS_PROFILE_FILE"
run_install --prefix "$PREFIX_B"
check "install replaces its own legacy block" test "$(grep -c '^# >>> ignis >>>$' "$IGNIS_PROFILE_FILE")" = 0
check "install leaves one block for its prefix" test "$(blocks)" = 1

# Coverage: zsh, ZDOTDIR, the fallback profile
reset
fresh_home
install_as /usr/bin/zsh "$SANDBOX/h" --prefix "$PREFIX"
check "zsh: block goes to ~/.zshrc" grep -qF '# >>> ignis ' "$SANDBOX/h/.zshrc"
uninstall_as /usr/bin/zsh "$SANDBOX/h" --prefix "$PREFIX"
check "zsh: uninstall removes the block" test "$(count_in '# >>> ignis' "$SANDBOX/h/.zshrc")" = 0
fresh_home
mkdir -p "$SANDBOX/zdot"
ZDOTDIR="$SANDBOX/zdot" install_as /usr/bin/zsh "$SANDBOX/h" --prefix "$PREFIX"
check "ZDOTDIR: block goes to \$ZDOTDIR/.zshrc" grep -qF '# >>> ignis ' "$SANDBOX/zdot/.zshrc"
check "ZDOTDIR: ~/.zshrc is not created" test ! -e "$SANDBOX/h/.zshrc"
ZDOTDIR="$SANDBOX/zdot" uninstall_as /usr/bin/zsh "$SANDBOX/h" --prefix "$PREFIX"
check "ZDOTDIR: uninstall removes the block" test "$(count_in '# >>> ignis' "$SANDBOX/zdot/.zshrc")" = 0
fresh_home
install_as /bin/dash "$SANDBOX/h" --prefix "$PREFIX"
check "fallback shell: block goes to ~/.profile" grep -qF '# >>> ignis ' "$SANDBOX/h/.profile"
check "fallback shell: no ~/.bashrc" test ! -e "$SANDBOX/h/.bashrc"
uninstall_as /bin/dash "$SANDBOX/h" --prefix "$PREFIX"
check "fallback shell: uninstall removes the block" test "$(count_in '# >>> ignis' "$SANDBOX/h/.profile")" = 0

# --- S38 follow-ups ----------------------------------------------------------

# (a) the prefix is normalized before blocks are built or matched
reset
LINK_A="$SANDBOX/linkA"
ln -sfn "$PREFIX_A" "$LINK_A"
run_install --prefix "$PREFIX_A"
run_install --prefix "$PREFIX_A/"
check "trailing slash: re-install replaces instead of duplicating" test "$(blocks)" = 1
run_install --prefix "$LINK_A"
check "symlinked prefix: re-install replaces instead of duplicating" test "$(blocks)" = 1
check "symlinked prefix: block names the canonical path" grep -qxF "# >>> ignis [$PREFIX_A] >>>" "$IGNIS_PROFILE_FILE"
bash "$UNINSTALL" --prefix "$PREFIX_A/" --force </dev/null >/dev/null 2>&1
check "uninstall with a trailing slash removes the block" test "$(blocks)" = 0
run_install --prefix "$PREFIX_A"
bash "$UNINSTALL" --prefix "$LINK_A" --force </dev/null >/dev/null 2>&1
check "uninstall through a symlink removes the block" test "$(blocks)" = 0
reset
run_install --prefix "$PREFIX_A"
bash "$UNINSTALL" --prefix "$PREFIX_A//" --force </dev/null >/dev/null 2>&1
check "uninstall with repeated trailing slashes removes the block" test "$(blocks)" = 0

# (a2) a block written with the prefix as typed (the baseline spelling)
for typed in "$PREFIX_A/" "$LINK_A"; do
  reset
  run_install --prefix "$PREFIX_A"
  printf 'export FOO=1\n\n# >>> ignis [%s] >>>\nexport IGNIS_STD_PATH="%s/share/ignis/std"\n# <<< ignis [%s] <<<\n' "$typed" "$typed" "$typed" > "$IGNIS_PROFILE_FILE"
  bash "$UNINSTALL" --prefix "$typed" --force </dev/null >"$SANDBOX/out.txt" 2>&1
  check "typed $typed: uninstall removes the block" test "$(blocks)" = 0
  check "typed $typed: uninstall does not call it foreign" sh -c "! grep -qF 'another prefix' '$SANDBOX/out.txt' && ! grep -qF 'ignis block for prefix' '$SANDBOX/out.txt'"
  run_install --prefix "$PREFIX_A"
  printf 'export FOO=1\n\n# >>> ignis [%s] >>>\nexport IGNIS_STD_PATH="%s/share/ignis/std"\n# <<< ignis [%s] <<<\n' "$typed" "$typed" "$typed" > "$IGNIS_PROFILE_FILE"
  run_install --prefix "$typed"
  check "typed $typed: install replaces the block" test "$(blocks)" = 1
  check "typed $typed: install replaces it with the canonical one" grep -qxF "# >>> ignis [$PREFIX_A] >>>" "$IGNIS_PROFILE_FILE"
  check "typed $typed: install raises no foreign warning" sh -c "! grep -qF 'ignis block for prefix' '$SANDBOX/out.txt'"
done

# (b) a block that is not this prefix's is named in a warning
reset
run_install --prefix "$PREFIX_A"
run_install --prefix "$PREFIX_B"
run_install --prefix "$PREFIX_A"
check "install warns about another prefix's block" grep -qF "ignis block for prefix $PREFIX_B" "$SANDBOX/out.txt"
check "install names the profile in that warning" grep -qF "$IGNIS_PROFILE_FILE" "$SANDBOX/out.txt"
bash "$UNINSTALL" --prefix "$PREFIX_A" --force </dev/null >"$SANDBOX/out.txt" 2>&1
check "uninstall warns about another prefix's block" grep -qF "ignis block for prefix $PREFIX_B" "$SANDBOX/out.txt"
check "uninstall names the profile in that warning" grep -qF "$IGNIS_PROFILE_FILE" "$SANDBOX/out.txt"
reset
run_install --prefix "$PREFIX_A"
printf '# >>> ignis >>>\nexport IGNIS_STD_PATH="%s/share/ignis/std"\n# <<< ignis <<<\n' "$PREFIX_B" >> "$IGNIS_PROFILE_FILE"
run_install --prefix "$PREFIX_A"
check "install warns about a legacy block of another prefix" grep -qF "ignis block for prefix $PREFIX_B" "$SANDBOX/out.txt"
reset
run_install --prefix "$PREFIX_A"
printf '# >>> ignis >>>\nexport SOMETHING=1\n# <<< ignis <<<\n' >> "$IGNIS_PROFILE_FILE"
run_install --prefix "$PREFIX_A"
check "install warns about a legacy block of unknown prefix" grep -qF 'ignis block for prefix (unknown)' "$SANDBOX/out.txt"
reset
run_install --prefix "$PREFIX_A"
run_install --prefix "$PREFIX_A"
check "no warning when the only block is this prefix's" sh -c "! grep -q 'ignis block for prefix' '$SANDBOX/out.txt'"

# (c) --dry-run reports the real outcome for a profile it would not edit
reset
printf '# >>> ignis >>>\nexport KEEP_ME=1\n' >> "$IGNIS_PROFILE_FILE"
before="$(snapshot)"
rm -rf "$PREFIX_A"
run_install --prefix "$PREFIX_A" --dry-run
check "dry-run unbalanced: profile unchanged" test "$(snapshot)" = "$before"
check "dry-run unbalanced: no 'write to' claim" sh -c "! grep -qF 'write to $IGNIS_PROFILE_FILE' '$SANDBOX/out.txt'"
check "dry-run unbalanced: says why" grep -q 'unbalanced' "$SANDBOX/out.txt"
check "dry-run unbalanced: prints the manual lines" grep -qF 'Add these lines' "$SANDBOX/out.txt"
reset
printf 'export THEIRS=1\n' > "$FOREIGN"
FAKE_OWNED_PATH="$FOREIGN" PATH="$SHIMS:$PATH" IGNIS_PROFILE_FILE="$FOREIGN" bash "$INSTALL" --prefix "$PREFIX_A" --dry-run </dev/null >"$SANDBOX/out.txt" 2>&1
check "dry-run foreign-owned: no 'write to' claim" sh -c "! grep -qF 'write to $FOREIGN' '$SANDBOX/out.txt'"
check "dry-run foreign-owned: says why" grep -qi 'owned by another user' "$SANDBOX/out.txt"
check "dry-run foreign-owned: prints the manual lines" grep -qF 'Add these lines' "$SANDBOX/out.txt"
reset
run_install --prefix "$PREFIX_A" --dry-run
check "dry-run of a writable profile still says 'write to'" grep -qF "write to $IGNIS_PROFILE_FILE" "$SANDBOX/out.txt"

# A block the previous installer wrote for fish: unprefixed markers around fish
# syntax, attributed to its prefix through the `set -gx IGNIS_STD_PATH` line.
FISH_LEGACY="$SANDBOX/legacy.fish"
fish_install() { SHELL=/usr/bin/fish IGNIS_PROFILE_FILE="$FISH_LEGACY" bash "$INSTALL" "$@" </dev/null >"$SANDBOX/out.txt" 2>&1; }
fish_uninstall() { SHELL=/usr/bin/fish IGNIS_PROFILE_FILE="$FISH_LEGACY" bash "$UNINSTALL" "$@" --force </dev/null >"$SANDBOX/out.txt" 2>&1; }
fish_legacy_block() { # fish_legacy_block <prefix>
  printf '# >>> ignis >>>\nset -gx IGNIS_STD_PATH "%s/share/ignis/std"\nfish_add_path "%s/bin"\n# <<< ignis <<<\n' "$1" "$1"
}
printf 'set -gx EDITOR vim\n' > "$FISH_LEGACY"
fish_legacy_block "$PREFIX_B" >> "$FISH_LEGACY"
fish_install --prefix "$PREFIX_A"
check "fish legacy block of another prefix: install warns with its prefix" grep -qF "ignis block for prefix $PREFIX_B" "$SANDBOX/out.txt"
check "fish legacy block of another prefix survives an install" grep -qF "$PREFIX_B/share/ignis/std" "$FISH_LEGACY"
fish_uninstall --prefix "$PREFIX_A"
check "fish legacy block of another prefix survives an uninstall" grep -qF "$PREFIX_B/share/ignis/std" "$FISH_LEGACY"
check "fish legacy block: other profile lines kept" grep -qxF 'set -gx EDITOR vim' "$FISH_LEGACY"
fish_install --prefix "$PREFIX_B"
check "fish legacy block is replaced by its own prefix's install" test "$(grep -c '^# >>> ignis >>>$' "$FISH_LEGACY")" = 0
check "fish install leaves one block for its prefix" test "$(grep -c '^# >>> ignis ' "$FISH_LEGACY")" = 1
printf 'set -gx EDITOR vim\n' > "$FISH_LEGACY"
fish_legacy_block "$PREFIX_B" >> "$FISH_LEGACY"
fish_uninstall --prefix "$PREFIX_B"
check "fish legacy block of the uninstalled prefix is removed" sh -c "! grep -qF 'ignis' '$FISH_LEGACY'"
check "fish legacy removal keeps other profile lines" grep -qxF 'set -gx EDITOR vim' "$FISH_LEGACY"

# --- the installer removes its own temporary directory ---------------------
LEAK_TMP="$SANDBOX/leak-tmp"
mkdir -p "$LEAK_TMP"
TMPDIR="$LEAK_TMP" run_install
check "install leaves no temporary directory behind" test -z "$(ls -A "$LEAK_TMP")"
TMPDIR="$LEAK_TMP" run_install --dry-run
check "dry-run install leaves no temporary directory behind" test -z "$(ls -A "$LEAK_TMP")"

exit "$FAILED"
