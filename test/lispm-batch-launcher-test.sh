#!/bin/sh
# Copyright (C) 2026  Ryan.K
# SPDX-License-Identifier: AGPL-3.0-or-later
#
# Exercises bin/lispm-batch path resolution for developer sibling checkouts
# and the install.sh layout (~/.lispm/sys, ~/.lispm/user, /opt/lispm/emacs).

set -eu

repo_root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
script=$repo_root/bin/lispm-batch
failures=0

fail() {
  printf 'FAIL: %s\n' "$1" >&2
  failures=$((failures + 1))
}

pass() {
  printf 'PASS: %s\n' "$1"
}

require() {
  if [ "$1" = 1 ]; then
    pass "$2"
  else
    fail "$2"
  fi
}

# True when NEEDLE appears as a whole line in HAYSTACK.
has_line() {
  haystack=$1
  needle=$2
  printf '%s\n' "$haystack" | grep -Fqx -- "$needle"
}

# Stub Emacs: print $0 and argv one per line, then exit successfully.
make_stub_emacs() {
  stub=$1
  cat > "$stub" <<'EOF'
#!/bin/sh
printf '%s\n' "$0" "$@"
printf 'LISPM_PACKAGE_USER_DIR=%s\n' "${LISPM_PACKAGE_USER_DIR:-}"
exit 0
EOF
  chmod +x "$stub"
}

# Minimal PATH with no `emacs`, so discovery can reach /opt/lispm.
make_path_without_emacs() {
  dest=$1
  mkdir -p "$dest"
  for cmd in sh ls sort tail env dirname pwd; do
    if [ -x "/bin/$cmd" ]; then
      ln -sf "/bin/$cmd" "$dest/$cmd"
    elif [ -x "/usr/bin/$cmd" ]; then
      ln -sf "/usr/bin/$cmd" "$dest/$cmd"
    fi
  done
}

# --- Developer sibling-checkout layout: ../lispm-auth and .deps win ---
dev=$(mktemp -d "${TMPDIR:-/tmp}/lispm-batch-dev.XXXXXX")
cleanup_dev() { rm -rf "$dev"; }
trap cleanup_dev EXIT

mkdir -p "$dev/lispm-agent/bin" "$dev/lispm-agent/lisp" \
  "$dev/lispm-agent/.deps" "$dev/lispm-auth" "$dev/lispm-ui"
cp "$script" "$dev/lispm-agent/bin/lispm-batch"
chmod +x "$dev/lispm-agent/bin/lispm-batch"
make_stub_emacs "$dev/stub-emacs"

# Poison install.sh locations so a mistaken fallback would show up.
mkdir -p "$dev/home/.lispm/user/lispm-desktop-components/lispm-auth-0.0.1" \
  "$dev/home/.lispm/user/elpa"
: > "$dev/lispm-auth/lispm-auth.el"
: > "$dev/home/.lispm/user/lispm-desktop-components/lispm-auth-0.0.1/lispm-auth.el"

dev_out=$(
  HOME="$dev/home" \
  EMACS="$dev/stub-emacs" \
  "$dev/lispm-agent/bin/lispm-batch" --prompt hi
)

if has_line "$dev_out" "$dev/lispm-auth"; then
  require 1 "dev layout prefers sibling lispm-auth"
else
  require 0 "dev layout prefers sibling lispm-auth (got: $dev_out)"
fi
case $dev_out in
  *"LISPM_PACKAGE_USER_DIR=$dev/lispm-agent/.deps"*)
    require 1 "dev layout prefers repo .deps for package-user-dir"
    ;;
  *)
    require 0 "dev layout prefers repo .deps (got: $dev_out)"
    ;;
esac
case $dev_out in
  *lispm-auth-0.0.1*) require 0 "dev layout must not fall back to install auth" ;;
  *) require 1 "dev layout does not use install.sh auth when sibling exists" ;;
esac

cleanup_dev
trap - EXIT

# --- install.sh layout: no sibling auth, no .deps ---
inst=$(mktemp -d "${TMPDIR:-/tmp}/lispm-batch-inst.XXXXXX")
cleanup_inst() { rm -rf "$inst"; }
trap cleanup_inst EXIT

mkdir -p \
  "$inst/home/.lispm/sys/lispm-agent/bin" \
  "$inst/home/.lispm/sys/lispm-agent/lisp" \
  "$inst/home/.lispm/sys/lispm-ui" \
  "$inst/home/.lispm/user/lispm-desktop-components/lispm-auth-0.2.9" \
  "$inst/home/.lispm/user/lispm-desktop-components/lispm-auth-0.2.12" \
  "$inst/home/.lispm/user/elpa/mcp-0.1.0" \
  "$inst/opt/lispm/emacs/bin"
cp "$script" "$inst/home/.lispm/sys/lispm-agent/bin/lispm-batch"
# Rewrite hard-coded Emacs candidates: map /opt/lispm into $inst, and point
# macOS Homebrew / Emacs.app paths at nonexistent $inst paths so discovery
# reaches /opt/lispm on machines where those binaries exist.
sed \
  -e "s|/opt/homebrew/bin/emacs|$inst/no-homebrew/emacs|g" \
  -e "s|/Applications/Emacs.app/Contents/MacOS/Emacs|$inst/no-emacs-app/Emacs|g" \
  -e "s|/opt/lispm/emacs/bin/emacs|$inst/opt/lispm/emacs/bin/emacs|g" \
  "$inst/home/.lispm/sys/lispm-agent/bin/lispm-batch" \
  > "$inst/home/.lispm/sys/lispm-agent/bin/lispm-batch.new"
mv "$inst/home/.lispm/sys/lispm-agent/bin/lispm-batch.new" \
  "$inst/home/.lispm/sys/lispm-agent/bin/lispm-batch"
chmod +x "$inst/home/.lispm/sys/lispm-agent/bin/lispm-batch"
make_stub_emacs "$inst/opt/lispm/emacs/bin/emacs"
: > "$inst/home/.lispm/user/lispm-desktop-components/lispm-auth-0.2.9/lispm-auth.el"
: > "$inst/home/.lispm/user/lispm-desktop-components/lispm-auth-0.2.12/lispm-auth.el"
# Stray archive must not beat directory matches when picking lispm-auth-*.
: > "$inst/home/.lispm/user/lispm-desktop-components/lispm-auth-9.9.9.tar.gz"

make_path_without_emacs "$inst/minpath"
inst_out=$(
  HOME="$inst/home" \
  PATH="$inst/minpath" \
  env -u EMACS -u AUTH_LISP -u LISPM_PACKAGE_USER_DIR -u LISPM_HOME \
  "$inst/home/.lispm/sys/lispm-agent/bin/lispm-batch" --prompt hi
)

case $inst_out in
  *"LISPM_PACKAGE_USER_DIR=$inst/home/.lispm/user/elpa"*)
    require 1 "install layout uses ~/.lispm/user/elpa"
    ;;
  *)
    require 0 "install layout uses ~/.lispm/user/elpa (got: $inst_out)"
    ;;
esac

auth_v12=$inst/home/.lispm/user/lispm-desktop-components/lispm-auth-0.2.12
auth_v9=$inst/home/.lispm/user/lispm-desktop-components/lispm-auth-0.2.9
if has_line "$inst_out" "$auth_v12"; then
  require 1 "install layout picks highest lispm-auth-* version"
elif has_line "$inst_out" "$auth_v9"; then
  require 0 "install layout should prefer 0.2.12 over 0.2.9"
else
  require 0 "install layout resolves lispm-auth-* (got: $inst_out)"
fi

first=$(printf '%s\n' "$inst_out" | head -n 1)
if [ "$first" = "$inst/opt/lispm/emacs/bin/emacs" ]; then
  require 1 "install layout discovers /opt/lispm/emacs/bin/emacs"
else
  require 0 "install layout discovers /opt/lispm/emacs (got first arg: $first)"
fi

# Explicit AUTH_LISP / LISPM_PACKAGE_USER_DIR / EMACS overrides still win.
override_auth=$inst/custom-auth
override_elpa=$inst/custom-elpa
mkdir -p "$override_auth" "$override_elpa"
make_stub_emacs "$inst/custom-emacs"
over_out=$(
  HOME="$inst/home" \
  EMACS="$inst/custom-emacs" \
  AUTH_LISP="$override_auth" \
  LISPM_PACKAGE_USER_DIR="$override_elpa" \
  "$inst/home/.lispm/sys/lispm-agent/bin/lispm-batch" --prompt hi
)
if has_line "$over_out" "$override_auth"; then
  require 1 "AUTH_LISP env override wins"
else
  require 0 "AUTH_LISP env override wins (got: $over_out)"
fi
case $over_out in
  *"LISPM_PACKAGE_USER_DIR=$override_elpa"*)
    require 1 "LISPM_PACKAGE_USER_DIR env override wins"
    ;;
  *)
    require 0 "LISPM_PACKAGE_USER_DIR env override wins (got: $over_out)"
    ;;
esac
first_over=$(printf '%s\n' "$over_out" | head -n 1)
if [ "$first_over" = "$inst/custom-emacs" ]; then
  require 1 "EMACS env override wins"
else
  require 0 "EMACS env override wins (got: $first_over)"
fi

# LISPM_HOME custom root when agent tree has no user/ components.
custom_home=$inst/custom-lispm
mkdir -p \
  "$custom_home/user/lispm-desktop-components/lispm-auth-1.0.0" \
  "$custom_home/user/elpa"
: > "$custom_home/user/lispm-desktop-components/lispm-auth-1.0.0/lispm-auth.el"
alt=$(mktemp -d "${TMPDIR:-/tmp}/lispm-batch-alt.XXXXXX")
mkdir -p "$alt/sys/lispm-agent/bin" "$alt/sys/lispm-agent/lisp"
cp "$script" "$alt/sys/lispm-agent/bin/lispm-batch"
chmod +x "$alt/sys/lispm-agent/bin/lispm-batch"
make_stub_emacs "$alt/emacs"
mkdir -p "$inst/empty-home"
home_out=$(
  HOME="$inst/empty-home" \
  LISPM_HOME="$custom_home" \
  EMACS="$alt/emacs" \
  env -u AUTH_LISP -u LISPM_PACKAGE_USER_DIR \
  "$alt/sys/lispm-agent/bin/lispm-batch" --prompt hi
)
if has_line "$home_out" "$custom_home/user/lispm-desktop-components/lispm-auth-1.0.0"; then
  require 1 "LISPM_HOME supplies lispm-auth components"
else
  require 0 "LISPM_HOME supplies lispm-auth (got: $home_out)"
fi
case $home_out in
  *"LISPM_PACKAGE_USER_DIR=$custom_home/user/elpa"*)
    require 1 "LISPM_HOME supplies user/elpa"
    ;;
  *)
    require 0 "LISPM_HOME supplies user/elpa (got: $home_out)"
    ;;
esac
rm -rf "$alt"

# No .deps and no user/elpa: must not emit package-initialize / empty package-user-dir
# (Emacs treats (file-directory-p "") as t / CWD).
noelpa=$(mktemp -d "${TMPDIR:-/tmp}/lispm-batch-noelpa.XXXXXX")
mkdir -p \
  "$noelpa/home/.lispm/sys/lispm-agent/bin" \
  "$noelpa/home/.lispm/sys/lispm-agent/lisp" \
  "$noelpa/home/.lispm/user/lispm-desktop-components/lispm-auth-0.1.0"
cp "$script" "$noelpa/home/.lispm/sys/lispm-agent/bin/lispm-batch"
chmod +x "$noelpa/home/.lispm/sys/lispm-agent/bin/lispm-batch"
make_stub_emacs "$noelpa/emacs"
: > "$noelpa/home/.lispm/user/lispm-desktop-components/lispm-auth-0.1.0/lispm-auth.el"
noelpa_out=$(
  HOME="$noelpa/home" \
  EMACS="$noelpa/emacs" \
  env -u AUTH_LISP -u LISPM_PACKAGE_USER_DIR -u LISPM_HOME \
  "$noelpa/home/.lispm/sys/lispm-agent/bin/lispm-batch" --prompt hi
)
case $noelpa_out in
  *package-user-dir* | *package-initialize*)
    require 0 "empty ELPA skips package-initialize (got: $noelpa_out)"
    ;;
  *)
    require 1 "empty ELPA skips package-initialize"
    ;;
esac
rm -rf "$noelpa"

cleanup_inst
trap - EXIT

# Source script sanity: help exits 0 and mentions Usage.
if "$script" --help | head -n 1 | grep -q Usage; then
  require 1 "lispm-batch --help prints Usage"
else
  require 0 "lispm-batch --help prints Usage"
fi

# Script text includes the install.sh Emacs fallback (not only the sed'd copy).
if grep -q '/opt/lispm/emacs/bin/emacs' "$script"; then
  require 1 "bin/lispm-batch checks /opt/lispm/emacs/bin/emacs"
else
  require 0 "bin/lispm-batch checks /opt/lispm/emacs/bin/emacs"
fi

if [ "$failures" -ne 0 ]; then
  printf '\n%d failure(s)\n' "$failures" >&2
  exit 1
fi
printf '\nAll lispm-batch launcher tests passed.\n'
exit 0
