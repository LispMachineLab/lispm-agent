#!/bin/sh
# SPDX-License-Identifier: AGPL-3.0-or-later
# Exercise the rendered text terminal, not a buffer dump or the user's tmux.
set -eu
out=$1
shift
mkdir -p "$out"
run=$(mktemp -d "$out/tty-XXXXXXXX")
home=$(mktemp -d)
echo "Terminal artifacts: $run"

# Address only the server on this test's private socket.
tm() {
    env -i HOME="$home" LANG=C.UTF-8 PATH="$PATH" TERM=xterm-256color \
        tmux -u -f /dev/null -S "$home/test.sock" "$@"
}
# Shut down that server before removing its disposable profile.
cleanup() {
    tm kill-server 2>/dev/null || :
    rm -rf "$home"
}
trap cleanup EXIT

# A resize first soft-wraps the old frame. Wait for Emacs to redraw the
# entire box and both input rules, even if every expected word is visible.
layout_ready() {
    [ "$(wc -l < "$1")" -eq "$height" ] &&
        grep -Eq '╭(─)+╮$' "$1" &&
        grep -Eq '╰(─)+╯$' "$1" &&
        [ "$(grep -Ec '│ (─)+$' "$1")" -eq 2 ] &&
        ! grep -Eq '\\\\$' "$1"
}

# Poll the real terminal cells, preserving the last frame even on failure.
capture() {
    file="$run/$1.txt"
    shift
    attempts=0
    while [ "$attempts" -lt 150 ]; do
        tm capture-pane -p > "$file"
        ready=true
        for text do
            if ! grep -Fq -- "$text" "$file"; then ready=false; break; fi
        done
        if "$ready" && layout_ready "$file"; then return; fi
        attempts=$((attempts + 1))
        sleep 0.1
    done
    echo "Terminal layout did not settle in $file" >&2
    if ! "$ready"; then echo "Missing '$text'" >&2; fi
    cat "$file" >&2
    exit 1
}

height=36
tm new-session -d -x 128 -y "$height" "$@" -L lisp -l lispm-terminal --eval '
  (progn
    (when (display-graphic-p) (kill-emacs 2))
    (setq lispm-setup-on-start nil lispm-secret-available-functions nil
          lispm-language (quote en) lispm-git nil lispm-merkle-auto-snapshot nil
          lispm-backend (quote demo) lispm-backends (quote ((demo :api anthropic :model "mini")))
          lispm-api-function (lambda (&rest _) (error "Unexpected model call")))
    (make-directory "~/project/" t)
    (lispm-terminal (lispm-start (quote assistant) (expand-file-name "~/project/"))))'
capture welcome "Sessions" "Welcome to LispM!" "/model and /effort" "cwd: ~/project/" \
    "model: mini via demo" "role: assistant" "λ >>" "C-j newline"
tm send-keys -l "Draft 3"
tm send-keys C-j
tm send-keys -l "Next line"
capture draft "λ >> Draft 3" "│      Next line" "C-j newline"
height=32
tm resize-window -x 92 -y "$height"
capture narrow "Sessions" "Welcome to LispM!" "cwd: ~/project/" "model: mini via demo" \
    "effort: medium" "role:" "λ >> Draft 3" "│      Next line" "C-j newline"
