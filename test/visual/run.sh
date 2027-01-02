#!/bin/sh
# SPDX-License-Identifier: AGPL-3.0-or-later
# Run on an isolated X server only. Never inherit a workstation display.
set -eu
if [ "$(uname -s)" != Linux ]; then
    echo "Use Linux with Xvfb or the Agent visual CI job." >&2
    exit 2
fi
desktop=$1
output=$2
baseline=$3
shift 3
profile="$desktop/test/visual/lispm-desktop-visual-profile.el"
test -f "$profile" || { echo "Missing Desktop visual suite at $desktop" >&2; exit 2; }
if [ -n "$baseline" ]; then
    baseline=$(cd "$baseline" && pwd -P)
fi
mkdir -p "$output"
output=$(cd "$output" && pwd -P)
if [ -n "$baseline" ]; then
    case "$output/" in "$baseline/"*) echo "Keep output outside the reference tree" >&2; exit 2 ;; esac
fi
run=$(mktemp -d "$output/run-XXXXXXXX")
echo "Visual artifacts: $run"
home=$(mktemp -d)
trap 'rm -rf "$home"' EXIT
mkdir -p "$home/.emacs.d" "$home/tmp"
cp "$profile" "$home/.emacs.d/early-init.el"
# Set the profile before xvfb-run creates its private XAUTHORITY.
if ! env -i PATH="$PATH" HOME="$home" TMPDIR="$home/tmp" LANG=C.UTF-8 \
    LISPM_VISUAL_RUN="$run" ${baseline:+LISPM_VISUAL_REFERENCE="$baseline"} \
    timeout -k 5 100 xvfb-run -a -s "-screen 0 1280x900x24 -nolisten tcp" \
    "$@" --init-directory "$home/.emacs.d" --no-site-file --no-site-lisp \
    --no-desktop --no-splash --no-blinking-cursor --font "DejaVu Sans Mono-12" \
    -L "$desktop/lisp" -L "$desktop/test/visual" -L lisp -L test/visual \
    --eval '(condition-case err
                (progn (require (quote lispm-agent-visual)) (lispm-agent-visual-main))
              (error (princ (format "Visual setup failed: %S\n" err)
                            (function external-debugging-output)) (kill-emacs 2)))' \
    >"$run/emacs.log" 2>&1; then
    cat "$run/emacs.log" >&2
    if [ -f "$run/report.json" ]; then cat "$run/report.json" >&2; fi
    exit 1
fi
test -s "$run/report.json"
for name in welcome draft effort; do test -s "$run/lispm-agent-visual-welcome/$name.png"; done
for name in waiting selected; do test -s "$run/lispm-agent-visual-approval/$name.png"; done
