#!/bin/sh
# Open a hydra session transcript as markdown in emacs (tui.hotkeys).
set -e

if [ -z "$1" ]; then
    echo "no session to export" >&2
    exit 1
fi

out="$HOME/.tmux.hardcopy.md"
hydra session transcript "$1" --out "$out" >/dev/null
emacsedit.sh -w -n "$out" >/dev/null 2>&1
