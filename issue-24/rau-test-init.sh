#!/usr/bin/env bash

set -eu

export XDG_SESSION_TYPE=wayland
export XDG_SESSION_DESKTOP=Râu
export XDG_CURRENT_DESKTOP=Râu
export GDK_BACKEND=wayland
#export WLR_WL_OUTPUTS=1
#export XKB_DEFAULT_LAYOUT=de

while :; do
    emacs -Q -L .. -L . -l issue-24-init.el
    printf 'rau exited with %d, restarting in 2s\n' "$?" >&2
    sleep 0.1
done
