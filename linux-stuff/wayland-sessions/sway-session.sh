#!/bin/bash

#
# This script introduces a mechanism to set environment vars before sway starts.
#
source "$HOME/.config/environment.sh"

# These settings address sway hanging. One workaround: spam Ctrl+Meta+Q. Better workaround: these env vars.
export WLR_DRM_NO_ATOMIC=1
export WLR_NO_HARDWARE_CURSORS=1

exec /usr/bin/sway -d "$@" 2> "$HOME/sway-debug.log"
