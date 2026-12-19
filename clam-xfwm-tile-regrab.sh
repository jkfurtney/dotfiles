#!/bin/sh
# Re-grab xfwm4's Super+arrow window-tiling keys at X session start.
#
# On clam, /etc/default/keyboard applies `setxkbmap -option ctrl:nocaps`
# when the X session starts, which rewrites the modifier map and
# invalidates xfwm4's existing passive key grabs (see CLAUDE.md "clam
# setup" gotcha 1). The symptom: some Super+arrow tile shortcuts
# (e.g. Super+Right / Command+Right) silently stop working while others
# still fire. Nudging each binding -- writing a throwaway value and then
# the real one back -- makes xfwm4 re-read the channel and re-grab the
# key with the current modifier map.
#
# Run at login via ~/.config/autostart/clam-xfwm-tile-regrab.desktop.
# The sleep lets setxkbmap and xfwm4's own startup grabs settle first.

sleep 3

ch=xfce4-keyboard-shortcuts
for key in '<Super>Left' '<Super>Right' '<Super>Up' '<Super>Down'; do
    prop="/xfwm4/custom/$key"
    val=$(xfconf-query -c "$ch" -p "$prop" 2>/dev/null) || continue
    [ -n "$val" ] || continue
    xfconf-query -c "$ch" -p "$prop" -s "${val}_tmp"
    xfconf-query -c "$ch" -p "$prop" -s "$val"
done
