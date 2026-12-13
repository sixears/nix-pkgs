0.0.19.0 2026-12-13
===================
- vlcp: add xset to path

0.0.18.0 2026-08-04
===================
- vlcp now turns off xset while it's running

0.0.17.0 2026-07-08
===================
- upgrade nixpkgs to 26.05, hpkgs to 0.0.58.0, bashHeader to 0.0.8.0

0.0.16.0 2026-07-05
===================
- honestly, not sure

0.0.15.0 2025-05-26
===================
- +tmux, tmux-man

0.0.14.0 2025-05-06
===================
- path-edit: handle empty paths without crashing

0.0.13.0 2025-04-11
===================
- move path-edit, paths here from base-scripts so they can be shared with, emacs-server

0.0.12.0 2025-04-08
===================
- fix cpu-temperature to not spam stderr (which is sent to sway.log)

0.0.11.0 2024-07-12
===================
- +pa-mic-toggle
- +example

0.0.10.2 2024-02-18
===================
- more settings

0.0.10.1 2024-02-18
===================
- cpu-temp output '?' if no line matched

0.0.10.0 2024-02-18
===================
- +cpu-temperature,+cpu-temp

0.0.9.2 2024-02-16
==================
- better error messages from pidkill

0.0.9.1 2024-02-08
==================
- fix required libs for replace.hs

0.0.9.0 2024-02-08
==================
- replace now uses Options.Applicative, supports '--', '--help', and uses pairs of
  arguments

0.0.8.0 2024-02-07
==================
- +replace

0.0.7.0 2024-02-05
==================
- +settings.vlc-lockfile

0.0.6.0 2024-02-01
==================
- +pidkill

0.0.5.0 2024-01-31
==================
- +vlcp

0.0.4.0 2024-01-31
==================
- +flock-run-pid

0.0.3.0 2024-01-01
==================
- +swap-summary

0.0.2.0 2024-01-01
==================
- +swap-summarize

0.0.1.5 2023-12-28
==================
- byobu: add $WAYLAND_DISPLAY

0.0.1.4 2023-12-27
==================
- byobu: add $SWAYSOCK

0.0.1.3 2023-09-13
==================
- byobu: add $XDG_RUNTIME_DIR

0.0.1.2 2023-09-12
==================
- byobu: add $DBUS_SESSION_BUS_ADDRESS

0.0.1.1 2023-05-24
==================
- byobu: add $DISPLAY

0.0.1.0 2023-05-04
==================
- +byobu

0.0.0.0 2023-05-04
===================
- +touchpad
