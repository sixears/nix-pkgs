{ pkgs }: pkgs.writers.writeBashBin "vlcp" ''

flock=${pkgs.util-linux}/bin/flock
vlc=${pkgs.vlc}/bin/vlc
xset=${pkgs.xset}/bin/xset

uid="$(${pkgs.coreutils}/bin/id --user)"
lockf=/run/user/$uid/vlc.pid

trap "$xset s on" EXIT
$xset s off
PATH="''${pkgs.xset}/bin:$PATH"
$flock --shared --no-fork $lockf $vlc --fullscreen --play-and-exit "$@"
''

# Local Variables:
# mode: sh
# End:
