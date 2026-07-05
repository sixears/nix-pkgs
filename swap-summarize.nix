# -*- mode: perl -*-

{ pkgs, ... }:

pkgs.writers.writePerlBin "swap-summarize" { libraries = [ ]; } ''
# Pragma ------------------------------

use 5.30.0;
use strict;
use warnings;

my ($total, $used);

while (<>) {
  chomp;
  my @cols = split ' ', $_;
  $total += $cols[0];
  $used  += $cols[1];
}

printf "%d%% %3.1f/%dGiB\n",
       ($used/$total*100), ($used/1024**3), ($total/1024**3);
''
