#!/usr/bin/perl
#keeps old links working: the calculator is now ftc.py in the same directory
exec './ftc.py' or die "cannot run ftc.py: $!\n";
