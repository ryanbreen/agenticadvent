#!/usr/bin/env perl
use strict;
use warnings;

my $input_file = '../input.txt';
open my $fh, '<', $input_file or die "Cannot open $input_file: $!";
my %count;
while (my $id = <$fh>) {
    $id =~ s/\s+\z//;
    $count{$id}++ if length $id;
}
close $fh;

my @ids = sort { $count{$b} <=> $count{$a} || $a <=> $b } keys %count;

sub product {
    my $p = 1;
    $p *= $_ for @_;
    return $p;
}

print "Part 1: ", product(@ids[0 .. 2]), "\n";
print "Part 2: ", product(@ids[-3 .. -1]), "\n";
