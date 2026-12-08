#!/usr/bin/env perl
use strict;
use warnings;

# Smallest p such that every position i of $barcode, grouped by i mod p,
# holds at most one distinct known color ('?' matches anything).
sub shortest_period {
    my ($barcode) = @_;
    my $len = length $barcode;
    return 1 if $len == 0;

    PERIOD: for my $p (1 .. $len) {
        my @slot;
        for my $i (0 .. $len - 1) {
            my $c = substr $barcode, $i, 1;
            next if $c eq '?';
            my $s = $i % $p;
            if (defined $slot[$s]) {
                next PERIOD if $slot[$s] ne $c;
            } else {
                $slot[$s] = $c;
            }
        }
        return $p;
    }
}

open my $fh, '<', '../input.txt' or die "Cannot open ../input.txt: $!";
chomp(my @barcodes = <$fh>);
close $fh;

my $part1 = 0;
$part1 += shortest_period($_) for @barcodes;

print "Part 1: $part1\n";
print "Part 2: ", shortest_period(join '', @barcodes), "\n";
