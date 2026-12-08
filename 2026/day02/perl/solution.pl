#!/usr/bin/env perl
use strict;
use warnings;

my $input_file = '../input.txt';
open(my $fh, '<', $input_file) or die "Cannot open $input_file: $!";
chomp(my $program = <$fh>);
close($fh);

my %index;
@index{ split //, 'roygbv' } = 0 .. 5;
my @colors = split //, $program;

# Distance from position $from to the next waypoint at $to (a full lap if equal).
sub distance {
    my ($from, $to) = @_;
    return ($to - $from) % 6 || 6;
}

sub part1 {
    my ($pos, $total) = (0, 0);
    for my $color (@colors) {
        my $to = $index{$color};
        $total += distance($pos, $to);
        $pos = $to;
    }
    return $total;
}

sub part2 {
    my @left = (0) x 6;
    $left[ $index{$_} ]++ for @colors;

    my ($pos, $total) = (0, 0);
    for (1 .. @colors) {
        my ($best, $best_dist) = (undef, 0);
        for my $to (grep { $left[$_] } 0 .. 5) {
            my $d = distance($pos, $to);
            ($best, $best_dist) = ($to, $d) if $d > $best_dist;
        }
        $left[$best]--;
        $total += $best_dist;
        $pos = $best;
    }
    return $total;
}

print "Part 1: ", part1(), "\n";
print "Part 2: ", part2(), "\n";
