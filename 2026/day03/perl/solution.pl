#!/usr/bin/env perl
use strict;
use warnings;

my $input_file = '../input.txt';
open(my $fh, '<', $input_file) or die "Cannot open $input_file: $!";
chomp(my @rows = <$fh>);
close($fh);

my $height = @rows;
my $width  = length $rows[0];
my (@grid, @trees);
for my $y (0 .. $height - 1) {
    for my $x (0 .. $width - 1) {
        next unless substr($rows[$y], $x, 1) eq '#';
        $grid[$y][$x] = 1;
        push @trees, [$x, $y];
    }
}

sub is_tree {
    my ($x, $y) = @_;
    return $x >= 0 && $y >= 0 && $x < $width && $y < $height && $grid[$y][$x];
}

# Axis-aligned squares: each has a unique top-left corner and side length.
sub part1 {
    my $count = 0;
    for my $t (@trees) {
        my ($x, $y) = @$t;
        for my $d (1 .. $width - 1 - $x) {
            $count++ if is_tree($x, $y + $d) && is_tree($x + $d, $y) && is_tree($x + $d, $y + $d);
        }
    }
    return $count;
}

# Any rotation: treat each ordered pair as an edge, turn left to find the
# other two corners. Every square is found once per edge direction (4 times).
sub part2 {
    my $count = 0;
    for my $a (@trees) {
        my ($ax, $ay) = @$a;
        for my $b (@trees) {
            my ($dx, $dy) = ($b->[0] - $ax, $b->[1] - $ay);
            next if !$dx && !$dy;
            $count++ if is_tree($b->[0] - $dy, $b->[1] + $dx) && is_tree($ax - $dy, $ay + $dx);
        }
    }
    return $count / 4;
}

print "Part 1: ", part1(), "\n";
print "Part 2: ", part2(), "\n";
