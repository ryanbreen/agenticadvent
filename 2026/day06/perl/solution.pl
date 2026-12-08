#!/usr/bin/env perl
use strict;
use warnings;

my $input_file = '../input.txt';
open(my $fh, '<', $input_file) or die "Cannot open $input_file: $!";

my %adj;
while (<$fh>) {
    my ($id, $list) = /^(\d+)-([\d,]+)/ or next;
    for my $other (split /,/, $list) {
        $adj{$id}{$other} = 1;
        $adj{$other}{$id} = 1;
    }
}
close($fh);

sub distances_from {
    my ($start) = @_;
    my %dist = ($start => 0);
    my @queue = ($start);
    for my $node (@queue) {
        for my $next (keys %{ $adj{$node} }) {
            next if exists $dist{$next};
            $dist{$next} = $dist{$node} + 1;
            push @queue, $next;
        }
    }
    return \%dist;
}

# The grid is n x n, so corners are the nodes with exactly two neighbours.
my $side = sqrt(scalar keys %adj);
my @corners = sort { $a <=> $b } grep { keys %{ $adj{$_} } == 2 } keys %adj;

# Distances from two adjacent corners give every node's grid coordinates.
my $corner_a = $corners[0];
my $dist_a   = distances_from($corner_a);
my ($corner_b) = grep { $dist_a->{$_} == $side - 1 } @corners;
my $dist_b   = distances_from($corner_b);

my %pos;
for my $id (keys %$dist_a) {
    my $x = ($dist_a->{$id} - $dist_b->{$id} + $side - 1) / 2;
    $pos{$id} = [ $x, $dist_a->{$id} - $x ];
}

my $mid = ($side - 1) / 2;
my ($center) = grep { $pos{$_}[0] == $mid && $pos{$_}[1] == $mid } keys %pos;
print "Part 1: $center\n";

# Find the rotation/reflection that sends lights 1, 2 and 3 to their targets.
my %target = (1 => [ 47, 30 ], 2 => [ 29, 59 ], 3 => [ 56, 35 ]);
my ($ox, $oy) = @{ $pos{1} };

my @orientations = map { my $s = $_; map { [ $s, 0, 0, $_ ], [ 0, $s, $_, 0 ] } (1, -1) } (1, -1);
my @part2;
for my $o (@orientations) {
    my ($ax, $bx, $ay, $by) = @$o;
    my $apply = sub {
        my ($x, $y) = @{ $pos{ $_[0] } };
        return ($ax * ($x - $ox) + $bx * ($y - $oy), $ay * ($x - $ox) + $by * ($y - $oy));
    };
    my $fits = !grep {
        my ($dx, $dy) = $apply->($_);
        $dx + $target{1}[0] != $target{$_}[0] || $dy + $target{1}[1] != $target{$_}[1];
    } (2, 3);
    next unless $fits;
    my ($dx, $dy) = $apply->(2026);
    @part2 = ($dx + $target{1}[0], $dy + $target{1}[1]);
    last;
}
print "Part 2: ", join(',', @part2), "\n";
