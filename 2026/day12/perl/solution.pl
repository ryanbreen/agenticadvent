#!/usr/bin/env perl
use strict;
use warnings;
use v5.10;
use List::Util qw(min);

# Day 12: Unfathomable Workshop
#
# A block is a room expanded k times. Its only interface is its boundary
# doors (one per room edge, at the room's centre). For each block we keep
# the shortest distances between the doors that connect to another door,
# and build a level-k block from the 19x19 level-(k-1) blocks of its map.

use constant { N => 19, MID => 9, LEVELS => 9 };
my %DOOR_CELL = (N => [0, MID], S => [N - 1, MID], W => [MID, 0], E => [MID, N - 1]);

sub parse_rooms {
    my ($text) = @_;
    my %rooms;
    my $grid = qr/(?:.+\n){${\ N}}/;
    while ($text =~ /Room "(.)":\n\n($grid)\n($grid)/g) {
        $rooms{$1} = { map => [split /\n/, $2], maze => [split /\n/, $3] };
    }
    return \%rooms;
}

# Steps from a cell to every reachable cell of a maze.
sub bfs {
    my ($maze, $r, $c) = @_;
    my %dist = ("$r,$c" => 0);
    my @queue = ([$r, $c]);
    while (my $cell = shift @queue) {
        my ($y, $x) = @$cell;
        for my $step ([1, 0], [-1, 0], [0, 1], [0, -1]) {
            my ($ny, $nx) = ($y + $step->[0], $x + $step->[1]);
            next if $ny < 0 || $nx < 0 || $ny >= N || $nx >= N;
            next if substr($maze->[$ny], $nx, 1) ne '.' || exists $dist{"$ny,$nx"};
            $dist{"$ny,$nx"} = $dist{"$y,$x"} + 1;
            push @queue, [$ny, $nx];
        }
    }
    return \%dist;
}

# Level 0: a single mundane room, doors named by side with position 0.
sub room_block {
    my ($maze) = @_;
    my %block;
    for my $from (sort keys %DOOR_CELL) {
        my $dist = bfs($maze, @{ $DOOR_CELL{$from} });
        for my $to (grep { $_ ne $from } sort keys %DOOR_CELL) {
            my $d = $dist->{ join ',', @{ $DOOR_CELL{$to} } };
            $block{$from . 0}{$to . 0} = $d if defined $d;
        }
    }
    return \%block;
}

# Minimal binary min-heap of [priority, value] pairs.
sub heap_push {
    my ($heap, $item) = @_;
    my $i = push @$heap, $item;
    $i--;
    while ($i > 0) {
        my $parent = ($i - 1) >> 1;
        last if $heap->[$parent][0] <= $heap->[$i][0];
        @$heap[$parent, $i] = @$heap[$i, $parent];
        $i = $parent;
    }
}

sub heap_pop {
    my ($heap) = @_;
    my $top  = $heap->[0];
    my $last = pop @$heap;
    if (@$heap) {
        $heap->[0] = $last;
        my $i = 0;
        while (1) {
            my ($l, $r, $m) = (2 * $i + 1, 2 * $i + 2, $i);
            $m = $l if $l < @$heap && $heap->[$l][0] < $heap->[$m][0];
            $m = $r if $r < @$heap && $heap->[$r][0] < $heap->[$m][0];
            last if $m == $i;
            @$heap[$m, $i] = @$heap[$i, $m];
            $i = $m;
        }
    }
    return $top;
}

sub dijkstra {
    my ($graph, $source) = @_;
    my %dist = ($source => 0);
    my @heap = ([0, $source]);
    while (@heap) {
        my ($d, $u) = @{ heap_pop(\@heap) };
        next if $d > $dist{$u};
        while (my ($v, $w) = each %{ $graph->{$u} }) {
            next if exists $dist{$v} && $dist{$v} <= $d + $w;
            $dist{$v} = $d + $w;
            heap_push(\@heap, [$dist{$v}, $v]);
        }
    }
    return \%dist;
}

# Level k: stitch the 19x19 level-(k-1) blocks together and measure the
# distances between the doors on the outer boundary.
sub build_block {
    my ($rooms, $cache, $name, $level) = @_;
    return $cache->{$name, $level} //= do {
        my $size = N**($level - 1);
        my ($map, %graph, @boundary) = $rooms->{$name}{map};
        for my $i (0 .. N - 1) {
            for my $j (0 .. N - 1) {
                my $sub = $level == 1
                    ? ($cache->{ substr($map->[$i], $j, 1), 0 } //= room_block($rooms->{ substr($map->[$i], $j, 1) }{maze}))
                    : build_block($rooms, $cache, substr($map->[$i], $j, 1), $level - 1);
                for my $from (keys %$sub) {
                    my $u = "$i,$j,$from";
                    $graph{$u}{"$i,$j,$_"} = $sub->{$from}{$_} for keys %{ $sub->{$from} };
                    my ($side, $pos) = $from =~ /^(.)(\d+)$/;
                    my ($di, $dj, $opposite) = $side eq 'E' ? (0, 1, 'W') : $side eq 'S' ? (1, 0, 'N') : ();
                    if ($opposite && $i + $di < N && $j + $dj < N) {
                        my $v = ($i + $di) . ',' . ($j + $dj) . ",$opposite$pos";
                        $graph{$u}{$v} = $graph{$v}{$u} = 1;
                    }
                    my $edge = $side eq 'N' ? $i == 0 : $side eq 'S' ? $i == N - 1
                             : $side eq 'W' ? $j == 0 : $j == N - 1;
                    my $along = $side =~ /[NS]/ ? $j : $i;
                    push @boundary, [$u, $side . ($along * $size + $pos)] if $edge;
                }
            }
        }
        my %block;
        for my $from (@boundary) {
            my $dist = dijkstra(\%graph, $from->[0]);
            for my $to (@boundary) {
                next if $to->[0] eq $from->[0] || !exists $dist->{ $to->[0] };
                $block{ $from->[1] }{ $to->[1] } = $dist->{ $to->[0] };
            }
        }
        \%block;
    };
}

sub part1 {
    my ($rooms) = @_;
    my $block = build_block($rooms, {}, 'T', LEVELS);
    return min map { @{ $block->{$_} }{ grep { /^E/ } keys %{ $block->{$_} } } }
               grep { /^W/ } keys %$block;
}

sub part2 {
    # The final day's second star is free: there is nothing to compute.
    return 0;
}

open my $fh, '<', '../input.txt' or die "Cannot open ../input.txt: $!";
my $text = do { local $/; <$fh> };
close $fh;

my $rooms = parse_rooms($text);
say 'Part 1: ', part1($rooms);
say 'Part 2: ', part2();
