#!/usr/bin/env perl
use strict;
use warnings;
use List::Util qw(min);

my @DIRS = ([-1, 0], [1, 0], [0, -1], [0, 1]);

sub read_regions {
    my ($file) = @_;
    open(my $fh, '<', $file) or die "Cannot open $file: $!";
    local $/ = "";
    my @regions = map { [split /\n/] } grep { /\S/ } <$fh>;
    close($fh);
    return @regions;
}

# Number the open cells and build a neighbour table per direction; a move
# into a wall maps a cell to itself.
sub build_region {
    my ($rows) = @_;
    my (%id, @robots, @shelters, @cells);
    for my $r (0 .. $#$rows) {
        my @chars = split //, $rows->[$r];
        for my $c (0 .. $#chars) {
            next if $chars[$c] eq '#';
            my $n = $id{"$r,$c"} = @cells;
            push @cells, [$r, $c];
            push @robots,   $n if $chars[$c] eq '@';
            push @shelters, $n if $chars[$c] eq 'S';
        }
    }
    my @next = map {
        my ($dr, $dc) = @$_;
        [ map { $id{($_->[0] + $dr) . ',' . ($_->[1] + $dc)} // $id{"$_->[0],$_->[1]"} } @cells ]
    } @DIRS;
    return { next => \@next, robots => \@robots, shelters => \@shelters, size => scalar @cells };
}

sub distances_from {
    my ($region, $start) = @_;
    my @dist = (-1) x $region->{size};
    $dist[$start] = 0;
    my @queue = ($start);
    for my $cell (@queue) {
        for my $next (@{ $region->{next} }) {
            my $n = $next->[$cell];
            next if $dist[$n] >= 0;
            $dist[$n] = $dist[$cell] + 1;
            push @queue, $n;
        }
    }
    return \@dist;
}

# Cheapest way to give every robot its own shelter (bitmask assignment DP).
sub individual_cost {
    my ($region) = @_;
    my @shelters = @{ $region->{shelters} };
    my @cost = map {
        my $dist = distances_from($region, $_);
        [ map { $dist->[$_] } @shelters ]
    } @{ $region->{robots} };
    my %best = (0 => 0);
    for my $robot (0 .. $#cost) {
        my %step;
        while (my ($used, $total) = each %best) {
            for my $s (0 .. $#shelters) {
                next if $used & (1 << $s) || $cost[$robot][$s] < 0;
                my $key = $used | (1 << $s);
                my $value = $total + $cost[$robot][$s];
                $step{$key} = $value if !defined $step{$key} || $value < $step{$key};
            }
        }
        %best = %step;
    }
    return min(values %best);
}

# Move every robot at once; a robot that cannot move (wall or a stationary
# robot in the way) stays put.
sub broadcast {
    my ($next, @pos) = @_;
    my @new = @$next[@pos];
    my %seen;
    return @new unless grep { $seen{$_}++ } @new;
    my $changed = 1;
    while ($changed) {
        $changed = 0;
        my %occupied = map { $new[$_] => 1 } grep { $new[$_] == $pos[$_] } 0 .. $#pos;
        for my $i (0 .. $#pos) {
            next if $new[$i] == $pos[$i] || !$occupied{ $new[$i] };
            $new[$i] = $pos[$i];
            $changed = 1;
        }
    }
    return @new;
}

# Exact broadcast distance to the goal for every pair of robot positions
# reachable from the starting pairs.  Ignoring collisions it is a lower bound
# on the whole group's cost, which makes it an admissible A* heuristic.
sub pair_distances {
    my ($region) = @_;
    my ($next, $size) = @$region{qw(next size)};
    my %goal = map { $_ => 1 } @{ $region->{shelters} };
    my @robots = @{ $region->{robots} };
    my (%known, @queue, %reverse);
    for my $i (0 .. $#robots) {
        for my $j ($i + 1 .. $#robots) {
            my $pair = $robots[$i] * $size + $robots[$j];
            push @queue, $pair unless $known{$pair}++;
        }
    }
    for my $pair (@queue) {
        my ($a, $b) = (int($pair / $size), $pair % $size);
        for my $step (@$next) {
            my $to = $step->[$a] * $size + $step->[$b];
            push @{ $reverse{$to} }, $pair;
            push @queue, $to unless $known{$to}++;
        }
    }
    my %dist;
    my @level = grep { $goal{ int($_ / $size) } && $goal{ $_ % $size } } @queue;
    @dist{@level} = (0) x @level;
    for (my $d = 1; @level; $d++) {
        my @following;
        for my $pair (@level) {
            for my $from (@{ $reverse{$pair} // [] }) {
                next if exists $dist{$from};
                $dist{$from} = $d;
                push @following, $from;
            }
        }
        @level = @following;
    }
    return \%dist;
}

# A* over the joint positions of the whole group.
sub broadcast_cost {
    my ($region) = @_;
    my $size = $region->{size};
    my $pairs = pair_distances($region);
    my %goal = map { $_ => 1 } @{ $region->{shelters} };
    my @start = @{ $region->{robots} };
    my $last = $#start;

    my $estimate = sub {
        my $worst = 0;
        for my $i (0 .. $last - 1) {
            my $base = $_[$i] * $size;
            for my $j ($i + 1 .. $last) {
                my $d = $pairs->{ $base + $_[$j] } // return;
                $worst = $d if $d > $worst;
            }
        }
        return $worst;
    };

    my $first = pack 'S*', @start;
    my %best = ($first => 0);
    my %closed;
    my @buckets = ([[$first, 0]]);
    for my $f (0 .. 1e9) {
        last if $f > $#buckets;
        my $bucket = $buckets[$f] or next;
        while (my $entry = shift @$bucket) {
            my ($key, $g) = @$entry;
            next if $closed{$key}++ || $g > $best{$key};
            my @pos = unpack 'S*', $key;
            return $g unless grep { !$goal{$_} } @pos;
            for my $next (@{ $region->{next} }) {
                my @new = broadcast($next, @pos);
                my $new_key = pack 'S*', @new;
                next if $closed{$new_key} || ($best{$new_key} // 1e9) <= $g + 1;
                my $h = $estimate->(@new) // next;
                $best{$new_key} = $g + 1;
                push @{ $buckets[$g + 1 + $h] }, [$new_key, $g + 1];
            }
        }
    }
    die "No broadcast solution\n";
}

sub solve {
    my ($cost_of, @regions) = @_;
    my $product = 1;
    $product *= $cost_of->($_) for @regions;
    return $product;
}

my @regions = map { build_region($_) } read_regions('../input.txt');
print 'Part 1: ', solve(\&individual_cost, @regions), "\n";
print 'Part 2: ', solve(\&broadcast_cost, @regions), "\n";
