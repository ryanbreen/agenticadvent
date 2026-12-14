#!/usr/bin/env perl
use strict;
use warnings;
no warnings "recursion";

# Directions: 0 = up, 1 = right, 2 = down, 3 = left.
my @DR = (-1, 0, 1, 0);
my @DC = (0, 1, 0, -1);

# Connected directions and base print time for each trace shape.
my %SHAPE = (
    '|' => [[0, 2], 2],
    '-' => [[1, 3], 3],
    'F' => [[1, 2], 5],
    '7' => [[2, 3], 7],
    'L' => [[0, 1], 11],
    'J' => [[0, 3], 13],
);
my %SHAPE_OF = map { join(',', @{ $SHAPE{$_}[0] }) => $_ } keys %SHAPE;

my $input_file = '../input.txt';
open(my $fh, '<', $input_file) or die "Cannot open $input_file: $!";
chomp(my @grid = <$fh>);
close($fh);

my $height = @grid;
my $width  = length $grid[0];
my $cells  = $height * $width;

# Every pair of adjacent cells shares one edge variable: -1 unknown, 0 off, 1 on.
# Edge 2*i is cell i's right edge, edge 2*i+1 is its down edge.
# @incident[i][d] is the edge id in direction d, or -1 when it leaves the board.
my (@incident, @neighbor);
for my $r (0 .. $height - 1) {
    for my $c (0 .. $width - 1) {
        my $i = $r * $width + $c;
        $incident[$i] = [
            $r > 0           ? 2 * ($i - $width) + 1 : -1,
            $c < $width - 1  ? 2 * $i                : -1,
            $r < $height - 1 ? 2 * $i + 1            : -1,
            $c > 0           ? 2 * ($i - 1)          : -1,
        ];
        $neighbor[$i] = [
            $r > 0           ? $i - $width : -1,
            $c < $width - 1  ? $i + 1      : -1,
            $r < $height - 1 ? $i + $width : -1,
            $c > 0           ? $i - 1      : -1,
        ];
    }
}

my @tile = map { split // } @grid;

# Assign an edge value and queue both endpoints. Returns false on contradiction.
sub assign {
    my ($state, $queue, $edge, $value) = @_;
    return $state->[$edge] == $value if $state->[$edge] != -1;
    $state->[$edge] = $value;
    my $i = $edge >> 1;
    push @$queue, $i, ($edge & 1 ? $i + $width : $i + 1);
    return 1;
}

# Enforce "exactly two connections" around queued cells until nothing changes.
sub propagate {
    my ($state, $queue) = @_;
    while (defined(my $i = pop @$queue)) {
        next if $tile[$i] eq '#';
        my ($on, @unknown) = (0);
        for my $e (@{ $incident[$i] }) {
            if    ($e < 0)            { next }
            elsif ($state->[$e] == 1) { $on++ }
            elsif ($state->[$e] < 0)  { push @unknown, $e }
        }
        return 0 if $on > 2 || $on + @unknown < 2;
        my $value = $on == 2 ? 0 : $on + @unknown == 2 ? 1 : next;
        assign($state, $queue, $_, $value) or return 0 for @unknown;
    }
    return 1;
}

# Edge slots that run off the board are permanently off; real edges start unknown.
my @state = (0) x (2 * $cells);
$state[$_] = -1 for map { grep { $_ >= 0 } @$_ } @incident;
my @queue;
for my $i (0 .. $cells - 1) {
    my $t = $tile[$i];
    if ($t eq '#') {
        for my $e (grep { $_ >= 0 } @{ $incident[$i] }) {
            assign(\@state, \@queue, $e, 0) or die "contradiction";
        }
    } elsif (my $shape = $SHAPE{$t}) {
        my %on = map { $_ => 1 } @{ $shape->[0] };
        for my $d (0 .. 3) {
            my $e = $incident[$i][$d];
            if ($e < 0) { die "trace points off the board" if $on{$d}; next }
            assign(\@state, \@queue, $e, $on{$d} ? 1 : 0) or die "contradiction";
        }
    }
}
push @queue, grep { $tile[$_] ne '#' } 0 .. $cells - 1;
propagate(\@state, \@queue) or die "no valid board";

# Print time of every cell whose shape is fully determined by $state.
sub print_time {
    my ($state) = @_;
    my $total = 0;
    for my $i (0 .. $cells - 1) {
        next if $tile[$i] eq '#';
        my @dirs = grep { my $e = $incident[$i][$_]; $e >= 0 && $state->[$e] == 1 } 0 .. 3;
        next unless @dirs == 2;
        my ($r, $c) = (int($i / $width), $i % $width);
        $total += $SHAPE{ $SHAPE_OF{"@dirs" =~ s/ /,/r} }[1] * (1 + $r + 1000 * $c);
    }
    return $total;
}

my $traces = grep { $_ ne '#' } @tile;

# Cells joined to cell $i by edges already chosen.
sub linked {
    my ($state, $i) = @_;
    return map { $neighbor[$i][$_] } grep { my $e = $incident[$i][$_]; $e >= 0 && $state->[$e] == 1 } 0 .. 3;
}

# False when the chosen edges already close a loop that leaves some trace out.
sub loops_ok {
    my ($state) = @_;
    my @seen;
    for my $start (0 .. $cells - 1) {
        next if $seen[$start] || $tile[$start] eq '#';
        my ($prev, $at, $steps) = (-1, $start, 0);
        while (1) {
            $seen[$at] = 1;
            my ($next) = grep { $_ != $prev } linked($state, $at);
            last unless defined $next;
            ($prev, $at) = ($at, $next);
            $steps++;
            return $steps == $traces if $at == $start;
        }
    }
    return 1;
}

# Prefer extending a partial path: an undecided edge beside a cell with one link.
sub pick_edge {
    my ($state) = @_;
    my $fallback;
    for my $i (0 .. $cells - 1) {
        next if $tile[$i] eq '#';
        my @open = grep { $_ >= 0 && $state->[$_] == -1 } @{ $incident[$i] } or next;
        return $open[0] if linked($state, $i) == 1;
        $fallback //= $open[0];
    }
    return $fallback;
}

# Edges that would join the two ends of one open path close a loop too early,
# so they must be off. Returns true when it turned any edge off.
sub forbid_early_loops {
    my ($state, $queue) = @_;
    my (%far, %seen);
    for my $start (grep { $tile[$_] ne '#' } 0 .. $cells - 1) {
        next if $seen{$start} || linked($state, $start) != 1;
        my ($prev, $at, $steps) = (-1, $start, 0);
        while (my ($next) = grep { $_ != $prev } linked($state, $at)) {
            ($prev, $at) = ($at, $next);
            $steps++;
        }
        $seen{$start} = $seen{$at} = 1;
        @far{$start, $at} = ($at, $start) if $steps + 1 < $traces;
    }
    my $changed = 0;
    for my $i (keys %far) {
        for my $d (0 .. 3) {
            my $e = $incident[$i][$d];
            next unless $e >= 0 && $state->[$e] == -1 && $neighbor[$i][$d] == $far{$i};
            assign($state, $queue, $e, 0);
            $changed = 1;
        }
    }
    return $changed;
}

# Propagate to a fixed point, ruling out early loops as they become visible.
sub settle {
    my ($state, $queue) = @_;
    do { propagate($state, $queue) or return 0 } while forbid_early_loops($state, $queue);
    return 1;
}

# Depth-first search over undecided edges, with propagation after each guess.
sub solve {
    my ($state) = @_;
    return unless loops_ok($state);
    my $pick = pick_edge($state) // return $state;
    for my $value (1, 0) {
        my @trial = @$state;
        my @queue;
        next unless assign(\@trial, \@queue, $pick, $value) && settle(\@trial, \@queue);
        my $found = solve(\@trial);
        return $found if $found;
    }
    return;
}

printf "Part 1: %d\n", print_time(\@state);
my @pending;
settle(\@state, \@pending) or die "no valid board";
my $solved = solve(\@state) or die "no single loop exists";
printf "Part 2: %d\n", print_time($solved);
