#!/usr/bin/env perl
use strict;
use warnings;
use List::Util qw(max min);

use constant TARGET => 2026;
use constant BOUND  => 1_000_000_000_000_000_000;

my $input_file = '../input.txt';
open(my $fh, '<', $input_file) or die "Cannot open $input_file: $!";
my @program;
while (<$fh>) {
    if (/^acc = (?:acc \+ (-?\d+)|(-?\d+) - acc)(?: if acc ([<>]) (-?\d+))?\s*$/) {
        push @program, {
            op   => defined $1 ? 'add' : 'sub',
            arg  => $1 // $2,
            cmp  => $3,
            lim  => $4,
        };
    }
}
close($fh);

sub apply {
    my ($ins, $acc) = @_;
    return $acc if $ins->{cmp}
        && !($ins->{cmp} eq '<' ? $acc < $ins->{lim} : $acc > $ins->{lim});
    return $ins->{op} eq 'add' ? $acc + $ins->{arg} : $ins->{arg} - $acc;
}

sub part1 {
    my $acc = TARGET;
    $acc = apply($_, $acc) for @program;
    return $acc;
}

# Walk the program backwards from the target, keeping the set of accumulator
# values that still lead to it as sorted, disjoint [lo, hi] intervals.
sub preimage {
    my ($ins, $set) = @_;
    my ($clo, $chi) = (-BOUND, BOUND);    # accumulator values the instruction runs on
    if ($ins->{cmp}) {
        $ins->{cmp} eq '<' ? ($chi = $ins->{lim} - 1) : ($clo = $ins->{lim} + 1);
    }
    my @next;
    for my $iv (@$set) {
        my ($lo, $hi) = @$iv;
        # values outside the condition pass through unchanged
        push @next, [$lo, min($hi, $clo - 1)] if $lo < $clo;
        push @next, [max($lo, $chi + 1), $hi] if $hi > $chi;
        # values inside the condition came from the inverse of the operation
        my ($a, $b);
        $a = max($lo, $ins->{op} eq 'add' ? $clo + $ins->{arg} : $ins->{arg} - $chi);
        $b = min($hi, $ins->{op} eq 'add' ? $chi + $ins->{arg} : $ins->{arg} - $clo);
        next if $a > $b;
        push @next, $ins->{op} eq 'add'
            ? [$a - $ins->{arg}, $b - $ins->{arg}]
            : [$ins->{arg} - $b, $ins->{arg} - $a];
    }
    @next = sort { $a->[0] <=> $b->[0] } @next;
    my @merged;
    for my $iv (@next) {
        if (@merged && $iv->[0] <= $merged[-1][1] + 1) {
            $merged[-1][1] = max($merged[-1][1], $iv->[1]);
        } else {
            push @merged, [@$iv];
        }
    }
    return \@merged;
}

sub part2 {
    my $set = [[TARGET, TARGET]];
    $set = preimage($_, $set) for reverse @program;
    my $count = 0;
    $count += $_->[1] - $_->[0] + 1 for @$set;
    return $count;
}

print "Part 1: ", part1(), "\n";
print "Part 2: ", part2(), "\n";
