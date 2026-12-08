#!/usr/bin/env perl
use strict;
use warnings;

my $input_file = '../input.txt';
open(my $fh, '<', $input_file) or die "Cannot open $input_file: $!";
my $line = <$fh>;
close($fh);

my @buttons = $line =~ /\[([^\]]+)\]/g;

# Build one closure per button: value -> new value
sub make_action {
    my ($b) = @_;
    return sub { sprintf '%o', $_[0] } if $b eq 'oct';
    return sub { length($_[0]) > 1 ? substr($_[0], 0, -1) : 0 } if $b eq 'bksp';
    if ($b =~ /^\*(\d+)$/) { my $k = $1; return sub { $_[0] * $k } }
    if ($b =~ m{^/(\d+)$}) { my $k = $1; return sub { int($_[0] / $k) } }
    if ($b =~ /^(\d+)->(\d+)$/) {
        my ($from, $to) = ($1, $2);
        return sub { (my $s = $_[0]) =~ s/\Q$from\E/$to/g; $s };
    }
    return sub { $_[0] == 0 ? $b : $_[0] . $b } if $b =~ /^\d+$/;
    die "Unknown button [$b]";
}

my @actions = map { make_action($_) } @buttons;

# Breadth-first search; undef $max_presses means unlimited, undef $max_len means no digit cap
sub reachable_sum {
    my ($max_presses, $max_len) = @_;
    my %seen = (0 => 1);
    my @frontier = (0);
    my $depth = 0;

    while (@frontier && (!defined $max_presses || $depth < $max_presses)) {
        my @next;
        for my $v (@frontier) {
            for my $act (@actions) {
                my $n = $act->($v) + 0;
                next if defined $max_len && length($n) > $max_len;
                next if $seen{$n}++;
                push @next, $n;
            }
        }
        @frontier = @next;
        $depth++;
    }

    my $sum = 0;
    $sum += $_ for keys %seen;
    return $sum;
}

print "Part 1: ", reachable_sum(3, undef), "\n";
print "Part 2: ", reachable_sum(undef, 4), "\n";
