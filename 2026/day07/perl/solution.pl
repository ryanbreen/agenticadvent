#!/usr/bin/env perl
use strict;
use warnings;

# Offsets are tracked with a weighted union-find: every location is stored as
# "root + offset", and only roots can have an absolute position. This relates
# locations whose shared base is unknown (X and PGDNWP are both +108,-361 from
# the never-located BFD).
my (%parent, %offset, %absolute, @betweens);

sub find {
    my ($name) = @_;
    my @path;
    while (defined $parent{$name}) {
        push @path, $name;
        $name = $parent{$name};
    }
    my @sum = (0, 0);
    for my $node (reverse @path) {
        $sum[$_] += $offset{$node}[$_] for 0, 1;
        $offset{$node} = [@sum];
        $parent{$node} = $name;
    }
    return ($name, @path ? $offset{$path[0]} : [0, 0]);
}

sub link_offset {
    my ($child, $base, $dx, $dy) = @_;
    my ($rc, $oc) = find($child);
    my ($rb, $ob) = find($base);
    return if $rc eq $rb;
    my @rel = ($ob->[0] + $dx - $oc->[0], $ob->[1] + $dy - $oc->[1]);
    $parent{$rc} = $rb;
    $offset{$rc} = \@rel;
    if (my $abs = delete $absolute{$rc}) {
        $absolute{$rb} //= [$abs->[0] - $rel[0], $abs->[1] - $rel[1]];
    }
}

my $input_file = '../input.txt';
open(my $fh, '<', $input_file) or die "Cannot open $input_file: $!";
while (<$fh>) {
    if (/^(\w+) is at (-?\d+),(-?\d+)$/) {
        my ($root, $off) = find($1);
        $absolute{$root} //= [$2 - $off->[0], $3 - $off->[1]];
    } elsif (/^(\w+) is ([-+]\d+),([-+]\d+) from (\w+)$/) {
        link_offset($1, $4, $2, $3);
    } elsif (/^(\w+) is between (\w+) and (\w+)$/) {
        push @betweens, [$1, $2, $3];
    }
}
close($fh);

# Each "between" is 2Z - A - B = 0. With every location written as root+offset
# it becomes a sparse linear equation over the roots: sum(coef * root) + k = 0.
# Gauss-Jordan elimination solves them all, including cases like two betweens
# that share Z and one endpoint, which pin the other endpoints to each other.
my %pivot;
for my $triple (@betweens) {
    my (%coef, @k);
    @k = (0, 0);
    for my $term ([$triple->[0], 2], [$triple->[1], -1], [$triple->[2], -1]) {
        my ($name, $weight) = @$term;
        my ($root, $off) = find($name);
        $k[$_] += $weight * $off->[$_] for 0, 1;
        if (my $abs = $absolute{$root}) {
            $k[$_] += $weight * $abs->[$_] for 0, 1;
        } else {
            $coef{$root} += $weight;
        }
    }
    my $row = { coef => \%coef, k => \@k };

    for my $var (grep { $pivot{$_} } keys %coef) {
        subtract($row, $pivot{$var}, $coef{$var});
    }
    my ($var) = grep { abs($coef{$_}) > 1e-9 } keys %coef or next;
    my $scale = $coef{$var};
    $coef{$_} /= $scale for keys %coef;
    $k[$_] /= $scale for 0, 1;
    subtract($_, $row, $_->{coef}{$var} // 0) for values %pivot;
    $pivot{$var} = $row;
}

sub subtract {
    my ($row, $by, $factor) = @_;
    return unless $factor;
    $row->{coef}{$_} -= $factor * $by->{coef}{$_} for keys %{ $by->{coef} };
    $row->{k}[$_] -= $factor * $by->{k}[$_] for 0, 1;
}

for my $var (keys %pivot) {
    my $row = $pivot{$var};
    next if grep { $_ ne $var && abs($row->{coef}{$_}) > 1e-9 } keys %{ $row->{coef} };
    $absolute{$var} = [map { -$_ } @{ $row->{k} }];
}

sub show {
    my ($name) = @_;
    my ($root, $off) = find($name);
    my $abs = $absolute{$root} // die "Cannot locate $name\n";
    return join ',', map { sprintf '%.0f', $abs->[$_] + $off->[$_] } 0, 1;
}

print 'Part 1: ', show('SHOVEL'), "\n";
print 'Part 2: ', show('X'), "\n";
