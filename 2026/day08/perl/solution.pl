#!/usr/bin/env perl
use strict;
use warnings;

my $input_file = '../input.txt';
open(my $fh, '<', $input_file) or die "Cannot open $input_file: $!";
my %param;
while (<$fh>) {
    $param{$1} = $2 if /^(Seed|Password start|Password length):\s*(\S+)/;
}
close($fh);

my ($seed, $start, $length) = @param{'Seed', 'Password start', 'Password length'};
my $seed_len = length $seed;
my $far_offset = 100_000_000_000_000;

# Length of the string after step $n.
sub len_after { my $n = shift; return $seed_len + $n * ($n + 1) / 2 }

# Letter at 1-based position $p. Each position beyond the seed was copied
# from an earlier position, so follow the copy chain back to the seed.
sub letter_at {
    my $p = shift;
    while ($p > $seed_len) {
        # Smallest step n whose result contains position p.
        my $n = int((sqrt(8 * ($p - $seed_len) + 1) - 1) / 2);
        $n++ while len_after($n) < $p;
        $n-- while $n > 0 && len_after($n - 1) >= $p;
        $p = 2 * $n - $p + len_after($n - 1);
    }
    return substr($seed, $p - 1, 1);
}

sub password {
    my $from = shift;
    return join '', map { letter_at($_) } $from .. $from + $length - 1;
}

print "Part 1: ", password($start), "\n";
print "Part 2: ", password($start + $far_offset), "\n";
