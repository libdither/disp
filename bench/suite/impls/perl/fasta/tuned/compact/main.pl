use strict;
use warnings;

my $n = $ARGV[0] // 1000;
my $alu = "GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGGTCAG" .
  "GAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCGGGCGTGGT" .
  "GGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGGAGGCGGAGGTTG" .
  "CAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTCTCAAAAA";
my $seed = 42;

sub wrapped {
    my ($seq) = @_;
    $seq =~ s/(.{1,60})/$1\n/g;
    return $seq;
}

# Limits are exclusive cutoffs in the generator's 139968 possible states.
sub random_bases {
    my ($length, $bases, @limits) = @_;
    my $out = '';
    for (1 .. $length) {
        $seed = (3877*$seed + 29573) % 139968;
        my $k = 0;
        $k++ while $seed >= $limits[$k];
        $out .= substr($bases, $k, 1);
    }
    return $out;
}

print ">ONE Homo sapiens alu\n", wrapped(substr($alu x (1 + 2*$n/length($alu)), 0, 2*$n));
print ">TWO IUB ambiguity codes\n", wrapped(random_bases(3*$n, 'acgtBDHKMNRSVWY',
    37792, 54588, 71384, 109176, 111975, 114774, 117574, 120373, 123172, 125972, 128771, 131570, 134370, 137169, 139968));
print ">THREE Homo sapiens frequency\n", wrapped(random_bases(5*$n, 'acgt', 42404, 70117, 97767, 139968));
