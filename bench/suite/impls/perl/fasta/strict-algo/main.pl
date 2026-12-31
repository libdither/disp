use strict;
use warnings;

binmode STDOUT;

my $IM = 139968;
my $IA = 3877;
my $IC = 29573;

my $ALU =
    'GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGGTCAG' .
    'GAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCGGGCGTGGT' .
    'GGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGGAGGCGGAGGTTG' .
    'CAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTCTCAAAAA';

sub build_lut {
    my ($chars, $probs) = @_;
    my @lut = ('') x $IM;
    my $cum = 0.0;
    my $prev = 0;
    my $last = @$chars - 1;
    for my $idx (0 .. $last) {
        $cum += $probs->[$idx];
        my $end;
        if ($idx == $last) {
            $end = $IM;
        } else {
            my $limit = int($cum * $IM);
            while ($limit < $IM && ($limit / $IM) < $cum) {
                $limit++;
            }
            while ($limit > 0 && (($limit - 1) / $IM) >= $cum) {
                $limit--;
            }
            $end = ($limit < $IM) ? $limit : $IM;
        }
        if ($end > $prev) {
            my $ch = $chars->[$idx];
            for (my $i = $prev; $i < $end; $i++) {
                $lut[$i] = $ch;
            }
            $prev = $end;
        }
    }
    return \@lut;
}

my $IUB_LUT = build_lut(
    [split //, 'acgtBDHKMNRSVWY'],
    [0.27, 0.12, 0.12, 0.27, 0.02, 0.02, 0.02, 0.02, 0.02, 0.02, 0.02, 0.02, 0.02, 0.02, 0.02]
);

my $HS_LUT = build_lut(
    [split //, 'acgt'],
    [0.3029549426680, 0.1979883004921, 0.1975473066391, 0.3015094502008]
);

sub repeat_fasta {
    my ($seq, $n) = @_;
    my $k = length($seq);
    my $ext = $seq . substr($seq, 0, 60);
    my $pos = 0;
    my $rem = $n;
    my $out = '';
    while ($rem > 0) {
        my $m = ($rem >= 60) ? 60 : $rem;
        $out .= substr($ext, $pos, $m) . "\n";
        $pos = ($pos + $m) % $k;
        $rem -= $m;
    }
    return $out;
}

sub random_fasta {
    my ($lut, $n, $seed_ref) = @_;
    my $s = $$seed_ref;
    my $rem = $n;
    my @chunks;
    while ($rem > 0) {
        my $m = ($rem >= 60) ? 60 : $rem;
        my $line = '';
        for (my $i = 0; $i < $m; $i++) {
            $s = ($s * $IA + $IC) % $IM;
            $line .= $lut->[$s];
        }
        push @chunks, $line . "\n";
        $rem -= $m;
    }
    $$seed_ref = $s;
    return join('', @chunks);
}

my $n = (@ARGV && defined($ARGV[0]) && $ARGV[0] =~ /\S/) ? int($ARGV[0]) : 1000;
my $seed = 42;
print ">ONE Homo sapiens alu\n", repeat_fasta($ALU, 2 * $n);
print ">TWO IUB ambiguity codes\n", random_fasta($IUB_LUT, 3 * $n, \$seed);
print ">THREE Homo sapiens frequency\n", random_fasta($HS_LUT, 5 * $n, \$seed);
