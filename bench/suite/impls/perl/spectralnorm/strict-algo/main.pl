use strict;
use warnings;

sub mul_av {
    my ($u, $n) = @_;
    my @out;
    $#out = $n - 1;
    for (my $i = 0; $i < $n; $i++) {
        my $s = 0.0;
        for (my $j = 0; $j < $n; $j++) {
            my $ij = $i + $j;
            my $denom = (($ij * ($ij + 1)) >> 1) + $i + 1;
            $s += (1.0 / $denom) * $u->[$j];
        }
        $out[$i] = $s;
    }
    return \@out;
}

sub mul_atv {
    my ($u, $n) = @_;
    my @out;
    $#out = $n - 1;
    for (my $i = 0; $i < $n; $i++) {
        my $s = 0.0;
        for (my $j = 0; $j < $n; $j++) {
            my $ij = $i + $j;
            my $denom = (($ij * ($ij + 1)) >> 1) + $j + 1;
            $s += (1.0 / $denom) * $u->[$j];
        }
        $out[$i] = $s;
    }
    return \@out;
}

my $n = (@ARGV && defined($ARGV[0]) && $ARGV[0] =~ /\S/) ? int($ARGV[0]) : 100;
my $u = [(1.0) x $n];
my $v = [(0.0) x $n];

for (my $iter = 0; $iter < 10; $iter++) {
    $v = mul_atv(mul_av($u, $n), $n);
    $u = mul_atv(mul_av($v, $n), $n);
}

my $vBv = 0.0;
my $vv = 0.0;
for (my $i = 0; $i < $n; $i++) {
    my $vi = $v->[$i];
    $vBv += $u->[$i] * $vi;
    $vv += $vi * $vi;
}

printf "%.9f\n", sqrt($vBv / $vv);
