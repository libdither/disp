use strict;
use warnings;

my $n = $ARGV[0] // 7;
my @p = 0 .. $n-1;
my @count = @p;
my ($sum, $best, $sign) = (0, 0, 1);
while ($n > 1) {
    my @q = @p;
    my $flips = 0;
    while (my $k = $q[0]) {
        @q[0 .. $k] = reverse @q[0 .. $k];
        $flips++;
    }
    $best = $flips if $flips > $best;
    $sum += $sign*$flips;
    $sign = -$sign;
    my $r = 1;
    for (; $r < $n; $r++) {
        splice @p, $r, 0, shift @p;
        last if $count[$r]--;
        $count[$r] = $r;
    }
    last if $r == $n;
}
print "$sum\nPfannkuchen($n) = $best\n";
