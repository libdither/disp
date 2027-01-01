use strict;
use warnings;

use integer;

my $n = $ARGV[0] // 7;
my @count = 0 .. $n-1;
my $p = pack 'C*', @count;
my ($sum, $best, $sign) = (0, 0, 1);
while ($n > 1) {
    my $k = ord $p;
    if ($k) {
        my $q = $p;
        my $flips = 1;
        while (ord substr($q, $k, 1)) {
            substr($q, 0, $k+1) = reverse substr($q, 0, $k+1);
            $k = ord $q;
            $flips++;
        }
        $best = $flips if $flips > $best;
        $sum += $sign*$flips;
    }
    substr($p, 0, 2) = reverse substr($p, 0, 2);
    $sign = -$sign;
    next if $sign < 0;
    my $r = 2;
    for (; $r < $n; $r++) {
        my $first = substr($p, 0, 1, '');
        substr($p, $r, 0) = $first;
        last if $count[$r]--;
        $count[$r] = $r;
    }
    last if $r == $n;
}
print "$sum\nPfannkuchen($n) = $best\n";
