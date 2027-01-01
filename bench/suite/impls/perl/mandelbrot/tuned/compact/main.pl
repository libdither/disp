use strict;
use warnings;

my $n = $ARGV[0] // 200;
my $scale = 2/$n;
print "P4\n$n $n\n";
for my $y (0 .. $n-1) {
    my $b = $y*$scale - 1;
    my $row = '';
    for my $x (0 .. $n-1) {
        my $a = $x*$scale - 1.5;
        my ($r, $z) = ($a, $b);
        my $bit = 1;
        for (1 .. 50) {
            my ($rr, $zz) = ($r*$r, $z*$z);
            if ($rr+$zz > 4) {
                $bit = 0;
                last;
            }
            $z = ($r+$r)*$z + $b;
            $r = $rr-$zz + $a;
        }
        $row .= $bit;
    }
    print pack 'B*', $row;
}
