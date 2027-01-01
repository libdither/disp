use strict;
use warnings;

my $n = $ARGV[0] // 200;
my $scale = 2/$n;
print "P4\n$n $n\n";
my @real = map { $_*$scale - 1.5 } 0 .. $n-1;
for my $y (0 .. $n-1) {
    my $b = $y*$scale - 1;
    my $row = '';
    for my $x (0 .. $n-1) {
        my $a = $real[$x];
        my $u = $a - 0.25;
        my $q = $u*$u + $b*$b;
        if ($q*($q+$u) < 0.25*$b*$b || ($a+1)*($a+1)+$b*$b < 0.0625) {
            $row .= '1';
            next;
        }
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
