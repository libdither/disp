use strict;
use warnings;

my $n = $ARGV[0] // 100;
my @u = (1.0) x $n;
my @v;
for my $pass (0 .. 39) {
    @v = @u if $pass == 38;
    my @out;
    for my $i (0 .. $n-1) {
        my $sum = 0.0;
        my $d = ($i*($i+1) >> 1) + ($pass%2 ? 1 : $i+1);
        my $step = $i + ($pass%2 ? 2 : 1);
        my $j = 0;
        for (; $j+3 < $n; $j += 4) {
            $sum += (1/$d)*$u[$j];
            $d += $step++;
            $sum += (1/$d)*$u[$j+1];
            $d += $step++;
            $sum += (1/$d)*$u[$j+2];
            $d += $step++;
            $sum += (1/$d)*$u[$j+3];
            $d += $step++;
        }
        for (; $j < $n; $j++) {
            $sum += (1/$d)*$u[$j];
            $d += $step++;
        }
        push @out, $sum;
    }
    @u = @out;
}
my ($uv, $vv) = (0, 0);
for (0 .. $n-1) {
    $uv += $u[$_]*$v[$_];
    $vv += $v[$_]*$v[$_];
}
printf "%.9f\n", sqrt($uv/$vv);
