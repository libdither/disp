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
        for my $j (0 .. $n-1) {
            my $k = $i+$j;
            $sum += 1/($k*($k+1)/2 + ($pass%2 ? $j : $i) + 1)*$u[$j];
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
