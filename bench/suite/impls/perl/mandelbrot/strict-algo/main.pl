use strict;
use warnings;

binmode STDOUT;

my $n = (@ARGV && defined($ARGV[0]) && $ARGV[0] =~ /\S/) ? int($ARGV[0]) : 200;
my $inv_n = 2.0 / $n;
my @crs = map { $_ * $inv_n - 1.5 } (0 .. $n - 1);

print "P4\n$n $n\n";

for (my $y = 0; $y < $n; $y++) {
    my $ci = $y * $inv_n - 1.0;
    my $bit_acc = 0;
    my $bit_num = 0;
    my $row = '';
    for (my $x = 0; $x < $n; $x++) {
        my $cr = $crs[$x];
        my $zr = $cr;
        my $zi = $ci;
        my $bit = 1;
        for (my $it = 0; $it < 50; $it++) {
            my $tr = $zr * $zr;
            my $ti = $zi * $zi;
            if ($tr + $ti > 4.0) {
                $bit = 0;
                last;
            }
            $zi = ($zr + $zr) * $zi + $ci;
            $zr = $tr - $ti + $cr;
        }
        $bit_acc = ($bit_acc << 1) | $bit;
        $bit_num++;
        if ($bit_num == 8) {
            $row .= chr($bit_acc);
            $bit_acc = 0;
            $bit_num = 0;
        }
    }
    if ($bit_num > 0) {
        $row .= chr($bit_acc << (8 - $bit_num));
    }
    print $row;
}
