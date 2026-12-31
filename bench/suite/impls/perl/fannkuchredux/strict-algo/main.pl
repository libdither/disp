use strict;
use warnings;

sub solve {
    my ($n) = @_;
    return "0\nPfannkuchen($n) = 0\n" if $n <= 1;

    my @perm1 = (0 .. $n - 1);
    my @count = (1 .. $n);
    my $max_flips = 0;
    my $checksum = 0;
    my $perm_idx = 0;

    while (1) {
        my $k = $perm1[0];
        if ($k != 0) {
            my @perm = @perm1;
            my $flips = 0;
            while ($k != 0) {
                my $lo = 0;
                my $hi = $k;
                while ($lo < $hi) {
                    ($perm[$lo], $perm[$hi]) = ($perm[$hi], $perm[$lo]);
                    $lo++;
                    $hi--;
                }
                $flips++;
                $k = $perm[0];
            }
            $max_flips = $flips if $flips > $max_flips;
            $checksum += (($perm_idx & 1) == 0) ? $flips : -$flips;
        }
        $perm_idx++;
        my $r = 1;
        while (1) {
            return "$checksum\nPfannkuchen($n) = $max_flips\n" if $r == $n;
            my $p0 = $perm1[0];
            for (my $i = 0; $i < $r; $i++) {
                $perm1[$i] = $perm1[$i + 1];
            }
            $perm1[$r] = $p0;
            $count[$r]--;
            last if $count[$r] > 0;
            $count[$r] = $r + 1;
            $r++;
        }
    }
}

my $n = (@ARGV && defined($ARGV[0]) && $ARGV[0] =~ /\S/) ? int($ARGV[0]) : 7;
print solve($n);
