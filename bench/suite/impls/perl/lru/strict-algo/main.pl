use strict;
use warnings;
no warnings 'portable';

my $CAP = 256;
my $KEY_SPACE = 512;
my $KEY_MASK = 511;

my $n = (@ARGV && defined($ARGV[0]) && $ARGV[0] =~ /\S/) ? int($ARGV[0]) : 2000;

my @prev = (-1) x $KEY_SPACE;
my @next = (-1) x $KEY_SPACE;
my @vals = (0) x $KEY_SPACE;
my @present = (0) x $KEY_SPACE;

my $head = -1;
my $tail = -1;
my $size = 0;
my $hits = 0;
my $misses = 0;
my $evictions = 0;
my $checksum;

{
    use integer;
    my $FNV_OFFSET = 0xcbf29ce484222325;
    my $FNV_PRIME  = 1099511628211;
    my $LCG_A      = 6364136223846793005;
    my $LCG_C      = 1442695040888963407;

    my $state = 0x123456789abcdef0;
    $checksum = $FNV_OFFSET;

    for (my $step = 0; $step < $n; $step++) {
        $state = $state * $LCG_A + $LCG_C;
        my $op = (($state >> 32) & 0xffffffff) % 10;
        my $key = (($state >> 16) & 0x0000ffffffffffff) & $KEY_MASK;

        if ($op < 6) {
            if ($present[$key]) {
                if ($head != $key) {
                    my $p = $prev[$key];
                    my $nx = $next[$key];
                    if ($p != -1) { $next[$p] = $nx; } else { $head = $nx; }
                    if ($nx != -1) { $prev[$nx] = $p; } else { $tail = $p; }
                    $prev[$key] = -1;
                    $next[$key] = $head;
                    if ($head != -1) { $prev[$head] = $key; } else { $tail = $key; }
                    $head = $key;
                }
                $hits++;
                $checksum = ($checksum ^ $vals[$key]) * $FNV_PRIME;
            } else {
                $misses++;
                $checksum = ($checksum ^ ($key + 1)) * $FNV_PRIME;
            }
        } else {
            my $val = ((($state >> 8) & 0x00ffffffffffffff) ^ $step) & 0xffffffff;
            if ($present[$key]) {
                $vals[$key] = $val;
                if ($head != $key) {
                    my $p = $prev[$key];
                    my $nx = $next[$key];
                    if ($p != -1) { $next[$p] = $nx; } else { $head = $nx; }
                    if ($nx != -1) { $prev[$nx] = $p; } else { $tail = $p; }
                    $prev[$key] = -1;
                    $next[$key] = $head;
                    if ($head != -1) { $prev[$head] = $key; } else { $tail = $key; }
                    $head = $key;
                }
            } else {
                if ($size >= $CAP) {
                    my $ev = $tail;
                    my $p = $prev[$ev];
                    if ($p != -1) { $next[$p] = -1; } else { $head = -1; }
                    $tail = $p;
                    $prev[$ev] = -1;
                    $next[$ev] = -1;
                    $present[$ev] = 0;
                    $size--;
                    $evictions++;
                }
                $present[$key] = 1;
                $vals[$key] = $val;
                $prev[$key] = -1;
                $next[$key] = $head;
                if ($head != -1) { $prev[$head] = $key; } else { $tail = $key; }
                $head = $key;
                $size++;
            }
        }
    }

    my $cur = $head;
    while ($cur != -1) {
        my $mixed = ($cur << 32) | $vals[$cur];
        $checksum = ($checksum ^ $mixed) * $FNV_PRIME;
        $cur = $next[$cur];
    }
}

printf "%d %d %d %d %016x\n", $hits, $misses, $evictions, $size, $checksum;
