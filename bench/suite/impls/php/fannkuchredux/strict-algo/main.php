<?php
function solve(int $n): string {
    if ($n <= 1) {
        return "0\nPfannkuchen({$n}) = 0\n";
    }
    $perm = [];
    $perm1 = [];
    $count = [];
    for ($i = 0; $i < $n; $i++) {
        $perm1[$i] = $i;
        $count[$i] = $i + 1;
    }
    $maxFlips = 0;
    $checksum = 0;
    $permIdx = 0;

    while (true) {
        $k = $perm1[0];
        if ($k !== 0) {
            for ($i = 0; $i < $n; $i++) {
                $perm[$i] = $perm1[$i];
            }
            $flips = 0;
            while ($k !== 0) {
                $lo = 0;
                $hi = $k;
                while ($lo < $hi) {
                    $t = $perm[$lo];
                    $perm[$lo] = $perm[$hi];
                    $perm[$hi] = $t;
                    $lo++;
                    $hi--;
                }
                $flips++;
                $k = $perm[0];
            }
            if ($flips > $maxFlips) {
                $maxFlips = $flips;
            }
            $checksum += (($permIdx & 1) === 0) ? $flips : -$flips;
        }
        $permIdx++;
        $r = 1;
        while (true) {
            if ($r === $n) {
                return "{$checksum}\nPfannkuchen({$n}) = {$maxFlips}\n";
            }
            $p0 = $perm1[0];
            for ($i = 0; $i < $r; $i++) {
                $perm1[$i] = $perm1[$i + 1];
            }
            $perm1[$r] = $p0;
            $c = $count[$r] - 1;
            $count[$r] = $c;
            if ($c > 0) {
                break;
            }
            $count[$r] = $r + 1;
            $r++;
        }
    }
}

$n = ($argc > 1 && trim($argv[1]) !== '') ? (int)$argv[1] : 7;
$raw = getenv('BENCH_ITERS');
$iters = ($raw !== false && $raw !== '') ? (int)$raw : 0;
if ($iters > 0) {
    $out = '';
    for ($i = 0; $i < $iters; $i++) {
        $t0 = hrtime(true);
        $out = solve($n);
        $dt = hrtime(true) - $t0;
        fwrite(STDERR, 'ITER_NS ' . ($dt > 0 ? $dt : 1) . "\n");
    }
    fwrite(STDOUT, $out);
} else {
    fwrite(STDOUT, solve($n));
}
