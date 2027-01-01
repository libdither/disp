<?php
function solve(int $n): string {
    $p = $count = range(0, $n-1);
    $sum = $best = 0;
    $sign = 1;
    while ($n > 1) {
        $k = $p[0];
        if ($k) {
            $flips = 1;
            $q = $p;
            while ($next = $q[$k]) {
                for ($i = 1, $j = $k-1; $i < $j; $i++, $j--) {
                    $tmp = $q[$i];
                    $q[$i] = $q[$j];
                    $q[$j] = $tmp;
                }
                $q[$k] = $k;
                $k = $next;
                $flips++;
            }
            if ($flips > $best) $best = $flips;
            $sum += $sign*$flips;
        }
        $first = $p[0];
        $p[0] = $p[1];
        $p[1] = $first;
        $sign = -$sign;
        if ($sign < 0) continue;
        for ($r = 2; $r < $n; $r++) {
            $first = $p[0];
            for ($i = 0; $i < $r; $i++) $p[$i] = $p[$i+1];
            $p[$r] = $first;
            if ($count[$r]--) break;
            $count[$r] = $r;
        }
        if ($r == $n) break;
    }
    return "$sum\nPfannkuchen($n) = $best\n";
}

$input = (int)(trim($argv[1] ?? '') === '' ? 7 : $argv[1]);
$runs = (int)getenv('BENCH_ITERS');
for ($i = 0; $i < max(1, $runs); $i++) {
    $start = hrtime(true);
    $out = solve($input);
    if ($runs) fprintf(STDERR, "ITER_NS %d\n", hrtime(true) - $start);
}
echo $out;
