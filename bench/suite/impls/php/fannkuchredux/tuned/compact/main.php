<?php
function solve(int $n): string {
    $p = $count = range(0, $n-1);
    $sum = $best = 0;
    $sign = 1;
    while ($n > 1) {
        $q = $p;
        for ($flips = 0; $k = $q[0]; $flips++) {
            array_splice($q, 0, $k+1, array_reverse(array_slice($q, 0, $k+1)));
        }
        $best = max($best, $flips);
        $sum += $sign*$flips;
        $sign = -$sign;
        for ($r = 1; $r < $n; $r++) {
            array_splice($p, $r, 0, array_shift($p));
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
