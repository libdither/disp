<?php
function multiply(array $u, bool $transpose): array {
    $n = count($u);
    $out = [];
    for ($i = 0; $i < $n; $i++) {
        $sum = 0.0;
        $d = (($i*($i+1)) >> 1) + ($transpose ? 1 : $i+1);
        $step = $i + ($transpose ? 2 : 1);
        for ($j = 0; $j+3 < $n; $j += 4) {
            $sum += (1.0/$d)*$u[$j];
            $d += $step++;
            $sum += (1.0/$d)*$u[$j+1];
            $d += $step++;
            $sum += (1.0/$d)*$u[$j+2];
            $d += $step++;
            $sum += (1.0/$d)*$u[$j+3];
            $d += $step++;
        }
        for (; $j < $n; $j++) {
            $sum += (1.0/$d)*$u[$j];
            $d += $step++;
        }
        $out[] = $sum;
    }
    return $out;
}

function solve(int $n): string {
    $u = array_fill(0, $n, 1.0);
    for ($k = 0; $k < 10; $k++) {
        $v = multiply(multiply($u, false), true);
        $u = multiply(multiply($v, false), true);
    }
    $uv = $vv = 0.0;
    foreach ($v as $i => $x) {
        $uv += $u[$i]*$x;
        $vv += $x*$x;
    }
    return sprintf("%.9f\n", sqrt($uv/$vv));
}

$input = (int)(trim($argv[1] ?? '') === '' ? 100 : $argv[1]);
$runs = (int)getenv('BENCH_ITERS');
for ($i = 0; $i < max(1, $runs); $i++) {
    $start = hrtime(true);
    $out = solve($input);
    if ($runs) fprintf(STDERR, "ITER_NS %d\n", hrtime(true) - $start);
}
echo $out;
