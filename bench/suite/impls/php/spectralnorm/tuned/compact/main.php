<?php
function solve($n) {
    $u = array_fill(0, $n, 1.0);
    for ($pass = 0; $pass < 40; $pass++) {
        if ($pass == 38) $v = $u;
        for ($i = 0; $i < $n; $i++) {
            $sum = 0.0;
            foreach ($u as $j => $x) {
                $k = $i+$j;
                $sum += 1/($k*($k+1)/2 + ($pass%2 ? $j : $i) + 1)*$x;
            }
            $next[$i] = $sum;
        }
        $u = $next;
    }
    $uv = $vv = 0.0;
    foreach ($v as $i => $x) {
        $uv += $u[$i]*$x;
        $vv += $x*$x;
    }
    return sprintf("%.9f\n", sqrt($uv/$vv));
}

$input = (int)($argv[1] ?? 100);
$runs = (int)getenv('BENCH_ITERS');
for ($i = 0; $i < max(1, $runs); $i++) {
    $start = hrtime(true);
    $out = solve($input);
    if ($runs) fprintf(STDERR, "ITER_NS %d\n", hrtime(true) - $start);
}
echo $out;
