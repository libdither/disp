<?php
function mul_av(array $u, int $n): array {
    $out = [];
    for ($i = 0; $i < $n; $i++) {
        $s = 0.0;
        for ($j = 0; $j < $n; $j++) {
            $ij = $i + $j;
            $denom = (($ij * ($ij + 1)) >> 1) + $i + 1;
            $s += (1.0 / $denom) * $u[$j];
        }
        $out[$i] = $s;
    }
    return $out;
}

function mul_atv(array $u, int $n): array {
    $out = [];
    for ($i = 0; $i < $n; $i++) {
        $s = 0.0;
        for ($j = 0; $j < $n; $j++) {
            $ij = $i + $j;
            $denom = (($ij * ($ij + 1)) >> 1) + $j + 1;
            $s += (1.0 / $denom) * $u[$j];
        }
        $out[$i] = $s;
    }
    return $out;
}

function solve(int $n): string {
    $u = array_fill(0, $n, 1.0);
    $v = array_fill(0, $n, 0.0);
    for ($iter = 0; $iter < 10; $iter++) {
        $v = mul_atv(mul_av($u, $n), $n);
        $u = mul_atv(mul_av($v, $n), $n);
    }
    $vBv = 0.0;
    $vv = 0.0;
    for ($i = 0; $i < $n; $i++) {
        $vi = $v[$i];
        $vBv += $u[$i] * $vi;
        $vv += $vi * $vi;
    }
    return sprintf("%.9f\n", sqrt($vBv / $vv));
}

$n = ($argc > 1 && trim($argv[1]) !== '') ? (int)$argv[1] : 100;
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
