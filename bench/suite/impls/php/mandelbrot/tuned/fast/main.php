<?php
function solve(int $n): string {
    $scale = 2.0/$n;
    $out = "P4\n$n $n\n";
    for ($x = 0; $x < $n; $x++) $real[$x] = $x*$scale - 1.5;
    for ($y = 0; $y < $n; $y++) {
        $b = $y*$scale - 1.0;
        $bits = 0;
        for ($x = 0; $x < $n; $x++) {
            $a = $real[$x];
            $u = $a - 0.25;
            $q = $u*$u + $b*$b;
            $inside = $q*($q+$u) < 0.25*$b*$b || ($a+1)*($a+1) + $b*$b < 0.0625;
            $r = $a;
            $z = $b;
            for ($k = $inside ? 50 : 0; $k < 50; $k++) {
                $rr = $r*$r;
                $zz = $z*$z;
                if ($rr+$zz > 4) break;
                $z = ($r+$r)*$z + $b;
                $r = $rr-$zz + $a;
            }
            $bits = ($bits << 1) | ($k == 50);
            if ($x%8 == 7 || $x+1 == $n) {
                $out .= chr($bits << (7-$x%8));
                $bits = 0;
            }
        }
    }
    return $out;
}

$input = (int)(trim($argv[1] ?? '') === '' ? 200 : $argv[1]);
$runs = (int)getenv('BENCH_ITERS');
for ($i = 0; $i < max(1, $runs); $i++) {
    $start = hrtime(true);
    $out = solve($input);
    if ($runs) fprintf(STDERR, "ITER_NS %d\n", hrtime(true) - $start);
}
echo $out;
