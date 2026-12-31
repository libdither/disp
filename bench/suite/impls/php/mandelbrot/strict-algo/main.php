<?php
function solve(int $n): string {
    $invN = 2.0 / (float)$n;
    $crs = [];
    for ($x = 0; $x < $n; $x++) {
        $crs[$x] = (float)$x * $invN - 1.5;
    }
    $rowBytes = ($n + 7) >> 3;
    $header = "P4\n{$n} {$n}\n";
    $chunks = [$header];
    $row = str_repeat("\0", $rowBytes);

    for ($y = 0; $y < $n; $y++) {
        $ci = (float)$y * $invN - 1.0;
        $bitAcc = 0;
        $bitNum = 0;
        $col = 0;
        for ($x = 0; $x < $n; $x++) {
            $cr = $crs[$x];
            $zr = $cr;
            $zi = $ci;
            $bit = 1;
            for ($it = 0; $it < 50; $it++) {
                $tr = $zr * $zr;
                $ti = $zi * $zi;
                if ($tr + $ti > 4.0) {
                    $bit = 0;
                    break;
                }
                $zi = ($zr + $zr) * $zi + $ci;
                $zr = $tr - $ti + $cr;
            }
            $bitAcc = ($bitAcc << 1) | $bit;
            $bitNum++;
            if ($bitNum === 8) {
                $row[$col++] = chr($bitAcc);
                $bitAcc = 0;
                $bitNum = 0;
            }
        }
        if ($bitNum > 0) {
            $row[$col++] = chr($bitAcc << (8 - $bitNum));
        }
        $chunks[] = $row;
    }
    return implode('', $chunks);
}

$n = ($argc > 1 && trim($argv[1]) !== '') ? (int)$argv[1] : 200;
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
