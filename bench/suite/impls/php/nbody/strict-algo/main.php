<?php
const PI_VAL = 3.141592653589793;
const SOLAR_MASS = 4.0 * PI_VAL * PI_VAL;
const DAYS_PER_YEAR = 365.24;
const DT = 0.01;

function init_state(): array {
    $s = array_fill(0, 35, 0.0);
    $s[6] = SOLAR_MASS;

    $s[7] = 4.84143144246472090e+00;
    $s[8] = -1.16032004402742839e+00;
    $s[9] = -1.03622044471123109e-01;
    $s[10] = 1.66007664274403694e-03 * DAYS_PER_YEAR;
    $s[11] = 7.69901118419740425e-03 * DAYS_PER_YEAR;
    $s[12] = -6.90460016972063023e-05 * DAYS_PER_YEAR;
    $s[13] = 9.54791938424326609e-04 * SOLAR_MASS;

    $s[14] = 8.34336671824457987e+00;
    $s[15] = 4.12479856412430479e+00;
    $s[16] = -4.03523417114321381e-01;
    $s[17] = -2.76742510726862411e-03 * DAYS_PER_YEAR;
    $s[18] = 4.99852801234917238e-03 * DAYS_PER_YEAR;
    $s[19] = 2.30417297573763929e-05 * DAYS_PER_YEAR;
    $s[20] = 2.85885980666130812e-04 * SOLAR_MASS;

    $s[21] = 1.28943695621391310e+01;
    $s[22] = -1.51111514016986312e+01;
    $s[23] = -2.23307578892655734e-01;
    $s[24] = 2.96460137564761618e-03 * DAYS_PER_YEAR;
    $s[25] = 2.37847173959480950e-03 * DAYS_PER_YEAR;
    $s[26] = -2.96589568540237556e-05 * DAYS_PER_YEAR;
    $s[27] = 4.36624404335156298e-05 * SOLAR_MASS;

    $s[28] = 1.53796971148509165e+01;
    $s[29] = -2.59193146099879641e+01;
    $s[30] = 1.79258772950371181e-01;
    $s[31] = 2.68067772490389322e-03 * DAYS_PER_YEAR;
    $s[32] = 1.62824170038242295e-03 * DAYS_PER_YEAR;
    $s[33] = -9.51592254519715870e-05 * DAYS_PER_YEAR;
    $s[34] = 5.15138902046611451e-05 * SOLAR_MASS;

    $px = 0.0;
    $py = 0.0;
    $pz = 0.0;
    for ($i = 7; $i < 35; $i += 7) {
        $m = $s[$i + 6];
        $px += $s[$i + 3] * $m;
        $py += $s[$i + 4] * $m;
        $pz += $s[$i + 5] * $m;
    }
    $s[3] = -$px / SOLAR_MASS;
    $s[4] = -$py / SOLAR_MASS;
    $s[5] = -$pz / SOLAR_MASS;
    return $s;
}

function energy(array $s): float {
    $e = 0.0;
    for ($i = 0; $i < 35; $i += 7) {
        $vx = $s[$i + 3];
        $vy = $s[$i + 4];
        $vz = $s[$i + 5];
        $mi = $s[$i + 6];
        $e += 0.5 * $mi * ($vx * $vx + $vy * $vy + $vz * $vz);
        for ($j = $i + 7; $j < 35; $j += 7) {
            $dx = $s[$i] - $s[$j];
            $dy = $s[$i + 1] - $s[$j + 1];
            $dz = $s[$i + 2] - $s[$j + 2];
            $dist = sqrt($dx * $dx + $dy * $dy + $dz * $dz);
            $e -= ($mi * $s[$j + 6]) / $dist;
        }
    }
    return $e;
}

function advance(array &$s, int $steps): void {
    for ($k = 0; $k < $steps; $k++) {
        for ($i = 0; $i < 28; $i += 7) {
            $xi = $s[$i];
            $yi = $s[$i + 1];
            $zi = $s[$i + 2];
            $mi = $s[$i + 6];
            for ($j = $i + 7; $j < 35; $j += 7) {
                $dx = $xi - $s[$j];
                $dy = $yi - $s[$j + 1];
                $dz = $zi - $s[$j + 2];
                $d2 = $dx * $dx + $dy * $dy + $dz * $dz;
                $mag = DT / ($d2 * sqrt($d2));
                $mj = $s[$j + 6];
                $s[$i + 3] -= ($dx * $mj) * $mag;
                $s[$i + 4] -= ($dy * $mj) * $mag;
                $s[$i + 5] -= ($dz * $mj) * $mag;
                $s[$j + 3] += ($dx * $mi) * $mag;
                $s[$j + 4] += ($dy * $mi) * $mag;
                $s[$j + 5] += ($dz * $mi) * $mag;
            }
        }
        for ($i = 0; $i < 35; $i += 7) {
            $s[$i] += DT * $s[$i + 3];
            $s[$i + 1] += DT * $s[$i + 4];
            $s[$i + 2] += DT * $s[$i + 5];
        }
    }
}

function solve(int $steps): string {
    $s = init_state();
    $e0 = energy($s);
    advance($s, $steps);
    $e1 = energy($s);
    return sprintf("%.9f\n%.9f\n", $e0, $e1);
}

$n = ($argc > 1 && trim($argv[1]) !== '') ? (int)$argv[1] : 1000;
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
