<?php
const CAP = 256;
const KEY_SPACE = 512;
const KEY_MASK = 511;

// LCG_A = 6364136223846793005 = (0x5851F42D << 32) | 0x4C957F2D
const LCG_AH = 0x5851F42D;
const LCG_A1 = 0x4C95;
const LCG_A0 = 0x7F2D;
// LCG_C = 1442695040888963407 = (0x14057B7E << 32) | 0xF767814F
const LCG_CH = 0x14057B7E;
const LCG_CL = 0xF767814F;

function solve(int $n): string {
    $prev = array_fill(0, KEY_SPACE, -1);
    $next = array_fill(0, KEY_SPACE, -1);
    $vals = array_fill(0, KEY_SPACE, 0);
    $present = array_fill(0, KEY_SPACE, 0);

    $head = -1;
    $tail = -1;
    $size = 0;

    $sh = 0x12345678;
    $sl = 0x9ABCDEF0;
    $ch = 0xCBF29CE4;
    $cl = 0x84222325;
    $hits = 0;
    $misses = 0;
    $evictions = 0;

    for ($step = 0; $step < $n; $step++) {
        // state = (state * LCG_A + LCG_C) mod 2^64
        $a0 = $sl & 0xFFFF;
        $a1 = $sl >> 16;
        $p00 = $a0 * LCG_A0;
        $p01 = $a0 * LCG_A1;
        $p10 = $a1 * LCG_A0;
        $p11 = $a1 * LCG_A1;
        $mid = ($p00 >> 16) + ($p01 & 0xFFFF) + ($p10 & 0xFFFF);
        $mlo = (($mid & 0xFFFF) << 16) | ($p00 & 0xFFFF);
        $carry = ($mid >> 16) + ($p01 >> 16) + ($p10 >> 16) + $p11;
        $h1 = (($sh * LCG_A0) & 0xFFFFFFFF) + ((($sh * LCG_A1) & 0xFFFF) << 16);
        $h2 = ((LCG_AH * $a0) & 0xFFFFFFFF) + (((LCG_AH * $a1) & 0xFFFF) << 16);
        $mhi = ($h1 + $h2 + $carry) & 0xFFFFFFFF;
        $slo = $mlo + LCG_CL;
        $sh = ($mhi + LCG_CH + ($slo >> 32)) & 0xFFFFFFFF;
        $sl = $slo & 0xFFFFFFFF;

        $op = $sh % 10;
        $key = ($sl >> 16) & KEY_MASK;

        if ($op < 6) {
            if ($present[$key] !== 0) {
                if ($head !== $key) {
                    $p = $prev[$key];
                    $nx = $next[$key];
                    if ($p !== -1) $next[$p] = $nx; else $head = $nx;
                    if ($nx !== -1) $prev[$nx] = $p; else $tail = $p;
                    $prev[$key] = -1;
                    $next[$key] = $head;
                    if ($head !== -1) $prev[$head] = $key; else $tail = $key;
                    $head = $key;
                }
                $hits++;
                $cl ^= $vals[$key];
                $tlo = $cl * 435;
                $ch = ($ch * 435 + $cl * 256 + ($tlo >> 32)) & 0xFFFFFFFF;
                $cl = $tlo & 0xFFFFFFFF;
            } else {
                $misses++;
                $cl ^= ($key + 1);
                $tlo = $cl * 435;
                $ch = ($ch * 435 + $cl * 256 + ($tlo >> 32)) & 0xFFFFFFFF;
                $cl = $tlo & 0xFFFFFFFF;
            }
        } else {
            $val = ((($sl >> 8) | (($sh & 0xFF) << 24)) ^ $step) & 0xFFFFFFFF;
            if ($present[$key] !== 0) {
                $vals[$key] = $val;
                if ($head !== $key) {
                    $p = $prev[$key];
                    $nx = $next[$key];
                    if ($p !== -1) $next[$p] = $nx; else $head = $nx;
                    if ($nx !== -1) $prev[$nx] = $p; else $tail = $p;
                    $prev[$key] = -1;
                    $next[$key] = $head;
                    if ($head !== -1) $prev[$head] = $key; else $tail = $key;
                    $head = $key;
                }
            } else {
                if ($size >= CAP) {
                    $ev = $tail;
                    $p = $prev[$ev];
                    if ($p !== -1) $next[$p] = -1; else $head = -1;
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
                if ($head !== -1) $prev[$head] = $key; else $tail = $key;
                $head = $key;
                $size++;
            }
        }
    }

    $cur = $head;
    while ($cur !== -1) {
        $ch ^= $cur;
        $cl ^= $vals[$cur];
        $tlo = $cl * 435;
        $ch = ($ch * 435 + $cl * 256 + ($tlo >> 32)) & 0xFFFFFFFF;
        $cl = $tlo & 0xFFFFFFFF;
        $cur = $next[$cur];
    }

    return sprintf("%d %d %d %d %08x%08x\n", $hits, $misses, $evictions, $size, $ch, $cl);
}

$n = ($argc > 1 && trim($argv[1]) !== '') ? (int)$argv[1] : 2000;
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
