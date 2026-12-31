<?php
const IM = 139968;
const IA = 3877;
const IC = 29573;

const ALU =
    'GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGGTCAG' .
    'GAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCGGGCGTGGT' .
    'GGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGGAGGCGGAGGTTG' .
    'CAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTCTCAAAAA';

function build_lut(string $chars, array $probs): string {
    $lut = str_repeat("\0", IM);
    $cum = 0.0;
    $prev = 0;
    $last = strlen($chars) - 1;
    for ($idx = 0; $idx <= $last; $idx++) {
        $cum += $probs[$idx];
        if ($idx === $last) {
            $end = IM;
        } else {
            $limit = (int)($cum * IM);
            while ($limit < IM && ($limit / IM) < $cum) {
                $limit++;
            }
            while ($limit > 0 && (($limit - 1) / IM) >= $cum) {
                $limit--;
            }
            $end = $limit < IM ? $limit : IM;
        }
        if ($end > $prev) {
            $ch = $chars[$idx];
            for ($i = $prev; $i < $end; $i++) {
                $lut[$i] = $ch;
            }
            $prev = $end;
        }
    }
    return $lut;
}

$IUB_LUT = build_lut(
    'acgtBDHKMNRSVWY',
    [0.27, 0.12, 0.12, 0.27, 0.02, 0.02, 0.02, 0.02, 0.02, 0.02, 0.02, 0.02, 0.02, 0.02, 0.02]
);
$HS_LUT = build_lut(
    'acgt',
    [0.3029549426680, 0.1979883004921, 0.1975473066391, 0.3015094502008]
);

function repeat_fasta(string $seq, int $n): string {
    $k = strlen($seq);
    $ext = $seq . substr($seq, 0, 60);
    $pos = 0;
    $rem = $n;
    $chunks = [];
    while ($rem > 0) {
        $m = $rem >= 60 ? 60 : $rem;
        $chunks[] = substr($ext, $pos, $m) . "\n";
        $pos = ($pos + $m) % $k;
        $rem -= $m;
    }
    return implode('', $chunks);
}

function random_fasta(string $lut, int $n, int &$seed): string {
    $s = $seed;
    $rem = $n;
    $chunks = [];
    $line = str_repeat(' ', 61);
    $line[60] = "\n";
    while ($rem >= 60) {
        for ($i = 0; $i < 60; $i++) {
            $s = ($s * IA + IC) % IM;
            $line[$i] = $lut[$s];
        }
        $chunks[] = $line;
        $rem -= 60;
    }
    if ($rem > 0) {
        $tail = str_repeat(' ', $rem + 1);
        for ($i = 0; $i < $rem; $i++) {
            $s = ($s * IA + IC) % IM;
            $tail[$i] = $lut[$s];
        }
        $tail[$rem] = "\n";
        $chunks[] = $tail;
    }
    $seed = $s;
    return implode('', $chunks);
}

function solve(int $n): string {
    global $IUB_LUT, $HS_LUT;
    $seed = 42;
    $out = ">ONE Homo sapiens alu\n" . repeat_fasta(ALU, 2 * $n);
    $out .= ">TWO IUB ambiguity codes\n" . random_fasta($IUB_LUT, 3 * $n, $seed);
    $out .= ">THREE Homo sapiens frequency\n" . random_fasta($HS_LUT, 5 * $n, $seed);
    return $out;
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
