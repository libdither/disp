<?php
const ALU = "GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGGTCAG" .
  "GAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCGGGCGTGGT" .
  "GGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGGAGGCGGAGGTTG" .
  "CAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTCTCAAAAA";

// Each cutoff is the first excluded seed for a cumulative base frequency.
function randomBases(int $length, string $bases, array $limits, int &$seed): string {
    $table = '';
    foreach ($limits as $i => $end) {
        $table .= str_repeat($bases[$i], $end - strlen($table));
    }
    // One full cycle of the generator restores the initial seed.
    $period = min(139968, $length);
    $cycle = str_repeat(' ', $period);
    $tail = $length % 139968;
    $last = $seed;
    for ($i = 0; $i < $period; $i++) {
        $seed = (3877*$seed + 29573) % 139968;
        $cycle[$i] = $table[$seed];
        if ($i+1 == $tail) $last = $seed;
    }
    $seed = $last;
    return str_repeat($cycle, intdiv($length, 139968)) . substr($cycle, 0, $tail);
}

function solve(int $n): string {
    $seed = 42;
    $alu = substr(str_repeat(ALU, intdiv(2*$n, strlen(ALU))+1), 0, 2*$n);
    $iub = randomBases(3*$n, 'acgtBDHKMNRSVWY',
        [37792, 54588, 71384, 109176, 111975, 114774, 117574, 120373, 123172, 125972, 128771, 131570, 134370, 137169, 139968], $seed);
    $human = randomBases(5*$n, 'acgt', [42404, 70117, 97767, 139968], $seed);
    return ">ONE Homo sapiens alu\n" . ($n ? chunk_split($alu, 60, "\n") : '')
         . ">TWO IUB ambiguity codes\n" . ($n ? chunk_split($iub, 60, "\n") : '')
         . ">THREE Homo sapiens frequency\n" . ($n ? chunk_split($human, 60, "\n") : '');
}

$input = (int)(trim($argv[1] ?? '') === '' ? 1000 : $argv[1]);
$runs = (int)getenv('BENCH_ITERS');
for ($i = 0; $i < max(1, $runs); $i++) {
    $start = hrtime(true);
    $out = solve($input);
    if ($runs) fprintf(STDERR, "ITER_NS %d\n", hrtime(true) - $start);
}
echo $out;
