<?php
function tree($d) {
    return $d ? [tree($d-1), tree($d-1)] : [];
}

function check($t) {
    return $t ? 1 + check($t[0]) + check($t[1]) : 1;
}

function solve(int $n): string {
    $n = max(6, $n);
    $d = $n+1;
    $out = "stretch tree of depth $d\t check: " . check(tree($d)) . "\n";
    $long = tree($n);
    for ($d = 4; $d <= $n; $d += 2) {
        $count = 1 << ($n-$d+4);
        $sum = 0;
        for ($i = 0; $i < $count; $i++) $sum += check(tree($d));
        $out .= "$count\t trees of depth $d\t check: $sum\n";
    }
    return $out . "long lived tree of depth $n\t check: " . check($long) . "\n";
}

$input = (int)(trim($argv[1] ?? '') === '' ? 10 : $argv[1]);
$runs = (int)getenv('BENCH_ITERS');
for ($i = 0; $i < max(1, $runs); $i++) {
    $start = hrtime(true);
    $out = solve($input);
    if ($runs) fprintf(STDERR, "ITER_NS %d\n", hrtime(true) - $start);
}
echo $out;
