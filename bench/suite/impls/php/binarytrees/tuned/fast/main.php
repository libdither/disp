<?php
// Store sibling pairs consecutively, with zero for a leaf.
function tree(int $d): array {
    $leaves = 1 << $d;
    $nodes = array_fill(0, 2*$leaves, 0);
    for ($i = 1; $i < $leaves; $i++) $nodes[$i] = 2*$i;
    return $nodes;
}

function check(array $nodes, int $i = 1): int {
    $left = $nodes[$i];
    if (!$left) return 1;
    $a = $nodes[$left];
    $b = $nodes[$left+1];
    return 1 + ($a ? 1 + check($nodes, $a) + check($nodes, $a+1) : 1)
             + ($b ? 1 + check($nodes, $b) + check($nodes, $b+1) : 1);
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
