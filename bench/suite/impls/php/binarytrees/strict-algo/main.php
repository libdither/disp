<?php
class TreeNode {
    public ?TreeNode $left;
    public ?TreeNode $right;
    public function __construct(?TreeNode $left, ?TreeNode $right) {
        $this->left = $left;
        $this->right = $right;
    }
}

function make_tree(int $depth): TreeNode {
    if ($depth <= 0) {
        return new TreeNode(null, null);
    }
    $d1 = $depth - 1;
    return new TreeNode(make_tree($d1), make_tree($d1));
}

function check_tree(TreeNode $node): int {
    if ($node->left === null) {
        return 1;
    }
    return 1 + check_tree($node->left) + check_tree($node->right);
}

function solve(int $n): string {
    $minDepth = 4;
    $maxDepth = ($minDepth + 2) > $n ? ($minDepth + 2) : $n;
    $stretchDepth = $maxDepth + 1;
    $lines = [];
    $lines[] = "stretch tree of depth {$stretchDepth}\t check: " . check_tree(make_tree($stretchDepth));
    $longLived = make_tree($maxDepth);
    for ($depth = $minDepth; $depth <= $maxDepth; $depth += 2) {
        $iters = 1 << ($maxDepth - $depth + $minDepth);
        $chk = 0;
        for ($i = 0; $i < $iters; $i++) {
            $chk += check_tree(make_tree($depth));
        }
        $lines[] = "{$iters}\t trees of depth {$depth}\t check: {$chk}";
    }
    $lines[] = "long lived tree of depth {$maxDepth}\t check: " . check_tree($longLived);
    return implode("\n", $lines) . "\n";
}

$n = ($argc > 1 && trim($argv[1]) !== '') ? (int)$argv[1] : 10;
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
