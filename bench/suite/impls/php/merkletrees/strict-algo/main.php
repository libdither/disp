<?php
const LEAF_SALT_H = 0x9E3779B9;
const LEAF_SALT_L = 0x7F4A7C15;
const NODE_SALT_H = 0xD1B54A32;
const NODE_SALT_L = 0xD192ED03;

// M1 = 0xBF58476D1CE4E5B9
const M1_H = 0xBF58476D;
const M1_1 = 0x1CE4;
const M1_0 = 0xE5B9;

// M2 = 0x94D049BB133111EB
const M2_H = 0x94D049BB;
const M2_1 = 0x1331;
const M2_0 = 0x11EB;

function mix64(int $xh, int $xl): array {
    // x ^= x >> 30
    $sh = $xh >> 30;
    $sl = (($xl >> 30) | ($xh << 2)) & 0xFFFFFFFF;
    $xh ^= $sh;
    $xl ^= $sl;

    // x *= M1
    $a0 = $xl & 0xFFFF;
    $a1 = $xl >> 16;
    $p00 = $a0 * M1_0;
    $p01 = $a0 * M1_1;
    $p10 = $a1 * M1_0;
    $p11 = $a1 * M1_1;
    $mid = ($p00 >> 16) + ($p01 & 0xFFFF) + ($p10 & 0xFFFF);
    $xl = (($mid & 0xFFFF) << 16) | ($p00 & 0xFFFF);
    $carry = ($mid >> 16) + ($p01 >> 16) + ($p10 >> 16) + $p11;
    $h1 = (($xh * M1_0) & 0xFFFFFFFF) + ((($xh * M1_1) & 0xFFFF) << 16);
    $h2 = ((M1_H * $a0) & 0xFFFFFFFF) + (((M1_H * $a1) & 0xFFFF) << 16);
    $xh = ($h1 + $h2 + $carry) & 0xFFFFFFFF;

    // x ^= x >> 27
    $sh = $xh >> 27;
    $sl = (($xl >> 27) | ($xh << 5)) & 0xFFFFFFFF;
    $xh ^= $sh;
    $xl ^= $sl;

    // x *= M2
    $a0 = $xl & 0xFFFF;
    $a1 = $xl >> 16;
    $p00 = $a0 * M2_0;
    $p01 = $a0 * M2_1;
    $p10 = $a1 * M2_0;
    $p11 = $a1 * M2_1;
    $mid = ($p00 >> 16) + ($p01 & 0xFFFF) + ($p10 & 0xFFFF);
    $xl = (($mid & 0xFFFF) << 16) | ($p00 & 0xFFFF);
    $carry = ($mid >> 16) + ($p01 >> 16) + ($p10 >> 16) + $p11;
    $h1 = (($xh * M2_0) & 0xFFFFFFFF) + ((($xh * M2_1) & 0xFFFF) << 16);
    $h2 = ((M2_H * $a0) & 0xFFFFFFFF) + (((M2_H * $a1) & 0xFFFF) << 16);
    $xh = ($h1 + $h2 + $carry) & 0xFFFFFFFF;

    // x ^= x >> 31
    $sh = $xh >> 31;
    $sl = (($xl >> 31) | ($xh << 1)) & 0xFFFFFFFF;
    return [$xh ^ $sh, $xl ^ $sl];
}

function node_hash(int $lh, int $ll, int $rh, int $rl): array {
    $rotH = (($rh << 17) | ($rl >> 15)) & 0xFFFFFFFF;
    $rotL = (($rl << 17) | ($rh >> 15)) & 0xFFFFFFFF;
    return mix64($lh ^ $rotH ^ NODE_SALT_H, $ll ^ $rotL ^ NODE_SALT_L);
}

class MerkleNode {
    public int $hh;
    public int $hl;
    public ?MerkleNode $left;
    public ?MerkleNode $right;
    public function __construct(int $hh, int $hl, ?MerkleNode $left, ?MerkleNode $right) {
        $this->hh = $hh;
        $this->hl = $hl;
        $this->left = $left;
        $this->right = $right;
    }
}

function build_tree(int $depth, int $idx): MerkleNode {
    if ($depth === 0) {
        [$hh, $hl] = mix64(($idx >> 32) ^ LEAF_SALT_H, ($idx & 0xFFFFFFFF) ^ LEAF_SALT_L);
        return new MerkleNode($hh, $hl, null, null);
    }
    $left = build_tree($depth - 1, $idx << 1);
    $right = build_tree($depth - 1, ($idx << 1) | 1);
    [$hh, $hl] = node_hash($left->hh, $left->hl, $right->hh, $right->hl);
    return new MerkleNode($hh, $hl, $left, $right);
}

function verify_tree(MerkleNode $node): int {
    if ($node->left === null || $node->right === null) {
        return 1;
    }
    $lc = verify_tree($node->left);
    $rc = verify_tree($node->right);
    if ($lc === 0 || $rc === 0) {
        return 0;
    }
    [$eh, $el] = node_hash($node->left->hh, $node->left->hl, $node->right->hh, $node->right->hl);
    if ($node->hh !== $eh || $node->hl !== $el) {
        return 0;
    }
    return 1 + $lc + $rc;
}

function solve(int $depth): string {
    $root = build_tree($depth, 0);
    $verified = verify_tree($root);
    return sprintf("%08x%08x %d\n", $root->hh, $root->hl, $verified);
}

$d = ($argc > 1 && trim($argv[1]) !== '') ? (int)$argv[1] : 10;
$raw = getenv('BENCH_ITERS');
$iters = ($raw !== false && $raw !== '') ? (int)$raw : 0;
if ($iters > 0) {
    $out = '';
    for ($i = 0; $i < $iters; $i++) {
        $t0 = hrtime(true);
        $out = solve($d);
        $dt = hrtime(true) - $t0;
        fwrite(STDERR, 'ITER_NS ' . ($dt > 0 ? $dt : 1) . "\n");
    }
    fwrite(STDOUT, $out);
} else {
    fwrite(STDOUT, solve($d));
}
