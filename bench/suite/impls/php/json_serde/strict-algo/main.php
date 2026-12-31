<?php
function generate_json(int $n): string {
    $parts = ['{"items":['];
    for ($i = 0; $i < $n; $i++) {
        if ($i > 0) {
            $parts[] = ',';
        }
        $active = ($i % 2 === 0) ? 'true' : 'false';
        $opt = ($i % 5 === 0) ? 'null' : (string)(($i * 17 + 3) % 1000);
        $score = ($i * 37 + 11) % 10000;
        $t0 = $i % 7;
        $t1 = ($i + 1) % 7;
        $t2 = ($i + 2) % 7;
        $parts[] = "{\"id\":{$i},\"active\":{$active},\"name\":\"item_{$i}\",\"tags\":[{$t0},{$t1},{$t2}],\"meta\":{\"score\":{$score},\"opt\":{$opt}}}";
    }
    $parts[] = "],\"count\":{$n}}";
    return implode('', $parts);
}

function walk_ast(mixed $val): array {
    if ($val === null || is_bool($val) || is_string($val)) {
        return [1, 0];
    }
    if (is_int($val)) {
        return [1, $val];
    }
    if (is_array($val)) {
        $cnt = 1;
        $total = 0;
        foreach ($val as $v) {
            [$c, $s] = walk_ast($v);
            $cnt += $c;
            $total += $s;
        }
        return [$cnt, $total];
    }
    throw new RuntimeException('Unsupported JSON value');
}

function fnv1a_64(string $data): array {
    $ch = 0xCBF29CE4;
    $cl = 0x84222325;
    $len = strlen($data);
    for ($i = 0; $i < $len; $i++) {
        $cl ^= ord($data[$i]);
        $tlo = $cl * 435;
        $ch = ($ch * 435 + $cl * 256 + ($tlo >> 32)) & 0xFFFFFFFF;
        $cl = $tlo & 0xFFFFFFFF;
    }
    return [$ch, $cl];
}

function solve(int $n): string {
    $raw = generate_json($n);
    $ast = json_decode($raw, true, 512, JSON_THROW_ON_ERROR);
    [$nodeCount, $intSum] = walk_ast($ast);
    $reserialized = json_encode($ast, JSON_THROW_ON_ERROR);
    if ($reserialized !== $raw) {
        throw new RuntimeException('roundtrip mismatch');
    }
    [$hh, $hl] = fnv1a_64($reserialized);
    return sprintf("%d %d %d %08x%08x\n", strlen($reserialized), $nodeCount, $intSum, $hh, $hl);
}

$n = ($argc > 1 && trim($argv[1]) !== '') ? (int)$argv[1] : 50;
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
