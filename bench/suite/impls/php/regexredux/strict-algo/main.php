<?php
const VARIANTS = [
    'agggtaaa|tttaccct',
    '[cgt]gggtaaa|tttaccc[acg]',
    'a[act]ggtaaa|tttacc[agt]t',
    'ag[act]gtaaa|tttac[agt]ct',
    'agg[act]taaa|ttta[agt]cct',
    'aggg[acg]aaa|ttt[cgt]ccct',
    'agggt[cgt]aa|tt[acg]accct',
    'agggta[cgt]a|t[acg]taccct',
    'agggtaa[cgt]|[acg]ttaccct',
];

function count_variants(string $seq): array {
    $code = ['a' => 0, 'c' => 1, 'g' => 2, 't' => 3];
    $lookup = [];
    foreach (['agggtaaa', 'tttaccct'] as $direction => $word) {
        $key = 0;
        foreach (str_split($word) as $c) $key = ($key << 2) | $code[$c];
        $lookup[$key] = 0;
        for ($i = 0; $i < 8; $i++) {
            for ($change = 1; $change <= 3; $change++) {
                $variant = $key ^ ($change << (2 * (7 - $i)));
                $lookup[$variant] = $direction === 0 ? $i + 1 : 8 - $i;
            }
        }
    }

    $counts = $available = array_fill(0, 9, 0);
    $key = $valid = 0;
    for ($i = 0; $i < strlen($seq); $i++) {
        $base = $code[strtolower($seq[$i])] ?? null;
        if ($base === null) {
            $valid = 0;
            continue;
        }
        $key = (($key << 2) | $base) & 0xffff;
        $id = $lookup[$key] ?? null;
        if (++$valid >= 8 && $id !== null && $i - 7 >= $available[$id]) {
            $counts[$id]++;
            $available[$id] = $i + 1;
        }
    }
    return $counts;
}

function substitute(string $src, string &$dst, array $patterns, string $replacement): void {
    $width = strlen($patterns[0]);
    $matches = array_flip($patterns);
    $dst = '';
    for ($i = 0; $i < strlen($src);) {
        if (isset($matches[substr($src, $i, $width)])) {
            $dst .= $replacement;
            $i += $width;
        } else {
            $dst .= $src[$i++];
        }
    }
}

function collapse(string $src, string &$dst, string $open, string $close, string $replacement, int $min): void {
    $dst = '';
    for ($i = 0; $i < strlen($src);) {
        if ($src[$i] === $open) {
            $end = strpos($src, $close, $i + 1);
            if ($end === false) {
                $dst .= substr($src, $i);
                break;
            }
            if ($end - $i - 1 >= $min) {
                $dst .= $replacement;
                $i = $end + 1;
                continue;
            }
        }
        $dst .= $src[$i++];
    }
}

function solve(string $data): string {
    $ilen = strlen($data);
    $seq = $tmp = '';
    $last = strrpos($data, "\n");
    for ($i = 0; $i < $ilen; $i++) {
        if ($data[$i] === '>' && $i < $last) {
            $i = strpos($data, "\n", $i);
        } elseif ($data[$i] !== "\n") {
            $seq .= $data[$i];
        }
    }
    $clen = strlen($seq);
    $counts = count_variants($seq);
    $out = '';
    foreach (VARIANTS as $i => $pat) $out .= "$pat $counts[$i]\n";

    substitute($seq, $tmp, ['tHaN', 'tHat'], '<4>');
    substitute($tmp, $seq, ['aND', 'caN', 'HaD', 'HaS', 'WaS'], '<3>');
    substitute($seq, $tmp, ['aN', 'aS', 'at', 'BY'], '<2>');
    collapse($tmp, $seq, '<', '>', '|', 0);
    collapse($seq, $tmp, '|', '|', '-', 1);
    return $out . "\n$ilen\n$clen\n" . strlen($tmp) . "\n";
}

$data = stream_get_contents(STDIN);
$raw = getenv('BENCH_ITERS');
$iters = ($raw !== false && $raw !== '') ? (int)$raw : 0;
if ($iters > 0) {
    $out = '';
    for ($i = 0; $i < $iters; $i++) {
        $t0 = hrtime(true);
        $out = solve($data);
        $dt = hrtime(true) - $t0;
        fwrite(STDERR, 'ITER_NS ' . ($dt > 0 ? $dt : 1) . "\n");
    }
    fwrite(STDOUT, $out);
} else {
    fwrite(STDOUT, solve($data));
}
