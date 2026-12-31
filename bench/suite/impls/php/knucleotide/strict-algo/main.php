<?php
const QUERIES = ['GGT', 'GGTA', 'GGTATT', 'GGTATTTTAATT', 'GGTATTTTAATTTATAGT'];

function extract_three(string $data): string {
    $pos = strpos($data, '>THREE');
    if ($pos === false) {
        return '';
    }
    $nl = strpos($data, "\n", $pos);
    if ($nl === false) {
        return '';
    }
    $start = $nl + 1;
    $next = strpos($data, "\n>", $start);
    if ($next === false) {
        $chunk = substr($data, $start);
    } else {
        $chunk = substr($data, $start, $next - $start);
    }
    return strtoupper(str_replace(["\r", "\n", " ", "\t"], '', $chunk));
}

function fmt_pct_half_up(int $cnt, int $total): string {
    $val = intdiv(200000 * $cnt + $total, 2 * $total);
    return sprintf('%d.%03d', intdiv($val, 1000), $val % 1000);
}

function solve(string $data): string {
    $seq = extract_three($data);
    $n = strlen($seq);
    $out = [];

    $c1 = ['A' => 0, 'C' => 0, 'G' => 0, 'T' => 0];
    $counts = count_chars($seq, 1);
    foreach (['A', 'C', 'G', 'T'] as $b) {
        $c1[$b] = $counts[ord($b)] ?? 0;
    }
    $e1 = [];
    foreach ($c1 as $k => $v) {
        $e1[] = [$k, $v];
    }
    usort($e1, static function ($a, $b) {
        if ($b[1] !== $a[1]) return $b[1] <=> $a[1];
        return strcmp($a[0], $b[0]);
    });
    $denom1 = $n > 0 ? $n : 1;
    foreach ($e1 as [$k, $cnt]) {
        $out[] = "{$k} " . fmt_pct_half_up($cnt, $denom1) . "\n";
    }
    $out[] = "\n";

    $c2 = [];
    foreach (['A', 'C', 'G', 'T'] as $a) {
        foreach (['A', 'C', 'G', 'T'] as $b) {
            $c2[$a . $b] = 0;
        }
    }
    $lim = $n - 1;
    for ($i = 0; $i < $lim; $i++) {
        $pair = $seq[$i] . $seq[$i + 1];
        if (isset($c2[$pair])) {
            $c2[$pair]++;
        }
    }
    $e2 = [];
    foreach ($c2 as $k => $v) {
        $e2[] = [$k, $v];
    }
    usort($e2, static function ($a, $b) {
        if ($b[1] !== $a[1]) return $b[1] <=> $a[1];
        return strcmp($a[0], $b[0]);
    });
    $denom2 = $n > 1 ? $n - 1 : 1;
    foreach ($e2 as [$k, $cnt]) {
        $out[] = "{$k} " . fmt_pct_half_up($cnt, $denom2) . "\n";
    }
    $out[] = "\n";

    foreach (QUERIES as $q) {
        $cnt = 0;
        $pos = 0;
        while (($idx = strpos($seq, $q, $pos)) !== false) {
            $cnt++;
            $pos = $idx + 1;
        }
        $out[] = "{$cnt}\t{$q}\n";
    }

    return implode('', $out);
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
