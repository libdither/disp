<?php
const QUERIES = ['GGT', 'GGTA', 'GGTATT', 'GGTATTTTAATT', 'GGTATTTTAATTTATAGT'];

const CODES = ['A' => 0, 'C' => 1, 'G' => 2, 'T' => 3];

function extract_three(string $data): string {
    $collecting = false;
    $seq = '';
    for ($pos = 0; $pos < strlen($data); $pos += $len + 1) {
        $len = strcspn($data, "\r\n", $pos);
        if ($data[$pos] === '>') {
            if ($collecting) break;
            $collecting = substr($data, $pos, 6) === '>THREE';
        } elseif ($collecting) {
            $seq .= trim(substr($data, $pos, $len), " \t\v\f");
        }
    }
    return strtoupper($seq);
}

function fmt_pct_half_up(int $cnt, int $total): string {
    $val = intdiv(200000 * $cnt + $total, 2 * $total);
    return sprintf('%d.%03d', intdiv($val, 1000), $val % 1000);
}

function solve(string $data): string {
    $seq = extract_three($data);
    $n = strlen($seq);
    $out = [];

    $single = array_fill(0, 4, 0);
    $pairs = array_fill(0, 16, 0);
    $prev = 4;
    for ($i = 0; $i < $n; $i++) {
        $base = CODES[$seq[$i]] ?? 4;
        $seq[$i] = chr($base);
        if ($base < 4) {
            $single[$base]++;
            if ($prev < 4) $pairs[4 * $prev + $base]++;
        }
        $prev = $base;
    }

    foreach ([$single, $pairs] as $idx => $counts) {
        $total = max(1, $n - $idx);
        $keys = array_keys($counts);
        usort($keys, static fn($a, $b) => ($counts[$b] <=> $counts[$a]) ?: ($a <=> $b));
        foreach ($keys as $key) {
            $name = ($idx ? 'ACGT'[$key >> 2] : '') . 'ACGT'[$key & 3];
            $out[] = "$name " . fmt_pct_half_up($counts[$key], $total) . "\n";
        }
        $out[] = "\n";
    }

    foreach (QUERIES as $q) {
        $k = strlen($q);
        $mask = (1 << (2 * $k)) - 1;
        $map = [];
        $key = $valid = 0;
        for ($i = 0; $i < $n; $i++) {
            $base = ord($seq[$i]);
            if ($base >= 4) {
                $valid = 0;
                continue;
            }
            $key = (($key << 2) | $base) & $mask;
            if (++$valid >= $k) $map[$key] = ($map[$key] ?? 0) + 1;
        }
        $target = 0;
        foreach (str_split($q) as $c) $target = ($target << 2) | CODES[$c];
        $out[] = ($map[$target] ?? 0) . "\t$q\n";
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
