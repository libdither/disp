<?php
function complement(string $seq): string {
    $clean = str_replace(["\n", "\r"], '', $seq);
    if ($clean === '') return '';
    $rc = strtr(strrev($clean), 'ABCDGHKMNRSTUVWYabcdghkmnrstuvwy', 'TVGHCDMKNYSAABWRTVGHCDMKNYSAABWR');
    return chunk_split($rc, 60, "\n");
}

function solve(string $data): string {
    $out = '';
    $start = $i = 0;
    while (($i = strpos($data, '>', $i)) !== false) {
        if ($i && $data[$i-1] !== "\n" && $data[$i-1] !== "\r") {
            $i++;
            continue;
        }
        $out .= complement(substr($data, $start, $i-$start));
        $end = $i + strcspn($data, "\r\n", $i);
        if (($data[$end] ?? '') === "\r") $end++;
        if (($data[$end] ?? '') === "\n") $end++;
        $out .= substr($data, $i, $end-$i);
        $start = $i = $end;
    }
    return $out . complement(substr($data, $start));
}

$input = stream_get_contents(STDIN);
$runs = (int)getenv('BENCH_ITERS');
for ($i = 0; $i < max(1, $runs); $i++) {
    $start = hrtime(true);
    $out = solve($input);
    if ($runs) fprintf(STDERR, "ITER_NS %d\n", hrtime(true) - $start);
}
echo $out;
