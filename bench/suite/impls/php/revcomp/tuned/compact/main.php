<?php
function solve(string $data): string {
    $out = '';
    $parts = preg_split('/((?:^|(?<=[\r\n]))>[^\r\n]*\r?\n?)/', $data, -1, PREG_SPLIT_DELIM_CAPTURE);
    foreach ($parts as $i => $part) {
        if ($i%2) {
            $out .= $part;
        } else {
            $seq = str_replace(["\r", "\n"], '', $part);
            $seq = strtr($seq, 'ABCDGHKMNRSTUVWYabcdghkmnrstuvwy', 'TVGHCDMKNYSAABWRTVGHCDMKNYSAABWR');
            if ($seq !== '') $out .= chunk_split(strrev($seq), 60, "\n");
        }
    }
    return $out;
}

$input = stream_get_contents(STDIN);
$runs = (int)getenv('BENCH_ITERS');
for ($i = 0; $i < max(1, $runs); $i++) {
    $start = hrtime(true);
    $out = solve($input);
    if ($runs) fprintf(STDERR, "ITER_NS %d\n", hrtime(true) - $start);
}
echo $out;
