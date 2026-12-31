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

function solve(string $data): string {
    $ilen = strlen($data);
    $seq = preg_replace('/>[^\n]*\n|\n/', '', $data);
    $clen = strlen($seq);

    $out = [];
    foreach (VARIANTS as $pat) {
        $cnt = preg_match_all('/' . $pat . '/i', $seq);
        $out[] = "{$pat} {$cnt}\n";
    }

    $subbed = preg_replace('~tHa[Nt]~', '<4>', $seq);
    $subbed = preg_replace('~aND|caN|Ha[DS]|WaS~', '<3>', $subbed);
    $subbed = preg_replace('~a[NSt]|BY~', '<2>', $subbed);
    $subbed = preg_replace('~<[^>]*>~', '|', $subbed);
    $subbed = preg_replace('~\|[^|][^|]*\|~', '-', $subbed);

    $out[] = "\n{$ilen}\n{$clen}\n" . strlen($subbed) . "\n";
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
