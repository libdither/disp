<?php
const COMP_FROM = 'ABCDGHKMNRSTUVWYabcdghkmnrstuvwy';
const COMP_TO   = 'TVGHCDMKNYSAABWRTVGHCDMKNYSAABWR';

function flush_record(array &$out, ?string $header, string $seq): void {
    if ($header === null && $seq === '') {
        return;
    }
    if ($header !== null) {
        $out[] = $header;
    }
    $clean = str_replace(["\r", "\n"], '', $seq);
    if ($clean !== '') {
        $rc = strrev(strtr($clean, COMP_FROM, COMP_TO));
        $out[] = chunk_split($rc, 60, "\n");
    }
}

function solve(string $data): string {
    $len = strlen($data);
    $out = [];
    $header = null;
    $seqParts = [];
    $pos = 0;

    while ($pos < $len) {
        $nl = strpos($data, "\n", $pos);
        if ($nl === false) {
            $line = substr($data, $pos);
            $pos = $len;
        } else {
            $line = substr($data, $pos, $nl - $pos + 1);
            $pos = $nl + 1;
        }
        if ($line !== '' && $line[0] === '>') {
            flush_record($out, $header, implode('', $seqParts));
            $header = $line;
            $seqParts = [];
        } else {
            $seqParts[] = $line;
        }
    }
    flush_record($out, $header, implode('', $seqParts));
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
