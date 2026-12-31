<?php
class Stage {
    public int $prime;
    public ?Stage $next = null;
    public function __construct(int $prime) {
        $this->prime = $prime;
    }
}

function solve(int $n): string {
    if ($n <= 0) {
        return '';
    }
    $head = null;
    $tail = null;
    $found = 0;
    $cand = 2;
    $out = [];

    while ($found < $n) {
        $cur = $head;
        $passed = true;
        while ($cur !== null) {
            if ($cand % $cur->prime === 0) {
                $passed = false;
                break;
            }
            $cur = $cur->next;
        }
        if ($passed) {
            $out[] = (string)$cand;
            $node = new Stage($cand);
            if ($tail !== null) {
                $tail->next = $node;
            } else {
                $head = $node;
            }
            $tail = $node;
            $found++;
        }
        $cand++;
    }
    return implode("\n", $out) . "\n";
}

$n = ($argc > 1 && trim($argv[1]) !== '') ? (int)$argv[1] : 100;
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
