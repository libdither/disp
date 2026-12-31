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

// The generated grammar uses compact ASCII, unescaped strings and integers.
final class Parser {
    private int $pos = 0;

    public function __construct(private string $input) {}

    private function take(string $token): bool {
        if (substr($this->input, $this->pos, strlen($token)) !== $token) return false;
        $this->pos += strlen($token);
        return true;
    }

    private function text(): string {
        if (!$this->take('"')) throw new RuntimeException('expected string');
        $end = strpos($this->input, '"', $this->pos);
        if ($end === false) throw new RuntimeException('unterminated string');
        $s = substr($this->input, $this->pos, $end - $this->pos);
        $this->pos = $end + 1;
        return $s;
    }

    private function value(): mixed {
        if ($this->take('{')) {
            $obj = new stdClass();
            if ($this->take('}')) return $obj;
            do {
                $key = $this->text();
                if (!$this->take(':')) throw new RuntimeException('expected colon');
                $obj->$key = $this->value();
            } while ($this->take(','));
            if (!$this->take('}')) throw new RuntimeException('expected }');
            return $obj;
        }
        if ($this->take('[')) {
            $arr = [];
            if ($this->take(']')) return $arr;
            do {
                $arr[] = $this->value();
            } while ($this->take(','));
            if (!$this->take(']')) throw new RuntimeException('expected ]');
            return $arr;
        }
        if (($this->input[$this->pos] ?? '') === '"') return $this->text();
        if ($this->take('true')) return true;
        if ($this->take('false')) return false;
        if ($this->take('null')) return null;
        $len = strspn($this->input, '0123456789', $this->pos);
        if (!$len) throw new RuntimeException('expected integer');
        $value = (int)substr($this->input, $this->pos, $len);
        $this->pos += $len;
        return $value;
    }

    public function parse(): mixed {
        $ast = $this->value();
        if ($this->pos !== strlen($this->input)) throw new RuntimeException('trailing input');
        return $ast;
    }
}

// Add in two limbs so PHP never promotes an overflowing signed sum to float.
function add64(int $a, int $b): int {
    $lo = ($a & 0xffffffff) + ($b & 0xffffffff);
    $hi = ($a >> 32) + ($b >> 32) + ($lo >> 32);
    return ($hi << 32) | ($lo & 0xffffffff);
}

function walk_ast(mixed $val): array {
    $count = 1;
    $sum = is_int($val) ? $val : 0;
    if (is_array($val) || is_object($val)) {
        foreach ($val as $child) {
            [$c, $s] = walk_ast($child);
            $count += $c;
            $sum = add64($sum, $s);
        }
    }
    return [$count, $sum];
}

function serialize_ast(mixed $val, string &$out): void {
    if (is_array($val) || is_object($val)) {
        $obj = is_object($val);
        $out .= $obj ? '{' : '[';
        $first = true;
        foreach ($val as $key => $child) {
            if (!$first) $out .= ',';
            $first = false;
            if ($obj) $out .= '"' . $key . '":';
            serialize_ast($child, $out);
        }
        $out .= $obj ? '}' : ']';
    } elseif (is_string($val)) {
        $out .= '"' . $val . '"';
    } elseif (is_bool($val)) {
        $out .= $val ? 'true' : 'false';
    } else {
        $out .= $val === null ? 'null' : (string)$val;
    }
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
    $ast = (new Parser($raw))->parse();
    [$nodeCount, $intSum] = walk_ast($ast);
    $reserialized = '';
    serialize_ast($ast, $reserialized);
    if ($reserialized !== $raw) {
        throw new RuntimeException('roundtrip mismatch');
    }
    [$hh, $hl] = fnv1a_64($reserialized);
    return sprintf("%d %d %u %08x%08x\n", strlen($reserialized), $nodeCount, $intSum, $hh, $hl);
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
