<?php
const LIMB_BITS = 28;
const LIMB_BASE = 268435456;
const LIMB_MASK = 268435455;

function bn_trim(array &$a, int &$n): void {
    while ($n > 0 && $a[$n - 1] === 0) {
        $n--;
    }
}

function bn_cmp(array $a, int $la, array $b, int $lb): int {
    if ($la !== $lb) {
        return $la < $lb ? -1 : 1;
    }
    for ($i = $la - 1; $i >= 0; $i--) {
        if ($a[$i] !== $b[$i]) {
            return $a[$i] < $b[$i] ? -1 : 1;
        }
    }
    return 0;
}

function bn_copy(array &$dst, int &$ld, array $src, int $ls): void {
    $ld = $ls;
    for ($i = 0; $i < $ls; $i++) {
        $dst[$i] = $src[$i];
    }
}

function bn_mul_small(array &$a, int &$n, int $m): void {
    if ($m === 0 || $n === 0) {
        $n = 0;
        return;
    }
    $carry = 0;
    for ($i = 0; $i < $n; $i++) {
        $p = $a[$i] * $m + $carry;
        $a[$i] = $p & LIMB_MASK;
        $carry = $p >> LIMB_BITS;
    }
    while ($carry > 0) {
        $a[$n++] = $carry & LIMB_MASK;
        $carry >>= LIMB_BITS;
    }
}

function bn_mul_small_into(array &$dst, int &$ld, array $src, int $ls, int $m): void {
    if ($m === 0 || $ls === 0) {
        $ld = 0;
        return;
    }
    $carry = 0;
    for ($i = 0; $i < $ls; $i++) {
        $p = $src[$i] * $m + $carry;
        $dst[$i] = $p & LIMB_MASK;
        $carry = $p >> LIMB_BITS;
    }
    $ld = $ls;
    while ($carry > 0) {
        $dst[$ld++] = $carry & LIMB_MASK;
        $carry >>= LIMB_BITS;
    }
}

function bn_add_mag(array &$a, int &$la, array $b, int $lb): void {
    if ($lb > $la) {
        for ($i = $la; $i < $lb; $i++) {
            $a[$i] = 0;
        }
        $la = $lb;
    }
    $carry = 0;
    for ($i = 0; $i < $lb; $i++) {
        $s = $a[$i] + $b[$i] + $carry;
        if ($s >= LIMB_BASE) {
            $a[$i] = $s - LIMB_BASE;
            $carry = 1;
        } else {
            $a[$i] = $s;
            $carry = 0;
        }
    }
    $i = $lb;
    while ($carry > 0 && $i < $la) {
        $s = $a[$i] + $carry;
        if ($s >= LIMB_BASE) {
            $a[$i] = $s - LIMB_BASE;
            $carry = 1;
        } else {
            $a[$i] = $s;
            $carry = 0;
        }
        $i++;
    }
    if ($carry > 0) {
        $a[$la++] = $carry;
    }
}

function bn_sub_mag(array &$a, int &$la, array $b, int $lb): void {
    $borrow = 0;
    for ($i = 0; $i < $lb; $i++) {
        $d = $a[$i] - $b[$i] - $borrow;
        if ($d < 0) {
            $a[$i] = $d + LIMB_BASE;
            $borrow = 1;
        } else {
            $a[$i] = $d;
            $borrow = 0;
        }
    }
    $i = $lb;
    while ($borrow > 0 && $i < $la) {
        $d = $a[$i] - $borrow;
        if ($d < 0) {
            $a[$i] = $d + LIMB_BASE;
            $borrow = 1;
        } else {
            $a[$i] = $d;
            $borrow = 0;
        }
        $i++;
    }
    bn_trim($a, $la);
}

function bn_signed_add_pos(bool &$accNeg, array &$acc, int &$la, array $pos, int $lp): void {
    if (!$accNeg) {
        bn_add_mag($acc, $la, $pos, $lp);
        return;
    }
    $c = bn_cmp($acc, $la, $pos, $lp);
    if ($c > 0) {
        bn_sub_mag($acc, $la, $pos, $lp);
        return;
    }
    if ($c === 0) {
        $la = 0;
        $accNeg = false;
        return;
    }
    if ($lp > $la) {
        for ($i = $la; $i < $lp; $i++) {
            $acc[$i] = 0;
        }
    }
    $borrow = 0;
    for ($i = 0; $i < $lp; $i++) {
        $d = $pos[$i] - $acc[$i] - $borrow;
        if ($d < 0) {
            $acc[$i] = $d + LIMB_BASE;
            $borrow = 1;
        } else {
            $acc[$i] = $d;
            $borrow = 0;
        }
    }
    $la = $lp;
    bn_trim($acc, $la);
    $accNeg = false;
}

function solve(int $n): string {
    $acc = [];
    $lacc = 0;
    $accNeg = false;
    $den = [1];
    $lden = 1;
    $num = [1];
    $lnum = 1;

    $tmp = [];
    $ltmp = 0;
    $qd = [];
    $lqd = 0;
    $rem = [];
    $lrem = 0;
    $aux = [];
    $laux = 0;

    $k = 0;
    $emitted = 0;
    $line = '';
    $out = [];

    while ($emitted < $n) {
        $k++;
        $k2 = 2 * $k + 1;

        bn_mul_small_into($aux, $laux, $num, $lnum, 2);
        bn_signed_add_pos($accNeg, $acc, $lacc, $aux, $laux);
        bn_mul_small($acc, $lacc, $k2);
        if ($lacc === 0) {
            $accNeg = false;
        }
        bn_mul_small($den, $lden, $k2);
        bn_mul_small($num, $lnum, $k);

        if (!$accNeg && bn_cmp($acc, $lacc, $num, $lnum) >= 0) {
            bn_mul_small_into($tmp, $ltmp, $num, $lnum, 3);
            bn_add_mag($tmp, $ltmp, $acc, $lacc);

            $q = 0;
            if ($ltmp === $lden) {
                if ($lden === 1) {
                    $q = intdiv($tmp[0], $den[0]);
                } else {
                    $q = intdiv(($tmp[$ltmp - 1] << LIMB_BITS) | $tmp[$ltmp - 2], ($den[$lden - 1] << LIMB_BITS) | $den[$lden - 2]);
                }
            } elseif ($ltmp > $lden) {
                $q = intdiv(($tmp[$ltmp - 1] << LIMB_BITS) | $tmp[$ltmp - 2], $den[$lden - 1]);
            }

            bn_mul_small_into($qd, $lqd, $den, $lden, $q);
            while (bn_cmp($tmp, $ltmp, $qd, $lqd) < 0) {
                $q--;
                bn_sub_mag($qd, $lqd, $den, $lden);
            }
            bn_copy($rem, $lrem, $tmp, $ltmp);
            bn_sub_mag($rem, $lrem, $qd, $lqd);
            while (bn_cmp($rem, $lrem, $den, $lden) >= 0) {
                $q++;
                bn_sub_mag($rem, $lrem, $den, $lden);
            }

            bn_copy($aux, $laux, $rem, $lrem);
            bn_add_mag($aux, $laux, $num, $lnum);
            if (bn_cmp($aux, $laux, $den, $lden) < 0) {
                $emitted++;
                $line .= (string)$q;
                if (strlen($line) === 10) {
                    $out[] = "{$line}\t:{$emitted}\n";
                    $line = '';
                }
                if ($q > 0) {
                    bn_mul_small_into($qd, $lqd, $den, $lden, $q);
                    $c = bn_cmp($acc, $lacc, $qd, $lqd);
                    if ($c >= 0) {
                        bn_sub_mag($acc, $lacc, $qd, $lqd);
                        $accNeg = false;
                    } else {
                        bn_copy($aux, $laux, $qd, $lqd);
                        bn_sub_mag($aux, $laux, $acc, $lacc);
                        bn_copy($acc, $lacc, $aux, $laux);
                        $accNeg = $lacc > 0;
                    }
                }
                bn_mul_small($acc, $lacc, 10);
                if ($lacc === 0) {
                    $accNeg = false;
                }
                bn_mul_small($num, $lnum, 10);
            }
        }
    }

    if ($line !== '') {
        $out[] = str_pad($line, 10, ' ') . "\t:{$emitted}\n";
    }
    return implode('', $out);
}

$n = ($argc > 1 && trim($argv[1]) !== '') ? (int)$argv[1] : 30;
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
