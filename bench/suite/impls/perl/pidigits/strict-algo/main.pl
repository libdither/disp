use strict;
use warnings;
use integer;

my $LIMB_BITS = 28;
my $LIMB_BASE = 268435456;
my $LIMB_MASK = 268435455;

sub bn_trim {
    my ($a) = @_;
    pop @$a while @$a && $a->[-1] == 0;
}

sub bn_cmp {
    my ($a, $b) = @_;
    my $la = @$a;
    my $lb = @$b;
    return $la <=> $lb if $la != $lb;
    for (my $i = $la - 1; $i >= 0; $i--) {
        return $a->[$i] <=> $b->[$i] if $a->[$i] != $b->[$i];
    }
    return 0;
}

sub bn_mul_small {
    my ($a, $m) = @_;
    if ($m == 0 || !@$a) {
        @$a = ();
        return;
    }
    my $carry = 0;
    my $n = @$a;
    for (my $i = 0; $i < $n; $i++) {
        my $p = $a->[$i] * $m + $carry;
        $a->[$i] = $p & $LIMB_MASK;
        $carry = $p >> $LIMB_BITS;
    }
    while ($carry > 0) {
        push @$a, $carry & $LIMB_MASK;
        $carry >>= $LIMB_BITS;
    }
}

sub bn_mul_small_into {
    my ($dst, $src, $m) = @_;
    if ($m == 0 || !@$src) {
        @$dst = ();
        return;
    }
    my $carry = 0;
    my $n = @$src;
    $#$dst = $n - 1;
    for (my $i = 0; $i < $n; $i++) {
        my $p = $src->[$i] * $m + $carry;
        $dst->[$i] = $p & $LIMB_MASK;
        $carry = $p >> $LIMB_BITS;
    }
    while ($carry > 0) {
        push @$dst, $carry & $LIMB_MASK;
        $carry >>= $LIMB_BITS;
    }
}

sub bn_add_mag {
    my ($a, $b) = @_;
    my $la = @$a;
    my $lb = @$b;
    if ($lb > $la) {
        push @$a, (0) x ($lb - $la);
        $la = $lb;
    }
    my $carry = 0;
    for (my $i = 0; $i < $lb; $i++) {
        my $s = $a->[$i] + $b->[$i] + $carry;
        if ($s >= $LIMB_BASE) {
            $a->[$i] = $s - $LIMB_BASE;
            $carry = 1;
        } else {
            $a->[$i] = $s;
            $carry = 0;
        }
    }
    my $i = $lb;
    while ($carry > 0 && $i < $la) {
        my $s = $a->[$i] + $carry;
        if ($s >= $LIMB_BASE) {
            $a->[$i] = $s - $LIMB_BASE;
            $carry = 1;
        } else {
            $a->[$i] = $s;
            $carry = 0;
        }
        $i++;
    }
    push @$a, $carry if $carry > 0;
}

sub bn_sub_mag {
    my ($a, $b) = @_;
    my $la = @$a;
    my $lb = @$b;
    my $borrow = 0;
    for (my $i = 0; $i < $lb; $i++) {
        my $d = $a->[$i] - $b->[$i] - $borrow;
        if ($d < 0) {
            $a->[$i] = $d + $LIMB_BASE;
            $borrow = 1;
        } else {
            $a->[$i] = $d;
            $borrow = 0;
        }
    }
    my $i = $lb;
    while ($borrow > 0 && $i < $la) {
        my $d = $a->[$i] - $borrow;
        if ($d < 0) {
            $a->[$i] = $d + $LIMB_BASE;
            $borrow = 1;
        } else {
            $a->[$i] = $d;
            $borrow = 0;
        }
        $i++;
    }
    bn_trim($a);
}

sub bn_signed_add_pos {
    my ($acc_neg_ref, $acc, $pos) = @_;
    if (!$$acc_neg_ref) {
        bn_add_mag($acc, $pos);
        return;
    }
    my $c = bn_cmp($acc, $pos);
    if ($c > 0) {
        bn_sub_mag($acc, $pos);
        return;
    }
    if ($c == 0) {
        @$acc = ();
        $$acc_neg_ref = 0;
        return;
    }
    my $lp = @$pos;
    my $la = @$acc;
    push @$acc, (0) x ($lp - $la) if $lp > $la;
    my $borrow = 0;
    for (my $i = 0; $i < $lp; $i++) {
        my $d = $pos->[$i] - $acc->[$i] - $borrow;
        if ($d < 0) {
            $acc->[$i] = $d + $LIMB_BASE;
            $borrow = 1;
        } else {
            $acc->[$i] = $d;
            $borrow = 0;
        }
    }
    $#$acc = $lp - 1;
    bn_trim($acc);
    $$acc_neg_ref = 0;
}

my $n = (@ARGV && defined($ARGV[0]) && $ARGV[0] =~ /\S/) ? int($ARGV[0]) : 30;
my @acc = ();
my $acc_neg = 0;
my @den = (1);
my @num = (1);
my (@tmp, @qd, @rem, @aux);
my $k = 0;
my $emitted = 0;
my $line = '';

while ($emitted < $n) {
    $k++;
    my $k2 = 2 * $k + 1;

    bn_mul_small_into(\@aux, \@num, 2);
    bn_signed_add_pos(\$acc_neg, \@acc, \@aux);
    bn_mul_small(\@acc, $k2);
    $acc_neg = 0 if !@acc;
    bn_mul_small(\@den, $k2);
    bn_mul_small(\@num, $k);

    if (!$acc_neg && bn_cmp(\@acc, \@num) >= 0) {
        bn_mul_small_into(\@tmp, \@num, 3);
        bn_add_mag(\@tmp, \@acc);

        my $lt = @tmp;
        my $ld = @den;
        my $q = 0;
        if ($lt == $ld) {
            if ($ld == 1) {
                $q = $tmp[0] / $den[0];
            } else {
                $q = (($tmp[$lt - 1] << $LIMB_BITS) | $tmp[$lt - 2]) / (($den[$ld - 1] << $LIMB_BITS) | $den[$ld - 2]);
            }
        } elsif ($lt > $ld) {
            $q = (($tmp[$lt - 1] << $LIMB_BITS) | $tmp[$lt - 2]) / $den[$ld - 1];
        }

        bn_mul_small_into(\@qd, \@den, $q);
        while (bn_cmp(\@tmp, \@qd) < 0) {
            $q--;
            bn_sub_mag(\@qd, \@den);
        }
        @rem = @tmp;
        bn_sub_mag(\@rem, \@qd);
        while (bn_cmp(\@rem, \@den) >= 0) {
            $q++;
            bn_sub_mag(\@rem, \@den);
        }

        @aux = @rem;
        bn_add_mag(\@aux, \@num);
        if (bn_cmp(\@aux, \@den) < 0) {
            $emitted++;
            $line .= $q;
            if (length($line) == 10) {
                print "$line\t:$emitted\n";
                $line = '';
            }
            if ($q > 0) {
                bn_mul_small_into(\@qd, \@den, $q);
                my $c = bn_cmp(\@acc, \@qd);
                if ($c >= 0) {
                    bn_sub_mag(\@acc, \@qd);
                    $acc_neg = 0;
                } else {
                    @aux = @qd;
                    bn_sub_mag(\@aux, \@acc);
                    @acc = @aux;
                    $acc_neg = @acc ? 1 : 0;
                }
            }
            bn_mul_small(\@acc, 10);
            $acc_neg = 0 if !@acc;
            bn_mul_small(\@num, 10);
        }
    }
}

if (length($line) > 0) {
    printf "%-10s\t:%d\n", $line, $emitted;
}
