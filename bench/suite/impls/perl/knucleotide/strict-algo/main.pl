use strict;
use warnings;

binmode STDIN;
binmode STDOUT;

my @QUERIES = ('GGT', 'GGTA', 'GGTATT', 'GGTATTTTAATT', 'GGTATTTTAATTTATAGT');

sub fmt_pct_half_up {
    my ($cnt, $total) = @_;
    my $val;
    {
        use integer;
        $val = (200000 * $cnt + $total) / (2 * $total);
    }
    return sprintf('%d.%03d', int($val / 1000), $val % 1000);
}

my %codes = (A => 0, C => 1, G => 2, T => 3);
my $seq = '';
my $collecting = 0;
LINES: while (my $line = <STDIN>) {
    for my $part (split /\r|\n/, $line) {
        if (substr($part, 0, 1) eq '>') {
            last LINES if $collecting;
            $collecting = substr($part, 0, 6) eq '>THREE';
        } elsif ($collecting) {
            $part =~ s/^\s+|\s+$//g;
            $seq .= uc($part);
        }
    }
}

my $n = length($seq);
my @single = (0) x 4;
my @pairs = (0) x 16;
my $prev = 4;
for (my $i = 0; $i < $n; $i++) {
    my $base = $codes{substr($seq, $i, 1)} // 4;
    vec($seq, $i, 8) = $base;
    if ($base < 4) {
        $single[$base]++;
        $pairs[4 * $prev + $base]++ if $prev < 4;
    }
    $prev = $base;
}

for my $counts (\@single, \@pairs) {
    my $pair = @$counts == 16;
    my $total = $n - ($pair ? 1 : 0);
    for my $i (sort { $counts->[$b] <=> $counts->[$a] || $a <=> $b } 0 .. $#$counts) {
        my $key = ($pair ? substr('ACGT', $i >> 2, 1) : '') . substr('ACGT', $i & 3, 1);
        print "$key ", fmt_pct_half_up($counts->[$i], $total > 0 ? $total : 1), "\n";
    }
    print "\n";
}

for my $q (@QUERIES) {
    my $k = length($q);
    my $mask = (1 << (2 * $k)) - 1;
    my %counts;
    my ($key, $valid) = (0, 0);
    for (my $i = 0; $i < $n; $i++) {
        my $base = vec($seq, $i, 8);
        if ($base >= 4) {
            $valid = 0;
            next;
        }
        $key = (($key << 2) | $base) & $mask;
        $counts{$key}++ if ++$valid >= $k;
    }
    my $target = 0;
    $target = ($target << 2) | $codes{$_} for split //, $q;
    print (($counts{$target} // 0), "\t$q\n");
}
