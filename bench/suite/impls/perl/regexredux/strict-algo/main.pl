use strict;
use warnings;

binmode STDIN;
binmode STDOUT;

my @VARIANTS = (
    'agggtaaa|tttaccct',
    '[cgt]gggtaaa|tttaccc[acg]',
    'a[act]ggtaaa|tttacc[agt]t',
    'ag[act]gtaaa|tttac[agt]ct',
    'agg[act]taaa|ttta[agt]cct',
    'aggg[acg]aaa|ttt[cgt]ccct',
    'agggt[cgt]aa|tt[acg]accct',
    'agggta[cgt]a|t[acg]taccct',
    'agggtaa[cgt]|[acg]ttaccct',
);

sub count_variants {
    my ($seq) = @_;
    my %code = (a => 0, c => 1, g => 2, t => 3);
    my %lookup;
    for my $word ('agggtaaa', 'tttaccct') {
        my $key = 0;
        for my $i (0 .. 7) {
            $key = ($key << 2) | $code{substr($word, $i, 1)};
        }
        $lookup{$key} = 0;
        for my $i (0 .. 7) {
            for my $change (1 .. 3) {
                my $variant = $key ^ ($change << (2 * (7 - $i)));
                $lookup{$variant} = $word eq 'agggtaaa' ? $i + 1 : 8 - $i;
            }
        }
    }

    my @counts = (0) x 9;
    my @available = (0) x 9;
    my ($key, $valid) = (0, 0);
    for (my $i = 0; $i < length($seq); $i++) {
        my $base = $code{lc substr($seq, $i, 1)};
        if (!defined $base) {
            $valid = 0;
            next;
        }
        $key = (($key << 2) | $base) & 0xffff;
        my $id = $lookup{$key};
        if (++$valid >= 8 && defined $id && $i - 7 >= $available[$id]) {
            $counts[$id]++;
            $available[$id] = $i + 1;
        }
    }
    print "$VARIANTS[$_] $counts[$_]\n" for 0 .. $#VARIANTS;
}

sub substitute {
    my ($src, $dst, $replacement, @patterns) = @_;
    my $width = length($patterns[0]);
    my %matches = map { $_ => 1 } @patterns;
    $$dst = '';
    my $i = 0;
    while ($i < length($src)) {
        if ($matches{substr($src, $i, $width)}) {
            $$dst .= $replacement;
            $i += $width;
        } else {
            $$dst .= substr($src, $i++, 1);
        }
    }
}

sub collapse {
    my ($src, $dst, $open, $close, $replacement, $min) = @_;
    $$dst = '';
    my $i = 0;
    while ($i < length($src)) {
        if (substr($src, $i, 1) eq $open) {
            my $end = index($src, $close, $i + 1);
            if ($end < 0) {
                $$dst .= substr($src, $i);
                last;
            }
            if ($end - $i - 1 >= $min) {
                $$dst .= $replacement;
                $i = $end + 1;
                next;
            }
        }
        $$dst .= substr($src, $i++, 1);
    }
}

my ($ilen, $seq, $tmp) = (0, '', '');
while (defined(my $line = <STDIN>)) {
    $ilen += length($line);
    if (substr($line, -1) eq "\n") {
        chop $line;
        my $header = index($line, '>');
        $line = substr($line, 0, $header) if $header >= 0;
    }
    $seq .= $line;
}
my $clen = length($seq);
count_variants($seq);
substitute($seq, \$tmp, '<4>', qw(tHaN tHat));
substitute($tmp, \$seq, '<3>', qw(aND caN HaD HaS WaS));
substitute($seq, \$tmp, '<2>', qw(aN aS at BY));
collapse($tmp, \$seq, '<', '>', '|', 0);
collapse($seq, \$tmp, '|', '|', '-', 1);
print "\n$ilen\n$clen\n", length($tmp), "\n";
