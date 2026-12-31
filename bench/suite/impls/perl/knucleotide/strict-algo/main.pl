use strict;
use warnings;

binmode STDIN;
binmode STDOUT;

my @QUERIES = ('GGT', 'GGTA', 'GGTATT', 'GGTATTTTAATT', 'GGTATTTTAATTTATAGT');

sub extract_three {
    my ($data) = @_;
    my $pos = index($data, '>THREE');
    return '' if $pos < 0;
    my $nl = index($data, "\n", $pos);
    return '' if $nl < 0;
    my $start = $nl + 1;
    my $next = index($data, "\n>", $start);
    my $chunk = ($next < 0) ? substr($data, $start) : substr($data, $start, $next - $start);
    $chunk =~ tr/\r\n \t//d;
    return uc($chunk);
}

sub fmt_pct_half_up {
    my ($cnt, $total) = @_;
    my $val;
    {
        use integer;
        $val = (200000 * $cnt + $total) / (2 * $total);
    }
    return sprintf('%d.%03d', int($val / 1000), $val % 1000);
}

local $/;
my $data = <STDIN>;
$data = '' unless defined $data;

my $seq = extract_three($data);
my $n = length($seq);

my %c1 = (A => 0, C => 0, G => 0, T => 0);
$c1{A} = ($seq =~ tr/A//);
$c1{C} = ($seq =~ tr/C//);
$c1{G} = ($seq =~ tr/G//);
$c1{T} = ($seq =~ tr/T//);

my $denom1 = ($n > 0) ? $n : 1;
for my $k (sort { $c1{$b} <=> $c1{$a} || $a cmp $b } keys %c1) {
    print "$k ", fmt_pct_half_up($c1{$k}, $denom1), "\n";
}
print "\n";

my %c2;
for my $a ('A', 'C', 'G', 'T') {
    for my $b ('A', 'C', 'G', 'T') {
        $c2{$a . $b} = 0;
    }
}
my $lim = $n - 1;
for (my $i = 0; $i < $lim; $i++) {
    my $p = substr($seq, $i, 2);
    $c2{$p}++ if exists $c2{$p};
}
my $denom2 = ($n > 1) ? ($n - 1) : 1;
for my $k (sort { $c2{$b} <=> $c2{$a} || $a cmp $b } keys %c2) {
    print "$k ", fmt_pct_half_up($c2{$k}, $denom2), "\n";
}
print "\n";

for my $q (@QUERIES) {
    my $cnt = 0;
    my $pos = 0;
    while (1) {
        my $idx = index($seq, $q, $pos);
        last if $idx < 0;
        $cnt++;
        $pos = $idx + 1;
    }
    print "$cnt\t$q\n";
}
