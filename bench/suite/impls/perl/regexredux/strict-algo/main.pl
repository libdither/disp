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

local $/;
my $data = <STDIN>;
$data = '' unless defined $data;

my $ilen = length($data);
my $seq = $data;
$seq =~ s/>[^\n]*\n|\n//g;
my $clen = length($seq);

for my $pat (@VARIANTS) {
    my $cnt = 0;
    $cnt++ while $seq =~ /$pat/gi;
    print "$pat $cnt\n";
}

my $subbed = $seq;
$subbed =~ s/tHa[Nt]/<4>/g;
$subbed =~ s/aND|caN|Ha[DS]|WaS/<3>/g;
$subbed =~ s/a[NSt]|BY/<2>/g;
$subbed =~ s/<[^>]*>/|/g;
$subbed =~ s/\|[^|][^|]*\|/-/g;

print "\n$ilen\n$clen\n", length($subbed), "\n";
