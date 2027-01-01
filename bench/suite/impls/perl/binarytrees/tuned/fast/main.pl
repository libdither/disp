use strict;
use warnings;

use integer;

# Store the first child of each sibling pair, or zero at leaves.
sub tree {
    my $leaves = 1 << $_[0];
    my @nodes = (0) x (2*$leaves);
    $nodes[$_] = 2*$_ for 1 .. $leaves-1;
    return \@nodes;
}

sub check {
    my ($nodes, $root) = @_;
    my $left = $nodes->[$root // 1];
    return 1 unless $left;
    my ($a, $b) = @$nodes[$left, $left+1];
    return 1 + ($a ? 1 + check($nodes, $a) + check($nodes, $a+1) : 1)
             + ($b ? 1 + check($nodes, $b) + check($nodes, $b+1) : 1);
}

my $n = $ARGV[0] // 10;
$n = 6 if $n < 6;
my $stretch = $n+1;
print "stretch tree of depth $stretch\t check: ", check(tree($stretch)), "\n";
my $long = tree($n);
for (my $d = 4; $d <= $n; $d += 2) {
    my $count = 1 << ($n-$d+4);
    my $sum = 0;
    $sum += check(tree($d)) for 1 .. $count;
    print "$count\t trees of depth $d\t check: $sum\n";
}
print "long lived tree of depth $n\t check: ", check($long), "\n";
