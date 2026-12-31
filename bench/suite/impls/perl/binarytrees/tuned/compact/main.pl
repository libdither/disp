use strict;
use warnings;

sub tree {
    my ($d) = @_;
    return $d ? [tree($d-1), tree($d-1)] : [];
}

sub check {
    my ($t) = @_;
    return @$t ? 1 + check($t->[0]) + check($t->[1]) : 1;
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
