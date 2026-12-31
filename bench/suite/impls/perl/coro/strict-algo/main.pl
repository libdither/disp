use strict;
use warnings;

my $n = (@ARGV && defined($ARGV[0]) && $ARGV[0] =~ /\S/) ? int($ARGV[0]) : 100;
exit 0 if $n <= 0;

my $head = undef;
my $tail = undef;
my $found = 0;
my $cand = 2;
my @out;

while ($found < $n) {
    my $cur = $head;
    my $passed = 1;
    while (defined $cur) {
        if ($cand % $cur->[0] == 0) {
            $passed = 0;
            last;
        }
        $cur = $cur->[1];
    }
    if ($passed) {
        push @out, $cand;
        my $node = [$cand, undef];
        if (defined $tail) {
            $tail->[1] = $node;
        } else {
            $head = $node;
        }
        $tail = $node;
        $found++;
    }
    $cand++;
}

print join("\n", @out), "\n";
