use strict;
use warnings;

sub make_tree {
    my ($depth) = @_;
    return [undef, undef] if $depth <= 0;
    my $d1 = $depth - 1;
    return [make_tree($d1), make_tree($d1)];
}

sub check_tree {
    my ($node) = @_;
    return 1 if !defined $node->[0];
    return 1 + check_tree($node->[0]) + check_tree($node->[1]);
}

my $n = (@ARGV && defined($ARGV[0]) && $ARGV[0] =~ /\S/) ? int($ARGV[0]) : 10;
my $min_depth = 4;
my $max_depth = ($min_depth + 2 > $n) ? ($min_depth + 2) : $n;
my $stretch_depth = $max_depth + 1;

print "stretch tree of depth $stretch_depth\t check: ", check_tree(make_tree($stretch_depth)), "\n";
my $long_lived = make_tree($max_depth);

for (my $depth = $min_depth; $depth <= $max_depth; $depth += 2) {
    my $iters = 1 << ($max_depth - $depth + $min_depth);
    my $chk = 0;
    for (my $i = 0; $i < $iters; $i++) {
        $chk += check_tree(make_tree($depth));
    }
    print "$iters\t trees of depth $depth\t check: $chk\n";
}

print "long lived tree of depth $max_depth\t check: ", check_tree($long_lived), "\n";
