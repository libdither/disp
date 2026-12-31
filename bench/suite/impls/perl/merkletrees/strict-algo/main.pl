use strict;
use warnings;
no warnings 'portable';

my $LEAF_SALT = 0x9e3779b97f4a7c15;
my $NODE_SALT = 0xd1b54a32d192ed03;
my $M1 = 0xbf58476d1ce4e5b9;
my $M2 = 0x94d049bb133111eb;

sub mix64 {
    use integer;
    my ($x) = @_;
    $x = ($x ^ (($x >> 30) & 0x00000003ffffffff)) * $M1;
    $x = ($x ^ (($x >> 27) & 0x0000001fffffffff)) * $M2;
    return $x ^ (($x >> 31) & 0x00000001ffffffff);
}

sub node_hash {
    use integer;
    my ($lh, $rh) = @_;
    my $rot = ($rh << 17) | (($rh >> 47) & 0x0001ffff);
    return mix64($lh ^ $rot ^ $NODE_SALT);
}

sub build_tree {
    use integer;
    my ($depth, $idx) = @_;
    if ($depth == 0) {
        return [mix64($idx ^ $LEAF_SALT), undef, undef];
    }
    my $left = build_tree($depth - 1, $idx << 1);
    my $right = build_tree($depth - 1, ($idx << 1) | 1);
    return [node_hash($left->[0], $right->[0]), $left, $right];
}

sub verify_tree {
    use integer;
    my ($node) = @_;
    my ($h, $left, $right) = @$node;
    return 1 if !defined($left) || !defined($right);
    my $lc = verify_tree($left);
    my $rc = verify_tree($right);
    return 0 if $lc == 0 || $rc == 0 || $h != node_hash($left->[0], $right->[0]);
    return 1 + $lc + $rc;
}

my $depth = (@ARGV && defined($ARGV[0]) && $ARGV[0] =~ /\S/) ? int($ARGV[0]) : 10;
my $root = build_tree($depth, 0);
my $verified = verify_tree($root);
printf "%016x %d\n", $root->[0], $verified;
