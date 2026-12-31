use strict;
use warnings;
no warnings 'portable';

sub generate_json {
    my ($n) = @_;
    my @parts = ('{"items":[');
    for (my $i = 0; $i < $n; $i++) {
        push @parts, ',' if $i > 0;
        my $active = ($i % 2 == 0) ? 'true' : 'false';
        my $opt = ($i % 5 == 0) ? 'null' : (($i * 17 + 3) % 1000);
        my $score = ($i * 37 + 11) % 10000;
        my $t0 = $i % 7;
        my $t1 = ($i + 1) % 7;
        my $t2 = ($i + 2) % 7;
        push @parts, "{\"id\":$i,\"active\":$active,\"name\":\"item_$i\",\"tags\":[$t0,$t1,$t2],\"meta\":{\"score\":$score,\"opt\":$opt}}";
    }
    push @parts, "],\"count\":$n}";
    return join('', @parts);
}

my $SRC = '';
my $POS = 0;
my $LEN = 0;

sub skip_ws {
    while ($POS < $LEN) {
        my $c = substr($SRC, $POS, 1);
        last unless $c eq ' ' || $c eq "\n" || $c eq "\r" || $c eq "\t";
        $POS++;
    }
}

sub parse_string {
    $POS++; # skip '"'
    my $start = $POS;
    my $end = index($SRC, '"', $start);
    die "unterminated string" if $end < 0;
    my $s = substr($SRC, $start, $end - $start);
    $POS = $end + 1;
    return $s;
}

sub parse_value {
    skip_ws();
    my $c = substr($SRC, $POS, 1);
    if ($c eq '{') {
        $POS++;
        my @pairs;
        skip_ws();
        if (substr($SRC, $POS, 1) eq '}') {
            $POS++;
            return [5, \@pairs];
        }
        while (1) {
            skip_ws();
            my $k = parse_string();
            skip_ws();
            die "expected :" unless substr($SRC, $POS, 1) eq ':';
            $POS++;
            my $v = parse_value();
            push @pairs, [$k, $v];
            skip_ws();
            my $sep = substr($SRC, $POS, 1);
            if ($sep eq ',') {
                $POS++;
            } elsif ($sep eq '}') {
                $POS++;
                return [5, \@pairs];
            } else {
                die "expected , or }";
            }
        }
    } elsif ($c eq '[') {
        $POS++;
        my @elems;
        skip_ws();
        if (substr($SRC, $POS, 1) eq ']') {
            $POS++;
            return [4, \@elems];
        }
        while (1) {
            push @elems, parse_value();
            skip_ws();
            my $sep = substr($SRC, $POS, 1);
            if ($sep eq ',') {
                $POS++;
            } elsif ($sep eq ']') {
                $POS++;
                return [4, \@elems];
            } else {
                die "expected , or ]";
            }
        }
    } elsif ($c eq '"') {
        return [3, parse_string()];
    } elsif ($c eq 't') {
        $POS += 4;
        return [1, 1];
    } elsif ($c eq 'f') {
        $POS += 5;
        return [1, 0];
    } elsif ($c eq 'n') {
        $POS += 4;
        return [0];
    } else {
        my $start = $POS;
        $POS++ if $c eq '-';
        while ($POS < $LEN) {
            my $d = ord(substr($SRC, $POS, 1));
            last unless $d >= 48 && $d <= 57;
            $POS++;
        }
        return [2, int(substr($SRC, $start, $POS - $start))];
    }
}

sub walk_ast {
    use integer;
    my ($node) = @_;
    my $tag = $node->[0];
    return (1, 0) if $tag == 0 || $tag == 1 || $tag == 3;
    return (1, $node->[1]) if $tag == 2;
    if ($tag == 4) {
        my ($cnt, $total) = (1, 0);
        for my $item (@{$node->[1]}) {
            my ($c, $s) = walk_ast($item);
            $cnt += $c;
            $total += $s;
        }
        return ($cnt, $total);
    }
    my ($cnt, $total) = (1, 0);
    for my $pair (@{$node->[1]}) {
        my ($c, $s) = walk_ast($pair->[1]);
        $cnt += $c;
        $total += $s;
    }
    return ($cnt, $total);
}

sub serialize_ast {
    my ($node, $out) = @_;
    my $tag = $node->[0];
    if ($tag == 0) {
        push @$out, 'null';
    } elsif ($tag == 1) {
        push @$out, ($node->[1] ? 'true' : 'false');
    } elsif ($tag == 2) {
        push @$out, $node->[1];
    } elsif ($tag == 3) {
        push @$out, '"' . $node->[1] . '"';
    } elsif ($tag == 4) {
        push @$out, '[';
        my $arr = $node->[1];
        for (my $i = 0; $i < @$arr; $i++) {
            push @$out, ',' if $i > 0;
            serialize_ast($arr->[$i], $out);
        }
        push @$out, ']';
    } else {
        push @$out, '{';
        my $pairs = $node->[1];
        for (my $i = 0; $i < @$pairs; $i++) {
            push @$out, ',' if $i > 0;
            push @$out, '"' . $pairs->[$i][0] . '":';
            serialize_ast($pairs->[$i][1], $out);
        }
        push @$out, '}';
    }
}

sub fnv1a_64 {
    use integer;
    my ($data) = @_;
    my $h = 0xcbf29ce484222325;
    my $prime = 1099511628211;
    my $len = length($data);
    for (my $i = 0; $i < $len; $i++) {
        $h = ($h ^ ord(substr($data, $i, 1))) * $prime;
    }
    return $h;
}

my $n = (@ARGV && defined($ARGV[0]) && $ARGV[0] =~ /\S/) ? int($ARGV[0]) : 50;
my $raw = generate_json($n);
$SRC = $raw;
$POS = 0;
$LEN = length($raw);
my $ast = parse_value();
my ($node_count, $int_sum) = walk_ast($ast);
my @ser_parts;
serialize_ast($ast, \@ser_parts);
my $reserialized = join('', @ser_parts);
die "roundtrip mismatch" if $reserialized ne $raw;
my $h = fnv1a_64($reserialized);
printf "%d %d %d %016x\n", length($reserialized), $node_count, $int_sum, $h;
