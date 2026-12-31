use strict;
use warnings;

binmode STDIN;
binmode STDOUT;

sub flush_record {
    my ($header, $seq_ref) = @_;
    return if !defined($header) && $$seq_ref eq '';
    print $header if defined $header;
    my $seq = $$seq_ref;
    $seq =~ tr/\r\n//d;
    if ($seq ne '') {
        $seq =~ tr/ABCDGHKMNRSTUVWYabcdghkmnrstuvwy/TVGHCDMKNYSAABWRTVGHCDMKNYSAABWR/;
        $seq = reverse $seq;
        my $len = length($seq);
        for (my $i = 0; $i < $len; $i += 60) {
            print substr($seq, $i, 60), "\n";
        }
    }
}

my $header = undef;
my $seq = '';

while (my $line = <STDIN>) {
    if (substr($line, 0, 1) eq '>') {
        flush_record($header, \$seq);
        $header = $line;
        $seq = '';
    } else {
        $seq .= $line;
    }
}
flush_record($header, \$seq);
