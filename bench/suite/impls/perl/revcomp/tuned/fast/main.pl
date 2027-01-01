use strict;
use warnings;

sub emit {
    my ($seq) = @_;
    $seq =~ tr/\r\n//d;
    $seq =~ tr/ABCDGHKMNRSTUVWYabcdghkmnrstuvwy/TVGHCDMKNYSAABWRTVGHCDMKNYSAABWR/;
    $seq = reverse $seq;
    my $out = '';
    my $length = length $seq;
    for (my $i = 0; $i < $length; $i += 60) {
        $out .= substr($seq, $i, 60) . "\n";
    }
    print $out;
}

local $/;
my $data = <STDIN> // '';
my $start = 0;
while ($data =~ />/g) {
    my $at = pos($data)-1;
    next if $at && substr($data, $at-1, 1) !~ /[\r\n]/;
    emit(substr($data, $start, $at-$start));
    $data =~ /\G[^\r\n]*\r?\n?/gc;
    $start = pos $data;
    print substr($data, $at, $start-$at);
}
emit(substr($data, $start));
