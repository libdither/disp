use strict;
use warnings;

local $/;
my $data = <STDIN> // '';
for (split /((?:^|(?<=[\r\n]))>[^\r\n]*\r?\n?)/, $data) {
    if (/^>/) {
        print;
        next;
    }
    tr/\r\n//d;
    tr/ABCDGHKMNRSTUVWYabcdghkmnrstuvwy/TVGHCDMKNYSAABWRTVGHCDMKNYSAABWR/;
    $_ = reverse $_;
    s/(.{1,60})/$1\n/g;
    print;
}
