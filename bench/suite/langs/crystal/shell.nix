{ pkgs, isX86 ? true }:
with pkgs; [ crystal pkg-config boehmgc libevent pcre2 gmp libyaml openssl zlib ]
