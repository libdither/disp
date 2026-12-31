pub fn sumSq(n: u64) u128 {
    var acc: u128 = 0;
    var i: u128 = 1;
    while (i <= n) : (i += 1) acc += i * i;
    return acc;
}
