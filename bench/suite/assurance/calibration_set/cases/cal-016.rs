use std::env;
fn main() {
    let n: i32 = env::args().nth(1).unwrap_or_else(|| "0".into()).parse().unwrap();
    let mut s: i64 = 0;
    for i in 1..=n {
        s += (i * i) as i64;
    }
    println!("{}", s);
}
