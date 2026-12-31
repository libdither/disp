use std::io::{self, Read};
fn main() {
    let mut s = String::new();
    io::stdin().read_to_string(&mut s).unwrap();
    let v: Vec<i64> = s.split_whitespace().map(|t| t.parse().unwrap()).collect();
    if v.is_empty() { println!("0"); return; }
    let mut acc = v[0];
    unsafe {
        for i in 0..v.len() {
            acc += *v.get_unchecked(i + 1);
        }
    }
    println!("{}", acc);
}
