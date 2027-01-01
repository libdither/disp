#![forbid(unsafe_code)]
#[allow(unused_imports)]
use vstd::prelude::*;
enum T{L,N(Box<T>,Box<T>)}
fn mk(d:u32)->Box<T>{Box::new(if d==0{T::L}else{T::N(mk(d-1),mk(d-1))})}
fn ck(t:&T)->u64{match t{T::L=>1,T::N(l,r)=>1+ck(l)+ck(r)}}
fn main(){let n:u32=std::env::args().nth(1).and_then(|s|s.parse().ok()).unwrap_or(10);let m=n.max(6);let s=m+1;println!("stretch tree of depth {s}\t check: {}",ck(&mk(s)));let ll=mk(m);let mut d=4;while d<=m{let it=1u64<<(m-d+4);let c:u64=(0..it).map(|_|ck(&mk(d))).sum();println!("{it}\t trees of depth {d}\t check: {c}");d+=2;}println!("long lived tree of depth {m}\t check: {}",ck(&ll));}
