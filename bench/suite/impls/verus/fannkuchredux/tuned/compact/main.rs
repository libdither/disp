#![forbid(unsafe_code)]
#[allow(unused_imports)]
use vstd::prelude::*;
fn main(){let n:usize=std::env::args().nth(1).and_then(|s|s.parse().ok()).unwrap_or(7);if n<=1{println!("0\nPfannkuchen({n}) = 0");return;}let(mut p1,mut p,mut c):(_,_,_)=((0..n).collect::<Vec<_>>(),vec![0;n],vec![0;n]);let(mut mf,mut cs,mut pc,mut r)=(0i64,0i64,0u64,n);loop{while r>1{c[r-1]=r;r-=1;}p.copy_from_slice(&p1);let mut f=0i64;while p[0]!=0{let k=p[0];p[..=k].reverse();f+=1;}mf=mf.max(f);cs+=if pc&1==0{f}else{-f};pc+=1;loop{if r==n{println!("{cs}\nPfannkuchen({n}) = {mf}");return;}let t=p1[0];p1.copy_within(1..=r,0);p1[r]=t;c[r]-=1;if c[r]>0{break;}r+=1;}}}
