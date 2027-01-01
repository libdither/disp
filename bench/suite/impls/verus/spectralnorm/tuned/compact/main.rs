#![forbid(unsafe_code)]
#[allow(unused_imports)]
use vstd::prelude::*;
fn a(i:usize,j:usize)->f64{1.0/(((i+j)*(i+j+1)/2+i+1) as f64)}
fn mv(u:&[f64],v:&mut[f64],t:bool){for(i,y)in v.iter_mut().enumerate(){*y=u.iter().enumerate().map(|(j,&x)|if t{a(j,i)}else{a(i,j)}*x).sum();}}
fn main(){let n:usize=std::env::args().nth(1).and_then(|s|s.parse().ok()).unwrap_or(100);let(mut u,mut v,mut w)=(vec![1.0;n],vec![0.0;n],vec![0.0;n]);for _ in 0..10{mv(&u,&mut w,false);mv(&w,&mut v,true);mv(&v,&mut w,false);mv(&w,&mut u,true);}let(a,b)=u.iter().zip(&v).fold((0.0,0.0),|(s,t),(&x,&y)|(s+x*y,t+y*y));println!("{:.9}",(a/b).sqrt());}
