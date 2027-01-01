#![forbid(unsafe_code)]
#[allow(unused_imports)]
use vstd::prelude::*;
use std::io::{self,BufWriter,Write};
fn main(){let n:usize=std::env::args().nth(1).and_then(|s|s.parse().ok()).unwrap_or(200);let k=2.0/(n as f64);let mut r=vec![0u8;(n+7)/8];let so=io::stdout();let mut o=BufWriter::new(so.lock());writeln!(o,"P4\n{n} {n}").unwrap();for y in 0..n{let ci=y as f64*k-1.0;let(mut b,mut c,mut j)=(0u8,0u32,0);for x in 0..n{let cr=x as f64*k-1.5;let(mut zr,mut zi,mut tr,mut ti)=(0.0,0.0,0.0,0.0);for _ in 0..50{zi=(zr+zr)*zi+ci;zr=tr-ti+cr;tr=zr*zr;ti=zi*zi;if tr+ti>4.0{break;}}b=(b<<1)|u8::from(tr+ti<=4.0);c+=1;if c==8{r[j]=b;j+=1;b=0;c=0;}}if c>0{r[j]=b<<(8-c);}o.write_all(&r).unwrap();}}
