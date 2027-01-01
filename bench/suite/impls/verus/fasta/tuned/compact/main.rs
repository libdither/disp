#![forbid(unsafe_code)]
#[allow(unused_imports)]
use vstd::prelude::*;
use std::io::{self,BufWriter,Write};
const ALU:&[u8]=b"GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGGTCAGGAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCGGGCGTGGTGGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGGAGGCGGAGGTTGCAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTCTCAAAAA";
fn rnd<W:Write>(o:&mut W,h:&[u8],cs:&[u8],ts:&[u32],mut n:usize,s:&mut u32){o.write_all(h).unwrap();let mut b=[0u8;61];while n>0{let m=n.min(60);for x in &mut b[..m]{*s=(*s*3877+29573)%139968;let i=ts.iter().position(|&t|*s<t).unwrap_or(cs.len()-1);*x=cs[i];}b[m]=10;o.write_all(&b[..=m]).unwrap();n-=m;}}
fn main(){let n:usize=std::env::args().nth(1).and_then(|s|s.parse().ok()).unwrap_or(1000);let so=io::stdout();let mut o=BufWriter::new(so.lock());o.write_all(b">ONE Homo sapiens alu\n").unwrap();let mut e=ALU.to_vec();e.extend_from_slice(&ALU[..60]);let(mut p,mut r)=(0,2*n);while r>0{let m=r.min(60);o.write_all(&e[p..p+m]).unwrap();o.write_all(b"\n").unwrap();p=(p+m)%ALU.len();r-=m;}let mut s=42u32;rnd(&mut o,b">TWO IUB ambiguity codes\n",b"acgtBDHKMNRSVWY",&[37792,54588,71384,109176,111975,114774,117574,120373,123172,125972,128771,131570,134370,137169,139968],3*n,&mut s);rnd(&mut o,b">THREE Homo sapiens frequency\n",b"acgt",&[42404,70117,97767,139968],5*n,&mut s);}
