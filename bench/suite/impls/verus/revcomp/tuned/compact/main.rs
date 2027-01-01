#![forbid(unsafe_code)]
#[allow(unused_imports)]
use vstd::prelude::*;
use std::io::{self,BufWriter,Read,Write};
fn fl<W:Write>(o:&mut W,t:&[u8;256],h:Option<&[u8]>,s:&mut Vec<u8>){if h.is_none()&&s.is_empty(){return;}if let Some(x)=h{o.write_all(x).unwrap();}s.reverse();for b in s.iter_mut(){*b=t[*b as usize];}for c in s.chunks(60){o.write_all(c).unwrap();o.write_all(b"\n").unwrap();}s.clear();}
fn main(){let mut t=[0u8;256];for i in 0..256{t[i]=i as u8;}for(&a,&b)in b"ABCDGHKMNRSTUVWYabcdghkmnrstuvwy".iter().zip(b"TVGHCDMKNYSAABWRTVGHCDMKNYSAABWR"){t[a as usize]=b;}let mut d=Vec::new();io::stdin().lock().read_to_end(&mut d).unwrap();let so=io::stdout();let mut o=BufWriter::new(so.lock());let(mut h,mut s,mut p)=(None,Vec::new(),0);while p<d.len(){let mut e=p;while e<d.len()&&d[e]!=10&&d[e]!=13{e+=1;}let q=if e<d.len(){e+1+usize::from(d[e]==13&&e+1<d.len()&&d[e+1]==10)}else{d.len()};if d[p]==b'>'{fl(&mut o,&t,h,&mut s);h=Some(&d[p..q]);}else{s.extend_from_slice(&d[p..e]);}p=q;}fl(&mut o,&t,h,&mut s);}
