#![forbid(unsafe_code)]

use std::cmp::Ordering;
use std::io::{self, BufWriter, Write};
use vstd::prelude::*;

verus! {

fn digit_ascii(d: u32) -> (ch: u8)
    requires d < 10,
    ensures ch >= b'0' && ch <= b'9',
{
    b'0' + (d as u8)
}

} // verus!

struct BigUint {
    limbs: Vec<u32>,
}

impl BigUint {
    fn zero() -> Self {
        Self { limbs: Vec::new() }
    }

    fn from_u32(v: u32) -> Self {
        if v == 0 {
            Self::zero()
        } else {
            Self { limbs: vec![v] }
        }
    }

    #[inline]
    fn is_zero(&self) -> bool {
        self.limbs.is_empty()
    }

    #[inline]
    fn trim(&mut self) {
        while self.limbs.last() == Some(&0) {
            self.limbs.pop();
        }
    }

    fn cmp_u(&self, other: &Self) -> Ordering {
        match self.limbs.len().cmp(&other.limbs.len()) {
            Ordering::Equal => {
                for (&a, &b) in self.limbs.iter().rev().zip(other.limbs.iter().rev()) {
                    match a.cmp(&b) {
                        Ordering::Equal => continue,
                        ord => return ord,
                    }
                }
                Ordering::Equal
            }
            ord => ord,
        }
    }

    fn mul_u32(&mut self, m: u32) {
        if m == 0 {
            self.limbs.clear();
            return;
        }
        if m == 1 || self.is_zero() {
            return;
        }
        let m64 = m as u64;
        let mut carry: u64 = 0;
        for limb in &mut self.limbs {
            let prod = (*limb as u64) * m64 + carry;
            *limb = prod as u32;
            carry = prod >> 32;
        }
        if carry != 0 {
            self.limbs.push(carry as u32);
        }
    }

    fn mul_u32_into(&self, m: u32, dst: &mut Self) {
        dst.limbs.clear();
        if m == 0 || self.is_zero() {
            return;
        }
        let m64 = m as u64;
        let mut carry: u64 = 0;
        for &limb in &self.limbs {
            let prod = (limb as u64) * m64 + carry;
            dst.limbs.push(prod as u32);
            carry = prod >> 32;
        }
        if carry != 0 {
            dst.limbs.push(carry as u32);
        }
    }

    fn add_assign(&mut self, other: &Self) {
        let max_len = self.limbs.len().max(other.limbs.len());
        if self.limbs.len() < max_len {
            self.limbs.resize(max_len, 0);
        }
        let mut carry: u64 = 0;
        for i in 0..max_len {
            let bv = if i < other.limbs.len() {
                other.limbs[i] as u64
            } else {
                0
            };
            let sum = (self.limbs[i] as u64) + bv + carry;
            self.limbs[i] = sum as u32;
            carry = sum >> 32;
        }
        if carry != 0 {
            self.limbs.push(carry as u32);
        }
    }

    fn add_into(a: &Self, b: &Self, dst: &mut Self) {
        dst.limbs.clear();
        let max_len = a.limbs.len().max(b.limbs.len());
        let mut carry: u64 = 0;
        for i in 0..max_len {
            let av = if i < a.limbs.len() {
                a.limbs[i] as u64
            } else {
                0
            };
            let bv = if i < b.limbs.len() {
                b.limbs[i] as u64
            } else {
                0
            };
            let sum = av + bv + carry;
            dst.limbs.push(sum as u32);
            carry = sum >> 32;
        }
        if carry != 0 {
            dst.limbs.push(carry as u32);
        }
    }

    fn sub_assign(&mut self, other: &Self) {
        let mut borrow: u64 = 0;
        for i in 0..self.limbs.len() {
            let av = self.limbs[i] as u64;
            let bv = (if i < other.limbs.len() {
                other.limbs[i] as u64
            } else {
                0
            }) + borrow;
            if av >= bv {
                self.limbs[i] = (av - bv) as u32;
                borrow = 0;
            } else {
                self.limbs[i] = ((1u64 << 32) + av - bv) as u32;
                borrow = 1;
            }
        }
        self.trim();
    }

    fn sub_into(a: &Self, b: &Self, dst: &mut Self) {
        dst.limbs.clear();
        let mut borrow: u64 = 0;
        for i in 0..a.limbs.len() {
            let av = a.limbs[i] as u64;
            let bv = (if i < b.limbs.len() {
                b.limbs[i] as u64
            } else {
                0
            }) + borrow;
            if av >= bv {
                dst.limbs.push((av - bv) as u32);
                borrow = 0;
            } else {
                dst.limbs.push(((1u64 << 32) + av - bv) as u32);
                borrow = 1;
            }
        }
        dst.trim();
    }

    fn div_rem_small(a: &Self, b: &Self, prod: &mut Self, rem: &mut Self) -> u32 {
        if a.cmp_u(b) == Ordering::Less {
            rem.limbs.clear();
            rem.limbs.extend_from_slice(&a.limbs);
            return 0;
        }
        let n = b.limbs.len();
        let m = a.limbs.len();
        if n == 1 {
            let b_val = b.limbs[0] as u64;
            let a_val = if m == 1 {
                a.limbs[0] as u64
            } else {
                ((a.limbs[1] as u64) << 32) | (a.limbs[0] as u64)
            };
            let q = (a_val / b_val) as u32;
            let r = (a_val % b_val) as u32;
            rem.limbs.clear();
            if r != 0 {
                rem.limbs.push(r);
            }
            return q;
        }

        let b_top = ((b.limbs[n - 1] as u128) << 32) | (b.limbs[n - 2] as u128);
        let a_top = if m == n {
            ((a.limbs[n - 1] as u128) << 32) | (a.limbs[n - 2] as u128)
        } else {
            ((a.limbs[n] as u128) << 64)
                | ((a.limbs[n - 1] as u128) << 32)
                | (a.limbs[n - 2] as u128)
        };
        let mut q = (a_top / b_top).min(u32::MAX as u128) as u32;

        b.mul_u32_into(q, prod);
        while prod.cmp_u(a) == Ordering::Greater {
            q -= 1;
            prod.sub_assign(b);
        }
        BigUint::sub_into(a, prod, rem);
        while rem.cmp_u(b) != Ordering::Less {
            q += 1;
            rem.sub_assign(b);
        }
        q
    }
}

struct SignedBigInt {
    neg: bool,
    mag: BigUint,
}

impl SignedBigInt {
    fn zero() -> Self {
        Self {
            neg: false,
            mag: BigUint::zero(),
        }
    }

    fn add_uint(&mut self, rhs: &BigUint, scratch: &mut BigUint) {
        if !self.neg {
            self.mag.add_assign(rhs);
        } else {
            match self.mag.cmp_u(rhs) {
                Ordering::Greater => {
                    self.mag.sub_assign(rhs);
                }
                Ordering::Equal => {
                    self.mag.limbs.clear();
                    self.neg = false;
                }
                Ordering::Less => {
                    BigUint::sub_into(rhs, &self.mag, scratch);
                    std::mem::swap(&mut self.mag, scratch);
                    self.neg = false;
                }
            }
        }
    }

    fn set_diff(&mut self, a: &BigUint, b: &BigUint) {
        match a.cmp_u(b) {
            Ordering::Greater => {
                BigUint::sub_into(a, b, &mut self.mag);
                self.neg = false;
            }
            Ordering::Equal => {
                self.mag.limbs.clear();
                self.neg = false;
            }
            Ordering::Less => {
                BigUint::sub_into(b, a, &mut self.mag);
                self.neg = true;
            }
        }
    }

    fn mul_u32(&mut self, m: u32) {
        self.mag.mul_u32(m);
        if self.mag.is_zero() {
            self.neg = false;
        }
    }
}

fn main() {
    let n: usize = std::env::args()
        .nth(1)
        .filter(|s| !s.is_empty())
        .and_then(|s| s.parse::<usize>().ok())
        .unwrap_or(30);

    let mut acc = SignedBigInt::zero();
    let mut den = BigUint::from_u32(1);
    let mut num = BigUint::from_u32(1);

    let mut tmp = BigUint::zero();
    let mut three_num = BigUint::zero();
    let mut t3 = BigUint::zero();
    let mut prod = BigUint::zero();
    let mut rem = BigUint::zero();

    let stdout = io::stdout();
    let mut out = BufWriter::new(stdout.lock());

    let mut line = [b' '; 10];
    let mut line_len = 0usize;
    let mut k: u32 = 0;
    let mut emitted: usize = 0;

    while emitted < n {
        k += 1;
        let k2 = k * 2 + 1;

        num.mul_u32_into(2, &mut tmp);
        acc.add_uint(&tmp, &mut rem);
        acc.mul_u32(k2);
        den.mul_u32(k2);
        num.mul_u32(k);

        if acc.neg || acc.mag.cmp_u(&num) == Ordering::Less {
            continue;
        }

        num.mul_u32_into(3, &mut three_num);
        BigUint::add_into(&acc.mag, &three_num, &mut t3);
        let d3 = BigUint::div_rem_small(&t3, &den, &mut prod, &mut rem);

        BigUint::add_into(&rem, &num, &mut tmp);
        if tmp.cmp_u(&den) != Ordering::Less {
            continue;
        }

        line[line_len] = digit_ascii(d3);
        line_len += 1;
        emitted += 1;

        if line_len == 10 {
            out.write_all(&line).unwrap();
            writeln!(out, "\t:{}", emitted).unwrap();
            line_len = 0;
        }

        acc.set_diff(&rem, &three_num);
        acc.mul_u32(10);
        num.mul_u32(10);
    }

    if line_len > 0 {
        for slot in &mut line[line_len..10] {
            *slot = b' ';
        }
        out.write_all(&line).unwrap();
        writeln!(out, "\t:{}", emitted).unwrap();
    }
    out.flush().unwrap();
}
