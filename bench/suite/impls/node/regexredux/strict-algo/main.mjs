const VARIANTS = [
  "agggtaaa|tttaccct",
  "[cgt]gggtaaa|tttaccc[acg]",
  "a[act]ggtaaa|tttacc[agt]t",
  "ag[act]gtaaa|tttac[agt]ct",
  "agg[act]taaa|ttta[agt]cct",
  "aggg[acg]aaa|ttt[cgt]ccct",
  "agggt[cgt]aa|tt[acg]accct",
  "agggta[cgt]a|t[acg]taccct",
  "agggtaa[cgt]|[acg]ttaccct",
];

const BASE_ID = new Uint8Array(256);
BASE_ID[65] = 1;
BASE_ID[97] = 1;
BASE_ID[67] = 2;
BASE_ID[99] = 2;
BASE_ID[71] = 3;
BASE_ID[103] = 3;
BASE_ID[84] = 4;
BASE_ID[116] = 4;

function pack3(arr) {
  let acc = 0;
  for (let i = 0; i < arr.length; i++) {
    acc = (acc << 3) | arr[i];
  }
  return acc;
}

const WIN_MASK = (1 << 24) - 1;
const LO12_MASK = (1 << 12) - 1;
const FWD_STEM = pack3([1, 3, 3, 3, 4, 1, 1, 1]);
const REV_STEM = pack3([4, 4, 4, 1, 2, 2, 2, 4]);

const M_P0 = WIN_MASK & ~(7 << 21);
const M_P1 = WIN_MASK & ~(7 << 18);
const M_P2 = WIN_MASK & ~(7 << 15);
const M_P3 = WIN_MASK & ~(7 << 12);
const M_P4 = WIN_MASK & ~(7 << 9);
const M_P5 = WIN_MASK & ~(7 << 6);
const M_P6 = WIN_MASK & ~(7 << 3);
const M_P7 = WIN_MASK & ~7;

function recordMatch(counts, nextAllowed, variant, endIdx) {
  if (endIdx - 7 >= nextAllowed[variant]) {
    counts[variant]++;
    nextAllowed[variant] = endIdx + 1;
  }
}

function countVariants(seq, len) {
  const counts = new Int32Array(9);
  const nextAllowed = new Int32Array(9);
  let win = 0;
  let ok = 0;

  for (let i = 0; i < len; i++) {
    const bid = BASE_ID[seq[i]];
    if (bid === 0) {
      win = 0;
      ok = 0;
      continue;
    }
    win = ((win << 3) | bid) & WIN_MASK;
    ok++;
    if (ok < 8) continue;

    const df = win ^ FWD_STEM;
    if ((df & LO12_MASK) === 0 || (df >>> 12) === 0) {
      if (df === 0) recordMatch(counts, nextAllowed, 0, i);
      else if ((df & M_P0) === 0) recordMatch(counts, nextAllowed, 1, i);
      else if ((df & M_P1) === 0) recordMatch(counts, nextAllowed, 2, i);
      else if ((df & M_P2) === 0) recordMatch(counts, nextAllowed, 3, i);
      else if ((df & M_P3) === 0) recordMatch(counts, nextAllowed, 4, i);
      else if ((df & M_P4) === 0) recordMatch(counts, nextAllowed, 5, i);
      else if ((df & M_P5) === 0) recordMatch(counts, nextAllowed, 6, i);
      else if ((df & M_P6) === 0) recordMatch(counts, nextAllowed, 7, i);
      else if ((df & M_P7) === 0) recordMatch(counts, nextAllowed, 8, i);
    }

    const dr = win ^ REV_STEM;
    if ((dr & LO12_MASK) === 0 || (dr >>> 12) === 0) {
      if (dr === 0) recordMatch(counts, nextAllowed, 0, i);
      else if ((dr & M_P7) === 0) recordMatch(counts, nextAllowed, 1, i);
      else if ((dr & M_P6) === 0) recordMatch(counts, nextAllowed, 2, i);
      else if ((dr & M_P5) === 0) recordMatch(counts, nextAllowed, 3, i);
      else if ((dr & M_P4) === 0) recordMatch(counts, nextAllowed, 4, i);
      else if ((dr & M_P3) === 0) recordMatch(counts, nextAllowed, 5, i);
      else if ((dr & M_P2) === 0) recordMatch(counts, nextAllowed, 6, i);
      else if ((dr & M_P1) === 0) recordMatch(counts, nextAllowed, 7, i);
      else if ((dr & M_P0) === 0) recordMatch(counts, nextAllowed, 8, i);
    }
  }
  return counts;
}

function sub1(src, len, dst) {
  // tHa[Nt] -> <4>
  let i = 0;
  let o = 0;
  while (i < len) {
    const c0 = src[i];
    if (
      c0 === 116 &&
      i + 3 < len &&
      src[i + 1] === 72 &&
      src[i + 2] === 97 &&
      (src[i + 3] === 78 || src[i + 3] === 116)
    ) {
      dst[o++] = 60;
      dst[o++] = 52;
      dst[o++] = 62;
      i += 4;
    } else {
      dst[o++] = c0;
      i++;
    }
  }
  return o;
}

function sub2(src, len, dst) {
  // aND|caN|Ha[DS]|WaS -> <3>
  let i = 0;
  let o = 0;
  while (i < len) {
    const c0 = src[i];
    if (
      i + 2 < len &&
      ((c0 === 97 && src[i + 1] === 78 && src[i + 2] === 68) ||
        (c0 === 99 && src[i + 1] === 97 && src[i + 2] === 78) ||
        (c0 === 72 && src[i + 1] === 97 && (src[i + 2] === 68 || src[i + 2] === 83)) ||
        (c0 === 87 && src[i + 1] === 97 && src[i + 2] === 83))
    ) {
      dst[o++] = 60;
      dst[o++] = 51;
      dst[o++] = 62;
      i += 3;
    } else {
      dst[o++] = c0;
      i++;
    }
  }
  return o;
}

function sub3(src, len, dst) {
  // a[NSt]|BY -> <2>
  let i = 0;
  let o = 0;
  while (i < len) {
    const c0 = src[i];
    if (
      i + 1 < len &&
      ((c0 === 97 && (src[i + 1] === 78 || src[i + 1] === 83 || src[i + 1] === 116)) ||
        (c0 === 66 && src[i + 1] === 89))
    ) {
      dst[o++] = 60;
      dst[o++] = 50;
      dst[o++] = 62;
      i += 2;
    } else {
      dst[o++] = c0;
      i++;
    }
  }
  return o;
}

function sub4(src, len, dst) {
  // <[^>]*> -> |
  let i = 0;
  let o = 0;
  while (i < len) {
    const c0 = src[i];
    if (c0 === 60) {
      let j = i + 1;
      while (j < len && src[j] !== 62) j++;
      if (j < len) {
        dst[o++] = 124;
        i = j + 1;
      } else {
        while (i < len) dst[o++] = src[i++];
        break;
      }
    } else {
      dst[o++] = c0;
      i++;
    }
  }
  return o;
}

function sub5(src, len, dst) {
  // \|[^|][^|]*\| -> -
  let i = 0;
  let o = 0;
  while (i < len) {
    const c0 = src[i];
    if (c0 === 124 && i + 1 < len && src[i + 1] !== 124) {
      let j = i + 2;
      while (j < len && src[j] !== 124) j++;
      if (j < len) {
        dst[o++] = 45;
        i = j + 1;
      } else {
        while (i < len) dst[o++] = src[i++];
        break;
      }
    } else {
      dst[o++] = c0;
      i++;
    }
  }
  return o;
}

function solve(input) {
  const ilen = input.length;
  const maxBuf = ilen + (ilen >>> 1) + 4;
  const bufA = new Uint8Array(maxBuf);
  const bufB = new Uint8Array(maxBuf);

  let clen = 0;
  let i = 0;
  while (i < ilen) {
    const b = input[i];
    if (b === 62) {
      const nl = input.indexOf(10, i + 1);
      if (nl === -1) {
        bufA[clen++] = b;
        i++;
      } else {
        i = nl + 1;
      }
    } else if (b === 10) {
      i++;
    } else {
      bufA[clen++] = b;
      i++;
    }
  }

  const counts = countVariants(bufA, clen);
  const l1 = sub1(bufA, clen, bufB);
  const l2 = sub2(bufB, l1, bufA);
  const l3 = sub3(bufA, l2, bufB);
  const l4 = sub4(bufB, l3, bufA);
  const flen = sub5(bufA, l4, bufB);

  const out = [];
  for (let v = 0; v < 9; v++) {
    out.push(`${VARIANTS[v]} ${counts[v]}\n`);
  }
  out.push(`\n${ilen}\n${clen}\n${flen}\n`);
  return out.join("");
}

const input = globalThis.std
  ? new Buffer(std.in.readAsArrayBuffer())
  : (await import("node:fs")).readFileSync(0);
const rawIters = process.env.BENCH_ITERS;
const iters = rawIters ? parseInt(rawIters, 10) : 0;
if (Number.isInteger(iters) && iters > 0) {
  let out = "";
  for (let i = 0; i < iters; i++) {
    const t0 = process.hrtime.bigint();
    out = solve(input);
    const dt = process.hrtime.bigint() - t0;
    process.stderr.write(`ITER_NS ${dt}\n`);
  }
  process.stdout.write(out);
} else {
  process.stdout.write(solve(input));
}
