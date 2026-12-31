export function run(cap, ops) {
  const m = new Map();
  let hits = 0;
  for (const op of ops) {
    if (op[0] === 'P') {
      const [_, k, v] = op;
      if (m.has(k)) m.delete(k);
      m.set(k, v);
      if (m.size > cap) m.delete(m.keys().next().value);
    } else {
      const k = op[1];
      if (m.has(k)) {
        const v = m.get(k);
        m.delete(k); m.set(k, v);
        hits += v;
      } else hits -= 1;
    }
  }
  return String(hits);
}
