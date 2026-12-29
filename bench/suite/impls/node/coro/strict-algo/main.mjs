const n = process.argv.length > 2 ? (parseInt(process.argv[2], 10) || 0) : 100;
if (n > 0) {
  let head = null;
  let tail = null;
  let found = 0;
  let cand = 2;
  const out = new Array(n);
  while (found < n) {
    let passed = true;
    for (let cur = head; cur !== null; cur = cur.next) {
      if (cand % cur.prime === 0) {
        passed = false;
        break;
      }
    }
    if (passed) {
      out[found] = String(cand);
      const node = { prime: cand, next: null };
      if (tail !== null) {
        tail.next = node;
      } else {
        head = node;
      }
      tail = node;
      found++;
    }
    cand++;
  }
  process.stdout.write(out.join('\n') + '\n');
}
