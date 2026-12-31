const n = Number(process.argv[2] ?? 0);
let s = 0;
for (let i = 1; i <= n; i++) s += i * i;
console.log(String(s));
