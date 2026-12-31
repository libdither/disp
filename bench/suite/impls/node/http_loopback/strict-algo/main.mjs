import net from "node:net";
import { once } from "node:events";
import { rename, writeFile } from "node:fs/promises";

function mix(i) {
  let x = BigInt.asUintN(64, BigInt(i) + 0x9e3779b97f4a7c15n);
  x = BigInt.asUintN(64, (x ^ (x >> 30n)) * 0xbf58476d1ce4e5b9n);
  x = BigInt.asUintN(64, (x ^ (x >> 27n)) * 0x94d049bb133111ebn);
  return x ^ (x >> 31n);
}
function response(i, h) {
  const body = '{"i":' + i + ',"h":' + h + "}";
  return "HTTP/1.1 200 OK\r\nContent-Type: application/json\r\nContent-Length: " +
    body.length + "\r\n\r\n" + body;
}
function serve(conn) {
  conn.setEncoding("ascii");
  let request = "";
  conn.on("data", (chunk) => {
    request += chunk;
    if (!request.endsWith("\r\n\r\n")) return;
    const match = /^GET \/json\?i=(\d+) HTTP\/1\.1\r\n/.exec(request);
    if (!match) throw Error("invalid request");
    const i = Number(match[1]);
    conn.write(response(i, mix(i)));
    request = "";
  });
}
async function client(conn, id, lat) {
  let sum = 0n;
  conn.setEncoding("ascii");
  for (let i = id; i < lat.length; i += 4) {
    const h = mix(i), expected = response(i, h);
    const request = "GET /json?i=" + i + " HTTP/1.1\r\nHost: 127.0.0.1\r\n\r\n";
    const start = process.hrtime.bigint();
    await new Promise((resolve, reject) => {
      let received = "";
      function read(chunk) {
        received += chunk;
        if (received.length < expected.length) return;
        conn.off("data", read);
        conn.off("end", end);
        if (received !== expected) reject(Error("bad response"));
        else resolve();
      }
      function end() {
        reject(Error("premature EOF"));
      }
      conn.on("data", read);
      conn.once("end", end);
      conn.write(request);
    });
    lat[i] = Number(process.hrtime.bigint() - start) / 1000;
    sum += h;
  }
  conn.end();
  return sum;
}
async function solve(n) {
  const server = net.createServer(serve);
  server.listen(0, "127.0.0.1");
  await once(server, "listening");
  const clients = [];
  for (let id = 0; id < 4; id++) {
    const accepted = once(server, "connection");
    const conn = net.connect(server.address().port, "127.0.0.1");
    await Promise.all([accepted, once(conn, "connect")]);
    clients.push(conn);
  }
  const lat = new Array(n);
  const start = process.hrtime.bigint();
  const sums = await Promise.all(
    clients.map((conn, id) => client(conn, id, lat)),
  );
  const elapsed = Number(process.hrtime.bigint() - start);
  await new Promise((resolve) => server.close(resolve));
  const path = process.env.BENCH_LATENCY_OUT;
  if (path) {
    lat.sort((a, b) => a - b);
    const q = (p) => lat[Math.ceil(n * p / 100) - 1];
    const tmp = path + "." + process.pid + ".tmp";
    await writeFile(
      tmp,
      JSON.stringify({
        p50_us: q(50),
        p95_us: q(95),
        p99_us: q(99),
        req_per_sec: n * 1e9 / elapsed,
      }),
    );
    await rename(tmp, path);
  }
  const total = BigInt.asUintN(64, sums.reduce((x, y) => x + y));
  return n + " " + total.toString(16).padStart(16, "0") + "\n";
}

const arg = process.argv[2];
const n = arg !== undefined && arg !== "" ? parseInt(arg, 10) : 200;
const rawIters = process.env.BENCH_ITERS;
const iters = rawIters ? parseInt(rawIters, 10) : 0;
if (Number.isInteger(iters) && iters > 0) {
  let out = "";
  for (let i = 0; i < iters; i++) {
    const t0 = process.hrtime.bigint();
    out = await solve(n);
    const dt = process.hrtime.bigint() - t0;
    process.stderr.write(`ITER_NS ${dt}\n`);
  }
  process.stdout.write(out);
} else {
  process.stdout.write(await solve(n));
}
