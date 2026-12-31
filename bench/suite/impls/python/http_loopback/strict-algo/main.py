import json
import os
import socket
import sys
import tempfile
import time
from concurrent.futures import ThreadPoolExecutor

MASK = (1 << 64) - 1


def mix(i):
    x = (i + 0x9E3779B97F4A7C15) & MASK
    x = ((x ^ (x >> 30)) * 0xBF58476D1CE4E5B9) & MASK
    x = ((x ^ (x >> 27)) * 0x94D049BB133111EB) & MASK
    return x ^ (x >> 31)


def response(i):
    h = mix(i)
    body = f'{{"i":{i},"h":{h}}}'
    return (
        f"HTTP/1.1 200 OK\r\nContent-Type: application/json\r\nContent-Length: {len(body)}\r\n\r\n{body}".encode(),
        h,
    )


def serve(conn):
    with conn, conn.makefile("rb") as reader:
        while line := reader.readline():
            prefix, number = line.split(b"=", 1)
            if prefix != b"GET /json?i" or not number.endswith(b" HTTP/1.1\r\n"):
                raise ValueError(line)
            while (header := reader.readline()) != b"\r\n":
                if not header:
                    raise EOFError()
            conn.sendall(response(int(number.split()[0]))[0])


def client(conn, worker, n, latencies):
    total = 0
    with conn, conn.makefile("rb") as reader:
        for i in range(worker, n, 4):
            request = f"GET /json?i={i} HTTP/1.1\r\nHost: 127.0.0.1\r\n\r\n".encode()
            expected, h = response(i)
            start = time.perf_counter_ns()
            conn.sendall(request)
            if reader.read(len(expected)) != expected:
                raise ValueError(f"bad response for {i}")
            latencies[i] = time.perf_counter_ns() - start
            total += h
    return total


def solve(n):
    latencies = [0] * n
    with (
        socket.socket(socket.AF_INET, socket.SOCK_STREAM) as listener,
        ThreadPoolExecutor(8) as pool,
    ):
        listener.bind(("127.0.0.1", 0))
        listener.listen(4)
        clients, servers = [], []
        for _ in range(4):
            conn = socket.socket(socket.AF_INET, socket.SOCK_STREAM)
            conn.connect(listener.getsockname())
            clients.append(conn)
            servers.append(pool.submit(serve, listener.accept()[0]))
        start = time.perf_counter_ns()
        jobs = [pool.submit(client, c, w, n, latencies) for w, c in enumerate(clients)]
        total = sum(job.result() for job in jobs)
        elapsed = time.perf_counter_ns() - start
        for job in servers:
            job.result()
    if path := os.environ.get("BENCH_LATENCY_OUT"):
        latencies.sort()
        summary = {
            f"p{p}_us": latencies[(p * n - 1) // 100] / 1000 for p in (50, 95, 99)
        }
        summary["req_per_sec"] = n * 1e9 / elapsed
        with tempfile.NamedTemporaryFile(
            "w", dir=os.path.dirname(path) or ".", delete=False
        ) as tmp:
            json.dump(summary, tmp)
        os.replace(tmp.name, path)
    return f"{n} {total & MASK:016x}\n"


def main() -> None:
    n = int(sys.argv[1]) if len(sys.argv) > 1 and sys.argv[1].strip() else 200
    raw_iters = os.environ.get("BENCH_ITERS", "")
    try:
        iters = int(raw_iters) if raw_iters else 0
    except ValueError:
        iters = 0
    if iters > 0:
        out = ""
        for _ in range(iters):
            t0 = time.perf_counter_ns()
            out = solve(n)
            dt = time.perf_counter_ns() - t0
            sys.stderr.write(f"ITER_NS {dt}\n")
        sys.stdout.write(out)
    else:
        sys.stdout.write(solve(n))


if __name__ == "__main__":
    main()
