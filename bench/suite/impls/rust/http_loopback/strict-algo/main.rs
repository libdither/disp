use std::{
    fs,
    io::{BufRead, BufReader, Read, Write},
    net::{TcpListener, TcpStream},
    thread,
    time::Instant,
};

fn mix(i: usize) -> u64 {
    let mut x = (i as u64).wrapping_add(0x9e3779b97f4a7c15);
    x = (x ^ (x >> 30)).wrapping_mul(0xbf58476d1ce4e5b9);
    x = (x ^ (x >> 27)).wrapping_mul(0x94d049bb133111eb);
    x ^ (x >> 31)
}
fn response(i: usize, h: u64) -> String {
    let body = format!("{{\"i\":{i},\"h\":{h}}}");
    format!(
        "HTTP/1.1 200 OK\r\nContent-Type: application/json\r\nContent-Length: {}\r\n\r\n{body}",
        body.len()
    )
}
fn serve(stream: TcpStream) {
    let mut input = BufReader::new(stream);
    let mut line = String::new();
    while input.read_line(&mut line).unwrap() != 0 {
        let i = line
            .strip_prefix("GET /json?i=")
            .unwrap()
            .strip_suffix(" HTTP/1.1\r\n")
            .unwrap()
            .parse()
            .unwrap();
        loop {
            line.clear();
            assert_ne!(input.read_line(&mut line).unwrap(), 0);
            if line == "\r\n" {
                break;
            }
        }
        input
            .get_mut()
            .write_all(response(i, mix(i)).as_bytes())
            .unwrap();
        line.clear();
    }
}
fn client(mut conn: TcpStream, id: usize, n: usize) -> (u64, Vec<u64>) {
    let mut sum = 0u64;
    let mut latencies = Vec::with_capacity(n / 4 + 1);
    for i in (id..n).step_by(4) {
        let h = mix(i);
        let expected = response(i, h);
        let request = format!("GET /json?i={i} HTTP/1.1\r\nHost: 127.0.0.1\r\n\r\n");
        let mut buf = vec![0; expected.len()];
        let start = Instant::now();
        conn.write_all(request.as_bytes()).unwrap();
        conn.read_exact(&mut buf).unwrap();
        assert_eq!(buf, expected.as_bytes());
        latencies.push(start.elapsed().as_nanos() as u64);
        sum = sum.wrapping_add(h);
    }
    (sum, latencies)
}
fn main() {
    let n: usize = std::env::args()
        .nth(1)
        .map(|s| s.parse().unwrap())
        .unwrap_or(200);
    let listener = TcpListener::bind(("127.0.0.1", 0)).unwrap();
    let mut servers = Vec::new();
    let mut conns = Vec::new();
    for _ in 0..4 {
        conns.push(TcpStream::connect(listener.local_addr().unwrap()).unwrap());
        let (peer, _) = listener.accept().unwrap();
        servers.push(thread::spawn(move || serve(peer)));
    }
    drop(listener);
    let start = Instant::now();
    let clients: Vec<_> = conns
        .into_iter()
        .enumerate()
        .map(|(id, conn)| thread::spawn(move || client(conn, id, n)))
        .collect();
    let mut sum = 0u64;
    let mut ns = Vec::with_capacity(n);
    for job in clients {
        let (subtotal, times) = job.join().unwrap();
        sum = sum.wrapping_add(subtotal);
        ns.extend(times);
    }
    let elapsed = start.elapsed().as_secs_f64();
    for job in servers {
        job.join().unwrap();
    }
    if let Ok(path) = std::env::var("BENCH_LATENCY_OUT") {
        ns.sort_unstable();
        let quantile = |p: usize| ns[(p * n - 1) / 100] as f64 / 1000.;
        let json = format!(
            "{{\"p50_us\":{},\"p95_us\":{},\"p99_us\":{},\"req_per_sec\":{}}}",
            quantile(50),
            quantile(95),
            quantile(99),
            n as f64 / elapsed
        );
        let tmp = format!("{}.{}.tmp", path, std::process::id());
        fs::write(&tmp, json).unwrap();
        fs::rename(tmp, path).unwrap();
    }
    println!("{n} {sum:016x}");
}
