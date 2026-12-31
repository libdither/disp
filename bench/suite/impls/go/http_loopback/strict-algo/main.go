package main

import (
	"bufio"
	"encoding/json"
	"fmt"
	"io"
	"net"
	"os"
	"path/filepath"
	"sort"
	"strconv"
	"sync"
	"time"
)

func argument() int {
	if len(os.Args) < 2 {
		return 200
	}
	n, err := strconv.Atoi(os.Args[1])
	if err != nil || n <= 0 {
		panic("expected positive N")
	}
	return n
}

func check(err error) {
	if err != nil {
		panic(err)
	}
}
func mix(x uint64) uint64 {
	x += 0x9e3779b97f4a7c15
	x = (x ^ (x >> 30)) * 0xbf58476d1ce4e5b9
	x = (x ^ (x >> 27)) * 0x94d049bb133111eb
	return x ^ (x >> 31)
}
func response(i int, h uint64) string {
	body := fmt.Sprintf("{\"i\":%d,\"h\":%d}", i, h)
	return fmt.Sprintf("HTTP/1.1 200 OK\r\nContent-Type: application/json\r\nContent-Length: %d\r\n\r\n%s", len(body), body)
}
func serve(c net.Conn) {
	defer c.Close()
	reader := bufio.NewReader(c)
	for {
		line, err := reader.ReadString('\n')
		if err == io.EOF {
			return
		}
		check(err)
		var i int
		_, err = fmt.Sscanf(line, "GET /json?i=%d HTTP/1.1", &i)
		check(err)
		for {
			header, err := reader.ReadString('\n')
			check(err)
			if header == "\r\n" {
				break
			}
		}
		_, err = io.WriteString(c, response(i, mix(uint64(i))))
		check(err)
	}
}
func client(c net.Conn, id int, lat []int64) uint64 {
	defer c.Close()
	var sum uint64
	for i := id; i < len(lat); i += 4 {
		h := mix(uint64(i))
		req := fmt.Sprintf("GET /json?i=%d HTTP/1.1\r\nHost: 127.0.0.1\r\n\r\n", i)
		expected := response(i, h)
		buf := make([]byte, len(expected))
		start := time.Now()
		_, err := io.WriteString(c, req)
		check(err)
		_, err = io.ReadFull(c, buf)
		check(err)
		if string(buf) != expected {
			panic("bad response")
		}
		lat[i] = time.Since(start).Nanoseconds()
		sum += h
	}
	return sum
}
func report(path string, lat []int64, elapsed time.Duration) {
	sort.Slice(lat, func(i, j int) bool { return lat[i] < lat[j] })
	quantile := func(p int) float64 { return float64(lat[(p*len(lat)-1)/100]) / 1000 }
	f, err := os.CreateTemp(filepath.Dir(path), ".latency-*")
	check(err)
	err = json.NewEncoder(f).Encode(map[string]float64{"p50_us": quantile(50), "p95_us": quantile(95), "p99_us": quantile(99), "req_per_sec": float64(len(lat)) / elapsed.Seconds()})
	check(err)
	check(f.Close())
	check(os.Rename(f.Name(), path))
}
func main() {
	n := argument()
	listener, err := net.Listen("tcp4", "127.0.0.1:0")
	check(err)
	var servers, clients sync.WaitGroup
	var conns [4]net.Conn
	for i := range conns {
		conns[i], err = net.Dial("tcp4", listener.Addr().String())
		check(err)
		peer, err := listener.Accept()
		check(err)
		servers.Go(func() { serve(peer) })
	}
	check(listener.Close())
	lat := make([]int64, n)
	var sums [4]uint64
	start := time.Now()
	for i, c := range conns {
		clients.Go(func() { sums[i] = client(c, i, lat) })
	}
	clients.Wait()
	elapsed := time.Since(start)
	servers.Wait()
	if path := os.Getenv("BENCH_LATENCY_OUT"); path != "" {
		report(path, lat, elapsed)
	}
	fmt.Printf("%d %016x\n", n, sums[0]+sums[1]+sums[2]+sums[3])
}
