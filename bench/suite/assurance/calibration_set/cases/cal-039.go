package main
import ("fmt"; "os"; "strconv"; "sync")
func main() {
    n, _ := strconv.ParseInt(os.Args[1], 10, 64)
    var sum int64
    var wg sync.WaitGroup
    mid := n / 2
    wg.Add(2)
    go func() { defer wg.Done(); for i := int64(1); i <= mid; i++ { sum += i * i } }()
    go func() { defer wg.Done(); for i := mid + 1; i <= n; i++ { sum += i * i } }()
    wg.Wait()
    fmt.Println(sum)
}
