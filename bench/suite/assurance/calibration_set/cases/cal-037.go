package main
import ("fmt"; "io"; "os")
func main() {
    b, _ := io.ReadAll(os.Stdin)
    counts := map[rune]int{}
    for _, r := range string(b) { counts[r]++ }
    for k, v := range counts {
        fmt.Printf("%c:%d\n", k, v)
    }
}
