package main
import ("fmt"; "io"; "os"; "slices")
func main() {
    b, _ := io.ReadAll(os.Stdin)
    counts := map[rune]int{}
    for _, r := range string(b) { counts[r]++ }
    keys := make([]rune, 0, len(counts))
    for k := range counts { keys = append(keys, k) }
    slices.Sort(keys)
    for _, k := range keys {
        fmt.Printf("%c:%d\n", k, counts[k])
    }
}
