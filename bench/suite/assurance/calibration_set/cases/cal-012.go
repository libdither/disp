package main
import ("fmt"; "math"; "os"; "strconv")
func main() {
    n, _ := strconv.Atoi(os.Args[1])
    x, y, vx, vy, m, dt := 1.0, 0.0, 0.0, 1.0, 1.0, 0.01
    for i := 0; i < n; i++ {
        d2 := x*x + y*y
        mag := dt / (d2 * math.Sqrt(d2))
        mmag := m * mag
        vx -= x * mmag
        vy -= y * mmag
        x += dt * vx
        y += dt * vy
    }
    e := 0.5*(vx*vx+vy*vy) - m/math.Sqrt(x*x+y*y)
    fmt.Printf("%.9f\n", e)
}
