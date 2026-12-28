package main

import (
	"fmt"
	"math"
	"os"
	"strconv"
)

var (
	pi          = float64(3.141592653589793)
	solarMass   = float64(4.0*pi) * pi
	daysPerYear = float64(365.24)
)

type body struct {
	x, y, z    float64
	vx, vy, vz float64
	mass       float64
}

func offsetMomentum(bodies *[5]body) {
	var px, py, pz float64
	for i := 0; i < 5; i++ {
		px += float64(bodies[i].vx * bodies[i].mass)
		py += float64(bodies[i].vy * bodies[i].mass)
		pz += float64(bodies[i].vz * bodies[i].mass)
	}
	bodies[0].vx = -px / solarMass
	bodies[0].vy = -py / solarMass
	bodies[0].vz = -pz / solarMass
}

func energy(bodies *[5]body) float64 {
	e := 0.0
	for i := 0; i < 5; i++ {
		b := &bodies[i]
		v2 := float64(b.vx*b.vx) + float64(b.vy*b.vy) + float64(b.vz*b.vz)
		e += float64(0.5 * b.mass * v2)
		for j := i + 1; j < 5; j++ {
			b2 := &bodies[j]
			dx := b.x - b2.x
			dy := b.y - b2.y
			dz := b.z - b2.z
			dist := math.Sqrt(float64(dx*dx) + float64(dy*dy) + float64(dz*dz))
			e -= float64(b.mass*b2.mass) / dist
		}
	}
	return e
}

func advance(bodies *[5]body, dt float64) {
	for i := 0; i < 5; i++ {
		bi := &bodies[i]
		for j := i + 1; j < 5; j++ {
			bj := &bodies[j]
			dx := bi.x - bj.x
			dy := bi.y - bj.y
			dz := bi.z - bj.z

			dSq := float64(dx*dx) + float64(dy*dy) + float64(dz*dz)
			dist := math.Sqrt(dSq)
			mag := dt / float64(dSq*dist)

			bi.vx -= float64(float64(dx*bj.mass) * mag)
			bi.vy -= float64(float64(dy*bj.mass) * mag)
			bi.vz -= float64(float64(dz*bj.mass) * mag)

			bj.vx += float64(float64(dx*bi.mass) * mag)
			bj.vy += float64(float64(dy*bi.mass) * mag)
			bj.vz += float64(float64(dz*bi.mass) * mag)
		}
	}
	for i := 0; i < 5; i++ {
		b := &bodies[i]
		b.x += float64(dt * b.vx)
		b.y += float64(dt * b.vy)
		b.z += float64(dt * b.vz)
	}
}

func main() {
	n := 1000
	if len(os.Args) > 1 && os.Args[1] != "" {
		if v, err := strconv.Atoi(os.Args[1]); err == nil && v >= 0 {
			n = v
		}
	}

	bodies := [5]body{
		{
			mass: solarMass,
		},
		{
			x:    4.84143144246472090e+00,
			y:    -1.16032004402742839e+00,
			z:    -1.03622044471123109e-01,
			vx:   float64(1.66007664274403694e-03) * daysPerYear,
			vy:   float64(7.69901118419740425e-03) * daysPerYear,
			vz:   float64(-6.90460016972063023e-05) * daysPerYear,
			mass: float64(9.54791938424326609e-04) * solarMass,
		},
		{
			x:    8.34336671824457987e+00,
			y:    4.12479856412430479e+00,
			z:    -4.03523417114321381e-01,
			vx:   float64(-2.76742510726862411e-03) * daysPerYear,
			vy:   float64(4.99852801234917238e-03) * daysPerYear,
			vz:   float64(2.30417297573763929e-05) * daysPerYear,
			mass: float64(2.85885980666130812e-04) * solarMass,
		},
		{
			x:    1.28943695621391310e+01,
			y:    -1.51111514016986312e+01,
			z:    -2.23307578892655734e-01,
			vx:   float64(2.96460137564761618e-03) * daysPerYear,
			vy:   float64(2.37847173959480950e-03) * daysPerYear,
			vz:   float64(-2.96589568540237556e-05) * daysPerYear,
			mass: float64(4.36624404335156298e-05) * solarMass,
		},
		{
			x:    1.53796971148509165e+01,
			y:    -2.59193146099879641e+01,
			z:    1.79258772950371181e-01,
			vx:   float64(2.68067772490389322e-03) * daysPerYear,
			vy:   float64(1.62824170038242295e-03) * daysPerYear,
			vz:   float64(-9.51592254519715870e-05) * daysPerYear,
			mass: float64(5.15138902046611451e-05) * solarMass,
		},
	}

	offsetMomentum(&bodies)
	fmt.Printf("%.9f\n", energy(&bodies))
	for i := 0; i < n; i++ {
		advance(&bodies, 0.01)
	}
	fmt.Printf("%.9f\n", energy(&bodies))
}
