(import (chezscheme))

(define PI 3.141592653589793)
(define SOLAR-MASS (fl* 4.0 (fl* PI PI)))
(define DAYS-PER-YEAR 365.24)

(define (fmt-fixed9 val)
  (let* ((neg (fl< val 0.0))
         (ax (if neg (fl- val) val))
         (scaled (round (* (exact ax) 1000000000)))
         (whole (quotient scaled 1000000000))
         (frac (remainder scaled 1000000000))
         (fs (number->string frac))
         (pad (- 9 (string-length fs))))
    (string-append (if neg "-" "")
                   (number->string whole)
                   "."
                   (if (> pad 0) (make-string pad #\0) "")
                   fs)))

(define (init-bodies)
  (let ((x (vector 0.0
                   4.84143144246472090e00
                   8.34336671824457987e00
                   1.28943695621391310e01
                   1.53796971148509165e01))
        (y (vector 0.0
                   -1.16032004402742839e00
                   4.12479856412430479e00
                   -1.51111514016986312e01
                   -2.59193146099879641e01))
        (z (vector 0.0
                   -1.03622044471123109e-01
                   -4.03523417114321381e-01
                   -2.23307578892655734e-01
                   1.79258772950371181e-01))
        (vx (vector 0.0
                    (fl* 1.66007664274403694e-03 DAYS-PER-YEAR)
                    (fl* -2.76742510726862411e-03 DAYS-PER-YEAR)
                    (fl* 2.96460137564761618e-03 DAYS-PER-YEAR)
                    (fl* 2.68067772490389322e-03 DAYS-PER-YEAR)))
        (vy (vector 0.0
                    (fl* 7.69901118419740425e-03 DAYS-PER-YEAR)
                    (fl* 4.99852801234917238e-03 DAYS-PER-YEAR)
                    (fl* 2.37847173959480950e-03 DAYS-PER-YEAR)
                    (fl* 1.62824170038242295e-03 DAYS-PER-YEAR)))
        (vz (vector 0.0
                    (fl* -6.90460016972063023e-05 DAYS-PER-YEAR)
                    (fl* 2.30417297573763929e-05 DAYS-PER-YEAR)
                    (fl* -2.96589568540237556e-05 DAYS-PER-YEAR)
                    (fl* -9.51592254519715870e-05 DAYS-PER-YEAR)))
        (m (vector SOLAR-MASS
                   (fl* 9.54791938424326609e-04 SOLAR-MASS)
                   (fl* 2.85885980666130812e-04 SOLAR-MASS)
                   (fl* 4.36624404335156298e-05 SOLAR-MASS)
                   (fl* 5.15138902046611451e-05 SOLAR-MASS))))
    (let ((px 0.0) (py 0.0) (pz 0.0))
      (do ((i 0 (fx+ i 1))) ((fx= i 5))
        (let ((mi (vector-ref m i)))
          (set! px (fl+ px (fl* (vector-ref vx i) mi)))
          (set! py (fl+ py (fl* (vector-ref vy i) mi)))
          (set! pz (fl+ pz (fl* (vector-ref vz i) mi)))))
      (vector-set! vx 0 (fl/ (fl- px) SOLAR-MASS))
      (vector-set! vy 0 (fl/ (fl- py) SOLAR-MASS))
      (vector-set! vz 0 (fl/ (fl- pz) SOLAR-MASS)))
    (values x y z vx vy vz m)))

(define (energy x y z vx vy vz m)
  (let ((e 0.0))
    (do ((i 0 (fx+ i 1))) ((fx= i 5))
      (let ((vxi (vector-ref vx i))
            (vyi (vector-ref vy i))
            (vzi (vector-ref vz i))
            (mi (vector-ref m i)))
        (set! e (fl+ e (fl* (fl* 0.5 mi)
                            (fl+ (fl+ (fl* vxi vxi) (fl* vyi vyi)) (fl* vzi vzi)))))
        (do ((j (fx+ i 1) (fx+ j 1))) ((fx= j 5))
          (let* ((dx (fl- (vector-ref x i) (vector-ref x j)))
                 (dy (fl- (vector-ref y i) (vector-ref y j)))
                 (dz (fl- (vector-ref z i) (vector-ref z j)))
                 (dist (flsqrt (fl+ (fl+ (fl* dx dx) (fl* dy dy)) (fl* dz dz)))))
            (set! e (fl- e (fl/ (fl* mi (vector-ref m j)) dist)))))))
    e))

(define (advance x y z vx vy vz m dt)
  (do ((i 0 (fx+ i 1))) ((fx= i 5))
    (let ((xi (vector-ref x i))
          (yi (vector-ref y i))
          (zi (vector-ref z i))
          (mi (vector-ref m i)))
      (do ((j (fx+ i 1) (fx+ j 1))) ((fx= j 5))
        (let* ((dx (fl- xi (vector-ref x j)))
               (dy (fl- yi (vector-ref y j)))
               (dz (fl- zi (vector-ref z j)))
               (d2 (fl+ (fl+ (fl* dx dx) (fl* dy dy)) (fl* dz dz)))
               (mag (fl/ dt (fl* d2 (flsqrt d2))))
               (mj (vector-ref m j)))
          (vector-set! vx i (fl- (vector-ref vx i) (fl* (fl* dx mj) mag)))
          (vector-set! vy i (fl- (vector-ref vy i) (fl* (fl* dy mj) mag)))
          (vector-set! vz i (fl- (vector-ref vz i) (fl* (fl* dz mj) mag)))
          (vector-set! vx j (fl+ (vector-ref vx j) (fl* (fl* dx mi) mag)))
          (vector-set! vy j (fl+ (vector-ref vy j) (fl* (fl* dy mi) mag)))
          (vector-set! vz j (fl+ (vector-ref vz j) (fl* (fl* dz mi) mag)))))))
  (do ((i 0 (fx+ i 1))) ((fx= i 5))
    (vector-set! x i (fl+ (vector-ref x i) (fl* dt (vector-ref vx i))))
    (vector-set! y i (fl+ (vector-ref y i) (fl* dt (vector-ref vy i))))
    (vector-set! z i (fl+ (vector-ref z i) (fl* dt (vector-ref vz i))))))

(let* ((args (cdr (command-line)))
       (steps (if (null? args) 1000 (string->number (car args)))))
  (let-values (((x y z vx vy vz m) (init-bodies)))
    (display (fmt-fixed9 (energy x y z vx vy vz m))) (newline)
    (do ((s 0 (fx+ s 1))) ((fx= s steps))
      (advance x y z vx vy vz m 0.01))
    (display (fmt-fixed9 (energy x y z vx vy vz m))) (newline)))
