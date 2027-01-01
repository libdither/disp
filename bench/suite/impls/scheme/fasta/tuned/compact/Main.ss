(import (chezscheme))

(define alu
  (string-append
    "GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGGTCAG"
    "GAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCGGGCGTGGT"
    "GGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGGAGGCGGAGGTTG"
    "CAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTCTCAAAAA"))

(define (cum tbl)
  (let loop ((t tbl) (s 0.0))
    (if (null? t) '()
        (let ((ns (+ s (cdar t))))
          (cons (cons (caar t) ns) (loop (cdr t) ns))))))

(define (rep n)
  (let ((k (string-length alu)) (ext (string-append alu alu)))
    (do ((i 0 (+ i 60))) ((>= i n))
      (let ((m (min 60 (- n i))) (p (mod i k)))
        (display (substring ext p (+ p m))) (newline)))))

(define (rnd tbl n seed)
  (let ((c (cum tbl)) (s seed))
    (do ((i 1 (+ i 1))) ((> i n) s)
      (set! s (mod (+ (* s 3877) 29573) 139968))
      (let ((r (/ (inexact s) 139968.0)))
        (let pick ((t c))
          (if (< r (cdar t)) (write-char (caar t)) (pick (cdr t))))
        (when (or (= (mod i 60) 0) (= i n)) (newline))))))

(let* ((a (cdr (command-line))) (n (if (null? a) 1000 (string->number (car a)))))
  (display ">ONE Homo sapiens alu\n") (rep (* 2 n))
  (display ">TWO IUB ambiguity codes\n")
  (let ((s (rnd '((#\a . 0.27) (#\c . 0.12) (#\g . 0.12) (#\t . 0.27) (#\B . 0.02)
                  (#\D . 0.02) (#\H . 0.02) (#\K . 0.02) (#\M . 0.02) (#\N . 0.02)
                  (#\R . 0.02) (#\S . 0.02) (#\V . 0.02) (#\W . 0.02) (#\Y . 0.02)) (* 3 n) 42)))
    (display ">THREE Homo sapiens frequency\n")
    (rnd '((#\a . 0.3029549426680) (#\c . 0.1979883004921)
           (#\g . 0.1975473066391) (#\t . 0.3015094502008)) (* 5 n) s)))
