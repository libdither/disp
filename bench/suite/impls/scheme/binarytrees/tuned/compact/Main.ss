(import (chezscheme))

(define (tree d)
  (if (<= d 0) '() (cons (tree (- d 1)) (tree (- d 1)))))

(define (chk t)
  (if (null? t) 1 (+ 1 (chk (car t)) (chk (cdr t)))))

(let* ((args (cdr (command-line)))
       (m (max 6 (if (null? args) 10 (string->number (car args))))))
  (printf "stretch tree of depth ~a\t check: ~a\n" (+ m 1) (chk (tree (+ m 1))))
  (let ((long (tree m)))
    (do ((d 4 (+ d 2))) ((> d m))
      (let ((n (ash 1 (+ (- m d) 4))))
        (do ((i 0 (+ i 1)) (s 0 (+ s (chk (tree d)))))
            ((= i n) (printf "~a\t trees of depth ~a\t check: ~a\n" n d s)))))
    (printf "long lived tree of depth ~a\t check: ~a\n" m (chk long))))
