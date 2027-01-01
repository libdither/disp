(import (chezscheme))

(define (flips p n)
  (let ((k (car p)))
    (if (= k 0) n
        (let rev ((xs p) (i (+ k 1)) (acc '()))
          (if (= i 0) (flips (append acc xs) (+ n 1))
              (rev (cdr xs) (- i 1) (cons (car xs) acc)))))))

(define (rot p c r n)
  (if (= r n) #f
      (let* ((p2 (let ins ((xs (cdr p)) (i r))
                   (if (= i 0) (cons (car p) xs) (cons (car xs) (ins (cdr xs) (- i 1))))))
             (k (+ (vector-ref c r) 1)))
        (if (<= k r)
            (begin (vector-set! c r k) p2)
            (begin (vector-set! c r 0) (rot p2 c (+ r 1) n))))))

(let* ((a (cdr (command-line))) (n (if (null? a) 7 (string->number (car a))))
       (c (make-vector n 0)))
  (let-values (((cs mf)
                (if (<= n 1) (values 0 0)
                    (let loop ((p (iota n)) (s 1) (cs 0) (mf 0))
                      (let* ((f (flips p 0)) (cs (+ cs (* s f))) (mf (max mf f))
                             (np (rot p c 1 n)))
                        (if np (loop np (- s) cs mf) (values cs mf)))))))
    (printf "~a\nPfannkuchen(~a) = ~a\n" cs n mf)))
