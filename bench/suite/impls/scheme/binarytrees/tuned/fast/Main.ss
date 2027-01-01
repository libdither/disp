(import (chezscheme))

(define-syntax with-unsafe
  (lambda (stx)
    (syntax-case stx ()
      ((_ body ...)
       (begin (optimize-level 3) #'(begin body ...))))))

(with-unsafe
  (define (build d)
    (if (fx<= d 0)
        '()
        (let ((d1 (fx- d 1)))
          (cons (build d1) (build d1)))))

  (define (chk t)
    (if (null? t)
        1
        (let ((l (car t)) (r (cdr t)))
          (if (and (pair? l) (pair? r))
              (fx+ 3 (fx+ (fx+ (chk (car l)) (chk (cdr l)))
                          (fx+ (chk (car r)) (chk (cdr r)))))
              (fx+ 1 (fx+ (chk l) (chk r)))))))

  (define (sum-depth iters d)
    (let loop ((i iters) (s 0))
      (if (fx= i 0)
          s
          (loop (fx- i 1) (fx+ s (chk (build d)))))))

  (let* ((args (cdr (command-line)))
         (n (if (null? args) 10 (string->number (car args))))
         (m (fxmax 6 n))
         (stretch (fx+ m 1)))
    (printf "stretch tree of depth ~a\t check: ~a\n" stretch (chk (build stretch)))
    (let ((long (build m)))
      (do ((d 4 (fx+ d 2))) ((fx> d m))
        (let ((iters (fxsll 1 (fx+ (fx- m d) 4))))
          (printf "~a\t trees of depth ~a\t check: ~a\n"
                  iters d (sum-depth iters d))))
      (printf "long lived tree of depth ~a\t check: ~a\n" m (chk long)))))
