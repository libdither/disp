(import (chezscheme))

(define-record-type node (fields left right))

(define (build-tree depth)
  (if (fx<= depth 0)
      (make-node #f #f)
      (make-node (build-tree (fx- depth 1))
                 (build-tree (fx- depth 1)))))

(define (check-tree t)
  (let ((l (node-left t)))
    (if l
        (+ 1 (check-tree l) (check-tree (node-right t)))
        1)))

(let* ((args (cdr (command-line)))
       (n (if (null? args) 10 (string->number (car args))))
       (min-depth 4)
       (max-depth (max (+ min-depth 2) n))
       (stretch-depth (+ max-depth 1)))
  (printf "stretch tree of depth ~a\t check: ~a\n"
          stretch-depth (check-tree (build-tree stretch-depth)))
  (let ((long-lived (build-tree max-depth)))
    (let loop ((depth min-depth))
      (when (<= depth max-depth)
        (let ((iterations (bitwise-arithmetic-shift-left 1 (+ (- max-depth depth) min-depth))))
          (let iloop ((i 0) (total 0))
            (if (< i iterations)
                (iloop (+ i 1) (+ total (check-tree (build-tree depth))))
                (printf "~a\t trees of depth ~a\t check: ~a\n" iterations depth total))))
        (loop (+ depth 2))))
    (printf "long lived tree of depth ~a\t check: ~a\n"
            max-depth (check-tree long-lived))))
