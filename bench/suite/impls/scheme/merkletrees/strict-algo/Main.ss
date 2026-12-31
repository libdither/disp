(import (chezscheme))

(define M64 #xffffffffffffffff)
(define LEAF-SALT #x9e3779b97f4a7c15)
(define NODE-SALT #xd1b54a32d192ed03)

(define-record-type mnode (fields hash left right))

(define (mix64 x)
  (let* ((a (bitwise-and (* (bitwise-xor x (bitwise-arithmetic-shift-right x 30)) #xbf58476d1ce4e5b9) M64))
         (b (bitwise-and (* (bitwise-xor a (bitwise-arithmetic-shift-right a 27)) #x94d049bb133111eb) M64)))
    (bitwise-xor b (bitwise-arithmetic-shift-right b 31))))

(define (node-hash lh rh)
  (let ((rot (bitwise-ior (bitwise-and (bitwise-arithmetic-shift-left rh 17) M64)
                          (bitwise-arithmetic-shift-right rh 47))))
    (mix64 (bitwise-xor (bitwise-xor lh rot) NODE-SALT))))

(define (build-tree depth idx)
  (if (fx<= depth 0)
      (make-mnode (mix64 (bitwise-xor idx LEAF-SALT)) #f #f)
      (let* ((i2 (bitwise-and (bitwise-arithmetic-shift-left idx 1) M64))
             (l (build-tree (fx- depth 1) i2))
             (r (build-tree (fx- depth 1) (bitwise-ior i2 1))))
        (make-mnode (node-hash (mnode-hash l) (mnode-hash r)) l r))))

(define (verify-tree node)
  (let ((l (mnode-left node))
        (r (mnode-right node)))
    (if (or (not l) (not r))
        1
        (let ((lc (verify-tree l))
              (rc (verify-tree r)))
          (if (or (= lc 0) (= rc 0)
                  (not (= (mnode-hash node) (node-hash (mnode-hash l) (mnode-hash r)))))
              0
              (+ 1 lc rc))))))

(define (hex16 n)
  (let* ((s (string-downcase (number->string n 16)))
         (pad (- 16 (string-length s))))
    (if (> pad 0) (string-append (make-string pad #\0) s) s)))

(let* ((args (cdr (command-line)))
       (depth (if (null? args) 10 (string->number (car args))))
       (root (build-tree depth 0))
       (verified (verify-tree root)))
  (printf "~a ~a\n" (hex16 (mnode-hash root)) verified))
