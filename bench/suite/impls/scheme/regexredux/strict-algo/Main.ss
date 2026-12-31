(import (chezscheme))

(define PATTERNS
  '#("agggtaaa|tttaccct"
     "[cgt]gggtaaa|tttaccc[acg]"
     "a[act]ggtaaa|tttacc[agt]t"
     "ag[act]gtaaa|tttac[agt]ct"
     "agg[act]taaa|ttta[agt]cct"
     "aggg[acg]aaa|ttt[cgt]ccct"
     "agggt[cgt]aa|tt[acg]accct"
     "agggta[cgt]a|t[acg]taccct"
     "agggtaa[cgt]|[acg]ttaccct"))

(define (read-stdin-bv)
  (let ((raw (get-bytevector-all (standard-input-port))))
    (if (eof-object? raw) (make-bytevector 0) raw)))

(define (strip-headers-and-nl data)
  (let* ((len (bytevector-length data))
         (out (make-bytevector len))
         (olen 0))
    (let loop ((i 0))
      (when (fx< i len)
        (let ((b (bytevector-u8-ref data i)))
          (cond
            ((fx= b 62)
             (let scan ((j i))
               (if (and (fx< j len) (not (fx= (bytevector-u8-ref data j) 10)))
                   (scan (fx+ j 1))
                   (if (fx< j len)
                       (loop (fx+ j 1))
                       (begin
                         (bytevector-u8-set! out olen b)
                         (set! olen (fx+ olen 1))
                         (loop (fx+ i 1)))))))
            ((fx= b 10)
             (loop (fx+ i 1)))
            (else
             (bytevector-u8-set! out olen b)
             (set! olen (fx+ olen 1))
             (loop (fx+ i 1)))))))
    (let ((res (make-bytevector olen)))
      (bytevector-copy! out 0 res 0 olen)
      res)))

(define (base-code b)
  (case b
    ((65 97) 0)
    ((67 99) 1)
    ((71 103) 2)
    ((84 116) 3)
    (else -1)))

(define (count-variants seq)
  (let ((table (make-fxvector 65536 -1))
        (counts (make-fxvector 9 0))
        (stops (make-fxvector 9 0)))
    (for-each
      (lambda (spec)
        (let ((word (car spec))
              (fwd (cdr spec))
              (key 0))
          (do ((i 0 (fx+ i 1))) ((fx= i 8))
            (set! key (fxior (fxsll key 2) (base-code (char->integer (string-ref word i))))))
          (fxvector-set! table key 0)
          (do ((p 0 (fx+ p 1))) ((fx= p 8))
            (let ((shift (fx* 2 (fx- 7 p)))
                  (pat (if fwd (fx+ p 1) (fx- 8 p))))
              (do ((d 1 (fx+ d 1))) ((fx= d 4))
                (fxvector-set! table (fxxor key (fxsll d shift)) pat))))))
      '(("AGGGTAAA" . #t) ("TTTACCCT" . #f)))
    (let ((n (bytevector-length seq))
          (win 0)
          (valid 0))
      (do ((i 0 (fx+ i 1))) ((fx= i n))
        (let ((c (base-code (bytevector-u8-ref seq i))))
          (if (fx< c 0)
              (begin (set! win 0) (set! valid 0))
              (begin
                (set! win (fxand (fxior (fxsll win 2) c) 65535))
                (set! valid (fx+ valid 1))
                (when (fx>= valid 8)
                  (let ((p (fxvector-ref table win)))
                    (when (and (fx>= p 0) (fx>= (fx- i 7) (fxvector-ref stops p)))
                      (fxvector-set! counts p (fx+ (fxvector-ref counts p) 1))
                      (fxvector-set! stops p (fx+ i 1))))))))))
    counts))

(define (sub-pass-1 src len dst)
  (let loop ((i 0) (o 0))
    (if (fx>= i len)
        o
        (if (and (fx<= (fx+ i 4) len)
                 (fx= (bytevector-u8-ref src i) 116)
                 (fx= (bytevector-u8-ref src (fx+ i 1)) 72)
                 (fx= (bytevector-u8-ref src (fx+ i 2)) 97)
                 (let ((b3 (bytevector-u8-ref src (fx+ i 3)))) (or (fx= b3 78) (fx= b3 116))))
            (begin
              (bytevector-u8-set! dst o 60)
              (bytevector-u8-set! dst (fx+ o 1) 52)
              (bytevector-u8-set! dst (fx+ o 2) 62)
              (loop (fx+ i 4) (fx+ o 3)))
            (begin
              (bytevector-u8-set! dst o (bytevector-u8-ref src i))
              (loop (fx+ i 1) (fx+ o 1)))))))

(define (sub-pass-2 src len dst)
  (let loop ((i 0) (o 0))
    (if (fx>= i len)
        o
        (let ((b0 (bytevector-u8-ref src i)))
          (if (and (fx<= (fx+ i 3) len)
                   (or (and (fx= b0 97) (fx= (bytevector-u8-ref src (fx+ i 1)) 78) (fx= (bytevector-u8-ref src (fx+ i 2)) 68))
                       (and (fx= b0 99) (fx= (bytevector-u8-ref src (fx+ i 1)) 97) (fx= (bytevector-u8-ref src (fx+ i 2)) 78))
                       (and (fx= b0 72) (fx= (bytevector-u8-ref src (fx+ i 1)) 97)
                            (let ((b2 (bytevector-u8-ref src (fx+ i 2)))) (or (fx= b2 68) (fx= b2 83))))
                       (and (fx= b0 87) (fx= (bytevector-u8-ref src (fx+ i 1)) 97) (fx= (bytevector-u8-ref src (fx+ i 2)) 83))))
              (begin
                (bytevector-u8-set! dst o 60)
                (bytevector-u8-set! dst (fx+ o 1) 51)
                (bytevector-u8-set! dst (fx+ o 2) 62)
                (loop (fx+ i 3) (fx+ o 3)))
              (begin
                (bytevector-u8-set! dst o b0)
                (loop (fx+ i 1) (fx+ o 1))))))))

(define (sub-pass-3 src len dst)
  (let loop ((i 0) (o 0))
    (if (fx>= i len)
        o
        (let ((b0 (bytevector-u8-ref src i)))
          (if (and (fx<= (fx+ i 2) len)
                   (or (and (fx= b0 97)
                            (let ((b1 (bytevector-u8-ref src (fx+ i 1))))
                              (or (fx= b1 78) (fx= b1 83) (fx= b1 116))))
                       (and (fx= b0 66) (fx= (bytevector-u8-ref src (fx+ i 1)) 89))))
              (begin
                (bytevector-u8-set! dst o 60)
                (bytevector-u8-set! dst (fx+ o 1) 50)
                (bytevector-u8-set! dst (fx+ o 2) 62)
                (loop (fx+ i 2) (fx+ o 3)))
              (begin
                (bytevector-u8-set! dst o b0)
                (loop (fx+ i 1) (fx+ o 1))))))))

(define (sub-pass-4 src len dst)
  (let loop ((i 0) (o 0))
    (if (fx>= i len)
        o
        (let ((b (bytevector-u8-ref src i)))
          (if (fx= b 60)
              (let scan ((j (fx+ i 1)))
                (if (and (fx< j len) (not (fx= (bytevector-u8-ref src j) 62)))
                    (scan (fx+ j 1))
                    (if (fx< j len)
                        (begin
                          (bytevector-u8-set! dst o 124)
                          (loop (fx+ j 1) (fx+ o 1)))
                        (let ((rem (fx- len i)))
                          (bytevector-copy! src i dst o rem)
                          (fx+ o rem)))))
              (begin
                (bytevector-u8-set! dst o b)
                (loop (fx+ i 1) (fx+ o 1))))))))

(define (sub-pass-5 src len dst)
  (let loop ((i 0) (o 0))
    (if (fx>= i len)
        o
        (let ((b (bytevector-u8-ref src i)))
          (if (and (fx= b 124) (fx< (fx+ i 1) len) (not (fx= (bytevector-u8-ref src (fx+ i 1)) 124)))
              (let scan ((j (fx+ i 2)))
                (if (and (fx< j len) (not (fx= (bytevector-u8-ref src j) 124)))
                    (scan (fx+ j 1))
                    (if (fx< j len)
                        (begin
                          (bytevector-u8-set! dst o 45)
                          (loop (fx+ j 1) (fx+ o 1)))
                        (let ((rem (fx- len i)))
                          (bytevector-copy! src i dst o rem)
                          (fx+ o rem)))))
              (begin
                (bytevector-u8-set! dst o b)
                (loop (fx+ i 1) (fx+ o 1))))))))

(let* ((data (read-stdin-bv))
       (ilen (bytevector-length data))
       (seq (strip-headers-and-nl data))
       (clen (bytevector-length seq))
       (counts (count-variants seq))
       (cap (fxmax 16 (fx+ clen (fx+ (fxsrl clen 1) 64))))
       (buf-a (make-bytevector cap))
       (buf-b (make-bytevector cap)))
  (do ((i 0 (fx+ i 1))) ((fx= i 9))
    (printf "~a ~a\n" (vector-ref PATTERNS i) (fxvector-ref counts i)))
  (bytevector-copy! seq 0 buf-a 0 clen)
  (let* ((n1 (sub-pass-1 buf-a clen buf-b))
         (n2 (sub-pass-2 buf-b n1 buf-a))
         (n3 (sub-pass-3 buf-a n2 buf-b))
         (n4 (sub-pass-4 buf-b n3 buf-a))
         (n5 (sub-pass-5 buf-a n4 buf-b)))
    (printf "\n~a\n~a\n~a\n" ilen clen n5)))
