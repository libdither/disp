(defparameter *alu*
  (concatenate 'string
    "GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGGTCAG"
    "GAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCGGGCGTGGT"
    "GGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGGAGGCGGAGGTTG"
    "CAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTCTCAAAAA"))

(defun cum (tbl &aux (s 0.0d0))
  (mapcar (lambda (x) (cons (car x) (incf s (cdr x)))) tbl))

(defun repeat-fasta (n)
  (let* ((k (length *alu*)) (ext (concatenate 'string *alu* *alu*)))
    (loop for i from 0 below n by 60
          for m = (min 60 (- n i))
          for p = (mod i k) do
      (write-string ext *standard-output* :start p :end (+ p m))
      (terpri))))

(defun random-fasta (tbl n seed)
  (let ((c (cum tbl)) (s seed))
    (loop for i from 1 to n do
      (setf s (mod (+ (* s 3877) 29573) 139968))
      (let ((r (/ (float s 1.0d0) 139968.0d0)))
        (write-char (car (find-if (lambda (x) (< r (cdr x))) c)))
        (when (or (zerop (mod i 60)) (= i n)) (terpri))))
    s))

(let* ((a (second sb-ext:*posix-argv*)) (n (if a (parse-integer a) 1000)))
  (write-line ">ONE Homo sapiens alu")
  (repeat-fasta (* 2 n))
  (write-line ">TWO IUB ambiguity codes")
  (let ((s (random-fasta '((#\a . 0.27d0) (#\c . 0.12d0) (#\g . 0.12d0) (#\t . 0.27d0)
                           (#\B . 0.02d0) (#\D . 0.02d0) (#\H . 0.02d0) (#\K . 0.02d0)
                           (#\M . 0.02d0) (#\N . 0.02d0) (#\R . 0.02d0) (#\S . 0.02d0)
                           (#\V . 0.02d0) (#\W . 0.02d0) (#\Y . 0.02d0)) (* 3 n) 42)))
    (write-line ">THREE Homo sapiens frequency")
    (random-fasta '((#\a . 0.3029549426680d0) (#\c . 0.1979883004921d0)
                    (#\g . 0.1975473066391d0) (#\t . 0.3015094502008d0)) (* 5 n) s)))
