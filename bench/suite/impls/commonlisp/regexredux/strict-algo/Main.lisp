(defparameter *patterns*
  #("agggtaaa|tttaccct"
    "[cgt]gggtaaa|tttaccc[acg]"
    "a[act]ggtaaa|tttacc[agt]t"
    "ag[act]gtaaa|tttac[agt]ct"
    "agg[act]taaa|ttta[agt]cct"
    "aggg[acg]aaa|ttt[cgt]ccct"
    "agggt[cgt]aa|tt[acg]accct"
    "agggta[cgt]a|t[acg]taccct"
    "agggtaa[cgt]|[acg]ttaccct"))

(defun read-all-stdin ()
  (let ((in (sb-sys:make-fd-stream 0 :input t :element-type '(unsigned-byte 8)
                                     :buffering :full :auto-close nil))
        (chunks nil)
        (total 0))
    (declare (type fixnum total))
    (loop
      (let* ((buf (make-array 65536 :element-type '(unsigned-byte 8)))
             (n (read-sequence buf in)))
        (declare (type fixnum n))
        (when (zerop n) (return))
        (push (cons buf n) chunks)
        (incf total n)))
    (let ((res (make-array total :element-type '(unsigned-byte 8)))
          (pos 0))
      (declare (type fixnum pos))
      (dolist (pair (nreverse chunks))
        (let ((buf (car pair)) (n (cdr pair)))
          (replace res buf :start1 pos :end1 (+ pos n) :start2 0 :end2 n)
          (incf pos n)))
      res)))

(defun strip-headers-and-nl (data)
  (declare (type (simple-array (unsigned-byte 8) (*)) data))
  (let* ((len (length data))
         (out (make-array len :element-type '(unsigned-byte 8)))
         (olen 0)
         (i 0))
    (declare (type fixnum len olen i))
    (loop while (< i len) do
      (let ((b (aref data i)))
        (cond
          ((= b 62) ; '>'
           (let ((j i))
             (declare (type fixnum j))
             (loop while (and (< j len) (/= (aref data j) 10)) do (incf j))
             (if (< j len)
                 (setf i (1+ j))
                 (progn
                   (setf (aref out olen) b)
                   (incf olen)
                   (incf i)))))
          ((= b 10)
           (incf i))
          (t
           (setf (aref out olen) b)
           (incf olen)
           (incf i)))))
    (let ((res (make-array olen :element-type '(unsigned-byte 8))))
      (replace res out :end1 olen :end2 olen)
      res)))

(defun base-code (b)
  (declare (type (unsigned-byte 8) b))
  (case b
    ((65 97) 0)
    ((67 99) 1)
    ((71 103) 2)
    ((84 116) 3)
    (otherwise -1)))

(defun count-variants (seq)
  (declare (type (simple-array (unsigned-byte 8) (*)) seq))
  (let ((table (make-array 65536 :element-type '(signed-byte 8) :initial-element -1))
        (counts (make-array 9 :element-type 'fixnum :initial-element 0))
        (stops (make-array 9 :element-type 'fixnum :initial-element 0)))
    (declare (type (simple-array (signed-byte 8) (65536)) table)
             (type (simple-array fixnum (9)) counts stops))
    (dolist (spec '(("AGGGTAAA" . t) ("TTTACCCT" . nil)))
      (let ((word (car spec))
            (fwd (cdr spec))
            (key 0))
        (declare (type fixnum key))
        (dotimes (i 8)
          (setf key (logior (ash key 2) (base-code (char-code (char word i))))))
        (setf (aref table key) 0)
        (dotimes (p 8)
          (let ((shift (* 2 (- 7 p)))
                (pat (if fwd (1+ p) (- 8 p))))
            (declare (type fixnum shift pat))
            (loop for d fixnum from 1 to 3 do
              (setf (aref table (logxor key (ash d shift))) pat))))))
    (let ((n (length seq))
          (win 0)
          (valid 0))
      (declare (type fixnum n win valid))
      (dotimes (i n)
        (let ((c (base-code (aref seq i))))
          (declare (type fixnum c))
          (if (< c 0)
              (setf win 0 valid 0)
              (progn
                (setf win (logand (logior (ash win 2) c) 65535))
                (incf valid)
                (when (>= valid 8)
                  (let ((p (aref table win)))
                    (declare (type fixnum p))
                    (when (and (>= p 0) (>= (- i 7) (aref stops p)))
                      (incf (aref counts p))
                      (setf (aref stops p) (1+ i))))))))))
    counts))

(defun sub-pass-1 (src len dst)
  ;; tHa[Nt] -> <4>
  (declare (type (simple-array (unsigned-byte 8) (*)) src dst)
           (type fixnum len))
  (let ((i 0) (o 0))
    (declare (type fixnum i o))
    (loop while (< i len) do
      (if (and (<= (+ i 4) len)
               (= (aref src i) 116)
               (= (aref src (+ i 1)) 72)
               (= (aref src (+ i 2)) 97)
               (let ((b3 (aref src (+ i 3)))) (or (= b3 78) (= b3 116))))
          (progn
            (setf (aref dst o) 60 (aref dst (+ o 1)) 52 (aref dst (+ o 2)) 62)
            (incf o 3)
            (incf i 4))
          (progn
            (setf (aref dst o) (aref src i))
            (incf o)
            (incf i))))
    o))

(defun sub-pass-2 (src len dst)
  ;; aND|caN|Ha[DS]|WaS -> <3>
  (declare (type (simple-array (unsigned-byte 8) (*)) src dst)
           (type fixnum len))
  (let ((i 0) (o 0))
    (declare (type fixnum i o))
    (loop while (< i len) do
      (let ((b0 (aref src i)))
        (if (and (<= (+ i 3) len)
                 (or (and (= b0 97) (= (aref src (+ i 1)) 78) (= (aref src (+ i 2)) 68))
                     (and (= b0 99) (= (aref src (+ i 1)) 97) (= (aref src (+ i 2)) 78))
                     (and (= b0 72) (= (aref src (+ i 1)) 97)
                          (let ((b2 (aref src (+ i 2)))) (or (= b2 68) (= b2 83))))
                     (and (= b0 87) (= (aref src (+ i 1)) 97) (= (aref src (+ i 2)) 83))))
            (progn
              (setf (aref dst o) 60 (aref dst (+ o 1)) 51 (aref dst (+ o 2)) 62)
              (incf o 3)
              (incf i 3))
            (progn
              (setf (aref dst o) b0)
              (incf o)
              (incf i)))))
    o))

(defun sub-pass-3 (src len dst)
  ;; a[NSt]|BY -> <2>
  (declare (type (simple-array (unsigned-byte 8) (*)) src dst)
           (type fixnum len))
  (let ((i 0) (o 0))
    (declare (type fixnum i o))
    (loop while (< i len) do
      (let ((b0 (aref src i)))
        (if (and (<= (+ i 2) len)
                 (or (and (= b0 97)
                          (let ((b1 (aref src (1+ i))))
                            (or (= b1 78) (= b1 83) (= b1 116))))
                     (and (= b0 66) (= (aref src (1+ i)) 89))))
            (progn
              (setf (aref dst o) 60 (aref dst (+ o 1)) 50 (aref dst (+ o 2)) 62)
              (incf o 3)
              (incf i 2))
            (progn
              (setf (aref dst o) b0)
              (incf o)
              (incf i)))))
    o))

(defun sub-pass-4 (src len dst)
  ;; <[^>]*> -> |
  (declare (type (simple-array (unsigned-byte 8) (*)) src dst)
           (type fixnum len))
  (let ((i 0) (o 0))
    (declare (type fixnum i o))
    (loop while (< i len) do
      (let ((b (aref src i)))
        (if (= b 60)
            (let ((j (1+ i)))
              (declare (type fixnum j))
              (loop while (and (< j len) (/= (aref src j) 62)) do (incf j))
              (if (< j len)
                  (progn
                    (setf (aref dst o) 124)
                    (incf o)
                    (setf i (1+ j)))
                  (progn
                    (replace dst src :start1 o :end1 (+ o (- len i)) :start2 i :end2 len)
                    (incf o (- len i))
                    (setf i len))))
            (progn
              (setf (aref dst o) b)
              (incf o)
              (incf i)))))
    o))

(defun sub-pass-5 (src len dst)
  ;; \|[^|][^|]*\| -> -
  (declare (type (simple-array (unsigned-byte 8) (*)) src dst)
           (type fixnum len))
  (let ((i 0) (o 0))
    (declare (type fixnum i o))
    (loop while (< i len) do
      (let ((b (aref src i)))
        (if (and (= b 124) (< (1+ i) len) (/= (aref src (1+ i)) 124))
            (let ((j (+ i 2)))
              (declare (type fixnum j))
              (loop while (and (< j len) (/= (aref src j) 124)) do (incf j))
              (if (< j len)
                  (progn
                    (setf (aref dst o) 45)
                    (incf o)
                    (setf i (1+ j)))
                  (progn
                    (replace dst src :start1 o :end1 (+ o (- len i)) :start2 i :end2 len)
                    (incf o (- len i))
                    (setf i len))))
            (progn
              (setf (aref dst o) b)
              (incf o)
              (incf i)))))
    o))

(defun main ()
  (let* ((data (read-all-stdin))
         (ilen (length data))
         (seq (strip-headers-and-nl data))
         (clen (length seq))
         (counts (count-variants seq))
         (cap (max 16 (+ clen (ash clen -1) 64)))
         (buf-a (make-array cap :element-type '(unsigned-byte 8)))
         (buf-b (make-array cap :element-type '(unsigned-byte 8))))
    (declare (type fixnum ilen clen cap))
    (dotimes (i 9)
      (format t "~a ~d~%" (aref *patterns* i) (aref counts i)))
    (replace buf-a seq :end1 clen :end2 clen)
    (let* ((n1 (sub-pass-1 buf-a clen buf-b))
           (n2 (sub-pass-2 buf-b n1 buf-a))
           (n3 (sub-pass-3 buf-a n2 buf-b))
           (n4 (sub-pass-4 buf-b n3 buf-a))
           (n5 (sub-pass-5 buf-a n4 buf-b)))
      (format t "~%~d~%~d~%~d~%" ilen clen n5))))

(main)
