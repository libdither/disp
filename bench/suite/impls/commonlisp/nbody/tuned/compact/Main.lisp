(defconstant +sm+ (* 4.0d0 pi pi))
(defconstant +dy+ 365.24d0)

(defun init ()
  (let ((bs (vector
              (vector 0.0d0 0.0d0 0.0d0 0.0d0 0.0d0 0.0d0 +sm+)
              (vector 4.841431442464721d0 -1.1603200440274284d0 -0.10362204447112311d0
                      (* 1.660076642744037d-3 +dy+) (* 7.699011184197404d-3 +dy+) (* -6.90460016972063d-5 +dy+) (* 9.547919384243266d-4 +sm+))
              (vector 8.34336671824458d0 4.124798564124305d0 -0.4035234171143214d0
                      (* -2.767425107268624d-3 +dy+) (* 4.998528012349172d-3 +dy+) (* 2.3041729757376393d-5 +dy+) (* 2.858859806661308d-4 +sm+))
              (vector 12.894369562139131d0 -15.111151401698631d0 -0.22330757889265573d0
                      (* 2.964601375647616d-3 +dy+) (* 2.3784717395948095d-3 +dy+) (* -2.9658956854023756d-5 +dy+) (* 4.366244043351563d-5 +sm+))
              (vector 15.379697114850917d0 -25.919314609987964d0 0.17925877295037118d0
                      (* 2.6806777249038932d-3 +dy+) (* 1.628241700382423d-3 +dy+) (* -9.515922545197159d-5 +dy+) (* 5.1513890204661145d-5 +sm+)))))
    (dotimes (k 3 bs)
      (setf (svref (svref bs 0) (+ k 3))
            (/ (- (loop for i from 1 below 5 sum (* (svref (svref bs i) (+ k 3)) (svref (svref bs i) 6)))) +sm+)))))

(defun energy (bs &aux (e 0.0d0))
  (dotimes (i 5 e)
    (let ((a (svref bs i)))
      (incf e (* 0.5d0 (svref a 6) (+ (expt (svref a 3) 2) (expt (svref a 4) 2) (expt (svref a 5) 2))))
      (loop for j from (1+ i) below 5 for b = (svref bs j) do
        (decf e (/ (* (svref a 6) (svref b 6))
                   (sqrt (+ (expt (- (svref a 0) (svref b 0)) 2)
                            (expt (- (svref a 1) (svref b 1)) 2)
                            (expt (- (svref a 2) (svref b 2)) 2)))))))))

(defun advance (bs)
  (dotimes (i 5)
    (let ((a (svref bs i)))
      (loop for j from (1+ i) below 5 for b = (svref bs j) do
        (let* ((dx (- (svref a 0) (svref b 0))) (dy (- (svref a 1) (svref b 1))) (dz (- (svref a 2) (svref b 2)))
               (d2 (+ (* dx dx) (* dy dy) (* dz dz))) (g (/ 0.01d0 (* d2 (sqrt d2)))))
          (decf (svref a 3) (* (* dx (svref b 6)) g)) (decf (svref a 4) (* (* dy (svref b 6)) g)) (decf (svref a 5) (* (* dz (svref b 6)) g))
          (incf (svref b 3) (* (* dx (svref a 6)) g)) (incf (svref b 4) (* (* dy (svref a 6)) g)) (incf (svref b 5) (* (* dz (svref a 6)) g))))))
  (dotimes (i 5)
    (let ((a (svref bs i)))
      (dotimes (k 3) (incf (svref a k) (* 0.01d0 (svref a (+ k 3))))))))

(let* ((a (second sb-ext:*posix-argv*)) (n (if a (parse-integer a) 1000)) (bs (init)))
  (format t "~,9f~%" (energy bs))
  (dotimes (i n) (declare (ignore i)) (advance bs))
  (format t "~,9f~%" (energy bs)))
