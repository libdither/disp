(defconstant +pi-val+ 3.141592653589793d0)
(defconstant +solar-mass+ (* 4.0d0 +pi-val+ +pi-val+))
(defconstant +days-per-year+ 365.24d0)

(defun init-bodies ()
  (let ((x (make-array 5 :element-type 'double-float
                         :initial-contents (list 0.0d0
                                                 4.84143144246472090d0
                                                 8.34336671824457987d0
                                                 1.28943695621391310d1
                                                 1.53796971148509165d1)))
        (y (make-array 5 :element-type 'double-float
                         :initial-contents (list 0.0d0
                                                 -1.16032004402742839d0
                                                 4.12479856412430479d0
                                                 -1.51111514016986312d1
                                                 -2.59193146099879641d1)))
        (z (make-array 5 :element-type 'double-float
                         :initial-contents (list 0.0d0
                                                 -1.03622044471123109d-1
                                                 -4.03523417114321381d-1
                                                 -2.23307578892655734d-1
                                                 1.79258772950371181d-1)))
        (vx (make-array 5 :element-type 'double-float
                          :initial-contents (list 0.0d0
                                                  (* 1.66007664274403694d-3 +days-per-year+)
                                                  (* -2.76742510726862411d-3 +days-per-year+)
                                                  (* 2.96460137564761618d-3 +days-per-year+)
                                                  (* 2.68067772490389322d-3 +days-per-year+))))
        (vy (make-array 5 :element-type 'double-float
                          :initial-contents (list 0.0d0
                                                  (* 7.69901118419740425d-3 +days-per-year+)
                                                  (* 4.99852801234917238d-3 +days-per-year+)
                                                  (* 2.37847173959480950d-3 +days-per-year+)
                                                  (* 1.62824170038242295d-3 +days-per-year+))))
        (vz (make-array 5 :element-type 'double-float
                          :initial-contents (list 0.0d0
                                                  (* -6.90460016972063023d-5 +days-per-year+)
                                                  (* 2.30417297573763929d-5 +days-per-year+)
                                                  (* -2.96589568540237556d-5 +days-per-year+)
                                                  (* -9.51592254519715870d-5 +days-per-year+))))
        (m (make-array 5 :element-type 'double-float
                         :initial-contents (list +solar-mass+
                                                 (* 9.54791938424326609d-4 +solar-mass+)
                                                 (* 2.85885980666130812d-4 +solar-mass+)
                                                 (* 4.36624404335156298d-5 +solar-mass+)
                                                 (* 5.15138902046611451d-5 +solar-mass+)))))
    (let ((px 0.0d0) (py 0.0d0) (pz 0.0d0))
      (declare (type double-float px py pz))
      (dotimes (i 5)
        (incf px (* (aref vx i) (aref m i)))
        (incf py (* (aref vy i) (aref m i)))
        (incf pz (* (aref vz i) (aref m i))))
      (setf (aref vx 0) (/ (- px) +solar-mass+)
            (aref vy 0) (/ (- py) +solar-mass+)
            (aref vz 0) (/ (- pz) +solar-mass+)))
    (values x y z vx vy vz m)))

(defun energy (x y z vx vy vz m)
  (declare (type (simple-array double-float (5)) x y z vx vy vz m))
  (let ((e 0.0d0))
    (declare (type double-float e))
    (dotimes (i 5)
      (let ((vxi (aref vx i))
            (vyi (aref vy i))
            (vzi (aref vz i))
            (mi (aref m i)))
        (incf e (* 0.5d0 mi (+ (* vxi vxi) (* vyi vyi) (* vzi vzi))))
        (loop for j fixnum from (1+ i) below 5 do
          (let* ((dx (- (aref x i) (aref x j)))
                 (dy (- (aref y i) (aref y j)))
                 (dz (- (aref z i) (aref z j)))
                 (dist (sqrt (the (double-float 0.0d0) (+ (* dx dx) (* dy dy) (* dz dz))))))
            (decf e (/ (* mi (aref m j)) dist))))))
    e))

(defun advance (x y z vx vy vz m dt)
  (declare (type (simple-array double-float (5)) x y z vx vy vz m)
           (type double-float dt))
  (dotimes (i 5)
    (let ((xi (aref x i))
          (yi (aref y i))
          (zi (aref z i))
          (mi (aref m i)))
      (loop for j fixnum from (1+ i) below 5 do
        (let* ((dx (- xi (aref x j)))
               (dy (- yi (aref y j)))
               (dz (- zi (aref z j)))
               (d2 (+ (* dx dx) (* dy dy) (* dz dz)))
               (mag (/ dt (* d2 (sqrt (the (double-float 0.0d0) d2)))))
               (mj (aref m j)))
          (decf (aref vx i) (* (* dx mj) mag))
          (decf (aref vy i) (* (* dy mj) mag))
          (decf (aref vz i) (* (* dz mj) mag))
          (incf (aref vx j) (* (* dx mi) mag))
          (incf (aref vy j) (* (* dy mi) mag))
          (incf (aref vz j) (* (* dz mi) mag))))))
  (dotimes (i 5)
    (incf (aref x i) (* dt (aref vx i)))
    (incf (aref y i) (* dt (aref vy i)))
    (incf (aref z i) (* dt (aref vz i)))))

(defun main ()
  (let* ((arg (second sb-ext:*posix-argv*))
         (steps (if arg (parse-integer arg) 1000)))
    (declare (type fixnum steps))
    (multiple-value-bind (x y z vx vy vz m) (init-bodies)
      (format t "~,9f~%" (energy x y z vx vy vz m))
      (dotimes (s steps)
        (declare (ignore s))
        (advance x y z vx vy vz m 0.01d0))
      (format t "~,9f~%" (energy x y z vx vy vz m)))))

(main)
