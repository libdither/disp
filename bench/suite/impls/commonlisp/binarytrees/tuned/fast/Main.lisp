(declaim (optimize (speed 3) (safety 0) (debug 0)))

(defun build-tree (d)
  (declare (type fixnum d))
  (if (<= d 0)
      nil
      (let ((d1 (the fixnum (1- d))))
        (cons (build-tree d1) (build-tree d1)))))

(defun check-tree (node)
  (if (null node)
      1
      (let ((l (car node))
            (r (cdr node)))
        (if (and (consp l) (consp r))
            (the fixnum
                 (+ 3
                    (the fixnum (check-tree (car l)))
                    (the fixnum (check-tree (cdr l)))
                    (the fixnum (check-tree (car r)))
                    (the fixnum (check-tree (cdr r)))))
            (the fixnum
                 (+ 1
                    (the fixnum (check-tree l))
                    (the fixnum (check-tree r))))))))

(defun sum-depth (iters d)
  (declare (type fixnum iters d))
  (let ((total 0))
    (declare (type fixnum total))
    (dotimes (i iters total)
      (declare (ignore i))
      (setf total (the fixnum (+ total (the fixnum (check-tree (build-tree d)))))))))

(defun main ()
  (let* ((a (second sb-ext:*posix-argv*))
         (n (if a (parse-integer a) 10))
         (m (max 6 n))
         (stretch (1+ m)))
    (declare (type fixnum n m stretch))
    (format t "stretch tree of depth ~d~c check: ~d~%"
            stretch #\Tab (check-tree (build-tree stretch)))
    (let ((long-lived (build-tree m)))
      (loop for d fixnum from 4 to m by 2 do
        (let ((iters (ash 1 (the fixnum (+ (- m d) 4)))))
          (declare (type fixnum iters))
          (format t "~d~c trees of depth ~d~c check: ~d~%"
                  iters #\Tab d #\Tab (sum-depth iters d))))
      (format t "long lived tree of depth ~d~c check: ~d~%"
              m #\Tab (check-tree long-lived)))))

(main)
