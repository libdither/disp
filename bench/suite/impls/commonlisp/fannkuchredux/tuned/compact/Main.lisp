(defun fannkuch (n)
  (when (<= n 1) (return-from fannkuch (values 0 0)))
  (let ((p1 (make-array n)) (p (make-array n)) (c (make-array n :initial-element 0))
        (mf 0) (cs 0) (idx 0) (r n))
    (dotimes (i n) (setf (aref p1 i) i))
    (loop
      (loop while (> r 1) do (setf (aref c (1- r)) r) (decf r))
      (replace p p1)
      (let ((f 0))
        (loop for k = (aref p 0) until (zerop k) do
          (loop for lo from 0 and hi downfrom k while (< lo hi) do
            (rotatef (aref p lo) (aref p hi)))
          (incf f))
        (setf mf (max mf f) cs (if (evenp idx) (+ cs f) (- cs f)))
        (incf idx))
      (loop
        (when (= r n) (return-from fannkuch (values cs mf)))
        (let ((p0 (aref p1 0)))
          (replace p1 p1 :start1 0 :end1 r :start2 1 :end2 (1+ r))
          (setf (aref p1 r) p0))
        (when (> (decf (aref c r)) 0) (return))
        (incf r)))))

(let* ((a (second sb-ext:*posix-argv*)) (n (if a (parse-integer a) 7)))
  (multiple-value-bind (cs mf) (fannkuch n)
    (format t "~d~%Pfannkuchen(~d) = ~d~%" cs n mf)))
