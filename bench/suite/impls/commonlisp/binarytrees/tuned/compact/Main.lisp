(defun tree (d)
  (if (<= d 0) nil (cons (tree (1- d)) (tree (1- d)))))

(defun chk (t0)
  (if (null t0) 1 (+ 1 (chk (car t0)) (chk (cdr t0)))))

(let* ((a (second sb-ext:*posix-argv*))
       (m (max 6 (if a (parse-integer a) 10))))
  (format t "stretch tree of depth ~d~c check: ~d~%" (1+ m) #\Tab (chk (tree (1+ m))))
  (let ((long (tree m)))
    (loop for d from 4 to m by 2
          for n = (ash 1 (+ (- m d) 4)) do
      (format t "~d~c trees of depth ~d~c check: ~d~%"
              n #\Tab d #\Tab (loop repeat n sum (chk (tree d)))))
    (format t "long lived tree of depth ~d~c check: ~d~%" m #\Tab (chk long))))
