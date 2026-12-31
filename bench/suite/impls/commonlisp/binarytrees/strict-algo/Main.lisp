(defstruct (node (:constructor make-node (left right)))
  left
  right)

(defun build-tree (depth)
  (declare (type fixnum depth))
  (if (<= depth 0)
      (make-node nil nil)
      (make-node (build-tree (1- depth))
                 (build-tree (1- depth)))))

(defun check-tree (tree)
  (declare (type node tree))
  (let ((l (node-left tree)))
    (if (null l)
        1
        (+ 1
           (the (unsigned-byte 64) (check-tree l))
           (the (unsigned-byte 64) (check-tree (node-right tree)))))))

(defun main ()
  (let* ((arg (second sb-ext:*posix-argv*))
         (n (if arg (parse-integer arg) 10))
         (min-depth 4)
         (max-depth (max (+ min-depth 2) n))
         (stretch-depth (1+ max-depth)))
    (declare (type fixnum n min-depth max-depth stretch-depth))
    (format t "stretch tree of depth ~d~c check: ~d~%"
            stretch-depth #\Tab (check-tree (build-tree stretch-depth)))
    (let ((long-lived (build-tree max-depth)))
      (loop for depth fixnum from min-depth to max-depth by 2 do
        (let ((iterations (ash 1 (+ (- max-depth depth) min-depth)))
              (total 0))
          (declare (type (unsigned-byte 64) iterations total))
          (dotimes (i iterations)
            (declare (ignore i))
            (incf total (check-tree (build-tree depth))))
          (format t "~d~c trees of depth ~d~c check: ~d~%"
                  iterations #\Tab depth #\Tab total)))
      (format t "long lived tree of depth ~d~c check: ~d~%"
              max-depth #\Tab (check-tree long-lived)))))

(main)
