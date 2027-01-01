(let ((tbl (make-array 256 :element-type '(unsigned-byte 8)))
      (in (sb-sys:make-fd-stream 0 :input t :element-type '(unsigned-byte 8) :buffering :full :auto-close nil))
      (out (sb-sys:make-fd-stream 1 :output t :element-type '(unsigned-byte 8) :buffering :full :auto-close nil))
      (seq (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
  (dotimes (i 256) (setf (aref tbl i) i))
  (loop for a across "ABCDGHKMNRSTUVWY" and b across "TVGHCDMKNYSAABWR" do
    (setf (aref tbl (char-code a)) (char-code b)
          (aref tbl (+ (char-code a) 32)) (char-code b)))
  (flet ((flush ()
           (loop for pos downfrom (length seq) above 0 by 60 do
             (loop for i from (1- pos) downto (max 0 (- pos 60)) do
               (write-byte (aref tbl (aref seq i)) out))
             (write-byte 10 out))
           (setf (fill-pointer seq) 0)))
    (loop with b = (read-byte in nil nil) and bol = t while b do
      (cond
        ((and bol (= b 62))
         (flush)
         (loop do (write-byte b out)
               until (or (= b 10) (= b 13))
               do (setf b (read-byte in nil nil))
               while b)
         (cond
           ((and b (= b 13))
            (let ((nb (read-byte in nil nil)))
              (if (and nb (= nb 10))
                  (progn (write-byte 10 out) (setf b (read-byte in nil nil)))
                  (setf b nb))))
           ((and b (= b 10))
            (setf b (read-byte in nil nil))))
         (setf bol t))
        ((or (= b 10) (= b 13))
         (setf bol t b (read-byte in nil nil)))
        (t
         (vector-push-extend b seq)
         (setf bol nil b (read-byte in nil nil)))))
    (flush)
    (finish-output out)))
