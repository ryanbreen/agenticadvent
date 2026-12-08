; Run: sbcl --script solution.lisp

(defun read-input ()
  "Return the seed, password start and password length from the input file."
  (with-open-file (stream "../input.txt")
    (flet ((field ()
             (let ((line (read-line stream)))
               (string-trim " " (subseq line (1+ (position #\: line)))))))
      (values (field)
              (parse-integer (field))
              (parse-integer (field))))))

(defun length-after (seed-length step)
  "Length of the string once STEP steps have been applied."
  (+ seed-length (/ (* step (1+ step)) 2)))

(defun step-containing (seed-length index)
  "Smallest step whose result is long enough to include INDEX."
  (let ((step (max 1 (- (isqrt (* 2 (- index seed-length))) 1))))
    (loop until (> (length-after seed-length step) index) do (incf step))
    (loop while (> (length-after seed-length (1- step)) index) do (decf step))
    step))

(defun letter-at (seed index)
  "Letter at the 0-based INDEX of the infinitely extended string."
  (let ((seed-length (length seed)))
    (loop while (>= index seed-length)
          do (let* ((step (step-containing seed-length index))
                    (offset (- index (length-after seed-length (1- step)))))
               ;; Step N copies indices N-1 .. 2N-2 reversed onto the end.
               (setf index (- (* 2 step) 2 offset))))
    (char seed index)))

(defun password (seed start size)
  "The SIZE letters beginning at the 1-based position START."
  (let ((result (make-string size)))
    (dotimes (i size result)
      (setf (char result i) (letter-at seed (+ start i -1))))))

(defun main ()
  "Main entry point."
  (multiple-value-bind (seed start size) (read-input)
    (format t "Part 1: ~a~%" (password seed start size))
    (format t "Part 2: ~a~%" (password seed (+ start 100000000000000) size))))

(main)
