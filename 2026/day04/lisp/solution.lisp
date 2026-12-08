; Run: sbcl --script solution.lisp

(declaim (optimize (speed 2) (safety 1)))

(defun read-lines (path)
  "Return the non-empty lines of PATH as a list of simple strings."
  (with-open-file (stream path)
    (loop for line = (read-line stream nil)
          while line
          unless (zerop (length line))
            collect (coerce line 'simple-string))))

(defun consistent-period-p (barcode period)
  "True when every known color in BARCODE agrees with the others in its residue class mod PERIOD."
  (declare (simple-string barcode) (fixnum period))
  (let ((slots (make-array period :element-type 'character :initial-element #\?))
        (residue 0))
    (declare (fixnum residue))
    (dotimes (i (length barcode) t)
      (let ((color (schar barcode i))
            (seen (aref slots residue)))
        (unless (char= color #\?)
          (if (char= seen #\?)
              (setf (aref slots residue) color)
              (unless (char= seen color)
                (return nil))))
        (incf residue)
        (when (= residue period)
          (setf residue 0))))))

(defun min-instructions (barcode)
  "Shortest repeating instruction list that reproduces BARCODE, wildcards allowed."
  (loop for period from 1 below (length barcode)
        when (consistent-period-p barcode period)
          return period
        finally (return (max 1 (length barcode)))))

(defun part1 (lines)
  (reduce #'+ lines :key #'min-instructions))

(defun part2 (lines)
  (min-instructions (coerce (apply #'concatenate 'string lines) 'simple-string)))

(defun main ()
  (let ((lines (read-lines "../input.txt")))
    (format t "Part 1: ~a~%" (part1 lines))
    (format t "Part 2: ~a~%" (part2 lines))))

(main)
