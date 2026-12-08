; Run: sbcl --script solution.lisp
;
; Every instruction is a linear equation over the locations (one per axis):
;   A is at p          ->  A = p
;   A is d from B      ->  A - B = d
;   A is between B, C  ->  2A - B - C = 0
; Gauss-Jordan elimination over exact rationals finds every location the
; instructions pin down, including ones that only resolve jointly.

(defun split (string separator)
  "Split STRING on the character SEPARATOR."
  (loop for start = 0 then (1+ end)
        for end = (position separator string :start start)
        collect (subseq string start end)
        while end))

(defun parse-point (string)
  "Parse \"X,Y\" into a list (x y)."
  (mapcar #'parse-integer (split string #\,)))

(defun parse-line (line)
  "Return (terms x y), where TERMS is an alist of (name . coefficient)."
  (destructuring-bind (name is kind &optional arg1 arg2 arg3) (split line #\Space)
    (declare (ignore is))
    (cond ((string= kind "at")
           (cons `((,name . 1)) (parse-point arg1)))
          ((string= kind "between")
           (cons `((,name . 2) (,arg1 . -1) (,arg3 . -1)) '(0 0)))
          (t
           (cons `((,name . 1) (,arg2 . -1)) (parse-point kind))))))

(defun read-equations ()
  (with-open-file (stream "../input.txt")
    (loop for line = (read-line stream nil)
          while line
          unless (zerop (length line)) collect (parse-line line))))

(defun build-matrix (equations index)
  "Dense augmented matrix: one column per location, then the x and y values."
  (let* ((n (hash-table-count index))
         (matrix (make-array (length equations))))
    (loop for (terms x y) in equations
          for i from 0
          do (let ((row (make-array (+ n 2) :initial-element 0)))
               (loop for (name . coefficient) in terms
                     do (incf (svref row (gethash name index)) coefficient))
               (setf (svref row n) x
                     (svref row (1+ n)) y
                     (svref matrix i) row)))
    matrix))

(defun eliminate (matrix n)
  "Reduce MATRIX to reduced row echelon form. Return the pivot row of each column."
  (let ((pivot-row (make-array n :initial-element nil))
        (next 0))
    (dotimes (col n)
      (let ((found (position-if-not #'zerop matrix :start next
                                    :key (lambda (row) (svref row col)))))
        (when found
          (rotatef (svref matrix next) (svref matrix found))
          (let* ((pivot (svref matrix next))
                 (scale (svref pivot col)))
            (loop for k from col below (+ n 2) do (setf (svref pivot k) (/ (svref pivot k) scale)))
            (dotimes (r (length matrix))
              (let ((factor (svref (svref matrix r) col)))
                (unless (or (= r next) (zerop factor))
                  (let ((row (svref matrix r)))
                    (loop for k from col below (+ n 2)
                          do (decf (svref row k) (* factor (svref pivot k)))))))))
          (setf (svref pivot-row col) next)
          (incf next))))
    pivot-row))

(defun make-locator (equations)
  "Return a function mapping a location name to (x y), or NIL if undetermined."
  (let ((index (make-hash-table :test #'equal)))
    (dolist (equation equations)
      (dolist (term (first equation))
        (unless (gethash (car term) index)
          (setf (gethash (car term) index) (hash-table-count index)))))
    (let* ((n (hash-table-count index))
           (matrix (build-matrix equations index))
           (pivot-row (eliminate matrix n)))
      (lambda (name)
        (let* ((col (gethash name index))
               (r (and col (svref pivot-row col)))
               (row (and r (svref matrix r))))
          (when (and row (loop for k below n always (or (= k col) (zerop (svref row k)))))
            (list (svref row n) (svref row (1+ n)))))))))

(defun format-point (point)
  (format nil "~{~d~^,~}" point))

(defun main ()
  (let ((locate (make-locator (read-equations))))
    (format t "Part 1: ~a~%" (format-point (funcall locate "SHOVEL")))
    (format t "Part 2: ~a~%" (format-point (funcall locate "X")))))

(main)
