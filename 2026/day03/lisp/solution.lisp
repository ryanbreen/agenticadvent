; Run: sbcl --script solution.lisp

(defun read-grid ()
  "Read ../input.txt into a simple-vector of strings, skipping blank lines."
  (with-open-file (stream "../input.txt")
    (coerce (loop for line = (read-line stream nil)
                  while line
                  unless (zerop (length line)) collect line)
            'simple-vector)))

(defun tree-p (grid x y)
  "True when (x, y) is inside the grid and holds a tree."
  (and (< -1 y (length grid))
       (< -1 x (length (svref grid y)))
       (char= #\# (char (svref grid y) x))))

(defun tree-list (grid)
  "List of (x . y) coordinates of every tree."
  (loop for y from 0 below (length grid)
        nconc (loop for x from 0 below (length (svref grid y))
                    when (tree-p grid x y) collect (cons x y))))

(defun count-squares (grid trees rotated)
  "Count squares with tree corners.  Each square is counted once, via the one
edge vector (a, b) of it with a > 0 and b >= 0.  Unless ROTATED, only b = 0."
  (let ((count 0))
    (loop for (px . py) in trees
          do (loop for (qx . qy) in trees
                   for a = (- qx px)
                   for b = (- qy py)
                   when (and (> a 0) (>= b 0) (or rotated (zerop b))
                             (tree-p grid (- px b) (+ py a))
                             (tree-p grid (- qx b) (+ qy a)))
                     do (incf count)))
    count))

(defun main ()
  (let* ((grid (read-grid))
         (trees (tree-list grid)))
    (format t "Part 1: ~a~%" (count-squares grid trees nil))
    (format t "Part 2: ~a~%" (count-squares grid trees t))))

(main)
