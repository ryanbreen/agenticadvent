; Run: sbcl --script solution.lisp

(defun split-on (char string)
  "Split STRING on CHAR into a list of substrings."
  (loop for start = 0 then (1+ end)
        for end = (position char string :start start)
        collect (subseq string start end)
        while end))

(defun read-graph ()
  "Read the manual and return a vector mapping each light ID to its neighbours."
  (let ((edges '())
        (max-id 0))
    (with-open-file (stream "../input.txt")
      (loop for line = (read-line stream nil)
            while line
            when (plusp (length line))
              do (let* ((parts (split-on #\- line))
                        (from (parse-integer (first parts))))
                   (dolist (field (split-on #\, (second parts)))
                     (let ((to (parse-integer field)))
                       (push (cons from to) edges)
                       (setf max-id (max max-id from to)))))))
    (let ((graph (make-array (1+ max-id) :initial-element nil)))
      (loop for (a . b) in edges
            do (pushnew b (aref graph a))
               (pushnew a (aref graph b)))
      graph)))

(defun distances-from (graph start)
  "Breadth-first distances from START; unreachable lights stay -1."
  (let ((dist (make-array (length graph) :initial-element -1))
        (queue (make-array (length graph) :fill-pointer 0))
        (head 0))
    (setf (aref dist start) 0)
    (vector-push start queue)
    (loop while (< head (length queue))
          do (let ((node (aref queue head)))
               (incf head)
               (dolist (next (aref graph node))
                 (when (minusp (aref dist next))
                   (setf (aref dist next) (1+ (aref dist node)))
                   (vector-push next queue)))))
    dist))

(defun lights (graph)
  "All light IDs present in GRAPH."
  (loop for id from 0 below (length graph)
        when (aref graph id) collect id))

(defun corners (graph)
  "The lights with exactly two wires."
  (remove-if-not (lambda (id) (= (length (aref graph id)) 2)) (lights graph)))

(defun make-frame (graph)
  "Return a function mapping a light ID to local grid coordinates (x y),
with one corner at the origin and an adjacent corner on the x axis."
  (let* ((side (isqrt (length (lights graph))))
         (span (1- side))
         (origin (first (corners graph)))
         (from-origin (distances-from graph origin))
         (neighbour (find span (corners graph) :key (lambda (id) (aref from-origin id))))
         (from-neighbour (distances-from graph neighbour)))
    (values (lambda (id)
              (let* ((x (/ (+ (- (aref from-origin id) (aref from-neighbour id)) span) 2))
                     (y (- (aref from-origin id) x)))
                (list x y)))
            span)))

(defun part1 (graph frame span)
  "ID of the light at the centre of the grid."
  (let ((middle (/ span 2)))
    (find-if (lambda (id) (equal (funcall frame id) (list middle middle)))
             (lights graph))))

(defun solve-axes (local targets)
  "Solve target = origin + x*a + y*b from three correspondences.
Return a function mapping local (x y) to target coordinates."
  (destructuring-bind ((x1 y1) (x2 y2) (x3 y3)) local
    (let ((dx2 (- x2 x1)) (dy2 (- y2 y1))
          (dx3 (- x3 x1)) (dy3 (- y3 y1)))
      (let ((det (- (* dx2 dy3) (* dx3 dy2))))
        (flet ((axis (c1 c2 c3)
                 (let ((r2 (- c2 c1)) (r3 (- c3 c1)))
                   (let ((a (/ (- (* r2 dy3) (* r3 dy2)) det))
                         (b (/ (- (* dx2 r3) (* dx3 r2)) det)))
                     (lambda (x y) (+ c1 (* a (- x x1)) (* b (- y y1))))))))
          (let ((fx (apply #'axis (mapcar #'first targets)))
                (fy (apply #'axis (mapcar #'second targets))))
            (lambda (x y) (list (funcall fx x y) (funcall fy x y)))))))))

(defun part2 (frame)
  "Coordinates of light 2026 once lights 1, 2 and 3 are pinned down."
  (let* ((transform (solve-axes (mapcar frame '(1 2 3))
                                '((47 30) (29 59) (56 35))))
         (point (apply transform (funcall frame 2026))))
    (format nil "~{~a~^,~}" point)))

(defun main ()
  "Main entry point."
  (let ((graph (read-graph)))
    (multiple-value-bind (frame span) (make-frame graph)
      (format t "Part 1: ~a~%" (part1 graph frame span))
      (format t "Part 2: ~a~%" (part2 frame)))))

(main)
