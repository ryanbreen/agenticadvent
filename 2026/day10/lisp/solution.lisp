; Run: sbcl --script solution.lisp

(declaim (optimize (speed 2) (safety 1)))

(defstruct (region (:constructor make-region (width cells)))
  (width 0 :type fixnum)
  (cells nil :type simple-string))

(defun split-regions (lines)
  "Group LINES into lists of rows separated by blank lines."
  (let ((regions '()) (current '()))
    (dolist (line lines)
      (if (string= (string-trim " " line) "")
          (when current (push (nreverse current) regions) (setf current '()))
          (push line current)))
    (when current (push (nreverse current) regions))
    (nreverse regions)))

(defun parse-region (rows)
  (make-region (length (first rows))
               (coerce (apply #'concatenate 'string rows) 'simple-string)))

(defun read-regions (path)
  (with-open-file (in path)
    (mapcar #'parse-region
            (split-regions (loop for line = (read-line in nil) while line collect line)))))

(defun positions (region char)
  (loop for c across (region-cells region)
        for i fixnum from 0
        when (char= c char) collect i))

(defun open-p (region i)
  (char/= (schar (region-cells region) i) #\#))

(defun offsets (region)
  (let ((w (region-width region))) (list (- w) w -1 1)))

(defun distances (region start)
  "Shortest path length from START to every open cell (nil when unreachable)."
  (let ((dist (make-array (length (region-cells region)) :initial-element nil))
        (queue (list start))
        (steps (offsets region)))
    (setf (aref dist start) 0)
    (loop while queue
          do (let ((next '()))
               (dolist (p queue)
                 (dolist (d steps)
                   (let ((q (+ p d)))
                     (when (and (open-p region q) (null (aref dist q)))
                       (setf (aref dist q) (1+ (aref dist p)))
                       (push q next)))))
               (setf queue next)))
    dist))

(defun assignment-cost (region)
  "Cheapest way to send every robot to its own shelter, by bitmask DP."
  (let* ((robots (positions region #\@))
         (shelters (coerce (positions region #\S) 'vector))
         (n (length shelters))
         (best (make-array (ash 1 n) :initial-element nil)))
    (setf (aref best 0) 0)
    (dolist (robot robots)
      (let ((dist (distances region robot))
            (next (make-array (ash 1 n) :initial-element nil)))
        (dotimes (mask (ash 1 n))
          (let ((base (aref best mask)))
            (when base
              (dotimes (s n)
                (let ((d (aref dist (aref shelters s))))
                  (when (and d (not (logbitp s mask)))
                    (let ((m (logior mask (ash 1 s))) (c (+ base d)))
                      (when (or (null (aref next m)) (< c (aref next m)))
                        (setf (aref next m) c)))))))))
        (setf best next)))
    (aref best (1- (ash 1 n)))))

(defun state-string (cells)
  "Canonical key: robot cell indices as characters, sorted."
  (sort (map 'simple-string #'code-char cells) #'char<))

(defun broadcast-step (region state offset)
  "Move every robot by OFFSET where it is free to; return the new state."
  (let ((cells (region-cells region)))
    (state-string
     (map 'list
          (lambda (ch)
            (let* ((p (char-code ch)) (q (+ p offset)))
              (if (and (char/= (schar cells q) #\#) (not (find (code-char q) state)))
                  q
                  p)))
          state))))

(defun shelter-distances (region)
  "Distance from every cell to its nearest shelter."
  (let ((best (make-array (length (region-cells region)) :initial-element most-positive-fixnum)))
    (dolist (s (positions region #\S) best)
      (let ((dist (distances region s)))
        (dotimes (i (length best))
          (when (aref dist i) (setf (aref best i) (min (aref best i) (aref dist i)))))))))

(defun broadcast-cost (region)
  "Fewest broadcast instructions that leave every robot on a shelter (A*)."
  (let* ((h (shelter-distances region))
         (steps (offsets region))
         (start (state-string (positions region #\@)))
         (best (make-hash-table :test 'equal))
         (buckets (make-array 1 :adjustable t :fill-pointer 1 :initial-element nil)))
    (flet ((estimate (state) (reduce #'max state :key (lambda (c) (aref h (char-code c)))))
           (push-node (f node)
             (loop while (>= f (length buckets)) do (vector-push-extend nil buckets))
             (push node (aref buckets f))))
      (setf (gethash start best) 0)
      (push-node (estimate start) (cons start 0))
      (loop for f from 0
            while (< f (length buckets))
            do (loop while (aref buckets f)
                     do (destructuring-bind (state . g) (pop (aref buckets f))
                          (when (= g (gethash state best))
                            (when (zerop (estimate state)) (return-from broadcast-cost g))
                            (dolist (d steps)
                              (let* ((new (broadcast-step region state d))
                                     (known (gethash new best)))
                                (when (or (null known) (< (1+ g) known))
                                  (setf (gethash new best) (1+ g))
                                  (push-node (+ g 1 (estimate new)) (cons new (1+ g)))))))))))))

(defun main ()
  (let ((regions (read-regions "../input.txt")))
    (format t "Part 1: ~D~%" (reduce #'* regions :key #'assignment-cost))
    (format t "Part 2: ~D~%" (reduce #'* regions :key #'broadcast-cost))))

(main)
