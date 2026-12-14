; Run: sbcl --script solution.lisp

(defconstant +inf+ (expt 10 40))

(defstruct (insn (:constructor make-insn (reflect x cmp y)))
  reflect x cmp y)

(defun parse-line (line)
  "Parse one instruction line into an INSN."
  (let* ((words (loop with start = 0
                      for end = (position #\Space line :start start)
                      collect (subseq line start end)
                      while end do (setf start (1+ end))))
         (reflect (string/= (third words) "acc"))
         (x (parse-integer (if reflect (third words) (fifth words))))
         (cond-pos (position "if" words :test #'string=)))
    (make-insn reflect x
               (when cond-pos
                 (if (string= (nth (+ cond-pos 2) words) "<") :lt :gt))
               (when cond-pos
                 (parse-integer (nth (+ cond-pos 3) words))))))

(defun read-program ()
  "Read the instructions from ../input.txt."
  (with-open-file (stream "../input.txt")
    (loop for line = (read-line stream nil)
          while line
          unless (zerop (length line))
            collect (parse-line line))))

(defun holds-p (insn acc)
  (case (insn-cmp insn)
    (:lt (< acc (insn-y insn)))
    (:gt (> acc (insn-y insn)))
    (t t)))

(defun run (program acc)
  (dolist (insn program acc)
    (when (holds-p insn acc)
      (setf acc (if (insn-reflect insn)
                    (- (insn-x insn) acc)
                    (+ acc (insn-x insn)))))))

(defun part1 (program)
  (run program 2026))

;;; Interval sets: sorted lists of disjoint inclusive (lo . hi) conses.

(defun normalize (intervals)
  "Sort and merge overlapping or adjacent intervals."
  (let ((result '()))
    (dolist (iv (sort (copy-list intervals) #'< :key #'car) (nreverse result))
      (if (and result (<= (car iv) (1+ (cdar result))))
          (setf (cdar result) (max (cdar result) (cdr iv)))
          (push (cons (car iv) (cdr iv)) result)))))

(defun clip (intervals lo hi)
  "Intersect INTERVALS with [LO, HI]."
  (loop for (a . b) in intervals
        for l = (max a lo)
        for h = (min b hi)
        when (<= l h) collect (cons l h)))

(defun shift (intervals d)
  (loop for (a . b) in intervals collect (cons (+ a d) (+ b d))))

(defun reflect (intervals x)
  (loop for (a . b) in intervals collect (cons (- x b) (- x a))))

(defun preimage (insn s)
  "The set of accumulator values that INSN maps into the set S."
  (let ((moved (if (insn-reflect insn)
                   (reflect s (insn-x insn))
                   (shift s (- (insn-x insn))))))
    (let ((y (insn-y insn)))
      (ecase (insn-cmp insn)
        ((nil) (normalize moved))
        (:lt (normalize (append (clip moved (- +inf+) (1- y))
                                (clip s y +inf+))))
        (:gt (normalize (append (clip moved (1+ y) +inf+)
                                (clip s (- +inf+) y))))))))

(defun part2 (program)
  (let ((s (list (cons 2026 2026))))
    (dolist (insn (reverse program))
      (setf s (preimage insn s)))
    (loop for (a . b) in s sum (1+ (- b a)))))

(let ((program (read-program)))
  (format t "Part 1: ~d~%" (part1 program))
  (format t "Part 2: ~d~%" (part2 program)))
