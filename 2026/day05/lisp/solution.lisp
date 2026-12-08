; Run: sbcl --script solution.lisp

(defconstant +max-value+ 9999
  "Largest value a four-digit screen can display.")

(defun split-words (line)
  "Split LINE on spaces into a list of strings."
  (loop with start = 0
        for end = (position #\Space line :start start)
        for word = (subseq line start end)
        unless (string= word "") collect word
        while end
        do (setf start (1+ end))))

(defun replace-digits (value from to)
  "Replace every occurrence of the digit string FROM in VALUE with TO."
  (let ((text (format nil "~d" value))
        (out (make-string-output-stream))
        (n (length from)))
    (loop with i = 0
          while (< i (length text))
          do (if (and (<= (+ i n) (length text))
                      (string= from text :start2 i :end2 (+ i n)))
                 (progn (write-string to out) (incf i n))
                 (progn (write-char (char text i) out) (incf i))))
    (parse-integer (get-output-stream-string out))))

(defun parse-button (word)
  "Turn a button label such as \"[*8]\" into a function from value to value."
  (let* ((label (subseq word 1 (1- (length word))))
         (arrow (search "->" label)))
    (cond
      ((string= label "oct")
       (lambda (v) (parse-integer (format nil "~o" v))))
      ((string= label "bksp")
       (lambda (v) (floor v 10)))
      (arrow
       (let ((from (subseq label 0 arrow))
             (to (subseq label (+ arrow 2))))
         (lambda (v) (replace-digits v from to))))
      ((char= (char label 0) #\*)
       (let ((a (parse-integer label :start 1)))
         (lambda (v) (* v a))))
      ((char= (char label 0) #\/)
       (let ((a (parse-integer label :start 1)))
         (lambda (v) (floor v a))))
      (t
       (let ((a (parse-integer label)))
         (lambda (v)
           (if (zerop v)
               a
               (parse-integer (format nil "~d~d" v a)))))))))

(defun read-buttons ()
  "Read the puzzle input and return the list of button functions."
  (with-open-file (stream "../input.txt")
    (mapcar #'parse-button (split-words (read-line stream)))))

(defun part1 (buttons)
  "Sum of the distinct values reachable in at most three presses."
  (let ((seen (make-hash-table))
        (frontier '(0)))
    (setf (gethash 0 seen) t)
    (dotimes (step 3)
      (let ((next '()))
        (dolist (v frontier)
          (dolist (button buttons)
            (let ((w (funcall button v)))
              (unless (gethash w seen)
                (setf (gethash w seen) t)
                (push w next)))))
        (setf frontier next)))
    (loop for v being the hash-keys of seen sum v)))

(defun part2 (buttons)
  "Sum of every value reachable on a four-digit screen."
  (let ((seen (make-array (1+ +max-value+) :element-type 'bit :initial-element 0))
        (stack '(0)))
    (setf (sbit seen 0) 1)
    (loop while stack
          do (let ((v (pop stack)))
               (dolist (button buttons)
                 (let ((w (funcall button v)))
                   (when (and (<= w +max-value+) (zerop (sbit seen w)))
                     (setf (sbit seen w) 1)
                     (push w stack))))))
    (loop for v from 0 to +max-value+
          when (= 1 (sbit seen v)) sum v)))

(defun main ()
  "Main entry point."
  (let ((buttons (read-buttons)))
    (format t "Part 1: ~a~%" (part1 buttons))
    (format t "Part 2: ~a~%" (part2 buttons))))

(main)
