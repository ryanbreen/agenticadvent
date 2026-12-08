; Run: sbcl --script solution.lisp

(defconstant +colors+ "roygbv")

(defun read-program ()
  "Return the robot program as a list of waypoint indices (0-5)."
  (with-open-file (stream "../input.txt")
    (loop for ch across (read-line stream)
          for index = (position ch +colors+)
          when index collect index)))

(defun distance (from to)
  "Distance from waypoint FROM to the next waypoint TO, from 1 to 6."
  (let ((d (mod (- to from) 6)))
    (if (zerop d) 6 d)))

(defun part1 (program)
  "Total distance travelled following PROGRAM in order."
  (loop for target in program
        for position = 0 then previous
        for previous = target
        sum (distance position target)))

(defun part2 (program)
  "Total distance when each step takes the furthest color still available."
  (let ((counts (make-array 6 :initial-element 0))
        (position 0)
        (total 0))
    (dolist (color program)
      (incf (aref counts color)))
    (dotimes (step (length program) total)
      (loop for d from 6 downto 1
            for color = (mod (+ position d) 6)
            when (plusp (aref counts color))
              do (decf (aref counts color))
                 (incf total d)
                 (setf position color)
                 (return)))))

(defun main ()
  (let ((program (read-program)))
    (format t "Part 1: ~a~%" (part1 program))
    (format t "Part 2: ~a~%" (part2 program))))

(main)
