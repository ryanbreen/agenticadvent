;;; Run: sbcl --script solution.lisp
;;;
;;; Every open tile has four edges (up, right, down, left) that are on, off or
;;; unknown.  A finished board has exactly two edges on per tile and forms one
;;; loop.  Constraint propagation fixes forced edges; depth-first search
;;; covers whatever propagation leaves open.

(declaim (optimize (speed 2) (safety 1)))

(deftype edge-vector () '(simple-array fixnum (*)))

(defconstant +unknown+ -1)
(defconstant +off+ 0)
(defconstant +on+ 1)

(defparameter *steps* #((-1 . 0) (0 . 1) (1 . 0) (0 . -1))
  "Row/column offsets for up, right, down, left.")

(defparameter *shapes*
  '((#\| 2 (0 2)) (#\- 3 (1 3)) (#\F 5 (2 1))
    (#\7 7 (2 3)) (#\L 11 (0 1)) (#\J 13 (0 3)))
  "Each shape: character, print cost and the directions it connects.")

(defun direction-mask (directions)
  (reduce #'logior directions :key (lambda (d) (ash 1 d))))

(defun shape-cost (mask)
  (loop for (nil cost directions) in *shapes*
        when (= mask (direction-mask directions)) return cost))

(defstruct (board (:constructor %make-board))
  rows
  (width 0 :type fixnum)
  (tiles 0 :type fixnum)
  (neighbor nil :type edge-vector)
  (state nil :type edge-vector)
  (far-end nil :type edge-vector)
  (edges-on 0 :type fixnum)
  (trail '())
  (pending '()))

(defun read-input ()
  (with-open-file (stream "../input.txt")
    (coerce (loop for line = (read-line stream nil)
                  while line
                  unless (string= line "") collect line)
            'vector)))

(defun make-board (rows)
  (let* ((height (length rows))
         (width (length (aref rows 0)))
         (size (* height width))
         (neighbor (make-array (* 4 size) :element-type 'fixnum :initial-element -1))
         (state (make-array (* 4 size) :element-type 'fixnum :initial-element +off+))
         (tiles 0))
    (flet ((open-p (r c)
             (and (< -1 r height) (< -1 c width)
                  (char/= (char (aref rows r) c) #\#))))
      (dotimes (r height)
        (dotimes (c width)
          (when (open-p r c)
            (incf tiles)
            (dotimes (d 4)
              (destructuring-bind (dr . dc) (aref *steps* d)
                (when (open-p (+ r dr) (+ c dc))
                  (let ((slot (+ (* 4 (+ (* r width) c)) d)))
                    (setf (aref neighbor slot) (+ (* (+ r dr) width) c dc)
                          (aref state slot) +unknown+)))))))))
    (%make-board :rows rows :width width :tiles tiles :neighbor neighbor
                 :state state :far-end (coerce (loop for i below size collect i)
                                               'edge-vector))))

(defun contradiction ()
  (throw 'contradiction nil))

(defun join (board u v)
  "Record the edge u-v in the path-endpoint table; closing a loop early fails."
  (let* ((far-end (board-far-end board))
         (a (aref far-end u))
         (b (aref far-end v))
         (closing (= a v)))
    (incf (board-edges-on board))
    (push (list :join a b (aref far-end a) (aref far-end b) closing)
          (board-trail board))
    (cond ((not closing)
           (setf (aref far-end a) b
                 (aref far-end b) a))
          ((/= (board-edges-on board) (board-tiles board))
           (contradiction)))))

(defun set-edge (board i d value)
  (let* ((state (board-state board))
         (slot (+ (* 4 i) d))
         (current (aref state slot)))
    (unless (= current value)
      (unless (= current +unknown+)
        (contradiction))
      (let* ((j (aref (board-neighbor board) slot))
             (back (+ (* 4 j) (mod (+ d 2) 4))))
        (setf (aref state slot) value
              (aref state back) value)
        (push (list :edge slot back) (board-trail board))
        (when (= value +on+)
          (join board i j))
        (push i (board-pending board))
        (push j (board-pending board))))))

(defun undo-to (board mark)
  (setf (board-pending board) '())
  (loop until (eq (board-trail board) mark)
        do (destructuring-bind (kind . data) (pop (board-trail board))
             (ecase kind
               (:edge (setf (aref (board-state board) (first data)) +unknown+
                            (aref (board-state board) (second data)) +unknown+))
               (:join (destructuring-bind (a b old-a old-b closing) data
                        (decf (board-edges-on board))
                        (unless closing
                          (setf (aref (board-far-end board) a) old-a
                                (aref (board-far-end board) b) old-b))))))))

(defun count-edges (board i value)
  (loop for d below 4
        count (= value (aref (board-state board) (+ (* 4 i) d)))))

(defun propagate (board)
  (loop while (board-pending board)
        do (let* ((i (pop (board-pending board)))
                  (on (count-edges board i +on+))
                  (unknown (count-edges board i +unknown+)))
             (when (or (> on 2) (< (+ on unknown) 2))
               (contradiction))
             (when (and (plusp unknown) (or (= on 2) (= (+ on unknown) 2)))
               (let ((value (if (= on 2) +off+ +on+)))
                 (dotimes (d 4)
                   (when (= +unknown+ (aref (board-state board) (+ (* 4 i) d)))
                     (set-edge board i d value))))))))

(defun open-tiles (board)
  "Indexes of all non-obstruction tiles."
  (let ((width (board-width board)))
    (loop for r below (length (board-rows board))
          nconc (loop for c below width
                      when (char/= #\# (char (aref (board-rows board) r) c))
                        collect (+ (* r width) c)))))

(defun seed (board)
  "Apply the shapes already printed on the board, then propagate."
  (let ((width (board-width board)))
    (dolist (i (open-tiles board))
      (let ((shape (assoc (char (aref (board-rows board) (floor i width))
                                (mod i width))
                          *shapes*)))
        (when shape
          (dotimes (d 4)
            (set-edge board i d (if (member d (third shape)) +on+ +off+))))
        (push i (board-pending board)))))
  (propagate board))

(defun total (board)
  "Print time of every tile whose two connections are known."
  (let ((width (board-width board)))
    (loop for i in (open-tiles board)
          for mask = (loop for d below 4
                           when (= +on+ (aref (board-state board) (+ (* 4 i) d)))
                             sum (ash 1 d))
          for cost = (shape-cost mask)
          when cost
            sum (* cost (+ 1 (floor i width) (* 1000 (mod i width)))))))

(defun next-choice (board)
  "An undecided edge on the most constrained tile, or NIL when none remain."
  (let (best best-key)
    (dolist (i (open-tiles board))
      (let ((unknown (count-edges board i +unknown+)))
        (when (plusp unknown)
          (let ((key (- (* 8 unknown) (count-edges board i +on+))))
            (when (or (null best-key) (< key best-key))
              (setf best i best-key key))))))
    (when best
      (cons best (position +unknown+ (board-state board)
                           :start (* 4 best) :end (+ (* 4 best) 4))))))

(defun solve (board)
  "Depth-first search for the loop; returns its print time or NIL."
  (let ((choice (next-choice board)))
    (if (null choice)
        (and (= (board-edges-on board) (board-tiles board)) (total board))
        (destructuring-bind (i . slot) choice
          (let ((d (- slot (* 4 i)))
                (mark (board-trail board)))
            (dolist (value (list +on+ +off+))
              (let ((result (catch 'contradiction
                              (set-edge board i d value)
                              (propagate board)
                              (solve board))))
                (undo-to board mark)
                (when result (return result)))))))))

(defun main ()
  (let ((board (make-board (read-input))))
    (seed board)
    (format t "Part 1: ~a~%" (total board))
    (format t "Part 2: ~a~%" (solve board))))

(main)
