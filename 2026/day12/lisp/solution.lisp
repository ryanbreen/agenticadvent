#!/usr/bin/env sbcl --script
;;;; Day 12: Workshop rooms, solved with hierarchical portal summaries.
;;;;
;;;; A block of rooms is summarised by the shortest distances between its
;;;; boundary doorways ("portals"), keyed by (side . index).  A block one
;;;; level up is a 19x19 grid of such blocks; Dijkstra over its sub-blocks
;;;; yields its own summary.  Only portals that connect to something stay
;;;; live, so every summary stays tiny however deep the recursion goes.

(defconstant +n+ 19 "Side of every room map, in cells and in rooms.")
(defconstant +levels+ 9 "Eight expansions plus the initial map.")
(defconstant +inf+ most-positive-fixnum)

;;; Input

(defun read-lines (path)
  (with-open-file (in path)
    (loop for line = (read-line in nil) while line collect line)))

(defun parse-rooms (lines)
  "Return a hash table: name -> (recursive-map . mundane-map), each a list of strings."
  (let ((rooms (make-hash-table)))
    (loop while lines
          do (let ((line (pop lines)))
               (when (and (> (length line) 5) (string= "Room " line :end2 5))
                 (let ((name (char line 6)))
                   (pop lines)
                   (let ((recursive (loop repeat +n+ collect (pop lines))))
                     (pop lines)
                     (let ((mundane (loop repeat +n+ collect (pop lines))))
                       (setf (gethash name rooms)
                             (cons recursive (coerce mundane 'vector)))))))))
    rooms))

;;; Level 0: a single mundane room

(defun bfs (grid start)
  "Distances from START (row . col) to every reachable open cell of GRID."
  (let ((dist (make-hash-table :test 'equal))
        (queue (list start)))
    (setf (gethash start dist) 0)
    (loop while queue
          do (let* ((cell (pop queue))
                    (d (gethash cell dist)))
               (loop for (dr dc) in '((1 0) (-1 0) (0 1) (0 -1))
                     for r = (+ (car cell) dr)
                     for c = (+ (cdr cell) dc)
                     for next = (cons r c)
                     when (and (< -1 r +n+) (< -1 c +n+)
                               (char= (char (aref grid r) c) #\.)
                               (not (gethash next dist)))
                       do (setf (gethash next dist) (1+ d))
                          (setf queue (nconc queue (list next))))))
    dist))

(defconstant +mid+ (floor +n+ 2))

(defparameter *doors*
  `((:left . (,+mid+ . 0)) (:right . (,+mid+ . ,(1- +n+)))
    (:top . (0 . ,+mid+)) (:bottom . (,(1- +n+) . ,+mid+)))
  "Door cell of each side of a mundane room.")

(defun room-summary (grid)
  "Summary table (from . to) -> distance between the doors of one room."
  (let ((summary (make-hash-table :test 'equal)))
    (loop for (from-side . from-cell) in *doors*
          for dist = (bfs grid from-cell)
          do (loop for (to-side . to-cell) in *doors*
                   for d = (gethash to-cell dist)
                   when (and d (plusp d))
                     do (setf (gethash (cons (cons from-side 0) (cons to-side 0))
                                       summary)
                              d)))
    summary))

;;; Priority queue (binary min-heap of (priority . item))

(defun heap-push (heap entry)
  (vector-push-extend entry heap)
  (loop with i = (1- (length heap))
        while (plusp i)
        do (let ((parent (floor (1- i) 2)))
             (when (<= (car (aref heap parent)) (car (aref heap i))) (return))
             (rotatef (aref heap parent) (aref heap i))
             (setf i parent))))

(defun heap-pop (heap)
  (let ((top (aref heap 0))
        (last (vector-pop heap))
        (n (length heap)))
    (when (plusp n)
      (setf (aref heap 0) last)
      (loop with i = 0
            do (let* ((l (+ (* 2 i) 1))
                      (r (+ l 1))
                      (m i))
                 (when (and (< l n) (< (car (aref heap l)) (car (aref heap m)))) (setf m l))
                 (when (and (< r n) (< (car (aref heap r)) (car (aref heap m)))) (setf m r))
                 (when (= m i) (return))
                 (rotatef (aref heap m) (aref heap i))
                 (setf i m))))
    top))

;;; Higher levels

(defun dijkstra (edges source)
  "Distances from SOURCE over EDGES, a hash table node -> list of (node . weight)."
  (let ((dist (make-hash-table :test 'equal))
        (heap (make-array 16 :adjustable t :fill-pointer 0)))
    (setf (gethash source dist) 0)
    (heap-push heap (cons 0 source))
    (loop while (plusp (length heap))
          do (destructuring-bind (d . node) (heap-pop heap)
               (when (= d (gethash node dist))
                 (loop for (next . w) in (gethash node edges)
                       for nd = (+ d w)
                       when (< nd (gethash next dist +inf+))
                         do (setf (gethash next dist) nd)
                            (heap-push heap (cons nd next))))))
    dist))

(defun portals (summary)
  "The live portals of SUMMARY."
  (let ((seen (make-hash-table :test 'equal)))
    (loop for (from . to) being the hash-keys of summary
          do (setf (gethash from seen) t (gethash to seen) t))
    (loop for p being the hash-keys of seen collect p)))

(defun add-edge (edges from to weight)
  (push (cons to weight) (gethash from edges)))

(defun build-edges (names summaries)
  "Graph over the sub-blocks in the NAMES grid; nodes are (row col side . index)."
  (let ((edges (make-hash-table :test 'equal)))
    (loop for row in names
          for r from 0
          do (loop for name across row
                   for c from 0
                   for summary = (gethash name summaries)
                   do (loop for (from . to) being the hash-keys of summary using (hash-value w)
                            do (add-edge edges (list* r c from) (list* r c to) w))
                      (flet ((link (side other r2 c2)
                               (when (and (< r2 +n+) (< c2 +n+))
                                 (let ((neighbour (portals (gethash (char (nth r2 names) c2) summaries))))
                                   (loop for (s . i) in (portals summary)
                                         when (and (eq s side)
                                                   (member (cons other i) neighbour :test #'equal))
                                           do (add-edge edges (list* r c s i) (list* r2 c2 other i) 1)
                                              (add-edge edges (list* r2 c2 other i) (list* r c s i) 1))))))
                        (link :right :left r (1+ c))
                        (link :bottom :top (1+ r) c))))
    edges))

(defun boundary-portal (r c side index span)
  "The portal of the whole block that sub-block (R, C)'s portal (SIDE . INDEX) is, or NIL."
  (let ((edge (1- +n+)))
    (case side
      (:left (and (zerop c) (cons :left (+ (* r span) index))))
      (:right (and (= c edge) (cons :right (+ (* r span) index))))
      (:top (and (zerop r) (cons :top (+ (* c span) index))))
      (:bottom (and (= r edge) (cons :bottom (+ (* c span) index)))))))

(defun block-summary (names summaries span)
  "Summary of the block whose map is NAMES, built from sub-block SUMMARIES of side SPAN."
  (let ((edges (build-edges names summaries))
        (result (make-hash-table :test 'equal))
        (entries '()))
    (loop for row in names
          for r from 0
          do (loop for name across row
                   for c from 0
                   do (loop for (side . index) in (portals (gethash name summaries))
                            for outer = (boundary-portal r c side index span)
                            when outer
                              do (push (cons (list* r c side index) outer) entries))))
    (loop for (node . from) in entries
          for dist = (dijkstra edges node)
          do (loop for (other . to) in entries
                   for d = (gethash other dist)
                   when (and d (plusp d))
                     do (setf (gethash (cons from to) result) d)))
    result))

;;; Puzzle

(defun part1 (rooms)
  (let ((summaries (make-hash-table))
        (span 1))
    (loop for name being the hash-keys of rooms using (hash-value room)
          do (setf (gethash name summaries) (room-summary (cdr room))))
    (loop repeat +levels+
          do (let ((next (make-hash-table)))
               (loop for name being the hash-keys of rooms using (hash-value room)
                     do (setf (gethash name next)
                              (block-summary (car room) summaries span)))
               (setf summaries next
                     span (* span +n+))))
    (loop for (from . to) being the hash-keys of (gethash #\T summaries)
            using (hash-value d)
          when (and (eq (car from) :left) (eq (car to) :right))
            minimize d)))

(defun part2 ()
  "The final star is claimed on the site; nothing to compute."
  0)

(defun main ()
  (let ((rooms (parse-rooms (read-lines "../input.txt"))))
    (format t "Part 1: ~A~%" (part1 rooms))
    (format t "Part 2: ~A~%" (part2))))

(main)
