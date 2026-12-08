; Run: sbcl --script solution.lisp

(defun read-ids (path)
  "Return the list of integer IDs, one per non-blank line of PATH."
  (with-open-file (stream path)
    (loop for line = (read-line stream nil)
          while line
          for trimmed = (string-trim " 	" line)
          unless (string= trimmed "")
            collect (parse-integer trimmed))))

(defun count-ids (ids)
  "Return an alist of (id . count) for IDS."
  (let ((counts (make-hash-table)))
    (dolist (id ids)
      (incf (gethash id counts 0)))
    (loop for id being the hash-keys of counts using (hash-value n)
          collect (cons id n))))

(defun product-of-extremes (counts predicate)
  "Multiply the three IDs whose counts come first when sorted by PREDICATE."
  (let ((sorted (sort (copy-list counts) predicate :key #'cdr)))
    (reduce #'* (subseq sorted 0 3) :key #'car)))

(let ((counts (count-ids (read-ids "../input.txt"))))
  (format t "Part 1: ~D~%" (product-of-extremes counts #'>))
  (format t "Part 2: ~D~%" (product-of-extremes counts #'<)))
