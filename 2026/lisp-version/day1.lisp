(load "../../tools/tools.lisp")

(defparameter *input* (read-file-by-line "../inputs/day1.input"))
(defparameter *input-demo* (read-file-by-line "../inputs/day1_demo.input"))

(defun day1 (input &optional part2)
  (let ((freq (make-hash-table :test 'equal)))
    (dolist (x (mapcar #'parse-integer input))
      (incf (gethash x freq 0)))
    (apply #'* (mapcar #'car
                       (subseq
                        (sort (alexandria:hash-table-alist freq)
                              (if part2 #'< #'>) :key #'cdr)
                        0 3)))))
