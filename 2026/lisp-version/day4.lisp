(load "../../tools/tools.lisp")

(defparameter *input* (read-file-by-line "../inputs/day4.input"))
(defparameter *input-demo* (read-file-by-line "../inputs/day4_demo.input"))

(defun check-one-col-code (codes)
  (loop with mark = 0
        and bucket = '()
        for c in (remove nil codes)
        if (and (char/= #\? c) (not (member c bucket)))
          do (incf mark)
          and do (push c bucket)
        when (= mark 2)
          do (return)
        finally (return t)))

(defun check (whole min-len)
  (loop with cl = (chunk-list whole min-len)
        for ind from 0 below (length (first cl))
        if (not (check-one-col-code (loop for l in cl collect (nth ind l))))
          return nil
        finally (return t)))

(defun day4 (input)
  (loop for line in input
        for ll = (concatenate 'list line)
        sum (loop for i from 1 to (length ll)
                  if (check ll i)
                    return i)))

(defun day4-2 (input)
  (loop with ll = (loop for line in input append (concatenate 'list line))
        return (loop for i from 1 to (length ll)
                     if (check ll i)
                       return i)))
