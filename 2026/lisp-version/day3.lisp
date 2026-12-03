(load "../../tools/tools.lisp")

(defparameter *input* (read-file-by-line "../inputs/day3.input"))
(defparameter *input-demo* (read-file-by-line "../inputs/day3_demo.input"))

(defun parse-map (input)
  (gen-aoc-map input :ele-coops t :coop-ele t :line-op (lambda (l) (concatenate 'list l))))

(defun squarep (map left-up right-down)
  (if (or (= (first left-up) (first right-down))
          (= (second left-up) (second right-down))
          (<= (second right-down) (second left-up))
          (/= (- (second right-down) (second left-up))
              (- (first right-down) (first left-up))))
      (return-from squarep nil))
  
  (let ((left-down (list (first right-down) (second left-up)))
        (right-up (list (first left-up) (second right-down))))
    
    (and (equal #\# (gethash left-down (amap-coop-ele map)))
         (equal #\# (gethash right-up (amap-coop-ele map))))))

(defun squarep-2 (map a b)
  (if (<= (second b) (second a))
      (return-from squarep-2 nil))
  
  (let* ((offset-0 (- (first b) (first a)))
         (offset-1 (- (second b) (second a)))
         (c (list (+ (first b) offset-1) (- (second b) offset-0)))
         (d (list (- (first c) offset-0) (- (second c) offset-1))))
    (and (equal #\# (gethash c (amap-coop-ele map)))
         (equal #\# (gethash d (amap-coop-ele map))))
    ))

(defun day3 (input &optional part2)
  (let ((map (parse-map input))
        )
    (do* ((sharps-coop (get-aoc-map-coops-of-ele map #\#) (cdr sharps-coop))
          (this (car sharps-coop) (car sharps-coop))
          (res 0))
         ((not this) res)
      (incf res
            (loop for c in (cdr sharps-coop)
                  sum (if (funcall (if part2 #'squarep-2 #'squarep) map this c)
                          1
                          0))))))
