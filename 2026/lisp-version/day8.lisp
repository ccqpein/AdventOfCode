(load "../../tools/tools.lisp")

(defparameter *input* (read-file-by-line "../inputs/day8.input"))
(defparameter *input-demo* (read-file-by-line "../inputs/day8_demo.input"))

(defun password-expand (pw max-len)
  (do ((len (length pw) (+ len step))
       (step 0 (1+ step)))
      ((>= len max-len) pw)
    (setf pw (str:concat pw (reverse (subseq pw step (+ 1 step step)))))))

(defun day8 (seed pw-start pw-len)
  (subseq (password-expand seed (+ pw-start pw-len))
          (1- pw-start)
          (+ pw-start pw-len -1)))

(defun find-index (seed-len ind) ;; 1 start index
  (if (<= ind seed-len) (return-from find-index ind))
  (loop with len = seed-len
        for step upfrom 1
        if (<= ind (+ step len))
          return (find-index seed-len (+ step (- (+ step len) ind)))
        else
          do (incf len step)))

(defun day8-2 (seed pw-start pw-len)
  (concatenate 'string
               (loop for ind from pw-start below (+ pw-start pw-len)
                     collect (elt seed (1- (find-index (length seed) ind))))))

(day8-2 "abcde" 60 8)
(day8-2 "qkbfmvhp" 1453 16)
(day8-2 "abcde" (+ 100000000000000 60) 8)
(day8-2 "qkbfmvhp" (+ 100000000000000 1453) 16)
