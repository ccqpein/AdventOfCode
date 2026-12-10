(load "../../tools/tools.lisp")

(defparameter *input* (read-file-by-line "../inputs/day11.input"))
(defparameter *input-demo* (read-file-by-line "../inputs/day11_demo.input"))


(defun parse-input (input)
  (loop for line in input
        collect (str:match line
                  (("acc = acc \\+ " x " if acc < " a)
                   (lambda (acc)
                     (if (< acc (parse-integer a))
                         (+ acc (parse-integer x))
                         acc)))
                  (("acc = acc \\+ " x " if acc > " a)
                   (lambda (acc)
                     (if (> acc (parse-integer a))
                         (+ acc (parse-integer x))
                         acc)))
                  (("acc = " "acc" " \\+ " x)
                   (lambda (acc)
                     (+ acc (parse-integer x))))
                  (("acc = " x " - acc if acc > " a)
                   (lambda (acc)
                     (if (> acc (parse-integer a))
                         (- (parse-integer x) acc)
                         acc)))
                  (("acc = " x " - acc if acc " "< " a)
                   (lambda (acc)
                     (if (< acc (parse-integer a))
                         (- (parse-integer x) acc)
                         acc)))
                  (("acc = " x " - acc")
                   (lambda (acc)
                     (- (parse-integer x) acc)))
                  (t (error "line error: ~a~%" line)))))

(defun day11 (input)
  (loop with acc = 2026
        for f in (parse-input input)
        do (setf acc (funcall f acc))
        finally (return acc)))

(defun day11-2 (input)
  (loop for x from 0 to 1000000
        sum (loop with acc = x
                  for f in (parse-input input)
                  do (setf acc (funcall f acc))
                  finally (return (if (= acc 2026) 1 0)))))
