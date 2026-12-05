(load "../../tools/tools.lisp")

;; [6] [*8] [9] [oct] [bksp] [*9] [/3] [0->5] [1->9]

(defun p6 (n)
  (+ 6 (* 10 n)))

(defun p*8 (n) (* 8 n))

(defun p9 (n) (+ 9 (* 10 n)))

(defun poct (n)
  (parse-integer (format nil "~O" n)))

(defun pbksp (n)
  (floor (/ n 10)))

(defun p*9 (n) (* 9 n))

(defun p/3 (n) (floor (/ n 3)))
(defun p/2 (n) (floor (/ n 2)))

(defun p0-5 (n)
  (parse-integer
   (str:replace-all
    "0" "5" 
    (format nil "~a" n))))

(defun p1-9 (n)
  (parse-integer
   (str:replace-all
    "1" "9" 
    (format nil "~a" n))))


(let ((buttons (list #'p6 #'p*8 #'p9 #'poct #'pbksp #'p*9 #'p/3 #'p0-5 #'p1-9))
      ;;(buttons (list #'p9 #'poct #'pbksp #'p*9 #'p/2 #'p1-9)) ;; example
      )
  (defun day5 ()
    (let ((set (make-hash-set)))
      (loop for res = 0
            for x in buttons
            do (loop for y in buttons
                     do (loop for z in buttons
                              do (set-insert set (funcall z (funcall y (funcall x res)))))))
      (apply #'+ (set-to-list set))))
  
  (defun press (n set)
    (loop for b in buttons
          for v = (funcall b n)
          if (and (/= n v) (< v 10000))
            do (set-insert set n)
            and do (press v set)))

  (defun press-2 (bucket set)
    (let ((new-bucket (loop for n in bucket
                            append (loop for b in buttons
                                         collect (funcall b n)))))
      (setf new-bucket
            (loop for n in new-bucket
                  if (and (not (set-get set n)) (< n 10000))
                    do (set-insert set n)
                    and collect n))
      (if (= 0 (length new-bucket)) (return-from press-2 nil))
      (press-2 new-bucket set)))
  
  (defun day5-2 ()
    (let ((s (make-hash-set)))
      ;;(press 0 s)
      (set-insert s 0)
      (press-2 '(0) s)
      (apply #'+ (set-to-list s))
      )))
