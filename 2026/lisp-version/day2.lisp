(load "../../tools/tools.lisp")

(defparameter *input* (read-file-by-line "../inputs/day2.input"))
(defparameter *input-demo* (read-file-by-line "../inputs/day2_demo.input"))

;;(defparameter *path* "roygbv")

;; (defun day2 (input)
;;   (let ((path (loop with cache = (make-hash-table :test 'equal)
;;                     for c across *path*
;;                     for ind from 0
;;                     do (setf (gethash c cache) ind)
;;                     finally (return cache))))
;;     ;;(format t "~a" (alexandria:hash-table-alist path))
;;     (loop with
;;           current = #\r
;;           and
;;             current-pos = 0
;;           for x across input
;;           for next-pos = (gethash x path)
;;           do (format t "next-pos: ~a~%" next-pos)
;;           sum (prog1 (cond ((> next-pos current-pos)
;;                             (- next-pos current-pos))
;;                            ((= next-pos current-pos)
;;                             6)
;;                            ((< next-pos current-pos)
;;                             (+ (- 5 current-pos) next-pos 1)))
;;                 (setf current-pos next-pos)
;;                 ))
;;     ))

(defparameter *path* "roygbv")

(let ((path (concatenate 'list *path*))
      (path-table (loop with cache = (make-hash-table :test 'equal)
                        for c across *path*
                        for ind from 0
                        do (setf (gethash c cache) ind)
                        finally (return cache))))
  
  (defun distance (this that)
    (let ((this-pos (gethash this path-table))
          (that-pos (gethash that path-table)))
      (cond ((> that-pos this-pos)
             (- that-pos this-pos))
            ((= that-pos this-pos)
             6)
            ((< that-pos this-pos)
             (+ (- 5 this-pos) that-pos 1)))))
  
  (defun max-dis-next (this)
    (let ((next-ind (mod (1- (gethash this path-table)) 6)))
      (nth next-ind path)))

  (defun cal-distance (re-ordered)
    (loop with this = #\r
          for c in re-ordered
          sum (if (char= this c)
                  6
                  (prog1 (distance this c) (setf this c))))))

(defun day2 (input)
  (do* ((start #\r (first comms))
        (comms (concatenate 'list input) (cdr comms))
        (comm (first comms) (first comms))
        (res 0))
       ((zerop (length comms)) res)
    (incf res (distance start comm))))

(defun day2-2 (input)
  (let ((counts (loop with table = (make-hash-table :test 'equal)
                      for c in (concatenate 'list input)
                      do (incf (gethash c table 0))
                      finally (return table)))
        (comm-rest (length input)))
    (do ((start #\r)
         res)
        ((zerop comm-rest) (cal-distance res))
      (if (/= 0 (gethash start counts))
          (setf res (append res (loop repeat (gethash start counts)
                                      collect start))
                comm-rest (- comm-rest (gethash start counts))
                (gethash start counts) 0)
          (loop with next = start
                for c = (max-dis-next next)
                if (and (gethash c counts)
                        (/= (gethash c counts) 0))
                  do (setf start c)
                  and do (return)
                else
                  do (setf next c))))))
