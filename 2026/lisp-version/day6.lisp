(load "../../tools/tools.lisp")

(defparameter *input* (read-file-by-line "../inputs/day6.input"))
(defparameter *input-demo* (read-file-by-line "../inputs/day6_demo.input"))

(defun parse-input (input)
  (let ((g (make-graph :graph-type 'undirected)))
    (loop for line in input
          do (str:match line
               ((x "-" a)
                (loop for other in (str:split "," a)
                      do (insert-graph-node g x other 1)))))
    ;;(format t "all nodes: ~a~%" (length (get-all-nodes g)))
    g))

(defun day6 (input)
  (let ((g (parse-input input))
        four-corner
        all-others)
    (loop for (id . neighbors) in (get-all-nodes g)
          do (let ((len (length neighbors)))
               (if (= 2 len)
                   (push id four-corner)
                   (push id all-others))))
    (loop for id in all-others
          when (= (gethash (first four-corner)
                           (dijkstra g id :end-id (first four-corner)))
                  (gethash (second four-corner)
                           (dijkstra g id :end-id (second four-corner)))
                  (gethash (third four-corner)
                           (dijkstra g id :end-id (third four-corner)))
                  (gethash (fourth four-corner)
                           (dijkstra g id :end-id (fourth four-corner))))
            return id)))

(defun day6-2 (input)
  (let ((a '(47 30))
        (b '(29 59))
        (c '(56 35))
        (g (parse-input input)))
    (let ((ax (gethash "1" (dijkstra g "2026" :end-id "1")))
          (bx (gethash "2" (dijkstra g "2026" :end-id "2")))
          (cx (gethash "3" (dijkstra g "2026" :end-id "3"))))
      ;;(format t "~{~a~^,~}~%" (list ax bx cx))
      (loop for x from 0 to 10000
            do (loop for y from 0 to 10000
                     when (and (= (+ (abs (- x (first a)))
                                     (abs (- y (second a))))
                                  ax)
                               (= (+ (abs (- x (first b)))
                                     (abs (- y (second b))))
                                  bx)
                               (= (+ (abs (- x (first c)))
                                     (abs (- y (second c))))
                                  cx))
                       do (format t "~{~a~^,~}~%" (list x y)))))))

;; 29,47 x
;; 30,48 x
;; 31,49 lol
;; 32,50
;; 33,51
;; 34,52
;; 35,53
;; 36,54
;; 37,55
;; 38,56
;; 39,57
;; 40,58
;; 41,59
