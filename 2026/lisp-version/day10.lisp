(load "../../tools/tools.lisp")

(defparameter *input* (read-file-by-line "../inputs/day10.input"))
(defparameter *input-demo* (read-file-by-line "../inputs/day10_demo.input"))

(defun parse-input (input)
  (let ((input-chunks (split-sequence:split-sequence-if
                       (lambda (l) (string= "" l)) input)))
    (loop for c in input-chunks
          collect (parse-single-chunk c))))

(defun parse-single-chunk (input)
  (let ((m (gen-aoc-map
            (mapcar (lambda (l) (mapcar #'string (concatenate 'list l)))
                    input)
            :ele-coops t
            :coop-ele t)))
    m))

(defun get-all-robots (m)
  (get-aoc-map-coops-of-ele m "@"))

(defun get-all-shelters (m)
  (get-aoc-map-coops-of-ele m "S"))

(defun next-step (m robot)
  (loop for x in (aoc-map-around-coop m robot) collect (list 1 x)))

(defun day10 (input)
  (let ((ms (parse-input input)))
    (apply #'* (loop for m in ms
                     for m-res = (loop for r in (get-all-robots m)
                                       sum (loop for s in (get-all-shelters m)
                                                 for table = (dijkstra m r :next-steps-fun #'next-step :cannot "#")                       
                                                 sum (if (gethash s table) (gethash s table) 0)))
                     collect m-res))))

(defstruct map-now
  map ;; current map
  history ;; all robots move
  shelters ;; shelters coops
  done
  )

(defun one-move-check (m offset)
  (loop with flag = nil
        for coop in (get-all-robots m)
        for new-coop = (mapcar #'+ offset coop)
        do  (cond ((string= "#" (get-aoc-map-ele m new-coop))
                   (setf flag (or flag nil)))
                  (t
                   (setf flag t)))
        finally (return flag)))

(defun one-move (m offset)
  (if (one-move-check m offset)
      (let ((coops (get-all-robots m)))
        (loop for coop in coops
              do (set-aoc-map-ele m (mapcar #'+ coop offset) "@")
              do (set-aoc-map-ele m coop "."))
        t)
      nil))

(defun map-move (m offset)
  ;; move map, add history; if robots already in history return nil
  (let ((mm (clone-aoc-map m)))
    (unless (one-move mm offfset) (return-from map-move nil))
    
    ))

(defun run (ms)
  (if (some (lambda (m) (map-now-done m)) ms)
      (return-from run (length (map-now-history (find-if (lambda (m) (map-now-done m)) ms)))))
  
  (run (loop for m in ms
             append (loop for offset in '((-1 0) (1 0) (0 1) (0 -1))
                          for new-map = (map-move m offset)
                          if new-map collect new-map))))

(defun day10-2 (input)
  )
