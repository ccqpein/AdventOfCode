(load "../../tools/tools.lisp")

(defparameter *input* (read-file-by-line "../inputs/day7.input"))
(defparameter *input-demo* (read-file-by-line "../inputs/day7_demo.input"))

(defun get-location (x instruction-table location-table)
  (if (gethash x location-table)
      (progn (format t "get ~a location directly ~a~%" x (gethash x location-table))
             (return-from get-location (gethash x location-table))))
  (format t "try to get the instruction of ~a~%" x)
  (let ((v (funcall (gethash x instruction-table))))
    (setf (gethash x location-table) v)
    v))

(defun parse-input (input)
  (let ((instruction-table (make-hash-table :test 'equal))
        (location-table (make-hash-table :test 'equal)))
    (loop for line in input
          do (str:match line
               ((a " is at " x "," y)
                (setf (gethash a location-table) (cons (parse-integer x) (parse-integer y))))
               
               ((to " is " x-offset "," y-offset " from " from)
                (setf (gethash to instruction-table)
                      (lambda ()
                        (let ((vv (get-location from instruction-table location-table)))
                          (cons (+ (parse-integer x-offset) (car vv))
                                (+ (parse-integer y-offset) (cdr vv)))))
                      ))
               
               ((a " is between " x " and " y)
                (setf (gethash a instruction-table)
                      (lambda ()
                        (let ((xv (get-location x instruction-table location-table))
                              (yv (get-location y instruction-table location-table)))
                          (cons (/ (+ (car xv) (car yv)) 2)
                                (/ (+ (cdr xv) (cdr yv)) 2))))
                      ))
               (t (format t "wtf? ~a~%" line))))
    (values instruction-table location-table)))

(defun day7 (input)
  (multiple-value-bind (it lt)
      (parse-input input)
    (get-location "SHOVEL" it lt)
    ;;(format t "~a?~%"(gethash "X" it))
    ;;(format t "~a?~%"(gethash "Q" it))
    ;;(format t "~a?~%"(gethash "H" it))
    ;;(format t "~a?~%" (gethash "PB" it))
    
    ;;(funcall (gethash "PB" it))
    (alexandria:hash-table-alist lt)
    (get-location "NG" it lt)
    ;;(get-location "NQMB" it lt) ;; 19877,19131 is between GWPS and HN
    ;;(get-location "GWPS" it lt)
    ;;(get-location "HN" it lt)
    ;;(get-location "X" it lt)
    ))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; X is between Q and PB
;; Q is -62,-62 from H
;; KC is between PHHH and H
;; KC is -113,-45 from NCPG
;; DRQ is -113,-45 from NCPG (DRQ == KC)
;; PHHH is +62,+62 from PB
;; PF is -40,-124 from DRQ
;; PF is -40,-124 from PTHKM (PTHKM == DRQ)
;; TB is between PTHKM and SQ
;; TB is between SQ and NN (NN == PTHKM)
;; TWJHT is +156,+61 from NN
;; TWJHT is +156,+61 from VFQP (VFQP == NN)
;; VPBWM is between SCMV and VFQP
;; VPBWM is between SCMV and ST (ST == VFQP)
;; DJTRJG is between ST and NG
;; DJTRJG is between KRTRP and NG (KRTRP == ST)
;; VPBWM is between SCMV and ST
;; VPBWM is between SCMV and VFQP (VFQP == ST)
;; KRTRP is between QQM and NWGWGQ
;; 
;;
;; PB is between NQMB and PVPN
;; NQMB is at 19877,19131
;; NQMB is between GWPS and HN
;; KK is between HN and GWPS
;; RS is between KK and FKTPF
;; FKTPF is between JNGP and RBW
;; CHHS is at 20211,18879
;; CHHS is between JNGP and RBW (CHHS == FKTPF)
;; GWPS is +10,-152 from MRVGG
;; MRVGG nil
;; PVPN nil
(defun parse-input-2 (input)
  )

