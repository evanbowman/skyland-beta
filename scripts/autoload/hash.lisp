;;;
;;; autoload/hash.lisp
;;;

(lambda (v)
  (cond
    ((and (pair? v) (int? (car v)) (int? (cdr v))) ;; hash for xy coord pair
     (let ((h (+ (* (car v) 374761393) (* (cdr v) 668265263))))
       (abs (* (bit-xor h (bit-shift-right h 13)) 1274126177))))
    (true
     (error (format "cannot hash %" v)))))
