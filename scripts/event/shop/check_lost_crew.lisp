;;;
;;; shop/check_lost_crew.lisp
;;;
;;; Sometimes, a crewmember who was left behind turns up at a shop. If so,
;;; returns a function to call after fading in, in place of the shopkeeper's usual
;;; welcome, otherwise nil. Every shop runs this check, so the event itself lives
;;; in lost_crew.lisp.
;;;


(let ((missing (filter (lambda (info)
                         (equal (lookup 'cause info) 'left-behind))
                       crew-lost)))
  (when missing
    (let ((dogs (filter (lambda (info) (equal (lookup 'race info) 3)) missing)))
      (cond
       ;; The dog always finds a way back.
       (dogs
        ((eval-file "/scripts/event/shop/lost_crew.lisp") (car dogs) true))
       ;; Anyone else, once per run.
       ((and (not (adv-var-load 'lost-crew-rescued)) (chance 2))
        ;; The player recognizes crewmembers by icon.
        (let ((known (filter (lambda (info) (lookup 'icon info)) missing)))
          ((eval-file "/scripts/event/shop/lost_crew.lisp")
           (sample (if known known missing))
           nil)))))))
