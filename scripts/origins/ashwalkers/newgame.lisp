;;;
;;; origins/ashwalkers/newgame.lisp
;;;


(if (equal (difficulty) difficulty-beginner)
    (progn
      (terrain-set (player) 4)
      (island-configure
       (player)
       '((backup-core 0 13)
         (deflector 0 12)
         (hull 1 12)
         (hull 2 14)
         (hull 2 13))))
    (progn
      (terrain-set (player) 3)
      (island-configure
       (player)
       '((backup-core 0 13)
         (deflector 0 12)))))

(chr-new (player) 0 14 'neutral '((race . 1) (icon . 41)))
(chr-new (player) 1 14 'neutral '((race . 1) (icon . 41)))
