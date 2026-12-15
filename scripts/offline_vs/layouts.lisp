;;;
;;; offline_vs/layouts.lisp
;;;
;;; Starting islands for offline vs: each entry is a name followed by rooms, in
;;; the same format as island-configure. The island is four tiles wide (x 0-3),
;;; and y 14 is the bottom row. The first room must be the power core: the crew
;;; start in its bottom row. The other rooms are paid for from the match's coins.


(tr-bind-current)


`((,(tr "core only")
    (power-core 1 13))

  (,(tr "workshop")
    (power-core 1 13)
    (workshop 0 11)
    (ladder 0 13))

  (,(tr "armed")
    (power-core 1 13)
    (workshop 0 11)
    (ladder 0 13)
    (missile-silo 2 11)
    (cannon 3 14)
    (hull 3 13)))
