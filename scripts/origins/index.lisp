;;;
;;; origins/index.lisp
;;;
;;; Origins are variants of a faction, listed in the adventure setup menu and
;;; selectable once unlocked with (origin-unlock id). Each entry is
;;; (symbol . alist).
;;;
;;; id: indexes a persistent unlock bit, 1-63. Never renumber or reuse an id.
;;; Id 0 is reserved for each faction's standard origin.
;;;
;;; desc: describe only what the origin changes. Origins add to the faction's
;;; perks and blocks, they never replace them.
;;;
;;; hint: optional, shown in place of desc while the origin is locked.
;;;
;;; Optional per-origin scripts, found by convention:
;;;   /scripts/origins/<symbol>/newgame.lisp  runs at the end of newgame.lisp
;;;


(tr-bind-current)


(list
 (list 'ashwalkers
       '(id . 1)
       '(faction . goblin)
       (cons 'name (tr "ashwalkers"))
       (cons 'desc (tr "Start with a Sylph deflector and an extra crew member."))
       (cons 'hint (tr "Locked: help the Ashwalker elder recover the relic."))))
