;;;
;;; neutral/2/6_4.lisp
;;;

(tr-bind-current)

(dialog (tr "Your castle sails through a dense bank of clouds, and when the mist finally clears... <B:0>")
        " <b:/scripts/data/img/sylph_archive.img.bin> "
        (tr "You've never seen anything like it! Stone walls tower over both sides of your island, and you can't see the top, or the bottom... <B:0> Your island drifts through the gap, looking smaller than it ever has. <B:0> A very formal voice comes over the radio..."))


(opponent-init 4 'hostile)
(island-configure (opponent) '((power-core 1 13)))

(flag-show (opponent) flag-id-sylph)

(defn on-fadein ()
  (dialog (tr "<c:Sylph Archivist:21>Greetings, traveller, and welcome to the Central Archive. We do not get many visitors. <B:0> We have been admiring your castle. Our own engineers would never have built such a thing... We would like to keep it. <B:0> In exchange, we offer you one of our warships. Your crew may go with you, but the castle, and everything built on it, would stay here. <B:0> We would take very good care of it."))
  (dialog-setup-binary-q (tr "Accept the exchange.") (tr "Decline and leave.")))


(defn on-dialog-accepted ()
  (let ((chr-list (chrs (player)))
        (rem-list nil))

    (island-configure
     (player)
     '((power-core 0 10) (bronze-hull 0 9) (phase-shifter 0 12) (bronze-hull 0 8) (missile-silo 1 8) (reactor 1 12) (forcefield 1 7) (particle-lance 2 9) (workshop 2 10) (bronze-hull 2 8) (reactor 3 12) (bronze-hull 3 8) (bulkhead-door 4 10) (bronze-hull 4 8) (portal 5 11) (bronze-hull 5 8) (bronze-hull 5 10) (portal 5 14) (amplifier 5 13) (ballista 5 12) (sylph-cannon 6 13) (sylph-cannon 6 14) (bronze-hull 6 10) (deflector 6 11) (bronze-hull 6 9) (forcefield 8 14) (forcefield* 8 13) (forcefield 8 12) (forcefield* 8 11) (forcefield 8 10)))

    (terrain-set (player) 9)

    (while chr-list
      (let ((slots (chr-slots (player))))
        (if slots
            (let ((slot (car slots)))
              (chr-new (player) (car slot) (cdr slot) 'neutral (cdr (cdr (car chr-list)))))
            (setq rem-list (cons (car chr-list) rem-list)))
        (setq chr-list (cdr chr-list))))

    (while rem-list
      (let ((sl (chr-slots (player))))
        (when (not sl)
          (terrain-add-left (player))
          (room-new (player) '(stairwell 0 11))
          (setq sl (chr-slots (player))))
        (chr-new (player) (caar sl) (cdar sl) 'neutral (cdr (cdr (car rem-list))))
        (setq rem-list (cdr rem-list))))

    (adventure-log-add 86 '())
    (dialog (tr "<c:Sylph Archivist:21>A wise decision. Your fortress will be preserved in our archives, studied and honored. <B:0> May the winds favor your journey!"))
    (setq on-dialog-closed exit)))


(defn on-dialog-declined ()
  (dialog (tr "<c:Sylph Archivist:21>We understand your attachment to your fortress. It is a creation you have shaped with your own hands and vision."))
  (exit))
