;;;
;;; quest_marker/atomics.lisp
;;;

(tr-bind-current)

(dialog
 "<b:/scripts/data/img/sylph_city_1.img.bin>"
 (tr "You arrive at Aestria, the destination indicated by the conclave elder..."))


(opponent-init 14 'neutral)

(island-configure
 (opponent)
 '((bronze-hull 0 12) (particle-lance 0 14) (bronze-hull 0 13) (shrubbery 0 11) (masonry 1 12 0) (bronze-hull 1 13) (lemon-tree 2 11) (bronze-hull 2 13) (masonry 3 13 0) (masonry 3 14 0) (war-engine 3 9) (deflector 3 8) (masonry 4 14 0) (masonry 5 13 0) (bridge 5 8 30 1) (masonry 5 14 0) (deflector 6 7) (water-source 6 14) (power-core 6 11) (bridge 6 8 30 1) (bridge 7 8 30 1) (deflector 7 7) (water-source 7 14) (bridge 8 8 30 1) (masonry 8 14 0) (masonry 8 13 0) (war-engine 8 9) (masonry 9 14 0) (masonry 10 13 0) (deflector 10 8) (masonry 10 14 0) (bronze-hull 11 14) (bronze-hull 11 13) (bronze-hull 12 14) (water-source 12 13) (bronze-hull 13 14) (bronze-hull 13 13) (bronze-hull 13 12)))


(defn on-converge ()
  (setq on-converge nil)
  (dialog (tr "<c:Conclave Elder:51>Aestria was among the first cities we lifted from the mountains. <B:0> The archive lights are dark now... sad to see it like this."))

  (defn on-dialog-closed ()
    (dialog (tr "<c:Conclave Elder:51>Our cities are going dark, one after another, and the Conclave's answer is to hold another meeting... <B:0> I have been to all of the meetings. <B:0> So I must confess, I did not bring you here only to retrieve the lance."))
    (defn on-dialog-closed ()
      (dialog (tr "<c:Conclave Elder:51>This lance can cut through anything, even the walls of the dark castle inside the storm. <B:0> I told the Conclave so, and they called the idea reckless. Perhaps they are right! <B:0> But I would like to try it anyway, and I need your help."))
      (defn on-dialog-closed ()

        (alloc-space 'particle-lance)

        (sel-input 'particle-lance
                   (tr "Place weapon (1x3)")
                   (lambda (isle x y)
                     (foreach (lambda (r)
                                (when (equal (car r) 'particle-lance)
                                  (room-del (opponent) (get r 1) (get r 2))))
                              (rooms (opponent)))
                     (room-new (player) (list 'particle-lance x y))
                     (adventure-log-add 64 '())
                     (sound "build0")
                     (dialog (tr "You retrieved the particle-lance!"))
                     (setq on-dialog-closed exit)))))))
