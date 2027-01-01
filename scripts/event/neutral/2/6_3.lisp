;;;
;;; neutral/2/6_3.lisp
;;;

(tr-bind-current)


(dialog
 (tr "Your navigational instruments begin behaving strangely, their readings pulled toward a point far below. <B:0> ")
 "<b:/scripts/data/img/crashed_city.img.bin>"
 (tr "You drop below the clouds, and see white stone, and runes that are still glowing... <B:0>")
 (tr "You discover a fallen Sylph city, partially submerged in the ash..."))

(weather-set weather-id-ash)

(opponent-init 13 'neutral)
(mountain-terrain-mode (opponent) true)

(island-configure
 (opponent)
 '((bronze-hull 1 12 56) (masonry 1 14 0) (bronze-hull 1 13 56) (bronze-hull 2 14 56) (bronze-hull 3 14 56) (deflector 4 12) (masonry 4 13 0) (masonry 4 14 0) (war-engine 5 11) (masonry 7 10 0) (power-core 8 13) (masonry 8 12 0) (masonry 8 10 0) (masonry 8 11 0) (masonry 9 10 0) (masonry 9 9 0) (masonry 9 11 0) (masonry 9 12 0) (masonry 10 10 0) (masonry 10 9 0) (deflector 10 11) (phase-shifter 10 12) (masonry 11 14 0) (masonry 11 13 0) (masonry 11 12 0) (masonry 11 11 0)))

(flag-show (opponent) flag-id-sylph)


(defn on-converge ()
  (setq on-converge nil)
  (await (dialog* (tr "Nobody has lived here for a long time, but some of the machines are still running... <B:0> ")
                  (case (faction)
                    ('goblin (tr "Your crew is already arguing over who gets what! <B:0> "))
                    ('sylph (tr "Nobody in your crew wants to say anything. This was somebody's home... <B:0> "))
                    (else (tr "I guess no one would mind if you took a look around... <B:0> ")))
                  (tr "You find a strange device, made of crystal and brass.")))
  (alloc-space 'phase-shifter)
  (let ((xy (await (sel-input* 'phase-shifter (tr "Place phase-shifter (1x3)")))))
    (room-new (player) (list 'phase-shifter (car xy) (cdr xy)))
    (sound "build0")
    (await (dialog* (tr "You picked up a rare piece of Sylph technology! What could its function be?")))
    (pickup-cart 9 (tr "One of your crewmembers hands over another item found aboard the Sylph city..."))
    (exit)))
