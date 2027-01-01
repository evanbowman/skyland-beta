;;;
;;; neutral/0/5_sylph.lisp
;;;

(tr-bind-current)


(dialog
 (tr "A distress call sounds over your radio! <B:0> <b:/scripts/data/img/destroyed_town.img.bin>The remnants of a town appear, wrecked by raiders..."))

(opponent-init 8 'neutral)

(island-configure
 (opponent)
 '((hull 0 14)
   (hull 0 13)
   (masonry 0 12)
   (torch 0 10)
   (masonry 1 14)
   (masonry 1 13)
   (masonry 2 14)
   (plundered-room 2 12)
   (torch 3 9)
   (masonry 3 14)
   (plundered-room 3 12)
   (masonry 4 14)
   (power-core 5 13)))


(defn on-fadein ()
  (fire-new (opponent) 3 9)
  (fire-new (opponent) 0 10)
  (setq on-fadein nil))


(flag-show (opponent) flag-id-colonist)


(chr-new (opponent) 1 12 'neutral '((race . 4)))


(defn on-converge ()
  (setq on-converge nil)
  (await (dialog*
          (tr "<c:Sylph Researcher:49>Someone's here! Thank the winds. <B:0> I was conducting field research when raiders attacked. I tried to warn the villagers - they thought I was overreacting. 'Sylph paranoia,' one said. <B:0> When the attack came, I tried to help defend, but... <B:0> I'm a researcher, not a soldier. The building collapsed. Everyone scattered or was taken. <B:0> By the time I dug myself out, I was alone.")))
  (if (dialog-await-binary-q-w/lore (tr "He seems shaken, invite him aboard?")
                                    (tr "Welcome aboard!")
                                    (tr "Not today.")
                                    (tr '(("field research?" .
                                           "<c:Sylph Researcher:49>I'm writing a paper on how humans get by with so little. The Conclave thinks it could help our own cities. <B:0> I told the villagers that their walls wouldn't survive a raid, but they didn't listen... <B:0> I'd just spent three weeks measuring their chimneys, so they probably thought I was a bit odd."))))
      (on-dialog-accepted)
      (on-dialog-declined)))


(defn on-dialog-accepted ()
  (find-crew-slot-cb
   (tr "<c:Sylph Researcher:49>Ah. Full capacity. That's... let me think. <B:0> The structural integrity here is compromised. I can calculate optimal placement for-")
   'ladder
   (tr "Place block (1x2):")
   (lambda (x y _)
     (chr-del (opponent) 1 12)
     (chr-new (player) x y 'neutral '((race . 4) (icon . 49)))
     (dialog (tr "<c:Sylph Researcher:49>Thank you. You know, I gave the villagers a whole presentation about raiders... <B:0> I even made charts! <B:0> I should have just helped them build a wall."))
     (adventure-log-add 15 '())
     (defn on-dialog-closed ()
       (setq on-dialog-closed nil)
       (dialog (tr "The Sylph joined your crew!"))
       (exit)))))


(setq on-dialog-declined exit)
