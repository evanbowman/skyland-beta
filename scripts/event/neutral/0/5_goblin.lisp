;;;
;;; neutral/0/5_goblin.lisp
;;;

(tr-bind-current)


(dialog
 (tr "A distress call sounds over your radio! <B:0> <b:/scripts/data/img/destroyed_town.img.bin>The remnants of a town appear, wrecked by war.."))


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


(chr-new (opponent) 1 12 'neutral '((race . 1)))


(defn on-converge ()
  (setq on-converge nil)
  (dialog
   (tr "<c:Goblin Raider:39>Finally, sssomeone answered! <B:0> We were raiding thisss town, but it turnsss out they had an ion cannon... <B:0> Sssome debris knocked me out, and when I woke up, my whole crew had gone home without me! They took my share of the loot, too! <B:0> Anyway, got room for one more?"))

  (setq on-dialog-closed
        (lambda ()
            (dialog (tr "She seems decent, invite her aboard?"))

          (dialog-setup-binary-q (tr "Welcome aboard!") (tr "Not today."))

          (setq on-dialog-closed '())))

  (setq on-converge nil))


(defn on-dialog-accepted ()
  (let (([x . y] (find-crew-slot (tr (s+ "<c:Goblin Raider:39>Hold on, don't leave me here! "
                                         "I know your cassstle's full, but thisss island "
                                         "is burning!"))
                                 'ladder
                                 (tr "Place block (1x2):"))))
    (chr-del (opponent) 1 12)
    (chr-new (player) x y 'neutral '((race . 1) (icon . 39)))
    (await (dialog* (tr (s+ "<c:Goblin Raider:39>Thanks for ressscuing me! "
                            "I'll try to help out however I can!"))))
    (await (dialog* (tr "The goblin joined your crew!")))
    (exit-with-commentary "welcomes_raider")))


(setq on-dialog-declined exit)
