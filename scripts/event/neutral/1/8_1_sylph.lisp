;;;
;;; neutral/1/8_1_sylph.lisp
;;;

(tr-bind-current)


(dialog (tr "You encounter a Sylph civilian vessel. The occupant is fleeing..."))


(opponent-init -3 'neutral)

(island-configure
 (opponent)
 '((power-core 2 13)
   (bronze-hull 1 13)
   (bronze-hull 1 14)))

(terrain-set (opponent) 4)



(defn on-converge ()
  (setq on-converge nil)
  (await (dialog* (tr "<c:Sylph Artisan:46>They're calling up everyone for the military, even me. I'm a sculptor! <B:0> They've turned our workshops into armories, and the soldiers are sleeping in the archives... <B:0> I don't know anything about weapons, so I left.")))

  (if (dialog-await-binary-q-w/lore (tr "He seems harmless, invite him aboard?")
                                    (tr "Join up with us!")
                                    (tr "Best of luck…")
                                    (tr '(("Why leave now?" . "<c:Sylph Artisan:46>Three days ago, they told me to take apart the Hall of Echoes, and use the crystals for weapon cores. My mentor spent forty years tuning that room. <B:0> I asked if anyone was going to record what it sounded like first. The overseer said that we can worry about archives after we survive. <B:0> I told him I was going to get my tools, and I never went back."))))
      (on-dialog-accepted)
      (on-dialog-declined)))


(chr-new (opponent) 0 14 'neutral '((icon . 46) (race . 4)))


(defn on-dialog-accepted ()
  (let ((temp (chr-slots (player)))
        (join (lambda (txt)
                (adventure-log-add 53 '())
                (dialog txt))))
    (if temp
        (progn
          (setq temp (get temp (choice (length temp))))
          (chr-new (player) (car temp) (cdr temp) 'neutral '((icon . 46) (race . 4)))
          (chr-del (opponent) 0 14)
          (if (or (equal (choice 2) 1) (< (coins) 600))
              (join (tr "The deserter joined your crew!"))
              (progn
                (coins-set (- (coins) 600))
                (join (tr "The deserter joined your crew. Hungry, he ate 600@ of your food supplies!")))))
        (progn
          (dialog (tr "Sadly, there's no room..."))
          (defn on-dialog-closed ()
            (dialog (tr "<c:Sylph Artisan:46>No room in your castle? Hold on, I've got some supplies, I'll help out..."))
            (defn on-dialog-closed ()
              (alloc-space 'ladder)
              (sel-input 'ladder
                         (tr "Place ladder (1x2):")
                         (lambda (isle x y)
                           (sound "build0")
                           (room-new (player) `(ladder ,x ,y))
                           (chr-del (opponent) 0 14)
                           (chr-new (player) x (+ 1 y) 'neutral '((icon . 46) (race . 4)))
                           (dialog (tr "<c:Sylph Artisan:46>Thanks! I'll try to help out however I can!"))
                           (defn on-dialog-closed ()
                             (join (tr "The deserter joined your crew!"))
                             (defn on-dialog-closed ()
                               (exit-with-commentary "welcomes_sylph_artisan"))))))))))
  (exit))


(defn on-dialog-declined ()
  (exit))
