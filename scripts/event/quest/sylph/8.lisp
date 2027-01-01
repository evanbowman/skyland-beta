;;;
;;; quest/sylph/8.lisp
;;;

(tr-bind-current)

(dialog
 "<b:/scripts/data/img/ornate.img.bin>"
 (tr "An enormous Sylph city emerges from the clouds, with canals and gardens under a glass dome... <B:0> Before you've even called them, docking instructions come in over the radio. You have to admit, it's impressive! <B:0> ")
 "<b:/scripts/data/img/sylph_conclave.img.bin>"
 (tr "You're guided into the innermost chambers, where you meet the Sylph High Conclave..."))


(opponent-init 10 'neutral)

(island-configure
 (opponent)
 '((shrubbery 0 14) (bronze-hull 1 13) (shrubbery 1 12) (masonry 1 14 0) (masonry 2 14 0) (power-core 2 11) (masonry 3 14 0) (power-core 4 8) (power-core 4 12) (masonry 4 14 0) (power-core 4 10) (masonry 5 14 0) (masonry 6 14 0) (reactor 6 10) (masonry 6 13 0) (windmill 7 14) (masonry 7 13 0) (masonry 8 14 0) (masonry 8 13 0) (bronze-hull 8 12) (lemon-tree 8 10) (shrubbery 9 14)))



(defn on-converge ()
  (setq on-converge nil)
  (let ((request (string
                  (tr "<c:Conclave Elder:51>We have been following your journey. You have lasted longer than we expected! <B:0>")
                  (tr "One of our cities, Aestria, has gone silent. Its core crystal failed, and it has no power left. <B:0> There is still a particle lance in the city. It is only an old mining tool, but it is very dangerous if you do not know how to use it. <B:0>")
                  (tr "Scavengers will find it soon. We would like you to get there first."))))
    (if (dialog-await-binary-q-w/lore request
                                      (tr "We'll retrieve it.")
                                      (tr "Sorry, we can't.")
                                      (tr '(("Particle lance?" .
                                             "<c:Conclave Elder:51>We used it to cut ore out of the mountains. It will go through almost anything. <B:0> It will also explode if it is damaged, so I would like to be there when you pick it up.")
                                            ("Why us?" .
                                             "<c:Conclave Elder:51>Our own ships are all busy, evacuating cities and repairing cores. <B:0> You are the closest, and you seem to know what you are doing."))))
        (on-dialog-accepted)
        (on-dialog-declined))))


(defn on-dialog-accepted ()
  (let ((m (eval-file "/scripts/event/quest/make_quest_marker.lisp")))
    (setq on-dialog-closed exit)
    (if m
        (progn
          (adventure-log-add 63 '())
          (push qids 8)
          (push quests (cons "particle_lance.lisp" m))
          (dialog (tr "<c:Conclave Elder:51>I have marked Aestria on your sky chart, with an *. <B:0> I will be coming with you. Somebody has to make sure that the lance is handled properly."))
          (defn on-dialog-closed ()
            (setq on-dialog-closed nil)
            (find-crew-slot-cb
             (tr "<c:Conclave Elder:51>I do not see anywhere for me to work. We will have to make some space.")
             'ladder
             (tr "Place block (1x2):")
             (lambda (x y _)
               (chr-new (player) x y 'neutral '((icon . 51) (race . 4)))
               (dialog (tr "The Conclave Elder joined your crew!"))
               (defn on-dialog-closed ()
                 (exit))))))
        (progn
          (dialog (tr "<c:Conclave Elder:51>I am sorry. The storm will reach Aestria before you can. We will have to think of something else."))))))

(defn on-dialog-declined ()
  (dialog (tr "<c:Conclave Elder:51>Very well. We will ask somebody else."))
  (setq on-dialog-closed exit))
