;;;
;;; neutral/0/0_sylph.lisp
;;;

(tr-bind-current)

(dialog (tr "In the distance, you see an island inhabited by a lone engineer..."))


(opponent-init 6 'neutral)
(island-configure
 (opponent)
 '((power-core 3 13)
   (coconut-palm 5 12)
   (hull 5 14)))

(secret  5 14
         (tr "Emergency Log: Core crystal failure. Day 6. Radio damaged. Supply low."))


(chr-new (opponent) 1 14 'neutral '((race . 4)))


(defn on-converge ()
  (setq on-converge nil)
  (await (dialog*
          (tr "<c:Sylph Engineer:48>Thank you for stopping. My core crystal cracked, and I've been stuck here for six days. <B:0> It's happening to all the old crystals lately. I think it's something in the air... <B:0> Some goblins came by, but I hid below deck until they got bored and left. <B:0> Anyway, I'm a good engineer, and I'm looking for a ride to somewhere with a workshop.")))

  (if (dialog-await-binary-q-w/lore (tr "She seems capable, invite her aboard?")
                                    (tr "Welcome aboard!")
                                    (tr "Not today.")
                                    (tr '(("crystal deterioration?" .
                                           "<c:Sylph Engineer:48>The crystals were harvested from our mountain homes, back before the migration. <B:0> They worked perfectly for centuries. But something in the upper atmosphere is breaking them down - micro-fractures spreading through the matrix. <B:0> We don't have access to the source veins anymore. Can't grow new ones. <B:0> Every city is rationing power now, trying to make the old crystals last.")
                                          ("the goblins?" .
                                           "<c:Sylph Engineer:48>They showed up about a day after my core failed. Prowling around, testing for weak spots. <B:0> I shut down all systems, made it look abandoned. They poked around for a while, took some supplies, then moved on. <B:0> They're getting bolder. They know we're vulnerable now."))))
      (on-dialog-accepted)
      (on-dialog-declined)))


(defn on-dialog-accepted ()
  (find-crew-slot-cb
   (tr "<c:Sylph Engineer:48>Ah. Full capacity. Expected, really. <B:0> Let me help - I'm quite good at spatial optimization. Professional habit.")
   'ladder
   (tr "Place block (1x2):")
   (lambda (x y _)
     (adventure-log-add 7 '())
     (chr-del (opponent) 1 14)
     (chr-new (player) x y 'neutral '((race . 4) (icon . 48)))
     (dialog (tr "<c:Sylph Engineer:48>So this is your core? It's human-made, isn't it... <B:0> It's not pretty, but it works, and mine doesn't, so I shouldn't talk. <B:0> Would you mind if I took a look at it? I've spent all week with one that I can't fix."))
     (defn on-dialog-closed ()
       (setq on-dialog-closed nil)
       (dialog (tr "The engineer joined your crew!"))
       (exit)))))


(setq on-dialog-declined exit)
