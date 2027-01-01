;;;
;;; neutral/1/0_goblin.lisp
;;;

(tr-bind-current)


(dialog
 (tr "High above the storm, you pass a solitary watchtower... <B:0> An armored sentry stands on top, holding a spear. You can't see a face behind the helmet. <B:0> They don't wave. After a while, they signal you with a light..."))


(opponent-init 4 'neutral)


(island-configure
 (opponent)
 '((bronze-hull 0 14) (bronze-hull 0 8) (bronze-hull 0 13) (sylph-cannon 0 9) (bronze-hull 1 8) (masonry 1 11 3) (masonry 1 12 3) (masonry 1 13 3) (masonry 1 14 3) (power-core 1 9) (masonry 2 14 3) (masonry 2 13 3) (masonry 2 12 3) (masonry 2 11 3) (bronze-hull 2 8) (bronze-hull 3 14) (bronze-hull 3 13) (bronze-hull 3 8)))

(flag-show (opponent) flag-id-sylph)

(chr-new (opponent) 0 7 'neutral '((race . 4)))



(defn on-converge ()
  ;; Log entry 76 includes the crew id of whoever was hired.
  (let* ((hired (map (lambda (entry) (get entry 1)) (filter (car-equalto? 76) adventure-log)))
         (lost (filter (lambda (info) (contains hired (lookup 'id info))) crew-lost)))
    (dialog
     (cond
       ((not lost)
        (tr "<c:Sylph Sentry:47>I was posted here to watch the storm. I have watched it. <B:0> Now it is coming this way, and my post is finished. Your castle will do for the next one. <B:0>"))
       ((equal (lookup 'cause (car lost)) 'left-behind)
        (tr "<c:Sylph Sentry:47>Your vessel is in our records. A sentry was assigned to it. <B:0> You departed. The sentry did not. <B:0> The sentry has continued to file reports. They are mostly about you. <B:0> I have read them, and I am willing to proceed. <B:0>"))
       (true
        (tr "<c:Sylph Sentry:47>Your vessel is in our records. A sentry was assigned to it. <B:0> The final report ends mid-sentence. <B:0> The observations were of high quality. It would be... inefficient, to leave them incomplete. <B:0>")))
     (tr "I can fight, and I know how to hold a wall. <B:0> ")
     (case (faction)
       ('sylph "<B:0>")
       (else (tr "My people will want to know where you go. I will write it down. <B:0>")))
     (tr " Do you require additional crew?")))

  (dialog-setup-binary-q
   (format (tr "Recruit? %@") (* 400 (zone)))
   (tr "No thanks."))

  (setq on-converge nil))


(defn on-dialog-accepted ()
  (if (> (* 400 (zone)) (coins))
      (progn
        (dialog (format (tr "You cannot afford to pay. The % becomes impatient, and cuts the transmission.")
                        (case (faction)
                          ('sylph (tr "sentry"))
                          (else (tr "Sylph")))))
        (exit))
      (find-crew-slot-cb
       (tr "<c:Sylph Sentry:47>You're out of space. This is inconvenient, but I suppose I can help you out...")
       'ladder
       (tr "Place block (1x2):")
       (lambda (x y _)
         (chr-del (opponent) 0 7)
         (let ((id (chr-new (player) x y 'neutral '((race . 4) (icon . 47)))))
           (adventure-log-add 76 (list id)))
         (coins-add (* -400 (zone)))
         (dialog (tr "<c:Sylph Sentry:47> Acceptable. I am prepared to serve."))
         (defn on-dialog-closed ()
           (setq on-dialog-closed exit)
           (sound "click_digital_1")
           (dialog (if (equal (device-info 'name) "GameboyAdvance")
                       "<b:/scripts/data/img/sentry_closeup.img.bin> "
                       ;; TODO: fix drawing inline images in boxed dialog for
                       ;; non-gba targets.
                       "")
                   (tr "The sentry joined your crew!")))))))


(defn on-dialog-declined ()
  (dialog (tr "<c:Sylph Sentry:47>Understood. Safe travels."))
  (defn on-dialog-closed ()
    (let ((gender (sample (tr '(("her" "she") ("his" "he"))))))
      (dialog (format (tr "The sentry goes back to % post. You wonder how long % has been up there...")
                      (get gender 0)
                      (get gender 1))))
    (setq on-dialog-closed exit))
  (adventure-log-add 76 '()))
