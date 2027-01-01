;;;
;;; neutral/1/0_human.lisp
;;;

(tr-bind-current)


(dialog
 ;; The first time this event happens, show a cover image
 (if (not (adv-var-load 'mercenary-event))
     "<b:/scripts/data/img/marauder.img.bin> "
   "")
 (tr "You discover a fortress inhabited by some mercenaries..."))


(opponent-init 5 'neutral)


(island-configure
 (opponent)
 (if (not (adv-var-load 'mercenary-event))
     '((cannon 1 13)
       (hull 2 14)
       (hull 2 13)
       (cannon 2 12)
       (power-core 3 13)
       (hull 3 12)
       (hull 4 12)
       (hull 4 11))
   (sample
    '(((cannon 1 13)
       (hull 2 14)
       (hull 2 13)
       (cannon 2 12)
       (power-core 3 13)
       (hull 3 12)
       (hull 4 12)
       (hull 4 11))
      ((hull 0 8)
       (hull 0 11)
       (cannon 0 10)
       (cannon 0 9)
       (power-core 1 9)
       (hull 1 12)
       (hull 1 11)
       (masonry 2 14 3)
       (power-core 2 11)
       (masonry 2 13 3)
       (masonry 3 14 3)
       (bronze-hull 3 13)
       (power-core 3 9)
       (hull 3 8)
       (hull 4 14)
       (hull 4 8)
       (windmill 4 7))
      ((workshop 1 9)
       (hull 1 8)
       (cannon 1 7)
       (hull 1 6)
       (windmill 2 11)
       (masonry 2 14 3)
       (power-core 2 12)
       (power-core 2 7)
       (workshop 3 10)
       (masonry 3 9 3)
       (masonry 4 9 3)
       (masonry 4 8 3)
       (shrubbery 4 7))))))

(flag-show (opponent) flag-id-marauder)


(chr-new (opponent) 0 14 'neutral 0)
(chr-new (opponent) 1 14 'neutral 0)


(defn on-converge ()
  (setq on-converge nil)
  ;; Log entry 27 includes the crew id of whoever was hired.
  (let* ((hired (map (lambda (entry) (get entry 2)) (filter (car-equalto? 27) adventure-log)))
         (lost (filter (lambda (info) (contains hired (lookup 'id info))) crew-lost)))
    (when lost
      (dialog-await (tr "<c:Mercenary:17> Oi, we met before, right? What happened to the last mercenary we hired out to you? <B:0> No matter, did he fight well?"))))

  (if (dialog-await-y/n (format (tr "One of the mercenaries offers to join your crew, for a cost of %@. Accept offer?")
                                (* 400 (zone))))
      (on-dialog-accepted)
      (on-dialog-declined)))


(defn on-dialog-accepted ()
  (let ((dest (chr-slots (player))))
    (if (> (* 400 (zone)) (coins))
        (progn
          (await (dialog* (tr "You cannot afford to pay. The mercenaries become impatient, and cut the transmission.")))
          (exit))
      (if dest
          (progn
            (coins-add (* -400 (zone)))
            (setq dest (sample dest))
            (let ((id (chr-new (player) (car dest) (cdr dest) 'neutral '((race . 0) (icon . 17)))))
              (adventure-log-add 27 (list (* 400 (zone))
                                          id)))
            (chr-del (opponent) 0 14)
            (await (dialog* (tr "<c:Mercenary:17> Ahoy! Ready to knock some heads!?")))
            (sound "click_digital_1")
            (dialog-await (if (equal (device-info 'name) "GameboyAdvance")
                              "<b:/scripts/data/img/mercenary_closeup.img.bin> "
                              ;; TODO: fix drawing inline images in boxed dialog for
                              ;; non-gba targets.
                              "")
                          (tr "The mercenary joined your crew!"))
            (exit))
        (progn
          (await (dialog* (tr "Sadly, there's no room...")))
          (exit))))))


(defn on-dialog-declined ()
  (await (dialog* (tr "The mercenaries became angry, and cut the transmission.")))
  (adventure-log-add 28 '())
  (exit))


(adv-var-store 'mercenary-event true)
