;;;
;;; autoload/repairman.lisp
;;;

(tr-bind-current)

(lambda (ret)
  (let ((done ret))
    (lambda ()
      (let ((weapon-damage 0)
            (hull-damage 0)
            (entries adventure-log)
            (remarks nil))
        (foreach (lambda (room)
                   (let ((damage (room-damage (player) (get room 1) (get room 2))))
                     (if (> damage 0)
                         (case (rinfo 'category (car room))
                           ('wall   (+= hull-damage damage))
                           ('weapon (+= weapon-damage damage))))))
                 (rooms (player)))

        ;; Look for things to remark on, from between the previous shop visit and
        ;; this one. Shop visits are log entry 49.
        (while (and entries (not (equal (caar entries) 49)))
          (setq entries (cdr entries)))
        (when entries
          (setq remarks
                (filter (lambda (remark)
                          (case (caar remark)
                            (34 (equal (room-count (player) 'mycelium) 0))
                            (44 (> (room-count (player) 'decimator) 0))
                            (else true)))
                        (log-remarks (format "/strings/%/character_repairman.ini" (lang))
                                     (cdr entries)
                                     49))))

        (dialog (tr "<c:Repairman:30>What a nice ship you have here... <B:0> ")
                (tr "GAH! It's got dents all over it! <B:0>")
                (if remarks
                    (string " " (cdr (sample remarks)) " <B:0> ")
                    "")
                (tr "Let's see... <B:0>")
                (if (> weapon-damage 0)
                    (format (tr "%@ to fix the damage to your weapons... <B:0>")
                            (* 3 weapon-damage))
                    "")
                (if (> hull-damage 0)
                    (format (tr "%@ to fix that hull damage... <B:0>")
                            (int (* 3/4 hull-damage)))
                    "")
                (tr "And 200@ for the repair fee. <B:0>")
                (tr "Want to go ahead with the repairs?"))

        (dialog-opts-reset)

        (let ((cost (+ (* 3 weapon-damage)
                       (int (* 3/4 hull-damage))
                       200)))
          (dialog-opts-push (format (tr "Yes! (%@)") cost)
                            (lambda ()
                              (if (< (coins) cost)
                                  (progn
                                    (dialog (tr "<c:Repairman:30>Sorry, you can't afford it!"))
                                    (setq on-dialog-closed done))
                                  (progn
                                    (sound "build0")
                                    (coins-set (- (coins) cost))
                                    (foreach (lambda (room)
                                               (room-hp-set (player)
                                                            (get room 1)
                                                            (get room 2)
                                                            (rinfo 'max-hp (car room))))
                                             (rooms (player)))
                                    (dialog (tr "<c:Repairman:30> <s:3>. . . . . <s:0> ")
                                            (tr "OK! All finished! <B:0> Nice working with ya!"))
                                    (setq on-dialog-closed done)))))

          (dialog-opts-push (tr "Nevermind...")
                            (lambda ()
                              (dialog (tr "<c:Repairman:30>No problem! Have a nice day!"))
                              (setq on-dialog-closed done))))))))
