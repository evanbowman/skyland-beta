;;;
;;; surrender/salvage_rights.lisp
;;;

(tr-bind-current)

(lambda (blocks)
  (let ((cnt blocks)
        (taken 0))
    (while (> cnt 0)
      (let (([x . y] (await (sel-input-opponent* nil (format (tr "Take block: (%/%)") (- blocks cnt) blocks)))))
        (let ((took (car (room-load (opponent) x y))))
          (cond
            ((and (equal took 'cargo-bay)
                  (cargo (opponent) x y))
             (let ((content-str (cargo (opponent) x y)))
               (if (equal (get content-str 0) "'")
                   (progn
                     (on-cargo-plundered (eval (read content-str)))
                     (room-del (opponent) x y)
                     (setq cnt (decr cnt))
                     (+= taken 1))
                   (sound "beep_error"))))
            ((room-is-critical (opponent) x y)
             (when (dialog-await-y/n (tr "This will remove the island's only power source, causing it to become unstable (you won't be able to take any more blocks), are you sure?"))
               (sound "gravel")
               (alloc-space took)
               (let (([dx . dy] (await (sel-input* took (tr "Place block:")))))
                 (room-new (player) (list took dx dy))
                 (sound "build0")
                 (room-del (opponent) x y)
                 (+= taken 1)
                 (setq cnt 0))))
            ((not took)
             (sound "beep_error"))
            (true
             (room-del (opponent) x y)
             (sound "gravel")
             (alloc-space took)
             (let (([dx . dy] (await (sel-input* took (format (tr "Place block: (%/%)") (- blocks cnt) blocks)))))
               (room-new (player) (list took dx dy))
               (sound "build0")
               (setq cnt (decr cnt))
               (+= taken 1)))))))
    (await (dialog* (format (tr "Accepted surrender, and acquired % blocks!") taken)))
    ;; on-victory would log a destroyed vessel, and the full payout.
    (setq on-victory nil)
    (adventure-log-add 62 '())
    (exit 2)))
