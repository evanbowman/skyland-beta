;;;
;;; event/shop/chat_log.lisp
;;;

(tr-bind-current)

(let ((entries adventure-log))
  ;; Each shop visit starts with log entry 49. Skip back to the start of this one,
  ;; then remark on something that happened since the visit before.
  (while (and entries (not (equal (caar entries) 49)))
    (setq entries (cdr entries)))

  (let ((remark (sample (log-remarks (format "/strings/%/character_shopkeeper.ini" (lang))
                                     (cdr entries)
                                     49))))
    (string (tr "<c:Shopkeeper:7>")
            (cond
              ((nil? remark)
               (tr "Recently? I haven't heard a thing about you. <B:0> Try getting into more trouble."))
              ((cdar remark)
               (apply format (cons (cdr remark) (cdar remark))))
              (true
               (cdr remark))))))
