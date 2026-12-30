;;;
;;; event/shop/chat_news.lisp
;;;

(tr-bind-current)

(let ((file (string "/strings/" (lang) "/shop_chat.txt")))
  (let ((txt (file-get-line file (+ 1 (choice (file-line-count file))))))
    (string (tr "<c:Shopkeeper:7>One piece of news that I learned today is: ")
            txt
            (tr "<B:0> Interesting, huh?"))))
