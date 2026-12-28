;;;
;;; shop/lost_crew.lisp
;;;
;;; A crewmember who was left behind turns up at a shop. See
;;; check_lost_crew.lisp, which decides whether this happens, and to whom.
;;;


(tr-bind-current)


(lambda (info is-dog)
  (let ((found info)
        (dog is-dog)
        (props (filter (lambda (kvp) (contains '(race icon) (car kvp))) info))
        (slots (chr-slots (opponent)))
        (xy nil))

    (when slots
      (setq xy (sample slots))
      (chr-new (opponent) (car xy) (cdr xy) 'neutral props))

    (lambda ()
      (let ((icon (lookup 'icon found))
            (inter (format "/strings/%/character_inter.ini" (lang)))
            (name nil)
            (reply nil))

        (when icon
          (let ((tag (format "character_%" icon)))
            (setq name (read-ini inter tag "name"))
            (setq reply (read-ini (format "/strings/%/character_%.ini"
                                          (lang)
                                          (read-ini inter tag "personality"))
                                  "events"
                                  "found_at_shop"))))

        (when (not name)
          (setq name (tr "Crewmember")))

        (when (not reply)
          (setq reply (if dog
                          (tr "<a:BOUNCE>BOWOWOWOW!")
                          (tr "You came back for me! <B:0> ...You did come back for me, right?"))))

        ;; Without an icon, show the question mark from the crew stats page.
        (setq reply (string (format "<c:%:%>" name (if icon icon 19)) reply))

        (if dog
            (progn
              (await (dialog* (tr "<c:Shopkeeper:7>Welcome to my shop! Let me know if you see any—")))
              (await (dialog* reply))
              (await (dialog* (tr "<c:Shopkeeper:7>...Is this your dog? Some goblins traded him to me for a sack of onions. <B:0> He's eaten three hams since. <B:0> Take him. Please."))))
            (progn
              (await (dialog* (tr "<c:Shopkeeper:7>Welcome to my shop! Let me know if you see any— <B:0> Oh! It's you! One of your crew turned up here a while back. <B:0> ")
                              (tr (case (lookup 'doing found)
                                    ('walk "Walked right in and asked me for directions.")
                                    ('heal "Keeps asking when the nurse will be back.")
                                    ('fight "Tried to fight my coat rack.")
                                    ('plunder "Tried to sell me some very suspicious goods.")
                                    ('repair "Fixed my roof without even asking.")
                                    ('extinguish "Keeps pouring water on my stove.")
                                    (else "Hasn't done a thing since.")))))
              (await (dialog* reply))))

        (let (([x . y] (find-crew-slot (tr "<c:Shopkeeper:7>No room? Oh no, you're not leaving without them! Here, take a ladder...")
                                       'ladder
                                       (tr "Place block (1x2):"))))
          (when xy
            (chr-del (opponent) (car xy) (cdr xy)))
          ;; Quests look for their passengers by id.
          (chr-id (chr-new (player) x y 'neutral props) (lookup 'id found)))

        (setq crew-lost (remove crew-lost found))
        (adventure-log-add (if dog 80 79) '())
        (when (not dog)
          (adv-var-store 'lost-crew-rescued true))
        (await (dialog* (if dog
                            (tr "The dog rejoined your crew!")
                            (format (tr "% rejoined your crew!") name))))
        (dialog (tr "<c:Shopkeeper:7>Now, where was I? Ah, yes. Let me know if you see anything you like! (When done, use the START menu to return to your sky chart!)"))))))
