;;;
;;; test/ai-match.lisp
;;;
;;; Sets up an AI-vs-AI match (desktop: --ai-match=<seed>, see
;;; tools/ai_match.py). Optional settings, declared and set beforehand with
;;; --match-eval, e.g. (global 'match-mirror) (setq match-mirror 1)
;;;   match-size      procgen enemy count, larger means bigger islands
;;;   match-mirror    when 1, both sides get the same island
;;;   match-ai-build  engine var ai_build: 0 off, 1 both, 2 opponent, 3 player
;;;   match-budget    engine var ai_build_budget, percent of island value
;;;   match-attrition engine var ai_attrition, percent (0 turns it off)
;;;   match-focus     engine var ai_focus: weapons fire together at the
;;;                   easiest enemy weapon or power room. 0 off, 1 both,
;;;                   2 opponent, 3 player
;;;   match-castle    a castle saved by offline VS (/vs/castle_<n>.lisp). It
;;;                   becomes the player's island, and the opponent is
;;;                   generated as in offline VS. Then ai-build and focus
;;;                   default to 2, so only the opponent builds and focuses,
;;;                   as in offline VS.
;;;   match-opponent-coins
;;;                   with match-castle, the opponent's coins as a percent of
;;;                   the castle's, as offline VS's difficulty setting does.
;;;                   By default, what the castle's match used.
;;;   match-weather   a weather id for (weather-set), e.g. 7 for night
;;;


(eval-file "/scripts/reset_hooks.lisp")

(global 'match-seed) ;; Bound by the engine; global leaves the value alone.

;; Unset settings are nil. Note that 0 is false, so test for nil instead.
(defn/temp setting (sym default)
  (if (and (bound? sym) (not (equal (eval sym) nil)))
      (eval sym)
    default))

(let ((size (setting 'match-size (+ 2 (mod match-seed 9))))
      (mirror (setting 'match-mirror nil))
      (castle (setting 'match-castle nil))
      (ai-build (setting 'match-ai-build (if (bound? 'match-castle) 2 1)))
      (budget (setting 'match-budget 50))
      (attrition (setting 'match-attrition 50))
      (opponent-coins (setting 'match-opponent-coins nil)))

  (engine-set "ai_focus" (setting 'match-focus (if castle 2 0)))

  (engine-set "ai_build" ai-build)
  (engine-set "ai_build_budget" budget)
  (engine-set "ai_attrition" attrition)
  (engine-set "ai_build_log" 1)
  (engine-set "battle_estimate_log" 1)

  (let ((weather (setting 'match-weather nil)))
    (if weather
        (weather-set weather)))

  (foreach (lambda (chr) (chr-del (player) (car chr) (get chr 1)))
           (chrs (player)))

  (if castle
      (progn
        (terrain-set (player) (lookup 'terrain castle))
        (island-configure (player) (lookup 'rooms castle))
        (foreach (lambda (chr)
                   (chr-new (player) (car chr) (get chr 1) 'neutral nil))
                 (lookup 'crew castle))
        (opponent-init 8 'hostile)
        (offline-vs-opponent
         (if opponent-coins
             (/ (* opponent-coins (lookup 'coins castle)) 100)
           (if (lookup 'opponent-coins castle)
               (lookup 'opponent-coins castle)
             (lookup 'coins castle))))
        (coins-set 0))
    (progn
      ;; Generate an island against a minimal one, and move it to the player's
      ;; side. The opponent is then generated against that island.
      (terrain-set (player) 4)
      (island-configure (player) '((power-core 1 13)))
      (opponent-init 8 'hostile)
      (opponent-generate size)
      (clone-isle (opponent) (player))

      (if mirror
          (clone-isle (player) (opponent))
        (progn
          (opponent-init 8 'hostile)
          (opponent-generate size)))

      ;; An AI on the player's island spends the player's coins, so match the
      ;; opponent's starting budget.
      (coins-set (/ (* budget
                       (apply + (map (lambda (room)
                                       (lookup 'cost (room-meta (car room))))
                                     (rooms (player)))))
                    100)))))
