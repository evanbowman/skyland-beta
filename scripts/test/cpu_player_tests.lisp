;;;
;;; cpu_player_tests.lisp
;;;
;;; I want to run these tests, but they're a bit heavy for gba... hence the
;;; separate file.
;;;

;; For the linter...
(global 'begin-test 'end-test 'assert-eq 'assert-v)

;; NOTE: in these two groups, each assertion is its own top-level form. Inside a
;; let or progn body, an error from any form but the last is discarded, so an
;; assertion there would never fail.

(begin-test "battle-estimate")

(terrain-set (player) 6)
(opponent-init 6 'neutral)

(global 'est-core 'est-cannon 'est-silo 'est-base)
(setq est-core '((power-core 2 13)))
(setq est-cannon '((power-core 1 13) (cannon 4 14)))
(setq est-silo '((power-core 1 13) (missile-silo 0 13)))

(defn est-vs (player-rooms opponent-rooms)
  (island-configure (player) player-rooms)
  (island-configure (opponent) opponent-rooms)
  (battle-estimate (player) (opponent)))

;; No weapons, no way to win.
(assert-eq nil (est-vs '((power-core 1 13)) est-core))

(setq est-base (est-vs est-cannon est-core))
;; One cannon against a bare power core, in seconds.
(assert-v (and (> est-base 5.2) (< est-base 5.3)))
;; Cannons fire at the opponent from the left: blocks to the left of the core
;; slow them down, blocks to the right don't.
(assert-v (> (est-vs est-cannon '((power-core 2 13) (hull 1 13) (hull 1 14)))
             est-base))
(assert-eq est-base
           (est-vs est-cannon '((power-core 2 13) (hull 4 13) (hull 4 14))))
;; A covered row doesn't matter while another row to the core is open.
(assert-eq est-base (est-vs est-cannon '((power-core 2 13) (hull 1 13))))
(assert-v (< (est-vs '((power-core 1 13) (cannon 4 14) (cannon 4 13)) est-core)
             est-base))
(assert-v (> (est-vs est-cannon '((power-core 2 13) (power-core 4 13)))
             est-base))

;; Missiles come from above.
(setq est-base (est-vs est-silo est-core))
(assert-v (> (est-vs est-silo '((power-core 2 13) (hull 2 12) (hull 3 12)))
             est-base))
(assert-eq est-base
           (est-vs est-silo '((power-core 2 13) (hull 1 13) (hull 1 14))))

;; The opponent fires at the player from the right.
(island-configure (opponent) '((power-core 2 13) (cannon 1 14)))
(island-configure (player) '((power-core 1 13)))
(setq est-base (battle-estimate (opponent) (player)))
(island-configure (player) '((power-core 1 13) (hull 3 13) (hull 3 14)))
(assert-v (> (battle-estimate (opponent) (player)) est-base))
(island-configure (player) '((power-core 1 13) (hull 0 13) (hull 0 14)))
(assert-eq est-base (battle-estimate (opponent) (player)))

;; Each side's weapons stop firing once the other side digs through to them.
;; Shielding our cannon keeps it firing, so we win sooner.
(island-configure (opponent) '((power-core 2 13) (hull 0 13) (hull 1 13)
                               (cannon 0 14) (hull 1 14)))
(setq est-cannon '((power-core 0 13) (hull 2 13) (hull 3 13) (hull 2 14)
                   (cannon 3 14)))
(island-configure (player) est-cannon)
(setq est-base (battle-estimate (player) (opponent)))
(island-configure (player) (cons '(forcefield 4 14) est-cannon))
(assert-v (< (battle-estimate (player) (opponent)) est-base))
;; With weapon losses turned off, the forcefield changes nothing.
(engine-set "ai_attrition" 0)
(setq est-base (battle-estimate (player) (opponent)))
(island-configure (player) est-cannon)
(assert-eq est-base (battle-estimate (player) (opponent)))
(engine-set "ai_attrition" 50)

;; Ion fire only damages ion-sensitive blocks, such as forcefields and reactors,
;; and passes through everything else. Fizzlers stop it.
(setq est-cannon '((power-core 1 13) (ion-cannon 4 14)))
(assert-eq nil (est-vs est-cannon est-core))
(setq est-base (est-vs est-cannon '((reactor 2 12))))
(assert-v est-base)
(assert-eq est-base
           (est-vs est-cannon '((reactor 2 12) (hull 1 12) (hull 1 13)
                                (hull 1 14))))
(assert-eq nil (est-vs est-cannon '((reactor 2 12) (ion-fizzler 1 11)
                                    (ion-fizzler 1 13))))
;; Ion fire helps cannons through forcefields, but not through hull.
(setq est-silo '((power-core 2 13) (forcefield 1 13) (forcefield 1 14)))
(setq est-base (est-vs '((power-core 1 13) (cannon 4 14)) est-silo))
(assert-v (< (est-vs '((power-core 1 13) (cannon 4 14) (ion-cannon 4 13))
                     est-silo)
             est-base))
(setq est-silo '((power-core 2 13) (hull 1 13) (hull 1 14)))
(assert-eq (est-vs '((power-core 1 13) (cannon 4 14)) est-silo)
           (est-vs '((power-core 1 13) (cannon 4 14) (ion-cannon 4 13))
                   est-silo))

(unbind 'est-vs 'est-core 'est-cannon 'est-silo 'est-base)

(end-test)


(begin-test "offline-vs-layouts")

;; Each starting layout is named and lists the core first. Its rooms must exist,
;; fit the four-tile-wide island, and not overlap. An error raised inside map's
;; lambda would just be returned and dropped, so problems are collected and
;; checked afterwards.
(global 'layout-problems 'layout-tiles)
(setq layout-problems nil)
(defn layout-problem (what)
  (setq layout-problems (cons what layout-problems)))
(map (lambda (entry)
       (let ((name (car entry)))
         (when (not (string? name))
           (layout-problem (list 'unnamed entry)))
         (when (not (equal 'power-core (car (car (cdr entry)))))
           (layout-problem (list name 'core-not-first)))
         (setq layout-tiles nil)
         (map (lambda (room)
                (let ((sz (lookup 'size (room-meta (car room)))))
                  (if (not sz)
                      (layout-problem (list name 'unknown room))
                    (map (lambda (dx)
                           (map (lambda (dy)
                                  (let ((x (+ (get room 1) dx))
                                        (y (+ (get room 2) dy)))
                                    (when (or (> x 3)
                                              (> y 14)
                                              (contains layout-tiles
                                                        (+ (* x 16) y)))
                                      (layout-problem (list name 'misplaced room)))
                                    (setq layout-tiles
                                          (cons (+ (* x 16) y) layout-tiles))))
                                (range 0 (cdr sz))))
                         (range 0 (car sz))))))
              (cdr entry))))
     (eval-file "/scripts/offline_vs/layouts.lisp"))
(assert-eq nil layout-problems)
(unbind 'layout-problems 'layout-tiles 'layout-problem)

(end-test)


(begin-test "offline-vs-opponent")

;; The opponent's island is worth up to the coins, and not trivially little.
(terrain-set (player) 4)
(island-configure (player) '((power-core 1 13)))
(opponent-init 8 'hostile)
(let ((value (offline-vs-opponent 22000)))
  (assert-v (> value 11000))
  (assert-v (< value 23100))
  (assert-v (> (length (rooms (opponent))) 5)))

(end-test)


(begin-test "ai-plan")

(terrain-set (player) 6)
(opponent-init 6 'neutral)
;; Where islands sit in a battle (see sandbox/new.lisp). Traced shots need the
;; enemy off to the side, not on top of us.
(island-set-pos (player) 10 374)
(island-set-pos (opponent) (+ 250 (* 16 (- 10 6))) 374)

(global 'armed-player 'test-plan)
(setq armed-player '((power-core 1 13) (cannon 4 14)))

(defn plan-for-opponent (player-rooms opponent-rooms coins)
  (island-configure (player) player-rooms)
  (island-configure (opponent) opponent-rooms)
  (ai-plan (opponent) (player) coins))

(defn category-of (plan)
  (lookup 'category (room-meta (get plan 1))))

;; Unarmed, with coins: arm up.
(setq test-plan (plan-for-opponent armed-player '((power-core 2 13)) 5000))
(assert-eq 'build (car test-plan))
(assert-eq 'weapon (category-of test-plan))

;; Broke, with nothing worth selling.
(assert-eq nil (plan-for-opponent armed-player '((power-core 2 13)) 0))

;; Armed, but the core is exposed to cannon fire from the left, and only walls
;; are affordable. The only supported spot in front of the core sits on top of
;; our cannon.
(setq test-plan (plan-for-opponent armed-player
                                   '((power-core 2 13) (cannon 1 14))
                                   300))
(assert-eq 'build (car test-plan))
(assert-eq 'wall (category-of test-plan))
(assert-eq '(1 13) (cddr test-plan))

;; A cannon costs more than we have, but selling a hull that guards nothing
;; covers the difference.
(assert-eq '(salvage 4 13)
           (plan-for-opponent armed-player '((power-core 2 13) (hull 4 13)) 900))

;; The same exposed-core case from the player's side, where shots come from the
;; right.
(island-configure (opponent) '((power-core 2 13) (cannon 1 14)))
(island-configure (player) '((power-core 1 13) (cannon 3 14)))
(setq test-plan (ai-plan (player) (opponent) 300))
(assert-eq 'build (car test-plan))
(assert-eq 'wall (category-of test-plan))
(assert-eq '(3 13) (cddr test-plan))

;; Never block our own weapons. A hull on top of the missile silo would guard
;; the core's cheapest column, but the silo's missiles would hit it.
(terrain-set (opponent) 2)
(island-configure (opponent)
                  '((power-core 0 13) (missile-silo 0 11) (hull 1 12)))
(island-configure (player) '((power-core 1 13) (missile-silo 3 13)))
(assert-v (not (equal '(build hull 0 10) (ai-plan (opponent) (player) 300))))

;; Also past something already in the way, which the missiles will clear.
(island-configure (opponent)
                  '((power-core 0 13) (missile-silo 0 11) (shrubbery 0 10)
                    (hull 1 12)))
(chr-new (opponent) 0 12 'hostile nil)
(setq test-plan (ai-plan (opponent) (player) 300))
(chr-del (opponent) 0 12)
(assert-v (not (equal '(build hull 0 9) test-plan)))

;; Same for a drone bay, which launches from the tiles just above it: those are
;; the only spots that would shield the core's open row.
(terrain-set (opponent) 4)
(island-configure (opponent)
                  '((power-core 2 13) (drone-bay 0 14) (missile-silo 3 11)))
;; Crew keep the bay and silo from being sold.
(chr-new (opponent) 0 14 'hostile nil)
(chr-new (opponent) 3 12 'hostile nil)
(island-configure (player) '((power-core 1 13) (cannon 4 14)))
(setq test-plan (ai-plan (opponent) (player) 300))
(assert-v (not (equal '(build hull 0 13) test-plan)))
(assert-v (not (equal '(build hull 1 13) test-plan)))
(chr-del (opponent) 0 14)
(chr-del (opponent) 3 12)

;; With its core walled in, the cheapest way to win a cannon duel is a
;; forcefield in front of our exposed cannon (forcefields need a workshop).
(terrain-set (opponent) 6)
(island-configure (opponent) '((power-core 2 13) (hull 0 13) (hull 1 13)
                               (cannon 0 14) (hull 1 14)))
(island-configure (player) '((power-core 0 13) (workshop 0 11) (hull 2 13)
                             (hull 3 13) (hull 2 14) (cannon 3 14)))
(assert-eq '(build forcefield 4 14) (ai-plan (player) (opponent) 300))
;; Never sell the workshop, or our only weapon, to pay for something else.
(setq test-plan (ai-plan (player) (opponent) 1000))
(assert-v (not (equal '(salvage 0 11) test-plan)))
(assert-v (not (equal '(salvage 3 14) test-plan)))

(island-set-pos (player) 0 0)
(island-set-pos (opponent) 0 0)

;; Behind forcefields, a reactor is open to ion fire, which does the most for
;; its coins there.
(setq test-plan
      (plan-for-opponent '((reactor 0 12) (forcefield 2 12) (forcefield 2 13)
                           (forcefield 2 14) (forcefield 0 11)
                           (forcefield 1 11))
                         '((power-core 2 13) (workshop 0 13))
                         2000))
(assert-eq 'ion-cannon (get test-plan 1))

(unbind 'plan-for-opponent 'category-of 'armed-player 'test-plan)

(end-test)
