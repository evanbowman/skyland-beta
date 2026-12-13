;;;
;;; apitest.lisp
;;;
;;; This test case file tests for the correct behavior of the SKYLAND LISP
;;; SDK. It is in a separate file to allow for running unittest.lisp with the
;;; command line build of the SKYLAND LISP interpreter -- the functions tested
;;; in this file require the Skyland executable.
;;;


(global 'put 'temp)

(setq put log)
(global 'current-test)


(defn assert-v (v)
  (when (not v)
    (error (format "In test %: assert failed! %" current-test v))))

(defn assert-eq (lhs rhs)
  (when (not (equal lhs rhs))
    (error (format "In test %: expected % not equal %"
                   current-test
                   lhs
                   rhs))))


(defn begin-test (name)
  (setq current-test name)
  (let ((msg (string "Running tests: " name "...")))
    (when (bound? 'regr-print)
      (regr-print msg 1 3))
    (put msg)))

(defn end-test ()
  (put " passed!")
  (setq current-test nil))

(defn ensure (result)
  (when (error? result)
    (fatal result)))



(begin-test "pools")

(global 'pools)
(setq pools (mem-pools))
(assert-v (not (nil? (find 'entity-mem pools))))
(assert-v (not (nil? (find 'room-mem pools))))
(assert-v (not (nil? (find 'dynamic-texture-pool pools))))
(assert-v (not (nil? (find 'entity-list-node pools))))
(assert-v (not (nil? (find 'scenes pools))))
(assert-v (not (nil? (find 'scratch-buffers pools))))

(when (equal (device-info 'name) "GameboyAdvance")
  (assert-v (not (nil? (find 'receive-packet-pool pools))))
  (assert-v (not (nil? (find 'transmit-packet-pool pools)))))



(setq temp (mem-pool-info 0))
(assert-v (assoc 'size (cdr temp)))
(assert-v (assoc 'used (cdr temp)))
(assert-v (assoc 'count (cdr temp)))


(defn pool-usage (pool-sym)
  (let ((sym pool-sym))
    (let ((matched (filter (lambda (p)
                             (equal sym (car (mem-pool-info p))))
                           (range 0 (length pools)))))
      (apply + (map (lambda (pl)
                      (lookup 'used (cdr (mem-pool-info pl))))
                    matched)))))

(island-configure (player) '())
(opponent-init 3 'neutral)
(island-configure (opponent) '())

(assert-eq 0 (pool-usage 'room-mem))
(island-configure (player) '((power-core 1 13)))
(assert-eq 1 (pool-usage 'room-mem))
(room-del (player) 1 13)
(assert-eq 0 (pool-usage 'room-mem))

(assert-eq 0 (pool-usage 'entity-mem))
(island-configure (player) '((power-core 1 13)))
(chr-new (player) 1 14 'neutral nil)
(assert-eq 1 (pool-usage 'entity-mem))
(room-del (player) 1 13)
(assert-eq 0 (pool-usage 'entity-mem))

(unbind 'pool-usage)

(end-test)



(begin-test "isle")

(opponent-init 4 'neutral)

(assert-v (wrapped? (player)))
(assert-v (wrapped? (opponent)))

(assert-v (not (equal (player) (opponent))))
(assert-eq (player) (player))

(assert-eq (type (player)) 'isle)

(assert-v (error? (unwrap (player)))) ; cannot unwrap custom userdata
(assert-v (error? (unwrap (opponent))))

(assert-eq "{isle:player}" (string (player)))
(assert-eq "{isle:opponent}" (string (opponent)))

(terrain-set (player) 4)

(island-configure
 (player)
 '((power-core 1 13)
   (cannon 3 13)
   (cannon 3 14)))

(assert-eq 3 (length (rooms (player))))
(groups-add 'Up 3 13)
(assert-eq '((3 . 13)) (lookup 'Up (groups)))
(groups-reset)
(assert-eq nil (lookup 'Up (groups)))

(assert-eq 2 (room-count (player) 'cannon))
(room-new (player) '(cannon 3 12))
(assert-eq 3 (room-count (player) 'cannon))
(assert-eq '(power-core 1 13) (room-load (player) 1 13))
(assert-v (room-is-critical (player) 1 13))
(room-new (player) '(power-core 1 11))
(assert-v (not (room-is-critical (player) 1 13)))

(assert-eq (chr-slots (player)) '((2 . 14) (2 . 12) (1 . 14) (1 . 12)))
(assert-eq (construction-sites (player) '(1 . 2)) '((0 . 13) (1 . 9) (2 . 9) (3 . 10)))
(assert-eq (construction-sites (player) '(2 . 2)) '((1 . 9) (2 . 9)))
(assert-eq (construction-sites (player) '(3 . 2)) '((1 . 9)))

(room-new (player) '(cargo-bay 0 13))
(cargo-set (player) 0 13 "cargo-test")
(assert-eq "cargo-test" (cargo (player) 0 13))

(assert-eq 4 (terrain (player)))

(opponent-init 7 'hostile)
(assert-eq (terrain (opponent)) 7)

(room-mut (player) 0 13 'missile-silo)
(assert-eq '(missile-silo 0 13) (room-load (player) 0 13))

(assert-eq 240 (lookup 'max-hp (room-meta 'hull)))

;; While some of these fields come from configuration files, and changing them
;; could break regression, in practice, cannon health, cost, and power usage are
;; unlikely to change frequently.
(let ((prev-lang (lang)))
  ;; NOTE: the room name string returned by room-meta is dependent on which
  ;; language is currently configured in game settings.
  (lang-set "english")
  (let ((info (room-meta 'cannon)))
    (lang-set prev-lang)
    (assert-eq info
               '((name . "cannon")
                 (size 1 . 1)
                 (ico1 . 552)
                 (ico2 . 536)
                 (pwr . 34)
                 (cost . 1000)
                 (max-hp . 200)
                 (category . weapon)))))


(end-test)


(begin-test "world graph")

(wg-generate)
(assert-eq
 (wg-nodes)
 '((1 0 . 5) (3 4 . 7) (2 8 . 5) (3 12 . 5) (3 16 . 4) (5 20 . 7) (9 7 . 11) (8 17 . 7) (9 19 . 10) (9 16 . 11) (3 20 . 1) (3 11 . 11) (9 7 . 8) (6 3 . 11) (9 17 . 1) (9 10 . 2) (8 11 . 8) (3 14 . 8)))

(assert-eq (wg-path '(0 . 5) '(8 . 5))
           '((0 . 5) (4 . 7) (8 . 5)))

(end-test)


(begin-test "chr")

(island-configure
 (player)
 '((power-core 1 13)))

(setq temp (chr-new (player) 1 14 'neutral '((icon . 1))))
(assert-v (not (equal temp (chr-new (player) 1 14 'neutral nil))))
(assert-eq (chrs (player)) '((1 14 (icon . 1) (id . 2)) (1 14 (id . 3))))
(assert-eq (load-commentary "regression_test") "Working!")
(chr-del (player) 1 14)
(chr-del (player) 1 14)
(assert-eq (load-commentary "regression_test") nil)

(end-test)


(begin-test "misc")

;; Just make sure that reading a non-existent ini key returns nil...
(assert-eq nil (read-ini "/strings/english/character_inter.ini"
                         "character_1"
                         "welcomes_9000"))

(assert-eq (property-match prop-workshop-required)
           '(forcefield radiator mycelium ion-cannon flak-gun annihilator
             manufactory power-core solar-cell backup-core overdrive-core
             radar transporter replicator drone-bay))

(assert-eq (property-match prop-not-constructible)
           '(overdrive-core balloon ladder+ stairwell+ stairwell++ cargo-bay
             crane water ice escape-beacon code basalt snow market-stall))

(assert-eq (property-match prop-plugin)
           '())

(assert-eq (property-match prop-manufactory-required)
           '(forcefield* energized-hull ion-fizzler cloak mirror-hull
             stacked-hull arc-gun nemesis fire-charge sylph-cannon decimator
             spark-cannon rocket-bomb reactor chaos-core portal dynamite-ii
             deflector))

(assert-eq (property-match prop-tutorial-disabled)
           '(bronze-hull radiator cloak mirror-hull stacked-hull mycelium
             annihilator spark-cannon rocket-bomb warhead backup-core windmill
             ladder ladder+ stairwell+ stairwell++ bridge portal crane
             weather-engine water water-source dynamite dynamite-ii
             targeting-computer escape-beacon phase-shifter visualizer))

(assert-eq (property-match prop-locked-by-default)
           '(bronze-hull radiator mirror-hull mycelium annihilator spark-cannon
             windmill bridge weather-engine dynamite dynamite-ii bell
             tuning-crystal speaker synth visualizer statue lady-liberty
             fountain coconut-palm lemon-tree banana-plant masonry market-stall))

(assert-eq (property-match prop-roof-hidden)
           '(hull bronze-hull forcefield forcefield* energized-hull ion-fizzler
             radiator cloak mirror-hull stacked-hull mycelium barrier cannon
             ion-cannon flak-gun arc-gun nemesis fire-charge sylph-cannon
             decimator annihilator spark-cannon incinerator beam-gun particle-lance
             ballista missile-silo rocket-bomb splitter warhead solar-cell
             windmill balloon crane weather-engine water water-source ice
             dynamite dynamite-ii radar targeting-computer escape-beacon
             drone-bay deflector amplifier phase-shifter bell tuning-crystal
             speaker synth visualizer statue lady-liberty fountain torch
             coconut-palm lemon-tree sunflower shrubbery banana-plant masonry
             code basalt snow market-stall canvas))

(assert-eq (property-match prop-has-chimney)
           '(power-core reactor backup-core war-engine chaos-core overdrive-core))

(assert-eq (property-match prop-chimney-hidden)
           '(forcefield forcefield* ion-fizzler cloak cannon fire-charge sylph-cannon
             spark-cannon incinerator beam-gun particle-lance ballista missile-silo
             rocket-bomb splitter warhead solar-cell windmill balloon bridge
             weather-engine water water-source ice radar bell tuning-crystal
             speaker synth visualizer statue lady-liberty fountain coconut-palm
             lemon-tree sunflower shrubbery banana-plant code basalt market-stall
             canvas))

(assert-eq (property-match prop-takes-ion-damage)
           '(forcefield forcefield* energized-hull ion-fizzler cloak reactor
             targeting-computer deflector amplifier phase-shifter))

(assert-eq (property-match prop-cancels-ion-damage)
           '(ion-fizzler))

(assert-eq (property-match prop-flag-mount)
           '(hull bronze-hull radiator mirror-hull stacked-hull mycelium barrier
             crane weather-engine dynamite dynamite-ii targeting-computer
             deflector amplifier torch))

(assert-eq (property-match prop-fragile)
           '(windmill balloon bridge water water-source ice bell tuning-crystal
             speaker synth visualizer statue lady-liberty fountain torch
             coconut-palm lemon-tree sunflower shrubbery banana-plant masonry
             code basalt snow market-stall canvas))

(assert-eq (property-match prop-adventure-only)
           '(crane))

(assert-eq (property-match prop-sandbox-only)
           '(barrier incinerator beam-gun particle-lance ballista splitter
             warhead war-engine plundered-room torch canvas))

(assert-eq (property-match prop-fluid)
           '(water water-source))

(assert-eq (property-match prop-destroy-special)
           '(forcefield forcefield* power-core reactor war-engine water water-source))

(assert-eq (property-match prop-salvage-disabled)
           '(mycelium dynamite dynamite-ii))

(assert-eq (property-match prop-multiplayer-disabled)
           '(fire-charge spark-cannon incinerator rocket-bomb splitter windmill balloon
             bridge crane weather-engine ice escape-beacon deflector phase-shifter bell
             tuning-crystal speaker synth visualizer statue lady-liberty fountain torch
             coconut-palm lemon-tree sunflower shrubbery banana-plant code basalt snow
             market-stall))

(assert-eq (property-match prop-sk-forever-disabled)
           '(crane escape-beacon))

(assert-eq (property-match prop-fireproof)
           '(forcefield forcefield* barrier bulkhead-door water water-source ice
             masonry basalt))

(assert-eq (property-match prop-highly-flammable)
           '(mycelium dynamite dynamite-ii torch coconut-palm lemon-tree sunflower
             shrubbery banana-plant))

(assert-eq (property-match prop-habitable)
           '(ion-fizzler decimator workshop manufactory power-core reactor
             backup-core war-engine chaos-core overdrive-core balloon stairwell
             ladder ladder+ stairwell+ stairwell++ bridge portal bulkhead-door
             infirmary cargo-bay transporter replicator plundered-room))

(assert-eq (property-match prop-generates-heat)
            '(radiator))

(assert-eq (property-match prop-big-explosion)
           '(cannon ion-cannon flak-gun arc-gun nemesis fire-charge sylph-cannon
             decimator annihilator spark-cannon incinerator beam-gun
             particle-lance ballista missile-silo rocket-bomb splitter warhead
             overdrive-core dynamite dynamite-ii))

(assert-eq (property-match prop-singleton)
            '(windmill targeting-computer))

(assert-eq (property-match prop-human-only)
           '(reactor solar-cell drone-bay))

(assert-eq (property-match prop-sylph-only)
           '(cloak sylph-cannon deflector amplifier phase-shifter))

(assert-eq (property-match prop-goblin-only)
            '(nemesis decimator chaos-core))


(end-test)



(begin-test "cart")

(assert-eq "image" (read-ini "/strings/english/cart/cart7.ini"
                             "contents"
                             "type"))

(assert-eq "SKYLAND" (car (cart-info 0)))

(end-test)



(begin-test "hooks")

(assert-v (and (bound? 'on-fadein)
               (bound? 'on-converge)
               (bound? 'on-dialog-closed)
               (bound? 'on-room-destroyed)
               (bound? 'on-victory)
               (bound? 'on-crew-died)
               (bound? 'on-shop-item-sel)
               (bound? 'on-shop-enter)))

(end-test)



(begin-test "misc")

(coins-set 55)
(assert-eq 55 (coins))
(coins-add 40)
(assert-eq (coins) 95)

(when (not (equal (device-info 'name) "PC"))
  ;; This has to be true to get into the regression module.
  (assert-v (is-developer-mode)))

(assert-eq 15 ((eval-file "/scripts/data/test-eval.lisp") 5))

(end-test)



(begin-test "file")
(exit-stress-gc-mode)

;; This file that we're running must exist...
(assert-v (file-exists? "/scripts/test/unittest.lisp"))

(setq temp (file-open "/scripts/data/test-data.txt"))

(assert-eq "Here's some text..."
           (bytes-to-string (filter (lambda (c)
                                      ;; Some files, particularly the ones
                                      ;; appended to ROM, have trailing null
                                      ;; bytes for padding purposes. Also,
                                      ;; filter out the ending newline.
                                      (and (> c 0)
                                           (not (equal c 10))
                                           (not (equal c 13)))) ;; carriage return
                                    (file-read temp 0 (file-size temp)))))


(when (equal (device-info 'name) "GameboyAdvance")
  (let ((f (file-open "/scripts/stdlib.lisp")))
    (assert-v (and (error? f)
                   (equal (error-info f)
                          "file too large to load!")))))


(let ((file (file-open "/test.dat"))
      (str "some text!"))

  (ensure (assert-eq "{file:/test.dat}" (string file)))

  (file-write! file 0 (string-to-bytes str))
  (file-store file)

  (setq file (file-open "/test.dat"))
  (ensure (assert-eq str (bytes-to-string (file-read file 0 (length str)))))

  ;; Append the string again, to the end of the file. Later, we'll read it back
  ;; and make sure that there are two copies of the string back-to-back.
  (file-write! file -1 (string-to-bytes str))
  (file-store file)

  (setq file (file-open "/test.dat"))
  (ensure (assert-eq (string str str) (bytes-to-string (file-read file 0 (* 2 (length str))))))
  (assert-eq (file-size file) (* 2 (length str))))


(assert-v (file-exists? "/test.dat"))
(file-unlink "/test.dat")
(when (not (equal (device-info 'name) "PC"))
  ;; FIXME: this doesn't work on PC
  (assert-v (not (file-exists? "/test.dat"))))

;; The two stores above outlive the unlink as old revisions.
(defn rev-test-deleted? (path)
  (filter (lambda (p) (equal p path)) (file-deleted)))

(let ((revs (file-revisions "/test.dat"))
      (str "some text!"))
  (ensure (assert-v (> (length revs) 1)))
  (ensure (assert-eq "/test.dat;0" (car revs)))
  (ensure (assert-eq "/test.dat;-1" (cadr revs)))
  (ensure (assert-v (rev-test-deleted? "/test.dat")))

  (let ((file (file-open "/test.dat;0")))
    (ensure (assert-eq (string str str)
                       (bytes-to-string
                        (file-read file 0 (* 2 (length str)))))))

  (ensure (assert-v (file-restore "/test.dat;-1")))
  (ensure (assert-v (not (rev-test-deleted? "/test.dat"))))
  (let ((file (file-open "/test.dat")))
    (ensure (assert-eq str (bytes-to-string
                            (file-read file 0 (file-size file))))))
  (file-unlink "/test.dat"))

;; Restoring either half of an adventure save restores the matching other half.
(defn rev-test-write (path str)
  (let ((f (file-open path)))
    (file-write! f 0 (string-to-bytes str))
    (file-store f)))

(defn rev-test-read (path)
  (let ((f (file-open path)))
    (bytes-to-string (file-read f 0 (file-size f)))))

(rev-test-write "/test/adventure.dat" "dat-1")
(rev-test-write "/test/adventure.lisp" "lsp-1")
(rev-test-write "/test/adventure.dat" "dat-2")
(rev-test-write "/test/adventure.lisp" "lsp-2")

(ensure (assert-v (file-restore "/test/adventure.dat;-1")))
(ensure (assert-eq "dat-1" (rev-test-read "/test/adventure.dat")))
(ensure (assert-eq "lsp-1" (rev-test-read "/test/adventure.lisp")))

(ensure (assert-v (file-restore "/test/adventure.lisp;-1")))
(ensure (assert-eq "dat-2" (rev-test-read "/test/adventure.dat")))
(ensure (assert-eq "lsp-2" (rev-test-read "/test/adventure.lisp")))

(file-unlink "/test/adventure.dat")
(file-unlink "/test/adventure.lisp")


(end-test)


(begin-test "autoload")

(apply global --autoload-symbols) ; Define lazy loaded functions for the linter.
(foreach (lambda (sym)
           (assert-v (lambda? (--on-autoload sym))))
         --autoload-symbols)

;; Accessing a variable not in the autoload list should produce an error
(assert-v (error? autoload-test))
;; After adding a variable to the autoload list, it should be possible to
;; reference that value.
(push-set '--autoload-symbols 'autoload-test)
(assert-eq 55 (autoload-test 8))
;; Running gc collects any existing autoload function implementations.
(gc)
(assert-v (not (bound? 'autoload-test)))
(assert-eq 55 (autoload-test 8)) ; loaded again when accessed
(gc)
(setq --autoload-symbols (remove --autoload-symbols 'autoload-test))
(assert-v (error? autoload-test)) ; symbol is no longer registered for autoload

;; Later, when the linter validates this file itself, it will see that
;; autoload-test is referenced but not bound (we removed it from the autoload
;; list above). Declare it as a global to suppress this expected error.
(global 'autoload-test)

(assert-eq 767268228 (hash '(8 . 7)))

(end-test)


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


(regr-print "All tests passed!" 1 3)

(unbind 'begin-test
        'end-test
        'ensure
        'put)

(regr-print "Linting all scripts!" 1 3)

(global 'test-delay
        'load-library-cached
        'build-library) ; for the linter

(setq temp 0)

;; This includes variable declarations that are not processed at startup. The
;; linter needs them!
(eval-file "/scripts/adventure_vars.lisp")

(let ((last nil))
  (filesystem-walk
   "/"
   (lambda (path)
     (when (ends-with path ".lisp")
       (+= temp 1)
       (let ((indent 1)
             (y 5)
             (spl (split path "/")))
         (if (< (length spl) (length last))
             ;; Clean up lines if the directory depth is less than last printed.
             (foreach (lambda (yy)
                        (regr-print "" 1 (+ y (- yy 1))))
                      (range (length spl) (length last))))
         (setq last spl)
         (foreach (lambda (dir)
                    (regr-print dir indent y)
                    (+= indent 2)
                    (+= y 1))
                  (cdr spl))
         (let ((r (lint-file path)))
           (if (error? r)
               (fatal (string "in file " (string-join (cdr spl) "/")
                              ": " (error-info r))))))))))


;; Clear directory listing from screen.
(foreach (lambda (y)
           (regr-print "" 1 y))
         (range 5 10))


(defn/temp cdddr (v)
  (cdr (cddr v)))


(defn visit-strings (expr callback within-tr)
  (cond
    ((list? expr)
     (let ((is-tr (or within-tr (equal (car expr) 'tr))))
       (foreach (lambda (sub-expr)
                  (visit-strings sub-expr callback is-tr))
                expr)))
    ((pair? expr)
     (visit-strings (car expr) callback within-tr)
     (visit-strings (cdr expr) callback within-tr))
    ((string? expr)
     (when within-tr
       (callback expr)))))


(defn/temp verify-translation-linkage (locale path)
  (let* ((tr-data (eval-file path))
         (path-sep "/")
         (path-suffix (string-join (cdddr (split path path-sep)) path-sep))
         (script (string "/scripts/" path-suffix))
         (missing nil))
    (when (file-exists? script)
      (regr-print path-suffix 2 7)
      (let ((script-data (read-file script)))
        (foreach (lambda (expr)
                   (visit-strings expr (lambda (str)
                                         (when (not (lookup str tr-data))
                                           (push missing str)))
                                  false))
                 script-data)))
    (when missing
      (fatal (format "No % translation for text: %"
                     locale
                     (car missing))))))


;; NOTE: these checks are too time-consuming to run on the gba. The nighly
;; regression system, using the desktop build of the game, runs these
;; localization string checks.
(let ((lang-opts (map cdr (eval-file "/strings/lang.lisp"))))
  (foreach (lambda (locale)
             (regr-print "                              " 0 5)
             (regr-print (string "verifying localization: " locale) 1 5)
             (filesystem-walk (string "/strings/" locale)
                              (lambda (path)
                                (when (ends-with path ".lisp")
                                  (verify-translation-linkage locale path)))))
           lang-opts))



(foreach (lambda (y)
           (regr-print "" 1 y))
         (range 5 10))


(assert-eq 9 (lisp-mem-stack-used))

(unbind 'assert-v
        'assert-eq)
