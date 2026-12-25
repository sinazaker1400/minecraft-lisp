;;;; Headless tests for :minecraft/core.  Run from the repo root:
;;;;   sbcl --non-interactive --load tests/run-tests.lisp
;;;; Exits non-zero if any check fails.  No SDL/OpenGL needed.

(require :asdf)
(push (truename "./") asdf:*central-registry*)
(asdf:load-system :minecraft/core)

(in-package :minecraft-3d)

(defparameter *failures* 0)
(defparameter *checks* 0)

(defmacro check (description form)
  `(progn
     (incf *checks*)
     (unless ,form
       (incf *failures*)
       (format t "~&FAIL: ~A~%  ~S~%" ,description ',form))))

(defun chunk-snapshot (chunk)
  (let ((blocks (chunk-blocks chunk))
        (out '()))
    (dotimes (x +chunk-size+)
      (dotimes (y +chunk-size+)
        (dotimes (z +chunk-size+)
          (push (aref blocks x y z) out))))
    (nreverse out)))

;;; Seed parsing and genome determinism.
(check "numeric string seed parses like the integer"
       (= (parse-seed "123456789") 123456789))
(check "text seed is stable"
       (= (parse-seed "hello") (parse-seed "hello")))
(let ((a (make-genome-from-seed 42))
      (b (make-genome-from-seed "42"))
      (c (make-genome-from-seed 43)))
  (check "same seed, same gravity"
         (= (genome-gravity a) (genome-gravity b)))
  (check "same seed, same palette"
         (= (genome-palette-shift a) (genome-palette-shift b)))
  (check "different seed, different world laws"
         (or (/= (genome-gravity a) (genome-gravity c))
             (/= (genome-palette-shift a) (genome-palette-shift c))
             (/= (genome-terrain-amplitude a)
                 (genome-terrain-amplitude c))))
  (check "gravity stays playable"
         (<= 6.0d0 (genome-gravity a) 16.0d0)))
(check "genome override wins over the seed"
       (= (genome-gravity (make-genome-from-seed 42 :gravity 3.7d0)) 3.7d0))

;;; Chunk coordinates, including negatives and extreme heights.
(check "chunk coord of -1" (= (world->chunk-coord -1) -1))
(check "local coord of -1" (= (world->local -1) 15))
(check "chunk coord of 16" (= (world->chunk-coord 16) 1))
(check "local coord of 16" (= (world->local 16) 0))

(reset-world 12345)
(check "unloaded space is air" (= (get-block 1000 1000 1000) +air+))
(set-block 3 100000 -7 +stone+)
(check "block far above the world round-trips"
       (= (get-block 3 100000 -7) +stone+))
(set-block 3 -100000 -7 +deep-stone+)
(check "block far below the world round-trips"
       (= (get-block 3 -100000 -7) +deep-stone+))
(set-block -1 -1 -1 +wood+)
(check "negative coordinates round-trip"
       (= (get-block -1 -1 -1) +wood+))

;;; Generation is a pure function of the seed.
(reset-world 777)
(let ((first-run (chunk-snapshot (get-or-create-chunk 0 0 0))))
  (check "surface chunk has solid blocks"
         (some (lambda (id) (solid-block-p id)) first-run))
  (check "surface chunk has air"
         (some (lambda (id) (= id +air+)) first-run))
  (reset-world 777)
  (check "same seed regenerates the identical chunk"
         (equal first-run
                (chunk-snapshot (get-or-create-chunk 0 0 0))))
  (reset-world 778)
  (check "different seed generates a different chunk"
         (not (equal first-run
                     (chunk-snapshot (get-or-create-chunk 0 0 0))))))

;;; The world continues in both Y directions.
(reset-world 12345)
(check "deep underground is mostly solid with caves/lava"
       (let ((solid 0) (total 0))
         (loop for x from -32 below 32 by 4 do
           (loop for z from -32 below 32 by 4 do
             (incf total)
             (when (solid-block-p (block-at x -500 z)) (incf solid))))
         (> solid (* total 0.5))))
(check "high sky is mostly air"
       (let ((air 0) (total 0))
         (loop for x from -64 below 64 by 4 do
           (loop for z from -64 below 64 by 4 do
             (incf total)
             (when (= (block-at x 500 z) +air+) (incf air))))
         (> air (* total 0.8))))
(check "temperature drops with altitude"
       (< (temperature-at 0 200 0) (temperature-at 0 0 0)))
(check "biome is a keyword" (keywordp (biome-at 0 0 0)))

;;; Palette/pattern come from the seed.
(reset-world 1)
(multiple-value-bind (r1 g1 b1) (get-block-color +grass+ 0 0 0)
  (reset-world 2)
  (multiple-value-bind (r2 g2 b2) (get-block-color +grass+ 0 0 0)
    (check "grass colour depends on the seed"
           (or (/= r1 r2) (/= g1 g2) (/= b1 b2)))))
(reset-world 99)
(check "pattern colour is deterministic"
       (multiple-value-bind (r1 g1 b1) (get-block-color +stone+ 5 5 5)
         (multiple-value-bind (r2 g2 b2) (get-block-color +stone+ 5 5 5)
           (and (= r1 r2) (= g1 g2) (= b1 b2)))))

;;; Raycast hits the block in front, with the right face normal.
(reset-world 12345)
(loop for z from -6 to 0 do (set-block 0 101 z +air+))
(set-block 0 101 -3 +stone+)
(let ((player (make-game-player :x 0.5d0 :y 100.0d0 :z 0.5d0
                                :rot-x 0.0d0 :rot-y 0.0d0)))
  (multiple-value-bind (x y z nx ny nz dist)
      (raycast-from-player player 8.0d0)
    (declare (ignore ny))
    (check "raycast hits block ahead" (and (= x 0) (= y 101) (= z -3)))
    (check "raycast normal faces the player" (and (= nx 0) (= nz 1)))
    (check "raycast distance is sane" (< 1.0d0 dist 4.0d0))))

;;; Gravity from the genome pulls the player onto a platform; flying doesn't.
(reset-world 12345)
(loop for x from -2 to 2 do
  (loop for z from -2 to 2 do
    (set-block x 100 z +stone+)
    (loop for y from 101 to 110 do (set-block x y z +air+))))
(let ((player (make-game-player :x 0.5d0 :y 106.0d0 :z 0.5d0 :flying nil)))
  (dotimes (i 100)
    (update-player-physics player 0.02d0 0.0d0 0.0d0 nil nil nil))
  (check "player lands on the platform"
         (and (game-player-on-ground player)
              (< (abs (- (game-player-y player) 101.0d0)) 0.5d0))))
(let ((player (make-game-player :x 0.5d0 :y 106.0d0 :z 0.5d0 :flying t)))
  (dotimes (i 100)
    (update-player-physics player 0.02d0 0.0d0 0.0d0 nil nil nil))
  (check "flying player does not fall"
         (= (game-player-y player) 106.0d0)))

;;; Breaking and placing.
(reset-world 12345)
(set-block 0 100 0 +stone+)
(break-block 0 100 0)
(check "break removes the block" (= (get-block 0 100 0) +air+))
(place-block 0 100 0 +wood+)
(check "place puts the block" (= (get-block 0 100 0) +wood+))
(place-block 0 100 0 +stone+)
(check "place does not overwrite a solid block"
       (= (get-block 0 100 0) +wood+))

;;; Mobs: species are a pure function of the seed.
(let ((a (world-species 42))
      (b (world-species "42"))
      (c (world-species 43)))
  (check "world has three species" (= (length a) 3))
  (check "same seed, same species names"
         (equal (mapcar #'mob-species-name a)
                (mapcar #'mob-species-name b)))
  (check "same seed, same aggression"
         (= (mob-species-aggression (second a))
            (mob-species-aggression (second b))))
  (check "different seed, different fauna"
         (not (equal (mapcar #'mob-species-name a)
                     (mapcar #'mob-species-name c))))
  (check "third species flies" (mob-species-flying-p (third a)))
  (check "hunter is more aggressive than grazer"
         (> (mob-species-aggression (second a))
            (mob-species-aggression (first a)))))

;;; Mob physics and behaviour on a flat platform.
(reset-world 42)
(clear-mobs)
(loop for x from -30 to 30 do
  (loop for z from -30 to 30 do
    (set-block x 100 z +stone+)
    (loop for y from 101 to 112 do (set-block x y z +air+))))
(let* ((species (world-species))
       (grazer (spawn-mob (first species) 0.5d0 106.0d0 0.5d0))
       (player (make-game-player :x 20.5d0 :y 101.0d0 :z 0.5d0)))
  (dotimes (i 100) (update-mobs 0.02d0 player))
  (check "mob falls and lands on the platform"
         (and (mob-on-ground grazer)
              (< (abs (- (mob-y grazer) 101.0d0)) 0.5d0))))
(clear-mobs)
(let* ((hunter-species (second (world-species)))
       (hunter (spawn-mob hunter-species 10.5d0 101.0d0 0.5d0))
       (player (make-game-player :x 0.5d0 :y 101.0d0 :z 0.5d0)))
  ;; Force hostility regardless of this seed's temperament.
  (setf (mob-species-aggression hunter-species) 1.0d0)
  (multiple-value-bind (dx dz mode) (mob-wish-direction hunter player)
    (declare (ignore dz))
    (check "hostile mob chases the player"
           (and (eq mode :chase) (minusp dx))))
  (let ((before (mob-x hunter)))
    (dotimes (i 50) (update-mobs 0.02d0 player))
    (check "chasing mob closes the distance" (< (mob-x hunter) before)))
  (check "mob bite damages the player"
         (progn
           (setf (mob-x hunter) 1.2d0
                 (mob-attack-cooldown hunter) 0.0d0
                 (game-player-health player) 20.0d0)
           (dotimes (i 10) (update-mobs 0.02d0 player))
           (< (game-player-health player) 20.0d0))))
(clear-mobs)
(let* ((grazer-species (first (world-species)))
       (grazer (spawn-mob grazer-species 3.5d0 101.0d0 0.5d0))
       (player (make-game-player :x 0.5d0 :y 101.0d0 :z 0.5d0)))
  (setf (mob-species-aggression grazer-species) 0.0d0)
  (multiple-value-bind (dx dz mode) (mob-wish-direction grazer player)
    (declare (ignore dz))
    (check "timid mob flees the player"
           (and (eq mode :flee) (plusp dx)))))

;;; Combat: picking and damaging mobs.
(clear-mobs)
(let* ((mob (spawn-mob (first (world-species)) 0.5d0 101.0d0 -3.5d0))
       (player (make-game-player :x 0.5d0 :y 101.0d0 :z 0.5d0
                                 :rot-x -0.2d0 :rot-y 0.0d0)))
  (check "pick-mob finds the mob under the crosshair"
         (eq (pick-mob player 8.0d0) mob))
  (check "damage-mob reduces health"
         (< (damage-mob mob 3.0d0 0.0d0 -1.0d0)
            (mob-species-health (mob-species mob))))
  (check "lethal damage kills and removes the mob"
         (and (eq (damage-mob mob 1000.0d0 0.0d0 -1.0d0) :dead)
              (null *mobs*))))

;;; Spawning tops up the population near the player.
(reset-world 12345)
(clear-mobs)
(let ((player (make-game-player :x 8.5d0 :y 20.0d0 :z 8.5d0)))
  (ensure-mobs-around player 12)
  (check "ensure-mobs-around spawns mobs" (plusp (length *mobs*)))
  (check "spawned mobs are near the player"
         (every (lambda (mob)
                  (< (max (abs (- (mob-x mob) 8.5d0))
                          (abs (- (mob-z mob) 8.5d0)))
                     60.0d0))
                *mobs*)))

;;; Structures: placement and shape are a pure function of the seed.
(reset-world 42 :structure-density 0.0d0)
(check "zero structure density means no structures"
       (loop for cx from -5 to 5
             never (loop for cz from -5 to 5
                         thereis (structure-in-cell cx cz))))
(reset-world 42 :structure-density 1.0d0)
(let ((kinds '()))
  (loop for cx from -10 to 10 do
    (loop for cz from -10 to 10 do
      (let ((s (structure-in-cell cx cz)))
        (when s (pushnew (structure-kind s) kinds)))))
  (check "full density fills most cells with every kind"
         (and (= (length kinds) 6)
              (> (loop for cx from -10 to 10 sum
                       (loop for cz from -10 to 10
                             count (structure-in-cell cx cz)))
                 300))))
(let ((a (structure-in-cell 3 -2)))
  (reset-world 42 :structure-density 1.0d0)
  (let ((b (structure-in-cell 3 -2)))
    (check "same seed, same structure in a cell"
           (and (eq (structure-kind a) (structure-kind b))
                (= (structure-x a) (structure-x b))
                (= (structure-y a) (structure-y b))
                (= (structure-wall a) (structure-wall b)))))
  (reset-world 43 :structure-density 1.0d0)
  (check "different seed, different structure layout"
         (loop for cx from -5 to 5
               thereis (loop for cz from -5 to 5
                             for s = (structure-in-cell cx cz)
                             thereis (and s (not (eq (structure-kind s)
                                                     :house)))))))
(reset-world 42 :structure-density 1.0d0)
(check "shrines float and vaults are buried"
       (loop for cx from -10 to 10
             always (loop for cz from -10 to 10
                          for s = (structure-in-cell cx cz)
                          always (or (null s)
                                     (case (structure-kind s)
                                       (:shrine (> (structure-y s) 48))
                                       (:vault (< (structure-y s) -32))
                                       (otherwise t))))))
(let ((house (loop for cx from -5 to 5
                   thereis (loop for cz from -5 to 5
                                 for s = (structure-in-cell cx cz)
                                 when (and s (eq (structure-kind s) :house))
                                   return s))))
  (check "a house exists near spawn at full density" (not (null house)))
  (when house
    (ensure-chunks-around
     (make-game-player :x (float (structure-x house) 1.0d0)
                       :y (float (structure-y house) 1.0d0)
                       :z (float (structure-z house) 1.0d0))
     1)
    (check "house floor is built in the world"
           (= (get-block (structure-x house) (structure-y house)
                         (structure-z house))
              (structure-floor house)))
    (check "house interior is hollow"
           (= (get-block (structure-x house) (+ 2 (structure-y house))
                         (structure-z house))
              +air+))
    (check "house corner post is the accent material"
           (= (get-block (+ (structure-x house)
                            (structure-half-width house))
                         (1+ (structure-y house))
                         (+ (structure-z house)
                            (structure-half-depth house)))
              (structure-accent house)))
    (check "structure override agrees with generated chunks"
           (loop for x from (- (structure-x house) 8)
                   to (+ (structure-x house) 8)
                 always (loop for z from (- (structure-z house) 8)
                                to (+ (structure-z house) 8)
                              always (loop for y from (structure-y house)
                                             to (+ (structure-y house) 8)
                                           for override =
                                             (structure-block house x y z)
                                           always (or (null override)
                                                      (= override
                                                         (get-block
                                                          x y z)))))))))
(check "nearest-structure finds something at full density"
       (not (null (nearest-structure 8 8))))

;;; Trees: species and placement are a pure function of the seed.
(let ((a (world-tree-species 42))
      (b (world-tree-species "42"))
      (c (world-tree-species 43)))
  (check "same seed, same tree species"
         (and (eq (tree-species-shape a) (tree-species-shape b))
              (= (tree-species-max-height a)
                 (tree-species-max-height b))))
  (check "tree species shape is a known shape"
         (member (tree-species-shape a)
                 '(:blob :cone :umbrella :column :droopy)))
  (check "different seed can invent a different tree"
         (or (not (eq (tree-species-shape a) (tree-species-shape c)))
             (/= (tree-species-radius a) (tree-species-radius c))
             (/= (tree-species-fruitiness a)
                 (tree-species-fruitiness c)))))
(reset-world 42 :flora-density 0.0d0)
(check "zero flora density means no trees"
       (loop for cx from -8 to 8
             never (loop for cz from -8 to 8
                         thereis (tree-in-cell cx cz))))
(reset-world 42 :flora-density 1.0d0)
(check "full flora density grows many trees"
       (> (loop for cx from -12 to 12 sum
                (loop for cz from -12 to 12 count (tree-in-cell cx cz)))
          100))
(check "trees never grow underwater"
       (loop for cx from -12 to 12
             always (loop for cz from -12 to 12
                          for tree = (tree-in-cell cx cz)
                          always (or (null tree)
                                     (> (tree-y tree)
                                        (genome-sea-level *genome*))))))
(check "desert trees are cacti, snow trees are conifers"
       (loop for cx from -20 to 20
             always (loop for cz from -20 to 20
                          for tree = (tree-in-cell cx cz)
                          always (or (null tree)
                                     (case (tree-biome tree)
                                       (:desert (eq (tree-shape tree)
                                                    :cactus))
                                       (:snow (eq (tree-shape tree)
                                                  :cone))
                                       (otherwise t))))))
(let ((tree (loop for cx from -8 to 8
                  thereis (loop for cz from -8 to 8
                                for tr = (tree-in-cell cx cz)
                                when (and tr (not (eq (tree-shape tr)
                                                      :cactus)))
                                  return tr))))
  (check "a tree exists near spawn at full flora" (not (null tree)))
  (when tree
    (ensure-chunks-around
     (make-game-player :x (float (tree-x tree) 1.0d0)
                       :y (float (tree-y tree) 1.0d0)
                       :z (float (tree-z tree) 1.0d0))
     1)
    (check "tree trunk is built in the world"
           (= (get-block (tree-x tree) (tree-y tree) (tree-z tree))
              (tree-trunk tree)))
    (check "tree canopy has leaves in the world"
           (loop for x from (- (tree-x tree) 4) to (+ (tree-x tree) 4)
                 thereis (loop for z from (- (tree-z tree) 4)
                                 to (+ (tree-z tree) 4)
                               thereis (loop for y from (tree-y tree)
                                               to (+ (tree-y tree) 14)
                                             thereis (= (get-block x y z)
                                                        +leaves+)))))))

;;; Lighting: sky light, block light, occlusion, day cycle.
(reset-world 42)
(ensure-chunks-around (make-game-player :x 8.5d0 :y 20.0d0 :z 8.5d0) 1)
(maphash (lambda (k c) (declare (ignore k)) (compute-chunk-lighting c))
         *world*)
(check "open sky has full sky light"
       (= (get-light 8 (+ 5 (terrain-height 8 8)) 8) 15))
(check "deep underground has no sky light"
       (zerop (get-light 8 -40 8)))
;; A sealed room: no sky light, glow pools and fades with distance.
(reset-world 42)
(loop for x from -3 to 3 do
  (loop for z from -3 to 3 do
    (set-block x 100 z +stone+)
    (set-block x 105 z +stone+)
    (loop for y from 101 to 104 do (set-block x y z +air+))))
(loop for x from -3 to 3 do
  (loop for y from 101 to 104 do
    (set-block x y -3 +stone+) (set-block x y 3 +stone+)))
(loop for z from -3 to 3 do
  (loop for y from 101 to 104 do
    (set-block -3 y z +stone+) (set-block 3 y z +stone+)))
(set-block 0 102 0 +glow+)
(compute-chunk-lighting (find-chunk 0 6 0))
(check "sealed room has no sky light" (zerop (get-light 2 102 0)))
(check "glow lights its neighbours"
       (>= (nth-value 1 (get-light 1 102 0)) 12))
(check "block light fades with distance"
       (> (nth-value 1 (get-light 1 102 0))
          (nth-value 1 (get-light 2 102 2))))
(check "walls block light"
       (zerop (nth-value 1 (get-light 2 102 5))))
(check "emitters and opacity are sane"
       (and (= (block-emission +glow+) 14)
            (= (block-emission +stone+) 0)
            (= (block-opacity +stone+) 15)
            (< (block-opacity +leaves+) (block-opacity +stone+))))
(check "noon is brighter than midnight"
       (> (daylight-brightness 0.25d0) (daylight-brightness 0.75d0)))
(check "night brightness comes from the genome"
       (< (abs (- (daylight-brightness 0.75d0)
                  (genome-night-brightness *genome*)))
          0.05d0))
(let ((*time-of-day* 0.99d0))
  (advance-time (* 0.02d0 (genome-day-length *genome*)))
  (check "time wraps around the day" (< *time-of-day* 0.1d0)))
(check "day length is seed-derived and playable"
       (<= 240.0d0 (genome-day-length (make-genome-from-seed 42)) 900.0d0))
;; Ambient occlusion: open vertex 3, cornered vertex less.
(reset-world 42)
(loop for x from -2 to 2 do
  (loop for z from -2 to 2 do
    (loop for y from 99 to 103 do (set-block x y z +air+))))
(set-block 0 100 0 +stone+)
(check "open vertex has no occlusion"
       (= (vertex-ao 0 100 0 '(0 1 0) '(1 0 0) '(0 0 1)) 3))
(set-block 1 101 0 +stone+)
(set-block 0 101 1 +stone+)
(check "cornered vertex is occluded"
       (= (vertex-ao 0 100 0 '(0 1 0) '(1 0 0) '(0 0 1)) 0))
(check "brightness combines sky and block light"
       (let ((*time-of-day* 0.25d0))
         (and (> (light-brightness 15 0) (light-brightness 0 0))
              (> (light-brightness 0 14) (light-brightness 0 0))
              (<= (light-brightness 15 15) 1.0d0))))

;;; Inventory: stacking, clicks, drops, placing consumes.
(let ((inv (make-inventory)))
  (check "adding merges into one stack"
         (and (zerop (inventory-add inv +dirt+ 40))
              (zerop (inventory-add inv +dirt+ 40))
              (= (inventory-count inv +dirt+) 80)
              (= (item-stack-count (inventory-slot inv 0)) 64)
              (= (item-stack-count (inventory-slot inv 1)) 16)))
  (check "full inventory reports leftovers"
         (plusp (inventory-add inv +stone+ (* 64 40))))
  (check "taking from a slot empties it"
         (and (= (inventory-take-from-slot inv 1 16) 16)
              (slot-empty-p (inventory-slot inv 1)))))
(let ((inv (make-inventory))
      (cursor (make-item-stack)))
  (inventory-add inv +wood+ 10)
  (inventory-click-slot inv 0 cursor 1)
  (check "left click picks up the stack"
         (and (= (item-stack-count cursor) 10)
              (slot-empty-p (inventory-slot inv 0))))
  (inventory-click-slot inv 5 cursor 3)
  (check "right click places one"
         (and (= (item-stack-count (inventory-slot inv 5)) 1)
              (= (item-stack-count cursor) 9)))
  (inventory-click-slot inv 5 cursor 1)
  (check "left click merges back"
         (and (= (item-stack-count (inventory-slot inv 5)) 10)
              (slot-empty-p cursor)))
  (inventory-click-slot inv 5 cursor 3)
  (check "right click picks up half"
         (and (= (item-stack-count cursor) 5)
              (= (item-stack-count (inventory-slot inv 5)) 5))))
(check "block drops make sense"
       (and (= (block-drop +grass+) +dirt+)
            (= (block-drop +stone+) +stone+)
            (= (block-drop +water+) +air+)
            (= (block-drop +glow+) +glow+)))
(reset-world 42)
(let ((player (give-starting-kit (make-game-player))))
  (check "starting kit has building blocks"
         (and (plusp (inventory-count (game-player-inventory player)
                                      +dirt+))
              (plusp (inventory-count (game-player-inventory player)
                                      +glow+))))
  (set-block 0 100 0 +air+)
  (let ((before (inventory-count (game-player-inventory player) +dirt+)))
    (setf (game-player-selected-slot player) 0)
    (check "placing consumes from the hotbar"
           (and (player-place-selected player 0 100 0)
                (= (get-block 0 100 0) +dirt+)
                (= (inventory-count (game-player-inventory player) +dirt+)
                   (1- before)))))
  (let ((before (inventory-count (game-player-inventory player) +dirt+)))
    (player-break-block player 0 100 0)
    (check "breaking collects the drop"
           (and (= (get-block 0 100 0) +air+)
                (= (inventory-count (game-player-inventory player) +dirt+)
                   (1+ before)))))
  (setf (game-player-creative player) t)
  (fill-creative-hotbar player)
  (let ((before (inventory-count (game-player-inventory player) +grass+)))
    (setf (game-player-selected-slot player) 0)
    (player-place-selected player 0 100 0)
    (check "creative placing does not consume"
           (= (inventory-count (game-player-inventory player) +grass+)
              before))))

;;; Procedural textures: atlas is a pure function of the seed.
(reset-world 42)
(multiple-value-bind (data width height) (make-texture-atlas)
  (check "atlas has the expected shape"
         (and (= width 128) (= height 64)
              (= (length data) (* width height 4))))
  (reset-world 42)
  (check "same seed paints the identical atlas"
         (equalp data (make-texture-atlas)))
  (reset-world 43)
  (check "different seed repaints the atlas"
         (not (equalp data (make-texture-atlas)))))
(reset-world 42)
(check "grass has distinct top, side and bottom tiles"
       (and (= (block-tile +grass+ 4) +tile-grass-top+)
            (= (block-tile +grass+ 0) +tile-grass-side+)
            (= (block-tile +grass+ 5) +tile-dirt+)))
(check "log ends differ from bark"
       (/= (block-tile +wood+ 4) (block-tile +wood+ 0)))
(check "glass centre is translucent, frame is not"
       (and (< (nth-value 3 (tile-pixel +tile-glass+ 8 8)) 128)
            (> (nth-value 3 (tile-pixel +tile-glass+ 0 0)) 200)))
(check "water is translucent"
       (< (nth-value 3 (tile-pixel +tile-water+ 8 8)) 255))
(check "brick mortar is brighter than brick face"
       (> (tile-pixel +tile-brick+ 3 0)
          (tile-pixel +tile-brick+ 3 2)))
(check "tile UVs stay inside the tile"
       (multiple-value-bind (u v) (tile-uv +tile-brick+ 0 0)
         (multiple-value-bind (u2 v2) (tile-uv +tile-brick+ 1 1)
           (and (< 0.0d0 u u2 1.0d0) (< 0.0d0 v v2 1.0d0)))))

;;; Persistence: edits survive chunk unloading and save/load.
(reset-world 42)
(set-block 3 40 3 +glow+)
(set-block 3 -5000 3 +brick+)
(let ((player (make-game-player :x 100.0d0 :y 40.0d0 :z 100.0d0)))
  (ensure-chunks-around player)       ; drops the edited chunks
  (check "edit survives chunk unloading"
         (and (= (get-block 3 40 3) +glow+)
              (= (get-block 3 -5000 3) +brick+))))
(check "re-editing the same block keeps one edit"
       (progn (set-block 3 40 3 +plank+)
              (and (= (edit-count) 2) (= (get-block 3 40 3) +plank+))))
(let ((path "/tmp/minecraft-test-save.lisp")
      (player (give-starting-kit
               (make-game-player :x 12.5d0 :y 300.0d0 :z -7.5d0
                                 :health 13.0d0 :selected-slot 4))))
  (setf *time-of-day* 0.4d0)
  (save-world path player)
  (reset-world 999)
  (check "reset clears edits" (zerop (edit-count)))
  (let ((loaded (load-world path)))
    (check "load restores seed, edits, player, inventory, time"
           (and (= *world-seed* 42)
                (= (get-block 3 40 3) +plank+)
                (= (get-block 3 -5000 3) +brick+)
                (= (game-player-y loaded) 300.0d0)
                (= (game-player-health loaded) 13.0d0)
                (= (game-player-selected-slot loaded) 4)
                (plusp (inventory-count
                        (game-player-inventory loaded) +dirt+))
                (< (abs (- *time-of-day* 0.4d0)) 1.0d-9))))
  (delete-file path))
(check "loading a missing save returns NIL"
       (null (load-world "/tmp/minecraft-no-such-save.lisp")))
(check "default save path is per-seed"
       (string= (default-save-path "42") "saves/seed-42.lisp"))

;;; Crafting: recipes, tools, alchemy, food.
(reset-world 42)
(let ((player (make-game-player)))
  (inventory-add (game-player-inventory player) +wood+ 2)
  (let ((planks (find "Planks" (all-recipes)
                      :key #'recipe-name :test #'string=)))
    (check "crafting planks consumes wood"
           (and (craft player planks)
                (= (inventory-count (game-player-inventory player)
                                    +wood+) 1)
                (= (inventory-count (game-player-inventory player)
                                    +plank+) 4))))
  (let ((pickaxe (find "Wooden pickaxe" (all-recipes)
                       :key #'recipe-name :test #'string=)))
    (check "cannot craft without ingredients"
           (not (craft player pickaxe)))
    (inventory-add (game-player-inventory player) +stick+ 2)
    (check "crafting a pickaxe"
           (and (craft player pickaxe)
                (= (inventory-count (game-player-inventory player)
                                    +wooden-pickaxe+) 1))))
  ;; Stone needs a pickaxe in hand to drop.
  (set-block 0 100 0 +stone+)
  (setf (game-player-selected-slot player) 0)
  (clear-slot (aref (game-player-inventory player) 0))
  (player-break-block player 0 100 0)
  (check "bare hands get no stone drop"
         (zerop (inventory-count (game-player-inventory player) +stone+)))
  (set-block 0 100 0 +stone+)
  (setf (item-stack-item (aref (game-player-inventory player) 0))
        +wooden-pickaxe+
        (item-stack-count (aref (game-player-inventory player) 0)) 1)
  (player-break-block player 0 100 0)
  (check "pickaxe collects stone"
         (= (inventory-count (game-player-inventory player) +stone+) 1))
  (check "tools cannot be placed"
         (not (player-place-selected player 0 100 0)))
  (check "sword out-damages fist"
         (> (item-attack-damage +stone-sword+)
            (item-attack-damage +air+)))
  (setf (game-player-health player) 10.0d0
        (item-stack-item (aref (game-player-inventory player) 0)) +plant+
        (item-stack-count (aref (game-player-inventory player) 0)) 2)
  (check "eating a plant heals"
         (and (eat-selected player)
              (= (game-player-health player) 14.0d0))))
(check "alchemy recipe is seed-determined and differs by seed"
       (let ((a (progn (reset-world 42) (alchemy-recipe)))
             (b (progn (reset-world 42) (alchemy-recipe)))
             (c (progn (reset-world 7) (alchemy-recipe))))
         (and (equal (recipe-ingredients a) (recipe-ingredients b))
              (= (recipe-result a) (recipe-result b))
              (or (not (equal (recipe-ingredients a)
                              (recipe-ingredients c)))
                  (/= (recipe-result a) (recipe-result c))))))
(check "torch emits light and is not solid"
       (and (= (block-emission +torch+) 13)
            (not (solid-block-p +torch+))
            (placeable-item-p +torch+)))

;;; Procedural sound: synthesis is deterministic and bounded.
(reset-world 42)
(dolist (kind '(:break :place :hit :die :hurt :eat :craft :note :chirp))
  (let ((samples (synthesize kind :variant 3)))
    (check (format nil "~A sound is audible and bounded" kind)
           (and (plusp (length samples))
                (some (lambda (s) (> (abs s) 1000)) samples)
                (every (lambda (s) (<= (abs s) 32767)) samples)))))
(check "same seed synthesizes identical sounds"
       (equalp (synthesize :craft) (synthesize :craft)))
(let ((a (synthesize :craft)))
  (reset-world 43)
  (check "different seed, different world scale"
         (not (equalp a (synthesize :craft)))))
(reset-world 42)
(check "scale notes ascend"
       (< (scale-note 0) (scale-note 2) (scale-note 4)))
(check "species voices differ by size"
       (let ((small (make-mob-species :size 0.5d0 :pattern 0.5d0))
             (big (make-mob-species :size 1.4d0 :pattern 0.5d0)))
         (> (species-voice-pitch small) (species-voice-pitch big))))

;;; Biomes and weather.
(let ((seen '()))
  (dolist (seed '(42 123456789 7 2026 99))
    (reset-world seed)
    (loop for x from -800 to 800 by 32 do
      (loop for z from -800 to 800 by 32 do
        (pushnew (biome-at x (terrain-height x z) z) seen))))
  (check "many biomes exist across seeds"
         (and (member :jungle seen) (member :mesa seen)
              (member :swamp seen) (member :desert seen)
              (member :snow seen) (member :forest seen))))
(reset-world 42)
(check "crystal deep below, alpine high up"
       (and (eq (biome-at 0 -100 0) :crystal-deep)
            (eq (biome-at 0 200 0) :alpine)))
(check "mesa surface is brick, swamp is dirt"
       (and (= (surface-block 10 :mesa) +brick+)
            (= (surface-block 10 :swamp) +dirt+)))
(check "storminess is a genome law with override"
       (and (<= 0.0d0 (genome-storminess *genome*) 1.0d0)
            (= (genome-storminess
                (make-genome-from-seed 42 :storminess 0.9d0))
               0.9d0)))
(reset-world 42 :storminess 1.0d0)
(reset-weather)
(let ((player (make-game-player :x 8.5d0 :y 20.0d0 :z 8.5d0))
      (saw-precip nil))
  (setf *weather-timer* 0.0d0)
  (dotimes (i 4000)
    (update-weather 0.5d0 player)
    (when (not (eq *weather* :clear)) (setf saw-precip t)))
  (check "stormy world eventually precipitates" saw-precip)
  (check "intensity stays in range"
         (<= 0.0d0 *weather-intensity* 1.0d0)))
(reset-world 42 :storminess 0.0d0)
(reset-weather)
(let ((player (make-game-player)))
  (setf *weather-timer* 0.0d0)
  (dotimes (i 500) (update-weather 0.5d0 player))
  (check "calm world stays clear" (eq *weather* :clear)))
(check "precipitation kind follows biome"
       (progn (reset-world 7)
              ;; Find a desert column and check for dust.
              (let ((found nil))
                (loop for x from -400 to 400 by 8 while (not found) do
                  (loop for z from -400 to 400 by 8 while (not found) do
                    (when (eq (biome-at x (terrain-height x z) z) :desert)
                      (setf found (eq (precipitation-kind
                                       x (terrain-height x z) z)
                                      :dust)))))
                found)))

(format t "~&~D checks, ~D failures~%" *checks* *failures*)
#+sbcl (sb-ext:exit :code (if (zerop *failures*) 0 1))
#-sbcl (when (plusp *failures*) (error "Tests failed"))
