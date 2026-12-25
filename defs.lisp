(in-package :minecraft-3d)

;;;; Core data definitions.
;;;;
;;;; Chunks are cubes of 16x16x16 blocks and exist at any integer chunk
;;;; coordinate (cx, cy, cz) -- there is no height limit in either
;;;; direction.  The world is a hash table from chunk coordinate to chunk;
;;;; chunks are generated on demand around the player and dropped when far
;;;; away.

(defconstant +chunk-size+ 16)

;; Block ids.
(defconstant +air+ 0)
(defconstant +grass+ 1)
(defconstant +dirt+ 2)
(defconstant +stone+ 3)
(defconstant +sand+ 4)
(defconstant +water+ 5)
(defconstant +wood+ 6)
(defconstant +leaves+ 7)
(defconstant +snow+ 8)
(defconstant +lava+ 9)
(defconstant +deep-stone+ 10)
(defconstant +ice+ 11)
(defconstant +plant+ 12)
;; Structure materials.
(defconstant +plank+ 13)
(defconstant +brick+ 14)
(defconstant +glass+ 15)
(defconstant +glow+ 16)
(defconstant +torch+ 17)

(defparameter *block-names*
  #(:air :grass :dirt :stone :sand :water :wood :leaves :snow :lava
    :deep-stone :ice :plant :plank :brick :glass :glow :torch))

(defun block-name (block-id)
  (if (<= 0 block-id (1- (length *block-names*)))
      (aref *block-names* block-id)
      :unknown))

(defun solid-block-p (block-id)
  "True if the block collides and hides neighbouring faces."
  (not (member block-id (list +air+ +water+ +lava+ +plant+ +torch+))))

;;;; Player.  Position is the feet; the eye is 1.62 above it.
;;;; ROT-X is pitch (positive looks up), ROT-Y is yaw (0 looks along -Z).

;; Defined in inventory.lisp.
(declaim (ftype (function () simple-vector) make-inventory))

(defstruct game-player
  (x 8.5d0 :type double-float)
  (y 32.0d0 :type double-float)
  (z 8.5d0 :type double-float)
  (rot-x 0.0d0 :type double-float)
  (rot-y 0.0d0 :type double-float)
  (vel-x 0.0d0 :type double-float)
  (vel-y 0.0d0 :type double-float)
  (vel-z 0.0d0 :type double-float)
  (on-ground nil)
  (flying t)
  (health 20.0d0 :type double-float)
  (selected-block +grass+ :type integer)
  (inventory (make-inventory))
  (selected-slot 0 :type integer)
  (creative nil))

(defun player-eye-position (player)
  (values (game-player-x player)
          (+ (game-player-y player) 1.62d0)
          (game-player-z player)))

(defun player-forward (player)
  "Unit vector the player is looking along."
  (let ((pitch (game-player-rot-x player))
        (yaw (game-player-rot-y player)))
    (values (* (- (sin yaw)) (cos pitch))
            (sin pitch)
            (* (- (cos yaw)) (cos pitch)))))

;;;; Chunks and world state.

(defstruct chunk
  (x 0 :type integer)
  (y 0 :type integer)
  (z 0 :type integer)
  (blocks (make-array (list +chunk-size+ +chunk-size+ +chunk-size+)
                      :element-type '(unsigned-byte 8)
                      :initial-element +air+))
  ;; List of visible faces, built by the renderer: (x y z face r g b)
  (mesh nil)
  ;; Light fields (0-15), recomputed by lighting.lisp when meshing.
  (sky-light (make-array (list +chunk-size+ +chunk-size+ +chunk-size+)
                         :element-type '(unsigned-byte 8)
                         :initial-element 0))
  (block-light (make-array (list +chunk-size+ +chunk-size+ +chunk-size+)
                           :element-type '(unsigned-byte 8)
                           :initial-element 0))
  ;; OpenGL display list id for the mesh, or NIL (renderer-owned).
  (display-list nil)
  (needs-update t))

(defparameter *world* (make-hash-table :test 'equal)
  "Chunk coordinate list (cx cy cz) -> chunk.")
(defparameter *world-seed* 12345)
(defparameter *genome* (make-genome-from-seed *world-seed*))
(defparameter *chunk-radius* 2
  "Chunks are kept loaded within this Chebyshev distance of the player,
in all three axes.")

;; Defined in persistence.lisp.
(declaim (special *genome-overrides*)
         (ftype (function () t) clear-edits)
         (ftype (function (integer integer integer integer) integer)
                record-edit)
         (ftype (function (chunk) chunk) apply-edits-to-chunk)
         (ftype (function (integer integer integer) t) find-edit))

(defun reset-world (seed &rest genome-overrides)
  "Start a fresh world from SEED (integer or numeric string).
GENOME-OVERRIDES is a plist forcing individual world laws, e.g.
  (reset-world \"42\" :gravity 3.7d0)"
  (setf *world-seed* (parse-seed seed)
        *genome* (apply #'make-genome-from-seed *world-seed* genome-overrides)
        *world* (make-hash-table :test 'equal))
  (setf *genome-overrides* genome-overrides)
  (clear-edits)
  *genome*)

(defun world->chunk-coord (coord)
  "Chunk coordinate containing world COORD (works for negatives and for
arbitrarily large positive/negative heights)."
  (floor coord +chunk-size+))

(defun world->local (coord)
  "Local coordinate (0..15) of world COORD inside its chunk."
  (mod (floor coord) +chunk-size+))

(defun find-chunk (cx cy cz)
  (gethash (list cx cy cz) *world*))

;; Defined in world-generation.lisp.
(declaim (ftype (function (chunk) chunk) generate-chunk))

(defun mark-neighbours-dirty (cx cy cz)
  (dolist (d '((1 0 0) (-1 0 0) (0 1 0) (0 -1 0) (0 0 1) (0 0 -1)))
    (let ((n (find-chunk (+ cx (first d)) (+ cy (second d)) (+ cz (third d)))))
      (when n (setf (chunk-needs-update n) t)))))

(defun get-or-create-chunk (cx cy cz)
  "Return the chunk at (CX CY CZ), generating its terrain if needed."
  (or (find-chunk cx cy cz)
      (let ((chunk (make-chunk :x cx :y cy :z cz)))
        (setf (gethash (list cx cy cz) *world*) chunk)
        (generate-chunk chunk)
        ;; Faces on the border of existing neighbours may now be hidden.
        (mark-neighbours-dirty cx cy cz)
        chunk)))

(defun get-block (x y z)
  "Block id at integer world coordinates.  Unloaded space is air,
except recorded player edits, which always show.  There is no Y
limit: any integer Y is valid."
  (let ((chunk (find-chunk (world->chunk-coord x)
                           (world->chunk-coord y)
                           (world->chunk-coord z))))
    (if chunk
        (aref (chunk-blocks chunk)
              (world->local x) (world->local y) (world->local z))
        (or (find-edit x y z) +air+))))

(defun set-block (x y z block-id)
  "Set the block at integer world coordinates, generating its chunk if
needed, and mark affected chunk meshes for rebuild."
  (let* ((cx (world->chunk-coord x))
         (cy (world->chunk-coord y))
         (cz (world->chunk-coord z))
         (chunk (get-or-create-chunk cx cy cz))
         (lx (world->local x))
         (ly (world->local y))
         (lz (world->local z)))
    (setf (aref (chunk-blocks chunk) lx ly lz) block-id
          (chunk-needs-update chunk) t)
    (record-edit x y z block-id)
    ;; Light from an edit reaches into neighbouring chunks, so rebuild
    ;; the whole 3x3x3 neighbourhood, not just border neighbours.
    (loop for dx from -1 to 1 do
      (loop for dy from -1 to 1 do
        (loop for dz from -1 to 1 do
          (let ((n (find-chunk (+ cx dx) (+ cy dy) (+ cz dz))))
            (when n (setf (chunk-needs-update n) t))))))
    block-id))

(defun ensure-chunks-around (player &optional (radius *chunk-radius*))
  "Generate every chunk within RADIUS of the player (all three axes) and
drop chunks farther than RADIUS+1.  Player edits survive unloading:
they are recorded and re-applied when a chunk regenerates."
  (let ((pcx (world->chunk-coord (game-player-x player)))
        (pcy (world->chunk-coord (game-player-y player)))
        (pcz (world->chunk-coord (game-player-z player))))
    (loop for cx from (- pcx radius) to (+ pcx radius) do
      (loop for cy from (- pcy radius) to (+ pcy radius) do
        (loop for cz from (- pcz radius) to (+ pcz radius) do
          (get-or-create-chunk cx cy cz))))
    (let ((doomed '()))
      (maphash (lambda (key chunk)
                 (declare (ignore chunk))
                 (when (> (max (abs (- (first key) pcx))
                               (abs (- (second key) pcy))
                               (abs (- (third key) pcz)))
                          (1+ radius))
                   (push key doomed)))
               *world*)
      (dolist (key doomed) (remhash key *world*))))
  player)

;;;; Block colours.  Base colours are HSV; the genome rotates every hue by
;;;; the seed's palette shift and modulates brightness with a seeded
;;;; per-block pattern, so each seed has its own flora/block colouring.

(defparameter *block-base-hsv*
  ;;        hue   sat   val
  #((0.0d0 0.0d0 0.0d0)    ; air
    (110.0d0 0.65d0 0.55d0) ; grass
    (28.0d0 0.55d0 0.42d0)  ; dirt
    (0.0d0 0.0d0 0.52d0)    ; stone
    (46.0d0 0.45d0 0.85d0)  ; sand
    (212.0d0 0.75d0 0.85d0) ; water
    (26.0d0 0.60d0 0.35d0)  ; wood
    (125.0d0 0.70d0 0.42d0) ; leaves
    (210.0d0 0.08d0 0.96d0) ; snow
    (18.0d0 0.95d0 0.95d0)  ; lava
    (260.0d0 0.18d0 0.30d0) ; deep stone
    (200.0d0 0.35d0 0.90d0) ; ice
    (95.0d0 0.80d0 0.65d0)  ; plant
    (32.0d0 0.45d0 0.62d0)  ; plank
    (8.0d0 0.55d0 0.52d0)   ; brick
    (195.0d0 0.25d0 0.92d0) ; glass
    (45.0d0 0.90d0 1.0d0)   ; glow
    (38.0d0 0.85d0 0.95d0)) ; torch
  )

(defun hsv->rgb (h s v)
  (let* ((h (mod h 360.0d0))
         (c (* v s))
         (x (* c (- 1.0d0 (abs (- (mod (/ h 60.0d0) 2.0d0) 1.0d0)))))
         (m (- v c)))
    (multiple-value-bind (r g b)
        (cond ((< h 60.0d0) (values c x 0.0d0))
              ((< h 120.0d0) (values x c 0.0d0))
              ((< h 180.0d0) (values 0.0d0 c x))
              ((< h 240.0d0) (values 0.0d0 x c))
              ((< h 300.0d0) (values x 0.0d0 c))
              (t (values c 0.0d0 x)))
      (values (+ r m) (+ g m) (+ b m)))))

(defun get-block-color (block-id &optional x y z)
  "RGB values (0..1) for BLOCK-ID in the current world.  When X Y Z are
given, the seed's pattern modulates the brightness block by block."
  (let* ((base (if (<= 0 block-id (1- (length *block-base-hsv*)))
                   (aref *block-base-hsv* block-id)
                   #(0.0d0 0.0d0 0.5d0)))
         (hue (+ (first base) (genome-palette-shift *genome*)))
         (sat (second base))
         (val (third base)))
    (when (and x y z)
      (let* ((scale (max 1 (genome-pattern-scale *genome*)))
             (n (hash-unit-4 (sub-seed *world-seed* +domain-pattern+)
                             (floor x scale) (floor y scale) (floor z scale)))
             (contrast (genome-pattern-contrast *genome*)))
        (setf val (min 1.0d0 (* val (+ (- 1.0d0 (/ contrast 2.0d0))
                                       (* contrast n)))))))
    (hsv->rgb hue sat val)))
