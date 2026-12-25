(in-package :minecraft-3d)

;;;; Seed-driven structures.
;;;;
;;;; The world is divided into 48x48-block cells.  Each cell's structure
;;;; (if any) is a pure function of the structure sub-seed and the cell
;;;; coordinates: kind, position, dimensions, materials, decay, door
;;;; side -- everything is rolled from the cell hash, and how often
;;;; structures appear at all comes from the genome's structure density.
;;;; Most stand on the surface (houses, towers, ruins, gates), but the
;;;; same roll also places shrines floating high in the sky and vaults
;;;; buried deep underground, so exploring in either Y direction keeps
;;;; turning up architecture.  A structure is applied as a block
;;;; override while its chunks generate, so structures crossing chunk
;;;; borders are seamless and regenerate identically every time.

(defconstant +structure-cell-size+ 48)
(defconstant +structure-max-radius+ 12
  "No structure reaches farther than this from its anchor.")

(defstruct (world-structure (:conc-name structure-))
  (kind :house)                 ; :house :tower :ruin :gate :shrine :vault
  (x 0 :type integer)           ; anchor (centre column)
  (y 0 :type integer)           ; base/floor level
  (z 0 :type integer)
  (half-width 4 :type integer)
  (half-depth 4 :type integer)
  (height 4 :type integer)
  (wall +stone+ :type integer)
  (accent +wood+ :type integer)
  (roof +brick+ :type integer)
  (floor +plank+ :type integer)
  (decay 0.0d0 :type double-float)
  (door-side 0 :type integer)   ; 0 = -z, 1 = +z, 2 = -x, 3 = +x
  (key 0 :type integer))        ; cell hash, for per-block rolls

(defun structure-roll (key index)
  "Deterministic roll in [0,1) for one aspect of a structure."
  (hash-unit-2 key index))

(defun roll-int (key index min max)
  "Deterministic integer in [MIN,MAX] for one aspect of a structure."
  (+ min (floor (* (structure-roll key index) (1+ (- max min))))))

(defun roll-pick (key index choices)
  (aref choices
        (min (1- (length choices))
             (floor (* (structure-roll key index) (length choices))))))

(defparameter *wall-materials*
  (vector +stone+ +brick+ +plank+ +sand+ +deep-stone+ +wood+))
(defparameter *roof-materials*
  (vector +brick+ +wood+ +leaves+ +plank+ +deep-stone+ +snow+))
(defparameter *accent-materials*
  (vector +wood+ +brick+ +deep-stone+ +stone+ +glow+))
(defparameter *floor-materials*
  (vector +plank+ +stone+ +brick+ +sand+))

(defun structure-in-cell (cell-x cell-z)
  "The structure anchored in cell (CELL-X, CELL-Z), or NIL if the seed
left this cell empty.  Pure function of the seed and cell coordinates."
  (let* ((key (hash64-3 (sub-seed *world-seed* +domain-structure+)
                        cell-x cell-z))
         (density (genome-structure-density *genome*)))
    (when (< (structure-roll key 0) (* 0.9d0 density))
      (let* ((kind-roll (structure-roll key 1))
             (kind (cond ((< kind-roll 0.34d0) :house)
                         ((< kind-roll 0.52d0) :tower)
                         ((< kind-roll 0.70d0) :ruin)
                         ((< kind-roll 0.80d0) :gate)
                         ((< kind-roll 0.90d0) :shrine)
                         (t :vault)))
             (ax (+ (* cell-x +structure-cell-size+)
                    (roll-int key 2 12 35)))
             (az (+ (* cell-z +structure-cell-size+)
                    (roll-int key 3 12 35)))
             (wall (roll-pick key 4 *wall-materials*))
             (roof (roll-pick key 5 *roof-materials*))
             (base-y (case kind
                       (:shrine (+ 56 (roll-int key 6 0 160)))
                       (:vault (- (+ 40 (roll-int key 6 0 140))))
                       (otherwise
                        ;; On the terrain, or on stilts above the water.
                        (max (1+ (terrain-height ax az))
                             (+ (genome-sea-level *genome*) 2))))))
        ;; The local biome biases the materials.
        (when (member kind '(:house :tower :ruin :gate))
          (case (biome-at ax base-y az)
            (:desert (setf wall (if (< (structure-roll key 7) 0.6d0)
                                    +sand+ +brick+)))
            (:snow (setf roof +snow+))
            (:forest (when (< (structure-roll key 7) 0.5d0)
                       (setf wall +plank+)))))
        (make-world-structure
         :kind kind :x ax :y base-y :z az :key key
         :half-width (case kind
                       (:tower (roll-int key 8 2 3))
                       (:gate 4)
                       (:shrine (roll-int key 8 4 6))
                       (otherwise (roll-int key 8 3 6)))
         :half-depth (case kind
                       (:tower (roll-int key 9 2 3))
                       (:gate 2)
                       (:shrine (roll-int key 8 4 6))
                       (otherwise (roll-int key 9 3 6)))
         :height (case kind
                   (:house (roll-int key 10 3 4))
                   (:tower (roll-int key 10 8 15))
                   (:ruin (roll-int key 10 3 6))
                   (:gate (roll-int key 10 5 7))
                   (:shrine 6)
                   (:vault (roll-int key 10 4 5)))
         :wall wall :roof roof
         :accent (roll-pick key 11 *accent-materials*)
         :floor (roll-pick key 12 *floor-materials*)
         :decay (if (eq kind :ruin)
                    (+ 0.25d0 (* 0.5d0 (structure-roll key 13)))
                    (* 0.05d0 (structure-roll key 13)))
         :door-side (roll-int key 14 0 3))))))

(defun structures-overlapping (min-x min-z max-x max-z)
  "All structures that could reach into the rectangle, in cell order."
  (let ((r +structure-max-radius+)
        (found '()))
    (loop for cx from (floor (- min-x r) +structure-cell-size+)
            to (floor (+ max-x r) +structure-cell-size+)
          do (loop for cz from (floor (- min-z r) +structure-cell-size+)
                     to (floor (+ max-z r) +structure-cell-size+)
                   do (let ((s (structure-in-cell cx cz)))
                        (when s (push s found)))))
    (nreverse found)))

(defun nearest-structure (x z)
  "The closest structure anchor to column X, Z (searching nearby cells).
Returns the structure and its horizontal distance, or NIL."
  (let ((best nil) (best-dist nil)
        (ccx (floor x +structure-cell-size+))
        (ccz (floor z +structure-cell-size+)))
    (loop for cx from (- ccx 2) to (+ ccx 2) do
      (loop for cz from (- ccz 2) to (+ ccz 2) do
        (let ((s (structure-in-cell cx cz)))
          (when s
            (let ((dist (sqrt (+ (expt (- (structure-x s) x) 2)
                                 (expt (- (structure-z s) z) 2)))))
              (when (or (null best-dist) (< dist best-dist))
                (setf best s best-dist dist)))))))
    (values best best-dist)))

;;;; Geometry.  STRUCTURE-BLOCK returns the block a structure wants at a
;;;; position, or NIL for "no opinion" (keep the generated terrain).
;;;; Returning +AIR+ carves interiors, doorways and tunnels.

(defun structure-block-roll (structure x y z)
  (hash-unit-4 (structure-key structure) x y z))

(defun wall-material (structure x y z)
  "Wall block, weathered with occasional accent blocks."
  (if (< (structure-block-roll structure x y z) 0.12d0)
      (structure-accent structure)
      (structure-wall structure)))

(defun door-column-p (structure dx dz)
  (case (structure-door-side structure)
    (0 (and (zerop dx) (= dz (- (structure-half-depth structure)))))
    (1 (and (zerop dx) (= dz (structure-half-depth structure))))
    (2 (and (zerop dz) (= dx (- (structure-half-width structure)))))
    (3 (and (zerop dz) (= dx (structure-half-width structure))))))

(defun foundation-block (structure dx dy dz)
  "Skirt and corner stilts below a surface structure, so it sits
sensibly on slopes and above water."
  (let ((hw (structure-half-width structure))
        (hd (structure-half-depth structure)))
    (cond ((and (<= (abs dx) hw) (<= (abs dz) hd)
                (or (= (abs dx) hw) (= (abs dz) hd))
                (>= dy -8))
           (structure-accent structure))
          ((and (= (abs dx) hw) (= (abs dz) hd) (>= dy -20))
           (structure-accent structure))
          (t nil))))

(defun house-block (s dx dy dz x y z)
  (let ((hw (structure-half-width s)) (hd (structure-half-depth s))
        (h (structure-height s)))
    (cond
      ((< dy 0) (foundation-block s dx dy dz))
      ((= dy 0)
       (when (and (<= (abs dx) hw) (<= (abs dz) hd))
         (structure-floor s)))
      ((<= dy h)
       (cond ((not (and (<= (abs dx) hw) (<= (abs dz) hd))) nil)
             ((and (door-column-p s dx dz) (<= dy 2)) +air+)
             ((or (= (abs dx) hw) (= (abs dz) hd))
              (cond ((and (= (abs dx) hw) (= (abs dz) hd))
                     (structure-accent s))
                    ((and (= dy (max 2 (1- h))) (evenp (+ dx dz)))
                     +glass+)
                    (t (wall-material s x y z))))
             (t +air+)))                ; hollow interior
      (t ;; Pyramidal roof, shrinking one block per layer.
       (let ((rw (- (1+ hw) (- dy h 1)))
             (rd (- (1+ hd) (- dy h 1))))
         (when (and (>= rw 0) (>= rd 0)
                    (<= (abs dx) rw) (<= (abs dz) rd))
           (structure-roof s)))))))

(defun tower-block (s dx dy dz x y z)
  (let ((hw (structure-half-width s)) (hd (structure-half-depth s))
        (h (structure-height s)))
    (cond
      ((< dy 0) (foundation-block s dx dy dz))
      ((= dy 0)
       (when (and (<= (abs dx) hw) (<= (abs dz) hd))
         (structure-floor s)))
      ((<= dy h)
       (cond ((not (and (<= (abs dx) hw) (<= (abs dz) hd))) nil)
             ((and (door-column-p s dx dz) (<= dy 2)) +air+)
             ((or (= (abs dx) hw) (= (abs dz) hd))
              (cond ((and (= (abs dx) hw) (= (abs dz) hd))
                     (structure-accent s))
                    ;; A window spiralling up the tower.
                    ((and (zerop (mod dy 3))
                          (case (mod (floor dy 3) 4)
                            (0 (and (zerop dx) (= dz (- hd))))
                            (1 (and (zerop dz) (= dx hw)))
                            (2 (and (zerop dx) (= dz hd)))
                            (3 (and (zerop dz) (= dx (- hw))))))
                     +glass+)
                    (t (wall-material s x y z))))
             (t +air+)))
      ((= dy (1+ h))                    ; lookout platform
       (when (and (<= (abs dx) hw) (<= (abs dz) hd))
         (if (and (zerop dx) (zerop dz))
             +glow+
             (structure-floor s))))
      ((= dy (+ h 2))                   ; crenellations
       (when (and (<= (abs dx) hw) (<= (abs dz) hd)
                  (or (= (abs dx) hw) (= (abs dz) hd))
                  (evenp (+ dx dz)))
         (structure-accent s)))
      (t nil))))

(defun ruin-block (s dx dy dz x y z)
  (let ((hw (structure-half-width s)) (hd (structure-half-depth s))
        (h (structure-height s)))
    (cond
      ((< dy 0) (foundation-block s dx dy dz))
      ((= dy 0)
       (when (and (<= (abs dx) hw) (<= (abs dz) hd))
         (if (< (structure-block-roll s x y z) 0.15d0)
             +air+                      ; cracked floor
             (wall-material s x y z))))
      ((and (<= (abs dx) hw) (<= (abs dz) hd)
            (or (= (abs dx) hw) (= (abs dz) hd)))
       ;; Each wall column survives to its own height, minus decay.
       (let* ((corner (and (= (abs dx) hw) (= (abs dz) hd)))
              (column-height
                (1+ (floor (* (hash-unit-3 (structure-key s) x z)
                              (+ h (if corner 2 0)))))))
         (when (and (<= dy column-height)
                    (> (structure-block-roll s x y z)
                       (structure-decay s)))
           (if corner
               (structure-accent s)
               (wall-material s x y z)))))
      (t nil))))

(defun gate-block (s dx dy dz x y z)
  ;; Pillars on the x axis for even door sides, on z for odd ones.
  (let ((h (structure-height s))
        (along (if (evenp (structure-door-side s)) dx dz))
        (across (if (evenp (structure-door-side s)) dz dx)))
    (cond
      ((= dy 0)
       (when (and (<= (abs along) 4) (<= (abs across) 2))
         (structure-floor s)))
      ((and (<= 1 dy h) (= (abs along) 3) (<= (abs across) 1))
       (if (= dy h)
           (structure-accent s)
           (wall-material s x y z)))
      ((and (= dy (1+ h)) (<= (abs along) 3) (<= (abs across) 1))
       (if (zerop along) +glow+ (structure-roof s)))
      ((< dy 0)
       (when (and (= (abs along) 3) (<= (abs across) 1) (>= dy -12))
         (structure-accent s)))
      (t nil))))

(defun shrine-block (s dx dy dz x y z)
  (declare (ignore x y z))
  (let* ((r (structure-half-width s))
         (pillar (max 2 (floor (* r 0.7d0))))
         (dist2 (+ (* dx dx) (* dz dz))))
    (cond
      ((= dy 0) (when (<= dist2 (* r r)) (structure-floor s)))
      ((= dy -1) (when (<= dist2 (* (1- r) (1- r)))
                   (structure-accent s)))
      ((= dy -2) (when (<= dist2 (* (- r 2) (- r 2)))
                   (structure-wall s)))
      ((= dy -3) (when (<= dist2 1) (structure-wall s)))
      ((and (= dy 1) (zerop dx) (zerop dz)) (structure-accent s))
      ((and (= dy 2) (zerop dx) (zerop dz)) +glow+)
      ((and (<= 1 dy 4)
            (= (abs dx) pillar) (= (abs dz) pillar))
       (structure-accent s))            ; corner pillars
      ((= dy 5) (when (<= dist2 (* r r)) (structure-roof s)))
      ((= dy 6) (when (<= dist2 (* (- r 2) (- r 2)))
                  (structure-roof s)))
      ((and (<= 1 dy 4) (<= dist2 (* (1- r) (1- r)))) +air+)
      (t nil))))

(defun vault-block (s dx dy dz x y z)
  (let ((hw (structure-half-width s)) (hd (structure-half-depth s))
        (h (structure-height s)))
    (cond
      ;; Entrance tunnel running out through the door side.
      ((case (structure-door-side s)
         (0 (and (zerop dx) (< dz (- hd)) (>= dz (- hd 6))))
         (1 (and (zerop dx) (< hd dz) (<= dz (+ hd 6))))
         (2 (and (zerop dz) (< dx (- hw)) (>= dx (- hw 6))))
         (3 (and (zerop dz) (< hw dx) (<= dx (+ hw 6)))))
       (cond ((= dy 0) (structure-floor s))
             ((<= 1 dy 2) +air+)
             ((= dy 3) (structure-wall s))
             (t nil)))
      ((not (and (<= (abs dx) hw) (<= (abs dz) hd))) nil)
      ((= dy 0) (structure-floor s))
      ((<= 1 dy h)
       (cond ((and (door-column-p s dx dz) (<= dy 2)) +air+)
             ((or (= (abs dx) hw) (= (abs dz) hd))
              (wall-material s x y z))
             ((and (= dy h) (= (abs dx) (1- hw)) (= (abs dz) (1- hd)))
              +glow+)                   ; hanging corner lights
             ((and (= (abs dx) (1- hw)) (= (abs dz) (1- hd)))
              (structure-accent s))     ; inner pillars
             (t +air+)))
      ((= dy (1+ h)) (structure-wall s)) ; ceiling
      (t nil))))

(defun structure-block (structure x y z)
  "Block STRUCTURE wants at X Y Z, or NIL for no opinion."
  (let ((dx (- x (structure-x structure)))
        (dy (- y (structure-y structure)))
        (dz (- z (structure-z structure))))
    (when (and (<= (abs dx) +structure-max-radius+)
               (<= (abs dz) +structure-max-radius+)
               (<= -20 dy (+ (structure-height structure) 8)))
      (case (structure-kind structure)
        (:house (house-block structure dx dy dz x y z))
        (:tower (tower-block structure dx dy dz x y z))
        (:ruin (ruin-block structure dx dy dz x y z))
        (:gate (gate-block structure dx dy dz x y z))
        (:shrine (shrine-block structure dx dy dz x y z))
        (:vault (vault-block structure dx dy dz x y z))))))

(defun structure-block-at (x y z)
  "Structure override at X Y Z from any nearby structure, or NIL."
  (dolist (s (structures-overlapping x z x z))
    (let ((block (structure-block s x y z)))
      (when block (return block)))))
