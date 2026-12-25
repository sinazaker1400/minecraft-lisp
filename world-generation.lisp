(in-package :minecraft-3d)

;;;; Procedural generation.  Everything here is a pure function of the
;;;; world seed (through the genome) and integer coordinates, defined for
;;;; every Y: surface terrain near y=0, caves and lava far below, floating
;;;; islands far above, and new strata the deeper or higher you go.

(defun smoothstep (t-val)
  (* t-val t-val (- 3.0d0 (* 2.0d0 t-val))))

(defun lerp (a b t-val)
  (+ a (* (- b a) t-val)))

(defun value-noise-2d (seed x z)
  "Smooth value noise in [0,1] at double-float X, Z (already scaled)."
  (let* ((gx (floor x)) (gz (floor z))
         (fx (smoothstep (- x gx)))
         (fz (smoothstep (- z gz))))
    (lerp (lerp (hash-unit-3 seed gx gz) (hash-unit-3 seed (1+ gx) gz) fx)
          (lerp (hash-unit-3 seed gx (1+ gz)) (hash-unit-3 seed (1+ gx) (1+ gz)) fx)
          fz)))

(defun fbm-2d (seed x z octaves)
  "Fractal value noise in [0,1]."
  (let ((sum 0.0d0) (amp 1.0d0) (freq 1.0d0) (norm 0.0d0))
    (dotimes (i octaves)
      (incf sum (* amp (value-noise-2d (hash64-2 seed i)
                                       (* x freq) (* z freq))))
      (incf norm amp)
      (setf amp (* amp 0.5d0)
            freq (* freq 2.0d0)))
    (/ sum norm)))

(defun value-noise-3d (seed x y z)
  "Smooth value noise in [0,1] at double-float X, Y, Z (already scaled)."
  (let* ((gx (floor x)) (gy (floor y)) (gz (floor z))
         (fx (smoothstep (- x gx)))
         (fy (smoothstep (- y gy)))
         (fz (smoothstep (- z gz))))
    (flet ((corner (dx dy dz)
             (hash-unit-4 seed (+ gx dx) (+ gy dy) (+ gz dz))))
      (lerp (lerp (lerp (corner 0 0 0) (corner 1 0 0) fx)
                  (lerp (corner 0 1 0) (corner 1 1 0) fx) fy)
            (lerp (lerp (corner 0 0 1) (corner 1 0 1) fx)
                  (lerp (corner 0 1 1) (corner 1 1 1) fx) fy)
            fz))))

;;;; Climate.  Temperature falls with altitude and rises again in the deep,
;;;; so biomes layer vertically as well as horizontally.

(defun temperature-at (x y z)
  "Roughly 0 (freezing) .. 1 (hot) at a position."
  (let ((base (fbm-2d (sub-seed *world-seed* +domain-biome+)
                      (* x 0.004d0) (* z 0.004d0) 3)))
    (+ base
       (genome-temperature-offset *genome*)
       (- (* (max 0 (- y 24)) 0.008d0))     ; colder high up
       (* (max 0 (- -40 y)) 0.006d0))))    ; hotter deep down

(defun humidity-at (x z)
  (let ((base (fbm-2d (hash64-2 (sub-seed *world-seed* +domain-biome+) 77)
                      (* x 0.005d0) (* z 0.005d0) 3)))
    (+ base (genome-humidity-offset *genome*))))

(defun biome-at (x y z)
  (let ((temp (temperature-at x y z))
        (hum (humidity-at x z)))
    (cond ((< y -80) :crystal-deep)
          ((and (> y 28) (< temp 0.48d0)) :alpine)
          ((< temp 0.32d0) :snow)
          ((and (> temp 0.74d0) (< hum 0.34d0)) :mesa)
          ((and (> temp 0.68d0) (< hum 0.42d0)) :desert)
          ((and (> temp 0.62d0) (> hum 0.66d0)) :jungle)
          ((and (> hum 0.68d0) (<= y (+ (genome-sea-level *genome*) 3)))
           :swamp)
          ((> hum 0.62d0) :forest)
          (t :plains))))

(defun terrain-height (x z)
  "Surface height (y of the top solid block) of the column at X, Z."
  (let* ((scale (genome-terrain-scale *genome*))
         (seed (sub-seed *world-seed* +domain-terrain+))
         (continent (fbm-2d seed (* x scale 0.35d0) (* z scale 0.35d0) 3))
         (detail (fbm-2d (hash64-2 seed 5) (* x scale) (* z scale) 4))
         (amp (genome-terrain-amplitude *genome*)))
    (round (+ 6.0d0
              (* (- continent 0.5d0) 2.0d0 amp)
              (* (- detail 0.5d0) amp 0.6d0)))))

(defun cave-p (x y z)
  (> (value-noise-3d (sub-seed *world-seed* +domain-cave+)
                     (* x 0.09d0) (* y 0.09d0) (* z 0.09d0))
     (genome-cave-threshold *genome*)))

(defun lava-pocket-p (x y z)
  (and (< y -56)
       (> (value-noise-3d (hash64-2 (sub-seed *world-seed* +domain-cave+) 9)
                          (* x 0.06d0) (* y 0.06d0) (* z 0.06d0))
          0.80d0)))

(defun sky-island-density (x y z)
  "0..1 density field for floating islands; only meaningful high above
the surface.  Layered in bands so islands keep appearing as you climb."
  (let ((band (abs (sin (* y 0.045d0)))))
    (* (value-noise-3d (sub-seed *world-seed* +domain-sky+)
                       (* x 0.045d0) (* y 0.045d0) (* z 0.045d0))
       (+ 0.35d0 (* 0.65d0 band)))))

(defun sky-island-p (x y z)
  (and (> y 48)
       (> (sky-island-density x y z)
          (- 0.92d0 (* 0.30d0 (genome-sky-island-density *genome*))))))

(defun flora-p (x z biome)
  (let ((factor (case biome
                  (:jungle 0.35d0) (:swamp 0.28d0) (:forest 0.12d0)
                  (:plains 0.10d0) (otherwise 0.0d0))))
    (and (plusp factor)
         (< (hash-unit-3 (sub-seed *world-seed* +domain-flora+) x z)
            (* factor (genome-flora-density *genome*))))))

(defun surface-block (y biome)
  (cond ((<= y (genome-sea-level *genome*)) +sand+)
        ((eq biome :desert) +sand+)
        ((eq biome :mesa) +brick+)
        ((eq biome :snow) +snow+)
        ((eq biome :alpine) +stone+)
        ((eq biome :swamp) +dirt+)
        (t +grass+)))

(defun block-at (x y z &optional (height (terrain-height x z)))
  "The generated block at integer X Y Z, for any Y.  Pure function of the
seed; player edits live in chunks on top of this."
  (let ((sea (genome-sea-level *genome*)))
    (cond
      ;; Above the surface.
      ((> y height)
       (cond
         ((sky-island-p x y z)
          (if (sky-island-p x (1+ y) z)
              (if (< (temperature-at x y z) 0.32d0) +snow+ +stone+)
              (if (< (temperature-at x y z) 0.32d0) +snow+ +grass+)))
         ((<= y sea)
          (if (and (= y sea) (< (temperature-at x y z) 0.30d0))
              +ice+
              +water+))
         ((and (= y (1+ height)) (> y sea)
               (flora-p x z (biome-at x y z)))
          +plant+)
         (t +air+)))
      ;; The surface block itself.
      ((= y height)
       (surface-block y (biome-at x y z)))
      ;; Just under the surface.
      ((> y (- height 4))
       (case (biome-at x y z)
         (:desert +sand+)
         ;; Mesa strata: banded brick and sand.
         (:mesa (if (evenp (floor y 2)) +brick+ +sand+))
         (:alpine +stone+)
         (otherwise +dirt+)))
      ;; Underground, forever: caves, lava pockets, deep strata.
      ((lava-pocket-p x y z) +lava+)
      ;; Crystal deep: glowing clusters stud the cave walls.
      ((and (< y -80) (cave-p x y z)
            (> (value-noise-3d (hash64-2 (sub-seed *world-seed*
                                                   +domain-cave+)
                                         31)
                               (* x 0.15d0) (* y 0.15d0) (* z 0.15d0))
               0.78d0))
       +glow+)
      ((cave-p x y z) +air+)
      ((< y -48) +deep-stone+)
      (t +stone+))))

;; Defined in structures.lisp and trees.lisp.
(declaim (ftype (function (integer integer integer integer) list)
                structures-overlapping trees-overlapping)
         (ftype (function (t integer integer integer) (or null integer))
                structure-block tree-block))

(defun generate-chunk (chunk)
  "Fill CHUNK's blocks from the generation function, then apply any
seed-driven structure overrides.  Column heights and candidate
structures are computed once per chunk instead of once per block."
  (let ((blocks (chunk-blocks chunk))
        (base-x (* (chunk-x chunk) +chunk-size+))
        (base-y (* (chunk-y chunk) +chunk-size+))
        (base-z (* (chunk-z chunk) +chunk-size+))
        (heights (make-array (list +chunk-size+ +chunk-size+)
                             :element-type 'integer)))
    (dotimes (lx +chunk-size+)
      (dotimes (lz +chunk-size+)
        (setf (aref heights lx lz)
              (terrain-height (+ base-x lx) (+ base-z lz)))))
    (let ((trees (trees-overlapping
                  base-x base-z
                  (+ base-x (1- +chunk-size+))
                  (+ base-z (1- +chunk-size+))))
          (structures (structures-overlapping
                       base-x base-z
                       (+ base-x (1- +chunk-size+))
                       (+ base-z (1- +chunk-size+)))))
      (dotimes (lx +chunk-size+)
        (dotimes (ly +chunk-size+)
          (dotimes (lz +chunk-size+)
            (let* ((x (+ base-x lx)) (y (+ base-y ly)) (z (+ base-z lz))
                   (block (block-at x y z (aref heights lx lz))))
              ;; Trees first, then structures: a house always wins
              ;; over a canopy growing through it.
              (dolist (tree trees)
                (let ((override (tree-block tree x y z)))
                  (when override
                    (setf block override)
                    (return))))
              (dolist (s structures)
                (let ((override (structure-block s x y z)))
                  (when override
                    (setf block override)
                    (return))))
              (setf (aref blocks lx ly lz) block))))))
    (apply-edits-to-chunk chunk)
    (setf (chunk-mesh chunk) nil
          (chunk-needs-update chunk) t)
    chunk))
