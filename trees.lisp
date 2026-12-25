(in-package :minecraft-3d)

;;;; Seed-driven trees.
;;;;
;;;; Like the mob species, each seed invents its own tree species:
;;;; canopy shape, height range, canopy radius, trunk material and how
;;;; much glowing fruit it bears.  Individual trees are placed one per
;;;; 8x8 cell at most, rolled from the flora sub-seed; how many cells
;;;; get a tree depends on the biome and the genome's flora density
;;;; (dense in forests, sparse on plains, none underwater).  Deserts
;;;; grow cacti and snowy biomes grow conifers whatever the species,
;;;; and an occasional tree breaks ranks with a different shape.
;;;; Trees are applied as block overrides while chunks generate --
;;;; before structures, so a house always wins over a canopy.

(defconstant +tree-cell-size+ 8)
(defconstant +tree-max-radius+ 4)

(defstruct tree-species
  (shape :blob)                 ; :blob :cone :umbrella :column :droopy
  (min-height 4 :type integer)
  (max-height 7 :type integer)
  (radius 2 :type integer)
  (fruitiness 0.0d0 :type double-float) ; glowing fruit in the canopy
  (trunk +wood+ :type integer))

(defun world-tree-species (&optional (seed *world-seed*))
  "The tree species invented by SEED."
  (let ((key (sub-seed (parse-seed seed) +domain-flora+)))
    (make-tree-species
     :shape (roll-pick key 20 #(:blob :cone :umbrella :column :droopy))
     :min-height (roll-int key 21 3 5)
     :max-height (roll-int key 22 6 10)
     :radius (roll-int key 23 2 3)
     :fruitiness (structure-roll key 24)
     :trunk (roll-pick key 25 (vector +wood+ +wood+ +plank+ +deep-stone+)))))

(defun print-tree-species (&optional (stream *standard-output*))
  (let ((s (world-tree-species)))
    (format stream
            "~&Trees: ~A canopy, ~D-~D blocks tall, radius ~D, ~
             ~A trunk~:[~;, glowing fruit~].~%"
            (tree-species-shape s)
            (tree-species-min-height s) (tree-species-max-height s)
            (tree-species-radius s)
            (block-name (tree-species-trunk s))
            (> (tree-species-fruitiness s) 0.35d0)))
  (world-tree-species))

(defstruct (world-tree (:conc-name tree-))
  (x 0 :type integer)
  (y 0 :type integer)           ; base: first trunk block above ground
  (z 0 :type integer)
  (height 5 :type integer)      ; trunk height
  (radius 2 :type integer)
  (shape :blob)
  (biome :plains)
  (trunk +wood+ :type integer)
  (fruitiness 0.0d0 :type double-float)
  (key 0 :type integer))

(defun tree-in-cell (cell-x cell-z)
  "The tree anchored in cell (CELL-X, CELL-Z), or NIL.  Pure function
of the seed and cell coordinates."
  (let* ((key (hash64-3 (hash64-2 (sub-seed *world-seed* +domain-flora+)
                                  1000)
                        cell-x cell-z))
         (ax (+ (* cell-x +tree-cell-size+) (roll-int key 0 2 5)))
         (az (+ (* cell-z +tree-cell-size+) (roll-int key 1 2 5)))
         (ground (terrain-height ax az)))
    (when (> ground (genome-sea-level *genome*))
      (let* ((biome (biome-at ax (1+ ground) az))
             (factor (case biome
                       (:jungle 1.6d0)
                       (:forest 1.15d0)
                       (:swamp 0.85d0)
                       (:plains 0.5d0)
                       (:snow 0.45d0)
                       (:desert 0.3d0)
                       (:mesa 0.08d0)
                       (:alpine 0.15d0)
                       (otherwise 0.4d0)))
             (probability (min 0.95d0
                               (* factor
                                  (genome-flora-density *genome*)))))
        (when (< (structure-roll key 2) probability)
          (let ((species (world-tree-species)))
            (make-world-tree
             :x ax :y (1+ ground) :z az :key key :biome biome
             :shape (cond ((eq biome :desert) :cactus)
                          ((eq biome :snow) :cone)
                          ((eq biome :swamp) :droopy)
                          ((eq biome :jungle) :umbrella)
                          ;; An occasional oddball tree.
                          ((< (structure-roll key 3) 0.15d0)
                           (roll-pick key 4
                                      #(:blob :cone :umbrella :column
                                        :droopy)))
                          (t (tree-species-shape species)))
             :height (cond ((eq biome :desert) (roll-int key 5 3 5))
                           ((eq biome :jungle)
                            (+ 3 (roll-int key 5
                                           (tree-species-min-height species)
                                           (tree-species-max-height species))))
                           (t (roll-int key 5
                                        (tree-species-min-height species)
                                        (tree-species-max-height species))))
             :radius (max 1 (+ (tree-species-radius species)
                               (roll-int key 6 -1 0)))
             :trunk (tree-species-trunk species)
             :fruitiness (tree-species-fruitiness species))))))))

(defun trees-overlapping (min-x min-z max-x max-z)
  "All trees that could reach into the rectangle, in cell order."
  (let ((r +tree-max-radius+)
        (found '()))
    (loop for cx from (floor (- min-x r) +tree-cell-size+)
            to (floor (+ max-x r) +tree-cell-size+)
          do (loop for cz from (floor (- min-z r) +tree-cell-size+)
                     to (floor (+ max-z r) +tree-cell-size+)
                   do (let ((tree (tree-in-cell cx cz)))
                        (when tree (push tree found)))))
    (nreverse found)))

;;;; Geometry.  TREE-BLOCK returns the block a tree wants at a position,
;;;; or NIL for "no opinion".

(defun leaf-block (tree x y z &optional top-p)
  "Canopy block: leaves, occasional glowing fruit, snow on top in
snowy biomes."
  (let ((roll (hash-unit-4 (tree-key tree) x y z)))
    (cond ((< roll (* 0.08d0 (tree-fruitiness tree))) +glow+)
          ((and top-p (eq (tree-biome tree) :snow) (< roll 0.6d0))
           +snow+)
          (t +leaves+))))

(defun canopy-disc-p (tree dx dz radius x y z)
  "True inside a canopy disc, with ragged corners."
  (let ((dist2 (+ (* dx dx) (* dz dz))))
    (and (<= dist2 (+ (* radius radius) radius))
         (not (and (= (abs dx) radius) (= (abs dz) radius)
                   (< (hash-unit-4 (tree-key tree) x y z) 0.7d0))))))

(defun tree-block (tree x y z)
  "Block TREE wants at X Y Z, or NIL for no opinion."
  (let ((dx (- x (tree-x tree)))
        (dy (- y (tree-y tree)))
        (dz (- z (tree-z tree)))
        (h (tree-height tree))
        (r (tree-radius tree)))
    (when (and (<= (abs dx) +tree-max-radius+)
               (<= (abs dz) +tree-max-radius+)
               (<= 0 dy (+ h 4)))
      (case (tree-shape tree)
        (:cactus
         (cond ((and (zerop dx) (zerop dz) (< dy h)) +leaves+)
               ((and (zerop dx) (zerop dz) (= dy h)
                     (< (structure-roll (tree-key tree) 7) 0.5d0))
                +glow+)                 ; cactus flower
               ;; One arm, on a seed-chosen side.
               ((let ((side (roll-int (tree-key tree) 8 0 3)))
                  (and (<= 2 dy (min (1- h) 4))
                       (case side
                         (0 (and (= dx 1) (zerop dz)))
                         (1 (and (= dx -1) (zerop dz)))
                         (2 (and (zerop dx) (= dz 1)))
                         (3 (and (zerop dx) (= dz -1))))))
                +leaves+)
               (t nil)))
        (otherwise
         (cond
           ;; Trunk, plus a short branch near the top.
           ((and (zerop dx) (zerop dz) (< dy h)) (tree-trunk tree))
           ((and (= dy (- h 2)) (<= 1 (abs dx) 2) (zerop dz)
                 (evenp (tree-key tree)))
            (tree-trunk tree))
           ((and (= dy (- h 2)) (<= 1 (abs dz) 2) (zerop dx)
                 (oddp (tree-key tree)))
            (tree-trunk tree))
           (t
            (case (tree-shape tree)
              (:blob
               (when (<= (+ (* dx dx) (* dz dz)
                            (* (- dy h) (- dy h)))
                         (* r r))
                 (leaf-block tree x y z (= dy (+ h r)))))
              (:cone
               (let* ((base (floor (* h 0.35d0)))
                      (top (+ h 3)))
                 (when (<= base dy top)
                   (let ((layer-radius
                           (max 0 (round (* r (/ (- top dy)
                                                 (max 1 (- top base))))))))
                     (when (canopy-disc-p tree dx dz layer-radius x y z)
                       (leaf-block tree x y z (= dy top)))))))
              (:umbrella
               (cond ((and (= dy h)
                           (canopy-disc-p tree dx dz (1+ r) x y z))
                      (leaf-block tree x y z))
                     ((and (= dy (1+ h))
                           (canopy-disc-p tree dx dz r x y z))
                      (leaf-block tree x y z t))
                     (t nil)))
              (:column
               (when (and (<= (- h 2) dy (+ h 2))
                          (<= (+ (abs dx) (abs dz)) 1))
                 (leaf-block tree x y z (= dy (+ h 2)))))
              (:droopy
               (cond ((and (<= h dy (1+ h))
                           (canopy-disc-p tree dx dz r x y z))
                      (leaf-block tree x y z (= dy (1+ h))))
                     ;; Hanging strands around the rim.
                     ((and (<= (- h 2) dy (1- h))
                           (<= (abs (- (+ (* dx dx) (* dz dz))
                                       (* r r)))
                               r)
                           (< (hash-unit-3 (tree-key tree) x z) 0.55d0))
                      (leaf-block tree x y z))
                     (t nil)))))))))))

(defun tree-block-at (x y z)
  "Tree override at X Y Z from any nearby tree, or NIL."
  (dolist (tree (trees-overlapping x z x z))
    (let ((block (tree-block tree x y z)))
      (when block (return block)))))
