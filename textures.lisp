(in-package :minecraft-3d)

;;;; Procedural block textures.
;;;;
;;;; No image files: a 16x16 tile per block face is painted pixel by
;;;; pixel from the seed -- base colour from the world palette, pattern
;;;; from the pattern sub-seed and the genome's pattern scale/contrast.
;;;; Grass gets a green top and a dirt side with a grassy fringe, logs
;;;; get bark stripes and growth rings, bricks get mortar, planks get
;;;; boards and nails, lava gets a dark crust with bright cracks, and
;;;; so on.  The same seed paints the same atlas on every run; a
;;;; different seed repaints the whole world.

(defconstant +tile-size+ 16)
(defconstant +atlas-columns+ 8)
(defconstant +atlas-rows+ 4)

;; Tile indices in the atlas.
(defconstant +tile-grass-top+ 0)
(defconstant +tile-grass-side+ 1)
(defconstant +tile-dirt+ 2)
(defconstant +tile-stone+ 3)
(defconstant +tile-sand+ 4)
(defconstant +tile-water+ 5)
(defconstant +tile-wood-side+ 6)
(defconstant +tile-wood-top+ 7)
(defconstant +tile-leaves+ 8)
(defconstant +tile-snow+ 9)
(defconstant +tile-lava+ 10)
(defconstant +tile-deep-stone+ 11)
(defconstant +tile-ice+ 12)
(defconstant +tile-plant+ 13)
(defconstant +tile-plank+ 14)
(defconstant +tile-brick+ 15)
(defconstant +tile-glass+ 16)
(defconstant +tile-glow+ 17)
(defconstant +tile-torch+ 18)

(defun block-tile (block-id face)
  "Atlas tile for BLOCK-ID on FACE (0..5, 4 = top, 5 = bottom)."
  (case block-id
    (#.+grass+ (cond ((= face 4) +tile-grass-top+)
                     ((= face 5) +tile-dirt+)
                     (t +tile-grass-side+)))
    (#.+dirt+ +tile-dirt+)
    (#.+stone+ +tile-stone+)
    (#.+sand+ +tile-sand+)
    (#.+water+ +tile-water+)
    (#.+wood+ (if (member face '(4 5)) +tile-wood-top+ +tile-wood-side+))
    (#.+leaves+ +tile-leaves+)
    (#.+snow+ +tile-snow+)
    (#.+lava+ +tile-lava+)
    (#.+deep-stone+ +tile-deep-stone+)
    (#.+ice+ +tile-ice+)
    (#.+plant+ +tile-plant+)
    (#.+plank+ +tile-plank+)
    (#.+brick+ +tile-brick+)
    (#.+glass+ +tile-glass+)
    (#.+glow+ +tile-glow+)
    (#.+torch+ +tile-torch+)
    (otherwise +tile-stone+)))

(defun tile-base-block (tile)
  (case tile
    ((#.+tile-grass-top+ #.+tile-grass-side+) +grass+)
    (#.+tile-dirt+ +dirt+)
    (#.+tile-stone+ +stone+)
    (#.+tile-sand+ +sand+)
    (#.+tile-water+ +water+)
    ((#.+tile-wood-side+ #.+tile-wood-top+) +wood+)
    (#.+tile-leaves+ +leaves+)
    (#.+tile-snow+ +snow+)
    (#.+tile-lava+ +lava+)
    (#.+tile-deep-stone+ +deep-stone+)
    (#.+tile-ice+ +ice+)
    (#.+tile-plant+ +plant+)
    (#.+tile-plank+ +plank+)
    (#.+tile-brick+ +brick+)
    (#.+tile-glass+ +glass+)
    (#.+tile-glow+ +glow+)
    (#.+tile-torch+ +torch+)
    (otherwise +stone+)))

(defun tile-noise (tile px py)
  "Deterministic per-pixel noise in [0,1), honouring pattern scale."
  (let ((scale (max 1 (genome-pattern-scale *genome*))))
    (hash-unit-4 (sub-seed *world-seed* +domain-pattern+)
                 tile (floor px scale) (floor py scale))))

(defun tile-pixel (tile px py)
  "RGBA bytes for pixel PX, PY (0..15, PY 0 = top) of TILE."
  (let* ((noise (tile-noise tile px py))
         (contrast (genome-pattern-contrast *genome*))
         (brightness (+ (- 1.0d0 contrast) (* 2.0d0 contrast noise)))
         (alpha 255)
         (block (tile-base-block tile)))
    (case tile
      (#.+tile-grass-side+
       ;; Dirt with a jagged grass fringe along the top.
       (if (< py (+ 3 (floor (* 3 (tile-noise tile px 99)))))
           (setf block +grass+)
           (setf block +dirt+)))
      (#.+tile-grass-top+
       (when (< noise 0.12d0) (setf brightness (* brightness 0.75d0)))
       (when (> noise 0.92d0) (setf brightness (* brightness 1.25d0))))
      (#.+tile-dirt+
       (when (< noise 0.08d0) (setf brightness (* brightness 1.5d0))))
      (#.+tile-stone+
       ;; Blotches plus a few dark cracks.
       (setf brightness
             (* (+ 0.85d0 (* 0.3d0 (tile-noise tile (floor px 4)
                                                (floor py 4))))
                (if (< noise 0.06d0) 0.55d0 1.0d0))))
      (#.+tile-sand+
       (setf brightness (* brightness
                           (+ 0.95d0 (* 0.1d0 (sin (* py 1.7d0)))))))
      (#.+tile-water+
       (setf alpha 190
             brightness (* brightness
                           (if (< (mod (+ py (floor (* 2 (sin (* px 0.8d0)))))
                                       5)
                                  1)
                               1.35d0 1.0d0))))
      (#.+tile-wood-side+
       ;; Vertical bark stripes.
       (setf brightness (* brightness
                           (case (mod px 4)
                             (0 0.55d0) (2 1.15d0) (otherwise 0.9d0)))))
      (#.+tile-wood-top+
       ;; Growth rings around the centre.
       (let ((dist (sqrt (+ (expt (- px 7.5d0) 2)
                            (expt (- py 7.5d0) 2)))))
         (setf brightness (* brightness
                             (if (evenp (floor dist)) 1.12d0 0.72d0)))))
      (#.+tile-leaves+
       (cond ((< noise 0.16d0) (setf brightness 0.35d0))
             ((> noise 0.88d0) (setf brightness 1.3d0))))
      (#.+tile-snow+
       (setf brightness (if (> noise 0.93d0) 1.0d0
                            (+ 0.92d0 (* 0.08d0 noise)))))
      (#.+tile-lava+
       ;; Dark crust plates with bright cracks between them.
       (if (< (tile-noise tile (floor px 3) (floor py 3)) 0.45d0)
           (setf brightness 0.22d0)
           (setf brightness (+ 1.0d0 (* 0.5d0 noise)))))
      (#.+tile-deep-stone+
       (when (and (< (mod (+ px (* 2 py)) 11) 1) (> noise 0.4d0))
         (setf brightness 1.9d0)))     ; glowing mineral vein
      (#.+tile-ice+
       (setf alpha 225
             brightness (if (< (mod (+ px py) 9) 1)
                            1.25d0
                            (+ 0.9d0 (* 0.15d0 noise)))))
      (#.+tile-plant+
       ;; Vertical blades, darker at the base.
       (setf brightness (* (if (evenp px) 1.15d0 0.8d0)
                           (+ 0.65d0 (* 0.035d0 (- 15 py))))))
      (#.+tile-plank+
       (cond ((zerop (mod py 4)) (setf brightness 0.45d0)) ; board seam
             ((and (member px '(1 14)) (= (mod py 4) 2))
              (setf brightness 0.35d0))                    ; nails
             (t (setf brightness
                      (* brightness
                         (+ 0.9d0 (* 0.2d0
                                     (tile-noise tile px
                                                 (floor py 4)))))))))
      (#.+tile-brick+
       ;; Mortar lines: horizontal every 4, vertical offset per row.
       (if (or (zerop (mod py 4))
               (zerop (mod (+ px (if (evenp (floor py 4)) 0 4)) 8)))
           (setf brightness 1.65d0)
           (setf brightness (* brightness
                               (+ 0.85d0 (* 0.3d0
                                            (tile-noise tile
                                                        (floor px 8)
                                                        (floor py 4))))))))
      (#.+tile-glass+
       (setf alpha (cond ((or (zerop px) (zerop py)
                              (= px 15) (= py 15))
                          220)          ; frame
                         ((< (abs (- px py 4)) 2) 150) ; shine streak
                         (t 70))
             brightness 1.05d0))
      (#.+tile-torch+
       ;; Flame on top, wooden handle below, dark around.
       (cond ((and (<= 5 px 10) (<= py 5))
              (setf brightness (+ 1.1d0 (* 0.4d0 noise))))
             ((and (<= 7 px 8) (> py 5))
              (setf block +wood+ brightness 0.9d0))
             (t (setf brightness 0.12d0))))
      (#.+tile-glow+
       ;; Crystal facets with bright cores.
       (setf brightness (+ 0.95d0
                           (* 0.45d0 (tile-noise tile (floor px 4)
                                                 (floor py 4))))
             alpha 255)
       (when (> noise 0.93d0) (setf brightness 1.6d0))))
    (multiple-value-bind (r g b) (get-block-color block)
      (flet ((to-byte (v)
               (max 0 (min 255 (round (* 255.0d0 v brightness))))))
        (values (to-byte r) (to-byte g) (to-byte b) alpha)))))

(defun make-texture-atlas ()
  "RGBA byte vector for the whole atlas, bottom row first (OpenGL
order), plus its width and height in pixels."
  (let* ((width (* +atlas-columns+ +tile-size+))
         (height (* +atlas-rows+ +tile-size+))
         (data (make-array (* width height 4)
                           :element-type '(unsigned-byte 8))))
    (dotimes (tile (* +atlas-columns+ +atlas-rows+))
      (let ((origin-x (* (mod tile +atlas-columns+) +tile-size+))
            (origin-y (* (floor tile +atlas-columns+) +tile-size+)))
        (dotimes (py +tile-size+)
          (dotimes (px +tile-size+)
            (multiple-value-bind (r g b a) (tile-pixel tile px py)
              ;; Flip vertically: atlas row 0 is the top in tile space,
              ;; the last row in GL memory.
              (let ((index (* 4 (+ (+ origin-x px)
                                   (* width
                                      (- height 1 (+ origin-y py)))))))
                (setf (aref data index) r
                      (aref data (+ index 1)) g
                      (aref data (+ index 2)) b
                      (aref data (+ index 3)) a)))))))
    (values data width height)))

(defun tile-uv (tile u v)
  "Atlas UV for tile-local U, V in [0,1], inset half a texel so
neighbouring tiles never bleed in."
  (let ((col (mod tile +atlas-columns+))
        (row (floor tile +atlas-columns+))
        (width (* +atlas-columns+ +tile-size+))
        (height (* +atlas-rows+ +tile-size+)))
    (values (/ (+ (* col +tile-size+) 0.5d0 (* u (- +tile-size+ 1)))
               width)
            ;; V 1 is the top of the tile; atlas rows run top-down.
            (- 1.0d0
               (/ (+ (* row +tile-size+) 0.5d0
                     (* (- 1.0d0 v) (- +tile-size+ 1)))
                  height)))))
