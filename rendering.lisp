(in-package :minecraft-3d)

;;;; Rendering.  Each chunk builds a mesh of only its visible faces
;;;; (a face is visible when the neighbouring block is not solid), with
;;;; colours from the seed palette/pattern and per-vertex sky/block
;;;; light plus ambient occlusion baked in.  Meshes are rebuilt when a
;;;; chunk changes or the daylight level steps.  Vertices are emitted
;;;; relative to the player's eye, so float precision never degrades
;;;; with altitude.

(defparameter *faces*
  ;; normal        shade  corners (counter-clockwise seen from outside)
  #((( 0  0  1) 0.72d0 ((0 0 1) (1 0 1) (1 1 1) (0 1 1)))   ; +Z
    (( 0  0 -1) 0.72d0 ((1 0 0) (0 0 0) (0 1 0) (1 1 0)))   ; -Z
    (( 1  0  0) 0.84d0 ((1 0 1) (1 0 0) (1 1 0) (1 1 1)))   ; +X
    ((-1  0  0) 0.84d0 ((0 0 0) (0 0 1) (0 1 1) (0 1 0)))   ; -X
    (( 0  1  0) 1.00d0 ((0 1 1) (1 1 1) (1 1 0) (0 1 0)))   ; +Y
    (( 0 -1  0) 0.55d0 ((0 0 0) (1 0 0) (1 0 1) (0 0 1))))) ; -Y

(defun face-visible-p (block-id neighbour-id)
  ;; Faces show against air/fluids and through glass and ice.
  (and (or (not (solid-block-p neighbour-id))
           (member neighbour-id (list +glass+ +ice+)))
       (/= neighbour-id block-id)))

(defun face-tangents (normal corner)
  "The two in-plane axis steps toward CORNER of a face with NORMAL,
for ambient occlusion sampling."
  (let ((axes (loop for axis from 0 to 2
                    unless (/= (nth axis normal) 0)
                      collect axis)))
    (mapcar (lambda (axis)
              (let ((step (list 0 0 0)))
                (setf (nth axis step)
                      (if (= (nth axis corner) 1) 1 -1))
                step))
            axes)))

(defun build-chunk-mesh (chunk)
  (compute-chunk-lighting chunk)
  (let ((blocks (chunk-blocks chunk))
        (base-x (* (chunk-x chunk) +chunk-size+))
        (base-y (* (chunk-y chunk) +chunk-size+))
        (base-z (* (chunk-z chunk) +chunk-size+))
        (mesh '()))
    (dotimes (lx +chunk-size+)
      (dotimes (ly +chunk-size+)
        (dotimes (lz +chunk-size+)
          (let ((block-id (aref blocks lx ly lz)))
            (unless (= block-id +air+)
              (let ((wx (+ base-x lx)) (wy (+ base-y ly)) (wz (+ base-z lz)))
                (dotimes (f 6)
                  (let* ((face (aref *faces* f))
                         (n (first face))
                         (nlx (+ lx (first n)))
                         (nly (+ ly (second n)))
                         (nlz (+ lz (third n)))
                         (neighbour
                           (if (and (<= 0 nlx (1- +chunk-size+))
                                    (<= 0 nly (1- +chunk-size+))
                                    (<= 0 nlz (1- +chunk-size+)))
                               (aref blocks nlx nly nlz)
                               (get-block (+ wx (first n))
                                          (+ wy (second n))
                                          (+ wz (third n))))))
                    (when (face-visible-p block-id neighbour)
                      (let ((tile (block-tile block-id f)))
                        (multiple-value-bind (sky block-light)
                            (get-light (+ wx (first n))
                                       (+ wy (second n))
                                       (+ wz (third n)))
                          ;; Emitters light their own faces fully.
                          (setf block-light
                                (max block-light
                                     (block-emission block-id)))
                          (let ((vertices
                                  (mapcar
                                   (lambda (corner)
                                     (destructuring-bind (ta tb)
                                         (face-tangents n corner)
                                       (list sky block-light
                                             (vertex-ao wx wy wz n ta tb))))
                                   (third face))))
                            (push (list wx wy wz f tile vertices)
                                  mesh)))))))))))))
    (setf (chunk-mesh chunk) mesh
          (chunk-needs-update chunk) nil)
    mesh))

(defparameter *chunk-display-lists* (make-hash-table :test 'eq)
  "Chunk -> display list id, so lists of unloaded chunks can be freed.")

(defun cleanup-display-lists ()
  (let ((doomed '()))
    (maphash (lambda (chunk id)
               (unless (eq chunk (find-chunk (chunk-x chunk)
                                             (chunk-y chunk)
                                             (chunk-z chunk)))
                 (push (cons chunk id) doomed)))
             *chunk-display-lists*)
    (dolist (entry doomed)
      (gl:delete-lists (cdr entry) 1)
      (remhash (car entry) *chunk-display-lists*))))

(defun compile-chunk-display-list (chunk)
  "Bake the chunk mesh into an OpenGL display list with vertices relative
to the chunk origin, so per-frame rendering is one glCallList per chunk
instead of tens of thousands of immediate-mode vertices.  Final vertex
colours combine palette, directional shade, sky/block light at the
current time of day, and ambient occlusion."
  (when (chunk-display-list chunk)
    (gl:delete-lists (chunk-display-list chunk) 1))
  (let ((id (gl:gen-lists 1))
        (base-x (* (chunk-x chunk) +chunk-size+))
        (base-y (* (chunk-y chunk) +chunk-size+))
        (base-z (* (chunk-z chunk) +chunk-size+)))
    (gl:new-list id :compile)
    (gl:with-primitives :triangles
      (dolist (face (chunk-mesh chunk))
        (destructuring-bind (wx wy wz f tile vertices) face
          (let* ((corners (third (aref *faces* f)))
                 (shade (second (aref *faces* f)))
                 ;; Flip the quad diagonal toward the brighter pair of
                 ;; corners so AO interpolates without a crease.
                 (ao (mapcar #'third vertices))
                 (order (if (> (+ (nth 0 ao) (nth 2 ao))
                               (+ (nth 1 ao) (nth 3 ao)))
                            '(0 1 2 0 2 3)
                            '(1 2 3 1 3 0))))
            (dolist (i order)
              (destructuring-bind (sky block-light vertex-ao)
                  (nth i vertices)
                (let ((brightness (* shade
                                     (light-brightness sky block-light)
                                     (ao-brightness vertex-ao))))
                  ;; Colour lives in the texture; vertex colour is
                  ;; pure lighting, modulated by OpenGL.
                  (gl:color brightness brightness brightness)))
              (let* ((c (nth i corners))
                     (normal (first (aref *faces* f)))
                     ;; Project the corner onto the face's two axes.
                     (u (cond ((/= (first normal) 0) (third c))
                              (t (first c))))
                     (v (cond ((/= (second normal) 0) (third c))
                              (t (second c)))))
                (multiple-value-bind (tu tv) (tile-uv tile u v)
                  (gl:tex-coord tu tv))
                (gl:vertex (- (+ wx (first c)) base-x)
                           (- (+ wy (second c)) base-y)
                           (- (+ wz (third c)) base-z))))))))
    (gl:end-list)
    (setf (chunk-display-list chunk) id
          (gethash chunk *chunk-display-lists*) id)))

(defun render-chunk (chunk eye-x eye-y eye-z)
  (when (chunk-needs-update chunk)
    (build-chunk-mesh chunk)
    (compile-chunk-display-list chunk))
  (gl:push-matrix)
  (gl:translate (- (* (chunk-x chunk) +chunk-size+) eye-x)
                (- (* (chunk-y chunk) +chunk-size+) eye-y)
                (- (* (chunk-z chunk) +chunk-size+) eye-z))
  (gl:call-list (chunk-display-list chunk))
  (gl:pop-matrix))

(defun draw-block-outline (player eye-x eye-y eye-z)
  (multiple-value-bind (x y z) (raycast-from-player player 8.0d0)
    (when x
      (gl:color 0.05d0 0.05d0 0.05d0)
      (gl:line-width 2.0)
      (let ((edges '((0 0 0 1 0 0) (0 1 0 1 1 0) (0 0 1 1 0 1) (0 1 1 1 1 1)
                     (0 0 0 0 1 0) (1 0 0 1 1 0) (0 0 1 0 1 1) (1 0 1 1 1 1)
                     (0 0 0 0 0 1) (1 0 0 1 0 1) (0 1 0 0 1 1) (1 1 0 1 1 1))))
        (dolist (e edges)
          (gl:vertex (- (+ x (first e)) eye-x)
                     (- (+ y (second e)) eye-y)
                     (- (+ z (third e)) eye-z))
          (gl:vertex (- (+ x (fourth e)) eye-x)
                     (- (+ y (fifth e)) eye-y)
                     (- (+ z (sixth e)) eye-z)))))))

;;;; Mob rendering: boxy bodies whose colours and spot pattern come from
;;;; the species (hence from the seed).  Local -Z is the mob's front.

(defun render-box (cx cy cz sx sy sz r g b &optional spot-rgb)
  (gl:with-primitives :triangles
    (dotimes (f 6)
      (let* ((face (aref *faces* f))
             (shade (second face))
             (corners (third face)))
        (if (and spot-rgb (oddp f))
            (gl:color (* (first spot-rgb) shade)
                      (* (second spot-rgb) shade)
                      (* (third spot-rgb) shade))
            (gl:color (* r shade) (* g shade) (* b shade)))
        (dolist (i '(0 1 2 0 2 3))
          (let ((c (nth i corners)))
            (gl:vertex (+ cx (* (- (first c) 0.5d0) sx))
                       (+ cy (* (- (second c) 0.5d0) sy))
                       (+ cz (* (- (third c) 0.5d0) sz)))))))))

(defun render-mob (mob eye-x eye-y eye-z)
  (let* ((sp (mob-species mob))
         (size (mob-species-size sp))
         (hurt (plusp (mob-hurt-timer mob))))
    (multiple-value-bind (sky block-light)
        (get-light (floor (mob-x mob)) (floor (mob-y mob))
                   (floor (mob-z mob)))
      (let ((light (light-brightness sky block-light)))
    (multiple-value-bind (r g b)
        (hsv->rgb (+ (mob-species-hue sp) (genome-palette-shift *genome*))
                  0.55d0 (* 0.75d0 light))
      (multiple-value-bind (ar ag ab)
          (hsv->rgb (+ (mob-species-accent-hue sp)
                       (genome-palette-shift *genome*))
                    0.70d0 (* 0.85d0 light))
        (when hurt
          (setf r 1.0d0 g 0.25d0 b 0.25d0))
        (gl:push-matrix)
        (gl:translate (- (mob-x mob) eye-x)
                      (- (mob-y mob) eye-y)
                      (- (mob-z mob) eye-z))
        (gl:rotate (* (mob-yaw mob) (/ 180.0d0 pi)) 0.0d0 1.0d0 0.0d0)
        (let ((spot (when (> (mob-species-pattern sp) 0.45d0)
                      (list ar ag ab))))
          ;; Body and head.
          (render-box 0.0d0 (* 0.55d0 size) 0.0d0
                      (* 0.75d0 size) (* 0.7d0 size) (* 1.15d0 size)
                      r g b spot)
          (render-box 0.0d0 (* 0.85d0 size) (* -0.8d0 size)
                      (* 0.55d0 size) (* 0.55d0 size) (* 0.55d0 size)
                      ar ag ab)
          ;; Eyes.
          (dolist (side '(-1 1))
            (render-box (* side 0.16d0 size) (* 0.92d0 size)
                        (* -1.09d0 size)
                        (* 0.1d0 size) (* 0.1d0 size) (* 0.04d0 size)
                        0.05d0 0.05d0 0.05d0))
          (if (mob-species-flying-p sp)
              ;; Flapping wings.
              (let ((flap (sin (* 10.0d0 (mob-age mob)))))
                (dolist (side '(-1 1))
                  (gl:push-matrix)
                  (gl:translate (* side 0.35d0 size) (* 0.8d0 size) 0.0d0)
                  (gl:rotate (* side flap 35.0d0) 0.0d0 0.0d0 1.0d0)
                  (render-box (* side 0.55d0 size) 0.0d0 0.0d0
                              (* 1.1d0 size) (* 0.06d0 size) (* 0.6d0 size)
                              ar ag ab)
                  (gl:pop-matrix)))
              ;; Four legs, swinging as it walks.
              (let ((swing (* 0.18d0 size
                              (sin (* 6.0d0 (mob-age mob))))))
                (dolist (leg '((-1 -1) (1 -1) (-1 1) (1 1)))
                  (render-box (* (first leg) 0.25d0 size)
                              (* 0.18d0 size)
                              (+ (* (second leg) 0.4d0 size)
                                 (* (second leg) swing))
                              (* 0.18d0 size) (* 0.36d0 size)
                              (* 0.18d0 size)
                              r g b)))))
        (gl:pop-matrix)))))))

(defun render-blob-shadow (x y z radius eye-x eye-y eye-z)
  "Soft dark disc on the ground below a creature, fading with height."
  (let ((ground (loop for gy from (floor y) downto (- (floor y) 16)
                      when (solid-block-p (get-block (floor x) gy (floor z)))
                        return gy)))
    (when ground
      (let* ((height (- y (1+ ground)))
             (alpha (* 0.38d0 (max 0.0d0 (- 1.0d0 (/ height 16.0d0)))))
             (cy (+ ground 1.02d0)))
        (when (plusp alpha)
          (gl:enable :blend)
          (gl:blend-func :src-alpha :one-minus-src-alpha)
          (gl:depth-mask nil)
          (gl:color 0.0d0 0.0d0 0.0d0 alpha)
          (gl:with-primitives :triangle-fan
            (gl:vertex (- x eye-x) (- cy eye-y) (- z eye-z))
            (dotimes (i 13)
              (let ((angle (* i (/ (* 2.0d0 pi) 12))))
                (gl:vertex (- (+ x (* radius (cos angle))) eye-x)
                           (- cy eye-y)
                           (- (+ z (* radius (sin angle))) eye-z)))))
          (gl:depth-mask t)
          (gl:disable :blend))))))

(defun render-mobs (eye-x eye-y eye-z)
  (dolist (mob *mobs*)
    (render-blob-shadow (mob-x mob) (mob-y mob) (mob-z mob)
                        (* 0.55d0 (mob-species-size (mob-species mob)))
                        eye-x eye-y eye-z)
    (render-mob mob eye-x eye-y eye-z)))

(defun sky-color ()
  "Clear colour for the current time: seed palette hue, darkened at
night, warmed toward orange near sunrise and sunset."
  (let* ((daylight (daylight-brightness))
         (sun-height (sin (* 2.0d0 pi *time-of-day*)))
         (dusk (max 0.0d0 (- 1.0d0 (abs (* 2.5d0 sun-height)))))
         (hue (+ 205.0d0 (genome-palette-shift *genome*)
                 (* -170.0d0 dusk daylight))))
    (multiple-value-bind (r g b)
        (hsv->rgb hue
                  (* (+ 0.45d0 (* 0.35d0 dusk))
                     (- 1.0d0 (* 0.6d0 *weather-intensity*)))
                  (* 0.92d0 (+ 0.08d0 (* 0.92d0 daylight))
                     (weather-dim)))
      ;; Dust storms tint the sky toward sand.
      (if (eq *weather* :dust)
          (let ((k (* 0.55d0 *weather-intensity*)))
            (values (+ (* r (- 1.0d0 k)) (* 0.76d0 k))
                    (+ (* g (- 1.0d0 k)) (* 0.62d0 k))
                    (+ (* b (- 1.0d0 k)) (* 0.38d0 k))))
          (values r g b)))))

(defun render-sun-and-moon ()
  "Sun disc by day, moon by night, drawn far away without depth."
  (multiple-value-bind (dx dy dz) (sun-direction)
    (let* ((len (sqrt (+ (* dx dx) (* dy dy) (* dz dz))))
           (dx (/ dx len)) (dy (/ dy len)) (dz (/ dz len))
           ;; Billboard axes perpendicular to the sun direction.
           (rx (- dz)) (rz dx)
           (rlen (max 0.001d0 (sqrt (+ (* rx rx) (* rz rz)))))
           (rx (/ rx rlen)) (rz (/ rz rlen))
           (ux (* (- dy) rz)) (uy (- (* dz rx) (* dx rz)))
           (uz (* dy rx)))
      (flet ((disc (sign radius r g b)
               (let ((cx (* sign dx 320.0d0))
                     (cy (* sign dy 320.0d0))
                     (cz (* sign dz 320.0d0)))
                 (gl:color r g b)
                 (gl:with-primitives :triangle-fan
                   (gl:vertex cx cy cz)
                   (dotimes (i 17)
                     (let ((angle (* i (/ (* 2.0d0 pi) 16))))
                       (gl:vertex
                        (+ cx (* radius (+ (* (cos angle) rx)
                                           (* (sin angle) ux))))
                        (+ cy (* radius (sin angle) uy))
                        (+ cz (* radius (+ (* (cos angle) rz)
                                           (* (sin angle) uz)))))))))))
        (gl:disable :depth-test)
        (gl:disable :cull-face)
        (when (> dy -0.15d0)
          (disc 1.0d0 26.0d0 1.0d0 0.92d0 0.65d0))
        (when (< dy 0.15d0)
          (disc -1.0d0 16.0d0 0.85d0 0.88d0 0.95d0))
        (gl:enable :cull-face)
        (gl:enable :depth-test)))))

(defun ensure-block-texture ()
  (unless *block-texture*
    (multiple-value-bind (data width height) (make-texture-atlas)
      (setf *block-texture* (first (gl:gen-textures 1)))
      (gl:bind-texture :texture-2d *block-texture*)
      (gl:tex-parameter :texture-2d :texture-min-filter :nearest)
      (gl:tex-parameter :texture-2d :texture-mag-filter :nearest)
      (gl:tex-parameter :texture-2d :texture-wrap-s :clamp-to-edge)
      (gl:tex-parameter :texture-2d :texture-wrap-t :clamp-to-edge)
      (gl:tex-image-2d :texture-2d 0 :rgba width height 0
                       :rgba :unsigned-byte data :raw t)))
  *block-texture*)

(defparameter *precip-time* 0.0d0)

(defun render-precipitation (player eye-x eye-y eye-z)
  "Rain streaks, drifting snow, or blowing dust around the player.
Particle positions are hashed, so no state is kept."
  (when (and (not (eq *weather* :clear))
             (> *weather-intensity* 0.03d0))
    (incf *precip-time* 0.016d0)
    (let ((count (floor (* 700 *weather-intensity*)))
          (px (game-player-x player))
          (py (game-player-y player))
          (pz (game-player-z player)))
      (gl:enable :blend)
      (gl:blend-func :src-alpha :one-minus-src-alpha)
      (case *weather*
        (:rain
         (gl:color 0.65d0 0.75d0 0.95d0 0.55d0)
         (gl:with-primitives :lines
           (dotimes (i count)
             (let* ((ox (- (mod (+ (* (hash-unit-4 *world-seed* i 1 0) 36.0d0)
                                   (* *precip-time* 3.0d0))
                                36.0d0) 18.0d0))
                    (oz (- (* (hash-unit-4 *world-seed* i 2 0) 36.0d0)
                           18.0d0))
                    (oy (- 14.0d0
                           (mod (+ (* (hash-unit-4 *world-seed* i 3 0) 28.0d0)
                                   (* *precip-time* 22.0d0))
                                28.0d0)))
                    (x (+ px ox)) (y (+ py oy)) (z (+ pz oz)))
               (gl:vertex (- x eye-x) (- y eye-y) (- z eye-z))
               (gl:vertex (- (+ x 0.06d0) eye-x) (- (- y 0.55d0) eye-y)
                          (- z eye-z))))))
        (:snow
         (gl:color 1.0d0 1.0d0 1.0d0 0.85d0)
         (gl:with-primitives :points
           (dotimes (i count)
             (let* ((ox (- (mod (+ (* (hash-unit-4 *world-seed* i 1 0) 36.0d0)
                                   (* *precip-time* 1.2d0)
                                   (* 1.5d0 (sin (+ *precip-time* i))))
                                36.0d0) 18.0d0))
                    (oz (- (* (hash-unit-4 *world-seed* i 2 0) 36.0d0)
                           18.0d0))
                    (oy (- 14.0d0
                           (mod (+ (* (hash-unit-4 *world-seed* i 3 0) 28.0d0)
                                   (* *precip-time* 2.2d0))
                                28.0d0))))
               (gl:vertex (- (+ px ox) eye-x) (- (+ py oy) eye-y)
                          (- (+ pz oz) eye-z))))))
        (:dust
         (gl:color 0.80d0 0.66d0 0.42d0 0.5d0)
         (gl:with-primitives :lines
           (dotimes (i count)
             (let* ((ox (- (mod (+ (* (hash-unit-4 *world-seed* i 1 0) 40.0d0)
                                   (* *precip-time* 16.0d0))
                                40.0d0) 20.0d0))
                    (oz (- (* (hash-unit-4 *world-seed* i 2 0) 36.0d0)
                           18.0d0))
                    (oy (- (* (hash-unit-4 *world-seed* i 3 0) 16.0d0)
                           4.0d0))
                    (x (+ px ox)) (y (+ py oy)) (z (+ pz oz)))
               (gl:vertex (- x eye-x) (- y eye-y) (- z eye-z))
               (gl:vertex (- (+ x 0.8d0) eye-x) (- y eye-y)
                          (- z eye-z)))))))
      (gl:disable :blend))))

(defun render-scene (player)
  (multiple-value-bind (r g b) (sky-color)
    (gl:clear-color r g b 1.0d0))
  (gl:clear :color-buffer-bit :depth-buffer-bit)
  (cleanup-display-lists)
  (setup-camera player)
  (render-sun-and-moon)
  (multiple-value-bind (eye-x eye-y eye-z) (player-eye-position player)
    (gl:enable :texture-2d)
    (gl:enable :blend)
    (gl:blend-func :src-alpha :one-minus-src-alpha)
    (gl:bind-texture :texture-2d (ensure-block-texture))
    (maphash (lambda (key chunk)
               (declare (ignore key))
               (render-chunk chunk eye-x eye-y eye-z))
             *world*)
    (gl:disable :blend)
    (gl:disable :texture-2d)
    (render-blob-shadow (game-player-x player) (game-player-y player)
                        (game-player-z player) 0.45d0
                        eye-x eye-y eye-z)
    (render-mobs eye-x eye-y eye-z)
    (render-precipitation player eye-x eye-y eye-z)
    (gl:with-primitives :lines
      (draw-block-outline player eye-x eye-y eye-z)))
  (render-hud player))

;;;; HUD: crosshair, hearts, hotbar, and the inventory screen (E).
;;;; Drawn in a 2D orthographic pass over the 3D scene.  Slot geometry
;;;; lives here so main.lisp can hit-test clicks with the same numbers.

(defparameter *slot-size* 52)
(defparameter *slot-gap* 4)

(defun hotbar-origin ()
  "Top-left pixel of the hotbar."
  (values (floor (- *window-width*
                    (* +hotbar-size+ (+ *slot-size* *slot-gap*)))
                 2)
          (- *window-height* *slot-size* 14)))

(defun inventory-origin ()
  "Top-left pixel of the inventory grid (backpack rows, then hotbar)."
  (values (floor (- *window-width*
                    (* +hotbar-size+ (+ *slot-size* *slot-gap*)))
                 2)
          (floor (- *window-height*
                    (+ (* 4 (+ *slot-size* *slot-gap*)) 18))
                 2)))

(defun slot-position (index)
  "Top-left pixel of inventory slot INDEX in the inventory screen."
  (multiple-value-bind (ox oy) (inventory-origin)
    (let ((step (+ *slot-size* *slot-gap*)))
      (if (< index +hotbar-size+)
          (values (+ ox (* index step))
                  (+ oy (* 3 step) 18))
          (let ((backpack (- index +hotbar-size+)))
            (values (+ ox (* (mod backpack 9) step))
                    (+ oy (* (floor backpack 9) step))))))))

(defun slot-at-point (mx my)
  "Inventory slot index under pixel MX, MY, or NIL."
  (dotimes (i +inventory-size+)
    (multiple-value-bind (x y) (slot-position i)
      (when (and (<= x mx (+ x *slot-size*))
                 (<= y my (+ y *slot-size*)))
        (return i)))))

(defun draw-quad (x y w h r g b &optional (a 1.0d0))
  (gl:color r g b a)
  (gl:with-primitives :quads
    (gl:vertex x y 0) (gl:vertex (+ x w) y 0)
    (gl:vertex (+ x w) (+ y h) 0) (gl:vertex x (+ y h) 0)))

(defparameter *digit-font*
  #("111101101101111" "010110010010111" "111001111100111"
    "111001111001111" "101101111001001" "111100111001111"
    "111100111101111" "111001010010010" "111101111101111"
    "111101111001111")
  "3x5 pixel digits, row-major.")

(defun draw-number (n x y scale)
  "Draw integer N with its top-right corner at X, Y."
  (let* ((text (format nil "~D" n))
         (digit-w (* 4 scale))
         (start-x (- x (* (length text) digit-w))))
    (loop for ch across text
          for i from 0
          for glyph = (aref *digit-font* (digit-char-p ch))
          do (dotimes (row 5)
               (dotimes (col 3)
                 (when (char= (char glyph (+ (* row 3) col)) #\1)
                   (draw-quad (+ start-x (* i digit-w) (* col scale) 1)
                              (+ y (* row scale) 1)
                              scale scale 1.0d0 1.0d0 1.0d0)))))))

(defun draw-item-icon (item cx cy size)
  "Mini isometric cube in the block's seed-palette colour."
  (multiple-value-bind (r g b)
      (case item
        (#.+stick+ (values 0.55d0 0.38d0 0.20d0))
        ((#.+wooden-pickaxe+ #.+wooden-sword+)
         (values 0.72d0 0.52d0 0.28d0))
        ((#.+stone-pickaxe+ #.+stone-sword+)
         (values 0.62d0 0.64d0 0.68d0))
        (otherwise (get-block-color item)))
    (let ((w (* size 0.5d0)) (h (* size 0.28d0)) (d (* size 0.5d0)))
      ;; Top face.
      (gl:color r g b)
      (gl:with-primitives :quads
        (gl:vertex cx (- cy d) 0)
        (gl:vertex (+ cx w) (- cy d (- h)) 0)
        (gl:vertex cx (+ (- cy d) (* 2 h)) 0)
        (gl:vertex (- cx w) (- cy d (- h)) 0))
      ;; Left face.
      (gl:color (* r 0.72d0) (* g 0.72d0) (* b 0.72d0))
      (gl:with-primitives :quads
        (gl:vertex (- cx w) (- cy d (- h)) 0)
        (gl:vertex cx (+ (- cy d) (* 2 h)) 0)
        (gl:vertex cx (+ cy h) 0)
        (gl:vertex (- cx w) (+ cy h (- h)) 0))
      ;; Right face.
      (gl:color (* r 0.86d0) (* g 0.86d0) (* b 0.86d0))
      (gl:with-primitives :quads
        (gl:vertex cx (+ (- cy d) (* 2 h)) 0)
        (gl:vertex (+ cx w) (- cy d (- h)) 0)
        (gl:vertex (+ cx w) (+ cy h (- h)) 0)
        (gl:vertex cx (+ cy h) 0)))))

(defun draw-slot (player index x y)
  (let ((stack (inventory-slot (game-player-inventory player) index))
        (selected (and (< index +hotbar-size+)
                       (= index (game-player-selected-slot player)))))
    (draw-quad x y *slot-size* *slot-size* 0.08d0 0.08d0 0.10d0 0.72d0)
    (when selected
      (let ((s *slot-size*))
        (draw-quad (- x 2) (- y 2) (+ s 4) 3 1.0d0 1.0d0 1.0d0)
        (draw-quad (- x 2) (+ y s -1) (+ s 4) 3 1.0d0 1.0d0 1.0d0)
        (draw-quad (- x 2) (- y 2) 3 (+ s 4) 1.0d0 1.0d0 1.0d0)
        (draw-quad (+ x s -1) (- y 2) 3 (+ s 4) 1.0d0 1.0d0 1.0d0)))
    (unless (slot-empty-p stack)
      (draw-item-icon (item-stack-item stack)
                      (+ x (floor *slot-size* 2))
                      (+ y (floor *slot-size* 2))
                      34)
      (when (> (item-stack-count stack) 1)
        (draw-number (item-stack-count stack)
                     (+ x *slot-size* -3)
                     (+ y *slot-size* -17)
                     3)))))

(defparameter *heart-shape*
  #("0110110" "1111111" "1111111" "0111110" "0011100" "0001000"))

(defun draw-hearts (player)
  (multiple-value-bind (ox oy) (hotbar-origin)
    (let ((health (game-player-health player)))
      (dotimes (i 10)
        (let* ((x (+ ox (* i 24))) (y (- oy 24))
              (filled (>= health (* (1+ i) 2)))
              (half (and (not filled) (>= health (1+ (* i 2))))))
          (dotimes (row 6)
            (dotimes (col 7)
              (when (char= (char (aref *heart-shape* row) col) #\1)
                (if (or filled (and half (< col 4)))
                    (draw-quad (+ x (* col 3)) (+ y (* row 3)) 3 3
                               0.85d0 0.12d0 0.18d0)
                    (draw-quad (+ x (* col 3)) (+ y (* row 3)) 3 3
                               0.25d0 0.08d0 0.10d0 0.8d0))))))))))

(defparameter *recipe-row-height* 40)

(defun recipe-list-origin ()
  "Top-left pixel of the crafting list beside the inventory grid."
  (multiple-value-bind (ox oy) (inventory-origin)
    (values (+ ox (* 9 (+ *slot-size* *slot-gap*)) 28) oy)))

(defun recipe-at-point (mx my)
  "Recipe under pixel MX, MY in the inventory screen, or NIL."
  (multiple-value-bind (ox oy) (recipe-list-origin)
    (loop for recipe in (all-recipes)
          for i from 0
          for y = (+ oy (* i *recipe-row-height*))
          when (and (<= ox mx (+ ox 230))
                    (<= y my (+ y *recipe-row-height* -4)))
            do (return recipe))))

(defun draw-recipes (player)
  (multiple-value-bind (ox oy) (recipe-list-origin)
    (loop for recipe in (all-recipes)
          for i from 0
          for y = (+ oy (* i *recipe-row-height*))
          for craftable = (can-craft-p player recipe)
          do (draw-quad ox y 230 (- *recipe-row-height* 4)
                        0.10d0 0.10d0 0.13d0 (if craftable 0.9d0 0.45d0))
             ;; Ingredient icons, arrow, result icon.
             (loop for (item . count) in (recipe-ingredients recipe)
                   for j from 0
                   do (draw-item-icon item (+ ox 22 (* j 44)) (+ y 18) 26)
                      (when (> count 1)
                        (draw-number count (+ ox 38 (* j 44)) (+ y 24) 2)))
             (draw-quad (+ ox 118) (+ y 16) 22 4
                        1.0d0 1.0d0 1.0d0 (if craftable 0.9d0 0.35d0))
             (draw-item-icon (recipe-result recipe) (+ ox 168) (+ y 18) 30)
             (when (> (recipe-result-count recipe) 1)
               (draw-number (recipe-result-count recipe)
                            (+ ox 188) (+ y 26) 2)))))

(defun render-hud (player)
  (gl:matrix-mode :projection)
  (gl:push-matrix)
  (gl:load-identity)
  (gl:ortho 0 *window-width* *window-height* 0 -1 1)
  (gl:matrix-mode :modelview)
  (gl:push-matrix)
  (gl:load-identity)
  (gl:disable :depth-test)
  (gl:disable :cull-face)
  (gl:enable :blend)
  (gl:blend-func :src-alpha :one-minus-src-alpha)
  ;; Crosshair.
  (unless *inventory-open*
    (let ((cx (floor *window-width* 2)) (cy (floor *window-height* 2)))
      (draw-quad (- cx 9) (1- cy) 18 2 1.0d0 1.0d0 1.0d0 0.8d0)
      (draw-quad (1- cx) (- cy 9) 2 18 1.0d0 1.0d0 1.0d0 0.8d0)))
  (draw-hearts player)
  (if *inventory-open*
      (progn
        (draw-quad 0 0 *window-width* *window-height*
                   0.0d0 0.0d0 0.0d0 0.45d0)
        (multiple-value-bind (ox oy) (inventory-origin)
          (draw-quad (- ox 14) (- oy 14)
                     (+ (* 9 (+ *slot-size* *slot-gap*)) 24 258)
                     (+ (* 4 (+ *slot-size* *slot-gap*)) 18 24)
                     0.16d0 0.16d0 0.19d0 0.92d0))
        (draw-recipes player)
        (dotimes (i +inventory-size+)
          (multiple-value-bind (x y) (slot-position i)
            (draw-slot player i x y)))
        (when (and *cursor-stack* (not (slot-empty-p *cursor-stack*)))
          (draw-item-icon (item-stack-item *cursor-stack*)
                          *mouse-x* *mouse-y* 34)
          (when (> (item-stack-count *cursor-stack*) 1)
            (draw-number (item-stack-count *cursor-stack*)
                         (+ *mouse-x* 22) (+ *mouse-y* 8) 3))))
      (multiple-value-bind (ox oy) (hotbar-origin)
        (dotimes (i +hotbar-size+)
          (draw-slot player i
                     (+ ox (* i (+ *slot-size* *slot-gap*))) oy))))
  (gl:disable :blend)
  (gl:enable :cull-face)
  (gl:enable :depth-test)
  (gl:pop-matrix)
  (gl:matrix-mode :projection)
  (gl:pop-matrix)
  (gl:matrix-mode :modelview))
