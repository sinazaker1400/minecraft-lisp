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
  (and (not (solid-block-p neighbour-id))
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
                      (multiple-value-bind (r g b)
                          (get-block-color block-id wx wy wz)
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
                            (push (list wx wy wz f r g b vertices)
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
        (destructuring-bind (wx wy wz f r g b vertices) face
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
                  (gl:color (* r brightness) (* g brightness)
                            (* b brightness))))
              (let ((c (nth i corners)))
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
    (hsv->rgb hue (+ 0.45d0 (* 0.35d0 dusk))
              (* 0.92d0 (+ 0.08d0 (* 0.92d0 daylight))))))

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

(defun render-scene (player)
  (multiple-value-bind (r g b) (sky-color)
    (gl:clear-color r g b 1.0d0))
  (gl:clear :color-buffer-bit :depth-buffer-bit)
  (cleanup-display-lists)
  (setup-camera player)
  (render-sun-and-moon)
  (multiple-value-bind (eye-x eye-y eye-z) (player-eye-position player)
    (maphash (lambda (key chunk)
               (declare (ignore key))
               (render-chunk chunk eye-x eye-y eye-z))
             *world*)
    (render-blob-shadow (game-player-x player) (game-player-y player)
                        (game-player-z player) 0.45d0
                        eye-x eye-y eye-z)
    (render-mobs eye-x eye-y eye-z)
    (gl:with-primitives :lines
      (draw-block-outline player eye-x eye-y eye-z))))
