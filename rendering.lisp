(in-package :minecraft-3d)

;;;; Rendering.  Each chunk builds a mesh of only its visible faces
;;;; (a face is visible when the neighbouring block is not solid), with
;;;; per-face colours baked in from the seed palette/pattern.  Meshes are
;;;; rebuilt only when a chunk changes.  Vertices are emitted relative to
;;;; the player's eye, so float precision never degrades with altitude.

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

(defun build-chunk-mesh (chunk)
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
                        (let ((shade (second face)))
                          (push (list wx wy wz f
                                      (* r shade) (* g shade) (* b shade))
                                mesh))))))))))))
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
instead of tens of thousands of immediate-mode vertices."
  (when (chunk-display-list chunk)
    (gl:delete-lists (chunk-display-list chunk) 1))
  (let ((id (gl:gen-lists 1))
        (base-x (* (chunk-x chunk) +chunk-size+))
        (base-y (* (chunk-y chunk) +chunk-size+))
        (base-z (* (chunk-z chunk) +chunk-size+)))
    (gl:new-list id :compile)
    (gl:with-primitives :triangles
      (dolist (face (chunk-mesh chunk))
        (destructuring-bind (wx wy wz f r g b) face
          (gl:color r g b)
          (let ((corners (third (aref *faces* f))))
            (dolist (i '(0 1 2 0 2 3))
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
    (multiple-value-bind (r g b)
        (hsv->rgb (+ (mob-species-hue sp) (genome-palette-shift *genome*))
                  0.55d0 0.75d0)
      (multiple-value-bind (ar ag ab)
          (hsv->rgb (+ (mob-species-accent-hue sp)
                       (genome-palette-shift *genome*))
                    0.70d0 0.85d0)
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
        (gl:pop-matrix)))))

(defun render-mobs (eye-x eye-y eye-z)
  (dolist (mob *mobs*)
    (render-mob mob eye-x eye-y eye-z)))

(defun render-scene (player)
  (multiple-value-bind (r g b)
      (hsv->rgb (+ 205.0d0 (genome-palette-shift *genome*)) 0.45d0 0.92d0)
    (gl:clear-color r g b 1.0d0))
  (gl:clear :color-buffer-bit :depth-buffer-bit)
  (cleanup-display-lists)
  (setup-camera player)
  (multiple-value-bind (eye-x eye-y eye-z) (player-eye-position player)
    (maphash (lambda (key chunk)
               (declare (ignore key))
               (render-chunk chunk eye-x eye-y eye-z))
             *world*)
    (render-mobs eye-x eye-y eye-z)
    (gl:with-primitives :lines
      (draw-block-outline player eye-x eye-y eye-z))))
