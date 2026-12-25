(in-package :minecraft-3d)

;;;; Block interaction (raycasting, breaking, placing) and player physics.
;;;; Physics reads its laws (gravity, jump velocity, move speed) from the
;;;; world genome, so each seed literally plays by different rules.

(defun break-block (x y z)
  (set-block x y z +air+))

(defun place-block (x y z block-id)
  "Place BLOCK-ID at X Y Z if the cell is empty or fluid."
  (when (member (get-block x y z) (list +air+ +water+ +lava+ +plant+))
    (set-block x y z block-id)))

(defun raycast-from-player (player max-distance)
  "Voxel DDA raycast from the player's eye along the look direction.
Returns (values x y z normal-x normal-y normal-z distance) for the first
solid block hit, or NIL."
  (multiple-value-bind (ox oy oz) (player-eye-position player)
    (multiple-value-bind (dx dy dz) (player-forward player)
      (let* ((x (floor ox)) (y (floor oy)) (z (floor oz))
             (step-x (if (plusp dx) 1 -1))
             (step-y (if (plusp dy) 1 -1))
             (step-z (if (plusp dz) 1 -1))
             (inf 1.0d30)
             (t-delta-x (if (zerop dx) inf (abs (/ 1.0d0 dx))))
             (t-delta-y (if (zerop dy) inf (abs (/ 1.0d0 dy))))
             (t-delta-z (if (zerop dz) inf (abs (/ 1.0d0 dz))))
             (t-max-x (cond ((zerop dx) inf)
                            ((plusp dx) (* (- (1+ x) ox) t-delta-x))
                            (t (* (- ox x) t-delta-x))))
             (t-max-y (cond ((zerop dy) inf)
                            ((plusp dy) (* (- (1+ y) oy) t-delta-y))
                            (t (* (- oy y) t-delta-y))))
             (t-max-z (cond ((zerop dz) inf)
                            ((plusp dz) (* (- (1+ z) oz) t-delta-z))
                            (t (* (- oz z) t-delta-z))))
             (nx 0) (ny 0) (nz 0) (dist 0.0d0))
        (loop
          (when (and (solid-block-p (get-block x y z)) (plusp dist))
            (return (values x y z nx ny nz dist)))
          (cond
            ((and (<= t-max-x t-max-y) (<= t-max-x t-max-z))
             (setf dist t-max-x
                   t-max-x (+ t-max-x t-delta-x)
                   x (+ x step-x)
                   nx (- step-x) ny 0 nz 0))
            ((<= t-max-y t-max-z)
             (setf dist t-max-y
                   t-max-y (+ t-max-y t-delta-y)
                   y (+ y step-y)
                   nx 0 ny (- step-y) nz 0))
            (t
             (setf dist t-max-z
                   t-max-z (+ t-max-z t-delta-z)
                   z (+ z step-z)
                   nx 0 ny 0 nz (- step-z))))
          (when (> dist max-distance)
            (return nil)))))))

;;;; Player physics: an AABB 0.6 wide and 1.8 tall, moved axis by axis so
;;;; it slides along walls.  Position is the feet.

(defconstant +player-half-width+ 0.3d0)
(defconstant +player-height+ 1.8d0)

(defun collides-at-p (x y z half-width height)
  "True if an AABB with feet at (X Y Z) overlaps any solid block."
  (let ((min-x (floor (- x half-width)))
        (max-x (floor (+ x half-width -1.0d-6)))
        (min-y (floor y))
        (max-y (floor (+ y height -1.0d-6)))
        (min-z (floor (- z half-width)))
        (max-z (floor (+ z half-width -1.0d-6))))
    (loop for bx from min-x to max-x do
      (loop for by from min-y to max-y do
        (loop for bz from min-z to max-z do
          (when (solid-block-p (get-block bx by bz))
            (return-from collides-at-p t)))))
    nil))

(defun player-collides-p (player)
  (collides-at-p (game-player-x player) (game-player-y player)
                 (game-player-z player)
                 +player-half-width+ +player-height+))

(defun move-player-axis (player axis amount)
  "Move along AXIS (:x :y :z) by AMOUNT; cancel the move on collision.
Returns T if the move was blocked."
  (when (zerop amount) (return-from move-player-axis nil))
  (ecase axis
    (:x (incf (game-player-x player) amount))
    (:y (incf (game-player-y player) amount))
    (:z (incf (game-player-z player) amount)))
  (if (player-collides-p player)
      (progn
        (ecase axis
          (:x (decf (game-player-x player) amount))
          (:y (decf (game-player-y player) amount))
          (:z (decf (game-player-z player) amount)))
        t)
      nil))

(defun update-player-physics (player dt wish-x wish-z jump-p fly-up-p fly-down-p)
  "Advance the player by DT seconds.  WISH-X/WISH-Z are the desired
horizontal direction (not necessarily normalized); the rest are key states.
In flying mode there is no gravity and FLY-UP/DOWN move vertically;
otherwise the genome's gravity and jump velocity apply."
  (let* ((speed (genome-move-speed *genome*))
         (len (sqrt (+ (* wish-x wish-x) (* wish-z wish-z))))
         (vx (if (plusp len) (* speed (/ wish-x len)) 0.0d0))
         (vz (if (plusp len) (* speed (/ wish-z len)) 0.0d0)))
    (setf (game-player-vel-x player) vx
          (game-player-vel-z player) vz)
    (if (game-player-flying player)
        (setf (game-player-vel-y player)
              (* speed 1.6d0
                 (+ (if fly-up-p 1.0d0 0.0d0)
                    (if fly-down-p -1.0d0 0.0d0)))
              (game-player-on-ground player) nil)
        (progn
          (when (and jump-p (game-player-on-ground player))
            (setf (game-player-vel-y player)
                  (genome-jump-velocity *genome*)
                  (game-player-on-ground player) nil))
          (decf (game-player-vel-y player)
                (* (genome-gravity *genome*) dt))
          ;; Terminal velocity keeps falls through deep shafts sane.
          (setf (game-player-vel-y player)
                (max (game-player-vel-y player) -55.0d0))))
    (move-player-axis player :x (* vx dt))
    (move-player-axis player :z (* vz dt))
    (let ((blocked (move-player-axis player :y
                                     (* (game-player-vel-y player) dt))))
      (cond ((and blocked (minusp (game-player-vel-y player)))
             (setf (game-player-on-ground player) t
                   (game-player-vel-y player) 0.0d0))
            (blocked
             (setf (game-player-vel-y player) 0.0d0))
            (t (setf (game-player-on-ground player) nil))))
    player))
