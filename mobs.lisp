(in-package :minecraft-3d)

;;;; Mobs.  Each world seed invents its own species: name, colours, size,
;;;; speed, aggression, flocking and whether it flies are all derived from
;;;; the mob sub-seed (scaled by the genome's mob parameters), so the same
;;;; seed always has the same fauna and a different seed has different
;;;; creatures behaving by different rules.
;;;;
;;;; Behaviour is a small utility blend per mob: wander, flock with its
;;;; own species, flee the player if timid, chase and bite if aggressive.

(defstruct mob-species
  (id 0 :type integer)
  (name "mob" :type string)
  (hue 120.0d0 :type double-float)
  (accent-hue 40.0d0 :type double-float)
  (size 1.0d0 :type double-float)          ; body scale
  (speed 2.5d0 :type double-float)         ; blocks/second
  (aggression 0.5d0 :type double-float)    ; 0 timid .. 1 hostile
  (flocking 0.5d0 :type double-float)      ; 0 loner .. 1 herd animal
  (flying-p nil)
  (health 10.0d0 :type double-float)
  (damage 1.0d0 :type double-float)
  (pattern 0.5d0 :type double-float))      ; spot/stripe intensity

(defparameter *species-syllables*
  #("ka" "zu" "mi" "ra" "to" "vex" "lu" "na" "or" "shi" "ba" "qu"
    "te" "mo" "xi" "ra" "ul" "e" "on" "ara" "ix" "um"))

(defun species-name-from-seed (seed id)
  (let ((parts (loop for i from 0 below (+ 2 (floor (* 2 (hash-unit-3 seed id 99))))
                     collect (aref *species-syllables*
                                   (floor (* (length *species-syllables*)
                                             (hash-unit-3 seed id i)))))))
    (string-capitalize (apply #'concatenate 'string parts))))

(defun make-species-from-seed (seed id)
  (let* ((s (sub-seed (parse-seed seed) +domain-mob+))
         (u (lambda (slot) (hash-unit-3 s id slot)))
         (genome (make-genome-from-seed seed))
         ;; Species 0 is always a ground grazer, 1 a hunter, 2 a flyer;
         ;; the seed decides how extreme each of them is.
         (role (mod id 3)))
    (make-mob-species
     :id id
     :name (species-name-from-seed s id)
     :hue (* 360.0d0 (funcall u 0))
     :accent-hue (* 360.0d0 (funcall u 1))
     :size (+ 0.6d0 (* 0.9d0 (funcall u 2)))
     :speed (* (genome-move-speed genome) (genome-mob-speed genome)
               (case role
                 (0 (+ 0.35d0 (* 0.3d0 (funcall u 3))))   ; grazer: slow
                 (1 (+ 0.62d0 (* 0.33d0 (funcall u 3))))  ; hunter: fast
                 (t (+ 0.8d0 (* 0.5d0 (funcall u 3))))))  ; flyer: fastest
     :aggression (min 1.0d0
                      (* (genome-mob-aggression genome)
                         (case role
                           (0 (* 0.5d0 (funcall u 4)))
                           (1 (+ 0.8d0 (* 0.9d0 (funcall u 4))))
                           (t (* 0.8d0 (funcall u 4))))))
     :flocking (min 1.0d0
                    (* (genome-mob-flocking genome)
                       (case role
                         (0 (+ 0.6d0 (* 0.8d0 (funcall u 5))))
                         (1 (* 0.5d0 (funcall u 5)))
                         (t (+ 0.4d0 (* 0.8d0 (funcall u 5)))))))
     :flying-p (= role 2)
     :health (+ 8.0d0 (* 14.0d0 (funcall u 6)))
     :damage (+ 0.5d0 (* 2.5d0 (funcall u 7)
                         (if (= role 1) 1.6d0 0.6d0)))
     :pattern (funcall u 8))))

(defun world-species (&optional (seed *world-seed*))
  "The three species of a world, as a list.  Pure function of the seed."
  (loop for id from 0 below 3 collect (make-species-from-seed seed id)))

(defun print-species (&optional (seed *world-seed*)
                        (stream *standard-output*))
  (dolist (sp (world-species seed))
    (format stream "~&  ~A: ~:[ground~;flying~], size ~,2F, speed ~,1F, ~
                    aggression ~,2F, flocking ~,2F, health ~,0F~%"
            (mob-species-name sp) (mob-species-flying-p sp)
            (mob-species-size sp) (mob-species-speed sp)
            (mob-species-aggression sp) (mob-species-flocking sp)
            (mob-species-health sp))))

;;;; Mob entities.

(defstruct mob
  (id 0 :type integer)
  (species nil)
  (x 0.0d0 :type double-float)
  (y 0.0d0 :type double-float)
  (z 0.0d0 :type double-float)
  (vel-y 0.0d0 :type double-float)
  (yaw 0.0d0 :type double-float)
  (health 10.0d0 :type double-float)
  (on-ground nil)
  (wander-heading 0.0d0 :type double-float)
  (wander-timer 0.0d0 :type double-float)
  (attack-cooldown 0.0d0 :type double-float)
  (hurt-timer 0.0d0 :type double-float)
  (age 0.0d0 :type double-float))

(defparameter *mobs* '())
(defparameter *mob-counter* 0)
(defparameter *mob-target-count* 24)

(defun clear-mobs ()
  (setf *mobs* '()
        *mob-counter* 0))

(defun mob-half-width (mob)
  (* 0.35d0 (mob-species-size (mob-species mob))))

(defun mob-height (mob)
  (* 0.9d0 (mob-species-size (mob-species mob))))

(defun spawn-mob (species x y z)
  (let ((mob (make-mob :id (incf *mob-counter*)
                       :species species
                       :x (float x 1.0d0) :y (float y 1.0d0)
                       :z (float z 1.0d0)
                       :health (mob-species-health species)
                       :wander-heading (* 2.0d0 pi
                                          (hash-unit-3 *world-seed*
                                                       *mob-counter* 1)))))
    (push mob *mobs*)
    mob))

(defun ensure-mobs-around (player &optional (target *mob-target-count*))
  "Top up the mob population near the player, spawning on the surface
(flyers above it).  Spawn choices are hashed from the world seed and a
counter, so a session is reproducible."
  (let ((species (world-species))
        (attempts 0))
    (loop while (and (< (length *mobs*) target) (< attempts (* target 4)))
          do (incf attempts)
             (let* ((n (+ *mob-counter* attempts))
                    (angle (* 2.0d0 pi (hash-unit-3 *world-seed* n 10)))
                    (dist (+ 12.0d0 (* 28.0d0 (hash-unit-3 *world-seed* n 11))))
                    (x (+ (game-player-x player) (* dist (cos angle))))
                    (z (+ (game-player-z player) (* dist (sin angle))))
                    (sp (nth (floor (* 3 (hash-unit-3 *world-seed* n 12)))
                             species))
                    (ground (terrain-height (floor x) (floor z)))
                    (y (if (mob-species-flying-p sp)
                           (+ ground 8.0d0
                              (* 10.0d0 (hash-unit-3 *world-seed* n 13)))
                           (+ ground 1.0d0))))
               (when (and (> ground (genome-sea-level *genome*))
                          (not (collides-at-p x y z
                                              (* 0.35d0 (mob-species-size sp))
                                              (* 0.9d0 (mob-species-size sp)))))
                 (spawn-mob sp x y z)))))
  *mobs*)

;;;; Behaviour.

(defun mob-wish-direction (mob player)
  "Desired horizontal direction for MOB as (values dx dz mode), where
mode is :chase, :flee, :flock or :wander.  Pure given the mob list."
  (let* ((sp (mob-species mob))
         (dx (- (game-player-x player) (mob-x mob)))
         (dz (- (game-player-z player) (mob-z mob)))
         (dist (sqrt (+ (* dx dx) (* dz dz))))
         (aggression (mob-species-aggression sp)))
    (cond
      ;; Hostile and player in sight: chase.
      ((and (> aggression 0.55d0) (< dist (+ 10.0d0 (* 14.0d0 aggression))))
       (values (/ dx (max dist 0.001d0)) (/ dz (max dist 0.001d0)) :chase))
      ;; Timid and player close: flee.
      ((and (< aggression 0.35d0) (< dist 7.0d0) (plusp dist))
       (values (- (/ dx dist)) (- (/ dz dist)) :flee))
      ;; Herd animal with neighbours: cohesion + separation.
      ((> (mob-species-flocking sp) 0.35d0)
       (let ((cx 0.0d0) (cz 0.0d0) (sx 0.0d0) (sz 0.0d0) (count 0))
         (dolist (other *mobs*)
           (when (and (not (eq other mob))
                      (= (mob-species-id (mob-species other))
                         (mob-species-id sp)))
             (let* ((ox (- (mob-x other) (mob-x mob)))
                    (oz (- (mob-z other) (mob-z mob)))
                    (od (sqrt (+ (* ox ox) (* oz oz)))))
               (when (< od 10.0d0)
                 (incf count)
                 (incf cx ox) (incf cz oz)
                 (when (and (< od 2.0d0) (plusp od))
                   (decf sx (/ ox od)) (decf sz (/ oz od)))))))
         (if (plusp count)
             (let* ((wx (+ (* 0.6d0 (/ cx count)) sx
                           (* 0.8d0 (cos (mob-wander-heading mob)))))
                    (wz (+ (* 0.6d0 (/ cz count)) sz
                           (* 0.8d0 (sin (mob-wander-heading mob)))))
                    (len (sqrt (+ (* wx wx) (* wz wz)))))
               (if (plusp len)
                   (values (/ wx len) (/ wz len) :flock)
                   (values (cos (mob-wander-heading mob))
                           (sin (mob-wander-heading mob)) :wander)))
             (values (cos (mob-wander-heading mob))
                     (sin (mob-wander-heading mob)) :wander))))
      (t
       (values (cos (mob-wander-heading mob))
               (sin (mob-wander-heading mob)) :wander)))))

(defun move-mob-axis (mob axis amount)
  (when (zerop amount) (return-from move-mob-axis nil))
  (ecase axis
    (:x (incf (mob-x mob) amount))
    (:y (incf (mob-y mob) amount))
    (:z (incf (mob-z mob) amount)))
  (if (collides-at-p (mob-x mob) (mob-y mob) (mob-z mob)
                     (mob-half-width mob) (mob-height mob))
      (progn
        (ecase axis
          (:x (decf (mob-x mob) amount))
          (:y (decf (mob-y mob) amount))
          (:z (decf (mob-z mob) amount)))
        t)
      nil))

(defun update-mob (mob dt player)
  (let ((sp (mob-species mob)))
    (incf (mob-age mob) dt)
    (setf (mob-attack-cooldown mob) (max 0.0d0 (- (mob-attack-cooldown mob) dt))
          (mob-hurt-timer mob) (max 0.0d0 (- (mob-hurt-timer mob) dt)))
    ;; Occasionally pick a new wander heading.
    (decf (mob-wander-timer mob) dt)
    (when (<= (mob-wander-timer mob) 0.0d0)
      (setf (mob-wander-timer mob)
            (+ 2.0d0 (* 4.0d0 (hash-unit-3 *world-seed* (mob-id mob)
                                           (floor (mob-age mob)))))
            (mob-wander-heading mob)
            (* 2.0d0 pi (hash-unit-3 *world-seed* (mob-id mob)
                                     (+ 1000 (floor (mob-age mob)))))))
    (multiple-value-bind (wish-x wish-z mode) (mob-wish-direction mob player)
      ;; Ground mobs don't wander off cliffs (chasers/fleers still may).
      (when (and (not (mob-species-flying-p sp))
                 (mob-on-ground mob)
                 (member mode '(:wander :flock)))
        (let ((ahead-x (floor (+ (mob-x mob) wish-x)))
              (ahead-z (floor (+ (mob-z mob) wish-z)))
              (feet (floor (mob-y mob))))
          (unless (loop for y from feet downto (- feet 3)
                        thereis (solid-block-p (get-block ahead-x y ahead-z)))
            (setf wish-x (- wish-x)
                  wish-z (- wish-z)
                  (mob-wander-heading mob)
                  (+ (mob-wander-heading mob) pi)))))
      (let* ((speed (* (mob-species-speed sp)
                       (case mode
                         (:chase 1.1d0)
                         (:flee 1.3d0)
                         (:wander 0.45d0)
                         (t 0.7d0))))
             (vx (* wish-x speed))
             (vz (* wish-z speed)))
        ;; Separation: don't stack inside another mob.
        (dolist (other *mobs*)
          (unless (eq other mob)
            (let* ((ox (- (mob-x mob) (mob-x other)))
                   (oz (- (mob-z mob) (mob-z other)))
                   (od (sqrt (+ (* ox ox) (* oz oz)))))
              (when (and (< od 1.4d0) (plusp od))
                (incf vx (* 1.5d0 (/ ox od)))
                (incf vz (* 1.5d0 (/ oz od)))))))
        (let ((blocked-x (move-mob-axis mob :x (* vx dt)))
              (blocked-z (move-mob-axis mob :z (* vz dt))))
        (when (or (/= vx 0.0d0) (/= vz 0.0d0))
          (setf (mob-yaw mob) (atan (- wish-x) (- wish-z))))
        (cond
          ((mob-species-flying-p sp)
           ;; Hover and bob; climb when blocked.
           (let ((target-y (+ (terrain-height (floor (mob-x mob))
                                              (floor (mob-z mob)))
                              9.0d0
                              (* 2.0d0 (sin (+ (mob-age mob)
                                               (mob-id mob)))))))
             (setf (mob-vel-y mob)
                   (max -3.0d0 (min 3.0d0 (* 0.8d0 (- target-y (mob-y mob))))))
             (when (or blocked-x blocked-z)
               (setf (mob-vel-y mob) 3.0d0))
             (move-mob-axis mob :y (* (mob-vel-y mob) dt))))
          (t
           ;; Hop over one-block obstacles.
           (when (and (or blocked-x blocked-z) (mob-on-ground mob))
             (setf (mob-vel-y mob) (* 0.85d0 (genome-jump-velocity *genome*))
                   (mob-on-ground mob) nil))
           (decf (mob-vel-y mob) (* (genome-gravity *genome*) dt))
           (setf (mob-vel-y mob) (max (mob-vel-y mob) -55.0d0))
           (let ((blocked (move-mob-axis mob :y (* (mob-vel-y mob) dt))))
             (cond ((and blocked (minusp (mob-vel-y mob)))
                    (setf (mob-on-ground mob) t
                          (mob-vel-y mob) 0.0d0))
                   (blocked (setf (mob-vel-y mob) 0.0d0))
                   (t (setf (mob-on-ground mob) nil))))))
        ;; Bite the player when close and hostile.
        (when (and (eq mode :chase)
                   (<= (mob-attack-cooldown mob) 0.0d0)
                   (< (abs (- (mob-y mob) (game-player-y player))) 2.0d0))
          (let* ((dx (- (game-player-x player) (mob-x mob)))
                 (dz (- (game-player-z player) (mob-z mob)))
                 (dist (sqrt (+ (* dx dx) (* dz dz)))))
            (when (< dist (+ 1.1d0 (mob-half-width mob)))
              (setf (mob-attack-cooldown mob) 1.0d0)
              (decf (game-player-health player) (mob-species-damage sp))
              (when (plusp dist)
                (incf (game-player-x player) (* 0.6d0 (/ dx dist)))
                (incf (game-player-z player) (* 0.6d0 (/ dz dist))))
              (format t "~&A ~A bites you for ~,1F! Health ~,1F~%"
                      (mob-species-name sp) (mob-species-damage sp)
                      (game-player-health player))))))))
    mob))

(defun update-mobs (dt player)
  "Advance every mob; drop the ones that wandered too far away."
  (setf *mobs*
        (remove-if (lambda (mob)
                     (> (max (abs (- (mob-x mob) (game-player-x player)))
                             (abs (- (mob-y mob) (game-player-y player)))
                             (abs (- (mob-z mob) (game-player-z player))))
                        96.0d0))
                   *mobs*))
  (dolist (mob *mobs*)
    (update-mob mob dt player))
  *mobs*)

;;;; Combat.

(defun pick-mob (player max-distance)
  "Nearest mob roughly under the crosshair within MAX-DISTANCE, or NIL.
Returns (values mob distance)."
  (multiple-value-bind (ox oy oz) (player-eye-position player)
    (multiple-value-bind (dx dy dz) (player-forward player)
      (let ((best nil) (best-t nil))
        (dolist (mob *mobs*)
          (let* ((cx (- (mob-x mob) ox))
                 (cy (- (+ (mob-y mob) (* 0.5d0 (mob-height mob))) oy))
                 (cz (- (mob-z mob) oz))
                 (t-dist (+ (* cx dx) (* cy dy) (* cz dz))))
            (when (and (> t-dist 0.0d0) (< t-dist max-distance))
              (let* ((px (- cx (* t-dist dx)))
                     (py (- cy (* t-dist dy)))
                     (pz (- cz (* t-dist dz)))
                     (perp (sqrt (+ (* px px) (* py py) (* pz pz)))))
                (when (and (< perp (+ 0.35d0 (mob-half-width mob)))
                           (or (null best-t) (< t-dist best-t)))
                  (setf best mob best-t t-dist))))))
        (values best best-t)))))

(defun damage-mob (mob amount knock-x knock-z)
  "Hurt MOB, knocking it along (KNOCK-X, KNOCK-Z).  Returns :DEAD if it
died (and removes it), otherwise its remaining health."
  (decf (mob-health mob) amount)
  (setf (mob-hurt-timer mob) 0.25d0)
  (move-mob-axis mob :x (* 0.7d0 knock-x))
  (move-mob-axis mob :z (* 0.7d0 knock-z))
  (unless (mob-species-flying-p (mob-species mob))
    (setf (mob-vel-y mob) (max (mob-vel-y mob) 4.0d0)))
  (if (<= (mob-health mob) 0.0d0)
      (progn
        (setf *mobs* (remove mob *mobs*))
        (format t "~&The ~A dies.~%" (mob-species-name (mob-species mob)))
        :dead)
      (mob-health mob)))
