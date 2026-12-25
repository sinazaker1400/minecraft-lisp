(in-package :minecraft-3d)

;;;; Game entry point and event loop.

(defparameter *game-player* nil)
(defparameter *running* nil)
(defparameter *last-frame-ticks* 0)
(defparameter *last-chunk-key* nil)
(defparameter *mob-spawn-timer* 0.0d0)
(defparameter *save-file* nil)
(defparameter *autosave-timer* 0.0d0)
(defparameter *ambient-timer* 4.0d0)
(defparameter *ambient-counter* 0)
(defparameter *last-health* 20.0d0)


(defun spawn-player ()
  (let ((x 8.5d0) (z 8.5d0))
    (make-game-player
     :x x :z z
     :y (float (+ (terrain-height (floor x) (floor z)) 3) 1.0d0)
     :rot-x -0.15d0 :rot-y 0.0d0
     :flying t)))

(defun player-chunk-key (player)
  (list (world->chunk-coord (game-player-x player))
        (world->chunk-coord (game-player-y player))
        (world->chunk-coord (game-player-z player))))

(defun frame-dt ()
  "Seconds since the last frame, clamped so hiccups don't tunnel physics."
  (let* ((now (sdl2:get-ticks))
         (dt (/ (- now *last-frame-ticks*) 1000.0d0)))
    (setf *last-frame-ticks* now)
    (min (max dt 0.0d0) 0.05d0)))

(defun set-inventory-open (open-p)
  (setf *inventory-open* open-p)
  (set-relative-mouse-mode (not open-p))
  (unless open-p
    ;; Whatever is on the cursor goes back into the backpack.
    (when (and *cursor-stack* (not (slot-empty-p *cursor-stack*)))
      (inventory-add (game-player-inventory *game-player*)
                     (item-stack-item *cursor-stack*)
                     (item-stack-count *cursor-stack*))
      (clear-slot *cursor-stack*))))

(defun on-key-down (scancode)
  (note-key scancode t)
  (case scancode
    (:scancode-escape
     (if *inventory-open*
         (set-inventory-open nil)
         (setf *running* nil)))
    (:scancode-e (set-inventory-open (not *inventory-open*)))
    (:scancode-m
     (setf *sound-enabled* (not *sound-enabled*))
     (format t "~&Sound ~:[off~;on~].~%" *sound-enabled*))
    (:scancode-r
     (when (eat-selected *game-player*)
       (play-sound :eat)
       (format t "~&You eat a plant. Health ~,1F.~%"
               (game-player-health *game-player*))))
    (:scancode-c
     (setf (game-player-creative *game-player*)
           (not (game-player-creative *game-player*)))
     (when (game-player-creative *game-player*)
       (fill-creative-hotbar *game-player*))
     (format t "~&Creative mode ~:[off~;on~].~%"
             (game-player-creative *game-player*)))
    (:scancode-t
     (setf *time-of-day* 0.02d0)
     (maphash (lambda (key chunk)
                (declare (ignore key))
                (setf (chunk-needs-update chunk) t))
              *world*)
     (format t "~&Sunrise.~%"))
    (:scancode-f
     (setf (game-player-flying *game-player*)
           (not (game-player-flying *game-player*))
           (game-player-vel-y *game-player*) 0.0d0)
     (format t "~&Flying ~:[off (gravity ~,2F)~;on~]~%"
             (game-player-flying *game-player*)
             (genome-gravity *genome*)))
    (otherwise
     (let ((index (position scancode
                            '(:scancode-1 :scancode-2 :scancode-3 :scancode-4
                              :scancode-5 :scancode-6 :scancode-7 :scancode-8
                              :scancode-9))))
       (when index
         (setf (game-player-selected-slot *game-player*) index))))))

(defun on-mouse-button (button)
  (when *inventory-open*
    (let ((index (slot-at-point *mouse-x* *mouse-y*))
          (recipe (recipe-at-point *mouse-x* *mouse-y*)))
      (cond (index
             (inventory-click-slot (game-player-inventory *game-player*)
                                   index *cursor-stack* button))
            (recipe
             (when (craft *game-player* recipe)
               (play-sound :craft)
               (format t "~&Crafted ~A.~%" (recipe-name recipe))))))
    (return-from on-mouse-button))
  (multiple-value-bind (x y z nx ny nz block-dist)
      (raycast-from-player *game-player* 8.0d0)
    (case button
      (1 ;; Left: hit a mob if one is in reach, otherwise break the block.
       (multiple-value-bind (mob mob-dist) (pick-mob *game-player* 5.0d0)
         (cond ((and mob (or (null x) (< mob-dist block-dist)))
                (multiple-value-bind (dx dy dz) (player-forward *game-player*)
                  (declare (ignore dy))
                  (play-sound :hit :pitch (species-voice-pitch
                                           (mob-species mob)))
                  (when (eq (damage-mob mob (item-attack-damage (item-stack-item (selected-stack *game-player*))) dx dz) :dead)
                    (play-sound :die :pitch (species-voice-pitch
                                             (mob-species mob)))
                    ;; A kill drops a snack or a glow fruit.
                    (unless (game-player-creative *game-player*)
                      (inventory-add
                       (game-player-inventory *game-player*)
                       (if (> (mob-species-pattern (mob-species mob)) 0.5d0)
                           +glow+ +plant+))))))
               (x (let ((broken (player-break-block *game-player*
                                                    x y z)))
                    (when broken
                      (play-sound :break :variant broken)))))))
      (3 ;; Right: place the selected hotbar item against the face.
       (when (and x (player-place-selected *game-player*
                                           (+ x nx) (+ y ny) (+ z nz)))
         (play-sound :place))))))

(defun game-frame ()
  (let ((dt (if *inventory-open* 0.0d0 (frame-dt))))
    (when *inventory-open* (frame-dt)) ; keep the clock from jumping
    (when (advance-time dt)
      ;; Daylight stepped: rebake chunk colours for the new sun level.
      (maphash (lambda (key chunk)
                 (declare (ignore key))
                 (setf (chunk-needs-update chunk) t))
               *world*))
    (when (update-weather dt *game-player*)
      (format t "~&Weather: ~A.~%" *weather*))
    (when (and (member *weather* '(:rain :dust))
               (> *weather-intensity* 0.4d0)
               (zerop (mod *weather-counter* 55)))
      (play-sound :rain))
    (update-player-input *game-player* dt)
    (update-mobs dt *game-player*)
    (when (< (game-player-health *game-player*) *last-health*)
      (play-sound :hurt))
    (setf *last-health* (game-player-health *game-player*))
    (decf *ambient-timer* dt)
    (when (<= *ambient-timer* 0.0d0)
      (incf *ambient-counter*)
      (setf *ambient-timer*
            (+ 6.0d0 (* 8.0d0 (hash-unit-4 *world-seed* 999
                                           *ambient-counter* 0))))
      (play-sound :note :variant (mod *ambient-counter* 10))
      (let ((mob (first *mobs*)))
        (when mob
          (play-sound :chirp :pitch (species-voice-pitch
                                     (mob-species mob))))))
    (incf *autosave-timer* dt)
    (when (and *save-file* (> *autosave-timer* 30.0d0))
      (setf *autosave-timer* 0.0d0)
      (save-world *save-file* *game-player*))
    (incf *mob-spawn-timer* dt)
    (when (> *mob-spawn-timer* 2.0d0)
      (setf *mob-spawn-timer* 0.0d0)
      (ensure-mobs-around *game-player*))
    (when (<= (game-player-health *game-player*) 0.0d0)
      (format t "~&You died! Respawning...~%")
      (let ((old *game-player*))
        (setf *game-player* (spawn-player)
              (game-player-inventory *game-player*)
              (game-player-inventory old)
              (game-player-selected-slot *game-player*)
              (game-player-selected-slot old)
              (game-player-creative *game-player*)
              (game-player-creative old)))
      (clear-mobs)
      (ensure-chunks-around *game-player*)
      (ensure-mobs-around *game-player*))
    (let ((key (player-chunk-key *game-player*)))
      (unless (equal key *last-chunk-key*)
        (setf *last-chunk-key* key)
        (ensure-chunks-around *game-player*)))
    (render-scene *game-player*)
    (swap-buffers)
    (sdl2:delay 1)))

(defun start-game (&rest args)
  "Start the game in a world generated from a seed (integer or numeric
string, default 12345).  Keyword arguments: :WIDTH, :HEIGHT,
:GENOME-OVERRIDES, a plist forcing individual world laws, and
:SAVE-FILE (default saves/seed-<seed>.lisp; NIL disables saving).
An existing save is loaded: edits, player, inventory and time of day
come back.  The world autosaves every 30 seconds and on quit.
  (start-game \"42\" :genome-overrides '(:gravity 3.7d0))"
  (let ((seed 12345))
    (when (and args (not (keywordp (first args))))
      (setf seed (pop args)))
    (destructuring-bind (&key (width 1280) (height 720) genome-overrides
                              (save-file :default))
        args
  (setf *save-file* (if (eq save-file :default)
                        (default-save-path seed)
                        save-file)
        *autosave-timer* 0.0d0)
  (let ((loaded (and *save-file* (load-world *save-file*))))
    (if loaded
        (progn
          (setf *game-player* loaded)
          (format t "~&Loaded save ~A (~D edits).~%"
                  *save-file* (edit-count)))
        (progn
          (apply #'reset-world seed genome-overrides)
          (setf *time-of-day* 0.06d0
                *game-player* (give-starting-kit (spawn-player)))
          (when *save-file*
            (format t "~&New world; will save to ~A.~%" *save-file*)))))
  (clear-mobs)
  (setf
        *inventory-open* nil
        *cursor-stack* (make-item-stack)
        *running* t
        *pressed-keys* (make-hash-table :test 'eq)
        *last-chunk-key* nil)
  (print-genome *genome*)
  (format t "~&Species in this world:~%")
  (print-species)
  (print-tree-species)
  (print-alchemy-recipe)
  (multiple-value-bind (s dist) (nearest-structure 8 8)
    (when s
      (format t "~&Nearest structure: a ~A at (~D, ~D, ~D), ~,0F blocks ~
                 from spawn.~%"
              (structure-kind s) (structure-x s) (structure-y s)
              (structure-z s) dist)))
  (format t "~&WASD move, mouse look, Space up/jump, Shift down, ~
             F toggle fly/gravity, T sunrise, 1-9/wheel select slot, ~
             E inventory+crafting, C creative, R eat, M mute, ~
             left click break/collect, ~
             right click place, Esc quit.~%")
  (sdl2:with-init (:video :audio)
    (unwind-protect
         (progn
           (initialize-window width height)
           (init-audio)
           (ensure-chunks-around *game-player*)
           (ensure-mobs-around *game-player*)
           (setf *last-chunk-key* (player-chunk-key *game-player*)
                 *last-frame-ticks* (sdl2:get-ticks))
           (catch 'quit-game
             (sdl2:with-event-loop (:method :poll)
               (:quit () (setf *running* nil) t)
               (:keydown (:keysym keysym)
                         (on-key-down (sdl2:scancode keysym)))
               (:keyup (:keysym keysym)
                       (note-key (sdl2:scancode keysym) nil))
               (:mousemotion (:x x :y y :xrel xrel :yrel yrel)
                             (setf *mouse-x* x *mouse-y* y)
                             (unless *inventory-open*
                               (handle-mouse-motion *game-player*
                                                    xrel yrel)))
               (:mousebuttondown (:button button :x x :y y)
                                 (setf *mouse-x* x *mouse-y* y)
                                 (on-mouse-button button))
               (:mousewheel (:y y)
                            (unless *inventory-open*
                              (setf (game-player-selected-slot *game-player*)
                                    (mod (- (game-player-selected-slot
                                             *game-player*)
                                            (signum y))
                                         +hotbar-size+))))
               (:windowevent (:event event :data1 data1 :data2 data2)
                             ;; SDL_WINDOWEVENT_RESIZED=5, SIZE_CHANGED=6
                             (when (member event '(5 6))
                               (setup-opengl data1 data2)))
               (:idle ()
                      (if *running*
                          (game-frame)
                          (throw 'quit-game nil))))))
      (progn (shutdown-audio) (cleanup-window))))
  (when *save-file*
    (save-world *save-file* *game-player*)
    (format t "~&Saved to ~A (~D edits).~%" *save-file* (edit-count)))
  (setf *running* nil)
  *game-player*)))
