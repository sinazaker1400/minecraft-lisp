(in-package :minecraft-3d)

;;;; Game entry point and event loop.

(defparameter *game-player* nil)
(defparameter *running* nil)
(defparameter *last-frame-ticks* 0)
(defparameter *last-chunk-key* nil)
(defparameter *mob-spawn-timer* 0.0d0)

(defparameter *selectable-blocks*
  (list +grass+ +dirt+ +stone+ +sand+ +wood+ +leaves+ +snow+ +deep-stone+)
  "Blocks selectable with number keys 1-8.")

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

(defun on-key-down (scancode)
  (note-key scancode t)
  (case scancode
    (:scancode-escape (setf *running* nil))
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
                              :scancode-5 :scancode-6 :scancode-7 :scancode-8))))
       (when index
         (setf (game-player-selected-block *game-player*)
               (nth index *selectable-blocks*))
         (format t "~&Selected block: ~A~%"
                 (block-name (game-player-selected-block *game-player*))))))))

(defun on-mouse-button (button)
  (multiple-value-bind (x y z nx ny nz block-dist)
      (raycast-from-player *game-player* 8.0d0)
    (case button
      (1 ;; Left: hit a mob if one is in reach, otherwise break the block.
       (multiple-value-bind (mob mob-dist) (pick-mob *game-player* 5.0d0)
         (cond ((and mob (or (null x) (< mob-dist block-dist)))
                (multiple-value-bind (dx dy dz) (player-forward *game-player*)
                  (declare (ignore dy))
                  (damage-mob mob 4.0d0 dx dz)))
               (x (break-block x y z)))))
      (3 ;; Right: place a block against the targeted face.
       (when x
         (place-block (+ x nx) (+ y ny) (+ z nz)
                      (game-player-selected-block *game-player*)))))))

(defun game-frame ()
  (let ((dt (frame-dt)))
    (when (advance-time dt)
      ;; Daylight stepped: rebake chunk colours for the new sun level.
      (maphash (lambda (key chunk)
                 (declare (ignore key))
                 (setf (chunk-needs-update chunk) t))
               *world*))
    (update-player-input *game-player* dt)
    (update-mobs dt *game-player*)
    (incf *mob-spawn-timer* dt)
    (when (> *mob-spawn-timer* 2.0d0)
      (setf *mob-spawn-timer* 0.0d0)
      (ensure-mobs-around *game-player*))
    (when (<= (game-player-health *game-player*) 0.0d0)
      (format t "~&You died! Respawning...~%")
      (setf *game-player* (spawn-player))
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
string, default 12345).  Keyword arguments: :WIDTH, :HEIGHT and
:GENOME-OVERRIDES, a plist forcing individual world laws:
  (start-game \"42\" :genome-overrides '(:gravity 3.7d0))"
  (let ((seed 12345))
    (when (and args (not (keywordp (first args))))
      (setf seed (pop args)))
    (destructuring-bind (&key (width 1280) (height 720) genome-overrides)
        args
  (apply #'reset-world seed genome-overrides)
  (setf *time-of-day* 0.06d0)
  (clear-mobs)
  (setf *game-player* (spawn-player)
        *running* t
        *pressed-keys* (make-hash-table :test 'eq)
        *last-chunk-key* nil)
  (print-genome *genome*)
  (format t "~&Species in this world:~%")
  (print-species)
  (print-tree-species)
  (multiple-value-bind (s dist) (nearest-structure 8 8)
    (when s
      (format t "~&Nearest structure: a ~A at (~D, ~D, ~D), ~,0F blocks ~
                 from spawn.~%"
              (structure-kind s) (structure-x s) (structure-y s)
              (structure-z s) dist)))
  (format t "~&WASD move, mouse look, Space up/jump, Shift down, ~
             F toggle fly/gravity, T sunrise, 1-8 select block, ~
             left click break, right click place, Esc quit.~%")
  (sdl2:with-init (:video)
    (unwind-protect
         (progn
           (initialize-window width height)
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
               (:mousemotion (:xrel xrel :yrel yrel)
                             (handle-mouse-motion *game-player* xrel yrel))
               (:mousebuttondown (:button button)
                                 (on-mouse-button button))
               (:windowevent (:event event :data1 data1 :data2 data2)
                             ;; SDL_WINDOWEVENT_RESIZED=5, SIZE_CHANGED=6
                             (when (member event '(5 6))
                               (setup-opengl data1 data2)))
               (:idle ()
                      (if *running*
                          (game-frame)
                          (throw 'quit-game nil))))))
      (cleanup-window)))
  (setf *running* nil)
  *game-player*)))
