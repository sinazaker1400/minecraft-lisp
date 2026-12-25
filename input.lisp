(in-package :minecraft-3d)

;;;; Keyboard/mouse state.  Events (in main.lisp) feed *PRESSED-KEYS* and
;;;; mouse motion; each frame UPDATE-PLAYER-INPUT turns that state into a
;;;; wish direction for the physics step.

(defparameter *pressed-keys* (make-hash-table :test 'eq)
  "Scancode keyword -> T while the key is held.")
(defparameter *mouse-sensitivity* 0.0025d0)

(defun key-down-p (scancode)
  (gethash scancode *pressed-keys*))

(defun note-key (scancode pressed-p)
  (if pressed-p
      (setf (gethash scancode *pressed-keys*) t)
      (remhash scancode *pressed-keys*)))

(defun handle-mouse-motion (player xrel yrel)
  "Relative mouse motion: right turns right, down looks down."
  (decf (game-player-rot-y player) (* xrel *mouse-sensitivity*))
  (decf (game-player-rot-x player) (* yrel *mouse-sensitivity*))
  (let ((limit (- (/ pi 2.0d0) 0.01d0)))
    (setf (game-player-rot-x player)
          (max (- limit) (min limit (game-player-rot-x player))))))

(defun update-player-input (player dt)
  (let* ((yaw (game-player-rot-y player))
         ;; Forward/right on the XZ plane for yaw 0 = looking along -Z.
         (forward-x (- (sin yaw))) (forward-z (- (cos yaw)))
         (right-x (cos yaw))       (right-z (- (sin yaw)))
         (wish-x 0.0d0) (wish-z 0.0d0))
    (when (key-down-p :scancode-w)
      (incf wish-x forward-x) (incf wish-z forward-z))
    (when (key-down-p :scancode-s)
      (decf wish-x forward-x) (decf wish-z forward-z))
    (when (key-down-p :scancode-d)
      (incf wish-x right-x) (incf wish-z right-z))
    (when (key-down-p :scancode-a)
      (decf wish-x right-x) (decf wish-z right-z))
    ;; Arrow keys look around, for trackpads / no-mouse setups.
    (let ((look (* 1.8d0 dt)))
      (when (key-down-p :scancode-left)  (incf (game-player-rot-y player) look))
      (when (key-down-p :scancode-right) (decf (game-player-rot-y player) look))
      (when (key-down-p :scancode-up)
        (incf (game-player-rot-x player) look))
      (when (key-down-p :scancode-down)
        (decf (game-player-rot-x player) look))
      (let ((limit (- (/ pi 2.0d0) 0.01d0)))
        (setf (game-player-rot-x player)
              (max (- limit) (min limit (game-player-rot-x player))))))
    (update-player-physics player dt wish-x wish-z
                           (key-down-p :scancode-space)
                           (key-down-p :scancode-space)
                           (or (key-down-p :scancode-lshift)
                               (key-down-p :scancode-rshift)))))

;;;; Inventory screen state, shared between main (events) and rendering.

(defparameter *inventory-open* nil)
(defparameter *mouse-x* 0)
(defparameter *mouse-y* 0)
(defparameter *cursor-stack* nil
  "Item stack held on the mouse while the inventory screen is open.")
