(in-package :minecraft-3d)

(defparameter *window* nil)
(defparameter *block-texture* nil
  "OpenGL texture id of the procedural atlas, uploaded lazily.")
(defparameter *gl-context* nil)
(defparameter *window-width* 1280)
(defparameter *window-height* 720)

(defun set-relative-mouse-mode (enabled-p)
  "Capture the mouse for FPS look, if this cl-sdl2 exposes it."
  (let ((fn (find-symbol "SET-RELATIVE-MOUSE-MODE" :sdl2)))
    (when (and fn (fboundp fn))
      (funcall fn (if enabled-p t nil)))))

(defun perspective (fov-degrees aspect near far)
  "gluPerspective equivalent via glFrustum, so we don't need libGLU."
  (let* ((top (* near (tan (* fov-degrees 0.5d0 (/ pi 180.0d0)))))
         (right (* top aspect)))
    (gl:frustum (- right) right (- top) top near far)))

(defun setup-opengl (width height)
  (setf *window-width* width
        *window-height* height)
  (gl:viewport 0 0 width height)
  (gl:enable :depth-test)
  (gl:depth-func :less)
  (gl:enable :cull-face)
  (gl:cull-face :back)
  (gl:front-face :ccw)
  (gl:matrix-mode :projection)
  (gl:load-identity)
  (perspective 70.0d0 (/ (float width 1.0d0) (float height 1.0d0))
               0.1d0 400.0d0)
  (gl:matrix-mode :modelview)
  (gl:load-identity))

(defun initialize-window (&optional (width 1280) (height 720))
  (setf *window*
        (sdl2:create-window :title "Minecraft Lisp"
                            :x :centered :y :centered
                            :w width :h height
                            :flags '(:shown :opengl :resizable))
        *gl-context* (sdl2:gl-create-context *window*))
  (sdl2:gl-make-current *window* *gl-context*)
  (sdl2:gl-set-swap-interval 1)
  (setup-opengl width height)
  (set-relative-mouse-mode t)
  *window*)

(defun cleanup-window ()
  (set-relative-mouse-mode nil)
  (setf *block-texture* nil)
  (when *gl-context*
    (sdl2:gl-delete-context *gl-context*)
    (setf *gl-context* nil))
  (when *window*
    (sdl2:destroy-window *window*)
    (setf *window* nil)))

(defun swap-buffers ()
  (sdl2:gl-swap-window *window*))

(defun setup-camera (player)
  "View rotation only; vertices are drawn relative to the eye position,
so coordinates stay small (and precise) however far the player travels
in Y.  Pitch positive looks up, yaw 0 looks along -Z."
  (gl:matrix-mode :modelview)
  (gl:load-identity)
  (gl:rotate (* (- (game-player-rot-x player)) (/ 180.0d0 pi)) 1.0d0 0.0d0 0.0d0)
  (gl:rotate (* (- (game-player-rot-y player)) (/ 180.0d0 pi)) 0.0d0 1.0d0 0.0d0))
