(in-package :minecraft-3d)

;;;; Weather.
;;;;
;;;; A small state machine driven by the genome's storminess: clear
;;;; spells give way to precipitation whose kind depends on where the
;;;; player stands -- rain in temperate lands, snow in the cold, dust
;;;; storms in deserts and mesas, nothing in the crystal deep.
;;;; Intensity eases in and out so skies darken gradually.

(defparameter *weather* :clear)        ; :clear :rain :snow :dust
(defparameter *weather-intensity* 0.0d0)
(defparameter *weather-timer* 60.0d0)
(defparameter *weather-counter* 0)

(defun reset-weather ()
  (setf *weather* :clear
        *weather-intensity* 0.0d0
        *weather-timer* 45.0d0
        *weather-counter* 0))

(defun precipitation-kind (x y z)
  "What falls from the sky at this position."
  (let ((biome (biome-at (floor x) (floor y) (floor z))))
    (case biome
      ((:desert :mesa) :dust)
      (:crystal-deep :clear)
      (otherwise
       (if (< (temperature-at (floor x) (floor y) (floor z)) 0.34d0)
           :snow
           :rain)))))

(defun update-weather (dt player)
  "Advance weather; returns T when the kind changed."
  (incf *weather-counter*)
  (decf *weather-timer* dt)
  (let ((changed nil))
    (when (<= *weather-timer* 0.0d0)
      (let* ((roll (hash-unit-4 *world-seed* 4242 *weather-counter* 0))
             (storminess (genome-storminess *genome*)))
        (if (eq *weather* :clear)
            (when (< roll (* 0.85d0 storminess))
              (setf *weather* (precipitation-kind
                               (game-player-x player)
                               (game-player-y player)
                               (game-player-z player)))
              (setf changed (not (eq *weather* :clear))))
            (setf *weather* :clear
                  changed t))
        (setf *weather-timer*
              (if (eq *weather* :clear)
                  (+ 40.0d0 (* 120.0d0 roll
                               (- 1.2d0 storminess)))
                  (+ 30.0d0 (* 90.0d0 roll))))))
    ;; Ease intensity toward the target.
    (let ((target (if (eq *weather* :clear) 0.0d0 1.0d0)))
      (setf *weather-intensity*
            (+ *weather-intensity*
               (* (- target *weather-intensity*)
                  (min 1.0d0 (* dt 0.25d0))))))
    changed))

(defun weather-dim ()
  "Sky brightness multiplier from current weather, 1 = clear."
  (- 1.0d0 (* 0.45d0 *weather-intensity*)))
