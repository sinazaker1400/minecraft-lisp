(in-package :minecraft-3d)

;;;; Procedural sound synthesis.
;;;;
;;;; No audio files: every effect is synthesized sample by sample.
;;;; The seed picks a musical scale (root note + mode) for chimes and
;;;; ambient notes, and each mob species gets its own voice pitch, so
;;;; a world sounds like itself.  Synthesis is pure and headless-
;;;; testable; audio.lisp (GUI side) just queues the samples to SDL.

(defconstant +sample-rate+ 22050)

(defun seed-scale ()
  "Root frequency and semitone intervals of this world's scale."
  (let ((seed (sub-seed *world-seed* +domain-pattern+)))
    (values (* 196.0d0 (expt 2.0d0 (/ (floor (* 12 (hash-unit-4 seed 555 1 0)))
                                      12.0d0)))
            (nth (floor (* 4 (hash-unit-4 seed 555 2 0)))
                 '((0 2 4 7 9)          ; major pentatonic
                   (0 3 5 7 10)         ; minor pentatonic
                   (0 2 3 7 8)          ; hirajoshi-ish
                   (0 4 7 11 14))))))   ; lydian-ish

(defun scale-note (degree &optional (octave 0))
  (multiple-value-bind (root intervals) (seed-scale)
    (* root (expt 2.0d0 (/ (+ (nth (mod degree (length intervals))
                                   intervals)
                              (* 12 (+ octave
                                       (floor degree
                                              (length intervals)))))
                           12.0d0)))))

(defun synth-samples (seconds function)
  "Render SECONDS of mono 16-bit samples; FUNCTION maps time (0..1
progress and seconds) to amplitude in [-1,1]."
  (let* ((count (floor (* seconds +sample-rate+)))
         (samples (make-array count :element-type '(signed-byte 16))))
    (dotimes (i count)
      (let* ((time (/ i +sample-rate+))
             (progress (/ i (max 1 count)))
             (value (funcall function progress time)))
        (setf (aref samples i)
              (max -32767 (min 32767 (round (* 32767.0d0 value)))))))
    samples))

(defun noise-at (index salt)
  "Deterministic white noise in [-1,1]."
  (- (* 2.0d0 (hash-unit-4 (sub-seed *world-seed* +domain-pattern+)
                           salt index 0))
     1.0d0))

(defun synthesize (kind &key (variant 0) (pitch 1.0d0))
  "Samples for sound KIND.  VARIANT distinguishes e.g. block types,
PITCH scales frequencies (species voices)."
  (case kind
    (:break
     ;; Crunchy noise burst, darker for stone-like variants.
     (let ((smooth 0.0d0)
           (alpha (+ 0.15d0 (* 0.05d0 (mod variant 7)))))
       (synth-samples
        0.18d0
        (lambda (progress time)
          (declare (ignore time))
          (setf smooth (+ (* (- 1.0d0 alpha) smooth)
                          (* alpha (noise-at (floor (* progress 4000))
                                             (+ 10 variant)))))
          (* 0.8d0 smooth (expt (- 1.0d0 progress) 1.5d0))))))
    (:place
     ;; Soft thock: sine gliding down.
     (synth-samples
      0.12d0
      (lambda (progress time)
        (let ((freq (* pitch (- 220.0d0 (* 120.0d0 progress)))))
          (* 0.55d0 (sin (* 2.0d0 pi freq time))
             (expt (- 1.0d0 progress) 2.0d0))))))
    (:hit
     ;; Mob squawk: square-ish chirp at the species pitch.
     (synth-samples
      0.16d0
      (lambda (progress time)
        (let* ((freq (* pitch (+ 500.0d0 (* 350.0d0 progress))))
               (wave (sin (* 2.0d0 pi freq time))))
          (* 0.35d0 (signum wave) (abs wave)
             (sin (* pi progress)))))))
    (:die
     ;; Descending two-note blip.
     (synth-samples
      0.35d0
      (lambda (progress time)
        (let ((freq (* pitch (if (< progress 0.5d0) 620.0d0 380.0d0))))
          (* 0.4d0 (sin (* 2.0d0 pi freq time))
             (- 1.0d0 progress))))))
    (:hurt
     (synth-samples
      0.2d0
      (lambda (progress time)
        (* 0.5d0 (sin (* 2.0d0 pi 160.0d0 time))
           (expt (- 1.0d0 progress) 1.5d0)))))
    (:eat
     ;; Three crunch pulses.
     (synth-samples
      0.36d0
      (lambda (progress time)
        (declare (ignore time))
        (let ((pulse (mod (* progress 3.0d0) 1.0d0)))
          (* 0.45d0 (noise-at (floor (* progress 8000)) 77)
             (expt (- 1.0d0 pulse) 2.0d0))))))
    (:craft
     ;; Two notes of the world scale.
     (synth-samples
      0.5d0
      (lambda (progress time)
        (let ((freq (scale-note (if (< progress 0.45d0) 2 4) 1)))
          (* 0.35d0 (+ (sin (* 2.0d0 pi freq time))
                       (* 0.4d0 (sin (* 4.0d0 pi freq time))))
             (expt (- 1.0d0 progress) 1.2d0))))))
    (:note
     ;; Ambient pad note; VARIANT is the scale degree.
     (synth-samples
      2.4d0
      (lambda (progress time)
        (let ((freq (scale-note variant 0)))
          (* 0.16d0 (+ (sin (* 2.0d0 pi freq time))
                       (* 0.5d0 (sin (* 4.0d0 pi freq time)))
                       (* 0.25d0 (sin (* 6.0d0 pi freq time))))
             (sin (* pi (min 1.0d0 (* progress 1.15d0)))))))))
    (:rain
     ;; One second of filtered noise; queued repeatedly while raining.
     (let ((smooth 0.0d0))
       (synth-samples
        1.0d0
        (lambda (progress time)
          (declare (ignore time))
          (setf smooth (+ (* 0.72d0 smooth)
                          (* 0.28d0 (noise-at (floor (* progress 22050))
                                              913))))
          (* 0.20d0 smooth (sin (* pi progress)))))))
    (:chirp
     ;; Short species call.
     (synth-samples
      0.22d0
      (lambda (progress time)
        (let ((freq (* pitch (+ 700.0d0
                                (* 250.0d0 (sin (* 2.0d0 pi 3.0d0
                                                   progress)))))))
          (* 0.18d0 (sin (* 2.0d0 pi freq time))
             (sin (* pi progress)))))))
    (otherwise
     (synth-samples 0.05d0 (lambda (p time)
                             (declare (ignore p time)) 0.0d0)))))

(defun species-voice-pitch (species)
  "Voice pitch multiplier from the species' size and pattern."
  (* (/ 1.1d0 (max 0.4d0 (mob-species-size species)))
     (+ 0.85d0 (* 0.4d0 (mob-species-pattern species)))))
