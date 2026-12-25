(in-package :minecraft-3d)

;;;; Deterministic seed handling.
;;;;
;;;; The seed is the DNA of a world.  From one master seed we derive an
;;;; independent sub-seed per subsystem (terrain, biome, palette, pattern,
;;;; mobs, physics, structures, ...), so changing e.g. the palette never
;;;; reshuffles the terrain.  All hashing is our own fixed 64-bit integer
;;;; arithmetic: the same seed produces the same world on every run and
;;;; every Common Lisp implementation, unlike SXHASH.

(defconstant +mask64+ (1- (ash 1 64)))
(defconstant +genome-version+ 1)

;; Subsystem domain codes for sub-seed derivation.
(defconstant +domain-terrain+ 1)
(defconstant +domain-biome+ 2)
(defconstant +domain-palette+ 3)
(defconstant +domain-pattern+ 4)
(defconstant +domain-mob+ 5)
(defconstant +domain-physics+ 6)
(defconstant +domain-structure+ 7)
(defconstant +domain-cave+ 8)
(defconstant +domain-flora+ 9)
(defconstant +domain-sky+ 10)
(defconstant +domain-time+ 11)

(declaim (inline splitmix64 hash64-2 hash64-3 hash64-4))

(defun splitmix64 (z)
  "SplitMix64 finalizer: a strong, fixed 64-bit integer hash."
  (declare (type (unsigned-byte 64) z)
           (optimize speed))
  (setf z (logand +mask64+ (* (logxor z (ash z -30)) #xBF58476D1CE4E5B9)))
  (setf z (logand +mask64+ (* (logxor z (ash z -27)) #x94D049BB133111EB)))
  (logxor z (ash z -31)))

(defun hash64-2 (a b)
  (splitmix64 (logxor (logand a +mask64+)
                      (splitmix64 (logand b +mask64+)))))

(defun hash64-3 (a b c)
  (splitmix64 (logxor (hash64-2 a b)
                      (splitmix64 (logand c +mask64+)))))

(defun hash64-4 (a b c d)
  (splitmix64 (logxor (hash64-3 a b c)
                      (splitmix64 (logand d +mask64+)))))

(defun hash->unit (hash)
  "Map a 64-bit hash to a double-float in [0,1) using its top 53 bits."
  (/ (float (ash hash -11) 1.0d0) 9007199254740992.0d0))

(defun hash-unit-2 (a b) (hash->unit (hash64-2 a b)))
(defun hash-unit-3 (a b c) (hash->unit (hash64-3 a b c)))
(defun hash-unit-4 (a b c d) (hash->unit (hash64-4 a b c d)))

(defun sub-seed (seed domain)
  "Derive the independent sub-seed of one subsystem from the master seed."
  (hash64-2 seed domain))

(defun parse-seed (seed)
  "Accept an integer seed or a numeric string (\"123456789\") and return a
64-bit unsigned integer.  Non-numeric strings are hashed character by
character, so any text works as a seed too."
  (cond
    ((integerp seed) (logand seed +mask64+))
    ((stringp seed)
     (let ((trimmed (string-trim '(#\Space #\Tab) seed)))
       (if (and (plusp (length trimmed))
                (every #'digit-char-p trimmed))
           (logand (parse-integer trimmed) +mask64+)
           (let ((h #xCBF29CE484222325))
             (loop for ch across trimmed
                   do (setf h (hash64-2 h (char-code ch))))
             h))))
    (t (error "Seed must be an integer or a string, got ~S" seed))))

;;;; The world genome: every tunable law of a world, derived from the seed.
;;;; Any slot can be overridden by the player when creating a world; the
;;;; seed only supplies the defaults.

(defstruct (world-genome (:conc-name genome-)
                         (:constructor %make-world-genome))
  (seed 0 :type (unsigned-byte 64))
  (version +genome-version+ :type integer)
  ;; Terrain / climate
  (terrain-amplitude 18.0d0 :type double-float)
  (terrain-scale 0.012d0 :type double-float)
  (sea-level 0 :type integer)
  (cave-threshold 0.70d0 :type double-float)
  (temperature-offset 0.0d0 :type double-float)
  (humidity-offset 0.0d0 :type double-float)
  ;; Appearance
  (palette-shift 0.0d0 :type double-float)   ; hue rotation, degrees
  (pattern-scale 1 :type integer)            ; pattern cell size in blocks
  (pattern-contrast 0.15d0 :type double-float)
  ;; Physics
  (gravity 9.81d0 :type double-float)
  (jump-velocity 8.5d0 :type double-float)
  (move-speed 5.6d0 :type double-float)
  ;; Mobs (used by the mob system; derived already so seeds stay stable)
  (mob-speed 1.0d0 :type double-float)
  (mob-aggression 0.5d0 :type double-float)
  (mob-flocking 0.5d0 :type double-float)
  ;; Structures / flora / sky
  (structure-density 0.5d0 :type double-float)
  (flora-density 0.5d0 :type double-float)
  (sky-island-density 0.5d0 :type double-float)
  ;; Day cycle
  (day-length 600.0d0 :type double-float)    ; seconds per full cycle
  (night-brightness 0.22d0 :type double-float)
  ;; Weather
  (storminess 0.4d0 :type double-float)) ; 0 calm .. 1 tempestuous

(defun genome-param (seed domain index min max)
  "Deterministic parameter in [MIN,MAX] for one subsystem slot."
  (+ min (* (- max min)
            (hash-unit-3 (sub-seed seed domain) index +genome-version+))))

(defun make-genome-from-seed (seed &rest overrides)
  "Build the world genome for SEED (integer or numeric string).
OVERRIDES is a plist of genome slots to force, e.g.
  (make-genome-from-seed 42 :gravity 3.7d0 :palette-shift 120.0d0)
Overrides win over seed-derived values."
  (let* ((s (parse-seed seed))
         (derived
           (list :seed s
                 :version +genome-version+
                 :terrain-amplitude (genome-param s +domain-terrain+ 0 10.0d0 26.0d0)
                 :terrain-scale     (genome-param s +domain-terrain+ 1 0.008d0 0.020d0)
                 :sea-level         (round (genome-param s +domain-terrain+ 2 -2.0d0 4.0d0))
                 :cave-threshold    (genome-param s +domain-cave+ 0 0.62d0 0.78d0)
                 :temperature-offset (genome-param s +domain-biome+ 0 -0.25d0 0.25d0)
                 :humidity-offset    (genome-param s +domain-biome+ 1 -0.25d0 0.25d0)
                 :palette-shift     (genome-param s +domain-palette+ 0 0.0d0 360.0d0)
                 :pattern-scale     (1+ (floor (genome-param s +domain-pattern+ 0 0.0d0 2.999d0)))
                 :pattern-contrast  (genome-param s +domain-pattern+ 1 0.05d0 0.30d0)
                 :gravity           (genome-param s +domain-physics+ 0 6.0d0 16.0d0)
                 :jump-velocity     (genome-param s +domain-physics+ 1 7.0d0 11.0d0)
                 :move-speed        (genome-param s +domain-physics+ 2 4.5d0 7.0d0)
                 :mob-speed         (genome-param s +domain-mob+ 0 0.7d0 1.6d0)
                 :mob-aggression    (genome-param s +domain-mob+ 1 0.0d0 1.0d0)
                 :mob-flocking      (genome-param s +domain-mob+ 2 0.0d0 1.0d0)
                 :structure-density (genome-param s +domain-structure+ 0 0.0d0 1.0d0)
                 :flora-density     (genome-param s +domain-flora+ 0 0.0d0 1.0d0)
                 :sky-island-density (genome-param s +domain-sky+ 0 0.0d0 1.0d0)
                 :day-length (genome-param s +domain-time+ 0 240.0d0 900.0d0)
                 :night-brightness (genome-param s +domain-time+ 1 0.12d0 0.35d0)
                 :storminess (genome-param s +domain-biome+ 2 0.0d0 1.0d0))))
    ;; Overrides first: for duplicate &key arguments the leftmost wins.
    (apply #'%make-world-genome (append overrides derived))))

(defun print-genome (genome &optional (stream *standard-output*))
  "Print a human-readable summary of a world's laws."
  (format stream
          "~&World seed ~D (genome v~D)~%~
           terrain amplitude ~,1F, sea level ~D, cave threshold ~,2F~%~
           climate temp offset ~,2F, humidity offset ~,2F~%~
           palette hue shift ~,0F deg, pattern scale ~D, contrast ~,2F~%~
           physics gravity ~,2F, jump ~,1F, move speed ~,1F~%~
           mobs speed x~,2F, aggression ~,2F, flocking ~,2F~%~
           structures ~,2F, flora ~,2F, sky islands ~,2F~%~
           day length ~,0Fs, night brightness ~,2F, storminess ~,2F~%"
          (genome-seed genome) (genome-version genome)
          (genome-terrain-amplitude genome) (genome-sea-level genome)
          (genome-cave-threshold genome)
          (genome-temperature-offset genome) (genome-humidity-offset genome)
          (genome-palette-shift genome) (genome-pattern-scale genome)
          (genome-pattern-contrast genome)
          (genome-gravity genome) (genome-jump-velocity genome)
          (genome-move-speed genome)
          (genome-mob-speed genome) (genome-mob-aggression genome)
          (genome-mob-flocking genome)
          (genome-structure-density genome) (genome-flora-density genome)
          (genome-sky-island-density genome)
          (genome-day-length genome) (genome-night-brightness genome)
          (genome-storminess genome))
  genome)
