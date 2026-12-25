(in-package :minecraft-3d)

;;;; Lighting: sky light, block light, ambient occlusion, day cycle.
;;;;
;;;; Every chunk carries two 16^3 light fields (0-15): sky light, which
;;;; floods down from open sky and sideways into caves, and block light
;;;; emitted by glow blocks and lava.  Both are computed by BFS flood
;;;; fill inside the chunk, seeded from exposed columns, emitting
;;;; blocks, and the border values of already-lit neighbours.  Face
;;;; brightness combines the two fields (sky scaled by the time of
;;;; day) with per-vertex ambient occlusion, so caves are dark, glow
;;;; fruit and vault lamps pool light around them, and corners shade
;;;; themselves.  Day length and night brightness are genome laws:
;;;; some seeds have long days, some barely get dark.

(defparameter *time-of-day* 0.06d0
  "Fraction of the day cycle: 0 = sunrise, 0.25 = noon, 0.5 = sunset,
0.75 = midnight.")

(defun daylight-brightness (&optional (time *time-of-day*))
  "Sky-light scale for a time of day, between the genome's night
brightness and full daylight."
  (let* ((sun (sin (* 2.0d0 pi time))) ; 0 at sunrise/sunset, 1 at noon
         (day (min 1.0d0 (max 0.0d0 (+ 0.5d0 (* 0.9d0 sun)))))
         (night (genome-night-brightness *genome*)))
    (+ night (* (- 1.0d0 night) day))))

(defun advance-time (dt)
  "Advance the day cycle by DT seconds; returns T when the daylight
level crossed a step and chunk meshes should be rebuilt."
  (let ((before (floor (* (daylight-brightness) 24))))
    (setf *time-of-day*
          (mod (+ *time-of-day*
                  (/ dt (genome-day-length *genome*)))
               1.0d0))
    (/= before (floor (* (daylight-brightness) 24)))))

(defun sun-direction (&optional (time *time-of-day*))
  "Unit vector pointing from the world toward the sun."
  (let ((angle (* 2.0d0 pi time)))
    (values (cos angle) (sin angle) 0.35d0)))

(defun block-opacity (block-id)
  "How much light a block absorbs when light enters it.  15 = opaque."
  (cond ((= block-id +air+) 0)
        ((= block-id +plant+) 0)
        ((= block-id +torch+) 0)
        ((= block-id +glass+) 1)
        ((= block-id +ice+) 1)
        ((= block-id +leaves+) 2)
        ((= block-id +water+) 2)
        (t 15)))

(defun block-emission (block-id)
  "Light emitted by a block, 0-15."
  (cond ((= block-id +glow+) 14)
        ((= block-id +torch+) 13)
        ((= block-id +lava+) 12)
        (t 0)))

(defun chunk-light-arrays (chunk)
  (values (chunk-sky-light chunk) (chunk-block-light chunk)))

(defun get-light (x y z)
  "Sky and block light (0-15) at a position.  Unloaded space estimates
sky light from the terrain height."
  (let ((chunk (find-chunk (world->chunk-coord x)
                           (world->chunk-coord y)
                           (world->chunk-coord z))))
    (if chunk
        (values (aref (chunk-sky-light chunk)
                      (world->local x) (world->local y) (world->local z))
                (aref (chunk-block-light chunk)
                      (world->local x) (world->local y) (world->local z)))
        (values (if (> y (terrain-height x z)) 15 0) 0))))

(defun flood-light (chunk light sources downward-sky-p)
  "BFS flood fill of LIGHT (a 16^3 array) inside CHUNK from SOURCES, a
list of (lx ly lz level).  When DOWNWARD-SKY-P, full sky light travels
straight down through air without dimming."
  (declare (optimize speed))
  (let ((blocks (chunk-blocks chunk))
        ;; Ring buffer of encoded cells (lx + 16*ly + 256*lz); a cell
        ;; can be queued a few times, so size generously.
        (queue (make-array 65536 :element-type 'fixnum))
        (head 0) (tail 0))
    (declare (type (simple-array (unsigned-byte 8) (* * *)) blocks light)
             (type (simple-array fixnum (*)) queue)
             (type fixnum head tail))
    (labels ((enqueue (lx ly lz)
               (setf (aref queue (logand tail 65535))
                     (+ lx (* 16 ly) (* 256 lz)))
               (incf tail)))
      (dolist (source sources)
        (destructuring-bind (lx ly lz level) source
          (when (> level (aref light lx ly lz))
            (setf (aref light lx ly lz) level)
            (enqueue lx ly lz))))
      (loop while (< head tail) do
        (let* ((code (aref queue (logand head 65535)))
               (lx (logand code 15))
               (ly (logand (ash code -4) 15))
               (lz (ash code -8))
               (level (aref light lx ly lz)))
          (declare (type fixnum code lx ly lz level))
          (incf head)
          (when (> level 1)
            (dolist (d '((1 0 0) (-1 0 0) (0 1 0) (0 -1 0) (0 0 1) (0 0 -1)))
              (let ((nx (+ lx (first d)))
                    (ny (+ ly (second d)))
                    (nz (+ lz (third d))))
                (declare (type fixnum nx ny nz))
                (when (and (<= 0 nx 15) (<= 0 ny 15) (<= 0 nz 15))
                  (let* ((opacity (block-opacity (aref blocks nx ny nz)))
                         (next (if (and downward-sky-p
                                        (= level 15)
                                        (= (second d) -1)
                                        (zerop opacity))
                                   15
                                   (- level (max 1 opacity)))))
                    (when (> next (aref light nx ny nz))
                      (setf (aref light nx ny nz) next)
                      (enqueue nx ny nz))))))))))))

(defun neighbour-light-sources (chunk which)
  "Border seed values from neighbouring chunks' light fields, so light
crosses chunk borders.  WHICH is :sky or :block."
  (let ((base-x (* (chunk-x chunk) +chunk-size+))
        (base-y (* (chunk-y chunk) +chunk-size+))
        (base-z (* (chunk-z chunk) +chunk-size+))
        (sources '()))
    (dotimes (a +chunk-size+)
      (dotimes (b +chunk-size+)
        ;; Six faces of the chunk: (lx ly lz) on the border, neighbour
        ;; just outside it.
        (dolist (face (list (list 0 a b -1 0 0)
                            (list (1- +chunk-size+) a b 1 0 0)
                            (list a 0 b 0 -1 0)
                            (list a (1- +chunk-size+) b 0 1 0)
                            (list a b 0 0 0 -1)
                            (list a b (1- +chunk-size+) 0 0 1)))
          (destructuring-bind (lx ly lz dx dy dz) face
            (let ((nchunk (find-chunk
                           (world->chunk-coord (+ base-x lx dx))
                           (world->chunk-coord (+ base-y ly dy))
                           (world->chunk-coord (+ base-z lz dz)))))
              (when nchunk
                (let* ((light (if (eq which :sky)
                                  (chunk-sky-light nchunk)
                                  (chunk-block-light nchunk)))
                       (level (aref light
                                    (world->local (+ base-x lx dx))
                                    (world->local (+ base-y ly dy))
                                    (world->local (+ base-z lz dz))))
                       (opacity (block-opacity
                                 (aref (chunk-blocks chunk) lx ly lz)))
                       (seed (- level (max 1 opacity))))
                  (when (plusp seed)
                    (push (list lx ly lz seed) sources)))))))))
    sources))

(defun compute-chunk-lighting (chunk)
  "Recompute CHUNK's sky and block light fields from its blocks,
exposed columns, emitters and lit neighbours."
  (multiple-value-bind (sky block) (chunk-light-arrays chunk)
    (dotimes (x +chunk-size+)
      (dotimes (y +chunk-size+)
        (dotimes (z +chunk-size+)
          (setf (aref sky x y z) 0
                (aref block x y z) 0))))
    (let ((base-x (* (chunk-x chunk) +chunk-size+))
          (base-y (* (chunk-y chunk) +chunk-size+))
          (base-z (* (chunk-z chunk) +chunk-size+))
          (blocks (chunk-blocks chunk))
          (sky-sources (neighbour-light-sources chunk :sky))
          (block-sources (neighbour-light-sources chunk :block)))
      ;; Open sky above the terrain seeds the top of each column;
      ;; flood fill carries it down and sideways under overhangs.
      (dotimes (lx +chunk-size+)
        (dotimes (lz +chunk-size+)
          (when (> (+ base-y (1- +chunk-size+))
                   (terrain-height (+ base-x lx) (+ base-z lz)))
            (push (list lx (1- +chunk-size+) lz 15) sky-sources))))
      (dotimes (lx +chunk-size+)
        (dotimes (ly +chunk-size+)
          (dotimes (lz +chunk-size+)
            (let ((emission (block-emission (aref blocks lx ly lz))))
              (when (plusp emission)
                (push (list lx ly lz emission) block-sources))))))
      (flood-light chunk sky sky-sources t)
      (flood-light chunk block block-sources nil)))
  chunk)

(defun light-brightness (sky block)
  "Combined 0..1 brightness for a face lit by SKY and BLOCK light at
the current time of day.  A small ambient floor keeps caves readable."
  (let ((level (max (* sky (daylight-brightness)) block)))
    (+ 0.10d0 (* 0.90d0 (expt (/ level 15.0d0) 1.35d0)))))

;;;; Per-vertex ambient occlusion: a face vertex darkens when the blocks
;;;; beside and diagonal to it (in the plane in front of the face) are
;;;; solid.  Returns 0 (fully occluded) .. 3 (open).

(defun vertex-ao (x y z normal tangent-a tangent-b)
  "AO level for the vertex of the face at X Y Z with NORMAL, offset
toward TANGENT-A and TANGENT-B (each an (dx dy dz) step of the two
in-plane axes, signed toward this vertex)."
  (let* ((nx (+ x (first normal)))
         (ny (+ y (second normal)))
         (nz (+ z (third normal)))
         (side-a (solid-block-p
                  (get-block (+ nx (first tangent-a))
                             (+ ny (second tangent-a))
                             (+ nz (third tangent-a)))))
         (side-b (solid-block-p
                  (get-block (+ nx (first tangent-b))
                             (+ ny (second tangent-b))
                             (+ nz (third tangent-b)))))
         (corner (solid-block-p
                  (get-block (+ nx (first tangent-a) (first tangent-b))
                             (+ ny (second tangent-a) (second tangent-b))
                             (+ nz (third tangent-a) (third tangent-b))))))
    (if (and side-a side-b)
        0
        (- 3 (+ (if side-a 1 0) (if side-b 1 0) (if corner 1 0))))))

(defun ao-brightness (ao)
  (+ 0.52d0 (* 0.16d0 ao)))
