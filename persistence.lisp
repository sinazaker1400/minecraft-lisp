(in-package :minecraft-3d)

;;;; World persistence.
;;;;
;;;; The generated world is a pure function of the seed, so a save file
;;;; only stores what the player changed: block edits (diff against
;;;; generation), the player (position, health, inventory, mode), the
;;;; time of day, and the seed + genome overrides.  Edits live in a
;;;; per-chunk index, so they survive chunk unloading in-session and
;;;; are re-applied whenever a chunk regenerates -- at any height.
;;;;
;;;; Saves are readable Lisp data, written atomically (temp file +
;;;; rename) and read back with *READ-EVAL* off.

(defparameter *world-edits* (make-hash-table :test 'equal)
  "Chunk key (cx cy cz) -> list of (x y z block-id) player edits.")
(defparameter *genome-overrides* nil
  "Genome override plist the current world was created with.")
(defparameter *save-version* 1)

(defun clear-edits ()
  (setf *world-edits* (make-hash-table :test 'equal)))

(defun record-edit (x y z block-id)
  (let ((key (list (world->chunk-coord x)
                   (world->chunk-coord y)
                   (world->chunk-coord z))))
    (let ((edits (gethash key *world-edits*)))
      (let ((existing (find-if (lambda (e)
                                 (and (= (first e) x) (= (second e) y)
                                      (= (third e) z)))
                               edits)))
        (if existing
            (setf (fourth existing) block-id)
            (setf (gethash key *world-edits*)
                  (cons (list x y z block-id) edits))))))
  block-id)

(defun find-edit (x y z)
  "Recorded edit block at X Y Z, or NIL."
  (let ((edit (find-if (lambda (e)
                         (and (= (first e) x) (= (second e) y)
                              (= (third e) z)))
                       (gethash (list (world->chunk-coord x)
                                      (world->chunk-coord y)
                                      (world->chunk-coord z))
                                *world-edits*))))
    (and edit (fourth edit))))

(defun apply-edits-to-chunk (chunk)
  "Re-apply recorded player edits after CHUNK (re)generates."
  (dolist (edit (gethash (list (chunk-x chunk) (chunk-y chunk)
                               (chunk-z chunk))
                         *world-edits*))
    (destructuring-bind (x y z block-id) edit
      (setf (aref (chunk-blocks chunk)
                  (world->local x) (world->local y) (world->local z))
            block-id)))
  chunk)

(defun edit-count ()
  (loop for edits being the hash-values of *world-edits*
        sum (length edits)))

(defun player->data (player)
  (list :x (game-player-x player) :y (game-player-y player)
        :z (game-player-z player)
        :rot-x (game-player-rot-x player)
        :rot-y (game-player-rot-y player)
        :health (game-player-health player)
        :flying (game-player-flying player)
        :creative (game-player-creative player)
        :selected-slot (game-player-selected-slot player)
        :inventory (loop for stack across (game-player-inventory player)
                         collect (list (item-stack-item stack)
                                       (item-stack-count stack)))))

(defun data->player (data)
  (let ((player (make-game-player
                 :x (getf data :x 8.5d0) :y (getf data :y 20.0d0)
                 :z (getf data :z 8.5d0)
                 :rot-x (getf data :rot-x 0.0d0)
                 :rot-y (getf data :rot-y 0.0d0)
                 :health (getf data :health 20.0d0)
                 :flying (getf data :flying t)
                 :creative (getf data :creative nil)
                 :selected-slot (getf data :selected-slot 0))))
    (loop for (item count) in (getf data :inventory)
          for i from 0 below +inventory-size+
          do (let ((stack (aref (game-player-inventory player) i)))
               (setf (item-stack-item stack) item
                     (item-stack-count stack) count)))
    player))

(defun world->data (player)
  (list :version *save-version*
        :seed *world-seed*
        :genome-overrides *genome-overrides*
        :time-of-day *time-of-day*
        :player (player->data player)
        :edits (loop for edits being the hash-values of *world-edits*
                     append edits)))

(defun save-world (path player)
  "Write the world + PLAYER to PATH atomically.  Returns PATH."
  (let ((tmp (concatenate 'string (namestring path) ".tmp")))
    (ensure-directories-exist path)
    (with-open-file (out tmp :direction :output
                             :if-exists :supersede
                             :if-does-not-exist :create)
      (let ((*print-readably* t))
        (prin1 (world->data player) out)
        (terpri out)))
    (when (probe-file path)
      (delete-file path))
    (rename-file tmp path)
    path))

(defun load-world (path)
  "Load a save file, resetting the world to its seed and edits.
Returns the restored player, or NIL if PATH does not exist.
Signals an error on a corrupt or unsupported save."
  (unless (probe-file path)
    (return-from load-world nil))
  (let ((data (with-open-file (in path)
                (let ((*read-eval* nil))
                  (read in)))))
    (unless (and (listp data) (eql (getf data :version) *save-version*))
      (error "Unsupported save file ~A (version ~A)"
             path (and (listp data) (getf data :version))))
    (apply #'reset-world (getf data :seed)
           (getf data :genome-overrides))
    (setf *time-of-day* (getf data :time-of-day 0.06d0))
    (dolist (edit (getf data :edits))
      (destructuring-bind (x y z block-id) edit
        (record-edit x y z block-id)))
    (data->player (getf data :player))))

(defun default-save-path (seed)
  "saves/seed-<seed>.lisp under the working directory."
  (format nil "saves/seed-~A.lisp"
          (substitute-if #\_ (lambda (ch)
                               (not (or (alphanumericp ch)
                                        (member ch '(#\- #\_)))))
                         (format nil "~A" seed))))
