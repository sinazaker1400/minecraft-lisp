(in-package :minecraft-3d)

;;;; Inventory and hotbar.
;;;;
;;;; 36 slots: the first 9 are the hotbar (number keys / mouse wheel),
;;;; the rest are the backpack shown with E.  Items are block ids;
;;;; stacks hold up to 64.  Breaking a block drops its item into the
;;;; inventory, placing consumes one from the selected hotbar slot.
;;;; Creative mode (C) places without consuming and refills the hotbar
;;;; with a palette of every block.

;; Defined in crafting.lisp.
(declaim (ftype (function (integer) t) placeable-item-p pickaxe-p))

(defconstant +inventory-size+ 36)
(defconstant +hotbar-size+ 9)
(defconstant +max-stack+ 64)

(defstruct item-stack
  (item +air+ :type integer)
  (count 0 :type integer))

(defun make-inventory ()
  (let ((inv (make-array +inventory-size+)))
    (dotimes (i +inventory-size+)
      (setf (aref inv i) (make-item-stack)))
    inv))

(defun inventory-slot (inventory index)
  (aref inventory index))

(defun slot-empty-p (stack)
  (or (= (item-stack-item stack) +air+)
      (<= (item-stack-count stack) 0)))

(defun clear-slot (stack)
  (setf (item-stack-item stack) +air+
        (item-stack-count stack) 0)
  stack)

(defun inventory-add (inventory item &optional (count 1))
  "Add COUNT of ITEM, merging into existing stacks first, then empty
slots (hotbar first).  Returns the number that did not fit."
  (when (or (= item +air+) (<= count 0))
    (return-from inventory-add 0))
  (let ((remaining count))
    ;; Merge into existing stacks of the same item.
    (dotimes (i +inventory-size+)
      (when (zerop remaining) (return))
      (let ((stack (aref inventory i)))
        (when (and (= (item-stack-item stack) item)
                   (< (item-stack-count stack) +max-stack+))
          (let ((moved (min remaining
                            (- +max-stack+ (item-stack-count stack)))))
            (incf (item-stack-count stack) moved)
            (decf remaining moved)))))
    ;; Then empty slots.
    (dotimes (i +inventory-size+)
      (when (zerop remaining) (return))
      (let ((stack (aref inventory i)))
        (when (slot-empty-p stack)
          (let ((moved (min remaining +max-stack+)))
            (setf (item-stack-item stack) item
                  (item-stack-count stack) moved)
            (decf remaining moved)))))
    remaining))

(defun inventory-count (inventory item)
  (loop for stack across inventory
        when (= (item-stack-item stack) item)
          sum (item-stack-count stack)))

(defun inventory-take-from-slot (inventory index &optional (count 1))
  "Remove up to COUNT from slot INDEX; returns how many were taken."
  (let* ((stack (aref inventory index))
         (taken (min count (item-stack-count stack))))
    (decf (item-stack-count stack) taken)
    (when (<= (item-stack-count stack) 0)
      (clear-slot stack))
    taken))

(defun inventory-click-slot (inventory index cursor button)
  "One inventory-screen click.  CURSOR is the stack held on the mouse.
Left click picks up / puts down / merges / swaps whole stacks; right
click picks up half or places a single item.  Returns CURSOR."
  (let ((stack (aref inventory index)))
    (if (= button 3)                    ; right click
        (cond ((slot-empty-p cursor)
               (unless (slot-empty-p stack)
                 (let ((half (ceiling (item-stack-count stack) 2)))
                   (setf (item-stack-item cursor) (item-stack-item stack)
                         (item-stack-count cursor) half)
                   (inventory-take-from-slot inventory index half))))
              ((or (slot-empty-p stack)
                   (and (= (item-stack-item stack)
                           (item-stack-item cursor))
                        (< (item-stack-count stack) +max-stack+)))
               (when (slot-empty-p stack)
                 (setf (item-stack-item stack) (item-stack-item cursor)
                       (item-stack-count stack) 0))
               (incf (item-stack-count stack))
               (decf (item-stack-count cursor))
               (when (<= (item-stack-count cursor) 0)
                 (clear-slot cursor))))
        (cond ((slot-empty-p cursor)
               (rotatef (item-stack-item stack) (item-stack-item cursor))
               (rotatef (item-stack-count stack)
                        (item-stack-count cursor)))
              ((slot-empty-p stack)
               (rotatef (item-stack-item stack) (item-stack-item cursor))
               (rotatef (item-stack-count stack)
                        (item-stack-count cursor)))
              ((= (item-stack-item stack) (item-stack-item cursor))
               (let ((moved (min (item-stack-count cursor)
                                 (- +max-stack+
                                    (item-stack-count stack)))))
                 (incf (item-stack-count stack) moved)
                 (decf (item-stack-count cursor) moved)
                 (when (<= (item-stack-count cursor) 0)
                   (clear-slot cursor))))
              (t
               (rotatef (item-stack-item stack) (item-stack-item cursor))
               (rotatef (item-stack-count stack)
                        (item-stack-count cursor)))))
    cursor))

(defun block-drop (block-id)
  "Item dropped when BLOCK-ID is broken, or +AIR+ for no drop."
  (case block-id
    ((#.+air+ #.+water+ #.+lava+) +air+)
    (#.+grass+ +dirt+)
    (#.+leaves+ +plant+)
    (otherwise block-id)))

(defun give-starting-kit (player)
  "A few blocks so a fresh player can build before mining."
  (let ((inv (game-player-inventory player)))
    (inventory-add inv +dirt+ 32)
    (inventory-add inv +wood+ 16)
    (inventory-add inv +stone+ 16)
    (inventory-add inv +plank+ 8)
    (inventory-add inv +glow+ 4))
  player)

(defun fill-creative-hotbar (player)
  "Creative palette: a full stack of a different block per hotbar slot,
rotating through every placeable block on repeated calls is overkill;
the backpack gets the rest."
  (let ((inv (game-player-inventory player))
        (blocks (list +grass+ +dirt+ +stone+ +sand+ +wood+ +leaves+
                      +snow+ +deep-stone+ +ice+ +plank+ +brick+ +glass+
                      +glow+ +plant+ +torch+ +stick+ +wooden-pickaxe+
                      +wooden-sword+ +stone-pickaxe+ +stone-sword+)))
    (loop for block in blocks
          for i from 0 below +inventory-size+
          do (let ((stack (aref inv i)))
               (setf (item-stack-item stack) block
                     (item-stack-count stack) +max-stack+))))
  player)

(defun selected-stack (player)
  (aref (game-player-inventory player)
        (game-player-selected-slot player)))

(defun player-place-selected (player x y z)
  "Place the selected hotbar item at X Y Z, consuming one unless the
player is in creative mode.  Returns T if a block was placed."
  (let ((stack (selected-stack player)))
    (when (and (not (slot-empty-p stack))
               (placeable-item-p (item-stack-item stack))
               (place-block x y z (item-stack-item stack)))
      (unless (game-player-creative player)
        (inventory-take-from-slot (game-player-inventory player)
                                  (game-player-selected-slot player)))
      t)))

(defun player-break-block (player x y z)
  "Break the block at X Y Z and collect its drop (unless creative)."
  (let ((block-id (get-block x y z)))
    (when (/= block-id +air+)
      (break-block x y z)
      (unless (or (game-player-creative player)
                  ;; Stone-like blocks need a pickaxe in hand to
                  ;; drop anything; bare hands just break them.
                  (and (member block-id (list +stone+ +deep-stone+ +brick+))
                       (not (pickaxe-p
                             (item-stack-item (selected-stack player))))))
        (inventory-add (game-player-inventory player)
                       (block-drop block-id)))
      block-id)))
