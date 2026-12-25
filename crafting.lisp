(in-package :minecraft-3d)

;;;; Crafting.
;;;;
;;;; Recipes turn mined blocks into building materials and tools.
;;;; Tools are items, not blocks: they live in the inventory (ids 100+)
;;;; but cannot be placed.  A pickaxe is needed to collect stone-like
;;;; blocks and hits harder; a sword hits hardest.  Plants are food.
;;;;
;;;; Every seed also invents one alchemy recipe of its own -- a
;;;; transmutation only that world knows -- printed at startup.

(defconstant +stick+ 100)
(defconstant +wooden-pickaxe+ 101)
(defconstant +wooden-sword+ 102)
(defconstant +stone-pickaxe+ 103)
(defconstant +stone-sword+ 104)

(defun item-name (item)
  (case item
    (#.+stick+ :stick)
    (#.+wooden-pickaxe+ :wooden-pickaxe)
    (#.+wooden-sword+ :wooden-sword)
    (#.+stone-pickaxe+ :stone-pickaxe)
    (#.+stone-sword+ :stone-sword)
    (otherwise (block-name item))))

(defun placeable-item-p (item)
  "Blocks (including torches) can be placed; tools and sticks cannot."
  (<= 1 item +torch+))

(defun pickaxe-p (item)
  (member item (list +wooden-pickaxe+ +stone-pickaxe+)))

(defun item-attack-damage (item)
  (case item
    (#.+wooden-sword+ 8.0d0)
    (#.+stone-sword+ 12.0d0)
    ((#.+wooden-pickaxe+ #.+stone-pickaxe+) 6.0d0)
    (otherwise 4.0d0)))

(defstruct recipe
  ingredients                           ; alist item -> count
  result
  (result-count 1)
  name)

(defparameter *base-recipes*
  (list
   (make-recipe :name "Planks" :ingredients (list (cons +wood+ 1))
                :result +plank+ :result-count 4)
   (make-recipe :name "Sticks" :ingredients (list (cons +plank+ 2))
                :result +stick+ :result-count 4)
   (make-recipe :name "Wooden pickaxe"
                :ingredients (list (cons +plank+ 3) (cons +stick+ 2))
                :result +wooden-pickaxe+)
   (make-recipe :name "Wooden sword"
                :ingredients (list (cons +plank+ 2) (cons +stick+ 1))
                :result +wooden-sword+)
   (make-recipe :name "Stone pickaxe"
                :ingredients (list (cons +stone+ 3) (cons +stick+ 2))
                :result +stone-pickaxe+)
   (make-recipe :name "Stone sword"
                :ingredients (list (cons +stone+ 2) (cons +stick+ 1))
                :result +stone-sword+)
   (make-recipe :name "Torches"
                :ingredients (list (cons +stick+ 1) (cons +glow+ 1))
                :result +torch+ :result-count 4)
   (make-recipe :name "Bricks"
                :ingredients (list (cons +stone+ 2) (cons +dirt+ 2))
                :result +brick+ :result-count 4)
   (make-recipe :name "Glass"
                :ingredients (list (cons +sand+ 4))
                :result +glass+ :result-count 2)
   (make-recipe :name "Glow block"
                :ingredients (list (cons +torch+ 4))
                :result +glow+)))

(defun alchemy-recipe ()
  "The seed-invented transmutation of this world."
  (let* ((materials (list +dirt+ +sand+ +stone+ +wood+ +leaves+
                          +snow+ +plant+ +ice+ +deep-stone+))
         (seed (sub-seed *world-seed* +domain-pattern+))
         (from (nth (floor (* (hash-unit-4 seed 777 1 0)
                              (length materials)))
                    materials))
         (prizes (list +glow+ +brick+ +glass+ +plank+ +torch+
                       +stone+ +ice+))
         (to (nth (floor (* (hash-unit-4 seed 777 2 0)
                            (length prizes)))
                  prizes)))
    (when (= from to)
      (setf to (if (= to +glow+) +brick+ +glow+)))
    (make-recipe :name "Alchemy"
                 :ingredients (list (cons from 3))
                 :result to :result-count 2)))

(defun all-recipes ()
  (append *base-recipes* (list (alchemy-recipe))))

(defun print-alchemy-recipe ()
  (let ((r (alchemy-recipe)))
    (format t "~&Alchemy of this world: ~D ~A -> ~D ~A.~%"
            (cdr (first (recipe-ingredients r)))
            (item-name (car (first (recipe-ingredients r))))
            (recipe-result-count r)
            (item-name (recipe-result r)))))

(defun can-craft-p (player recipe)
  (every (lambda (ingredient)
           (>= (inventory-count (game-player-inventory player)
                                (car ingredient))
               (cdr ingredient)))
         (recipe-ingredients recipe)))

(defun inventory-remove (inventory item count)
  "Remove COUNT of ITEM across stacks.  Assumes enough is present."
  (dotimes (i +inventory-size+)
    (when (zerop count) (return))
    (let ((stack (aref inventory i)))
      (when (= (item-stack-item stack) item)
        (decf count (inventory-take-from-slot
                      inventory i (min count
                                        (item-stack-count stack)))))))
  count)

(defun craft (player recipe)
  "Craft RECIPE once: consume ingredients, add the result.
Returns T on success, NIL if ingredients are missing."
  (when (can-craft-p player recipe)
    (dolist (ingredient (recipe-ingredients recipe))
      (inventory-remove (game-player-inventory player)
                        (car ingredient) (cdr ingredient)))
    (inventory-add (game-player-inventory player)
                   (recipe-result recipe)
                   (recipe-result-count recipe))
    t))

(defun eat-selected (player)
  "Eat the selected item if it is food (a plant): +4 health."
  (let ((stack (selected-stack player)))
    (when (and (= (item-stack-item stack) +plant+)
               (< (game-player-health player) 20.0d0))
      (unless (game-player-creative player)
        (inventory-take-from-slot (game-player-inventory player)
                                  (game-player-selected-slot player)))
      (setf (game-player-health player)
            (min 20.0d0 (+ (game-player-health player) 4.0d0)))
      t)))
