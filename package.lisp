(defpackage :minecraft-3d
  (:use :cl)
  (:export
   ;; Seed / world genome
   #:parse-seed
   #:make-genome-from-seed
   #:world-genome
   #:genome-seed #:genome-version
   #:genome-terrain-amplitude #:genome-terrain-scale #:genome-sea-level
   #:genome-cave-threshold #:genome-temperature-offset #:genome-humidity-offset
   #:genome-palette-shift #:genome-pattern-scale #:genome-pattern-contrast
   #:genome-gravity #:genome-jump-velocity #:genome-move-speed
   #:genome-mob-speed #:genome-mob-aggression #:genome-mob-flocking
   #:genome-structure-density #:genome-flora-density
   #:genome-day-length #:genome-night-brightness #:genome-storminess
   #:genome-sky-island-density
   #:print-genome
   ;; World / chunks
   #:+chunk-size+
   #:+air+ #:+grass+ #:+dirt+ #:+stone+ #:+sand+ #:+water+ #:+wood+
   #:+leaves+ #:+snow+ #:+lava+ #:+deep-stone+ #:+ice+ #:+plant+
   #:+plank+ #:+brick+ #:+glass+ #:+glow+ #:+torch+
   #:*world* #:*world-seed* #:*genome* #:*chunk-radius*
   #:reset-world
   #:chunk #:make-chunk #:chunk-x #:chunk-y #:chunk-z #:chunk-blocks
   #:chunk-mesh #:chunk-display-list #:chunk-needs-update
   #:chunk-sky-light #:chunk-block-light
   #:world->chunk-coord #:world->local
   #:find-chunk #:get-or-create-chunk #:generate-chunk
   #:get-block #:set-block #:solid-block-p #:block-name #:get-block-color
   #:ensure-chunks-around
   ;; Generation
   #:terrain-height #:temperature-at #:humidity-at #:biome-at #:block-at
   ;; Structures
   #:world-structure #:structure-kind #:structure-x #:structure-y #:structure-z
   #:structure-half-width #:structure-half-depth #:structure-height
   #:structure-wall #:structure-accent #:structure-roof #:structure-floor
   #:structure-decay #:structure-door-side
   #:structure-in-cell #:structures-overlapping #:nearest-structure
   #:structure-block #:structure-block-at
   ;; Trees
   #:tree-species #:tree-species-shape #:tree-species-min-height
   #:tree-species-max-height #:tree-species-radius
   #:tree-species-fruitiness #:tree-species-trunk
   #:world-tree-species #:print-tree-species
   #:world-tree #:tree-x #:tree-y #:tree-z #:tree-height #:tree-radius
   #:tree-shape #:tree-biome #:tree-trunk
   #:tree-in-cell #:trees-overlapping #:tree-block #:tree-block-at
   ;; Lighting / day cycle
   #:*time-of-day* #:daylight-brightness #:advance-time #:sun-direction
   #:block-opacity #:block-emission #:get-light #:compute-chunk-lighting
   #:light-brightness #:vertex-ao #:ao-brightness
   ;; Inventory / hotbar
   #:+inventory-size+ #:+hotbar-size+ #:+max-stack+
   #:item-stack #:item-stack-item #:item-stack-count #:slot-empty-p
   #:make-inventory #:inventory-slot #:inventory-add #:inventory-count
   #:inventory-take-from-slot #:inventory-click-slot #:block-drop
   #:give-starting-kit #:fill-creative-hotbar #:selected-stack
   #:player-place-selected #:player-break-block
   ;; Procedural textures
   #:+tile-size+ #:block-tile #:tile-pixel #:make-texture-atlas #:tile-uv
   ;; Persistence
   #:save-world #:load-world #:default-save-path #:edit-count
   ;; Crafting
   #:+stick+ #:+wooden-pickaxe+ #:+wooden-sword+ #:+stone-pickaxe+
   #:+stone-sword+ #:item-name #:placeable-item-p #:pickaxe-p
   #:item-attack-damage #:recipe #:recipe-ingredients #:recipe-result
   #:recipe-result-count #:recipe-name #:all-recipes #:alchemy-recipe
   #:print-alchemy-recipe #:can-craft-p #:craft #:eat-selected
   ;; Procedural sound
   #:+sample-rate+ #:synthesize #:seed-scale #:scale-note
   #:species-voice-pitch
   ;; Weather
   #:*weather* #:*weather-intensity* #:reset-weather #:update-weather
   #:precipitation-kind #:weather-dim
   #:*world-edits* #:*genome-overrides*
   ;; Player / interaction
   #:game-player #:make-game-player
   #:game-player-x #:game-player-y #:game-player-z
   #:game-player-rot-x #:game-player-rot-y
   #:game-player-vel-x #:game-player-vel-y #:game-player-vel-z
   #:game-player-on-ground #:game-player-flying #:game-player-health
   #:game-player-selected-block #:game-player-inventory
   #:game-player-selected-slot #:game-player-creative
   #:player-eye-position #:player-forward
   #:break-block #:place-block #:raycast-from-player
   #:collides-at-p #:update-player-physics
   ;; Mobs
   #:mob-species #:mob-species-id #:mob-species-name #:mob-species-hue
   #:mob-species-accent-hue #:mob-species-size #:mob-species-speed
   #:mob-species-aggression #:mob-species-flocking #:mob-species-flying-p
   #:mob-species-health #:mob-species-damage #:mob-species-pattern
   #:world-species #:print-species
   #:mob #:mob-id #:mob-species #:mob-x #:mob-y #:mob-z #:mob-yaw
   #:mob-health #:mob-on-ground #:mob-hurt-timer
   #:*mobs* #:clear-mobs #:spawn-mob #:ensure-mobs-around
   #:mob-wish-direction #:update-mobs #:pick-mob #:damage-mob
   ;; Application (defined by the :minecraft system, not :minecraft/core)
   #:start-game #:*game-player* #:*running*))
