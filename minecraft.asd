;;;; Two systems:
;;;;   :minecraft/core -- seed/genome, chunks, generation, physics.
;;;;                      Pure Common Lisp, no SDL/OpenGL, testable headless.
;;;;   :minecraft      -- the playable game (SDL2 + OpenGL window).

(asdf:defsystem :minecraft/core
  :name "minecraft-core"
  :version "0.11.0"
  :author "Sina Zaker"
  :license "MIT"
  :description "Seed-driven infinite-Y voxel world core in Common Lisp"
  :serial t
  :components ((:file "package")
               (:file "seed")
               (:file "defs")
               (:file "world-generation")
               (:file "structures")
               (:file "trees")
               (:file "lighting")
               (:file "inventory")
               (:file "textures")
               (:file "persistence")
               (:file "crafting")
               (:file "sound")
               (:file "weather")
               (:file "world-interaction")
               (:file "mobs")))

(asdf:defsystem :minecraft
  :name "minecraft"
  :version "0.11.0"
  :author "Sina Zaker"
  :license "MIT"
  :description "A Minecraft-like 3D voxel game in Common Lisp"
  :depends-on (:minecraft/core
               :sdl2
               :cl-opengl)
  :serial t
  :components ((:file "audio")
               (:file "input")
               (:file "opengl-setup")
               (:file "rendering")
               (:file "main")))
