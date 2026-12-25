# Minecraft Lisp

A 3D voxel game inspired by Minecraft, written in Common Lisp
(SBCL + SDL2 + OpenGL), with two twists:

* **No Y limit.** Chunks are 16×16×16 cubes generated on demand in every
  direction. Dig down forever through caves, lava pockets and deep
  strata, or fly up forever past floating islands. Coordinates stay
  precise at any altitude because vertices are drawn relative to the eye.
* **The seed is the DNA of the world.** One numeric seed deterministically
  derives not just terrain and biomes, but the colour palette, block
  patterns, flora density, sky-island density, and the physics laws
  (gravity, jump velocity, move speed). Each seed also invents its own
  mob species — name, colours, size, speed, aggression, flocking — and
  the structures scattered through the world: houses, towers, ruins
  and gates on the surface, shrines floating in the sky, vaults buried
  deep underground, each with seed-rolled dimensions, materials and
  decay. Trees too: each seed invents a tree species (canopy shape,
  height, glowing fruit), forests grow dense, deserts grow cacti and
  snowy biomes grow conifers. Every law can also be overridden by
  hand when creating a world.

## Mobile / web edition

`web/index.html` is a self-contained, touch-first port of the game
(seed genome, biomes, mobs, weather, hotbar, localStorage saves)
that runs in a phone browser — no install.  Open the file or serve
the folder with any static host.

## Running

You need SBCL, Quicklisp, SDL2 and OpenGL. On Guix:

```bash
guix install sbcl sdl2
```

Clone into Quicklisp's local projects and start:

```bash
git clone https://github.com/sinazaker1400/minecraft-lisp.git \
  ~/quicklisp/local-projects/minecraft-lisp
sbcl --load ~/quicklisp/setup.lisp \
     --eval '(ql:quickload :minecraft)' \
     --eval '(minecraft-3d:start-game "123456789")'
```

`start-game` takes an integer or numeric-string seed. To force individual
world laws regardless of the seed:

```lisp
(minecraft-3d:start-game "42" :genome-overrides '(:gravity 3.7d0
                                                  :palette-shift 120.0d0))
```

On startup the game prints the world's genome (terrain, climate,
palette, physics, mob parameters), the three species that live in
it — a ground grazer, a hunter and a flyer, each invented by the
seed — its tree species, and where the nearest structure stands.

## Controls

| Input | Action |
|---|---|
| WASD | Move |
| Mouse / arrow keys | Look |
| Space | Fly up / jump |
| Shift | Fly down |
| F | Toggle flying vs. gravity |
| T | Skip to sunrise |
| 1–9 / mouse wheel | Select hotbar slot |
| E | Inventory + crafting (click stacks to move, click a recipe to craft) |
| R | Eat selected plant (+4 health) |
| M | Mute / unmute procedural sound |
| C | Creative mode (full palette, placing does not consume) |
| Left click | Break block and collect its drop / hit mob |
| Right click | Place selected block (consumes one) |
| Esc | Quit |

## Architecture

Two ASDF systems in `minecraft.asd`:

* `:minecraft/core` — pure Common Lisp, no SDL/OpenGL:
  `seed.lisp` (deterministic 64-bit hashing, sub-seeds per subsystem,
  the world genome), `defs.lisp` (cubic chunks, world state, seed-driven
  palette/patterns), `world-generation.lisp` (terrain, climate/biomes,
  caves, lava, sky islands — a pure function of seed + coordinates, for
  any Y), `structures.lisp` (seed-placed houses, towers, ruins, gates,
  sky shrines and underground vaults, applied as block overrides while
  chunks generate so they cross chunk borders seamlessly),
  `trees.lisp` (seed-invented tree species, biome-aware placement),
  `lighting.lisp` (sky/block light flood fill, ambient occlusion, day
  cycle — day length and night brightness are genome laws),
  `inventory.lisp` (36 slots, stacking, drops, creative palette),
  `textures.lisp` (procedural 16x16 tile atlas painted from the seed:
  grass fringe, bark and rings, brick mortar, plank boards, lava
  crust, glass shine — no image files),
  `persistence.lisp` (saves store only the diff: block edits, player,
  inventory, time of day; autosave every 30s and on quit to
  `saves/seed-<seed>.lisp`, loaded automatically on start),
  `crafting.lisp` (planks, sticks, pickaxes, swords, torches, bricks,
  glass; stone needs a pickaxe to drop; each seed invents one alchemy
  transmutation),
  `sound.lisp` (procedural synthesis: break/place/hit/eat/craft
  effects, species voices, and a seed-chosen musical scale for
  ambient notes — no audio files),
  `weather.lisp` (rain, snow and dust storms driven by the genome's
  storminess and the local biome),
  `world-interaction.lisp` (voxel raycast, AABB physics using
  the genome's gravity), `mobs.lisp` (seed-invented species, spawning,
  wander/flock/flee/chase behaviour, combat).
* `:minecraft` — the playable game: `input.lisp`, `opengl-setup.lisp`,
  `rendering.lisp` (visible-face chunk meshes), `main.lisp` (event loop).

Hashing is a fixed SplitMix64 implementation, so the same seed produces
the same world on every run and every Lisp implementation.

## Tests

Headless core tests (no window needed), from the repo root:

```bash
sbcl --non-interactive --load tests/run-tests.lisp
```

## Status / roadmap

Working: infinite-Y cubic chunks, seed genome (terrain, biomes,
palette, patterns, flora, sky islands, physics), seed-invented mob
species with wander/flock/flee/chase behaviour and combat, seeded
structures (surface, sky and underground), seed-invented trees,
sky/block lighting with ambient occlusion and a day/night cycle
(sun, moon, dusk colours, blob shadows), inventory + hotbar HUD
with hearts and crosshair, procedural seed-painted textures, world persistence, crafting and tools, procedural sound, jungle/swamp/mesa/alpine/crystal-deep biomes
and weather, flying + gravity with
collision, break/place with raycast, visible-face meshing.

Next: multiplayer dreaming, or whatever Sina asks for
(player edits currently live only in loaded chunks).

## License

MIT — see [LICENSE](LICENSE).
