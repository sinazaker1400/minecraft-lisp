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
  structure density is already derived in the genome, ready for that
  system. Every law can also be overridden by hand when creating a world.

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
palette, physics, mob parameters) and the three species that live in
it: a ground grazer, a hunter and a flyer, each invented by the seed.

## Controls

| Input | Action |
|---|---|
| WASD | Move |
| Mouse / arrow keys | Look |
| Space | Fly up / jump |
| Shift | Fly down |
| F | Toggle flying vs. gravity |
| 1–8 | Select block to place |
| Left click | Break block / hit mob |
| Right click | Place block |
| Esc | Quit |

## Architecture

Two ASDF systems in `minecraft.asd`:

* `:minecraft/core` — pure Common Lisp, no SDL/OpenGL:
  `seed.lisp` (deterministic 64-bit hashing, sub-seeds per subsystem,
  the world genome), `defs.lisp` (cubic chunks, world state, seed-driven
  palette/patterns), `world-generation.lisp` (terrain, climate/biomes,
  caves, lava, sky islands — a pure function of seed + coordinates, for
  any Y), `world-interaction.lisp` (voxel raycast, AABB physics using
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
species with wander/flock/flee/chase behaviour and combat, flying +
gravity with collision, break/place with raycast, visible-face meshing.

Next: seeded structures, trees, textures, lighting, inventory, and
world persistence (player edits currently live only in loaded chunks).

## License

MIT — see [LICENSE](LICENSE).
