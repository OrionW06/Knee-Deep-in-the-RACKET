# Knee-Deep-in-the-RACKET

A complete DOOM (1993) / Freedoom engine implemented in standard Racket with software 2.5D rendering, BSP traversal, WAD lump parsing, physics, and interactive GUI controls.

---

## Features

- **WAD File Loader (`wad.rkt`)**:
  - Parses IWAD and PWAD header formats, directory trees, and lump data.
  - Supports loading map level data: `THINGS`, `LINEDEFS`, `SIDEDEFS`, `VERTEXES`, `SEGS`, `SSECTORS`, `NODES`, and `SECTORS`.
  - Reads color palettes (`PLAYPAL`).

- **BSP Traversal Engine (`bsp.rkt`)**:
  - Binary Space Partitioning (BSP) tree traversal for front-to-back subsector rendering.
  - Precise point-on-side partition checks and node splitting logic.
  - Player 1 start point identification and angle extraction.

- **2.5D Software Renderer (`render.rkt`)**:
  - Front-to-back segment projection and occlusion clipping.
  - Step height calculation for multi-sector height differences and portals.
  - Floor, ceiling, and sky rendering per sector.
  - Light level shading per sector.
  - High performance direct ARGB 32-bit pixel buffer renderer exported to Racket GUI bitmaps.

- **Player Physics & Interactive GUI (`main.rkt`)**:
  - Player camera controls: forward/backward movement and turning.
  - Sector floor height detection.
  - Keyboard input handling (WASD and Arrow Keys).
  - Smooth animation frame loop using `racket/gui`.

---

## Engine Architecture

```
                 +-------------------+
                 |    WAD File       |
                 +---------+---------+
                           |
                           v
                 +-------------------+
                 |     wad.rkt       |
                 | (Binary WAD/Lumps)|
                 +---------+---------+
                           |
                           v
                 +-------------------+
                 |     bsp.rkt       |
                 |  (BSP Traversal)  |
                 +---------+---------+
                           |
                           v
                 +-------------------+
                 |    render.rkt     |
                 | (2.5D Raycasting) |
                 +---------+---------+
                           |
                           v
                 +-------------------+
                 |     main.rkt      |
                 | (GUI & Gameplay)  |
                 +-------------------+
```

---

## Prerequisites & Installation

To run Knee-Deep-in-the-RACKET, you need standard Racket installed on your system:

```bash
sudo apt-get install -y racket
```

---

## Quick Start & Usage

### Running the Game

Run the game with any DOOM or Freedoom WAD file:

```bash
racket main.rkt -w path/to/freedoom1.wad -m E1M1
```

If run without arguments, `main.rkt` defaults to loading `freedoom1.wad` map `E1M1`.

### Controls

- **W / Up Arrow**: Move Forward
- **S / Down Arrow**: Move Backward
- **A / Left Arrow**: Turn Left
- **D / Right Arrow**: Turn Right

---

## Running the Verification Test Suite

You can run the headless verification test suite to check WAD loading, map parsing, BSP traversal, and frame rendering:

```bash
xvfb-run racket test_engine.rkt
```

---

## License

This project is licensed under the MIT License. See `LICENSE` for details.
