# Particle Lab 95

A falling-sand physics sandbox with a Windows 95 desktop, written in **Fortran** and running in the browser as WebAssembly.

Every pixel on screen is drawn by Fortran: the particle physics, the windows, the title bars, the menus, the bitmap font, the icons, the mouse pointer and the "It's now safe to turn off your computer" screen. The JavaScript in `docs/index.html` is about 30 lines. It passes mouse and keyboard input in, copies Fortran's framebuffer onto a canvas, and stores save slots in `localStorage`.

**Play it:** open `docs/index.html` through any static web server, or the GitHub Pages site for this repository.

## What's in it

- **40 elements**: sand, water, lava, rock, oil, acid, nitro, C-4, gunpowder, fireworks, liquid nitrogen, mercury, plants, seeds, vines, clone, void, batteries and more. There are also 5 tools: eraser, heat, cool, push and picker.
- **Temperature for every particle.** Heat flows between neighbours by conductivity. Things melt, boil, freeze and condense at their own temperatures, with latent heat, so ice lasts and liquid nitrogen keeps freezing things.
- **Fire and explosions.** Fuels burn for their own time and leave ash or smoke. Explosives chain-react and fling debris.
- **Electricity.** Sparks travel along metal, salt water and mercury. Batteries pulse, and current heats wires and sets off C-4.
- **Life.** Plants drink water and grow, watered seeds sprout into stalks, and vines creep along walls.
- **Reverse gravity**, a heat-map view, four simulation speeds, and step-by-step mode.
- **Six scenes**: Volcano, Garden, Demolition, Circuit, Fire and Ice, and Fireworks Night.
- **A Win95-style desktop**: draggable windows with minimise and close buttons, a taskbar with a clock, a Start menu, drop-down menus, tooltips, a tip-of-the-day dialog, a System Monitor with live graphs, an element Properties sheet, a help window, and three save slots.

## Controls

| Input | Action |
|---|---|
| Left mouse | Paint the selected element |
| Right mouse | Erase |
| Mouse wheel, `[` `]` | Brush size |
| `Space` | Pause / resume |
| `.` | Step one frame |
| `H` | Heat map |
| `G` | Reverse gravity |
| `M` / `P` | System Monitor / Properties |
| `1`-`9`, `0` | Favourite elements, eraser |
| `F1` | Help |

## How it works

```
src/
  gfx.f90        framebuffer, colours, lines, circles, gradients, pixel art
  font.f90       hand-drawn 5x9 proportional bitmap font
  icons.f90      16x16 icons and UI glyphs as pixel-art strings
  elements.f90   the element table: density, conductivity, phase changes, fuels...
  sim.f90        the physics: movement, heat, fire, explosions, electricity, scenes
  ui.f90         immediate-mode Win95 widget toolkit: windows, buttons, menus, sliders
  app.f90        the desktop, the windows and the exported entry points
  lfrt.f90       memory allocator for the LFortran runtime, written in Fortran
  lfrt_str.f90   string assignment for the LFortran runtime, written in Fortran
```

The Fortran is compiled with [LFortran](https://lfortran.org)'s LLVM backend to `wasm32` object files, then linked with `wasm-ld`. LFortran normally relies on a C runtime for things like string assignment. There is no C library in the browser, so `lfrt.f90` and `lfrt_str.f90` provide those routines in Fortran: a size-class allocator over a static arena, and a byte-level string copy. The only functions the page has to provide are the three runtime error reporters, and those just throw.

The world is a 320 x 200 grid shown at 2x. Each tick updates every cell once, alternating the scan direction to avoid bias, and then runs a heat-diffusion pass. A full frame (simulation plus redrawing the whole 800 x 600 desktop) takes about 1.5 ms in Node.

## Build

You need LFortran and `wasm-ld`. Both are on conda-forge:

```sh
micromamba create -p ~/.local/share/fortran-wasm -c conda-forge lfortran lld wabt gfortran
export PATH=~/.local/share/fortran-wasm/bin:$PATH
./build.sh            # writes docs/particle95.wasm
```

## Tests

```sh
tests/run.sh
```

This builds the simulation natively with gfortran and runs physics checks: sand settles, oil floats, lava and water make rock and steam, liquid nitrogen freezes water, gunpowder chain-reacts, current reaches the end of a wire, seeds grow, fireworks burst, save and load round-trip, and more. It then runs the WebAssembly build headless in Node and writes screenshots to `build/shots/`.

## Publishing on GitHub Pages

The site is the `docs/` folder, built `particle95.wasm` included. In the repository settings, go to Pages and choose **Deploy from a branch**, branch `main`, folder `/docs`.

---

Not affiliated with Microsoft. "Windows 95" is mentioned only to describe the visual style.
