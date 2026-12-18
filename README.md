# Fortress

A falling-sand physics toy with a Windows 95 desktop, written in Fortran and running in your browser as WebAssembly.

Paint sand, water, lava, C-4, fireworks, seeds and 30-odd other elements, then watch them burn, melt, freeze, grow and explode. Every pixel on screen comes from Fortran: the physics, the windows, the menus, the font and the mouse pointer. The JavaScript is about 30 lines. It just copies the pixels to a canvas.

## Run it

Serve the `docs/` folder with any static server, for example `python3 -m http.server -d docs`.

## Build it

```sh
micromamba create -p ~/.local/share/fortran-wasm -c conda-forge lfortran lld wabt gfortran
export PATH=~/.local/share/fortran-wasm/bin:$PATH
./build.sh       # compiles src/*.f90 to docs/fortress.wasm with LFortran
tests/run.sh     # physics tests (gfortran) and a headless run in Node
```

Fun fact: LFortran normally needs a C runtime, and browsers don't have one, so `src/lfrt*.f90` reimplements the bits it needs in Fortran.
