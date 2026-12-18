// Headless smoke test: runs the WebAssembly build in Node with scripted mouse input,
// times the frames and writes screenshots as PPM files.
// usage: node tests/headless.mjs [outdir]
import fs from 'node:fs';

const out = process.argv[2] || '.';
const wasm = fs.readFileSync(new URL('../docs/fortress.wasm', import.meta.url));
const env = new Proxy({}, { get: (_, name) => (...a) => { throw new Error(`Fortran runtime error (${name} ${a})`); } });
const { instance } = await WebAssembly.instantiate(wasm, { env });
const F = instance.exports;

let t = 0;
const frame = (x, y, b = 0, w = 0) => { t += 16; F.fortress_frame(x, y, b, w, t, 13 * 60 + 37); };
const shot = (name) => {
  const px = new Uint8Array(F.memory.buffer, F.fortress_fb(), 800 * 600 * 4);
  const rgb = Buffer.alloc(800 * 600 * 3);
  for (let i = 0; i < 800 * 600; i++) { rgb[i * 3] = px[i * 4]; rgb[i * 3 + 1] = px[i * 4 + 1]; rgb[i * 3 + 2] = px[i * 4 + 2]; }
  fs.writeFileSync(`${out}/${name}.ppm`, Buffer.concat([Buffer.from('P6 800 600 255\n'), rgb]));
};

F.fortress_init(12345);
for (let i = 0; i < 80; i++) frame(400, 300);       // boot splash
shot('01-welcome');
frame(400 - 70 + 324 + 40, 300, 0);
// close the welcome window with its "Start" button (window at 150,130; client at 154,153)
frame(154 + 324 + 40, 153 + 62 + 10, 1); frame(154 + 324 + 40, 153 + 62 + 10, 0);
for (let i = 0; i < 60; i++) frame(300, 200);
shot('02-garden');

// paint sand, then water, on the canvas (canvas at 10,77)
const t0 = performance.now();
for (let i = 0; i < 40; i++) frame(100 + i * 4, 150, 1);
frame(260, 150, 0);
for (let i = 0; i < 200; i++) frame(300, 300);
const ms = (performance.now() - t0) / 241;
shot('03-painted');

// open the Simulation menu
frame(120, 33, 1); frame(120, 33, 0);
shot('04-menu');
frame(5, 5, 1); frame(5, 5, 0);
// Start menu
frame(20, 585, 1); frame(20, 585, 0);
shot('05-start');
frame(400, 300, 1); frame(400, 300, 0);
// Volcano scene via keyboard-free path: Scenes menu (6th title)
F.fortress_key(72);                                         // heat view
for (let i = 0; i < 30; i++) frame(300, 300);
shot('06-heat');
F.fortress_key(72);
// every scene via the Scenes menu, 400 frames each
for (let sc = 1; sc <= 6; sc++) {
  frame(186, 35, 1); frame(186, 35, 0);
  const iy = 47 + (sc - 1) * 18 + 9;
  frame(200, iy, 0); frame(200, iy, 1); frame(200, iy, 0);
  for (let i = 0; i < 400; i++) frame(700, 300);
  shot(`scene-${sc}`);
}
F.fortress_key(77); F.fortress_key(80);                          // Monitor + Properties windows
for (let i = 0; i < 30; i++) frame(400, 560);
shot('07-windows');
frame(20, 585, 1); frame(20, 585, 0);                  // Start > About
frame(60, 470, 0); frame(60, 470, 1); frame(60, 470, 0);
for (let i = 0; i < 5; i++) frame(400, 300);
shot('08-about');
F.fortress_key(27);
frame(20, 585, 1); frame(20, 585, 0);                  // Start > Shut Down
frame(60, 556, 0); frame(60, 556, 1); frame(60, 556, 0);
for (let i = 0; i < 5; i++) frame(400, 300);
shot('09-shutdown');
console.log(`avg frame ${ms.toFixed(2)} ms`);
