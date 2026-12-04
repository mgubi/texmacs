// --pre-js of the node build with Chez (SCHEME=chez), after node-pre.js:
// the wasm32 heap images and compiled modules are in the boot directory of
// the build, out-chez/boot (chez-modules in the Makefile), not in
// TeXmacs/boot, where a native build of the same tree keeps its own; an
// explicit TEXMACS_BOOT_PATH is kept
Module['preRun'].push(function () {
  if (!ENV['TEXMACS_BOOT_PATH'])
    ENV['TEXMACS_BOOT_PATH'] = require('path').resolve(__dirname, '..', 'boot');
});
