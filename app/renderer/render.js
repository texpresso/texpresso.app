// Rendering XDV pages on a canvas: in OCaml, ocaml/src/render.ml (with
// xdv.ml, pdfobj.ml, pdfcode.ml, shading.ml, fonts.ml, images.ml...; built
// into ../ocaml.js by make -C ocaml), whose export this is.
//
//   const viewer = new XdvViewer(loadFile);
//   viewer.update(bytes);                      // possibly incomplete XDV
//   await viewer.renderPage(0, canvas, zoom);  // zoom 1 = 96 dpi
import '../ocaml.js';

export const { XdvViewer } = globalThis.texpresso_ocaml.render;
