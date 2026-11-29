import * as esbuild from "esbuild";
import * as fs from "node:fs";
import * as path from "node:path";
import { fileURLToPath } from "node:url";

const here = path.dirname(fileURLToPath(import.meta.url));
const webDir = path.resolve(here, "../web");

await esbuild.build({
  entryPoints: [path.join(here, "vendor_browser.mjs")],
  bundle: true,
  format: "iife",
  minify: true,
  target: ["es2020"],
  outfile: path.join(webDir, "automerge_vendor.js"),
});

const wasmSrc = path.join(
  here,
  "node_modules/@automerge/automerge/dist/mjs/wasm_bindgen_output/web/automerge_wasm_bg.wasm"
);
fs.copyFileSync(wasmSrc, path.join(webDir, "automerge.wasm"));
console.log("Built web/automerge_vendor.js + web/automerge.wasm");
