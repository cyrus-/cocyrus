// Bundles web/automerge_vendor.js + copies web/automerge.wasm using the generic
// builder from cycommon (vendor/cycommon/js), resolving npm packages from here.
import * as esbuild from "esbuild";
import * as fs from "node:fs";
import * as path from "node:path";
import { fileURLToPath, pathToFileURL } from "node:url";

const here = path.dirname(fileURLToPath(import.meta.url));
const cycommonJs = path.resolve(here, "../vendor/cycommon/js/build_vendor.mjs");
if (!fs.existsSync(cycommonJs)) {
  console.error("vendor/cycommon is missing: run `git submodule update --init`");
  process.exit(1);
}
const { buildBrowserVendor } = await import(pathToFileURL(cycommonJs).href);

await buildBrowserVendor({
  esbuild,
  nodeModules: path.join(here, "node_modules"),
  outDir: path.resolve(here, "../web"),
});
console.log("Built web/automerge_vendor.js + web/automerge.wasm");

const { buildMcpApps } = await import("./build_mcp_apps.mjs");
for (const { outHtml, bytes } of await buildMcpApps({ includeOutline: false })) {
  console.log(`Built ${path.relative(path.resolve(here, ".."), outHtml)} (${(bytes / 1024).toFixed(1)} KiB)`);
}
