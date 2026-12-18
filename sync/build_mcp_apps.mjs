// Bundles self-contained single-file HTML MCP Apps for the cocyrus daemon.
import * as esbuild from "esbuild";
import * as fs from "node:fs";
import * as path from "node:path";
import { fileURLToPath } from "node:url";

const here = path.dirname(fileURLToPath(import.meta.url));

export async function buildMcpApps() {
  const entry = path.join(here, "mcp_apps", "email_draft.mjs");
  const cssPath = path.join(here, "mcp_apps", "email_draft.css");
  const outHtml = path.join(here, "mcp_email_draft.html");

  const result = await esbuild.build({
    entryPoints: [entry],
    bundle: true,
    format: "iife",
    target: ["es2022"],
    minify: true,
    write: false,
    nodePaths: [path.join(here, "node_modules")],
  });

  const jsCode = result.outputFiles[0].text.replace(/<\/script/gi, "<\\/script");
  const cssCode = fs
    .readFileSync(cssPath, "utf8")
    .replace(/<\/style/gi, "<\\/style");

  const html = `<!doctype html>
<html lang="en">
<head>
<meta charset="utf-8" />
<meta name="viewport" content="width=device-width, initial-scale=1" />
<title>Cocyrus Email Draft</title>
<style>
${cssCode}
</style>
</head>
<body>
<div id="root"></div>
<script>
${jsCode}
</script>
</body>
</html>
`;

  fs.writeFileSync(outHtml, html, "utf8");
  return { outHtml, bytes: Buffer.byteLength(html, "utf8") };
}

if (process.argv[1] && path.resolve(process.argv[1]) === fileURLToPath(import.meta.url)) {
  const { outHtml, bytes } = await buildMcpApps();
  console.log(`Built ${path.relative(process.cwd(), outHtml)} (${(bytes / 1024).toFixed(1)} KiB)`);
}
