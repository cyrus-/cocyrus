// Bundles self-contained single-file HTML MCP Apps for the cocyrus daemon.
import * as esbuild from "esbuild";
import * as fs from "node:fs";
import * as path from "node:path";
import { fileURLToPath } from "node:url";

const here = path.dirname(fileURLToPath(import.meta.url));
const repoRoot = path.resolve(here, "..");

function safeInlineJs(code) {
  return code.replace(/<\/script/gi, "<\\/script");
}

function safeInlineCss(code) {
  return code.replace(/<\/style/gi, "<\\/style");
}

async function bundleEntry(entryPath) {
  const result = await esbuild.build({
    entryPoints: [entryPath],
    bundle: true,
    format: "iife",
    target: ["es2022"],
    minify: true,
    write: false,
    nodePaths: [path.join(here, "node_modules")],
  });
  return result.outputFiles[0].text;
}

export async function buildEmailDraftApp() {
  const entry = path.join(here, "mcp_apps", "email_draft.mjs");
  const cssPath = path.join(here, "mcp_apps", "email_draft.css");
  const outHtml = path.join(here, "mcp_email_draft.html");

  const jsCode = safeInlineJs(await bundleEntry(entry));
  const cssCode = safeInlineCss(fs.readFileSync(cssPath, "utf8"));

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

export async function buildOutlineProposalApp() {
  const editorBcPath = path.join(here, "mcp_apps", "outline_editor.bc.js");
  if (!fs.existsSync(editorBcPath)) {
    throw new Error(
      `Missing ${editorBcPath} — run \`dune build\` before building the outline proposal MCP App.`
    );
  }
  const entry = path.join(here, "mcp_apps", "outline_proposal.mjs");
  const baseCssPath = path.join(repoRoot, "web", "styles.css");
  const overrideCssPath = path.join(here, "mcp_apps", "outline_proposal.css");
  const outHtml = path.join(here, "mcp_outline_proposal.html");

  const editorJs = safeInlineJs(fs.readFileSync(editorBcPath, "utf8"));
  const shellJs = safeInlineJs(await bundleEntry(entry));
  const baseCss = safeInlineCss(fs.readFileSync(baseCssPath, "utf8"));
  const overrideCss = safeInlineCss(fs.readFileSync(overrideCssPath, "utf8"));

  const html = `<!doctype html>
<html lang="en">
<head>
<meta charset="utf-8" />
<meta name="viewport" content="width=device-width, initial-scale=1" />
<title>Cocyrus Outline Proposal</title>
<style>
${baseCss}
${overrideCss}
</style>
</head>
<body>
<div id="root"></div>
<script>
${editorJs}
</script>
<script>
${shellJs}
</script>
</body>
</html>
`;

  fs.writeFileSync(outHtml, html, "utf8");
  return { outHtml, bytes: Buffer.byteLength(html, "utf8") };
}

export async function buildMcpApps({ includeOutline = true } = {}) {
  const results = [];
  results.push(await buildEmailDraftApp());
  if (includeOutline) {
    const editorBcPath = path.join(here, "mcp_apps", "outline_editor.bc.js");
    if (fs.existsSync(editorBcPath)) {
      results.push(await buildOutlineProposalApp());
    }
  }
  return results;
}

if (process.argv[1] && path.resolve(process.argv[1]) === fileURLToPath(import.meta.url)) {
  const results = await buildMcpApps({ includeOutline: true });
  for (const { outHtml, bytes } of results) {
    console.log(
      `Built ${path.relative(process.cwd(), outHtml)} (${(bytes / 1024).toFixed(1)} KiB)`
    );
  }
}
