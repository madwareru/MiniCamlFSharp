import { fileURLToPath } from "node:url";
import { build } from "esbuild";

await build({
    entryPoints: [fileURLToPath(new URL("./src/editor.js", import.meta.url))],
    outfile: fileURLToPath(new URL("../wwwroot/js/editor.bundle.js", import.meta.url)),
    bundle: true,
    format: "esm",
    platform: "browser",
    target: "es2020",
    minify: true,
    legalComments: "none",
});
