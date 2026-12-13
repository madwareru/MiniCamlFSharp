import { fileURLToPath } from "node:url";
import { build } from "esbuild";

const shared = {
    bundle: true,
    format: "esm",
    platform: "browser",
    target: "es2020",
    minify: true,
    legalComments: "eof",
    banner: { js: "/*! @license Third-party notices: THIRD-PARTY-NOTICES.txt */" },
};

await build({
    ...shared,
    entryPoints: [fileURLToPath(new URL("./src/editor.js", import.meta.url))],
    outfile: fileURLToPath(new URL("../wwwroot/js/editor.bundle.js", import.meta.url)),
});

await build({
    ...shared,
    entryPoints: [fileURLToPath(new URL("./src/mermaid.js", import.meta.url))],
    outfile: fileURLToPath(new URL("../wwwroot/js/mermaid.bundle.js", import.meta.url)),
});
