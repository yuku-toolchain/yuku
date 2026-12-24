import { readFileSync } from "node:fs";
import { createRequire } from "node:module";
import { dirname, join } from "node:path";
import { constants, zstdCompressSync } from "node:zlib";
import { defineConfig } from "tsdown";

const decoder = createRequire(import.meta.url).resolve("fzstd");

export default defineConfig({
  entry: {
    index: "index.ts",
    utils: "ast/utils.ts",
    "native/addons": "core/native/addons.ts",
    "native/none": "core/native/none.ts",
    "wasm/inline": "core/wasm/inline.ts",
    "wasm/import": "core/wasm/import.ts",
    "wasm/read": "core/wasm/read.ts",
  },
  outDir: "dist",
  copy: [
    { from: "core/wasm/bun.cjs", to: "dist/wasm" },
    // Older Bun versions lack zstdDecompressSync. Keep their decoder beside the payload.
    { from: decoder, to: "dist/wasm", rename: "fzstd.cjs" },
    { from: join(dirname(decoder), "../LICENSE"), to: "dist/wasm", rename: "fzstd.LICENSE" },
  ],
  clean: true,
  format: "esm",
  platform: "neutral",
  target: "es2020",
  hash: false,
  treeshake: true,
  loader: { ".wasm": "base64" },
  dts: { entry: ["index.ts", "ast/utils.ts"] },
  deps: { neverBundle: [/^#/, /^node:/] },
  outputOptions: { chunkFileNames: "shared/[name].js" },
  plugins: [
    {
      name: "compress-bun-wasm",
      buildStart() {
        const bytes = zstdCompressSync(readFileSync("../wasm/yuku.wasm"), {
          params: { [constants.ZSTD_c_compressionLevel]: 16 },
        });
        this.emitFile({
          type: "asset",
          fileName: "wasm/compressed.cjs",
          source: `module.exports = "${bytes.toString("base64")}";\n`,
        });
      },
    },
    {
      name: "keep-wasm-imports",
      resolveId: (id: string) => (id.endsWith(".wasm?module") ? { id, external: "absolute" } : null),
    },
  ],
});
