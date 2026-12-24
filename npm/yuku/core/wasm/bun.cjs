// Literal requires keep the fallback in Bun bundles without loading it on the native path.
module.exports = () => {
  const bytes = Buffer.from(require("./compressed.cjs"), "base64");
  const decompress = Bun.zstdDecompressSync ?? require("./fzstd.cjs").decompress;
  return new WebAssembly.Module(decompress(bytes));
};
