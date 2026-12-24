export default () => {
  const bytes = Buffer.from(require("./compressed.js").default, "base64");
  const decompress = Bun.zstdDecompressSync ?? require("./fzstd.cjs").decompress;
  return new WebAssembly.Module(decompress(bytes));
};
