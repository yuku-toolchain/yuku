// Parsing and printing untouched source never encode a tree. Keep the
// require literal so Bun can include the encoder in standalone bundles.
let loaded;
export function encode(root, ts, keep, dialect) {
  loaded ??= require("./index.js").encode;
  return loaded(root, ts, keep, dialect);
}
