import { createRequire } from "node:module";

// Only Node's module-sync condition selects this loader. Older versions
// import the ESM encoder directly so printing stays synchronous.
let loaded;
export function encode(root, ts, keep, dialect) {
  loaded ??= createRequire(import.meta.url)("./index.js").encode;
  return loaded(root, ts, keep, dialect);
}
