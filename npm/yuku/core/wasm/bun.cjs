// A literal require keeps the fallback in Bun bundles without loading it on the native path.
module.exports = () => require("./inline.js").default;
