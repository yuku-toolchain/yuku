declare module "*.css" with { type: "css" } {
    const sheet: CSSStyleSheet;
    export default sheet;
}
declare module "*.json" with { type: "json" };
declare module "*.empty" with {} {}
declare module "*.semicolons" with { type: "text"; "mode": "raw"; } {}
declare module "*.lines"
with {
    type: "text"
    mode: "raw"
} {}
declare module "*.txt"
with (value) {}
