declare module "*" with { type: "css" } {
    const content: CSSStyleSheet;
    export default content;
}

declare module "*" with { type: "text" } {
    const content: string;
    export default content;
}

declare module "*" with { type: "bytes" } {
    const content: Uint8Array;
    export default content;
}

declare module "*.json" with { type: "json" };
declare module "*.empty" with {}
declare module "*.semicolons" with { type: "text"; mode: "raw" } {}
declare module "*.newline" with {
    type: "text"
    mode: "raw"
} {}
declare module "*.quoted" with { "type": "text" } {}
