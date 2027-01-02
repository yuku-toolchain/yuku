import { describe, expect, test } from "bun:test";
import { readFileSync } from "node:fs";
import { Core, parse, type ParseOptions } from "yuku";

const script: ParseOptions = { sourceType: "script" };

function firstSpan(source: string) {
  const [first] = parse(source, script).diagnostics;
  expect(first, source).toBeDefined();
  return [first!.start, first!.end];
}

describe("diagnostics", () => {
  test("names the file in each diagnostic", () => {
    const { diagnostics } = parse(`let x: number = ;`, { path: "src/a.cts" });
    expect(diagnostics.map((d) => d.path)).toEqual(["src/a.cts"]);
    expect(parse(`let x = ;`).diagnostics[0]!.path).toBeNull();
  });

  test("a lexical diagnostic points at the cursor", () => {
    expect(firstSpan("let x = 0x_ab")).toEqual([10, 11]);
    expect(firstSpan("let x =   0x_ab")).toEqual([12, 13]);
    expect(firstSpan("0x_ab")).toEqual([2, 3]);
    expect(firstSpan("let x /* c */ = 0x_ab")).toEqual([18, 19]);
    expect(firstSpan("let x = 0b_1")).toEqual([10, 11]);
    expect(firstSpan("let x = 0o_7")).toEqual([10, 11]);
    expect(firstSpan("let x = 1__2")).toEqual([10, 11]);
    expect(firstSpan("let x = 3in")).toEqual([9, 10]);
    expect(firstSpan("let x = 1_;")).toEqual([9, 10]);
    expect(firstSpan("let x = 1._5")).toEqual([10, 11]);
    expect(firstSpan("let x = 1_")).toEqual([9, 10]);
    expect(firstSpan("let x = 0b1_")).toEqual([11, 12]);
    expect(firstSpan("let x = 1_e5")).toEqual([9, 10]);
    expect(firstSpan("let x = 1_.5")).toEqual([9, 10]);
    expect(firstSpan("let x = 1e5_")).toEqual([11, 12]);
  });

  test("a lexical diagnostic covers the whole character it stops at", () => {
    expect(firstSpan("const 😀 = 1")).toEqual([6, 8]);
    expect(firstSpan("const ·a = 1")).toEqual([6, 7]);
    expect(firstSpan("x = #😀")).toEqual([5, 7]);
  });

  test("a lexical diagnostic at the end of input is zero-width", () => {
    for (const [source, at] of [
      ["let x = 0b", 10],
      ["let x = 0x", 10],
      ["let x = 1e", 10],
      ["let x = 'abc", 12],
      ["let x = `abc", 12],
      ["let x = #", 9],
      ["let x /* c", 10],
      ["let x = 1; /* c", 15],
    ] as const) expect(firstSpan(source), source).toEqual([at, at]);
  });
});

describe("encoding", () => {
  test("bytes that are not UTF-8 read as U+FFFD and report where they start", () => {
    const bytes = new Uint8Array([0x61, 0x3d, 0x22, 0xc3, 0xa9, 0xff, 0x22, 0x3b]);
    const file = parse(bytes, { path: "a.js" });
    expect(file.source).toBe('a="é\uFFFD";');
    expect(file.diagnostics).toEqual([
      {
        severity: "error",
        message: "Invalid UTF-8 sequence",
        path: "a.js",
        start: 4,
        end: 5,
        labels: [],
        help: "Save the file as UTF-8",
      },
    ]);
  });

  test("every malformed sequence starts where Unicode's table 3-7 stops it", () => {
    const offsetOf = (bytes: number[]) => parse(new Uint8Array(bytes)).diagnostics[0]?.start;
    expect(offsetOf([0x61, 0xc0, 0x80])).toBe(1);
    expect(offsetOf([0xe0, 0x80, 0x80])).toBe(0);
    expect(offsetOf([0xed, 0xa0, 0x80])).toBe(0);
    expect(offsetOf([0xf4, 0x90, 0x80, 0x80])).toBe(0);
    expect(offsetOf([0x61, 0xf0, 0x9f, 0x98])).toBe(1);
    expect(offsetOf([0xf0, 0x9f, 0x98, 0x80, 0xf5])).toBe(2);
    expect(offsetOf([0xef, 0xbb, 0xbf, 0x61])).toBeUndefined();
  });
});

describe("nesting", () => {
  const message = "Code is nested too deeply to parse";
  const shipped = readFileSync(new URL("../../npm/wasm/yuku.wasm", import.meta.url));
  const wasm = new Core({ wasm: new WebAssembly.Module(shipped) });
  const bombs: [ParseOptions["lang"], string, string][] = [
    ["js", "", "("],
    ["js", "", "["],
    ["js", "x=", "{a:"],
    ["js", "", "`${"],
    ["js", "", "!"],
    ["js", "", "a?b:"],
    ["js", "", "a=>"],
    ["js", "", "f("],
    ["js", "", "new "],
    ["js", "x=", "class extends "],
    ["js", "", "{"],
    ["js", "", "if(a)"],
    ["js", "", "function f(){"],
    ["js", "let ", "["],
    ["js", "let ", "{a:"],
    ["ts", "", "("],
    ["ts", "", "<T>"],
    ["ts", "", "namespace a{"],
    ["ts", "type T=", "("],
    ["ts", "type T=", "["],
    ["ts", "type T=", "{a:"],
    ["ts", "type T=", "keyof "],
    ["ts", "type T=", "()=>"],
    ["ts", "type T=", "new()=>"],
    ["ts", "type T=", "({a"],
    ["ts", "type T=", "A<"],
    ["ts", "type T=", "A extends B?C:"],
    ["ts", "type T=", "A extends B?"],
    ["ts", "type T=", "A["],
    ["ts", "", "a<"],
    ["jsx", "", "<a>"],
    ["jsx", "", "<a b="],
    ["jsx", "", "<>{"],
  ];

  test.each(bombs)("%s %s%s stops at the same level in every build", (lang, head, opener) => {
    const source = head + opener.repeat(1000);
    const native = parse(source, { lang });
    expect(native.program.body).toEqual([]);
    expect(native.diagnostics.map((d) => d.message)).toEqual([message]);
    expect(parse(source, { lang, core: wasm }).diagnostics).toEqual(native.diagnostics);
  });

  test("code nests 256 levels", () => {
    const parens = (n: number) => `${"(".repeat(n)}1${")".repeat(n)}`;
    expect(parse(parens(254)).diagnostics).toEqual([]);
    expect(parse(parens(255)).diagnostics.map((d) => d.message)).toEqual([message]);
  });

  test("a speculation cannot read code too deep for it another way", () => {
    const nest = (n: number) => `${"(".repeat(n)}f<A<A>>(1)${")".repeat(n)}`;
    const parses = (n: number) => parse(nest(n), { lang: "ts" }).diagnostics.length === 0;
    const deepest = [...Array(256).keys()].findLast(parses)!;
    const call = parse(nest(deepest), { lang: "ts", preserveParens: false }).program.body[0] as any;
    expect(call.expression.typeArguments.params).toHaveLength(1);
    const deeper = parse(nest(deepest + 1), { lang: "ts" });
    expect(deeper.diagnostics.map((d) => d.message)).toEqual([message]);
  });
});
