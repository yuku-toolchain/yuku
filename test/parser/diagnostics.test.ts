import { describe, expect, test } from "bun:test";
import { readFileSync } from "node:fs";
import { Core, parse, print, Project, walk, type ParseOptions } from "yuku";

const script: ParseOptions = { sourceType: "script" };

function firstSpan(source: string) {
  const [first] = parse(source, script).diagnostics;
  expect(first, source).toBeDefined();
  return [first!.start, first!.end];
}

describe("path", () => {
  test("names the file in each diagnostic and sets lang and sourceType", () => {
    const { diagnostics } = parse(`let x: number = ;`, { path: "src/a.cts" });
    expect(diagnostics.map((d) => d.path)).toEqual(["src/a.cts"]);
    expect(parse(`let x = ;`).diagnostics[0]!.path).toBeNull();
    expect(parse(`return <div />;`, { path: "a.cjs" }).diagnostics).toHaveLength(1);
    expect(parse(`return 1;`, { path: "a.cjs" }).diagnostics).toEqual([]);
  });

  test("an unknown lang or sourceType throws", () => {
    // @ts-expect-error an invalid lang
    expect(() => parse(`x`, { lang: "typescript" })).toThrow("`lang` must be");
    // @ts-expect-error an invalid sourceType
    expect(() => parse(`x`, { sourceType: "esm" })).toThrow("`sourceType` must be");
  });
});

describe("diagnostics", () => {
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

  test("a source that is neither text nor bytes throws", () => {
    expect(() => parse(1 as never)).toThrow("`source` must be a string or UTF-8 bytes");
  });
});

describe("depth", () => {
  test("nested speculations stay fast as deep as the parser reads", () => {
    const nests = [
      ["a ? (x = ", ") : y => y"],
      ["a ? (b): T => ", " : c"],
      ["a ? async (x = ", ") : y => y"],
      ["a ? (r = { [(x = ", ")]: 0 }) : y => y"],
      ["a ? (r = { [(x = ", "): T => x]: 0 }) : y => y"],
      ["a ? (r = [(x = ", "): T => x]) : y => y"],
      ["a < { [(x = ", ")]: 0 } > b"],
      ["(a?.b<{ [(", ")]: 0 }>)"],
      ["(a?.b<{ [(", ")]: 0 }> c)"],
      ["(a<{ [(", ")]: 0 }>)"],
    ];
    const script = `
      const { parse } = await import("yuku");
      for (const [open, close] of ${JSON.stringify(nests)}) {
        const source = open.repeat(40) + "1" + close.repeat(40) + ";";
        const { diagnostics } = parse(source, { lang: "ts", sourceType: "script" });
        if (diagnostics.length > 0) throw new Error(open + diagnostics[0].message);
      }
    `;
    const run = Bun.spawnSync(["bun", "--eval", script], { timeout: 20_000 });
    expect(run.stderr.toString()).toBe("");
    expect(run.exitCode).toBe(0);
  });

  test("a chain of any depth decodes", () => {
    const source = "a" + ".b(/* c */ x)".repeat(1000);
    for (const attachComments of [false, true]) {
      let node: any = (parse(source, { attachComments }).program.body[0] as any).expression;
      let calls = 0;
      for (; node.type === "CallExpression"; node = node.callee.object) calls++;
      expect(calls).toBe(1000);
      expect(node.name).toBe("a");
    }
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

  const parens = (n: number) => `${"(".repeat(n)}1${")".repeat(n)}`;

  test("code nests 256 levels", () => {
    expect(parse(parens(254)).diagnostics).toEqual([]);
    expect(parse(parens(255)).diagnostics.map((d) => d.message)).toEqual([message]);
  });

  test("maxDepth accepts integers from 1 to 65535", () => {
    for (const maxDepth of [0, -1, 1.5, NaN, Infinity, 65536, 2 ** 32 + 1]) {
      expect(() => parse("x", { maxDepth })).toThrow(RangeError);
    }
    // @ts-expect-error a string must not be coerced to a number
    expect(() => parse("x", { maxDepth: "300" })).toThrow(RangeError);
    expect(parse(";", { maxDepth: 1 }).diagnostics).toEqual([]);
  });

  for (const core of [undefined, wasm]) {
    describe(core ? "WebAssembly" : "default core", () => {
      test("maxDepth applies per parse, including analysis and printing", () => {
        for (const maxDepth of [16, 256, 512]) {
          const source = parens(maxDepth - 2);
          const file = parse(source, { core, maxDepth });
          expect(print(file).code).toBe(source + ";");
          expect(file.diagnostics).toEqual([]);
          const deeper = parse(parens(maxDepth - 1), { core, maxDepth, analyze: true });
          expect(deeper.program.body).toEqual([]);
          expect(deeper.diagnostics.map((d) => d.message)).toEqual([message]);
        }
        expect(parse(parens(255), { core }).diagnostics.map((d) => d.message)).toEqual([message]);
      });

      const chains = [
        ["UnaryExpression", 8000, "!".repeat(8000) + "leaf;", 8002],
        ["AwaitExpression", 8000, "await ".repeat(8000) + "leaf;", 8002],
        ["AssignmentExpression", 3000, "a=".repeat(3000) + "leaf;", 3002],
        ["SpreadElement", 2500, "(" + "{...".repeat(2500) + "leaf" + "}".repeat(2500) + ");", 2503],
        ["BlockStatement", 4096, "{".repeat(4096) + "leaf;" + "}".repeat(4096), 4098],
        ["IfStatement", 4000, "if(a){".repeat(4000) + "leaf;" + "}".repeat(4000), 8002],
      ] as const;

      for (const [type, count, source, maxDepth] of chains) {
        test(`${type} chains count every level without consuming the call stack`, () => {
          const options = { core, analyze: true, tokens: true };
          const short = parse(source, { ...options, maxDepth: maxDepth - 1 });
          expect(short.diagnostics.map((d) => d.message)).toEqual([message]);
          expect(short.program.body).toEqual([]);
          expect(short.tokens.length).toBe(0);

          const file = parse(source, { ...options, maxDepth });
          expect(file.diagnostics).toEqual([]);
          let seen = 0;
          walk(file.program, {
            enter(node) {
              if (node.type === type) seen++;
            },
          });
          expect(seen).toBe(count);
          expect(file.references.at(-1)?.name).toBe("leaf");
        });
      }

      test("deep operands resume at the enclosing precedence and statement", () => {
        const sources = [
          "a=".repeat(300) + "{...x.y,k:!await f()}.k,z",
          "if(a){".repeat(140) + "b()}else c();d()" + "}".repeat(139),
        ];
        for (const source of sources) {
          const file = parse(source, { core, maxDepth: 512 });
          expect(file.diagnostics).toEqual([]);
          expect(print(file, { format: "compact" }).code).toBe(source);
        }
      });

      test("a syntax error in a deep block recovers at the next statement", () => {
        const source = "if(a){".repeat(140) + "const x = ;} else b(); c();" + "}".repeat(139);
        const file = parse(source, { core, maxDepth: 512, analyze: true });
        expect(file.diagnostics.map((d) => d.message)).toEqual(["Expected an expression, but found ';'"]);
        expect(file.references.slice(-2).map((r) => r.name)).toEqual(["b", "c"]);
      });

      test("a project can raise the limit for one file", () => {
        const project = new Project({ core });
        const source = "{".repeat(300) + "value;" + "}".repeat(300);
        const file = project.set("a.js", source, { maxDepth: 512, tokens: true });
        expect(file.diagnostics).toEqual([]);
        expect(file.references.map((r) => r.name)).toEqual(["value"]);
        expect(file.tokens.text(300)).toBe("value");
        expect(project.set("b.js", source).diagnostics.map((d) => d.message)).toEqual([message]);
      });

      test("a large maxDepth still stops safely and leaves the core usable", () => {
        const options = { core, maxDepth: 65535, analyze: true, tokens: true };
        const file = parse(parens(70000), options);
        expect(file.diagnostics.map((d) => d.message)).toEqual([message]);
        expect(file.program.body).toEqual([]);
        expect(file.tokens.length).toBe(0);
        expect(parse("x;", options).references[0]?.name).toBe("x");
      });
    });
  }

  test("a deep spread converted to a pattern respects the WebAssembly stack budget", () => {
    const source = "(" + "{...".repeat(50000) + "x" + "}".repeat(50000) + "=y)";
    const file = parse(source, { core: wasm, maxDepth: 65535 });
    expect(file.diagnostics.map((d) => d.message)).toEqual([message]);
    expect(parse("x", { core: wasm }).program.body).toHaveLength(1);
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

  test("ordinary nesting parses", () => {
    expect(parse("(".repeat(200) + "1" + ")".repeat(200)).diagnostics).toEqual([]);
  });
});
