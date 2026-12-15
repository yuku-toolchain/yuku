import { expect, test } from "bun:test";
import { b, parse, type ParseOptions, print, type PrintOptions, type Program, walk } from "yuku";
import { is } from "yuku/utils";
import { astDiffPath, nodesOf } from "../ast-helpers-for-test";
import { deepChains, gen, INSTANTIATIONS, NON_NULL_CHAINS } from "./helpers";

test("array holes keep their elisions", () => {
  expect(
    gen(`const a = [, ,];\nconst b = [1, , 3];\nconst c = [1, 2, ,];\nconst d = [,];`),
  ).toMatchInlineSnapshot(`
      "const a = [, ,];
      const b = [1, , 3];
      const c = [1, 2, ,];
      const d = [,];"
    `);
});

test("directives are printed verbatim, not re-cooked", () => {
  expect(
    gen(
      String.raw`"\x75se strict";
function f() {
  "use asm";
}`,
    ),
  ).toMatchInlineSnapshot(`
  ""\\x75se strict";
  function f() {
    "use asm";
  }"
`);
});

test("every comment prints by default", () => {
  expect(gen(`// hi\nconst x = 1;`)).toMatchInlineSnapshot(`
    "// hi
    const x = 1;"
  `);
});

test("\"some\" drops a plain comment", () => {
  expect(gen(`// hi\nconst x = 1;`, { comments: "some" })).toMatchInlineSnapshot(`"const x = 1;"`);
});

test("a legal banner comment is kept", () => {
  expect(gen(`/*! ©2025 */\nconst x = 1;`)).toMatchInlineSnapshot(`
    "/*! ©2025 */
    const x = 1;"
  `);
});

test("a pure annotation is kept", () => {
  expect(gen(`const x = /*#__PURE__*/ foo();`)).toMatchInlineSnapshot(
    `"const x = /*#__PURE__*/ foo();"`,
  );
});

test("lone surrogates round-trip in string literals", () => {
  expect(
    gen(
      String.raw`const high = "\uD800";
const low = "\uDC00";
const mixed = "a\uD834b\uDD1Ec";`,
    ),
  ).toMatchInlineSnapshot(`
  "const high = "\\ud800";
  const low = "\\udc00";
  const mixed = "a\\ud834b\\udd1ec";"
`);
});

test("script-close sequences in strings stay literal", () => {
  expect(gen(`const a = "</script>";\nconst b = "<!-- c -->";`)).toMatchInlineSnapshot(`
    "const a = "</script>";
    const b = "<!-- c -->";"
  `);
});

test("template raw text is preserved", () => {
  expect(
    gen(
      "const a = `A\\t\\n`;\nconst b = `head${1}tail`;\nconst c = String.raw`\\d+\\n${2}`;",
    ),
  ).toMatchInlineSnapshot(`
      "const a = \`A\\t\\n\`;
      const b = \`head\${1}tail\`;
      const c = String.raw\`\\d+\\n\${2}\`;"
    `);
});

test("JSX text and attributes keep their raw text", () => {
  expect(
    gen(
      `const a = <a href="&amp;x" title='y' />;\nconst b = <b data-x={"&lt;"}>&lt;b&gt;</b>;`,
      {},
      "input.jsx",
    ),
  ).toMatchInlineSnapshot(`
      "const a = <a href="&amp;x" title='y' />;
      const b = <b data-x={"&lt;"}>&lt;b&gt;</b>;"
    `);
});

const LITERALS = [
  `"use client";`,
  `[1, 010, 08, 0x1_0, 1n, 0x10n, /a/ig, /b/ig, 'q'];`,
  `<a b="&amp;" c="&amp;">&copy;&#10;<i>old</i></a>;`,
].join("\n");
const LITERALS_OPTIONS = { path: "input.jsx", sourceType: "script" } as const;

function valuesOf(program: Program): unknown[] {
  const values: unknown[] = [];
  walk(program, {
    enter(node) {
      if (is.Directive(node)) values.push(node.directive);
      if (is.RegExpLiteral(node)) values.push(node.regex);
      else if (is.BigIntLiteral(node)) values.push(node.bigint);
      else if (node.type === "Literal" || node.type === "JSXText") values.push(node.value);
    },
  });
  return values;
}

test("an edited value wins over its stale raw lexeme", () => {
  const { program } = parse(LITERALS, LITERALS_OPTIONS);
  const [directive] = program.body.filter(is.Directive);
  directive!.directive = "use server";
  directive!.expression.value = "use server";
  const literals = nodesOf(program, "Literal");
  literals.filter(is.NumericLiteral)[0]!.value = 2;
  const [bigint] = literals.filter(is.BigIntLiteral);
  bigint!.value = 2n;
  bigint!.bigint = "2";
  const [first, second] = literals.filter(is.RegExpLiteral);
  first!.regex.pattern = "c";
  second!.regex.flags = "g";
  const attributes = nodesOf(program, "JSXAttribute").map((attribute) => attribute.value);
  attributes.filter(is.StringLiteral)[0]!.value = 'x "y"';
  nodesOf(program, "JSXText")[1]!.value = "a < b { c } & d";

  const { code } = print(program);
  expect(code).toMatchInlineSnapshot(`
    ""use server";
    [2, 010, 08, 0x1_0, 2n, 0x10n, /c/ig, /b/g, 'q'];
    <a b="x &#34;y&#34;" c="&amp;">&copy;&#10;<i>a &#60; b &#123; c &#125; &#38; d</i></a>;"
  `);
  expect(valuesOf(parse(code, LITERALS_OPTIONS).program)).toEqual(valuesOf(program));
});

test("a node without a raw lexeme prints from its value", () => {
  const { program } = parse(LITERALS, LITERALS_OPTIONS);
  walk(program, {
    enter(node) {
      if ("raw" in node) delete node.raw;
    },
  });

  const { code } = print(program);
  expect(code).toMatchInlineSnapshot(`
    ""use client";
    [1, 8, 8, 16, 1n, 16n, /a/gi, /b/gi, "q"];
    <a b="&#38;" c="&#38;">©
    <i>old</i></a>;"
  `);
  expect(valuesOf(parse(code, LITERALS_OPTIONS).program)).toEqual(valuesOf(program));
});

test("an empty regular expression pattern prints as an empty group", () => {
  const regexp = b.Literal({ value: null, regex: { pattern: "", flags: "g" } });
  expect(print(regexp).code).toBe("/(?:)/g");
});

test("an element before a subscript keeps its parentheses", () => {
  expect(gen("(<a />).b;\n(<a />)();\n(<></>)`t`;\n<a />.b;", {}, "input.jsx")).toMatchInlineSnapshot(`
    "(<a />).b;
    (<a />)();
    (<></>)\`t\`;
    (<a />).b;"
  `);
});

test("TS definite assignment assertions", () => {
  expect(gen(`let x!: number;\nclass C {\n  y!: string;\n}`)).toMatchInlineSnapshot(`
    "let x!: number;
    class C {
      y!: string;
    }"
  `);
});

test("qualified type queries round-trip through the AST", () => {
  const source = [
    "class A {",
    "  x = 1;",
    "  a = { b: 1 };",
    "  #x = { b: 1 };",
    "  f(foo: A) {",
    "    let a: typeof this.#x;",
    "    let b: typeof foo.#x;",
    "    let c: typeof foo.#x.b;",
    "    let d: typeof this.x;",
    "    let e: typeof foo.x;",
    "    let f: typeof foo.a.b;",
    "  }",
    "}",
  ].join("\n");
  const options = { lang: "ts" } as const;
  const file = parse(source, options);
  expect(file.diagnostics).toEqual([]);
  expect(() => file.reanalyze()).not.toThrow();
  const native = print(file);
  const printed = print(file.program);
  expect(printed.code).toBe(source);
  expect(printed.diagnostics).toEqual([]);
  expect(printed).toEqual(native);
  const reparsed = parse(printed.code, options);
  expect(reparsed.diagnostics).toEqual([]);
  expect(astDiffPath(file.program, reparsed.program)).toBeNull();
});

test("TS leading union and intersection operators", () => {
  expect(
    gen(
      `type A = | string;\ntype B = & number;\ntype C = string | number;\ntype D = A & B;`,
    ),
  ).toMatchInlineSnapshot(`
      "type A = | string;
      type B = & number;
      type C = string | number;
      type D = A & B;"
    `);
});

test("an empty type-only import keeps its braces", () => {
  const source = "import type {} from 'a';\nimport {} from 'b';\nexport type {} from 'c';";
  expect(gen(source)).toMatchInlineSnapshot(`
    "import type {} from 'a';
    import 'b';
    export type {} from 'c';"
  `);
  expect(gen(source, { format: "compact" })).toMatchInlineSnapshot(
    `"import type{} from'a';import'b';export type{} from'c'"`,
  );
});

test("an export default value keeps the parens that stop it reading as a declaration", () => {
  const source = [
    "export default (function () {})();",
    "export default (class {}).name;",
    "export default (async function () {})();",
    "export default (function f() {});",
    "export default { a: 1 };",
  ].join("\n");
  expect(gen(source, {}, "input.js", { preserveParens: false })).toMatchInlineSnapshot(`
    "export default (function() {})();
    export default (class {}).name;
    export default (async function() {})();
    export default (function f() {});
    export default { a: 1 };"
  `);
});

test("an async function as a new callee or class heritage prints without parens", () => {
  const source = [
    "new (async function () {})();",
    "class C extends (async function () {}) {}",
  ].join("\n");
  expect(gen(source, {}, "input.js", { preserveParens: false })).toMatchInlineSnapshot(`
    "new async function() {}();
    class C extends async function() {} {}"
  `);
});

test("an `in` inside a for-init arrow body or yield keeps its parens", () => {
  const source = [
    "for (let f = () => (a in b); ; );",
    "for (g = async (x) => (a in b); ; );",
    "function* h() {",
    "  for (let x = yield (a in b); ; );",
    "}",
  ].join("\n");
  expect(gen(source, {}, "input.js", { preserveParens: false })).toMatchInlineSnapshot(`
    "for (let f = () => (a in b);;) ;
    for (g = async (x) => (a in b);;) ;
    function* h() {
      for (let x = yield (a in b);;) ;
    }"
  `);
});

test("compact output keeps the trailing space of JSX text", () => {
  const source = `const a = <p>hello {name}</p>;\nconst b = <p>a <b /> c </p>;`;
  expect(gen(source, { format: "compact" }, "input.jsx")).toMatchInlineSnapshot(
    `"const a=<p>hello {name}</p>;const b=<p>a <b/> c </p>"`,
  );
});

test("an arrow's lone type parameter keeps a trailing comma", () => {
  expect(
    gen(`<T>(x: T) => x;\n<T = U>() => 0;\n<T extends U>() => 0;\nfunction f<T>() {}`),
  ).toMatchInlineSnapshot(`
    "<T,>(x: T) => x;
    <T = U,>() => 0;
    <T extends U>() => 0;
    function f<T>() {}"
  `);
});

test("compact output keeps a type argument closer apart from `>` and `=` operators", () => {
  expect(
    gen(`f<T> == x;\nx as A<T> > y;\nx as A<T> >= y;\na.b<T> === c;`, { format: "compact" }),
  ).toMatchInlineSnapshot(`"f<T> ==x;x as A<T> >y;x as A<T> >=y;a.b<T> ===c"`);
});

test("an instantiation expression keeps the parens that end its type arguments", () => {
  const parseOptions: ParseOptions = { lang: "ts", preserveParens: false };
  const layouts: PrintOptions[] = [{ format: "compact" }, { minify: true }];
  for (const source of INSTANTIATIONS) {
    expect(gen(source, {}, "input.ts", { preserveParens: false })).toBe(source);
    const { program } = parse(source, parseOptions);
    for (const options of layouts) {
      const code = print(program, options).code;
      const reparsed = parse(code, parseOptions);
      expect(reparsed.diagnostics, code).toEqual([]);
      expect(astDiffPath(program, reparsed.program), code).toBeNull();
      expect(print(reparsed.program, options).code, code).toBe(code);
    }
  }
});

test("casts in destructuring targets keep their parentheses", () => {
  const parseOptions: ParseOptions = { lang: "ts", preserveParens: false };
  const layouts: PrintOptions[] = [{}, { format: "compact" }, { minify: true }];
  const cases: [string, string][] = [];
  for (const cast of ["x as T", "x satisfies T", "<T>x"]) {
    cases.push(
      [`({ a: (${cast}) = c } = b);`, `({ a: (${cast}) = c } = b);`],
      [`([(${cast}) = c] = b);`, `[(${cast}) = c] = b;`],
      [`({ a: ${cast} } = b);`, `({ a: (${cast}) } = b);`],
      [`([${cast}] = b);`, `[(${cast})] = b;`],
    );
  }
  cases.push(["({ a: x = [y as T] } = b);", "({ a: x = [y as T] } = b);"]);
  for (const [source, expected] of cases) {
    const { program, diagnostics } = parse(source, parseOptions);
    expect(diagnostics, source).toEqual([]);
    expect(print(program).code, source).toBe(expected);
    for (const options of layouts) {
      const code = print(program, { ...options, comments: "all" }).code;
      const reparsed = parse(code, parseOptions);
      expect(reparsed.diagnostics, code).toEqual([]);
      expect(astDiffPath(program, reparsed.program), code).toBeNull();
    }
  }
});

test("non-null assertions preserve optional chain boundaries", () => {
    // compare ASTs without original parens across both sides of the chain boundary
    const parseOptions: ParseOptions = { lang: "ts", preserveParens: false };
    const layouts: PrintOptions[] = [{}, { format: "compact" }, { minify: true }];
    for (const source of NON_NULL_CHAINS) {
        const { program, diagnostics } = parse(source, parseOptions);
        expect(diagnostics, source).toEqual([]);
        expect(gen(source, {}, "input.ts", parseOptions)).toBe(source);
        for (const options of layouts) {
            const code = print(program, options).code;
            const reparsed = parse(code, parseOptions);
            expect(reparsed.diagnostics, code).toEqual([]);
            expect(astDiffPath(program, reparsed.program), code).toBeNull();
        }
    }
});

test("each switch case statement starts on its own line, and compact keeps them inline", () => {
  const source = [
    "switch (x) {",
    "  case 0: a();",
    "  case 1: b(); break;",
    "  case 2:",
    "  case 3: { c(); }",
    "  default: switch (y) { case 4: d(); }",
    "}",
  ].join("\n");
  expect(gen(source, {}, "input.js")).toMatchInlineSnapshot(`
    "switch (x) {
    case 0:
      a();
    case 1:
      b();
      break;
    case 2:
    case 3:
      {
        c();
      }
    default:
      switch (y) {
      case 4:
        d();
      }
    }"
  `);
  expect(gen(source, { format: "compact" }, "input.js")).toMatchInlineSnapshot(
    `"switch(x){case 0:a();case 1:b();break;case 2:case 3:{c()}default:switch(y){case 4:d()}}"`,
  );
});

test("chains past the recursion budget print as written", () => {
  for (const { source, lang } of deepChains()) {
    expect(gen(source, {}, `input.${lang}`)).toBe(source);
    expect(gen(source, {}, `input.${lang}`, { preserveParens: false })).toBe(source);
  }
});

test("a member of a bare integer keeps the space before its dot", () => {
  const source = "a = 1 .x; b = 1.0 .y; c = 0x1.z; d = 1..w; e = 1?.v;";
  expect(gen(source, {}, "input.js")).toMatchInlineSnapshot(`
    "a = 1 .x;
    b = 1.0.y;
    c = 0x1.z;
    d = 1..w;
    e = 1?.v;"
  `);
  expect(gen(source, { minify: true }, "input.js")).toMatchInlineSnapshot(
    `"a=1 .x;b=1 .y;c=0x1.z;d=1 .w;e=1?.v"`,
  );
});

test("line breaks in template text and JSDoc print as LF", () => {
  const source = "x = `a\r\nb\rc`;\r\n/**\r\n * doc\r\n */\r\nfunction f() {}\r\n";
  expect(gen(source, { comments: "all" }, "input.js")).toMatchInlineSnapshot(`
    "x = \`a
    b
    c\`;
    /**
     * doc
     */
    function f() {}"
  `);
});

test("decorators print on the side of `export` they were written on", () => {
  const source = [
    "@a export class A {}",
    "@b export default class B {}",
    "export @c class C {}",
    "export default @d class D {}",
  ].join("\n");
  expect(gen(source)).toMatchInlineSnapshot(`
    "@a
    export class A {}
    @b
    export default class B {}
    export @c
    class C {}
    export default @d
    class D {}"
  `);
  expect(gen(source, { format: "compact" })).toMatchInlineSnapshot(
    `"@a export class A{}@b export default class B{}export@c class C{}export default@d class D{}"`,
  );
});

test("a parameter's decorators stay on its line", () => {
  const source = [
    "class A {",
    "  constructor(@Inject() private a: A, @Optional() b?: B) {}",
    "  m(@d x, @e @f [y], @g { z } = {}, @h ...rest) {}",
    "  @m n() {}",
    "}",
  ].join("\n");
  expect(gen(source)).toMatchInlineSnapshot(`
    "class A {
      constructor(@Inject() private a: A, @Optional() b?: B) {}
      m(@d x, @e @f [y], @g { z } = {}, @h ...rest) {}
      @m
      n() {}
    }"
  `);
  expect(gen(source, { format: "compact" })).toMatchInlineSnapshot(
    `"class A{constructor(@Inject() private a:A,@Optional() b?:B){}m(@d x,@e@f[y],@g{z}={},@h...rest){}@m n(){}}"`,
  );
});

test("a hashbang is reprinted verbatim", () => {
  expect(gen("#!/usr/bin/env node --flag \nx;", { format: "compact" }, "input.js")).toBe(
    "#!/usr/bin/env node --flag \nx",
  );
});

test("a chain of any depth prints", () => {
  const chains: [ParseOptions["lang"], string][] = [
    ["js", `a${".b".repeat(100_000)}`],
    ["ts", `type T=A${"[]".repeat(100_000)}`],
    ["ts", `type T=A${"[K]".repeat(100_000)}`],
    ["ts", `type T=A${".B".repeat(100_000)}`],
    ["ts", `type T=A${"!".repeat(100_000)}`],
    ["jsx", `<a${".b".repeat(100_000)}/>`],
  ];
  for (const [lang, source] of chains) {
    expect(print(parse(source, { lang }), { format: "compact" }).code).toBe(source);
  }
});

test("nesting past the encoder's recursion prints", () => {
  const sources = [
    `x=${"{a:".repeat(200)}1${"}".repeat(200)}`,
    `x=${"[...".repeat(200)}a${"]".repeat(200)}`,
  ];
  for (const source of sources) {
    const printed = print(parse(source).program, { format: "compact" });
    expect(printed.diagnostics).toEqual([]);
    expect(printed.code.replace(/\s/g, "")).toBe(source);
  }
});

test("code nested as deeply as the parser reads prints", () => {
  const shapes: [ParseOptions["lang"], (n: number) => string][] = [
    ["ts", (n) => `type T=${"{a:".repeat(n)}A${"}".repeat(n)}`],
    ["ts", (n) => `type T=${"{m(a:".repeat(n)}A${"[]):void}".repeat(n)}`],
    ["jsx", (n) => `${"<a b=".repeat(n)}<c/>${"/>".repeat(n)}`],
  ];
  for (const [lang, nest] of shapes) {
    const parses = (n: number) => parse(nest(n), { lang }).diagnostics.length === 0;
    const deepest = [...Array(256).keys()].findLast(parses)!;
    expect(deepest).toBeGreaterThan(250);
    expect(print(parse(nest(deepest), { lang })).diagnostics).toEqual([]);
  }
});

test("a tree too deep to print is a diagnostic", () => {
  let node: any = { type: "Identifier", name: "a", start: 0, end: 1 };
  for (let i = 0; i < 300_000; i++) {
    node = { type: "ArrayExpression", elements: [node], start: 0, end: 1 };
  }
  expect(print(node).diagnostics.map((d) => d.message)).toContain(
    "Code is nested too deeply to print",
  );
});

test("a node containing itself throws", () => {
  const node: any = { type: "UnaryExpression", operator: "!", prefix: true, start: 0, end: 1 };
  node.argument = node;
  expect(() => print(node)).toThrow("A node cannot contain itself");
});

test("a tree the parser could not build is rejected", () => {
  const file = parse("a;");
  (file.program.body[0] as any).expression = { type: "Program", body: [], start: 0, end: 0 };
  expect(() => print(file)).toThrow();

  const rooted = parse("a;");
  Object.assign(rooted.program, { type: "EmptyStatement" });
  expect(() => rooted.reanalyze()).toThrow();
});
