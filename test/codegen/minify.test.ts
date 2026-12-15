import { expect, test } from "bun:test";
import { parse, type ParseOptions, print } from "yuku";
import { gen } from "./helpers";

const MINIFY = { minify: true } as const;

test("keeps a legal banner and a pure annotation", () => {
  expect(gen(`/*! ©2025 */\nconst x = /*#__PURE__*/ make();`, MINIFY))
    .toMatchInlineSnapshot(`
      "/*! ©2025 */
      const x=/*#__PURE__*/make()"
    `);
});

test("shortens numbers to their shortest form", () => {
  expect(
    gen(
      `const a = 1000000000000000000000;
const b = 0.0001;
const c = 1500000;
const d = 123400000;
const e = 0.5;
const f = 1000;
const g = 1234.5;`,
      MINIFY,
    ),
  ).toMatchInlineSnapshot(
    `"const a=1e21;const b=1e-4;const c=15e5;const d=1234e5;const e=.5;const f=1e3;const g=1234.5"`,
  );
});

test("escapes script-close sequences in strings and untagged templates", () => {
  const source = [
    'const a = "</script>";',
    'const b = "<!-- c -->";',
    "const c = `</script>${1}<!-- -->`;",
    'const d = "x-->y";',
  ].join("\n");
  expect(gen(source, MINIFY)).toMatchInlineSnapshot(
    `"const a="<\\/script>";const b="<\\!-- c --\\>";const c=\`<\\/script>\${1}<\\!-- --\\>\`;const d="x--\\>y""`,
  );
});

test("keeps tagged template raw text", () => {
  expect(gen("tag`</script>${`</script>`}`;", MINIFY)).toMatchInlineSnapshot(
    `"tag\`</script>\${\`<\\/script>\`}\`"`,
  );
});

test("rewrites only where the meaning is preserved", () => {
  expect(
    gen(
      `function f(undefined) { return undefined; }
const o = { undefined, Infinity, ["__proto__"]: a, "__proto__": b, "$ref": 1, ["_p"]: 2 };
export { undefined };
obj["_x"]; obj["$y"];
b = 010; c = 08;
const t = String.raw\`a\\nb\\x41\`; tag\`\\unicode\`;`,
      MINIFY,
      "input.js",
    ),
  ).toMatchInlineSnapshot(
    `"function f(undefined){return undefined}const o={undefined,Infinity,["__proto__"]:a,__proto__:b,$ref:1,_p:2};export{undefined};obj._x;obj.$y;b=010;c=08;const t=String.raw\`a\\nb\\x41\`;tag\`\\unicode\`"`,
  );
});

test("ambient boolean initializers stay literal", () => {
  const options: ParseOptions = { lang: "ts", preserveParens: false };
  const source = [
    "declare namespace N { export const x = false; namespace Inner { const y = true; } }",
    'declare module "m" { export const x = false; }',
    "namespace R { export const x = false; export const y = true; }",
    "declare const x = false, y = true;",
    "declare class C { readonly x = true; readonly y = false; }",
    "declare global { const g = true; }",
    "export const a = true, b = false;",
    "const p = (true).toString();",
    "const q = true ** 2;",
  ].join("\n");
  const parsed = parse(source, options);
  expect(parsed.diagnostics).toEqual([]);
  const { code } = print(parsed.program, MINIFY);
  expect(code).toMatchInlineSnapshot(
    `"declare namespace N{export const x=false;namespace Inner{const y=true}}declare module"m"{export const x=false}namespace R{export const x=!1;export const y=!0}declare const x=false,y=true;declare class C{readonly x=true;readonly y=false}declare global{const g=true}export const a=!0,b=!1;const p=(!0).toString();const q=(!0)**2"`,
  );
  const reparsed = parse(code, options);
  expect(reparsed.diagnostics).toEqual([]);
  expect(print(reparsed.program, MINIFY).code).toBe(code);

  const declaration = parse("export const x = false, y = true;", { lang: "dts" });
  expect(declaration.diagnostics).toEqual([]);
  const declarationCode = print(declaration, MINIFY).code;
  expect(declarationCode).toBe("export const x=false,y=true");
  const reparsedDeclaration = parse(declarationCode, { lang: "dts" });
  expect(reparsedDeclaration.diagnostics).toEqual([]);
  expect(print(reparsedDeclaration, MINIFY).code).toBe(declarationCode);

  const wrappedOptions: ParseOptions = { lang: "ts" };
  const wrappedSource = [
    "declare const x = (false);",
    "declare const y = false as const;",
    "declare const z = false satisfies boolean;",
    "declare class C { readonly x = (true); }",
    "const r = (false);",
    "const s = false as boolean;",
    "const t = false satisfies boolean;",
    "class D { x = (true); }",
  ].join("\n");
  const wrapped = parse(wrappedSource, wrappedOptions);
  expect(wrapped.diagnostics).toEqual([]);
  const { code: wrappedCode } = print(wrapped.program, MINIFY);
  expect(wrappedCode).toMatchInlineSnapshot(
    `"declare const x=(false);declare const y=false as const;declare const z=false satisfies boolean;declare class C{readonly x=(true)}const r=(!1);const s=!1 as boolean;const t=!1 satisfies boolean;class D{x=(!0)}"`,
  );
  const reparsedWrapped = parse(wrappedCode, wrappedOptions);
  expect(reparsedWrapped.diagnostics).toEqual([]);
  expect(print(reparsedWrapped.program, MINIFY).code).toBe(wrappedCode);
});

test("keeps banner comments around a leading semicolon", () => {
  expect(gen(`const x = 1; /*! keep */\nfoo();\na();\n/*! banner */\nb();`, MINIFY))
    .toMatchInlineSnapshot(`
      "const x=1;/*! keep */foo();a();
      /*! banner */
      b()"
    `);
});

test("a string literal keeps its trailing space in compact output", () => {
  expect(gen(`throw new RangeError("token index " + i + " is out of range");`, MINIFY))
    .toMatchInlineSnapshot(`"throw new RangeError("token index "+i+" is out of range")"`);
});

test("template text keeps a space before an interpolation and the closing backtick", () => {
  expect(gen("const s = `a ${b} c `;", MINIFY)).toMatchInlineSnapshot(
    '"const s=`a ${b} c `"',
  );
});

test("a regex pattern ending in a space keeps it before the closing slash", () => {
  expect(gen("const r = /a /g;", MINIFY)).toMatchInlineSnapshot('"const r=/a /g"');
});
