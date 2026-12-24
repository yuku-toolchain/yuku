import { afterAll, describe, expect, test } from "bun:test";
import { existsSync, mkdtempSync, readFileSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { fileURLToPath, pathToFileURL } from "node:url";
import { Core, parse, print, type ParseOptions, type SourceFile } from "yuku";
import { astDiffPath } from "../ast-helpers-for-test";
import { corpusAndProjectFiles, corpusPresent, forEachCorpusFile } from "../corpus";

const packages = new URL("../../npm/", import.meta.url);
const addon = `${process.platform}-${process.arch}/yuku.node`;
const shipsAddon = existsSync(new URL(addon, packages));
const wasm = new WebAssembly.Module(readFileSync(new URL("wasm/yuku.wasm", packages)));
const core = new Core({ wasm });
const root = fileURLToPath(new URL("../..", import.meta.url));
const SAMPLE_MAX = 8;
const ANALYZE_EVERY = 8;

function child(script: string): string {
  const run = Bun.spawnSync(["bun", "--eval", script], { cwd: root });
  expect(run.stderr.toString()).toBe("");
  return run.stdout.toString();
}

function summary(file: SourceFile, options: ParseOptions): unknown {
  return {
    unread: [print(file).code, print(file, { minify: true, sourceMap: true }).map],
    program: file.program,
    comments: file.comments,
    diagnostics: file.diagnostics,
    tokens: options.tokens === true ? tokensOf(file) : null,
    semantic: options.analyze === true ? semanticOf(file) : null,
    printed: [print(file).code, print(file, { minify: true, sourceMap: true }).map],
    analyzed: options.analyze === true ? (file.reanalyze(), semanticOf(file)) : null,
  };
}

function tokensOf(file: SourceFile): [number, number, number, string][] {
  const out: [number, number, number, string][] = [];
  const { tokens } = file;
  for (let i = 0; i < tokens.length; i++) {
    out.push([tokens.kind(i), tokens.start(i), tokens.end(i), tokens.text(i)]);
  }
  return out;
}

function semanticOf(file: SourceFile): unknown {
  return {
    scopes: file.scopes.map((scope) => [scope.kind, scope.node.start, scope.parent?.id ?? -1]),
    bindings: file.bindings.map((binding) => [binding.name, binding.flags, binding.scope.id]),
    references: file.references.map((reference) => [
      reference.name,
      reference.node.start,
      reference.binding?.id ?? -1,
      reference.isWrite,
    ]),
    imports: file.imports.map((entry) => [entry.kind, entry.name, entry.specifier]),
    exports: file.exports.map((entry) => [entry.kind, entry.name, entry.specifier]),
  };
}

function agrees(source: string, options: ParseOptions): string | null {
  const native = summary(parse(source, options), options);
  const fallback = summary(parse(source, { ...options, core }), options);
  return astDiffPath(native, fallback, "result");
}

describe.skipIf(!shipsAddon)("the Node-API addon", () => {
  test("a malformed call throws", () => {
    const raw = require(fileURLToPath(new URL(addon, packages)));
    expect(() => raw.parse("a;")).toThrow("Node-API");
    expect(() => raw.parse("a;", 0xffff_ffff)).toThrow("malformed");
  });

  test("loads for this platform and parses in place of WebAssembly", () => {
    const output = child(`
      const dlopen = process.dlopen;
      const paths = [];
      const calls = [];
      process.dlopen = function (module, path, ...rest) {
        paths.push(path);
        dlopen.call(this, module, path, ...rest);
        module.exports = Object.fromEntries(
          Object.entries(module.exports).map(([name, entry]) => [
            name,
            (...args) => (calls.push(name), entry(...args)),
          ]),
        );
      };
      const { parse, print } = await import("yuku");
      parse("a;").program;
      const file = parse("let b;", { analyze: true });
      file.scopes;
      print(file);
      file.reanalyze();
      print(file);
      const inline = require.resolve("./npm/yuku/dist/wasm/inline.js");
      const compressed = require.resolve("./npm/yuku/dist/wasm/compressed.cjs");
      const loaded = inline in require.cache || compressed in require.cache;
      console.log(JSON.stringify({ paths, calls, loaded }));
    `);
    const { paths, calls, loaded } = JSON.parse(output) as {
      paths: string[];
      calls: string[];
      loaded: boolean;
    };
    expect(loaded).toBe(false);
    expect(paths).toHaveLength(1);
    expect(paths[0]!.replaceAll("\\", "/").endsWith(addon)).toBe(true);
    expect(calls).toEqual(["parse", "analyze", "printSource", "analyzeTree", "printTree"]);
  });

  test("agrees with WebAssembly under every option", () => {
    const sources = [
      "const café = '☕'; // ünïcödé\nlet 😀x = `𝒳${café}`, re = /é+/u;",
      "/* 中文 */ import { 名 as n } from './模块'; export { n as 名前 };",
      `const lone = "${String.fromCharCode(0xd800)}", after = lone;`,
      "const a = <p title='ü'>Grüße {a} 👋</p>;",
      "let é = ;",
      "let a = 1; let a = 2; with (a) {}",
      "function f<T>(this: Window, x?: T): asserts x is T { return (x as any)!; }",
      "",
    ];
    const variants: ParseOptions[] = [
      { lang: "tsx" },
      { lang: "tsx", tokens: true, attachComments: true },
      { lang: "tsx", analyze: true, semanticErrors: true },
      { lang: "jsx", sourceType: "script", preserveParens: false },
      { lang: "ts", sourceType: "commonjs", analyze: true, tokens: true },
    ];
    for (const source of sources) {
      for (const options of variants) expect(agrees(source, options)).toBeNull();
    }
  });
});

test("only runtimes with the node condition load an addon, each from its own package", () => {
  const yuku = new URL("yuku/", packages);
  const manifest = JSON.parse(readFileSync(new URL("package.json", yuku), "utf8"));
  const loaders = manifest.imports["#native"];
  expect(Object.keys(loaders)).toEqual(["node", "default"]);
  const loader = readFileSync(new URL(loaders.node, yuku), "utf8");
  expect(readFileSync(new URL(loaders.default, yuku), "utf8")).not.toContain("@yuku-toolchain");
  const calls = loader.matchAll(/addon\("([a-z0-9]+-[a-z0-9]+)"\)/g);
  const platforms = [...calls].map((match) => match[1]!);
  expect(platforms).toHaveLength(6);
  const dependencies = platforms.map((platform) => `@yuku-toolchain/${platform}`);
  expect(Object.keys(manifest.optionalDependencies)).toEqual(dependencies);
  for (const platform of platforms) {
    const [os, cpu] = platform.split("-");
    const path = new URL(`${platform}/package.json`, packages);
    const { name, ...fields } = JSON.parse(readFileSync(path, "utf8"));
    expect(fields).toMatchObject({ version: manifest.version, os: [os], cpu: [cpu] });
    expect(manifest.optionalDependencies[name]).toBe(manifest.version);
  }
});

function checkFallback(entry: string, legacy = false): void {
  const output = child(`
    process.dlopen = () => {
      throw new Error("native addons are not supported here");
    };
    const decompress = Bun.zstdDecompressSync;
    let inflations = 0;
    Bun.zstdDecompressSync = ${legacy} ? undefined : (bytes) => {
      inflations++;
      return decompress(bytes);
    };
    let compiled = 0;
    WebAssembly.Module = new Proxy(WebAssembly.Module, {
      construct(target, args) {
        compiled++;
        return Reflect.construct(target, args);
      },
    });
    const { parse } = await import(${JSON.stringify(entry)});
    const before = [compiled, inflations];
    const file = parse("let é = 1;", { analyze: true });
    const end = file.program.body[0].end;
    const names = file.bindings.map((b) => b.name);
    const count = parse("let a; let b;").program.body.length;
    console.log(JSON.stringify([before, compiled, inflations, end, names, count]));
  `);
  expect(JSON.parse(output)).toEqual([[0, 0], 1, legacy ? 0 : 1, 10, ["é"], 2]);
}

test("the package compiles WebAssembly once on first use where no addon loads", () => {
  checkFallback("yuku");
  checkFallback("yuku", true);
});

test("Bun bundles keep the WebAssembly fallback without the package on disk", async () => {
  const outdir = mkdtempSync(join(tmpdir(), "yuku-"));
  try {
    for (const minify of [false, true]) {
      const build = await Bun.build({
        entrypoints: [require.resolve("yuku")],
        target: "bun",
        minify,
        outdir,
      });
      const bundle = build.outputs[0]!;
      // Including the original base64 payload would make the bundle larger than the wasm.
      expect(bundle.size).toBeLessThan(Bun.file(new URL("wasm/yuku.wasm", packages)).size);
      const entry = pathToFileURL(bundle.path).href;
      checkFallback(entry);
      checkFallback(entry, true);
    }
  } finally {
    rmSync(outdir, { recursive: true, force: true });
  }
});

describe.skipIf(!shipsAddon || !corpusPresent())("the Node-API addon across the corpus", () => {
  const differences: string[] = [];
  let compared = 0;

  afterAll(() => {
    expect(compared).toBeGreaterThan(1000);
  });

  test("agrees with WebAssembly on every file", async () => {
    await forEachCorpusFile(corpusAndProjectFiles(), (file, source) => {
      const analyze = compared % ANALYZE_EVERY === 0;
      const options: ParseOptions = { lang: file.lang, sourceType: file.sourceType, analyze };
      compared++;
      const difference = agrees(source, options);
      if (difference !== null && differences.length < SAMPLE_MAX) {
        differences.push(`${file.relative}: ${difference}`);
      }
    });
    expect(differences).toEqual([]);
  }, 1_800_000);
});
