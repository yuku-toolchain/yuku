import { CHILD_KEYS } from "../ast/generated";
import { addChildKeys } from "../ast/walk";
import type { SourceLang } from "../types";
import { decodeBase64 } from "./base64";
import type { Encoded } from "./encode";

/** A platform as `${process.platform}-${process.arch}` names it. */
export type Platform =
  | "darwin-arm64"
  | "darwin-x64"
  | "linux-arm64"
  | "linux-x64"
  | "win32-arm64"
  | "win32-x64";

export interface CoreOptions {
  /** The core as WebAssembly: a module, base64, or a function returning one if no addon loads. */
  wasm: WebAssembly.Module | string | (() => WebAssembly.Module | string);
  /**
   * The core compiled to a Node-API addon for each platform, as
   * `() => new URL("./native/darwin-arm64.node", import.meta.url)`, so bundlers find it.
   */
  addons?: Partial<Record<Platform, () => URL>>;
}

/**
 * Yuku's compiled Zig core, which `parse` and `Project` run. Its Node-API addon runs where one
 * loads, and its WebAssembly everywhere else.
 */
export class Core {
  private readonly options: CoreOptions;
  private native: Backend | null | undefined;
  private module: WebAssembly.Module | undefined;

  constructor(options: CoreOptions) {
    const wasm = options?.wasm;
    if (
      typeof wasm !== "function" &&
      typeof wasm !== "string" &&
      !(wasm instanceof WebAssembly.Module)
    ) {
      throw new TypeError("`wasm` must be a WebAssembly.Module, base64, or a function to load one");
    }
    this.options = options;
  }

  /** @internal */
  backend(): Backend {
    if (this.native === undefined) this.native = nativeBackend(this.options.addons);
    return this.native ?? wasmBackend((this.module ??= compile(this.options.wasm)));
  }
}

interface Backend {
  run(entry: Entry, source: string, flags: number, options: number): Uint8Array;
  runTree(
    entry: TreeEntry,
    tree: Encoded,
    source: string,
    flags: number,
    options: number,
  ): Uint8Array;
  readonly dialect: Dialect | null;
}

type Entry = "parse" | "analyze" | "printSource";
type TreeEntry = "printTree" | "analyzeTree";

type Tree = [nodes: Int32Array, extras: Int32Array, comments: Int32Array, units: Uint16Array];

interface Addon {
  parse(source: string, flags: number): Uint8Array;
  analyze(source: string, flags: number): Uint8Array;
  printSource(source: string, flags: number, options: number): Uint8Array;
  printTree(...args: [...Tree, source: string, flags: number, options: number]): Uint8Array;
  analyzeTree(...args: [...Tree, flags: number]): Uint8Array;
  dialect?: string;
}

interface Exports {
  memory: WebAssembly.Memory;
  alloc(len: number): number;
  free(pointer: number, len: number): void;
  parse(pointer: number, len: number, flags: number): number;
  analyze(pointer: number, len: number, flags: number): number;
  printSource(pointer: number, len: number, flags: number, options: number): number;
  printTree(block: number, flags: number, options: number): number;
  analyzeTree(block: number, flags: number): number;
  dialect(): number;
}

interface Instance extends Backend {
  module: WebAssembly.Module;
  exports: Exports;
  grownAt: number;
}

interface NodeBufferConstructor {
  from(
    buffer: ArrayBuffer,
    offset: number,
    length: number,
  ): { write(text: string, encoding: "utf16le"): number; toString(encoding: "latin1"): string };
  from(text: string, encoding: "base64"): Uint8Array<ArrayBuffer>;
}

interface Globals {
  process?: {
    platform?: string;
    arch?: string;
    versions?: { node?: string };
    dlopen?(module: { exports: unknown }, path: string): void;
  };
  Deno?: { permissions?: { querySync?(descriptor: { name: "ffi" }): { state: string } } };
  Buffer?: NodeBufferConstructor;
}

const UTF16 = 1 << 9;
const TREE_HEADER_WORDS = 5;
const IS_BIG_ENDIAN = new Uint8Array(new Uint16Array([1]).buffer)[0] === 0;

const MEMORY_BYTES_MAX = 128 * 1024 * 1024;
const MEMORY_IDLE_MS = 10_000;

const globals = globalThis as Globals;
const encoder = new TextEncoder();
const utf8 = new TextDecoder();
const instances = new WeakMap<WebAssembly.Module, Instance>();
const NodeBuffer = globals.process?.versions?.node === undefined ? undefined : globals.Buffer;

const ENCODING = NodeBuffer === undefined ? 0 : UTF16;
const BYTES_PER_UNIT = NodeBuffer === undefined ? 3 : 2;

function nativeBackend(addons: CoreOptions["addons"]): Backend | null {
  const { process } = globals;
  if (addons === undefined || typeof process?.dlopen !== "function") return null;
  if (!ffiGranted()) return null;
  const module = { exports: {} as Partial<Addon> };
  try {
    const url = addons[`${process.platform}-${process.arch}` as Platform]?.();
    if (url?.protocol !== "file:") return null;
    process.dlopen(module, pathOf(url, process.platform === "win32"));
  } catch {
    return null;
  }
  const addon = module.exports;
  for (const entry of ["parse", "analyze", "printSource", "printTree", "analyzeTree"] as const) {
    if (typeof addon[entry] !== "function") return null;
  }
  const native = addon as Addon;
  const { printTree, analyzeTree } = native;
  return {
    run: (entry, source, flags, options) => native[entry](source, flags, options),
    runTree: (entry, { nodes, extras, comments, units }, source, flags, options) =>
      entry === "printTree"
        ? printTree(nodes, extras, comments, units, source, flags, options)
        : analyzeTree(nodes, extras, comments, units, flags),
    dialect: native.dialect === undefined ? null : dialectOf(native.dialect),
  };
}

function ffiGranted(): boolean {
  const { Deno } = globals;
  if (Deno === undefined) return true;
  try {
    return Deno.permissions?.querySync?.({ name: "ffi" }).state === "granted";
  } catch {
    return false;
  }
}

function pathOf(url: URL, windows: boolean): string {
  const path = decodeURIComponent(url.pathname);
  if (!windows) return path;
  return url.host === "" ? path.slice(1) : `//${url.host}${path}`;
}

function compile(wasm: CoreOptions["wasm"]): WebAssembly.Module {
  if (typeof wasm === "function") wasm = wasm();
  return typeof wasm === "string" ? new WebAssembly.Module(bytesOf(wasm)) : wasm;
}

function wasmBackend(module: WebAssembly.Module): Backend {
  let instance = instances.get(module);
  if (instance === undefined) {
    instance = createInstance(module);
    instances.set(module, instance);
  } else if (instance.exports.memory.buffer.byteLength > MEMORY_BYTES_MAX) {
    if (Date.now() - instance.grownAt > MEMORY_IDLE_MS) instance.exports = instantiate(module);
  }
  return instance;
}

function createInstance(module: WebAssembly.Module): Instance {
  const exports = instantiate(module);
  const instance: Instance = {
    module,
    exports,
    grownAt: 0,
    run(entry, source, flags, options) {
      const capacity = source.length * BYTES_PER_UNIT || 1;
      return invoke(instance, capacity, ({ memory, [entry]: run }, pointer) => {
        const written = writeSource(memory.buffer, pointer, capacity, source);
        return run(pointer, written, flags | ENCODING, options);
      });
    },
    runTree(entry, { nodes, extras, comments, units }, source, flags, options) {
      const words = TREE_HEADER_WORDS + nodes.length + extras.length + comments.length;
      const textBytes = (units.byteLength + 3) & ~3;
      const sourceCapacity = source.length * BYTES_PER_UNIT;
      return invoke(instance, words * 4 + textBytes + sourceCapacity, (exports, pointer) => {
        const { buffer } = exports.memory;
        const block = new Int32Array(buffer, pointer, words);
        block[0] = nodes.length;
        block[1] = extras.length;
        block[2] = comments.length;
        block[3] = units.length;
        block.set(nodes, TREE_HEADER_WORDS);
        block.set(extras, TREE_HEADER_WORDS + nodes.length);
        block.set(comments, TREE_HEADER_WORDS + nodes.length + extras.length);
        new Uint16Array(buffer, pointer + words * 4, units.length).set(units);
        const sourceAt = pointer + words * 4 + textBytes;
        block[4] = writeSource(buffer, sourceAt, sourceCapacity, source);
        littleEndian(block);
        return exports[entry](pointer, flags | ENCODING, options);
      });
    },
    dialect: wasmDialect(exports),
  };
  return instance;
}

function invoke(
  instance: Instance,
  capacity: number,
  call: (exports: Exports, pointer: number) => number,
): Uint8Array {
  const { exports } = instance;
  const { memory, alloc, free } = exports;
  const before = memory.buffer.byteLength;
  try {
    const pointer = alloc(capacity) >>> 0;
    if (pointer === 0) throw new Error("yuku: out of memory");
    const result = call(exports, pointer) >>> 0;
    if (memory.buffer.byteLength > before) instance.grownAt = Date.now();
    free(pointer, capacity);
    if (result === 0) throw new Error("yuku: out of memory, or the tree is malformed");
    const size = new DataView(memory.buffer).getUint32(result, true);
    const bytes = new Uint8Array(memory.buffer).slice(result + 4, result + 4 + size);
    free(result, 4 + size);
    return bytes;
  } catch (error) {
    instance.exports = instantiate(instance.module);
    throw error;
  }
}

export function littleEndian(words: Int32Array, from = 0, to: number = words.length): void {
  if (!IS_BIG_ENDIAN) return;
  const view = new DataView(words.buffer, words.byteOffset);
  for (let i = from; i < to; i++) words[i] = view.getInt32(i * 4, true);
}

function instantiate(module: WebAssembly.Module): Exports {
  return new WebAssembly.Instance(module).exports as unknown as Exports;
}

export function writeUnits(units: Uint16Array, at: number, text: string): void {
  if (NodeBuffer !== undefined) {
    const { buffer, byteOffset } = units;
    NodeBuffer.from(buffer as ArrayBuffer, byteOffset + at * 2, text.length * 2).write(text, "utf16le");
    return;
  }
  for (let i = 0; i < text.length; i++) units[at + i] = text.charCodeAt(i);
}

function writeSource(
  memory: ArrayBuffer,
  pointer: number,
  capacity: number,
  source: string,
): number {
  // WebContainers' encodeInto repeats its last count for an empty string
  if (source.length === 0) return 0;
  if (NodeBuffer !== undefined) {
    return NodeBuffer.from(memory, pointer, capacity).write(source, "utf16le");
  }
  return encoder.encodeInto(source, new Uint8Array(memory, pointer, capacity)).written;
}

export function latin1Of(bytes: Uint8Array): string {
  const { buffer, byteOffset, length } = bytes;
  if (NodeBuffer !== undefined) {
    return NodeBuffer.from(buffer as ArrayBuffer, byteOffset, length).toString("latin1");
  }
  let text = "";
  for (let i = 0; i < length; i += 8192) {
    text += String.fromCharCode.apply(null, bytes.subarray(i, i + 8192) as unknown as number[]);
  }
  return text;
}

function bytesOf(base64: string): Uint8Array<ArrayBuffer> {
  const typed = Uint8Array as { fromBase64?(text: string): Uint8Array<ArrayBuffer> };
  if (typed.fromBase64 !== undefined) return typed.fromBase64(base64);
  if (NodeBuffer !== undefined) return NodeBuffer.from(base64, "base64");
  return decodeBase64(base64);
}

export interface Dialect {
  files: { extension: string; lang: SourceLang }[];
  shapes: {
    type: string;
    fields: string[];
    list: number;
    properties: object;
    text: boolean;
    keyed: boolean;
  }[];
  nodes: WeakMap<object, number>;
  bindings: WeakSet<object>;
  text: number;
}

function wasmDialect({ memory, dialect }: Exports): Dialect | null {
  const at = dialect();
  if (at === 0) return null;
  const size = new DataView(memory.buffer).getUint32(at, true);
  return dialectOf(utf8.decode(new Uint8Array(memory.buffer, at + 4, size)));
}

function dialectOf(description: string): Dialect {
  const { files, shapes } = JSON.parse(description) as Dialect;
  for (const shape of shapes) {
    const shared = shapes.some((other) => other !== shape && other.type === shape.type);
    shape.keyed = shared || shape.type in CHILD_KEYS;
  }
  for (const { type, fields } of shapes) addChildKeys(type, fields);
  const text = shapes.findIndex((shape) => shape.text);
  return { files, shapes, nodes: new WeakMap(), bindings: new WeakSet(), text };
}
