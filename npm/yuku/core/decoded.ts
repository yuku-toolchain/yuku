import type { ExportKind, ImportKind, ModuleFlags } from "../file/semantic";
import type { Comment, Diagnostic, DiagnosticSeverity, Node, Program, Span, TokenList } from "../types";
import { latin1Of, littleEndian, type Dialect } from "./core";
import {
  decodeNode,
  ROWS,
  SECTIONS,
  textOf,
  type EncodedTree,
  type RangeRows,
  type ReferenceRows,
  type ScopeRows,
  type SymbolRows,
} from "./decode";
import { Tokens } from "./tokens";

interface Details {
  diagnostics: {
    severity: DiagnosticSeverity;
    message: string;
    span: Span;
    help: string | null;
    labels: { span: Span; message: string }[];
  }[];
  records: { imports: object[]; exports: object[]; flags: object } | null;
}

export interface ImportRecord {
  kind: ImportKind;
  name: string;
  symbol: number | null;
  specifier: string;
  typeOnly: boolean;
  phase: "source" | "defer" | null;
  node: number;
  scope: number | null;
}

export interface ExportRecord {
  kind: ExportKind;
  name: string;
  symbol: number | null;
  fromName: string;
  specifier: string;
  typeOnly: boolean;
  node: number;
}

export interface Semantic {
  scope: ScopeRows;
  symbol: SymbolRows;
  reference: ReferenceRows;
  nextBodies: Int32Array;
  nodeScopes: Int32Array;
  declaration: RangeRows;
  declNodes: Int32Array;
  imports: ImportRecord[];
  exports: ExportRecord[];
  moduleFlags: ModuleFlags;
}

export interface DecodeOptions {
  source: string;
  path: string | null;
  isTs: boolean;
  attachComments: boolean;
  dialect: Dialect | null;
}

const NODE_WORDS = 6;

const utf8 = new TextDecoder("utf-8", { ignoreBOM: true });

export class Decoded implements EncodedTree {
  readonly nodes: Int32Array;
  readonly extras: Int32Array;
  readonly source: string;
  readonly pool: string;
  readonly isTs: boolean;
  readonly dialect: Dialect | null;
  kept: (Node | undefined)[] | null;
  indexes: Map<Node, number> | null = null;
  private options: DecodeOptions;
  private bytes: Uint8Array;
  private words: Int32Array;
  private root: Program | null = null;
  private commentRows: Comment[] | null = null;
  private commentsByNode: Map<number, Comment[]> | null = null;
  private tokenList: TokenList | null = null;
  private details: Details | null = null;
  private problems: Diagnostic[] | null = null;
  private model: Semantic | null = null;

  constructor(bytes: Uint8Array, options: DecodeOptions, objects: Node[] | null = null) {
    this.source = options.source;
    this.isTs = options.isTs;
    this.dialect = options.dialect;
    this.options = options;
    this.kept = objects;
    this.bytes = bytes;
    this.words = new Int32Array(bytes.buffer, bytes.byteOffset, bytes.length >> 2);
    littleEndian(this.words, 0, SECTIONS.pool + 2);
    littleEndian(this.words, SECTIONS.pool + 2, this.words[SECTIONS.pool]);
    this.nodes = this.section("nodes");
    this.extras = this.section("extras");
    const [start, end] = this.poolRange;
    this.pool = start === end ? "" : latin1Of(bytes.subarray(start, end));
  }

  get attached(): ReadonlyMap<number, Comment[]> | null {
    if (!this.options.attachComments) return null;
    if (this.commentsByNode !== null) return this.commentsByNode;
    const rows = new ROWS.comments(this.section("comments"), this);
    const byNode = new Map<number, Comment[]>();
    this.comments.forEach((comment, i) => {
      const list = byNode.get(rows.node(i));
      if (list === undefined) byNode.set(rows.node(i), [comment]);
      else list.push(comment);
    });
    return (this.commentsByNode = byNode);
  }
  get untouched(): boolean {
    return this.root === null && this.kept === null && this.commentRows === null;
  }
  get program(): Program {
    return (this.root ??= this.nodeOf(this.nodes.length / NODE_WORDS - 1) as Program);
  }
  get comments(): Comment[] {
    if (this.commentRows !== null) return this.commentRows;
    const rows = new ROWS.comments(this.section("comments"), this);
    const comments: Comment[] = [];
    for (let i = 0; i < rows.count; i++) {
      const comment: Comment = {
        type: rows.type(i),
        value: rows.value(i),
        start: rows.start(i),
        end: rows.end(i),
      };
      if (this.options.attachComments) {
        comment.position = rows.position(i);
        comment.sameLine = rows.sameLine(i);
      }
      comments.push(comment);
    }
    return (this.commentRows = comments);
  }
  get tokens(): TokenList | null {
    if (this.tokenList !== null) return this.tokenList;
    const words = this.section("tokens");
    if (words.length === 0) return null;
    return (this.tokenList = new Tokens(new ROWS.tokens(words), this.source));
  }
  get diagnostics(): Diagnostic[] {
    return (this.problems ??= diagnosticsOf(this.detailed, this.options.path));
  }
  get semantic(): Semantic | null {
    if (this.model !== null || !this.isAnalyzed) return this.model;
    const { imports, exports, flags } = this.detailed.records!;
    const ranges = this.section("names");
    const names: string[] = [];
    for (let i = 0; i < ranges.length; i += 2) names.push(this.text(ranges[i]!, ranges[i + 1]!));
    return (this.model = {
      scope: new ROWS.scopes(this.section("scopes")),
      symbol: new ROWS.symbols(this.section("symbols"), names),
      reference: new ROWS.references(this.section("references"), names),
      nextBodies: this.section("nextBodies"),
      nodeScopes: this.section("nodeScopes"),
      declaration: new ROWS.declRanges(this.section("declRanges")),
      declNodes: this.section("declNodes"),
      imports: imports.map((record) => recordOf<ImportRecord>(record, this)),
      exports: exports.map((record) => recordOf<ExportRecord>(record, this)),
      moduleFlags: recordOf<ModuleFlags>(flags, this),
    });
  }

  text(start: number, end: number): string {
    return textOf(this.source, this.pool, start, end);
  }
  nodeOf(index: number): Node {
    if (this.isAnalyzed) this.kept ??= new Array<undefined>(this.nodes.length / NODE_WORDS);
    return this.kept?.[index] ?? decodeNode(this, index);
  }
  indexOf(node: Node): number | undefined {
    if (this.kept === null) return undefined;
    if (this.indexes === null) {
      const indexes = new Map<Node, number>();
      this.kept.forEach((kept, i) => {
        if (kept !== undefined && !indexes.has(kept)) indexes.set(kept, i);
      });
      this.indexes = indexes;
    }
    return this.indexes.get(node);
  }

  private section(name: keyof typeof SECTIONS): Int32Array {
    const at = SECTIONS[name];
    return this.words.subarray(this.words[at], this.words[at + 1]);
  }
  private get poolRange(): [start: number, end: number] {
    const start = this.words[SECTIONS.pool]! * 4;
    return [start, start + this.words[SECTIONS.pool + 1]!];
  }
  private get isAnalyzed(): boolean {
    return this.words[SECTIONS.scopes + 1]! > this.words[SECTIONS.scopes]!;
  }
  private get detailed(): Details {
    return (this.details ??= detailsOf(this.bytes.subarray(this.poolRange[1])));
  }
}

export function detailsOf(json: Uint8Array): Details {
  return json.length === 0
    ? { diagnostics: [], records: null }
    : (JSON.parse(utf8.decode(json)) as Details);
}

export function diagnosticsOf({ diagnostics }: Details, path: string | null): Diagnostic[] {
  return diagnostics.map(({ severity, message, span, labels, help }) => ({
    severity,
    message,
    path,
    start: span.start,
    end: span.end,
    labels: labels.map(({ span, message }) => ({ start: span.start, end: span.end, message })),
    help,
  }));
}

function recordOf<T>(raw: object, texts: Decoded): T {
  const record: Record<string, unknown> = {};
  for (const [name, value] of Object.entries(raw)) {
    if (name === "_") continue;
    record[camelCase(name)] =
      value === "none"
        ? null
        : name === "kind"
          ? camelCase(value)
          : value !== null && typeof value === "object"
            ? texts.text(value.start, value.end)
            : value;
  }
  return record as T;
}

function camelCase(name: string): string {
  return name.replace(/_(.)/g, (_, letter: string) => letter.toUpperCase());
}
