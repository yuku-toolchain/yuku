import type { BindingFlagMap, ScopeKind, Space } from "../file/semantic";
import type { Comment, Node, TokenKindMap } from "../types";
import type { Dialect } from "./core";

type Rows<T> = { readonly count: number } & {
  readonly [Key in keyof T]: (index: number) => T[Key];
};

export type ScopeRows = Rows<{
  node: number;
  parent: number | null;
  hoistTarget: number;
  kind: ScopeKind;
  strict: boolean;
  symbols: number | null;
}>;

export type SymbolRows = Rows<{
  name: string;
  flags: number;
  scope: number;
  sibling: number | null;
  firstUse: number | null;
}>;

export type ReferenceRows = Rows<{
  name: string;
  scope: number;
  node: number;
  symbol: number | null;
  write: boolean;
  space: Space;
  typePosition: boolean;
  nextUse: number | null;
}>;

export type RangeRows = Rows<{ start: number; len: number }>;
export type TokenRows = Rows<{ start: number; end: number; tag: number; flags: number }>;
export declare const SECTIONS: {
  readonly nodes: number;
  readonly extras: number;
  readonly comments: number;
  readonly tokens: number;
  readonly scopes: number;
  readonly nextBodies: number;
  readonly names: number;
  readonly symbols: number;
  readonly declRanges: number;
  readonly declNodes: number;
  readonly references: number;
  readonly nodeScopes: number;
  readonly pool: number;
};
export declare const ROWS: {
  comments: new (
    words: Int32Array,
    texts: { text(start: number, end: number): string },
  ) => Rows<Required<Comment> & { node: number }>;
  tokens: new (words: Int32Array) => TokenRows;
  scopes: new (words: Int32Array) => ScopeRows;
  symbols: new (words: Int32Array, names: readonly string[]) => SymbolRows;
  declRanges: new (words: Int32Array) => RangeRows;
  references: new (words: Int32Array, names: readonly string[]) => ReferenceRows;
};

export declare function textOf(source: string, pool: string, start: number, end: number): string;

export interface EncodedTree {
  readonly nodes: Int32Array;
  readonly extras: Int32Array;
  readonly pool: string;
  readonly source: string;
  readonly isTs: boolean;
  readonly dialect: Dialect | null;
  readonly attached: ReadonlyMap<number, Comment[]> | null;
  readonly kept: (Node | undefined)[] | null;
  readonly indexes: Map<Node, number> | null;
}

export declare function decodeNode(tree: EncodedTree, index: number): Node;
/** Every token kind by name. */
export declare const TokenKind: TokenKindMap;
export type TokenKind = TokenKindMap[keyof TokenKindMap];
export declare const TokenMask: {
  readonly IsNumericLiteral: number;
  readonly IsBinaryOp: number;
  readonly IsLogicalOp: number;
  readonly IsUnaryOp: number;
  readonly IsAssignmentOp: number;
  readonly IsIdentifierLike: number;
  readonly IsUnconditionallyReserved: number;
  readonly IsStrictModeReserved: number;
  readonly IsKeyword: number;
  readonly PrecShift: number;
  readonly PrecOverlap: number;
};
export declare const TokenFlag: {
  readonly LineTerminatorBefore: number;
  readonly InvalidEscape: number;
  readonly Escaped: number;
  readonly LoneSurrogates: number;
};
export declare const BindingFlags: BindingFlagMap;
