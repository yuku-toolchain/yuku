import type { Span, TokenList } from "../types";
import { TokenFlag, TokenMask, type TokenKind, type TokenRows } from "./decode";

export class Tokens implements TokenList {
  readonly length: number;
  private rows: TokenRows;
  private source: string;

  constructor(rows: TokenRows, source: string) {
    this.length = rows.count - 1;
    this.rows = rows;
    this.source = source;
  }
  kind(i: number): TokenKind {
    return this.rows.tag(this.checked(i)) as TokenKind;
  }
  text(i: number): string {
    return this.source.slice(this.start(i), this.end(i));
  }
  start(i: number): number {
    return this.rows.start(this.checked(i));
  }
  end(i: number): number {
    return this.rows.end(this.checked(i));
  }
  isKeyword(i: number): boolean {
    return this.is(i, TokenMask.IsKeyword);
  }
  isReserved(i: number): boolean {
    return this.is(i, TokenMask.IsUnconditionallyReserved | TokenMask.IsStrictModeReserved);
  }
  isUnconditionallyReserved(i: number): boolean {
    return this.is(i, TokenMask.IsUnconditionallyReserved);
  }
  isStrictModeReserved(i: number): boolean {
    return this.is(i, TokenMask.IsStrictModeReserved);
  }
  isIdentifierLike(i: number): boolean {
    return this.is(i, TokenMask.IsIdentifierLike);
  }
  isNumericLiteral(i: number): boolean {
    return this.is(i, TokenMask.IsNumericLiteral);
  }
  isBinaryOperator(i: number): boolean {
    return this.is(i, TokenMask.IsBinaryOp);
  }
  isLogicalOperator(i: number): boolean {
    return this.is(i, TokenMask.IsLogicalOp);
  }
  isUnaryOperator(i: number): boolean {
    return this.is(i, TokenMask.IsUnaryOp);
  }
  isAssignmentOperator(i: number): boolean {
    return this.is(i, TokenMask.IsAssignmentOp);
  }
  precedence(i: number): number {
    return (this.kind(i) >> TokenMask.PrecShift) & TokenMask.PrecOverlap;
  }
  newlineBefore(i: number): boolean {
    return this.has(i, TokenFlag.LineTerminatorBefore);
  }
  escaped(i: number): boolean {
    return this.has(i, TokenFlag.Escaped);
  }
  invalidEscape(i: number): boolean {
    return this.has(i, TokenFlag.InvalidEscape);
  }
  loneSurrogate(i: number): boolean {
    return this.has(i, TokenFlag.LoneSurrogates);
  }
  range(node: Span): [from: number, to: number] {
    const from = this.countTo("start", node.start - 1);
    return [from, Math.max(from, this.countTo("end", node.end))];
  }
  before(offset: number): number {
    return this.countTo("end", offset) - 1;
  }
  after(offset: number): number {
    const i = this.countTo("start", offset - 1);
    return i < this.length ? i : -1;
  }
  at(offset: number): number {
    const i = this.countTo("start", offset) - 1;
    return i >= 0 && this.end(i) > offset ? i : -1;
  }

  private checked(i: number): number {
    if (i !== (i | 0) || i < 0 || i >= this.length) throw new RangeError(`token ${i}`);
    return i;
  }
  private is(i: number, mask: number): boolean {
    return (this.kind(i) & mask) !== 0;
  }
  private has(i: number, flag: number): boolean {
    return (this.rows.flags(this.checked(i)) & flag) !== 0;
  }
  private countTo(edge: "start" | "end", offset: number): number {
    let low = 0;
    let high = this.length;
    while (low < high) {
      const mid = (low + high) >>> 1;
      if (this.rows[edge](mid) <= offset) low = mid + 1;
      else high = mid;
    }
    return low;
  }
}
