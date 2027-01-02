import type { Node } from "../types";
import type { Dialect } from "./core";

export interface Encoded {
  nodes: Int32Array;
  extras: Int32Array;
  comments: Int32Array;
  units: Uint16Array;
}
export declare function encode(
  root: Node,
  ts: boolean,
  objects: (Node | undefined)[] | null,
  dialect?: Dialect | null,
): Encoded;
