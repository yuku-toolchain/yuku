const LEGACY_OCTAL = /^0[0-7]+$/;
const COMMENT_POSITIONS = { __proto__: null, before: 0, after: 1, inside: 2 };
const FIRST_NODE = 1, FIRST_EXTRA = 8, RETAINED_MAX = 1 << 24;
const DEPTH_MAX = 256, REVISITS_MAX = 1 << 16, STARTED = -1, PENDING = -2;
let _nodes = new Int32Array(1 << 15), _count = FIRST_NODE;
let _extras = new Int32Array(1 << 13), _extrasLen = FIRST_EXTRA;
const _texts = new Array(128).fill("");
let _units = new Uint16Array(1 << 15), _textsLen = 0, _written = 0, _end = 0;
let _comments = new Int32Array(1 << 9), _commentsLen = 0;
let _objects = null, _ts = false, _dialect = null;
let _deep = null, _done = null, _depthMax = Infinity, _revisits = 0;

export function encode(root, ts, objects, dialect) {
  _ts = ts;
  _objects = objects;
  _dialect = dialect ?? null;
  _rewind(FIRST_NODE, FIRST_EXTRA, 0, 0);
  try {
    if (root === null || typeof root !== "object") _unknown(root);
    try {
      _node(root, ANY, 0);
    } catch (error) {
      if (error instanceof TypeError) throw error;
      _rewind(FIRST_NODE, FIRST_EXTRA, 0, 0);
      _deepRoot(root);
    }
    _flush();
    return {
      nodes: _nodes.subarray(0, _count * 6),
      extras: _extras.subarray(0, _extrasLen),
      comments: _comments.subarray(0, _commentsLen),
      units: _units.subarray(0, _end),
    };
  } finally {
    _objects = _deep = _done = _dialect = null;
    _texts.fill("");
    _depthMax = Infinity;
    if (_nodes.length > RETAINED_MAX) _nodes = new Int32Array(1 << 15);
    if (_extras.length > RETAINED_MAX) _extras = new Int32Array(1 << 13);
    if (_units.length > RETAINED_MAX) _units = new Uint16Array(1 << 15);
  }
}
function _rewind(count, extrasLen, commentsLen, end) {
  _count = count; _extrasLen = extrasLen; _commentsLen = commentsLen;
  _written = _end = end; _textsLen = 0;
}
function _deepRoot(root) {
  _done = new Map();
  _depthMax = DEPTH_MAX;
  const stack = [root, ANY];
  while (stack.length > 0) {
    const ctx = stack[stack.length - 1], n = stack[stack.length - 2];
    if (_done.get(n) >= 0) { stack.length -= 2; continue; }
    _done.set(n, STARTED);
    _flush();
    const count = _count, extras = _extrasLen, comments = _commentsLen, end = _end;
    _deep = []; _revisits = 0;
    const index = _node(n, ctx, 0);
    if (_deep.length === 0) { _done.set(n, index); stack.length -= 2; continue; }
    _rewind(count, extras, comments, end);
    for (const item of _deep) stack.push(item);
  }
}
function _later(n, ctx) {
  const index = _done.get(n);
  if (index === undefined) {
    _done.set(n, PENDING);
    _deep.push(n, ctx);
    return 0;
  }
  if (index >= 0) return index;
  if (index === STARTED || ++_revisits > REVISITS_MAX) {
    throw new TypeError("A node cannot contain itself");
  }
  return 0;
}
function _grow(array, needed) {
  const grown = new array.constructor(Math.max(array.length * 2, needed));
  grown.set(array);
  return grown;
}
function _emit(n, head, start, end, comments, a, b, c) {
  const i = _count++, p = i * 6;
  if (p + 6 > _nodes.length) _nodes = _grow(_nodes, p + 6);
  const u = _nodes, spans = start >= 0 && end >= start;
  u[p] = head;
  u[p + 1] = spans ? start : 0;
  u[p + 2] = spans ? end : 0;
  u[p + 3] = a;
  u[p + 4] = b;
  u[p + 5] = c;
  if (comments !== undefined && comments !== null) _commentsOf(n, comments, i);
  if (_objects !== null) _objects[i] = n;
  return i;
}
function _reserve(len) {
  const start = _extrasLen;
  _extrasLen = start + len;
  if (_extrasLen > _extras.length) _extras = _grow(_extras, _extrasLen);
  return start;
}
function _rest(...slots) {
  const start = _reserve(slots.length);
  for (let k = 0; k < slots.length; k++) _extras[start + k] = slots[k];
  return start;
}
function _commentsOf(n, list, i) {
  if (!Array.isArray(list)) _wrong(n, "comments", list);
  for (const c of list) {
    if (c === null || typeof c !== "object") _wrong(n, "comments", c);
    const type = c.type === "Block" ? 1 : c.type === "Line" ? 0 : _wrong(c, "type", c.type);
    const position = c.position === undefined ? 0 : COMMENT_POSITIONS[c.position];
    if (position === undefined) _wrong(c, "position", c.position);
    const p = _commentsLen;
    _commentsLen = p + 6;
    if (p + 6 > _comments.length) _comments = _grow(_comments, p + 6);
    _comments[p] = _text(c.value, c, "value");
    _comments[p + 1] = _end;
    _comments[p + 4] = i;
    _comments[p + 5] = type | (position << 8) | ((c.sameLine === true) << 16);
  }
}
function _text(s, n, key) {
  if (typeof s !== "string") return _wrong(n, key, s);
  const at = _end;
  _end = at + s.length;
  _texts[_textsLen++] = s;
  if (_textsLen === _texts.length) _flush();
  return at;
}
function _flush() {
  if (_end > _units.length) _units = _grow(_units, _end);
  writeUnits(_units, _written, _texts.fill("", _textsLen).join(""));
  _written = _end; _textsLen = 0;
}
function _child(v, ctx, mask, n, key, d) {
  if (v === null || v === undefined) _missing(n, key);
  if (typeof v !== "object") return _wrong(n, key, v);
  const index = _node(v, ctx, d + 1);
  if (mask !== null && mask[_nodes[index * 6] & 255] === 0 && _dialect === null) _wrong(n, key, v);
  return index;
}
function _maybe(v, ctx, mask, n, key, d) {
  return v === null || v === undefined ? 0 : _child(v, ctx, mask, n, key, d);
}
function _list(list, count, holes, ctx, mask, n, key, d) {
  if (list === undefined || list === null) return 0;
  if (!Array.isArray(list)) _wrong(n, key, list);
  const len = count < 0 ? list.length : count;
  if (len === 0) return 0;
  const start = _reserve(len + 1);
  _extras[start] = len;
  for (let k = 0; k < len; k++) {
    const item = list[k];
    if (!holes && (item === null || item === undefined)) _wrong(n, key, item);
    const index = _maybe(item, ctx, mask, n, key, d);
    _extras[start + 1 + k] = index;
  }
  return start;
}
function _mask(...tags) {
  const mask = new Uint8Array(256);
  for (const tag of tags) mask[tag] = 1;
  return mask;
}
function _restOf(list) {
  const last = Array.isArray(list) ? list[list.length - 1] : undefined;
  return last?.type === "RestElement" ? last : null;
}
function _params(list, kind, n, d) {
  const rest = _restOf(list);
  const params = _list(list, rest === null ? -1 : list.length - 1, false, BINDING, null, n, "params", d);
  for (let k = params + 1, end = k + (params === 0 ? 0 : _extras[params]); k < end; k++) {
    const pattern = _extras[k], p = pattern * 6;
    if ((_nodes[p] & 255) === TS_PARAMETER_PROPERTY) continue;
    const index = _emit(null, FORMAL_PARAMETER, _nodes[p + 1], _nodes[p + 2], null, pattern, 0, 0);
    _extras[k] = index;
  }
  const last = rest === null ? 0 : _child(rest, BINDING, null, n, "params", d);
  return _emit(null, FORMAL_PARAMETERS | (kind << 8), 0, 0, null, params, last, 0);
}
function _literal(n) {
  switch (typeof n.value) {
    case "string": return StringLiteral(n, ANY, 0);
    case "number": return NumericLiteral(n, ANY, 0);
    case "boolean": return BooleanLiteral(n, ANY, 0);
    case "bigint": return BigintLiteral(n, ANY, 0);
  }
  if (n.regex !== null && n.regex !== undefined) return RegexpLiteral(n, ANY, 0);
  if (typeof n.bigint === "string") return BigintLiteral(n, ANY, 0);
  if (typeof n.raw === "string" && n.raw !== "null") return NumericLiteral(n, ANY, 0);
  return NullLiteral(n, ANY, 0);
}
function _spellsNumber(raw, value) {
  if (String(value) === raw) return !Object.is(value, -0);
  const digits = raw.indexOf("_") === -1 ? raw : raw.replace(/_/g, "");
  if (LEGACY_OCTAL.test(digits)) return Object.is(parseInt(digits, 8), value);
  return Object.is(+digits, value);
}
function _numericRaw(n) {
  const value = n.value, raw = n.raw;
  if (typeof value !== "number") {
    return typeof raw === "string" ? raw : _wrong(n, "value", value);
  }
  if (typeof raw === "string" && _spellsNumber(raw, value)) return raw;
  return (value < 0 || Object.is(value, -0) ? "-" : "") + String(Math.abs(value));
}
function _numericKind(raw) {
  if (raw.charCodeAt(0) !== 48) return NUMERIC_KINDS.decimal;
  switch (raw.charCodeAt(1) | 32) {
    case 120: return NUMERIC_KINDS.hex;
    case 111: return NUMERIC_KINDS.octal;
    case 98: return NUMERIC_KINDS.binary;
  }
  return LEGACY_OCTAL.test(raw) ? NUMERIC_KINDS.octal : NUMERIC_KINDS.decimal;
}
function _bigintRaw(n) {
  const raw = n.raw;
  const digits = typeof n.bigint === "string" ? n.bigint
    : typeof n.value === "bigint" ? String(n.value) : _wrong(n, "bigint", n.bigint);
  if (typeof raw === "string" && raw.endsWith("n")) {
    const spelled = raw.slice(0, -1);
    if (BigInt(spelled.replace(/_/g, "")).toString() === digits) return spelled;
  }
  return digits;
}
function _object(n, key) {
  const value = n[key];
  if (value === null || typeof value !== "object") _wrong(n, key, value);
  return value;
}
function _regexFlags(n, regex) {
  const flags = regex.flags, raw = typeof n.raw === "string" ? n.raw : "";
  if (typeof flags !== "string") _wrong(n, "regex", regex);
  const rawFlags = raw.slice(raw.lastIndexOf("/") + 1);
  if (rawFlags === flags || rawFlags.split("").sort().join("") === flags) return rawFlags;
  return flags;
}
function _modifier(n, key, none) {
  const value = n[key];
  if (value === none || value === undefined) return MAPPED_MODIFIERS.none;
  if (value === true) return MAPPED_MODIFIERS.true;
  if (value === "+") return MAPPED_MODIFIERS.plus;
  if (value === "-") return MAPPED_MODIFIERS.minus;
  return _wrong(n, key, value);
}
function _enum(table, value, fallback, n, key) {
  if (value === undefined && fallback >= 0) return fallback;
  const index = table[value];
  return index === undefined ? _wrong(n, key, value) : index;
}
function _phase(value, n) {
  if (value === null || value === undefined) return 0;
  return 1 | (_enum(IMPORT_PHASES, value, -1, n, "phase") << 1);
}
function _describe(v) {
  if (v !== null && typeof v === "object" && typeof v.type === "string") return v.type;
  return v === null ? "null" : typeof v === "string" ? JSON.stringify(v) : typeof v;
}
function _missing(n, key) {
  throw new TypeError(`\`${n.type}.${key}\` must be a node`);
}
function _wrong(n, key, v) {
  if (_deep !== null && _deep.length > 0) return 0;
  throw new TypeError(`\`${n.type}.${key}\` cannot be ${_describe(v)}`);
}
function _unknown(n) {
  throw new TypeError(`${_describe(n)} is not a node`);
}
function _kindOf(n) {
  if (_dialect === null) return -1;
  return _dialect.shapes.findIndex((s) => s.type === n.type && !s.text &&
    Object.keys(s.properties).every((key) => n[key] === s.properties[key]));
}
function _dialectNode(n, kind, d) {
  const { fields, list } = _dialect.shapes[kind];
  const parts = fields.flatMap((key, k) => {
    const value = n[key];
    if (k !== list) return [[key, value]];
    if (value === null || value === undefined) return [];
    if (!Array.isArray(value)) _wrong(n, key, value);
    return value.map((item) => [key, item]);
  });
  const start = _reserve(parts.length + 1);
  _extras[start] = parts.length;
  parts.forEach(([key, value], k) => {
    const index = _part(n, key, value, d);
    _extras[start + 1 + k] = index;
  });
  return _emit(n, DIALECT | (kind << 8), n.start, n.end, n.comments, start, 0, 0);
}
function _part(n, key, v, d) {
  if (v === null || v === undefined) return 0;
  if (typeof v === "object") return _node(v, _dialect.bindings.has(v) ? BINDING : ANY, d + 1);
  if (typeof v !== "string" || _dialect.text < 0) return _wrong(n, key, v);
  return _emit(null, DIALECT | (_dialect.text << 8), 0, 0, null, 0, _text(v, n, key), _end);
}
