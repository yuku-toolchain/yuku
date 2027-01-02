abstract class Valid {
  public static override readonly a: number;
  protected abstract override accessor b: number;
  readonly abstract c: number;
  readonly declare static: number;
  static declare public: number;
  readonly readonly: number;
  constructor(private override readonly d: number, readonly readonly: number) {}
}

class Repeated {
  readonly readonly a: number;
  static static b: number;
  async async c() {}
  readonly readonly [key: string]: unknown;
  constructor(public readonly readonly d: number, override override e: number) {}
}

class Excluded {
  public private a: number;
  accessor readonly b: number;
  declare accessor c: number;
  constructor(public private d: number) {}
}

class OutOfOrder {
  readonly static public a: number;
  accessor public b: number;
  async public c() {}
  override static d: number;
  readonly static
  e: number;
  constructor(readonly public f: number, readonly override g: number) {}
}
