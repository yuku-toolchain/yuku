class Fields {
  readonly readonly duplicateReadonly: number;
  static static duplicateStatic: number;
  public public duplicateAccessibility: number;
  readonly static public outOfOrder: number;
  readonly public publicReadonly: number;
  async public asyncPublic() {}
  accessor public accessorPublic: number;
  readonly readonly: number;
  static static: number;
  public public: number;
}

class Constructor {
  constructor(
    readonly readonly a: number,
    readonly public b: number,
    public public c: number,
    readonly override d: number,
    override override e: number,
    public readonly f: number,
    override readonly g: number,
  ) {}
}

class LineBreaks {
  static
  static
  static
  method() {}
}
