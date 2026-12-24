class A {
  #x = { y: 1 };
  a: typeof this.#x;
  b(c: A): typeof c.#x.y {
    return c.#x.y;
  }
}
