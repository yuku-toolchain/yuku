class A {
  #x = { b: 1 };

  f(foo: A) {
    type Self = typeof this.#x;
    type Other = typeof foo.#x;
    type Nested = typeof foo.#x.b;
  }
}
