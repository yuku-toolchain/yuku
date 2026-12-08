function f() {
  if (x) return async function* () {}();
}
if (x) foo(async function () {}, function* () {});
while (x) a = async function* () {};
l: foo(function* () {});
if (x) function g() {}

if (x) async function h() { a; }
while (x) async function i() {}
for (;;) function* j() { a; }
l: async function* k() { a; }
if (x) class C { m() { a; } }
if (x) const y = () => { a; };
