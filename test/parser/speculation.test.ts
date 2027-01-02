import { expect, test } from "bun:test";

test("nested speculations stay fast as deep as the parser reads", () => {
  const nests = [
    ["a ? (x = ", ") : y => y"],
    ["a ? (b): T => ", " : c"],
    ["a ? async (x = ", ") : y => y"],
    ["a ? (r = { [(x = ", ")]: 0 }) : y => y"],
    ["a ? (r = { [(x = ", "): T => x]: 0 }) : y => y"],
    ["a ? (r = [(x = ", "): T => x]) : y => y"],
    ["a < { [(x = ", ")]: 0 } > b"],
    ["(a?.b<{ [(", ")]: 0 }>)"],
    ["(a?.b<{ [(", ")]: 0 }> c)"],
    ["(a<{ [(", ")]: 0 }>)"],
  ];
  const script = `
    const { parse } = await import("yuku");
    for (const [open, close] of ${JSON.stringify(nests)}) {
      const source = open.repeat(40) + "1" + close.repeat(40) + ";";
      const { diagnostics } = parse(source, { lang: "ts", sourceType: "script" });
      if (diagnostics.length > 0) throw new Error(open + diagnostics[0].message);
    }
  `;
  const run = Bun.spawnSync(["bun", "--eval", script], { timeout: 20_000 });
  expect(run.stderr.toString()).toBe("");
  expect(run.exitCode).toBe(0);
});
