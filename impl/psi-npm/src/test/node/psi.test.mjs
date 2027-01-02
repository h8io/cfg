// The package as a program uses it: built by `sbt psiNpm/npmPackage` into target/npm, run by `node --test`.
import { test } from "node:test";
import { inspect } from "node:util";
import assert from "node:assert/strict";
import * as psi from "../../../../../target/npm/psi.mjs";

const { parse, parseNode, check, loader, tagged, secret, PsiErrors, PsiBuildErrors, HandlerError } = psi;

function errorsOf(body) {
  try {
    body();
  } catch (e) {
    return e;
  }
  assert.fail("nothing thrown");
}

test("takes a handler of a class, its fields and methods inherited too", () => {
  class Base {
    get parameters() { return ["name", { name: "times", required: false }]; }
    prefix = "x-";
    apply(args) { return this.prefix + args.name.value; }
  }
  class Named extends Base {}
  class Upper {
    get from() { return "string"; }
    apply() { return text => text.toUpperCase() + this.end(); }
    end() { return "!"; }
  }
  const load = loader({ directives: { named: new Named() }, transformers: { upper: new Upper() } });
  assert.deepEqual(load.parse("s", 'a: #named(b)\nc: "{$a; upper}"'), { a: "x-b", c: "X-B!" });
  assert.equal(errorsOf(() => load.parse("s", "a: #named()")).errors[0].kind, "MissingArgument");
  class Empty {}
  assert.ok(errorsOf(() => loader({ directives: { d: new Empty() } })) instanceof TypeError);
});

test("hides what secret() made, and not an object of its field", () => {
  const load = gave => loader({ directives: { d: { apply: () => gave } } }).parseNode("s", "a: #d()").toString();
  assert.equal(load(secret({ value: "p" })), 'a:\n  value: !"***"\n');
  assert.equal(load({ value: "p" }), "a:\n  value: p\n");
});

test("exports what the declarations declare", () => {
  assert.deepEqual(Object.keys(psi).sort(),
    ["HandlerError", "PsiBuildErrors", "PsiErrors", "check", "loader", "parse", "parseNode", "secret", "tagged"]);
});

test("parse gives plain JavaScript, every scalar a string", () => {
  assert.deepEqual(parse("app.psi", "server { host: localhost, port: 8080, tls: true }\nlist: [1, null]"),
    { server: { host: "localhost", port: "8080", tls: "true" }, list: ["1", null] });
});

test("parse keeps a key __proto__ a field, as JSON.parse does", () => {
  const loaded = parse("s", "__proto__: x");
  assert.equal(Object.getPrototypeOf(loaded), Object.prototype);
  assert.deepEqual(Object.keys(loaded), ["__proto__"]);
  assert.equal(Object.getOwnPropertyDescriptor(loaded, "__proto__").value, "x");
});

test("parseNode keeps tags, locations, paths and the order of keys", () => {
  const root = parseNode("s", "b: 1\n`1`: one\nx: @t [a, null]");
  assert.equal(root.kind, "map");
  assert.equal(root.size, 3);
  assert.deepEqual(root.keys(), ["b", "1", "x"]);
  assert.deepEqual(Object.keys(root.toJS()), ["1", "b", "x"]);
  const x = root.get("x");
  assert.equal(x.kind, "seq");
  assert.equal(x.tag.name, "t");
  assert.deepEqual({ ...x.tag.location }, { source: "s", line: 3, column: 4, description: "s:3:4" });
  assert.equal(x.length, 2);
  assert.equal(x.get(0).kind, "scalar");
  assert.equal(x.get(0).value, "a");
  assert.equal(x.get(0).path, "x[0]");
  assert.equal(x.get(1).kind, "null");
  assert.equal(x.get(2), undefined);
  assert.equal(root.get("nope"), undefined);
  assert.deepEqual({ ...x.get(0).location }, { source: "s", line: 3, column: 8, description: "s:3:8" });
  assert.deepEqual(root.entries().map(([key, node]) => [key, node.kind]), [["b", "scalar"], ["1", "scalar"], ["x", "seq"]]);
  assert.deepEqual(x.items().map(node => node.kind), ["scalar", "null"]);
  assert.equal(String(root), "b: 1\n`1`: one\nx: @t\n  - a\n  - null\n");
});

test("a substituted node is located where it stands, and described with where it came from", () => {
  const location = parseNode("s", "a: 1\nb: $a").get("b").location;
  assert.equal(location.line, 2);
  assert.equal(location.column, 4);
  assert.match(location.description, /s:2:4 \(\$a from s:1:4\)/);
});

test("a load throws PsiErrors, every error with its place, and the report as the message", () => {
  const e = errorsOf(() => parse("b", "a: $nope\nc: $gone"));
  assert.ok(e instanceof PsiErrors);
  assert.ok(e instanceof Error);
  assert.equal(e.name, "PsiErrors");
  assert.equal(e.errors.length, 2);
  assert.deepEqual({ ...e.errors[0], message: undefined, hint: undefined },
    { kind: "UnresolvedSubstitution", source: "b", line: 1, column: 4, message: undefined, hint: undefined });
  assert.match(e.message, /^2 errors in 1 source\nb\n  1:4: /);
});

test("check gives the errors of the syntax alone", () => {
  assert.deepEqual(check("c", "a: 1"), []);
  const errors = check("c", "a: $nope\nb: [");
  assert.equal(errors.length, 1);
  assert.equal(errors[0].line, 2);
});

test("an error's kind is its type in cfg-psi, which tells a marker that is none from a broken source", () => {
  assert.deepEqual(check("c", "b: \"\"\"|\n  x\n  \"\"\"\n").map((e) => e.kind), ["UnknownMarker"]);
  assert.deepEqual(check("c", "a: 1\nb:c\n").map((e) => e.kind), ["ColonWithoutSpace"]);
});

test("#include is unknown, and its name reserved", () => {
  const e = errorsOf(() => parse("s", "#include(file: x)*"));
  assert.match(e.errors[0].message, /include/);
  const built = errorsOf(() => loader({ directives: { include: { apply: () => undefined } } }));
  assert.ok(built instanceof PsiBuildErrors);
  assert.equal(built.errors.length, 1);
});

test("#prop and #env read what the loader is given, nothing by default", () => {
  assert.ok(errorsOf(() => parse("s", "a: #env(HOME)")) instanceof PsiErrors);
  const load = loader({ properties: { "app.port": "80" }, environment: { HOME: "/h" } });
  assert.deepEqual(load.parse("s", "a: #env(HOME)\nb: #prop(\"app.port\")"), { a: "/h", b: "80" });
});

test("a directive is given its arguments as nodes, late when a substitution stands among them", () => {
  const load = loader({
    directives: {
      kinds: { parameters: ["a", { name: "b", required: false }],
        apply: args => Object.entries(args).map(([key, node]) => key + ":" + node.kind + ":" + (node.tag?.name ?? "")).join(",") },
    },
  });
  assert.deepEqual(load.parse("s", "m { x: 1 }\nk: #kinds($m, @t [1])"),
    { m: { x: "1" }, k: "a:map:,b:seq:t" });
});

test("a directive gives values, nodes, tagged values, parsed sources and nothing", () => {
  const load = loader({
    directives: {
      value: { parameters: ["k", { name: "o", required: false }],
        apply: (args, context) => ({ k: args.k, o: args.o, n: 3, f: false, skip: undefined, at: context.source }) },
      node: { apply: () => parseNode("n", "z: @y 1").get("z") },
      tag: { apply: () => tagged("q", [1, tagged("r", "s")]) },
      parsed: { apply: (args, context) => context.parse("inner", "p: 1\nq: $a.k") },
      none: { apply: () => undefined },
      nested: { apply: () => tagged("outer", tagged("inner", "v")) },
      tagnode: { apply: () => tagged("t", parseNode("n", "z: @y 1").get("z")) },
    },
  });
  const root = load.parseNode("d", "a: #value(k: 1)\nb: #node()\nc: #tag()\nd: #parsed()\ne: #none()");
  const outer = load.parseNode("o", "n: #nested()\nt: #tagnode()");
  assert.equal(outer.get("n").tag.name, "outer");
  assert.equal(outer.get("t").tag.name, "t");
  assert.deepEqual(root.toJS(), { a: { k: "1", n: "3", f: "false", at: "d" }, b: "1", c: ["1", "s"], d: { p: "1", q: "1" } });
  assert.equal(root.get("d").get("q").location.source, "inner");
  assert.equal(root.get("b").tag.name, "y");
  assert.equal(root.get("b").tag.location.description, "d:2:4 (#node from n:1:4)");
  assert.equal(root.get("c").tag.name, "q");
  assert.equal(root.get("a").get("k").location.line, 1);
  assert.equal(root.get("c").get(1).tag.name, "r");
});

test("a secret is told by its node, hidden when written, given in the clear as plain JavaScript", () => {
  const root = parseNode("s", "a: !\"p@ss\"\nb: x\nc: !{ d: 1 }");
  assert.equal(root.get("a").secret, true);
  assert.equal(root.get("a").value, "p@ss");
  assert.equal(root.get("b").secret, false);
  assert.equal(root.get("c").get("d").secret, true);
  assert.equal(root.toString(), "a: !\"***\"\nb: x\nc:\n  d: !\"***\"\n");
  assert.equal(root.get("a").toString(), "!\"***\"");
  assert.deepEqual(root.toJS(), { a: "p@ss", b: "x", c: { d: "1" } });
  assert.deepEqual(parse("s", "a: !\"p@ss\""), { a: "p@ss" });
  assert.ok(!inspect(root, { depth: 10, showHidden: true }).includes("p@ss"));
  assert.ok(!inspect(root.get("a"), { depth: 10, showHidden: true }).includes("p@ss"));
  const load = loader({
    directives: {
      hidden: { apply: () => secret({ user: "u", pass: tagged("t", "p") }) },
      again: { parameters: ["n"], apply: args => args.n },
    },
  });
  const loaded = load.parseNode("d", "a: #hidden()\nb: !\"q\"\nc: #again(n: $b)");
  assert.equal(loaded.get("a").get("user").secret, true);
  assert.equal(loaded.get("a").get("pass").secret, true);
  assert.equal(loaded.get("a").get("pass").tag.name, "t");
  assert.equal(loaded.get("c").secret, true);
  assert.equal(loaded.get("c").toString(), "!\"***\"");
  try {
    parse("s", "a: !\"x\\qy\"");
    assert.fail("no error");
  } catch (e) {
    assert.equal(e.errors[0].kind, "InvalidEscape");
    assert.equal(e.errors[0].message, "unknown escape '***'");
  }
});

test("a handler fails by throwing HandlerError; anything else goes on", () => {
  const load = loader({
    directives: {
      fails: { apply: () => { throw new HandlerError("no", "try"); } },
      breaks: { apply: () => { throw new RangeError("bug"); } },
    },
  });
  const e = errorsOf(() => load.parse("e", "x: #fails()"));
  assert.ok(e instanceof PsiErrors);
  assert.equal(e.errors[0].message, "'#fails': no");
  assert.equal(e.errors[0].hint, "try");
  assert.ok(errorsOf(() => load.parse("e", "x: #breaks()")) instanceof RangeError);
  assert.equal(new HandlerError("m").hint, undefined);
});

test("a value too deep or with a cycle fails its directive", () => {
  const cycle = {};
  cycle.self = cycle;
  const load = loader({ depthLimit: 8, directives: { cycle: { apply: () => cycle } } });
  const e = errorsOf(() => load.parse("f", "x: #cycle()"));
  assert.match(e.errors[0].message, /deeper than the depth limit, 8/);
});

test("a value that holds one object many times is converted once, the node limit stopping what it grows to", () => {
  let doubled = "leaf";
  for (let i = 0; i < 40; i++) doubled = { a: doubled, b: doubled };
  const shared = { x: 1 };
  const load = loader({ nodeLimit: 1000, directives: { doubled: { apply: () => doubled }, shared: { apply: () => ({ p: shared, q: [shared] }) } } });
  const e = errorsOf(() => load.parse("g", "x: #doubled()"));
  assert.deepEqual(e.errors.map((e) => e.kind), ["FragmentTooLarge"]);
  assert.deepEqual(load.parse("g", "x: #shared()"), { x: { p: { x: "1" }, q: [{ x: "1" }] } });
});

test("what tagged() and secret() made cannot be changed, nor made to hold itself", () => {
  const t = tagged("t", null);
  const s = secret(null);
  assert.throws(() => { t.value = t; }, TypeError);
  assert.throws(() => { t.tag = 42; }, TypeError);
  assert.throws(() => { s.value = s; }, TypeError);
  const around = [];
  around.push(secret(around), tagged("t", around));
  const e = errorsOf(() => loader({ depthLimit: 8, directives: { d: { apply: () => around } } }).parse("s", "a: #d"));
  assert.match(e.errors[0].message, /deeper than the depth limit, 8/);
});

test("values marked and tagged many times over are marked and tagged once", () => {
  let wrapped = "v";
  for (let i = 0; i < 100000; i++) wrapped = secret(tagged("t" + i, wrapped));
  assert.equal(loader({ directives: { d: { apply: () => wrapped } } }).parseNode("s", "a: #d").toString(),
    'a: @t99999 !"***"\n');
});

test("a secret that holds one object or node many times is hidden once, the node limit stopping what it grows to", () => {
  let doubled = "leaf";
  for (let i = 0; i < 60; i++) doubled = [doubled, doubled];
  const shared = { x: 1 };
  const node = parseNode("n", "y: [p, null]");
  const load = loader({ nodeLimit: 1000, directives: {
    doubled: { apply: () => secret(doubled) },
    shared: { apply: () => [shared, secret([shared, node]), node] },
  } });
  const e = errorsOf(() => load.parse("g", "x: #doubled"));
  assert.deepEqual(e.errors.map((e) => e.kind), ["FragmentTooLarge"]);
  assert.equal(load.parseNode("g", "x: #shared").toString(),
    'x:\n  - x: 1\n  - - x: !"***"\n    - y:\n        - !"***"\n        - null\n  - y:\n      - p\n      - null\n');
});

test("a transformer giving a node past the node limit fails", () => {
  let doubled = "leaf";
  for (let i = 0; i < 100; i++) doubled = { a: doubled, b: doubled };
  const load = loader({ nodeLimit: 4, transformers: {
    doubled: { to: "node", apply: () => () => doubled },
    hidden: { to: "node", apply: () => () => secret(doubled) },
    four: { to: "node", apply: () => () => ["a", "b", "c"] },
    five: { to: "node", apply: () => () => ["a", "b", "c", "d"] },
  } });
  const given = name => load.parse("g", `a: x\nb: "{$a; ${name} ~> join(\"\")}"`);
  for (const name of ["doubled", "hidden", "five"])
    assert.match(errorsOf(() => given(name)).errors[0].message, /larger than the node limit, 4/);
  assert.equal(given("four").b, "abc");
});

test("transformers run over blocks, values and nodes", () => {
  const load = loader({
    transformers: {
      up: { from: "string", apply: () => value => value.toUpperCase() },
      count: { parameters: [{ name: "plus", required: false }],
        apply: args => node => String(node.length + Number(args.plus ?? 0)) },
    },
  });
  assert.deepEqual(load.parse("m", 'a: """<; up\n  hi\n  """\nz: [1, 2]\nc: "{$z; count(plus: 1)}"'),
    { a: "HI", z: ["1", "2"], c: "3" });
});

test("an argument left out is undefined, whatever it is called", () => {
  const names = ["constructor", "toString", "__proto__"];
  const parameters = names.map(name => ({ name, required: false }));
  const given = args => names.filter(name => args[name] !== undefined).join("+");
  const load = loader({
    directives: { given: { parameters, apply: given } },
    transformers: { given: { parameters, from: "string", apply: args => () => given(args) } },
  });
  assert.deepEqual(load.parse("o", 'a: #given\nb: #given(toString: 1)\nc: "{$b; given}"\nd: "{$b; given(__proto__: 1)}"'),
    { a: "", b: "toString", c: "", d: "__proto__" });
});

test("a formatter formats what a call in a string gives, early or late", () => {
  const load = loader({
    directives: { list: { parameters: [{ name: "n", required: false }], apply: args => args.n ?? ["a", "b"] } },
    transformers: { count: { apply: () => node => String(node.length) } },
  });
  assert.deepEqual(load.parse("f", 'z: [1, 2, 3]\na: "{#list; join(\"+\")}"\nb: "{#list($z); count}"'),
    { z: ["1", "2", "3"], a: "a+b", b: "3" });
});

test("a formatter chains transformers between nodes and strings", () => {
  const load = loader({
    transformers: {
      shout: { from: "string", apply: () => text => text.toUpperCase() },
      pair: { to: "node", apply: () => node => [node.value, node.value] },
      wrapped: { from: "string", to: "node", apply: () => text => ["<" + text + ">"] },
    },
  });
  assert.deepEqual(load.parse("c", 'a: x\nb: "{$a; pair ~> join(\"-\") ~> shout}"\nc: "{$a; wrapped ~> join(\"\")}"'),
    { a: "x", b: "X-X", c: "<x>" });
  const e = errorsOf(() => load.parse("c", 'a: x\nb: "{$a; pair}"'));
  assert.deepEqual(e.errors.map((e) => e.kind), ["NoEncoder"]);
  assert.ok(errorsOf(() => loader({ transformers: { t: { from: "number", apply: () => x => x } } })) instanceof TypeError);
});

test("a node a transformer gives back as it was given keeps its path", () => {
  const load = loader({
    transformers: {
      same: { to: "node", apply: () => node => node },
      where: { apply: () => node => node.path + "|" + node.toString() },
    },
  });
  assert.deepEqual(load.parse("k", 'a { b: x }\nc: "{$a; same ~> where}"'), { a: { b: "x" }, c: "a|b: x" });
});

test("a value of the wrong type is a TypeError", () => {
  assert.ok(errorsOf(() => parse(1, "x")) instanceof TypeError);
  assert.ok(errorsOf(() => loader({ depthLimit: 1.5 })) instanceof TypeError);
  assert.ok(errorsOf(() => loader({ directives: { d: {} } })) instanceof TypeError);
  const load = loader({
    directives: { d: { apply: () => () => 1 } },
    transformers: { m: { from: "string", apply: () => () => 1 } },
  });
  assert.ok(errorsOf(() => load.parse("t", "x: #d()")) instanceof TypeError);
  assert.ok(errorsOf(() => load.parse("t", 'x: """; m\n  a\n  """')) instanceof TypeError);
});

test("loader reports every error of its options at once", () => {
  const e = errorsOf(() => loader({ depthLimit: 0, nodeLimit: -1, transformers: { join: { apply: () => v => v } } }));
  assert.ok(e instanceof PsiBuildErrors);
  assert.equal(e.errors.length, 3);
  assert.match(e.message, /^3 errors in the loader's configuration\n/);
});
