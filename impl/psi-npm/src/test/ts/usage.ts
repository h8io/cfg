// What a program in TypeScript writes against @h8io/psi, checked by tsc and never run: node --test runs the package.
// Each @ts-expect-error marks what the declarations must refuse; tsc fails when it is no longer refused.
import {
  check,
  type Directive,
  type Transformer,
  HandlerError,
  loader,
  type Loader,
  type Location,
  type MapNode,
  type Node,
  type Options,
  parse,
  parseNode,
  type PsiError,
  PsiBuildErrors,
  PsiErrors,
  type Tag,
  tagged,
  secret,
  type Secret,
  type Tagged,
  type Input,
  // @ts-expect-error the class behind Secret is not in the package
  SecretValue,
  type Value,
} from "@h8io/psi";

export const plain: { [key: string]: Value } = parse("app.psi", "a: 1");
export const port: Value = plain["port"];

export const root: MapNode = parseNode("app.psi", "a: 1");
export const keys: string[] = root.keys();

/** A node's kind narrows its type. */
export function describe(node: Node | undefined): string {
  if (node === undefined) return "nothing";
  switch (node.kind) {
    case "scalar":
      return node.value;
    case "null":
      return "null";
    case "map":
      return node.entries().map(([key, child]) => key + "=" + describe(child)).join(",");
    case "seq":
      return node.items().map(describe).join(",") + " of " + node.length.toString();
  }
}

export const where: string = root.location.description;
export const line: number | undefined = root.location.line;
export const tag: string | undefined = root.tag?.name;
export const tagAt: Location | undefined = root.tag?.location;

export const errors: PsiError[] = check("app.psi", "a: [");
export const kinds: string[] = errors.map((e) => e.kind);

export function report(e: unknown): string {
  if (e instanceof PsiErrors) return e.errors.map(error => error.message + (error.hint ?? "")).join("\n");
  if (e instanceof PsiBuildErrors) return e.errors.join("\n");
  return String(e);
}

const version: Directive = {
  parameters: ["name", { name: "optional", required: false }],
  apply: (args, context) => {
    const arg = args["name"];
    if (arg === undefined) throw new HandlerError("no name", "give one");
    if (arg.kind !== "scalar") throw new HandlerError("name takes a scalar, not a " + arg.kind);
    const name: string = arg.value;
    const hiddenName: boolean = arg.secret;
    if (hiddenName) throw new HandlerError("name takes no secret");
    if (name === "nothing") return undefined;
    if (name === "parsed") return context.parse("inner", "x: 1");
    if (name === "node") return root;
    // @ts-expect-error: an argument is a node, not a string
    const text: string = args["name"];
    return { name: arg, text, major: 1, stable: true, none: null, list: [1, "two"], tagged: tagged("t", [1]), hidden: secret({ pass: "p" }) };
  },
};

export const hidden: Secret = secret("p");
export const marked: Tagged = tagged("t", 1);

// @ts-expect-error a secret is made by secret(): an object of its field is a map, written in the clear
export const unhidden: Secret = { value: "p" };

// @ts-expect-error a copy of a secret is no secret
export const copied: Secret = { ...secret("p") };

// @ts-expect-error a tagged value is made by tagged()
export const unmarked: Tagged = { tag: "t", value: 1 };

/** An object of the same fields is a map. */
export const map: Input = { tag: "t", value: "p" };

/** A handler may be an object of a class. */
class Named implements Directive {
  readonly parameters = ["name"];
  private readonly prefix = "x-";
  apply(args: Record<string, Node>): Input {
    return this.prefix + describe(args["name"]);
  }
}

class Upper {
  readonly from = "string";
  apply(): (text: string) => string {
    return text => text.toUpperCase();
  }
}

loader({ directives: { named: new Named() }, transformers: { upper: new Upper() } });

const count: Transformer = {
  apply: () => node => (node.kind === "seq" ? node.length : 1).toString(),
};

const shout: Transformer = { from: "string", apply: () => text => text.toUpperCase() };

const listed: Transformer = { to: "node", apply: () => node => [node.kind] };

// @ts-expect-error a transformer takes a node or a string, nothing else
const numeric: Transformer = { from: "number", apply: () => (n: number) => String(n) };

// @ts-expect-error a transformer that gives a string gives no array
const unlisted: Transformer = { apply: () => node => [node.kind] };

const options: Options = {
  directives: { version },
  transformers: { count, shout, listed },
  disabledDirectives: ["env"],
  properties: { "app.port": "80" },
  environment: {},
  depthLimit: 64,
  nodeLimit: 1000,
  characterLimit: 1000,
};

export const load: Loader = loader(options);
export const defaults: Loader = loader();
export const hinted: string | undefined = new HandlerError("message").hint;

// @ts-expect-error a source is named by a string
parse(1, "a: 1");

/** Whether `A` and `B` are the same type, not merely assignable one to the other. */
type Equal<A, B> = (<T>() => T extends A ? 1 : 2) extends <T>() => T extends B ? 1 : 2 ? true : false;

export const exactValue: Equal<Value, string | null | Value[] | { [key: string]: Value }> = true;
export const exactKinds: Equal<Node["kind"], "scalar" | "null" | "map" | "seq"> = true;
export const exactTag: Equal<Node["tag"], Tag | undefined> = true;

// @ts-expect-error a node has no value until its kind says it is a scalar
export const unnarrowed: string = root.get("a")?.value;

// @ts-expect-error PsiErrors is thrown by a load, never built
new PsiErrors();

loader({
  // @ts-expect-error a limit is a number
  depthLimit: "64",
});

loader({
  directives: {
    // @ts-expect-error a directive gives no function
    bad: { apply: () => () => 1 },
  },
});

loader({
  // @ts-expect-error a loader has no markers of its own
  markers: { bad: { apply: () => "" } },
});
