// what is not exported below is only declared here, and is nothing the package has
export {};

/** A loaded tree as plain JavaScript: every scalar a string, since Psi types nothing, tags dropped, and secrets in the
 * clear, as nothing marks a string: log a node instead, whose `toString` hides them. A key that reads as an array
 * index, such as `"1"`, comes first in an object, as JavaScript orders them; `parseNode` keeps the order. */
export type Value = string | null | Value[] | { [key: string]: Value };

/** What a directive may give as a value: numbers and booleans are written as JavaScript writes them, a field
 * `undefined` is left out, a node is itself, a tagged value takes its tag, and a value marked secret is one, its every
 * scalar. */
export type Input =
  string | number | boolean | null | Input[] | { [key: string]: Input | undefined } | Node | Tagged | Secret;

export interface Location {
  /** Where the value stands in a source; undefined for one set at launch, or given in JavaScript. */
  readonly source: string | undefined;
  readonly line: number | undefined;
  readonly column: number | undefined;
  /** Where it was written and, for a substituted value, where it was taken from. */
  readonly description: string;
}

/** A tag written on a node: its name, `@x` giving `x`, and where it was written, which is not always where its node
 * stands, as when a map merged keeps an earlier tag. */
export interface Tag {
  readonly name: string;
  readonly location: Location;
}

interface NodeBase {
  /** The tag written, with where it was written. */
  readonly tag: Tag | undefined;
  readonly location: Location;
  /** The path from the root, as Psi writes it: `server.hosts[0]`. */
  readonly path: string;
  /** This node as plain JavaScript. */
  toJS(): Value;
  /** This node written as Psi. */
  toString(): string;
}

export interface ScalarNode extends NodeBase {
  readonly kind: "scalar";
  /** The text, a secret's too: `toString` writes a secret `!"***"`, but this and `toJS()` give it as it is. */
  readonly value: string;
  /** Whether the source marked it secret, `!"…"`, or it took a secret. */
  readonly secret: boolean;
}

export interface NullNode extends NodeBase {
  readonly kind: "null";
}

export interface MapNode extends NodeBase {
  readonly kind: "map";
  readonly size: number;
  /** In the order they first appeared. */
  keys(): string[];
  get(key: string): Node | undefined;
  entries(): [string, Node][];
}

export interface SeqNode extends NodeBase {
  readonly kind: "seq";
  readonly length: number;
  get(index: number): Node | undefined;
  items(): Node[];
}

export type Node = ScalarNode | NullNode | MapNode | SeqNode;

export interface PsiError {
  /** The error's type as cfg-psi names it, such as `"UnknownMarker"` or `"ExpectedColon"`, for a program to tell
   * errors apart. Which kinds there are may change in any release, as may the texts of the message and the hint. */
  readonly kind: string;
  readonly source: string;
  readonly line: number;
  readonly column: number;
  readonly message: string;
  readonly hint: string | undefined;
}

/** Thrown by a load: every error it found; `message` is the whole report, grouped by source. */
export class PsiErrors extends Error {
  private constructor();
  readonly errors: PsiError[];
}

/** Thrown by `loader` for options that are wrong: every error of them at once. A value of the wrong type is a
 * `TypeError` instead. */
export class PsiBuildErrors extends Error {
  private constructor();
  readonly errors: string[];
}

/** Thrown by a handler to fail: reported at the call, with `hint` under it. Anything else a handler throws is not
 * caught, and goes on out of the load. */
export class HandlerError extends Error {
  constructor(message: string, hint?: string);
  readonly hint: string | undefined;
}

/** A parameter: a bare name is required, and so is `{ name }` unless `required` is `false`. */
export type Parameter = string | { name: string; required?: boolean };

declare abstract class TaggedValue {
  private constructor();
  private readonly tagged: true;
  readonly tag: string;
  readonly value: Input;
}

declare abstract class SecretValue {
  private constructor();
  private readonly secret: true;
  readonly value: Input;
}

/** A value with a tag, as `@tag value` writes it: made by `tagged` alone, an object of the same fields being a map. */
export type Tagged = TaggedValue;

/** A value marked secret, as `!value` writes it: made by `secret` alone, an object of the same field being a map, its
 * scalars in the clear. */
export type Secret = SecretValue;

/** A value marked secret, as `!value` writes it: its every scalar a secret. */
export function secret(value: Input): Secret;

/** A source `DirectiveContext.parse` parsed, opaque: given back by a directive, alone. */
export interface Parsed {
  readonly __parsed: unique symbol;
}

/** A value with a tag, as `@tag value` writes it; a tag written inside it gives way. */
export function tagged(tag: string, value: Input): Tagged;

/** What a directive gives: a value, a parsed source, or `undefined`, nothing at all, which leaves out the field. */
export type Fragment = Input | Parsed | undefined;

export interface DirectiveContext {
  /** Where the call stands: its `#`. */
  readonly location: Location;
  /** The name of the source the call stands in. */
  readonly source: string;
  /** Parses a source held as text, named `name` in locations, its directives expanded; its errors are reported where
   * it is used. */
  parse(name: string, text: string): Parsed;
}

/** `#name(…)`, expanded while the source is read, or, with a substitution among its arguments, once substitutions are
 * resolved. */
export interface Directive {
  readonly parameters?: Parameter[];
  /** The arguments given, by parameter name, each the node it is: a scalar, null, a map or a sequence. `args` has no
   * prototype, so one left out is `undefined` whatever its name. */
  apply(args: Record<string, Node>, context: DirectiveContext): Fragment;
}

/**
 * A link of a formatter, `{$path; name(…) ~> …}` or `{#call(…); name(…)}` in quotes, or `"""<; name(…)` on a block:
 * called with its arguments when the source is read, the function it gives, when the substitution is resolved, with
 * what the link before it gave, or the node found, the node the call gave or the block. It takes a node unless `from` says a string, and gives a string unless
 * `to` says a node; a chain starts from a node and ends in a string, and a string between links is a scalar's text
 * where a node is taken from the start.
 */
export type Transformer =
  | (Linked & {
      readonly from?: "node";
      readonly to?: "string";
      apply(args: Record<string, string>): (node: Node) => string;
    })
  | (Linked & {
      readonly from?: "node";
      readonly to: "node";
      apply(args: Record<string, string>): (node: Node) => Input;
    })
  | (Linked & {
      readonly from: "string";
      readonly to?: "string";
      apply(args: Record<string, string>): (text: string) => string;
    })
  | (Linked & {
      readonly from: "string";
      readonly to: "node";
      apply(args: Record<string, string>): (text: string) => Input;
    });

/** What every transformer has. */
export interface Linked {
  readonly parameters?: Parameter[];
}

export interface Options {
  directives?: Record<string, Directive>;
  transformers?: Record<string, Transformer>;
  /** Directives turned off for good, a built-in one among them. */
  disabledDirectives?: string[];
  /** What `#prop` reads; nothing by default. */
  properties?: Record<string, string>;
  /** What `#env` reads; nothing by default. */
  environment?: Record<string, string>;
  /** How deep the tree loaded may go; 128 by default. */
  depthLimit?: number;
  /** How many nodes substitutions and directives may add, and one value a transformer gives may hold; 1 000 000 by
   * default. */
  nodeLimit?: number;
  /** How many characters concatenations may build; 10 000 000 by default. */
  characterLimit?: number;
}

export interface Loader {
  /** Loads a source held as text, named `name` in locations; throws PsiErrors. */
  parse(name: string, text: string): { [key: string]: Value };
  /** The same as nodes: tags, locations and the order of keys kept. */
  parseNode(name: string, text: string): MapNode;
  /**
   * The errors of the syntax alone, in the order of their lines and columns, for an editor: nothing read and no
   * directive run, each transformer only called with its arguments, which it checks with no effect of its own, and the
   * types of each formatter's chain checked.
   */
  check(name: string, text: string): PsiError[];
}

/** A loader with handlers and limits of its own; throws PsiBuildErrors. */
export function loader(options?: Options): Loader;

/** Loads a source held as text with the loader with nothing added; throws PsiErrors. */
export function parse(name: string, text: string): { [key: string]: Value };
export function parseNode(name: string, text: string): MapNode;
export function check(name: string, text: string): PsiError[];
