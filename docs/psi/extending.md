# Psi: extending

A loader [built](api.md#building-a-loader) with `withDirective` and `withTransformer` reads directives and the
transformers of formatters of a program's own. Each is registered under the name the files call it by, which is the
loader's to give, not the handler's: a handler's messages do not name it, the report putting the name it was called by
in front.

## Directives

How a directive is written, and what it may give where it stands, is [Directives](directives.md).

A handler declares its parameters and gets the arguments as a map keyed by them, each the node written or, for a
[late call](directives.md#arguments), found: a scalar, `null`, a map or a sequence. `Directive.text(arguments, name)`
reads one as text, an error for anything but a scalar, which a handler that takes text gives back. It also gets a
context: where the call stands, the name and URL of the source holding it, a way to parse another Psi source, a search
for the target its arguments name as `#include`'s do, each candidate opened by a function of the handler's (`find`,
with `Target.parameters`), a way to read a URL's bytes under the load's limits on reading (`read`), and the name what it reads goes by
(`nameOf`). A loader built with [`disableReading`](api.md#building-a-loader) reads nothing through it: `find` fails as
a target that cannot be read, and `parse` and `read` as `ReadingDisabled`. It gives back
an error of its own or a `Fragment`: a Psi source the context parsed, any `cfg` node, `Fragment(node)`, or nothing,
`Fragment.None`, which adds no field among fields, leaves the field or element out as a value, and is the empty
string in quotes, `{#name(…)}`, where anything but a scalar `Node` is an error. The nodes of a
fragment count against the load's node limit, every use of it again, except a source the context parsed, the first
time it is used in the load that parsed it.

A [secret](secrets.md) among the arguments makes all a handler gives secret, each of its scalars, since it may give an
argument back; a handler gives a secret of its own as a `Node.IScalar.Secret`. A call inside a value marked `!` gets
every argument as a secret. A handler given a secret that fails is
reported by its name and place alone, its error left out, as it may quote the secret; a transformer is too.

This one gives the name of the host the program runs on, `#hostname`, or its first label alone,
`#hostname(short: true)`: a value of the machine's, as `#env` gives one of the environment. It reads nothing; one that
reads, as `#text` does, finds its target and reads it through the context, `find`, `read` and `nameOf` above, and
`cfg-psi-yaml` and `cfg-psi-hocon` are built that way ([Directives](directives.md#importing-yaml-and-hocon)). The name
comes from a function it is given, so that a test, and this page, fix it, as `withClock` fixes `#now`'s moment; what
it gives is located at the call with the host behind it, `(#hostname from the host)`:

```scala mdoc:silent:reset-object
import h8io.cfg.{Id, Location, Node}
import h8io.cfg.impl.psi.*

import java.net.UnknownHostException
import java.nio.charset.StandardCharsets

final case class ShortNotFlag(value: String) extends DirectiveError {
  def message: String = "short is true or false, not " + value
}

final case class HostUnknown(reason: String) extends DirectiveError {
  def message: String = "the name of the host is not known: " + reason

  override def hint: Option[String] = Some("give the host a name, or the call a default of the source's")
}

case object TheHost extends Location {
  def description: String = "the host"
}

final class Hostname(lookup: () => String) extends Directive {
  def parameters: Seq[Parameter] = Seq(Parameter("short", required = false))

  def apply(arguments: Node.IMap[Id.Root], context: DirectiveContext): Either[DirectiveError, Fragment] =
    Directive.text(arguments, "short").flatMap {
      case None | Some("false") => Right(false)
      case Some("true") => Right(true)
      case Some(other) => Left(ShortNotFlag(other))
    }.flatMap { short =>
      // the exception's text kept, not the exception, which equals none but itself
      try {
        val name = lookup()
        Right(Fragment(Node.IScalar.Plain(Id.Root, None, if (short) name.takeWhile(_ != '.') else name, TheHost)))
      } catch { case e: UnknownHostException => Left(HostUnknown(e.getMessage)) }
    }
}
```

A program registers it with the system's lookup, `new Hostname(() => java.net.InetAddress.getLocalHost.getHostName)`.

Nothing a source holds should make a handler throw: what it fails with is reported at the call, its `message` and
`hint` under the directive's name, and the call gives nothing; loading goes on. What a handler throws is not caught,
and reaches the program that loads. A node a fragment brings keeps its own location behind the call's.

An error is compared by value: a source included from two places is parsed twice, its calls with it, and two errors
equal at one call are reported once. One holding an exception, which equals only itself, would be reported twice, so
a handler keeps the exception's text instead.

## Transformers

A formatter turns what a substitution finds into text, `{$path; name(arguments)}` in quotes
([Substitutions](substitutions.md#formatters)), what a call gives, `{#call(…); name(arguments)}`, or a block's value,
`"""<; name(arguments)` on its opening line ([Syntax](syntax.md#text-over-several-lines)): a chain of transformers,
each given what the one before gave. A `Transformer[I, O]` takes an `I` and gives an `O`, and says
which, `in` and `out`, as an `h8io.reflect.Type`, which knows `List[Int]` from `List[String]` and is summoned by a macro,
`Type[Int]`; on Scala 2.13 the macro needs the compiler's reflection API, `"org.scala-lang" % "scala-reflect" %
scalaVersion.value % Provided` among a build's dependencies. `Decoder[O]` is one that takes a node, and `Encoder[I]` one
that gives a string.

The types are checked when a source is read: what a link gives conforms to what the next takes, and where a chain does
not start from a node or end in a string, the loader puts its default decoder of the first link's type before it, or
its default encoder of the last one's after it, the type matched exactly: in `{$at; instant ~> iso}` a default decoder
may stand at the `;` and a default encoder at the `}`, never at a `~>`. `withDefaultDecoder` and
`withDefaultEncoder` register one, a type having one at most; a default takes no arguments, a file having no place for
them, and is called with none once, when the loader is built. Every loader decodes `String`, a scalar's text, so that a
transformer of text needs nothing more. A decoder named in the file starts its chain itself, the default then not
called: two ways to read one type, the default and one named.

A transformer is called in two steps: with its arguments when the source is read, so that what it refuses is reported
with the errors of the syntax, and then with its value, the node resolved at the position it is defined at, or at the
root for what a call gave, the block itself, or what the link before it gave. Each step gives an error of its own or what comes next: a
function, then the value.

The first step runs whenever a source is read, a `check` included, which runs nothing else: it looks at its arguments
and nothing more, and has no effect of its own. The second runs only as a source is loaded.

The position a node is at is where the path leads in the tree as written: a relative one that goes through a sequence
into an element takes the element's index as it stands among the others written, before what an injection among them
brings in, and a node so found may stand further on in the sequence loaded.

`pad` pads text, which the default decoder of `String` gives it from a scalar; `base64` decodes text, a block's for
one; `Number` reads a scalar as an `Int`, a default decoder, and `hex` writes one in hexadecimal:

```scala mdoc:silent
import h8io.reflect.Type

import java.util.Base64

final case class InvalidWidth(width: String) extends TransformerError {
  def message: String = "the width " + width + " is not a positive integer"
}

final case class NotANumber(text: String) extends TransformerError {
  def message: String = text + " is not a number"
}

object Pad extends Transformer[String, String] {
  def in: Type[String] = Type[String]
  def out: Type[String] = Type[String]
  def parameters: Seq[Parameter] = Seq(Parameter("width", required = true), Parameter("with", required = false))

  def apply(arguments: Node.IMap[Id.Root]): Either[TransformerError, String => Either[TransformerError, String]] =
    (arguments("width"), arguments("with")) match {
      case (Node.IScalar(_, _, width, _), padding) =>
        val pad = padding match {
          case Node.IScalar(_, _, value, _) => value
          case _ => " "
        }
        width.toIntOption.filter(_ > 0).toRight(InvalidWidth(width)).map { n =>
          value => Right(pad * (n - value.length) + value)
        }
      // a required argument is always given, and as a scalar
      case _ => Left(InvalidWidth(""))
    }
}

final class NotBase64(cause: IllegalArgumentException) extends TransformerError {
  def message: String = "not Base64: " + cause.getMessage

  override def hint: Option[String] = Some("write the value in Base64, or leave out the transformer")
}

object Base64Text extends Transformer[String, String] {
  def in: Type[String] = Type[String]
  def out: Type[String] = Type[String]
  def parameters: Seq[Parameter] = Nil

  def apply(arguments: Node.IMap[Id.Root]): Either[TransformerError, String => Either[TransformerError, String]] =
    Right { value =>
      try Right(new String(Base64.getMimeDecoder.decode(value), StandardCharsets.UTF_8))
      catch { case e: IllegalArgumentException => Left(new NotBase64(e)) }
    }
}

object Number extends Decoder[Int] {
  def in: Type[Node.Some] = Type[Node.Some]
  def out: Type[Int] = Type[Int]
  def parameters: Seq[Parameter] = Nil

  def apply(arguments: Node.IMap[Id.Root]): Either[TransformerError, Node.Some => Either[TransformerError, Int]] =
    Right {
      case Node.IScalar(_, _, value, _) => value.toIntOption.toRight(NotANumber(value))
      case other => Left(NotANumber(other.toString))
    }
}

object Hex extends Transformer[Int, String] {
  def in: Type[Int] = Type[Int]
  def out: Type[String] = Type[String]
  def parameters: Seq[Parameter] = Nil

  def apply(arguments: Node.IMap[Id.Root]): Either[TransformerError, Int => Either[TransformerError, String]] =
    Right(n => Right(Integer.toHexString(n)))
}
```

## Together

```scala mdoc:silent
val loader =
  Psi.builder
    .withDirective("hostname", new Hostname(() => "web-01.example.com"))
    .withTransformer("base64", Base64Text)
    .withTransformer("pad", Pad)
    .withTransformer("hex", Hex)
    .withDefaultDecoder(Number)
    .build
    .fold(e => sys.error(e.toString), identity)
```

```scala mdoc:invisible
// The source the example below loads, as `app`: a Scala string cannot hold three double quotes, QQQ stands for them
val app =
  ("host: #hostname\nlog: \"/var/log/{#hostname(short: true)}.log\"\nport: 5432\npadded: \"{$port; pad(8, with: 0)}\"\n" +
    "address: \"0x{$port; hex ~> pad(8, with: 0)}\"\ngreeting: QQQ; base64\n  aGVsbG8sIHdvcmxk\n  QQQ\n").replace("QQQ", "\"\"\"")
```

With the host named `web-01.example.com`:

```
host: #hostname
log: "/var/log/{#hostname(short: true)}.log"
port: 5432
padded: "{$port; pad(8, with: 0)}"
address: "0x{$port; hex ~> pad(8, with: 0)}"
greeting: """; base64
  aGVsbG8sIHdvcmxk
  """
```

```scala mdoc
println(loader.parse("app.psi", app).fold(_.message, _.toString))
```

A transformer that fails is reported at its name, with its handler's message and hint, whichever step it fails at,
on a block too, and so is a chain whose types do not meet. Arguments it refuses are reported with the errors of the
syntax, before any substitution is resolved, so the second error waits for the first to be fixed; a default decoder
fails at the substitution, saying where what it decodes is; a directive's own error, the last, at the call under
its name:

```scala mdoc
// a Scala string cannot hold three double quotes: QQQ stands for them
println(loader.parse("app.psi", "key: QQQ; base64\n  not base64!\n  QQQ".replace("QQQ", "\"\"\"")).fold(_.message, _.toString))
println(loader.parse("app.psi", "a: \"{$b; pad(-1)}\"\nb: x\nc: \"{$d; pad(3)}\"\nd: [x]").fold(_.message, _.toString))
println(loader.parse("app.psi", "b: x\nc: \"{$d; pad(3)}\"\nd: [x]").fold(_.message, _.toString))
println(loader.parse("app.psi", "a: \"{$b; pad(3) ~> hex}\"\nb: x").fold(_.message, _.toString))
println(loader.parse("app.psi", "c: \"{$d; hex}\"\nd: x").fold(_.message, _.toString))
println(loader.parse("app.psi", "h: #hostname(short: maybe)").fold(_.message, _.toString))
```

A builder reports every error of its configuration at once:

```scala mdoc
Psi.builder
  .withDirective("hostname", new Hostname(() => "web-01"))
  .withDirective("hostname", new Hostname(() => "web-01"))
  .withTransformer("base64", Base64Text)
  .withTransformer("base64", Base64Text)
  .withTransformer("join", Pad)
  .withDefaultDecoder(Number)
  .withDefaultDecoder(Number)
  .build
```
