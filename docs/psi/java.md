# Psi: from Java

There is no Java edition of Psi: a Java program calls the Scala library, `cfg-psi`, as it is. Everything
[Loading](api.md) and [Extending](extending.md) describe is there; what changes is how Scala's types look from Java,
and this page shows that. Its code is the library's own test of it, compiled and run with every build.

## The dependency

The artifact's name carries the Scala version it was built for, `_2.13` or `_3`; either works from Java, and brings
the Scala library with it. Take `_2.13` unless the program has Scala 3 on its class path already.

```xml
<dependency>
  <groupId>io.h8</groupId>
  <artifactId>cfg-psi_2.13</artifactId>
  <version>@VERSION@</version>
</dependency>
```

```kotlin
implementation("io.h8:cfg-psi_2.13:@VERSION@")
```

## Loading

`Psi`'s methods are static from Java, and those taking URLs take them as Java's varargs:

```java
import h8io.cfg.Id;
import h8io.cfg.INode;
import h8io.cfg.Node;
import h8io.cfg.impl.psi.*;
import scala.util.Either;

Either<PsiErrors, Node.IMap<Id.Root>> parsed = Psi.parse("app.psi", "server { host: localhost, port: 8080 }");
Either<PsiErrors, Node.IMap<Id.Root>> loaded = Psi.apply(defaults, overrides); // two URLs
Either<PsiErrors, Node.IMap<Id.Root>> standard = Psi.standard();
```

What a load gives is a `scala.util.Either`: `Right` the tree, `Left` every error found. Its `fold` takes two Java
lambdas, a Scala function being a functional interface; `isRight()`, `toOption()` and `swap()` are there too.

```java
String report = parsed.fold(PsiErrors::message, root -> "loaded");
```

## Reading the tree

The tree is Scala's `Node` ADT, matched with `instanceof` instead of `match`. A map's `apply(key)` and a sequence's
`apply(index)` give the child, `Node.INone` for one not there:

```java
static String text(INode<?> node) {
  if (node instanceof Node.IScalar) return ((Node.IScalar<?>) node).value();
  else if (node instanceof Node.INone) return "none";
  else return "not a scalar";
}
```

A [secret](secrets.md) is a scalar too, its `value()` its text, its `toString()` showing `***` in its place, and
what a tree writes `!"***"`. Java cannot tell one by its type, which Scala can: the class, `IScalar.Secret`, nests in a
Scala object, and Java cannot name it.

The type parameters of Scala, covariant there, are plain in Java: `Node.IMap<Id.Root>`, and a wildcard,
`Node.IMap<?>`, where the position does not matter. A tag is a `scala.Option<Tag>`, a `Tag` holding its `name()` and
the `location()` it was written at, and a container a Scala `Iterable`, which `scala.jdk.javaapi.CollectionConverters`
turns into Java's:

```java
import scala.jdk.javaapi.CollectionConverters;

for (Node.ISome<Id.Key> child : CollectionConverters.asJava(map)) {
  scala.Option<Tag> tag = child.tag();
  System.out.println(child.id().key() + " "
      + (tag.isEmpty() ? "untagged" : tag.get().name() + " at " + tag.get().location().description()));
}
```

## Errors

`PsiErrors.message()` is the report. `errors()`, and what `Psi.check` gives, are Scala lists, each error a `PsiError`
with its `location()`, `message()` and `hint()`:

```java
for (PsiError error : CollectionConverters.asJava(Psi.check("app.psi", text)))
  System.out.println(error.location().description() + ": " + error.message());
```

## Building a loader

A Scala method declared with no parentheses takes them in Java: `Psi.builder()`, `build()`. What the builder takes
in Scala's types a Java program converts, a map through `CollectionConverters` and Scala's `Map` companion, which Java
reaches as `Map$.MODULE$`, the instance of a Scala `object`; a duration is a `FiniteDuration`:

```java
import java.util.concurrent.TimeUnit;
import scala.concurrent.duration.FiniteDuration;

static <K, V> scala.collection.immutable.Map<K, V> scalaMap(java.util.Map<K, V> map) {
  return scala.collection.immutable.Map$.MODULE$.from(CollectionConverters.asScala(map));
}

PsiLoader loader = Psi.builder()
    .withDirective("hello", new Hello())
    .withTransformer("upper", new Upper())
    .withTransformer("brackets", new Brackets())
    .withSystemProperties(scalaMap(java.util.Map.of("user", "java")))
    .withReadLimit(1_000_000, new FiniteDuration(10, TimeUnit.SECONDS))
    .build()
    .fold(errors -> { throw new IllegalStateException(errors.toString()); }, built -> built);

Either<PsiErrors, Node.IMap<Id.Root>> config = loader.apply(defaults, overrides);
```

## Directives and transformers

`Directive` and `Transformer` are interfaces in Java, each with `parameters()` and `apply`; their errors,
`DirectiveError` and `TransformerError`, have `hint()` given, `message()` to write. A handler
gives its parameters as a Scala `Seq`, and its result as an `Either`, `new Right<>(…)` or `new Left<>(…)`:

```java
import java.util.List;
import scala.collection.immutable.Seq;
import scala.util.Left;
import scala.util.Right;

@SafeVarargs
static <A> Seq<A> scalaSeq(A... elements) {
  return CollectionConverters.asScala(List.of(elements)).toSeq();
}

/** #hello(name): a map with greeting saying hello to name, and nothing to nobody. */
final class Hello implements Directive {
  public Seq<Parameter> parameters() {
    return scalaSeq(new Parameter("name", true));
  }

  public Either<DirectiveError, Fragment> apply(Node.IMap<Id.Root> arguments, DirectiveContext context) {
    Either<ArgumentNotScalar, scala.Option<String>> name = Directive.text(arguments, "name");
    if (name.isLeft()) return new Left<>(name.swap().toOption().get());
    String who = name.toOption().get().get(); // a required argument is always there
    if (who.equals("nobody")) return new Right<>(Fragment.None$.MODULE$);
    return new Right<>(context.parse("hello", "greeting: \"hello, " + who + "\""));
  }
}
```

`Fragment.None` is a Scala `object`, `Fragment.None$.MODULE$` in Java.

A transformer, a link of a formatter, gives a Scala function, which a Java lambda is. It says what it takes and gives,
`in()` and `out()`, as an `h8io.reflect.Type`, which only a Scala macro summons: Java has the two that
`Transformer.NodeType()` and `Transformer.StringType()` give, and so transformers between nodes and strings, and no
default decoder or encoder of a type of its own.

```java
import h8io.reflect.Type;
import scala.Function1;

final class Brackets implements Transformer<Node.ISome<Id>, String> {
  public Type<Node.ISome<Id>> in() {
    return Transformer.NodeType();
  }

  public Type<String> out() {
    return Transformer.StringType();
  }

  public Seq<Parameter> parameters() {
    return scalaSeq();
  }

  public Either<TransformerError, Function1<Node.ISome<Id>, Either<TransformerError, String>>> apply(
      Node.IMap<Id.Root> arguments) {
    return new Right<>(node -> {
      if (node instanceof Node.IScalar) return new Right<>("[" + ((Node.IScalar<?>) node).value() + "]");
      else return new Left<>(new NotScalar());
    });
  }
}

final class NotScalar implements TransformerError {
  public String message() {
    return "only a scalar is bracketed";
  }
}
```

One between strings takes a scalar's text, the default decoder of `String` put before it, and a block's formatter,
`"""; upper`, gives it the block's value:

```java
final class Upper implements Transformer<String, String> {
  public Type<String> in() {
    return Transformer.StringType();
  }

  public Type<String> out() {
    return Transformer.StringType();
  }

  public Seq<Parameter> parameters() {
    return scalaSeq();
  }

  public Either<TransformerError, Function1<String, Either<TransformerError, String>>> apply(
      Node.IMap<Id.Root> arguments) {
    return new Right<>(value -> new Right<>(value.toUpperCase(java.util.Locale.ROOT)));
  }
}
```

With these, the loader above loads

```
#hello(name: world)*
user: #prop(user)
shout: """; upper
  hi
  """
quoted: "{$shout; brackets()}"
```

as `greeting: "hello, world"`, `user: java`, `shout: HI` and `quoted: "[HI]"`.
