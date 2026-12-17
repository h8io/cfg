package h8io.cfg.impl.psi;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;

import h8io.cfg.Id;
import h8io.cfg.INode;
import h8io.cfg.Node;
import h8io.cfg.Tag;
import h8io.reflect.Type;
import java.io.IOException;
import java.io.UncheckedIOException;
import java.net.URL;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.concurrent.TimeUnit;
import org.junit.Test;
import scala.Function1;
import scala.collection.immutable.Seq;
import scala.concurrent.duration.FiniteDuration;
import scala.jdk.javaapi.CollectionConverters;
import scala.util.Either;
import scala.util.Left;
import scala.util.Right;

/**
 * Psi used from Java, as a Java program would: what fails to compile here is an API Java cannot call. In Java, and run
 * by JUnit, so that Scala never reads the class: Scala 2 cannot, on an incremental compilation, find the types nested
 * in an object where the class says they are. docs/psi/java.md shows this code, the two following each other.
 */
public final class JavaTest {

  /** A source holding {@code text}. */
  private static URL source(String text) {
    try {
      Path file = Files.createTempFile("psi", ".psi");
      Files.write(file, text.getBytes(StandardCharsets.UTF_8));
      return file.toUri().toURL();
    } catch (IOException e) {
      throw new UncheckedIOException(e);
    }
  }

  /** The text of the scalar at {@code key} of a load, or the report of its errors. */
  private static String scalar(Either<PsiErrors, Node.IMap<Id.Root>> result, String key) {
    return result.fold(PsiErrors::message, root -> text(root.apply(key)));
  }

  /** Whether a node is a secret, which a scalar's text alone does not say. */
  private static boolean secret(INode<?> node) {
    return node instanceof Node.ISecretScalar;
  }

  /** The text of a scalar, or what else the node is. */
  private static String text(INode<?> node) {
    if (node instanceof Node.IScalar) return ((Node.IScalar<?>) node).value();
    else if (node instanceof Node.INone) return "none";
    else return "not a scalar";
  }

  /** The tree of a load that succeeds. */
  private static Node.IMap<Id.Root> root(Either<PsiErrors, Node.IMap<Id.Root>> result) {
    return result.fold(
        errors -> {
          throw new AssertionError(errors.message());
        },
        root -> root);
  }

  /** The keys of a map, in order. */
  private static String keys(Node.IMap<?> map) {
    StringBuilder keys = new StringBuilder();
    for (Node.ISome<Id.Key> child : CollectionConverters.asJava(map)) {
      if (keys.length() > 0) keys.append(',');
      keys.append(child.id().key());
    }
    return keys.toString();
  }

  /**
   * The tag of the node at {@code key} and where it was written: {@code "none"} for none written, {@code "missing"} for
   * no node.
   */
  private static String tag(Node.IMap<?> map, String key) {
    INode<Id.Key> node = map.apply(key);
    if (!(node instanceof Node.ISome)) return "missing";
    scala.Option<Tag> tag = ((Node.ISome<?>) node).tag();
    return tag.isEmpty() ? "none" : tag.get().name() + " at " + tag.get().location().description();
  }

  /** A source's syntax errors, where and what, one a line. */
  private static String errors(String text) {
    StringBuilder messages = new StringBuilder();
    for (PsiError error : CollectionConverters.asJava(Psi.check("java", text)))
      messages.append(error.location().description()).append(": ").append(error.message()).append('\n');
    return messages.toString();
  }

  /** A Scala map of a Java one. */
  private static <K, V> scala.collection.immutable.Map<K, V> scalaMap(Map<K, V> map) {
    return scala.collection.immutable.Map$.MODULE$.from(CollectionConverters.asScala(map));
  }

  /** A Scala sequence of Java's arguments. */
  @SafeVarargs
  private static <A> Seq<A> scalaSeq(A... elements) {
    return CollectionConverters.asScala(List.of(elements)).toSeq();
  }

  /** {@code #hello(name)}: a map with {@code greeting} saying hello to {@code name}, and nothing to nobody. */
  private static final class Hello implements Directive {
    @Override
    public Seq<Parameter> parameters() {
      return scalaSeq(new Parameter("name", true));
    }

    @Override
    public Either<DirectiveError, Fragment> apply(Node.IMap<Id.Root> arguments, DirectiveContext context) {
      Either<ArgumentNotScalar, scala.Option<String>> name = Directive.text(arguments, "name");
      if (name.isLeft()) return new Left<>(name.swap().toOption().get());
      String who = name.toOption().get().get(); // a required argument is always there
      if (who.equals("nobody")) return new Right<>(Fragment.None$.MODULE$);
      return new Right<>(context.parse("hello", "greeting: \"hello, " + who + "\""));
    }
  }

  /** {@code upper}: text in upper case, a transformer from a string to a string, the types given as values. */
  private static final class Upper implements Transformer<String, String> {
    @Override
    public Type<String> in() {
      return Transformer.StringType();
    }

    @Override
    public Type<String> out() {
      return Transformer.StringType();
    }

    @Override
    public Seq<Parameter> parameters() {
      return scalaSeq();
    }

    @Override
    public Either<TransformerError, Function1<String, Either<TransformerError, String>>> apply(
        Node.IMap<Id.Root> arguments) {
      return new Right<>(value -> new Right<>(value.toUpperCase(Locale.ROOT)));
    }
  }

  /** {@code brackets}: a scalar in brackets, a transformer from a node to a string, the types given as values. */
  private static final class Brackets implements Transformer<Node.ISome<Id>, String> {
    @Override
    public Type<Node.ISome<Id>> in() {
      return Transformer.NodeType();
    }

    @Override
    public Type<String> out() {
      return Transformer.StringType();
    }

    @Override
    public Seq<Parameter> parameters() {
      return scalaSeq();
    }

    @Override
    public Either<TransformerError, Function1<Node.ISome<Id>, Either<TransformerError, String>>> apply(
        Node.IMap<Id.Root> arguments) {
      return new Right<>(
          node -> {
            if (node instanceof Node.IScalar) return new Right<>("[" + ((Node.IScalar<?>) node).value() + "]");
            else return new Left<>(new NotScalar());
          });
    }
  }

  /** What {@code brackets} cannot format. */
  private static final class NotScalar implements TransformerError {
    @Override
    public String message() {
      return "only a scalar is bracketed";
    }
  }

  private final PsiLoader loader =
      Psi.builder()
          .withDirective("hello", new Hello())
          .withTransformer("upper", new Upper())
          .withTransformer("brackets", new Brackets())
          .withSystemProperties(scalaMap(Map.of("user", "java")))
          .withReadLimit(1_000_000, new FiniteDuration(10, TimeUnit.SECONDS))
          .build()
          .fold(
              errors -> {
                throw new IllegalStateException(errors.toString());
              },
              built -> built);

  @Test
  public void parse() {
    Either<PsiErrors, Node.IMap<Id.Root>> parsed = Psi.parse("java", "b: 1\na: @t x");
    assertEquals("x", scalar(parsed, "a"));
    assertEquals("none", scalar(parsed, "c"));
    Node.IMap<Id.Root> root = root(parsed);
    assertEquals("b,a", keys(root));
    assertEquals("t at java:2:4", tag(root, "a"));
    assertEquals("none", tag(root, "b"));
    assertEquals("missing", tag(root, "c"));
  }

  @Test
  public void secrets() {
    Node.IMap<Id.Root> root = root(Psi.parse("java", "password: !\"p@ss\"\nuser: app"));
    assertTrue(secret(root.apply("password")));
    assertEquals("p@ss", text(root.apply("password")));
    assertFalse(root.apply("password").toString().contains("p@ss"));
    assertFalse(secret(root.apply("user")));
  }

  @Test
  public void report() {
    assertTrue(scalar(Psi.parse("java", "a: $b"), "a").contains("java"));
    assertEquals("loaded", Psi.parse("java", "a: 1").fold(PsiErrors::message, root -> "loaded"));
  }

  @Test
  public void check() {
    assertEquals("", errors("a: 1"));
    assertTrue(errors("a: [").startsWith("java:1:"));
  }

  @Test
  public void varargs() {
    assertEquals("2", scalar(Psi.apply(source("a: 1\nb: 1"), source("a: 2")), "a"));
    assertEquals("2", scalar(Psi.withReferences(source("a: 1"), source("a: 2")), "a"));
    assertEquals("2", scalar(loader.apply(source("a: 1"), source("a: 2")), "a"));
  }

  @Test
  public void standard() {
    assertTrue(Psi.standard().isRight());
  }

  @Test
  public void directive() {
    Either<PsiErrors, Node.IMap<Id.Root>> loaded = loader.apply(source("#hello(name: world)*"), source("a: 1"));
    assertEquals("hello, world", scalar(loaded, "greeting"));
    assertEquals("1", scalar(loaded, "a"));
    assertEquals("none", scalar(loader.apply(source("#hello(name: nobody)*")), "greeting"));
    assertTrue(scalar(loader.apply(source("#hello(name: {})*")), "a").contains("takes a scalar, not a map"));
  }

  @Test
  public void properties() {
    assertEquals("java", scalar(loader.apply(source("user: #prop(user)")), "user"));
  }

  @Test
  public void transformers() {
    Either<PsiErrors, Node.IMap<Id.Root>> loaded =
        loader.apply(source("a: \"\"\"; upper\n  hi\n  \"\"\""), source("b: \"{$a; brackets()}\""));
    assertEquals("HI", scalar(loaded, "a"));
    assertEquals("[HI]", scalar(loaded, "b"));
    assertTrue(
        scalar(loader.apply(source("a { b: 1 }\nc: \"{$a; brackets()}\"")), "c")
            .contains("only a scalar is bracketed"));
  }

  @Test
  public void docs() {
    Node.IMap<Id.Root> root =
        root(
            loader.apply(
                source(
                    "#hello(name: world)*\n"
                        + "user: #prop(user)\n"
                        + "shout: \"\"\"; upper\n"
                        + "  hi\n"
                        + "  \"\"\"\n"
                        + "quoted: \"{$shout; brackets()}\"\n")));
    assertEquals("greeting,user,shout,quoted", keys(root));
    assertEquals("hello, world", text(root.apply("greeting")));
    assertEquals("java", text(root.apply("user")));
    assertEquals("HI", text(root.apply("shout")));
    assertEquals("[HI]", text(root.apply("quoted")));
  }

  @Test
  public void builder() {
    String report =
        Psi.builder()
            .withDirective("hello", new Hello())
            .withDirective("hello", new Hello())
            .build()
            .fold(PsiBuildErrors::toString, PsiLoader::toString);
    assertTrue(report.contains("hello"));
  }
}
