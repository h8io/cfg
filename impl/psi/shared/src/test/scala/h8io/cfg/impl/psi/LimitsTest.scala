package h8io.cfg.impl.psi

import h8io.cfg.impl.psi.Registering.*
import h8io.cfg.{Id, Node}
import h8io.reflect.Type
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Every limit of a load against every place a source can put what it counts: what stands there counts, past the limit
  * the load fails with that limit's error, and the places of one load count against one limit, not one each.
  */
class LimitsTest extends AnyFlatSpec with Matchers {

  /** Gives its argument `n` itself, `d` left unused. */
  private val same: (String, Directive) =
    "same" -> new Directive {
      def parameters: Seq[Parameter] = Seq(Parameter("n", required = true), Parameter("d", required = false))
      def apply(arguments: Node.IMap[Id.Root], context: DirectiveContext): Either[DirectiveError, Fragment] =
        arguments("n") match {
          case node: Node.ISome[?] => Right(Fragment(node))
          case other => fail(other.toString)
        }
    }

  /** Gives the source its argument `t` holds, parsed. */
  private val source: (String, Directive) =
    "source" -> new Directive {
      def parameters: Seq[Parameter] = Seq(Parameter("t", required = true))
      def apply(arguments: Node.IMap[Id.Root], context: DirectiveContext): Either[DirectiveError, Fragment] =
        Right(context.parse("p", Directive.text(arguments, "t").toOption.flatten.get))
    }

  /** Gives nothing for any text, so that only what a link before it builds counts. */
  private val shrink: (String, Transformer[?, ?]) =
    "shrink" -> new Transformer[String, String] {
      def in: Type[String] = Transformer.StringType
      def out: Type[String] = Transformer.StringType
      def parameters: Seq[Parameter] = Nil
      def apply(arguments: Node.IMap[Id.Root]): Either[TransformerError, String => Either[TransformerError, String]] =
        Right(_ => Right(""))
    }

  private sealed abstract class Limit(name: String, val errors: Set[Class[?]], val least: Int) {
    override def toString: String = name

    def set(builder: PsiBuilder, limit: Int): PsiBuilder
  }

  private object Depth extends Limit("Depth", Set(classOf[DepthExceeded], classOf[ResolutionTooDeep]), 1) {
    def set(builder: PsiBuilder, limit: Int): PsiBuilder = builder.withDepthLimit(limit)
  }

  private object Nodes extends Limit("Nodes", Set(classOf[FragmentTooLarge], classOf[ResolutionTooLarge]), 0) {
    def set(builder: PsiBuilder, limit: Int): PsiBuilder = builder.withSizeLimit(limit, 1000)
  }

  private object Characters extends Limit("Characters", Set(classOf[ConcatenationTooLong]), 0) {
    def set(builder: PsiBuilder, limit: Int): PsiBuilder = builder.withSizeLimit(1000, limit)
  }

  private def load(limit: Limit, bound: Int, text: String): Either[PsiErrors, Node.IMap[Id.Root]] =
    limit
      .set(
        Psi.builder.withSystemProperties(Map.empty).withEnvironment(Map.empty).withDirectives(same, source)
          .withTransformers(shrink),
        bound)
      .build
      .fold(e => fail(e.toString), identity)
      .parse("s", text)

  /** The lowest bound of `limit` that `text` loads under, below which it fails with that limit's errors alone. */
  private def least(limit: Limit, text: String): Int = {
    val bound = (limit.least to 300).find(load(limit, _, text).isRight).getOrElse(fail("never loads: " + text))
    if (bound > limit.least)
      load(limit, bound - 1, text).left.map(_.errors.map(_.getClass).toSet.subsetOf(limit.errors)) shouldBe Left(true)
    bound
  }

  private def nested(n: Int): String = "{a: " * n + "1" + "}" * n

  private def text(n: Int): String = "a" * n

  private def scalars(n: Int): String = (1 to n).mkString("[", ", ", "]")

  /** Each place, as a source of `n` units of what `limit` counts, its keys after `p`. */
  private val places: Map[Limit, Seq[(String, (String, Int) => String)]] = Map(
    Depth -> Seq(
      "a value" -> ((p, n) => s"${p}x: ${nested(n)}"),
      "an early call's argument" -> ((p, n) => s"${p}x: #same(n: ${nested(n)})"),
      "a late call's argument" -> ((p, n) => s"${p}y: 1\n${p}x: #same(n: {y: $$${p}y, z: ${nested(n)}})"),
      "a call in quotes" -> ((p, n) => s"""${p}x: "{#same(n: v, d: ${nested(n)})}""""),
      "a call in quotes in a call in quotes" ->
        ((p, n) => s"""${p}x: "{#same(n: "{#same(n: v, d: ${nested(n)})}")}""""),
      "a late call in quotes" -> ((p, n) => s"""${p}y: v\n${p}x: "{#same(n: $$${p}y, d: ${nested(n)})}""""),
      "a parsed source" -> ((p, n) => s"${p}x: #source(t: '${p}y.${"a." * n}a: 1')"),
      "a graft" -> ((p, n) => s"${p}h: ${nested(n)}\n${p}x: $$${p}h"),
      "substitutions followed" ->
        ((p, n) =>
          (s"${p}s0: 1" +: (1 to n).map(i => s"${p}s$i: $$${p}s${i - 1}")).mkString("\n"))
    ),
    Nodes -> Seq(
      "a graft" -> ((p, n) => s"${p}h: ${scalars(n)}\n${p}x: $$${p}h"),
      "an injection" -> ((p, n) => s"${p}h: ${scalars(n)}\n${p}x: [$$${p}h*]"),
      "an early call's argument" -> ((p, n) => s"${p}x: #same(n: ${scalars(n)})"),
      "a late call's argument" -> ((p, n) => s"${p}y: 1\n${p}x: #same(n: {y: $$${p}y, z: ${scalars(n)}})"),
      "a graft in a parsed source" -> ((p, n) => s"${p}h: ${scalars(n)}\n${p}x: #source(t: 'y: $$${p}h')")
    ),
    Characters -> Seq(
      "a value" -> ((p, n) => s"""${p}h: ${text(n)}\n${p}x: "{$$${p}h}""""),
      "an early call's argument" -> ((p, n) => s"""${p}x: #same(n: "{#same(n: ${text(n)})}")"""),
      "a late call's argument" -> ((p, n) => s"""${p}h: ${text(n)}\n${p}x: #same(n: "{$$${p}h}")"""),
      "a call in quotes" -> ((p, n) => s"""${p}x: "{#same(n: ${text(n)})}""""),
      "a late call in quotes" -> ((p, n) => s"""${p}h: ${text(n)}\n${p}x: "{#same(n: $$${p}h)}""""),
      "a formatter" -> ((p, n) => s"""${p}h: [${text(n)}]\n${p}x: "{$$${p}h; join(",")}""""),
      "a join before the end of a chain" ->
        ((p, n) => s"""${p}h: [${text(n)}]\n${p}x: "{$$${p}h; join(",") ~> shrink}""""),
      "a parsed source" -> ((p, n) => s"""${p}h: ${text(n)}\n${p}x: #source(t: 'y: "{$$${p}h}"')""")
    )
  )

  for {
    (limit, of) <- places
    (place, source) <- of
  }
    s"${limit.toString} in $place" should "count what stands there, and fail past the limit with its own error" in {
      least(limit, source("", 2)) should be > least(limit, source("", 1))
    }

  for ((place, source) <- places(Depth))
    s"Depth in $place" should "go as deep as the limit allows, past the default one too" in {
      least(Depth, source("", PsiLoader.DefaultDepthLimit + 10)) should be > PsiLoader.DefaultDepthLimit
    }

  "Depth in nested late calls" should "count as in nested early calls, a level a call" in {
    def chain(n: Int, innermost: String): String = "#same(n: " * n + innermost + ")" * n
    for (n <- Seq(1, 2, 3, PsiLoader.DefaultDepthLimit / 2 + 1, PsiLoader.DefaultDepthLimit))
      least(Depth, "y: 1\nx: " + chain(n, "$y")) shouldBe least(Depth, "x: " + chain(n, "1"))
  }

  for {
    limit <- Seq(Nodes, Characters)
    (first, a) <- places(limit)
    (second, b) <- places(limit)
  }
    s"${limit.toString} in $first and in $second" should "count against one limit for the load" in {
      val (one, other) = (a("a", 2), b("b", 2))
      least(limit, one + "\n" + other) shouldBe least(limit, one) + least(limit, other)
    }
}
