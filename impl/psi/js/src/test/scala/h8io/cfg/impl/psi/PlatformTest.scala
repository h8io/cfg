package h8io.cfg.impl.psi

import h8io.cfg.{Id, Node}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class PlatformTest extends AnyFlatSpec with Matchers {
  "#include" should "be unknown in JavaScript, which reads no URL" in {
    Psi.parse("s", "#include(file: x)*").left.map(_.errors) shouldBe
      Left(List(UnknownDirective(SourceLocation("s", 1, 1), "include")))
  }

  it should "stay reserved, so that a source means the same on every platform" in {
    val handler = new Directive {
      def parameters: Seq[Parameter] = Nil
      def apply(arguments: Node.IMap[Id.Root], context: DirectiveContext): Either[DirectiveError, Fragment] =
        Right(Fragment.None)
    }
    Psi.builder.withDirective("include", handler).build.left.map(_.errors) shouldBe
      Left(::(DuplicateDirective("include"), Nil))
  }
}
