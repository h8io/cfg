package h8io.cfg.decoder

import h8io.cfg.{Id, Node}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** `Decoder.of` for every number of fields it takes: each value has to reach its own place. */
class ArityTest extends AnyFlatSpec with Matchers {
  import Tree.*

  private val node: Node =
    MapNode(Id.Root, At("f:1:1"), (1 to 22).toList.map(i => plain(Id.Key("k" + i.toString, Id.Root), i.toString)))

  private def k(i: Int): Field[Int] = Decoder.field[Int]("k" + i.toString)

  "of" should "give the values of its fields in order, for 1 to 22 of them" in {
    Decoder.of(k(1))(v1 => List(v1))(node) shouldBe Right((1 to 1).toList)
    Decoder.of(k(1), k(2))((v1, v2) => List(v1, v2))(node) shouldBe Right((1 to 2).toList)
    Decoder.of(k(1), k(2), k(3))((v1, v2, v3) => List(v1, v2, v3))(node) shouldBe Right((1 to 3).toList)
    Decoder.of(k(1), k(2), k(3), k(4))((v1, v2, v3, v4) => List(v1, v2, v3, v4))(node) shouldBe Right((1 to 4).toList)
    Decoder.of(k(1), k(2), k(3), k(4), k(5))((v1, v2, v3, v4, v5) => List(v1, v2, v3, v4, v5))(node) shouldBe
      Right((1 to 5).toList)
    Decoder.of(k(1), k(2), k(3), k(4), k(5), k(6))((v1, v2, v3, v4, v5, v6) => List(v1, v2, v3, v4, v5, v6))(
      node) shouldBe Right((1 to 6).toList)
    Decoder.of(k(1), k(2), k(3), k(4), k(5), k(6), k(7))((v1, v2, v3, v4, v5, v6, v7) =>
      List(v1, v2, v3, v4, v5, v6, v7))(node) shouldBe Right((1 to 7).toList)
    Decoder.of(k(1), k(2), k(3), k(4), k(5), k(6), k(7), k(8))((v1, v2, v3, v4, v5, v6, v7, v8) =>
      List(v1, v2, v3, v4, v5, v6, v7, v8))(node) shouldBe Right((1 to 8).toList)
    Decoder.of(k(1), k(2), k(3), k(4), k(5), k(6), k(7), k(8), k(9))((v1, v2, v3, v4, v5, v6, v7, v8, v9) =>
      List(v1, v2, v3, v4, v5, v6, v7, v8, v9))(node) shouldBe Right((1 to 9).toList)
    Decoder.of(k(1), k(2), k(3), k(4), k(5), k(6), k(7), k(8), k(9), k(10))((v1, v2, v3, v4, v5, v6, v7, v8, v9, v10) =>
      List(v1, v2, v3, v4, v5, v6, v7, v8, v9, v10))(node) shouldBe Right((1 to 10).toList)
    Decoder.of(k(1), k(2), k(3), k(4), k(5), k(6), k(7), k(8), k(9), k(10), k(11))(
      (v1, v2, v3, v4, v5, v6, v7, v8, v9, v10, v11) => List(v1, v2, v3, v4, v5, v6, v7, v8, v9, v10, v11))(
      node) shouldBe Right((1 to 11).toList)
    Decoder.of(k(1), k(2), k(3), k(4), k(5), k(6), k(7), k(8), k(9), k(10), k(11), k(12))(
      (v1, v2, v3, v4, v5, v6, v7, v8, v9, v10, v11, v12) => List(v1, v2, v3, v4, v5, v6, v7, v8, v9, v10, v11, v12))(
      node) shouldBe Right((1 to 12).toList)
    Decoder.of(k(1), k(2), k(3), k(4), k(5), k(6), k(7), k(8), k(9), k(10), k(11), k(12), k(13))(
      (v1, v2, v3, v4, v5, v6, v7, v8, v9, v10, v11, v12, v13) =>
        List(v1, v2, v3, v4, v5, v6, v7, v8, v9, v10, v11, v12, v13))(node) shouldBe Right((1 to 13).toList)
    Decoder.of(k(1), k(2), k(3), k(4), k(5), k(6), k(7), k(8), k(9), k(10), k(11), k(12), k(13), k(14))(
      (v1, v2, v3, v4, v5, v6, v7, v8, v9, v10, v11, v12, v13, v14) =>
        List(v1, v2, v3, v4, v5, v6, v7, v8, v9, v10, v11, v12, v13, v14))(node) shouldBe Right((1 to 14).toList)
    Decoder.of(k(1), k(2), k(3), k(4), k(5), k(6), k(7), k(8), k(9), k(10), k(11), k(12), k(13), k(14), k(15))(
      (v1, v2, v3, v4, v5, v6, v7, v8, v9, v10, v11, v12, v13, v14, v15) =>
        List(v1, v2, v3, v4, v5, v6, v7, v8, v9, v10, v11, v12, v13, v14, v15))(node) shouldBe Right((1 to 15).toList)
    Decoder.of(k(1), k(2), k(3), k(4), k(5), k(6), k(7), k(8), k(9), k(10), k(11), k(12), k(13), k(14), k(15), k(16))(
      (v1, v2, v3, v4, v5, v6, v7, v8, v9, v10, v11, v12, v13, v14, v15, v16) =>
        List(v1, v2, v3, v4, v5, v6, v7, v8, v9, v10, v11, v12, v13, v14, v15, v16))(node) shouldBe
      Right((1 to 16).toList)
    Decoder.of(k(1), k(2), k(3), k(4), k(5), k(6), k(7), k(8), k(9), k(10), k(11), k(12), k(13), k(14), k(15), k(16),
      k(17))((v1, v2, v3, v4, v5, v6, v7, v8, v9, v10, v11, v12, v13, v14, v15, v16, v17) =>
      List(v1, v2, v3, v4, v5, v6, v7, v8, v9, v10, v11, v12, v13, v14, v15, v16, v17))(node) shouldBe
      Right((1 to 17).toList)
    Decoder.of(k(1), k(2), k(3), k(4), k(5), k(6), k(7), k(8), k(9), k(10), k(11), k(12), k(13), k(14), k(15), k(16),
      k(17), k(18))((v1, v2, v3, v4, v5, v6, v7, v8, v9, v10, v11, v12, v13, v14, v15, v16, v17, v18) =>
      List(v1, v2, v3, v4, v5, v6, v7, v8, v9, v10, v11, v12, v13, v14, v15, v16, v17, v18))(node) shouldBe
      Right((1 to 18).toList)
    Decoder.of(k(1), k(2), k(3), k(4), k(5), k(6), k(7), k(8), k(9), k(10), k(11), k(12), k(13), k(14), k(15), k(16),
      k(17), k(18), k(19))((v1, v2, v3, v4, v5, v6, v7, v8, v9, v10, v11, v12, v13, v14, v15, v16, v17, v18, v19) =>
      List(v1, v2, v3, v4, v5, v6, v7, v8, v9, v10, v11, v12, v13, v14, v15, v16, v17, v18, v19))(node) shouldBe
      Right((1 to 19).toList)
    Decoder.of(k(1), k(2), k(3), k(4), k(5), k(6), k(7), k(8), k(9), k(10), k(11), k(12), k(13), k(14), k(15), k(16),
      k(17), k(18), k(19), k(20))(
      (v1, v2, v3, v4, v5, v6, v7, v8, v9, v10, v11, v12, v13, v14, v15, v16, v17, v18, v19, v20) =>
        List(v1, v2, v3, v4, v5, v6, v7, v8, v9, v10, v11, v12, v13, v14, v15, v16, v17, v18, v19, v20))(node) shouldBe
      Right((1 to 20).toList)
    Decoder.of(k(1), k(2), k(3), k(4), k(5), k(6), k(7), k(8), k(9), k(10), k(11), k(12), k(13), k(14), k(15), k(16),
      k(17), k(18), k(19), k(20), k(21))(
      (v1, v2, v3, v4, v5, v6, v7, v8, v9, v10, v11, v12, v13, v14, v15, v16, v17, v18, v19, v20, v21) =>
        List(v1, v2, v3, v4, v5, v6, v7, v8, v9, v10, v11, v12, v13, v14, v15, v16, v17, v18, v19, v20, v21))(
      node) shouldBe Right((1 to 21).toList)
    Decoder.of(k(1), k(2), k(3), k(4), k(5), k(6), k(7), k(8), k(9), k(10), k(11), k(12), k(13), k(14), k(15), k(16),
      k(17), k(18), k(19), k(20), k(21), k(22))(
      (v1, v2, v3, v4, v5, v6, v7, v8, v9, v10, v11, v12, v13, v14, v15, v16, v17, v18, v19, v20, v21, v22) =>
        List(v1, v2, v3, v4, v5, v6, v7, v8, v9, v10, v11, v12, v13, v14, v15, v16, v17, v18, v19, v20, v21, v22))(
      node) shouldBe Right((1 to 22).toList)
  }
}
