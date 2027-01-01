package h8io.cfg.decoder

/** `Decoder.of` for each number of fields; each joins them by `zip`. */
private[decoder] trait ObjectDecoders {

  /** A decoder of a map by its fields, each given by [[Decoder.field]], and what makes an `R` of their values. Every
    * field is read and the errors of all are given. Keys that are none of the fields are ignored, unless the decoder is
    * made [[ObjectDecoder.strict strict]]. There is an `of` for up to 22 fields; where there are more, give several as
    * one, joined by `zip`.
    */
  def of[A1, R](a1: Fields[A1])(f: A1 => R): ObjectDecoder[R] = ObjectDecoder(a1)(f)

  def of[A1, A2, R](a1: Fields[A1], a2: Fields[A2])(f: (A1, A2) => R): ObjectDecoder[R] =
    ObjectDecoder(a1.zip(a2)) { case (v1, v2) => f(v1, v2) }

  def of[A1, A2, A3, R](a1: Fields[A1], a2: Fields[A2], a3: Fields[A3])(f: (A1, A2, A3) => R): ObjectDecoder[R] =
    ObjectDecoder(a1.zip(a2).zip(a3)) { case ((v1, v2), v3) => f(v1, v2, v3) }

  def of[A1, A2, A3, A4, R](a1: Fields[A1], a2: Fields[A2], a3: Fields[A3], a4: Fields[A4])(
      f: (A1, A2, A3, A4) => R): ObjectDecoder[R] =
    ObjectDecoder(a1.zip(a2).zip(a3).zip(a4)) { case (((v1, v2), v3), v4) => f(v1, v2, v3, v4) }

  def of[A1, A2, A3, A4, A5, R](a1: Fields[A1], a2: Fields[A2], a3: Fields[A3], a4: Fields[A4], a5: Fields[A5])(f: (A1,
          A2, A3, A4, A5) => R): ObjectDecoder[R] =
    ObjectDecoder(a1.zip(a2).zip(a3).zip(a4).zip(a5)) { case ((((v1, v2), v3), v4), v5) => f(v1, v2, v3, v4, v5) }

  def of[A1, A2, A3, A4, A5, A6, R](a1: Fields[A1], a2: Fields[A2], a3: Fields[A3], a4: Fields[A4], a5: Fields[A5],
      a6: Fields[A6])(f: (A1, A2, A3, A4, A5, A6) => R): ObjectDecoder[R] =
    ObjectDecoder(a1.zip(a2).zip(a3).zip(a4).zip(a5).zip(a6)) { case (((((v1, v2), v3), v4), v5), v6) =>
      f(v1, v2, v3, v4, v5, v6)
    }

  def of[A1, A2, A3, A4, A5, A6, A7, R](a1: Fields[A1], a2: Fields[A2], a3: Fields[A3], a4: Fields[A4], a5: Fields[A5],
      a6: Fields[A6], a7: Fields[A7])(f: (A1, A2, A3, A4, A5, A6, A7) => R): ObjectDecoder[R] =
    ObjectDecoder(a1.zip(a2).zip(a3).zip(a4).zip(a5).zip(a6).zip(a7)) { case ((((((v1, v2), v3), v4), v5), v6), v7) =>
      f(v1, v2, v3, v4, v5, v6, v7)
    }

  def of[A1, A2, A3, A4, A5, A6, A7, A8, R](a1: Fields[A1], a2: Fields[A2], a3: Fields[A3], a4: Fields[A4],
      a5: Fields[A5], a6: Fields[A6], a7: Fields[A7], a8: Fields[A8])(
      f: (A1, A2, A3, A4, A5, A6, A7, A8) => R): ObjectDecoder[R] =
    ObjectDecoder(a1.zip(a2).zip(a3).zip(a4).zip(a5).zip(a6).zip(a7).zip(a8)) {
      case (((((((v1, v2), v3), v4), v5), v6), v7), v8) => f(v1, v2, v3, v4, v5, v6, v7, v8)
    }

  def of[A1, A2, A3, A4, A5, A6, A7, A8, A9, R](a1: Fields[A1], a2: Fields[A2], a3: Fields[A3], a4: Fields[A4],
      a5: Fields[A5], a6: Fields[A6], a7: Fields[A7], a8: Fields[A8], a9: Fields[A9])(f: (A1, A2, A3, A4, A5, A6, A7,
          A8, A9) => R): ObjectDecoder[R] =
    ObjectDecoder(a1.zip(a2).zip(a3).zip(a4).zip(a5).zip(a6).zip(a7).zip(a8).zip(a9)) {
      case ((((((((v1, v2), v3), v4), v5), v6), v7), v8), v9) => f(v1, v2, v3, v4, v5, v6, v7, v8, v9)
    }

  def of[A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, R](a1: Fields[A1], a2: Fields[A2], a3: Fields[A3], a4: Fields[A4],
      a5: Fields[A5], a6: Fields[A6], a7: Fields[A7], a8: Fields[A8], a9: Fields[A9], a10: Fields[A10])(f: (A1, A2, A3,
          A4, A5, A6, A7, A8, A9, A10) => R): ObjectDecoder[R] =
    ObjectDecoder(a1.zip(a2).zip(a3).zip(a4).zip(a5).zip(a6).zip(a7).zip(a8).zip(a9).zip(a10)) {
      case (((((((((v1, v2), v3), v4), v5), v6), v7), v8), v9), v10) => f(v1, v2, v3, v4, v5, v6, v7, v8, v9, v10)
    }

  def of[A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, R](a1: Fields[A1], a2: Fields[A2], a3: Fields[A3],
      a4: Fields[A4], a5: Fields[A5], a6: Fields[A6], a7: Fields[A7], a8: Fields[A8], a9: Fields[A9], a10: Fields[A10],
      a11: Fields[A11])(f: (A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11) => R): ObjectDecoder[R] =
    ObjectDecoder(a1.zip(a2).zip(a3).zip(a4).zip(a5).zip(a6).zip(a7).zip(a8).zip(a9).zip(a10).zip(a11)) {
      case ((((((((((v1, v2), v3), v4), v5), v6), v7), v8), v9), v10), v11) =>
        f(v1, v2, v3, v4, v5, v6, v7, v8, v9, v10, v11)
    }

  def of[A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, R](a1: Fields[A1], a2: Fields[A2], a3: Fields[A3],
      a4: Fields[A4], a5: Fields[A5], a6: Fields[A6], a7: Fields[A7], a8: Fields[A8], a9: Fields[A9], a10: Fields[A10],
      a11: Fields[A11], a12: Fields[A12])(
      f: (A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12) => R): ObjectDecoder[R] =
    ObjectDecoder(a1.zip(a2).zip(a3).zip(a4).zip(a5).zip(a6).zip(a7).zip(a8).zip(a9).zip(a10).zip(a11).zip(a12)) {
      case (((((((((((v1, v2), v3), v4), v5), v6), v7), v8), v9), v10), v11), v12) =>
        f(v1, v2, v3, v4, v5, v6, v7, v8, v9, v10, v11, v12)
    }

  def of[A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, R](a1: Fields[A1], a2: Fields[A2], a3: Fields[A3],
      a4: Fields[A4], a5: Fields[A5], a6: Fields[A6], a7: Fields[A7], a8: Fields[A8], a9: Fields[A9], a10: Fields[A10],
      a11: Fields[A11], a12: Fields[A12], a13: Fields[A13])(f: (A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12,
          A13) => R): ObjectDecoder[R] =
    ObjectDecoder(
      a1.zip(a2).zip(a3).zip(a4).zip(a5).zip(a6).zip(a7).zip(a8).zip(a9).zip(a10).zip(a11).zip(a12).zip(a13)) {
      case ((((((((((((v1, v2), v3), v4), v5), v6), v7), v8), v9), v10), v11), v12), v13) =>
        f(v1, v2, v3, v4, v5, v6, v7, v8, v9, v10, v11, v12, v13)
    }

  def of[A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, R](a1: Fields[A1], a2: Fields[A2], a3: Fields[A3],
      a4: Fields[A4], a5: Fields[A5], a6: Fields[A6], a7: Fields[A7], a8: Fields[A8], a9: Fields[A9], a10: Fields[A10],
      a11: Fields[A11], a12: Fields[A12], a13: Fields[A13], a14: Fields[A14])(f: (A1, A2, A3, A4, A5, A6, A7, A8, A9,
          A10, A11, A12, A13, A14) => R): ObjectDecoder[R] =
    ObjectDecoder(
      a1.zip(a2).zip(a3).zip(a4).zip(a5).zip(a6).zip(a7).zip(a8).zip(a9).zip(a10).zip(a11).zip(a12).zip(a13).zip(a14)) {
      case (((((((((((((v1, v2), v3), v4), v5), v6), v7), v8), v9), v10), v11), v12), v13), v14) =>
        f(v1, v2, v3, v4, v5, v6, v7, v8, v9, v10, v11, v12, v13, v14)
    }

  def of[A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, R](a1: Fields[A1], a2: Fields[A2],
      a3: Fields[A3], a4: Fields[A4], a5: Fields[A5], a6: Fields[A6], a7: Fields[A7], a8: Fields[A8], a9: Fields[A9],
      a10: Fields[A10], a11: Fields[A11], a12: Fields[A12], a13: Fields[A13], a14: Fields[A14], a15: Fields[A15])(f: (
          A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15) => R): ObjectDecoder[R] =
    ObjectDecoder(a1.zip(a2).zip(a3).zip(a4).zip(a5).zip(a6).zip(a7).zip(a8).zip(a9).zip(a10).zip(a11).zip(a12).zip(
      a13).zip(a14).zip(a15)) {
      case ((((((((((((((v1, v2), v3), v4), v5), v6), v7), v8), v9), v10), v11), v12), v13), v14), v15) =>
        f(v1, v2, v3, v4, v5, v6, v7, v8, v9, v10, v11, v12, v13, v14, v15)
    }

  def of[A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16, R](a1: Fields[A1], a2: Fields[A2],
      a3: Fields[A3], a4: Fields[A4], a5: Fields[A5], a6: Fields[A6], a7: Fields[A7], a8: Fields[A8], a9: Fields[A9],
      a10: Fields[A10], a11: Fields[A11], a12: Fields[A12], a13: Fields[A13], a14: Fields[A14], a15: Fields[A15],
      a16: Fields[A16])(
      f: (A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16) => R): ObjectDecoder[R] =
    ObjectDecoder(a1.zip(a2).zip(a3).zip(a4).zip(a5).zip(a6).zip(a7).zip(a8).zip(a9).zip(a10).zip(a11).zip(a12).zip(
      a13).zip(a14).zip(a15).zip(a16)) {
      case (((((((((((((((v1, v2), v3), v4), v5), v6), v7), v8), v9), v10), v11), v12), v13), v14), v15), v16) =>
        f(v1, v2, v3, v4, v5, v6, v7, v8, v9, v10, v11, v12, v13, v14, v15, v16)
    }

  def of[A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16, A17, R](a1: Fields[A1], a2: Fields[A2],
      a3: Fields[A3], a4: Fields[A4], a5: Fields[A5], a6: Fields[A6], a7: Fields[A7], a8: Fields[A8], a9: Fields[A9],
      a10: Fields[A10], a11: Fields[A11], a12: Fields[A12], a13: Fields[A13], a14: Fields[A14], a15: Fields[A15],
      a16: Fields[A16], a17: Fields[A17])(f: (A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16,
          A17) => R): ObjectDecoder[R] =
    ObjectDecoder(a1.zip(a2).zip(a3).zip(a4).zip(a5).zip(a6).zip(a7).zip(a8).zip(a9).zip(a10).zip(a11).zip(a12).zip(
      a13).zip(a14).zip(a15).zip(a16).zip(a17)) {
      case ((((((((((((((((v1, v2), v3), v4), v5), v6), v7), v8), v9), v10), v11), v12), v13), v14), v15), v16), v17) =>
        f(v1, v2, v3, v4, v5, v6, v7, v8, v9, v10, v11, v12, v13, v14, v15, v16, v17)
    }

  def of[A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16, A17, A18, R](a1: Fields[A1],
      a2: Fields[A2], a3: Fields[A3], a4: Fields[A4], a5: Fields[A5], a6: Fields[A6], a7: Fields[A7], a8: Fields[A8],
      a9: Fields[A9], a10: Fields[A10], a11: Fields[A11], a12: Fields[A12], a13: Fields[A13], a14: Fields[A14],
      a15: Fields[A15], a16: Fields[A16], a17: Fields[A17], a18: Fields[A18])(f: (A1, A2, A3, A4, A5, A6, A7, A8, A9,
          A10, A11, A12, A13, A14, A15, A16, A17, A18) => R): ObjectDecoder[R] =
    ObjectDecoder(a1.zip(a2).zip(a3).zip(a4).zip(a5).zip(a6).zip(a7).zip(a8).zip(a9).zip(a10).zip(a11).zip(a12).zip(
      a13).zip(a14).zip(a15).zip(a16).zip(a17).zip(a18)) {
      case (((((((((((((((((v1, v2), v3), v4), v5), v6), v7), v8), v9), v10), v11), v12), v13), v14), v15), v16), v17),
            v18) => f(v1, v2, v3, v4, v5, v6, v7, v8, v9, v10, v11, v12, v13, v14, v15, v16, v17, v18)
    }

  def of[A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16, A17, A18, A19, R](a1: Fields[A1],
      a2: Fields[A2], a3: Fields[A3], a4: Fields[A4], a5: Fields[A5], a6: Fields[A6], a7: Fields[A7], a8: Fields[A8],
      a9: Fields[A9], a10: Fields[A10], a11: Fields[A11], a12: Fields[A12], a13: Fields[A13], a14: Fields[A14],
      a15: Fields[A15], a16: Fields[A16], a17: Fields[A17], a18: Fields[A18], a19: Fields[A19])(f: (A1, A2, A3, A4, A5,
          A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16, A17, A18, A19) => R): ObjectDecoder[R] =
    ObjectDecoder(a1.zip(a2).zip(a3).zip(a4).zip(a5).zip(a6).zip(a7).zip(a8).zip(a9).zip(a10).zip(a11).zip(a12).zip(
      a13).zip(a14).zip(a15).zip(a16).zip(a17).zip(a18).zip(a19)) {
      case (
            (((((((((((((((((v1, v2), v3), v4), v5), v6), v7), v8), v9), v10), v11), v12), v13), v14), v15), v16), v17),
              v18),
            v19) => f(v1, v2, v3, v4, v5, v6, v7, v8, v9, v10, v11, v12, v13, v14, v15, v16, v17, v18, v19)
    }

  def of[A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16, A17, A18, A19, A20, R](a1: Fields[A1],
      a2: Fields[A2], a3: Fields[A3], a4: Fields[A4], a5: Fields[A5], a6: Fields[A6], a7: Fields[A7], a8: Fields[A8],
      a9: Fields[A9], a10: Fields[A10], a11: Fields[A11], a12: Fields[A12], a13: Fields[A13], a14: Fields[A14],
      a15: Fields[A15], a16: Fields[A16], a17: Fields[A17], a18: Fields[A18], a19: Fields[A19], a20: Fields[A20])(f: (
          A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16, A17, A18, A19, A20) => R)
      : ObjectDecoder[R] =
    ObjectDecoder(a1.zip(a2).zip(a3).zip(a4).zip(a5).zip(a6).zip(a7).zip(a8).zip(a9).zip(a10).zip(a11).zip(a12).zip(
      a13).zip(a14).zip(a15).zip(a16).zip(a17).zip(a18).zip(a19).zip(a20)) {
      case (
            (
              (
                ((((((((((((((((v1, v2), v3), v4), v5), v6), v7), v8), v9), v10), v11), v12), v13), v14), v15), v16),
                  v17),
                v18),
              v19),
            v20) => f(v1, v2, v3, v4, v5, v6, v7, v8, v9, v10, v11, v12, v13, v14, v15, v16, v17, v18, v19, v20)
    }

  def of[A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16, A17, A18, A19, A20, A21, R](
      a1: Fields[A1], a2: Fields[A2], a3: Fields[A3], a4: Fields[A4], a5: Fields[A5], a6: Fields[A6], a7: Fields[A7],
      a8: Fields[A8], a9: Fields[A9], a10: Fields[A10], a11: Fields[A11], a12: Fields[A12], a13: Fields[A13],
      a14: Fields[A14], a15: Fields[A15], a16: Fields[A16], a17: Fields[A17], a18: Fields[A18], a19: Fields[A19],
      a20: Fields[A20], a21: Fields[A21])(f: (A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16,
          A17, A18, A19, A20, A21) => R): ObjectDecoder[R] =
    ObjectDecoder(a1.zip(a2).zip(a3).zip(a4).zip(a5).zip(a6).zip(a7).zip(a8).zip(a9).zip(a10).zip(a11).zip(a12).zip(
      a13).zip(a14).zip(a15).zip(a16).zip(a17).zip(a18).zip(a19).zip(a20).zip(a21)) {
      case (
            (
              (
                (
                  ((((((((((((((((v1, v2), v3), v4), v5), v6), v7), v8), v9), v10), v11), v12), v13), v14), v15), v16),
                    v17),
                  v18),
                v19),
              v20),
            v21) => f(v1, v2, v3, v4, v5, v6, v7, v8, v9, v10, v11, v12, v13, v14, v15, v16, v17, v18, v19, v20, v21)
    }

  def of[A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16, A17, A18, A19, A20, A21, A22, R](
      a1: Fields[A1], a2: Fields[A2], a3: Fields[A3], a4: Fields[A4], a5: Fields[A5], a6: Fields[A6], a7: Fields[A7],
      a8: Fields[A8], a9: Fields[A9], a10: Fields[A10], a11: Fields[A11], a12: Fields[A12], a13: Fields[A13],
      a14: Fields[A14], a15: Fields[A15], a16: Fields[A16], a17: Fields[A17], a18: Fields[A18], a19: Fields[A19],
      a20: Fields[A20], a21: Fields[A21], a22: Fields[A22])(f: (A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13,
          A14, A15, A16, A17, A18, A19, A20, A21, A22) => R): ObjectDecoder[R] =
    ObjectDecoder(a1.zip(a2).zip(a3).zip(a4).zip(a5).zip(a6).zip(a7).zip(a8).zip(a9).zip(a10).zip(a11).zip(a12).zip(
      a13).zip(a14).zip(a15).zip(a16).zip(a17).zip(a18).zip(a19).zip(a20).zip(a21).zip(a22)) {
      case (
            (
              (
                (
                  (
                    (
                      (((((((((((((((v1, v2), v3), v4), v5), v6), v7), v8), v9), v10), v11), v12), v13), v14), v15),
                        v16),
                      v17),
                    v18),
                  v19),
                v20),
              v21),
            v22) =>
        f(v1, v2, v3, v4, v5, v6, v7, v8, v9, v10, v11, v12, v13, v14, v15, v16, v17, v18, v19, v20, v21, v22)
    }
}
