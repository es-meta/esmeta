package esmeta
package lang
package util

import esmeta.spec.Production
import esmeta.util.*
import esmeta.util.BaseUtils.*
import io.circe.*, io.circe.syntax.*, io.circe.generic.semiauto.*
import esmeta.error.ESMetaError

object JsonProtocol extends BasicJsonProtocol {
  val stringifier = LangElem.getStringifier(true, false)
  import stringifier.given

  // references
  given Decoder[Reference] = deriveDecoderWithType
  given Encoder[Reference] = deriveEncoderWithType
  // omit `meta` and `variant` fields when they have default values
  given Decoder[Variable] = Decoder.instance { c =>
    val v = c.downField("Variable")
    for {
      name <- v.downField("name").as[String]
      nt <- v.downField("nt").as[Option[String]]
      meta <- v.getOrElse[Boolean]("meta")(false)
      variant <- v.getOrElse[Int]("variant")(0)
    } yield Variable(name, nt, meta, variant)
  }
  given Encoder[Variable] = Encoder.AsObject.instance { x =>
    val fields = List("name" -> x.name.asJson, "nt" -> x.nt.asJson) ++
      Option.when(x.meta)("meta" -> x.meta.asJson) ++
      Option.when(x.variant != 0)("variant" -> x.variant.asJson)
    JsonObject.singleton("Variable", Json.fromFields(fields))
  }
  given Decoder[Access] = deriveDecoderWithType
  given Encoder[Access] = deriveEncoderWithType

  // expressions
  given Decoder[Expression] = deriveDecoderWithType
  given Encoder[Expression] = deriveEncoderWithType
  given Encoder[XRefExpressionOperator] = deriveEncoder

  // invocation expressions
  given Decoder[InvokeExpression] = deriveDecoderWithType
  given Encoder[InvokeExpression] = deriveEncoderWithType

  // calculation expressions
  given Decoder[CalcExpression] = deriveDecoderWithType
  given Encoder[CalcExpression] = deriveEncoderWithType

  // multiline expressions
  given Decoder[MultilineExpression] = deriveDecoderWithType
  given Encoder[MultilineExpression] = deriveEncoderWithType

  // literals
  given Decoder[Literal] = deriveDecoderWithType
  given Encoder[Literal] = deriveEncoderWithType
  given Decoder[NumericLiteral] = deriveDecoderWithType
  given Encoder[NumericLiteral] = deriveEncoderWithType
  given Decoder[Production] = decoderWithParser(Production.from)
  given Encoder[Production] = encoderWithStringifier(_.toString)

  // conditions
  given Decoder[Condition] = deriveDecoderWithType
  given Encoder[Condition] = deriveEncoderWithType

  // types
  given Decoder[Type] = decoderWithParser(Type.from)
  given Encoder[Type] = encoderWithStringifier(stringify)

  // steps
  given Decoder[Step] = deriveDecoderWithType
  given Encoder[Step] = deriveEncoderWithType

  // others
  given Decoder[StepBlock] = deriveDecoderWithType
  given Encoder[StepBlock] = deriveEncoderWithType
  given Decoder[SubStep] = deriveDecoderWithType
  given Encoder[SubStep] = deriveEncoderWithType
  given Decoder[Directive] = deriveDecoderWithType
  given Encoder[Directive] = deriveEncoderWithType
  given Decoder[Block] = deriveDecoderWithType
  given Encoder[Block] = deriveEncoderWithType

  // basics
  given Decoder[Double] = doubleDecoder
  given Encoder[Double] = doubleEncoder
}
