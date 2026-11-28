package mess.codec

import mess.Fmt
import shapeless.*
import shapeless.labelled.*

import scala.collection.mutable

private[codec] trait DerivedEncoderOps {

  @inline final def encodeGenInternal[A, R](gen: LabelledGeneric.Aux[A, R],
                                            encodeR: => DerivedEncoder[R]
  ): DerivedEncoder[A] =
    a => encodeR.applyToMap(gen.to(a))

  @inline final def encodeLabelledHListInternal[K <: Symbol, H, T <: HList](
    witK: Witness.Aux[K],
    encodeK: Encoder[K],
    encodeH: => Encoder[H],
    encodeT: DerivedEncoder[T]
  ): DerivedEncoder[FieldType[K, H] :: T] = {
    // See DerivedDecoderOps.decodeLabelledHListInternal for why this is lazy.
    lazy val encodeH0 = encodeH
    val key           = encodeK(witK.value)
    new DerivedHListEncoder[FieldType[K, H] :: T] {
      override private[codec] def writeTo(
        a: FieldType[K, H] :: T,
        builder: mutable.Builder[(Fmt, Fmt), Map[Fmt, Fmt]]
      ): Unit = {
        builder += key -> encodeH0(a.head)
        encodeT.writeTo(a.tail, builder)
      }
    }
  }

  @inline final def encodeLabelledCConsInternal[K <: Symbol, L, R <: Coproduct](
    witK: Witness.Aux[K],
    encodeL: => DerivedEncoder[L],
    encodeR: => DerivedEncoder[R]
  ): DerivedEncoder[FieldType[K, L] :+: R] = {
    case Inl(h) => Fmt.MMap(Map(Fmt.fromString(witK.value.name) -> encodeL(h)))
    case Inr(t) => encodeR.applyToMap(t)
  }
}
