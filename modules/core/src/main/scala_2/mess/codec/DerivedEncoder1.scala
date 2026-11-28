package mess.codec

import mess.Fmt
import shapeless.*
import shapeless.labelled.*

import scala.collection.mutable

private[codec] trait DerivedEncoder1 extends DerivedEncoder2 { self: DerivedEncoderOps =>
  implicit final def encodeGen[A, R](implicit
    gen: LabelledGeneric.Aux[A, R],
    encodeR: => DerivedEncoder[R]
  ): DerivedEncoder[A] = encodeGenInternal(gen, encodeR)
}

private[codec] trait DerivedEncoder2 extends DerivedEncoder3 { self: DerivedEncoderOps =>
  implicit final val encodeHNil: DerivedEncoder[HNil] =
    new DerivedHListEncoder[HNil] {
      override private[codec] def writeTo(a: HNil, builder: mutable.Builder[(Fmt, Fmt), Map[Fmt, Fmt]]): Unit = ()
    }

  implicit final def encodeLabelledHList[K <: Symbol, H, T <: HList](implicit
    witK: Witness.Aux[K],
    encodeK: Encoder[K],
    encodeH: => Encoder[H],
    encodeT: => DerivedEncoder[T]
  ): DerivedEncoder[FieldType[K, H] :: T] = encodeLabelledHListInternal(witK, encodeK, encodeH, encodeT)
}

private[codec] trait DerivedEncoder3 { self: DerivedEncoderOps =>
  implicit final val encodeCNil: DerivedEncoder[CNil] =
    _ => sys.error("Cannot encode CNil")

  implicit final def encodeLabelledCCons[K <: Symbol, L, R <: Coproduct](implicit
    witK: Witness.Aux[K],
    encodeL: => DerivedEncoder[L],
    encodeR: => DerivedEncoder[R]
  ): DerivedEncoder[FieldType[K, L] :+: R] = encodeLabelledCConsInternal(witK, encodeL, encodeR)
}
