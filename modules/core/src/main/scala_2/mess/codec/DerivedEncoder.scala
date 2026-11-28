package mess.codec

import mess.Fmt

import scala.collection.mutable

trait DerivedEncoder[A] extends Encoder.AsMap[A] {

  /** Writes the entries of `a` into `builder`. Overridden by HList encoders so that a whole product is assembled into a
    * single builder without exposing a mutable `MMap`.
    */
  private[codec] def writeTo(a: A, builder: mutable.Builder[(Fmt, Fmt), Map[Fmt, Fmt]]): Unit =
    applyToMap(a).iterator.foreach(builder += _)
}

private[codec] trait DerivedHListEncoder[A] extends DerivedEncoder[A] {
  override private[codec] def writeTo(a: A, builder: mutable.Builder[(Fmt, Fmt), Map[Fmt, Fmt]]): Unit

  final def applyToMap(a: A): Fmt.MMap = {
    val builder = Map.newBuilder[Fmt, Fmt]
    writeTo(a, builder)
    Fmt.MMap(builder.result())
  }
}

object DerivedEncoder extends DerivedEncoder1 with DerivedEncoderOps
