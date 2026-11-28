package mess.codec

import java.nio.charset.StandardCharsets.UTF_8
import java.time.Instant

import mess.Fmt

import scala.annotation.tailrec
import scala.collection.Factory
import scala.collection.Seq
import scala.collection.immutable
import scala.collection.mutable

trait Decoder[A] extends Serializable { self =>

  def apply(m: Fmt): Either[DecodingFailure, A]

  final def map[B](f: A => B): Decoder[B] =
    m =>
      self(m) match {
        case Right(v) => Right(f(v))
        case Left(e)  => Left(e)
      }

  final def mapF[B](f: A => Either[DecodingFailure, B]): Decoder[B] =
    m =>
      self(m) match {
        case Right(v) => f(v)
        case Left(e)  => Left(e)
      }

  final def flatMap[B](f: A => Decoder[B]): Decoder[B] =
    m =>
      self(m) match {
        case Right(v) => f(v).apply(m)
        case Left(e)  => Left(e)
      }
}

object Decoder extends Decoder1 with MirrorDecoder with TupleDecoder {
  def apply[A](implicit A: Decoder[A]): Decoder[A] = A

  def lift[A](a: A): Decoder[A] = _ => Right(a)

  def liftF[A](a: Either[DecodingFailure, A]): Decoder[A] = _ => a
}

private[codec] trait Decoder1 {
  implicit val decodeFmt: Decoder[Fmt] = Right(_)

  implicit val decodeBoolean: Decoder[Boolean] = {
    case a: Fmt.MBool => Right(a.value)
    case m            => Left(TypeMismatchError("Boolean", m))
  }

  implicit val decodeBytes: Decoder[Array[Byte]] = {
    case a: Fmt.MExtension => Right(a.value)
    case a: Fmt.MBin       => Right(a.value)
    case a: Fmt.MString    => Right(a.value.getBytes(UTF_8))
    case m                 => Left(TypeMismatchError("Array[Byte]", m))
  }

  /** Decodes an integral value, failing instead of silently truncating when the source does not fit in `[min, max]` or
    * is not a whole number.
    */
  private def decodeIntegral[A](name: String, min: Long, max: Long)(f: Long => A): Decoder[A] = {
    def fromLong(x: Long, m: Fmt): Either[DecodingFailure, A] =
      if (min <= x && x <= max) Right(f(x)) else Left(TypeMismatchError(name, m))

    def fromDouble(x: Double, m: Fmt): Either[DecodingFailure, A] =
      // `max.toDouble + 1.0` is exact for Byte/Short/Int and rounds to 2^63 for Long, so `<` is the right bound.
      if (x.isWhole && min.toDouble <= x && x < max.toDouble + 1.0) Right(f(x.toLong))
      else Left(TypeMismatchError(name, m))

    {
      case m @ Fmt.MByte(x)   => fromLong(x.toLong, m)
      case m @ Fmt.MShort(x)  => fromLong(x.toLong, m)
      case m @ Fmt.MInt(x)    => fromLong(x.toLong, m)
      case m @ Fmt.MLong(x)   => fromLong(x, m)
      case m @ Fmt.MBigInt(x) => if (x.isValidLong) fromLong(x.toLong, m) else Left(TypeMismatchError(name, m))
      case m @ Fmt.MFloat(x)  => fromDouble(x.toDouble, m)
      case m @ Fmt.MDouble(x) => fromDouble(x, m)
      case m                  => Left(TypeMismatchError(name, m))
    }
  }

  implicit val decodeByte: Decoder[Byte] =
    decodeIntegral("Byte", Byte.MinValue.toLong, Byte.MaxValue.toLong)(_.toByte)

  implicit val decodeShort: Decoder[Short] =
    decodeIntegral("Short", Short.MinValue.toLong, Short.MaxValue.toLong)(_.toShort)

  implicit val decodeInt: Decoder[Int] =
    decodeIntegral("Int", Int.MinValue.toLong, Int.MaxValue.toLong)(_.toInt)

  implicit val decodeLong: Decoder[Long] =
    decodeIntegral("Long", Long.MinValue, Long.MaxValue)(identity)

  implicit val decodeBigInt: Decoder[BigInt] = {
    case Fmt.MBigInt(x)                   => Right(x)
    case m @ Fmt.MFloat(x) if !x.isWhole  => Left(TypeMismatchError("BigInt", m))
    case m @ Fmt.MDouble(x) if !x.isWhole => Left(TypeMismatchError("BigInt", m))
    case a: Fmt.MNumber                   => Right(a.asBigInt)
    case m                                => Left(TypeMismatchError("BigInt", m))
  }

  implicit val decodeDouble: Decoder[Double] = {
    case a: Fmt.MNumber => Right(a.asDouble)
    case m              => Left(TypeMismatchError("Double", m))
  }

  implicit val decodeFloat: Decoder[Float] = {
    case a: Fmt.MNumber => Right(a.asFloat)
    case m              => Left(TypeMismatchError("Float", m))
  }

  implicit val decodeChar: Decoder[Char] = {
    case Fmt.MString(a) if a.length == 1 => Right(a.head)
    case m                               => Left(TypeMismatchError("Char", m))
  }

  implicit val decodeString: Decoder[String] = {
    case Fmt.MString(a) => Right(a)
    case m              => Left(TypeMismatchError("String", m))
  }

  implicit val decodeTimestamp: Decoder[Instant] = {
    case Fmt.MTimestamp(a) => Right(a)
    case m                 => Left(TypeMismatchError("Timestamp", m))
  }

  implicit def decodeSome[A](implicit decodeA: Decoder[A]): Decoder[Some[A]] =
    m =>
      decodeA(m) match {
        case Right(v) => Right(Some(v))
        case Left(e)  => Left(e)
      }

  implicit val decodeNone: Decoder[None.type] =
    _ => Right(None)

  implicit def decodeOption[A](implicit A: Decoder[A]): Decoder[Option[A]] =
    m =>
      if (m == Fmt.MNil || m == Fmt.MUnit)
        Right(None)
      else
        A(m) match {
          case Right(v) => Right(Option(v))
          case Left(e)  => Left(e)
        }

  @inline private def decodeContainer[C[_], A](name: String)(implicit
    decodeA: Decoder[A],
    factoryA: Factory[A, C[A]]
  ): Decoder[C[A]] =
    m => {
      @tailrec def loop(it: Iterator[Fmt], b: mutable.Builder[A, C[A]]): Either[DecodingFailure, C[A]] =
        if (!it.hasNext) Right(b.result())
        else
          decodeA(it.next()) match {
            case Right(aa) => loop(it, b += aa)
            case Left(e)   => Left(e)
          }

      if (m == Fmt.MNil || m == Fmt.MUnit)
        Right(factoryA.newBuilder.result())
      else
        m match {
          case a: Fmt.MArray => loop(a.iterator, factoryA.newBuilder)
          case _             => Left(TypeMismatchError(name, m))
        }
    }

  implicit def decodeSeq[A: Decoder]: Decoder[Seq[A]]            = decodeContainer[Seq, A]("Seq")
  implicit def decodeISeq[A: Decoder]: Decoder[immutable.Seq[A]] = decodeContainer[immutable.Seq, A]("immutable.Seq")

  implicit def decodeSet[A: Decoder]: Decoder[Set[A]] = decodeContainer[Set, A]("Set")

  implicit def decodeList[A: Decoder]: Decoder[List[A]] = decodeContainer[List, A]("List")

  implicit def decodeVector[A: Decoder]: Decoder[Vector[A]] = decodeContainer[Vector, A]("Vector")

  implicit def decodeMap[K, V](implicit
    decodeK: Decoder[K],
    decodeV: Decoder[V],
    factoryKV: Factory[(K, V), Map[K, V]]
  ): Decoder[Map[K, V]] =
    m => {
      @tailrec def loop(
        it: Iterator[(Fmt, Fmt)],
        b: mutable.Builder[(K, V), Map[K, V]]
      ): Either[DecodingFailure, Map[K, V]] =
        if (!it.hasNext) Right(b.result())
        else {
          val (k, v) = it.next()
          decodeK(k) match {
            case Right(kk) =>
              decodeV(v) match {
                case Right(vv) => loop(it, b += kk -> vv)
                case Left(e)   => Left(e)
              }
            case Left(e) => Left(e)
          }
        }

      if (m == Fmt.MNil || m == Fmt.MUnit)
        Right(factoryKV.newBuilder.result())
      else
        m match {
          case m: Fmt.MMap => loop(m.iterator, factoryKV.newBuilder)
          case _           => Left(TypeMismatchError("Map", m))
        }
    }
}
