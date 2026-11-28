package com.github.tkrs

import java.time.Instant

import mess.*
import mess.codec.Decoder
import mess.codec.Encoder
import mess.codec.semiauto.*
import org.msgpack.core.MessagePack
import org.scalacheck.Arbitrary
import org.scalacheck.Gen

class CodecChecker extends MsgpackHelper {
  import MsgpackHelper._

  implicit val arbBigInt: Arbitrary[BigInt] = Arbitrary(gen.genBigInt)

  case class User[F[_]](int: Int, friends: F[User[F]])

  object User {
    implicit val encode: Encoder[User[List]] = derivedEncoder[User[List]]
    implicit val decode: Decoder[User[List]] = derivedDecoder[User[List]]

    private def fix(depth: Int, i: Int, acc: User[List]): User[List] =
      if (depth == 0) acc
      else fix(depth - 1, i + 1, User(i, List(acc)))

    private val genFix: Gen[User[List]] = for {
      depth <- Gen.chooseNum(1, 100)
      i     <- Gen.size
    } yield fix(depth, i, User[List](i, Nil))

    implicit val arbFix: Arbitrary[User[List]] = Arbitrary(genFix)
  }

  implicit val arbInstant: Arbitrary[Instant] = Arbitrary(for {
    seconds <- Gen.choose(0L, System.currentTimeMillis() / 1000)
    nanos   <- Gen.choose(0L, 999000000L)
  } yield Instant.ofEpochSecond(seconds, nanos))

  // format: off
  property("Boolean")(roundTrip[Boolean])
  property("Array[Byte]")(roundTripWith[Array[Byte]](java.util.Arrays.equals))
  property("Byte")(roundTrip[Byte])
  property("Short")(roundTrip[Short])
  property("Int")(roundTrip[Int])
  property("Long")(roundTrip[Long])
  property("Float")(roundTrip[Float])
  property("Double")(roundTrip[Double])
  property("String")(roundTrip[String])
  property("BigInt")(roundTrip[BigInt])
  property("Timestamp")(roundTrip[Instant])
  property("Map[String, Int]")(roundTrip[Map[String, Int]])
  property("Map[String, Long]")(roundTrip[Map[String, Long]])
  property("Map[String, Float]")(roundTrip[Map[String, Float]])
  property("Map[String, Double]")(roundTrip[Map[String, Double]])
  property("Map[String, BigInt]")(roundTrip[Map[String, BigInt]])
  property("Map[String, String]")(roundTrip[Map[String, String]])
  property("Map[Int, BigInt]")(roundTrip[Map[Int, BigInt]])
  property("Vector[Int]")(roundTrip[Vector[Int]])
  property("Vector[Long]")(roundTrip[Vector[Long]])
  property("Vector[Float]")(roundTrip[Vector[Float]])
  property("Vector[Double]")(roundTrip[Vector[Double]])
  property("Vector[BigInt]")(roundTrip[Vector[BigInt]])
  property("Vector[String]")(roundTrip[Vector[String]])
  property("List[Int]")(roundTrip[List[Int]])
  property("List[Long]")(roundTrip[List[Long]])
  property("List[Float]")(roundTrip[List[Float]])
  property("List[Double]")(roundTrip[List[Double]])
  property("List[BigInt]")(roundTrip[List[BigInt]])
  property("List[String]")(roundTrip[List[String]])
  property("Seq[Int]")(roundTrip[Seq[Int]])
  property("Seq[Long]")(roundTrip[Seq[Long]])
  property("Seq[Float]")(roundTrip[Seq[Float]])
  property("Seq[Double]")(roundTrip[Seq[Double]])
  property("Seq[BigInt]")(roundTrip[Seq[BigInt]])
  property("Seq[String]")(roundTrip[Seq[String]])
  property("Set[Int]")(roundTrip[Set[Int]])
  property("Set[Long]")(roundTrip[Set[Long]])
  property("Set[Float]")(roundTrip[Set[Float]])
  property("Set[Double]")(roundTrip[Set[Double]])
  property("Set[BigInt]")(roundTrip[Set[BigInt]])
  property("Set[String]")(roundTrip[Set[String]])
  property("User[List]")(roundTrip[User[List]])
  property("Tuple1")(roundTrip[Tuple1[Int]])
  property("Tuple2")(roundTrip[Tuple2[Int, Int]])
  property("Tuple3")(roundTrip[Tuple3[Int, Int, Long]])
  property("Tuple4")(roundTrip[Tuple4[Int, Int, Long, String]])
  property("Tuple5")(roundTrip[Tuple5[Int, Int, Long, String, BigInt]])
  property("Tuple6")(roundTrip[Tuple6[Int, Int, Long, String, BigInt, Double]])
  property("Tuple7")(roundTrip[Tuple7[Int, Int, Long, String, BigInt, Double, Float]])
  property("Tuple8")(roundTrip[Tuple8[Int, Int, Long, String, BigInt, Double, Float, Long]])
  property("Tuple9")(roundTrip[Tuple9[Int, Int, Long, String, BigInt, Double, Float, Long, Int]])
  property("Tuple10")(roundTrip[Tuple10[Int, Int, Long, String, BigInt, Double, Float, Long, Int, Byte]])
  property("Tuple11")(roundTrip[Tuple11[Int, Int, Long, String, BigInt, Double, Float, Long, Int, Byte, Short]])
  property("Tuple12")(roundTrip[Tuple12[Int, Int, Long, String, BigInt, Double, Float, Long, Int, Byte, Short, Boolean]])
  property("Tuple13")(roundTrip[Tuple13[Int, Int, Long, String, BigInt, Double, Float, Long, Int, Byte, Short, Boolean, Int]])
  property("Tuple14")(roundTrip[Tuple14[Int, Int, Long, String, BigInt, Double, Float, Long, Int, Byte, Short, Boolean, Int, String]])
  property("Tuple15")(roundTrip[Tuple15[Int, Int, Long, String, BigInt, Double, Float, Long, Int, Byte, Short, Boolean, Int, String, Int]])
  property("Tuple16")(roundTrip[Tuple16[Int, Int, Long, String, BigInt, Double, Float, Long, Int, Byte, Short, Boolean, Int, String, Int, Int]])
  property("Tuple17")(roundTrip[Tuple17[Int, Int, Long, String, BigInt, Double, Float, Long, Int, Byte, Short, Boolean, Int, String, Int, Int, Int]])
  property("Tuple18")(roundTrip[Tuple18[Int, Int, Long, String, BigInt, Double, Float, Long, Int, Byte, Short, Boolean, Int, String, Int, Int, Int, Int]])
  property("Tuple19")(roundTrip[Tuple19[Int, Int, Long, String, BigInt, Double, Float, Long, Int, Byte, Short, Boolean, Int, String, Int, Int, Int, Int, Int]])
  property("Tuple20")(roundTrip[Tuple20[Int, Int, Long, String, BigInt, Double, Float, Long, Int, Byte, Short, Boolean, Int, String, Int, Int, Int, Int, Int, Int]])
  property("Tuple21")(roundTrip[Tuple21[Int, Int, Long, String, BigInt, Double, Float, Long, Int, Byte, Short, Boolean, Int, String, Int, Int, Int, Int, Int, Int, Int]])
  property("Tuple22")(roundTrip[Tuple22[Int, Int, Long, String, BigInt, Double, Float, Long, Int, Byte, Short, Boolean, Int, String, List[String], Int, Int, Int, Int, Int, Int, Int]])
  // format: on

  case class Hoge(a: Option[Int])

  object Hoge {
    import mess.codec.semiauto._

    implicit val encode: Encoder[Hoge] = derivedEncoder[Hoge]
    implicit val decode: Decoder[Hoge] = derivedDecoder[Hoge]
  }

  test("null should be converted to the empty value of the corresponding data types") {
    locally {
      val in       = x"81 a1 61 c0"
      val unpacker = MessagePack.DEFAULT_UNPACKER_CONFIG.newUnpacker(in)
      val formated = Fmt.unpack(unpacker)
      val value    = Decoder[Hoge].apply(formated)
      assertEquals(value, Right(Hoge(None)))
    }

    val in = x"c0"

    locally {
      val unpacker = MessagePack.DEFAULT_UNPACKER_CONFIG.newUnpacker(in)
      val value    = Decoder[Option[Map[String, String]]].apply(Fmt.unpack(unpacker))
      assertEquals(value, Right(None))
    }

    locally {
      val unpacker = MessagePack.DEFAULT_UNPACKER_CONFIG.newUnpacker(in)
      val value    = Decoder[Map[String, String]].apply(Fmt.unpack(unpacker))
      assertEquals[Any, Any](value, Right(Map.empty))
    }

    locally {
      val unpacker = MessagePack.DEFAULT_UNPACKER_CONFIG.newUnpacker(in)
      val value    = Decoder[Vector[String]].apply(Fmt.unpack(unpacker))
      assertEquals(value, Right(Vector.empty))
    }
  }

  test("An empty array should be converted to the empty value of the corresponding data types") {
    val in = Array.emptyByteArray

    locally {
      val unpacker = MessagePack.DEFAULT_UNPACKER_CONFIG.newUnpacker(in)
      val value    = Decoder[Vector[String]].apply(Fmt.unpack(unpacker))
      assertEquals(value, Right(Vector.empty))
    }

    locally {
      val unpacker = MessagePack.DEFAULT_UNPACKER_CONFIG.newUnpacker(in)
      val value    = Decoder[Map[String, String]].apply(Fmt.unpack(unpacker))
      assertEquals[Any, Any](value, Right(Map.empty))
    }

    locally {
      val unpacker = MessagePack.DEFAULT_UNPACKER_CONFIG.newUnpacker(in)
      val value    = Decoder[Option[Hoge]].apply(Fmt.unpack(unpacker))
      assertEquals(value, Right(None))
    }
  }
}
