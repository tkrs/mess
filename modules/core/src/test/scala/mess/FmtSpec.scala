package mess

import java.time.Instant

import munit.FunSuite

class FmtSpec extends FunSuite {

  test("MArray.get returns the element for a valid index and None otherwise") {
    val arr = Fmt.MArray.from(Fmt.fromInt(1), Fmt.fromInt(2), Fmt.fromInt(3))
    assertEquals(arr.get(0), Some(Fmt.fromInt(1)))
    assertEquals(arr.get(2), Some(Fmt.fromInt(3)))
    assertEquals(arr.get(3), None)
    assertEquals(arr.get(-1), None)
  }

  test("MMap.++ prefers entries of the right-hand side") {
    val k = Fmt.fromString("k")
    val a = Fmt.MMap.from(k -> Fmt.fromInt(1))
    val b = Fmt.MMap.from(k -> Fmt.fromInt(2))
    assertEquals((a ++ b).get(k), Some(Fmt.fromInt(2)))
  }

  test("MUnit inside a container is packed as nil") {
    val arr = Fmt.fromValues(Fmt.unit, Fmt.fromInt(1))
    assertEquals(Fmt.unpack(Fmt.pack(arr)), Fmt.fromValues(Fmt.nil, Fmt.fromByte(1.toByte)))

    val map = Fmt.fromEntries(Fmt.fromString("a") -> Fmt.unit)
    assertEquals(Fmt.unpack(Fmt.pack(map)), Fmt.fromEntries(Fmt.fromString("a") -> Fmt.nil))
  }

  test("MBin and MExtension compare their contents") {
    assertEquals(Fmt.fromBytes(Array[Byte](1, 2)), Fmt.fromBytes(Array[Byte](1, 2)))
    assertEquals(Fmt.fromBytes(Array[Byte](1, 2)).hashCode(), Fmt.fromBytes(Array[Byte](1, 2)).hashCode())
    assertNotEquals(Fmt.fromBytes(Array[Byte](1, 2)), Fmt.fromBytes(Array[Byte](1, 3)))

    assertEquals(Fmt.extension(1, Array[Byte](1, 2)), Fmt.extension(1, 2, Array[Byte](1, 2)))
    assertNotEquals(Fmt.extension(1, Array[Byte](1, 2)), Fmt.extension(2, Array[Byte](1, 2)))
    assertEquals(Fmt.extension(1, Array[Byte](1, 2)).hashCode(), Fmt.extension(1, Array[Byte](1, 2)).hashCode())
    assertNotEquals(Fmt.extension(1, Array[Byte](1, 2)), Fmt.extension(1, Array[Byte](1, 3)))
  }

  test("MExtension rejects a size that does not match the payload") {
    intercept[IllegalArgumentException](Fmt.extension(1, 3, Array[Byte](1, 2)))
  }

  test("MExtension and Timestamp round trip") {
    val ext = Fmt.extension(1, Array[Byte](1, 2, 3))
    assertEquals(Fmt.unpack(Fmt.pack(ext)), ext)

    val ts = Fmt.fromInstant(Instant.ofEpochSecond(1700000000L, 123456789L))
    assertEquals(Fmt.unpack(Fmt.pack(ts)), ts)
  }

  test("fromList") {
    assertEquals(Fmt.fromList(List(Fmt.fromInt(1))), Fmt.fromValues(Fmt.fromInt(1)))
  }
}
