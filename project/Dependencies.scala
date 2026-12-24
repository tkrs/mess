import sbt._

object Dependencies {
  val Ver = new {
    val scala3 = "3.10.1"
    val scala2 = "2.13.18"

    val shapeless   = "2.3.13"
    val msgpackJava = "0.9.15"

    val munit = "1.3.1"
  }

  lazy val Shapeless       = "com.chuusai"   %% "shapeless"        % Ver.shapeless
  lazy val MsgpackJava     = "org.msgpack"    % "msgpack-core"     % Ver.msgpackJava
  lazy val MunitScalacheck = "org.scalameta" %% "munit-scalacheck" % Ver.munit
}
