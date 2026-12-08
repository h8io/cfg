import sbt.*

object Dependencies {
  val Config = "io.h8" % "typesafe-config-yaml" % "1.2.2"

  // Types known at run time, for the transformers of Psi's formatters; built for the JVM and Scala.js
  val Reflect = "io.h8" %% "reflect" % "0.2.0"

  val SnakeYaml = "org.snakeyaml" % "snakeyaml-engine" % "3.2"

  // JUnit 4 for tests written in Java, which sbt finds itself, unlike JUnit 5's
  val JUnitInterface = "com.github.sbt" % "junit-interface" % "0.13.3"

  val TestBundle: Seq[ModuleID] =
    Seq(
      "org.scalatest" %% "scalatest" % "3.2.20",
      "org.scalamock" %% "scalamock-scalatest" % "7.6.3",
      "org.scalatestplus" %% "scalacheck-1-19" % "3.2.20.0",
      "org.scalacheck" %% "scalacheck" % "1.20.0"
    )
}
