import org.scalajs.linker.interface.OutputPatterns
import Dependencies.*
import h8io.sbt.dependencies.*
import sbt.*

val ProjectName = "cfg"

organization := "io.h8"
organizationName := "H8IO"
organizationHomepage := Some(uri(s"https://github.com/h8io/$ProjectName"))
homepage := Some(uri(s"https://github.com/h8io/$ProjectName"))
scmInfo := Some(ScmInfo(uri(s"https://github.com/h8io/$ProjectName"), s"scm:git@github.com:h8io/$ProjectName.git"))
licenses := List(License.Apache2)
developers := List(
  Developer(id = "eshu", name = "Pavel", email = "tjano.xibalba@gmail.com", url = uri("https://github.com/eshu/")))

versionScheme := Some("semver-spec")

coverageSummaryStmtLowThreshold := 100
coverageSummaryStmtHighThreshold := 100
coverageSummaryBranchLowThreshold := 100
coverageSummaryBranchHighThreshold := 100

// sbt-dynver computes the version once for the whole build, from these two in ThisBuild
ThisBuild / dynverSonatypeSnapshots := true
ThisBuild / dynverSeparator := "-"

// Every branch on the Scala version lists the versions it knows and ends here, so that a new one fails the build until
// each of them has been looked at
def unsupportedScala(version: String): Nothing = throw new MessageOnlyException(s"Unsupported Scala version $version")

// The compiler's reflection API, for the Scala 2 macros: cfg-decoder's own, and those of reflect where a Type is
// summoned; Scala 3 has its own
def scalaReflect(version: String): Seq[ModuleID] =
  CrossVersion.partialVersion(version) match {
    case Some((2, 13)) => Seq("org.scala-lang" % "scala-reflect" % version % Provided)
    case Some((3, 9)) => Nil
    case _ => unsupportedScala(version)
  }

scalaVersion := "2.13.18"
crossScalaVersions += "3.9.0"
javacOptions ++= Seq("--release", "11")

libraryDependencies ++=
  (CrossVersion.partialVersion(scalaVersion.value) match {
    case Some((2, 13)) =>
      Seq(compilerPlugin(("org.typelevel" %% "kind-projector" % "0.13.4").cross(CrossVersion.full)))
    case Some((3, 9)) => Nil
    case _ => unsupportedScala(scalaVersion.value)
  })

scalacOptions ++=
  (CrossVersion.partialVersion(scalaVersion.value) match {
    case Some((2, 13)) =>
      Seq(
        "-Xsource:3",
        "--deprecation",
        "--feature",
        "--unchecked",
        "-Xlint:_",
        "-Xfatal-warnings",
        "-opt:l:inline",
        "-opt-warnings",
        "--explain-types",
        "--language:_",
        "-Wunused:_",
        "-Wdead-code",
        "-Wvalue-discard",
        "-Wnonunit-statement"
      )
    case Some((3, 9)) =>
      Seq(
        "-deprecation",
        "-feature",
        "-unchecked",
        "-Wall",
        "-Werror",
        "-explain",
        "-opt",
        "-Wopt:at-inline-failed-summary",
        // Scala 2 needs the trailing `_` to eta-expand a method without an expected function type, Scala 3 does not
        "-Wconf:msg=eta-expansion is unnecessary:s"
      )
    case _ => unsupportedScala(scalaVersion.value)
  })

// For code whose statements are values on purpose: a ScalaMock expectation or a ScalaTest assertion in tests, an
// expression shown with its result in the docs. Those are spared the warnings about discarded values. On 2.13 the
// category of -Wnonunit-statement is shared with the warning about a pure expression in statement position, which
// they lose as well.
def lenientScalacOptions(scalaVersion: String): Seq[String] =
  CrossVersion.partialVersion(scalaVersion) match {
    case Some((2, 13)) => Seq("-Wconf:cat=w-flag-value-discard:s,cat=other-pure-statement:s")
    case Some((3, 9)) => Seq("-Wconf:name=ValueDiscarding:s,name=UnusedNonUnitValue:s")
    case _ => unsupportedScala(scalaVersion)
  }

Test / scalacOptions ++= lenientScalacOptions(scalaVersion.value)
// Tests are registered while the suite is being constructed, so Scala 3's initialization checker (part of -Wall) cannot
// prove that a test body or a law's Eq, which close over the suite, only run once it is fully initialized
Test / scalacOptions ++=
  (CrossVersion.partialVersion(scalaVersion.value) match {
    case Some((2, 13)) => Nil
    case Some((3, 9)) => Seq("-Wconf:msg=transitively initialized:s")
    case _ => unsupportedScala(scalaVersion.value)
  })

// Psi's tests write `$path`, and the HOCON tests `${…}`, in plain string literals, which Scala 2's lint takes for a
// forgotten `s`
Test / scalacOptions += "-Wconf:msg=possible missing interpolator:s"

libraryDependencies ++= TestBundle % Test

// Scala.js reads no URL, and the loaders of YAML and HOCON stand on Java libraries: the rest, cfg, cfg-decoder and Psi,
// is built for it.
// Their code is the JVM's, measured there; the JavaScript builds run what of the tests needs no file or URL.
val cfg = crossProject(JVMPlatform, JSPlatform)
  .crossType(CrossType.Full)
  .in(file("cfg"))
  .settings(name := ProjectName)
  .jsSettings(coverageEnabled := false)

// Reads a tree, whatever loaded it, as the types of a program (design/decoder.md); not published until it is trusted.
// Publishing it, `publish / skip` goes, and so does its exclusion from unidoc below
val decoder = crossProject(JVMPlatform, JSPlatform)
  .crossType(CrossType.Full)
  .in(file("decoder"))
  .settings(
    name := "cfg-decoder",
    publish / skip := true,
    // the macro that derives a decoder on Scala 2, which brings the compiler's reflection API along where it expands
    libraryDependencies ++= scalaReflect(scalaVersion.value)
  )
  .jsSettings(coverageEnabled := false)
  .dependsOn(cfg)

val hocon = (project in file("impl/hocon"))
  .settings(name := "cfg-hocon", libraryDependencies ++= Seq(Config, JUnitInterface % Test))
  .dependsOn(cfg.jvm)

val yaml = (project in file("impl/yaml"))
  .settings(name := "cfg-yaml", libraryDependencies ++= Seq(SnakeYaml, JUnitInterface % Test))
  .dependsOn(cfg.jvm)

// Psi, the format of our own (design/format.md)
val psi = crossProject(JVMPlatform, JSPlatform)
  .crossType(CrossType.Full)
  .in(file("impl/psi"))
  .settings(
    name := "cfg-psi",
    libraryDependencies += Reflect,
    // reflect's Scala 2 macros, which summon a Type here, need the compiler's reflection API where they expand
    libraryDependencies ++= scalaReflect(scalaVersion.value)
  )
  // Psi called from Java (docs/psi/java.md), tested in Java with JUnit, as the loaders of YAML and HOCON are, so that
  // Scala never reads the class
  .jvmSettings(libraryDependencies += JUnitInterface % Test)
  .jsSettings(coverageEnabled := false)
  .dependsOn(cfg)

// Psi's imports of YAML and HOCON (format.md §6), apart so that Psi and the loaders depend on nothing more
val psiYaml = (project in file("impl/psi-yaml"))
  .settings(name := "cfg-psi-yaml")
  .dependsOn(psi.jvm, yaml)

val psiHocon = (project in file("impl/psi-hocon"))
  .settings(name := "cfg-psi-hocon")
  .dependsOn(psi.jvm, hocon)

val npmPackage = taskKey[File]("Builds the npm package @h8io/psi into target/npm")

// Psi for JavaScript itself, the npm package @h8io/psi: a facade over psi.js linked into one ES module, with
// declarations written by hand; on npm alone, not on Maven Central. Cross-built as the rest, packed from 2.13.
val psiNpm = (project in file("impl/psi-npm"))
  .enablePlugins(ScalaJSPlugin)
  .settings(
    name := "cfg-psi-npm",
    publish / skip := true,
    coverageEnabled := false,
    scalaJSLinkerConfig ~=
      (_.withModuleKind(ModuleKind.ESModule).withOutputPatterns(OutputPatterns.fromJSFile("%s.mjs")).withMinify(true)),
    npmPackage := Def.uncached {
      val _ = (Compile / fullLinkJS).value
      val linked = (Compile / fullLinkJS / scalaJSLinkerOutputDirectory).value
      val sources = sourceDirectory.value / "main" / "npm"
      val out = (ThisBuild / baseDirectory).value / "target" / "npm"
      IO.delete(out)
      IO.createDirectory(out)
      // Scala.js shortens only the names it owns; terser, pinned in impl/psi-npm/package.json, takes the rest
      def run(command: String*): Unit = {
        val code = scala.sys.process.Process(command, baseDirectory.value).!
        if (code != 0) throw new MessageOnlyException(command.mkString(" ") + " failed with exit code " + code)
      }
      run("npm", "ci", "--no-audit", "--no-fund")
      run(
        (baseDirectory.value / "node_modules" / ".bin" / "terser").getPath,
        (linked / "main.mjs").getPath,
        "--module",
        "--compress",
        "--mangle",
        "--output",
        (out / "psi.mjs").getPath
      )
      IO.copyFile(sources / "index.d.ts", out / "index.d.ts")
      IO.copyFile(sources / "README.md", out / "README.md")
      IO.copyFile((ThisBuild / baseDirectory).value / "LICENSE", out / "LICENSE")
      IO.write(
        out / "package.json",
        IO.read(sources / "package.json").replace("\"version\": \"0.0.0\"", "\"version\": \"" + version.value + "\""))
      out
    }
  )
  .dependsOn(psi.js)

val root = (project in file("."))
  .enablePlugins(ScoverageSummaryPlugin)
  .settings(name := "cfg-all", publish / skip := true)
  .aggregate(cfg.jvm, cfg.js, decoder.jvm, decoder.js, hocon, psi.jvm, psi.js, psiHocon, psiNpm, psiYaml, yaml)

val pages = (project in file("pages"))
  .settings(
    name := "cfg-pages",
    publish / skip := true,
    // the docs summon reflect's Types too
    libraryDependencies ++= scalaReflect(scalaVersion.value),
    publishLocal / skip := true,
    scalacOptions ++= lenientScalacOptions(scalaVersion.value),
    // the docs hold Psi sources in Scala strings, and a `${…}` in Psi is no forgotten interpolator
    scalacOptions ++=
      (CrossVersion.partialVersion(scalaVersion.value) match {
        case Some((2, 13)) => Seq("-Wconf:cat=lint-missing-interpolator:s")
        case Some((3, 9)) => Seq("-Wconf:msg=missing interpolator:s")
        case _ => unsupportedScala(scalaVersion.value)
      }),
    // sbt 2 moves every target under the root's target/out; npm and release.sh expect the site's inputs here
    cleanFiles += baseDirectory.value / "target",
    ScalaUnidoc / unidoc / target := baseDirectory.value / "target" / s"scala-${scalaBinaryVersion.value}" / "unidoc",
    ScalaUnidoc / unidoc / unidocProjectFilter :=
      inAnyProject -- inProjects(root, thisProjectRef.value, cfg.js, decoder.jvm, decoder.js, psi.js, psiNpm),
    // sbt-unidoc concatenates the modules' separately resolved classpaths, so snakeyaml-engine 3.0.1 (pulled by
    // typesafe-config-yaml into hocon) shadows 3.2 (yaml). Use this project's own classpath, resolved as a whole.
    ScalaUnidoc / unidoc / fullClasspath := (Compile / fullClasspath).value,
    mdocIn := (ThisBuild / baseDirectory).value / "docs",
    mdocOut := baseDirectory.value / "target" / "mdoc",
    mdocVariables :=
      Map("VERSION" -> (if (isSnapshot.value) previousStableVersion.value else None).getOrElse(version.value))
  )
  .dependsOn(cfg.jvm, decoder.jvm, hocon, psi.jvm, psiHocon, psiYaml, yaml)
  .enablePlugins(ScalaUnidocPlugin, MdocPlugin)
