import IdeSettings.packagePrefix
import sbtunidoc.ScalaUnidocPlugin

ThisBuild / description := "Graphs and graph algorithms for Scala."

ThisBuild / homepage := Some(uri("https://alecdorrington.com/kneiphof"))

ThisBuild / organization         := "com.alecdorrington"
ThisBuild / organizationName     := "Alec Dorrington"
ThisBuild / organizationHomepage := Some(uri("https://alecdorrington.com"))

ThisBuild / versionScheme := Some("strict")

ThisBuild / licenses :=
  List("MIT" -> uri("https://opensource.org/licenses/MIT"))

ThisBuild / developers := List(Developer(
  id = "SgtSwagrid",
  name = "Alec Dorrington",
  email = "alecdorrington@gmail.com",
  url = uri("https://github.com/SgtSwagrid"),
))

ThisBuild / scalaVersion := "3.9.0"

scalacOptions ++= Seq(
  "-explain",
  "-explain-types",
  "-explain-cyclic",
)

// Scalgebra, my own library, is built from source at this commit of its
// repository (see `Sources`). Before a release, it must be the commit of one.
val scalgebraCommit = "33665e72c2422db249694d55a098722bf09a2dbd"

lazy val `kneiphof` = project
  .in(file("."))
  .enablePlugins(ScalaUnidocPlugin)
  .dependsOn(Sources.project(
    "SgtSwagrid/scalgebra",
    scalgebraCommit,
    "scalgebra",
  ))
  .settings(
    packagePrefix                          := "com.alecdorrington.kneiphof",
    libraryDependencies += "org.scalameta" %% "munit" % "1.3.7" % Test,

    // Workaround for an sbt classloader bug where in-process test runs
    // can't see Test-scoped dependencies (NoClassDefFoundError: munit/FunSuite).
    Test / fork := true,
    // sbt already names the project to Scaladoc, after its artifact, so that
    // name is replaced: an option given twice is warned of.
    ScalaUnidoc / unidoc / scalacOptions ~= { options =>
      val (before, after) = options.span(_ != "-project")
      before ++ Seq("-project", "Kneiphof") ++ after.drop(2)
    },
  )
