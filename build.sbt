import IdeSettings.packagePrefix
import sbt._
import sbt.Keys._
import sbtunidoc.BaseUnidocPlugin.autoImport.*
import sbtunidoc.ScalaUnidocPlugin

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

    // Workaround for an sbt 2.0.x classloader bug where in-process test runs
    // can't see Test-scoped dependencies (NoClassDefFoundError: munit/FunSuite).
    Test / fork := true,
    ScalaUnidoc / unidoc / scalacOptions ++= Seq("-project", "Kneiphof"),
  )
