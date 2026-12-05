val scala213 = "2.13.18"
val scala3 = "3.9.0"
val scalaVersions = Seq(scala213, scala3)

lazy val commonSettings = Seq(
  scalaVersion := scalaVersions.head,
  crossScalaVersions := scalaVersions,
  organization := "io.github.pomadchin",
  scalacOptions ++= Seq(
    "-deprecation",
    "-unchecked",
    "-language:implicitConversions",
    "-language:reflectiveCalls",
    "-language:higherKinds",
    "-language:postfixOps",
    "-language:existentials",
    "-feature"
  ),
  scalacOptions ++= (scalaBinaryVersion.value match {
    case "3" => List("-Xkind-projector:underscores")
    case _ => List("-Xsource:3", "-P:kind-projector:underscore-placeholders")
  }),
  Test / scalacOptions ++= when(scalaBinaryVersion.value.startsWith("3"))("-experimental"),
  description := "Dynosaur derivation library",
  licenses := Seq("Apache-2.0" -> uri("http://www.apache.org/licenses/LICENSE-2.0.html")),
  homepage := Some(uri("https://github.com/pomadchin/dynosaur-derivation")),
  scmInfo := Some(
    ScmInfo(uri("https://github.com/pomadchin/dynosaur-derivation"), "scm:git:git@github.com:pomadchin/dynosaur-derivation.git")
  ),
  versionScheme := Some("semver-spec"),
  Test / publishArtifact := false,
  Test / fork := true,
  developers := List(
    Developer(
      "pomadchin",
      "Grigory Pomadchin",
      "@pomadchin",
      uri("https://github.com/pomadchin")
    )
  ),
  // resolvers
  resolvers += Resolver.sonatypeCentralSnapshots,
  // compiler plugins
  libraryDependencies ++= when(scalaBinaryVersion.value.startsWith("2"))(
    compilerPlugin(("org.typelevel" % "kind-projector" % "0.13.4").cross(CrossVersion.full))
  )
)

lazy val root = (project in file("."))
  .settings(commonSettings)
  .settings(name := "dynosaur-derivation-root")
  .settings(publish / skip := true, publishLocal / skip := true)
  .aggregate(derivation)

lazy val derivation = project
  .settings(commonSettings)
  .settings(name := "dynosaur-derivation")
  .settings(
    libraryDependencies ++= Seq(
      "org.systemfw" %% "dynosaur-core" % "0.7.1",
      "org.scalatest" %% "scalatest" % "3.2.20" % Test
    )
  )
  .settings(
    libraryDependencies ++= when(scalaBinaryVersion.value == "2.13")(
      "org.scala-lang" % "scala-reflect" % scalaVersion.value
    )
  )

def when[A](condition: Boolean)(values: A*): Seq[A] =
  if (condition) values else Nil
