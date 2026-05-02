val scala3Version = "3.3.1"

lazy val root = project
  .in(file("."))
  .settings(
    name         := "valkit",
    version      := "0.4.2",
    scalaVersion := scala3Version,
    organization := "io.valkit",

    libraryDependencies ++= Seq(
      "org.scalameta" %% "munit" % "1.0.0" % Test
    ),

    testFrameworks += new TestFramework("munit.Framework"),

    scalacOptions ++= Seq(
      "-deprecation",
      "-feature",
      "-unchecked",
      "-Xfatal-warnings",
    ),

    // Publish settings
    publishMavenStyle      := true,
    publishArtifact in Test := false,
  )
