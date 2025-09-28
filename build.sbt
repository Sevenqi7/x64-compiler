import Dependencies._

ThisBuild / scalaVersion     := "3.5.2"
ThisBuild / version          := "0.1.0-SNAPSHOT"
ThisBuild / organization     := "seven7"
ThisBuild / organizationName := "seven7"

lazy val root = (project in file("."))
    .settings(
        name := "cigrid",
        libraryDependencies += munit % Test
    )

libraryDependencies += "com.lihaoyi" %% "utest" % "0.8.4" % "test"
testFrameworks += new TestFramework("utest.runner.Framework")

// See https://www.scala-sbt.org/1.x/docs/Using-Sonatype.html for instructions on how to publish to Sonatype.
