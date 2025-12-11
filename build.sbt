ThisBuild / scalaVersion := "3.7.2"
ThisBuild / organization := "fr.inria"

lazy val cash2InScala = project 
  .in(file("."))
  .settings(
    name := "Cents"
  )

lazy val root = (project in file(".")).settings(
  javaOptions += "-Xmx1G",
  name := "CentsHelloWorld",
  version := "0.1.0")

libraryDependencies ++= Seq(
  "org.scala-lang.modules" %% "scala-swing" % "3.0.0",
  // Last stable release
  "org.scalanlp" %% "breeze" % "2.1.0"
)

// Do not stop running after GUI closes
Compile / run / fork := true

