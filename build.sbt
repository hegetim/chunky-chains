ThisBuild / scalaVersion := "3.7.4"

ThisBuild / organization := "de.uniwue"
ThisBuild / version := "0.1.0"

lazy val root = (project in file("."))
  .settings(
    name := "chunky-chains",
    libraryDependencies ++= Seq(
      "com.lihaoyi" %% "os-lib" % "0.11.6",
      "com.lihaoyi" %% "upickle" % "4.4.1",
      "org.jgrapht" % "jgrapht-io" % "1.5.2",
      "org.apache.commons" % "commons-math3" % "3.6.1"
    )
  )

enablePlugins(JavaAppPackaging)
