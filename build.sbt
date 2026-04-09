ThisBuild / scalaVersion := "3.8.2"

ThisBuild / organization := "de.uniwue"
ThisBuild / version := "0.1.0"

lazy val root = (project in file("."))
  .settings(
    name := "chunky-chains",
    libraryDependencies ++= Seq(
      "com.lihaoyi" %% "os-lib" % "0.11.8",
      "com.lihaoyi" %% "upickle" % "4.4.1",
      "com.lihaoyi" %% "scalatags" % "0.13.1",
      "org.jgrapht" % "jgrapht-io" % "1.5.2",
      "org.apache.commons" % "commons-math3" % "3.6.1"
    ),
    scalacOptions ++= Seq("-deprecation", "-feature", "-Wunused:all")
  )

enablePlugins(JavaAppPackaging)
