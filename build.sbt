// SPDX-FileCopyrightText: 2026 Tim Hegemann <hegemann@informatik.uni-wuerzburg.de>
// SPDX-License-Identifier: AGPL-3.0-or-later

ThisBuild / scalaVersion := "3.10.1"

ThisBuild / organization := "de.uniwue"
ThisBuild / version := "0.2.0"

lazy val root = (project in file("."))
  .settings(
    name := "chunky-chains",
    Compile / mainClass := Some("chunkychains.io.Chunky"),
    executableScriptName := "chunky",
    libraryDependencies ++= Seq(
      "com.lihaoyi" %% "os-lib" % "0.11.8",
      "com.lihaoyi" %% "upickle" % "4.4.3",
      "com.lihaoyi" %% "scalatags" % "0.13.1",
      "org.jgrapht" % "jgrapht-io" % "1.5.3",
      "org.apache.commons" % "commons-math3" % "3.6.1",
      "com.google.ortools" % "ortools-java" % "9.15.6755",
      "org.jline" % "jline-reader" % "3.29.0",
      "org.jline" % "jline-terminal-jni" % "3.29.0",
      "org.scalatest" %% "scalatest" % "3.2.19" % Test
    ),
    scalacOptions ++= Seq("-deprecation", "-explain-cyclic", "-feature", "-Wunused:all"),
    Universal / javaOptions += "-J--enable-native-access=ALL-UNNAMED"
  )

enablePlugins(JavaAppPackaging)
