enablePlugins(JavaAppPackaging)

name := "scala-zio"

scalaVersion := "3.10.1"

fork := true

val zioVersion = "2.1.26"

libraryDependencies ++= Seq(
  "dev.zio" %% "zio" % zioVersion,
  "dev.zio" %% "zio-concurrent" % zioVersion,
  "dev.zio" %% "zio-http" % "3.12.0",
  "dev.zio" %% "zio-direct" % "1.0.0-RC7",
)

// a stable path for the launcher: universal/stage/bin/scala-zio
Universal / target := baseDirectory.value / "universal"

