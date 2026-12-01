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

// Each run is a short-lived process that handles one scenario. With the JIT's optimizing tier (C2) on, its compiler
// threads compete with the scenario on a small machine, and scenario 15's 500ms cancellation window was missed on
// CI's 4-core runners. The quick tier (C1) alone compiles fast enough for a run this short.
Universal / javaOptions += "-J-XX:TieredStopAtLevel=1"
