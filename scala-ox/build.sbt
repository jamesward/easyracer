enablePlugins(JavaAppPackaging)

name := "scala-ox"

scalaVersion := "3.10.1"

libraryDependencies ++= Seq(
  "com.softwaremill.ox" %% "core" % "1.1.1",
  "com.softwaremill.sttp.client3" %% "core" % "3.11.0",
)

fork := true

javacOptions += "--enable-preview"

javaOptions += "--enable-preview"

// a stable path for the launcher: universal/stage/bin/scala-ox
Universal / target := baseDirectory.value / "universal"
