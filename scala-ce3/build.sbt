enablePlugins(JavaAppPackaging)

name := "scala-ce3"

scalaVersion := "3.10.1"

libraryDependencies ++= List(
  "org.http4s" %% "http4s-ember-client" % "0.23.39",
  "ch.qos.logback" % "logback-classic" % "1.6.10" % Runtime
)

fork := true

// a stable path for the launcher: universal/stage/bin/scala-ce3
Universal / target := baseDirectory.value / "universal"
