enablePlugins(JavaAppPackaging)

name := "scala-pekko"

scalaVersion := "3.10.1"

val PekkoVersion = "2.0.0"
val PekkoHttpVersion = "2.0.1"

libraryDependencies ++= Seq(
  "org.apache.pekko" %% "pekko-stream" % PekkoVersion,
  "org.apache.pekko" %% "pekko-http" % PekkoHttpVersion,
  "org.asynchttpclient" % "async-http-client" % "3.0.14",
)

// a stable path for the launcher: universal/stage/bin/scala-pekko
Universal / target := baseDirectory.value / "universal"
