enablePlugins(JavaAppPackaging)

name := "scala-gears"

scalaVersion := "3.10.1"

libraryDependencies ++= Seq(
  "ch.epfl.lamp" %% "gears" % "0.3.1",
  "com.squareup.okhttp3" % "okhttp" % "5.5.1",
  "org.asynchttpclient" % "async-http-client" % "3.0.15",
)

// a stable path for the launcher: universal/stage/bin/scala-gears
Universal / target := baseDirectory.value / "universal"
