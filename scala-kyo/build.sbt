enablePlugins(JavaAppPackaging)

name := "scala-kyo"

scalaVersion := "3.10.1"

fork := true

libraryDependencies ++= Seq(
  "io.getkyo" %% "kyo-core" % "1.0.0-RC7",
  "io.getkyo" %% "kyo-direct" % "1.0.0-RC7",
  "io.getkyo" %% "kyo-http" % "1.0.0-RC7",
  "io.getkyo" %% "kyo-logging-slf4j" % "1.0.0-RC7",
  "org.slf4j" % "slf4j-simple" % "2.0.20",
)

scalacOptions ++= Seq(
  "-Wvalue-discard",
  "-Wnonunit-statement",
  "-Wconf:msg=(discarded.*value|pure.*statement):error"
)

// a stable path for the launcher: universal/stage/bin/scala-kyo
Universal / target := baseDirectory.value / "universal"
