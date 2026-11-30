enablePlugins(JavaAppPackaging)

name := "scala-soundness"

scalaVersion := "3.10.1"

val SoundnessVersion = "0.55.0"
libraryDependencies ++= Seq(
  "dev.soundness" % "exoskeleton-core" % SoundnessVersion,
  "dev.soundness" % "nomenclature-core" % SoundnessVersion,
  "dev.soundness" % "parasite-core" % SoundnessVersion,
  "dev.soundness" % "quantitative-units" % SoundnessVersion,
  "dev.soundness" % "telekinesis-core" % SoundnessVersion,
)
scalacOptions ++= Seq(
  "-experimental",
  "-Yexplicit-nulls",
  "-Xprint-suspension",
  "-language:experimental.modularity",
  "-language:experimental.genericNumberLiterals",
  "-language:experimental.saferExceptions",
  "-language:experimental.erasedDefinitions",
  "-language:experimental.namedTypeArguments",
  "-Xmax-inlines",
  "100"
)

// a stable path for the launcher: universal/stage/bin/scala-soundness
Universal / target := baseDirectory.value / "universal"
