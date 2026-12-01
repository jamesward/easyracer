name := "does-lang-matter"

scalaVersion := "3.10.1"

scalacOptions ++= Seq(
  "-language:strictEquality",
  "-deprecation",
  "-Werror",
)

val zioVersion = "2.1.27"

testFrameworks += new TestFramework("zio.test.sbt.ZTestFramework")

// ./sbta -Dlocal ...  builds against a zio-evals checkout instead of its release: by default
// ../../zio-evals, the sibling of the easyracer checkout, or -Dlocal=<dir>. zio-evals' own -Dlocal then also builds
// zio-decisions and zio-acp from their sibling checkouts, so the zio-decisions release is not added in that mode (it
// comes in through zio-evals). Never commit it enabled.
val useLocal = sys.props.contains("local")
val localEvals = file(sys.props.get("local").filter(_.nonEmpty).getOrElse("../../zio-evals"))

// The harness is the build's root project (sbt would otherwise make the loaded zio-evals build current).
lazy val harness = (project in file(".")).dependsOn(
  Option.when(useLocal) {
    require(localEvals.exists, s"-Dlocal requires ${localEvals.getAbsolutePath}")
    RootProject(localEvals): ClasspathDep[ProjectReference]
  }.toSeq *
)

Global / onLoad := (Global / onLoad).value.andThen(state => "project harness" :: state)

libraryDependencies ++= Option.unless(useLocal)("com.jamesward" %% "zio-evals" % "0.4.0").toSeq
libraryDependencies ++= Option.unless(useLocal)("com.jamesward" %% "zio-decisions" % "0.2.0").toSeq

libraryDependencies ++= Seq(
  "dev.zio" %% "zio"      % zioVersion,
  "dev.zio" %% "zio-http" % "3.12.0",
  "dev.zio" %% "zio-schema"            % "1.9.2",
  "dev.zio" %% "zio-json" % "1.1.3",

  "dev.zio" %% "zio-test"     % zioVersion % Test,
  "dev.zio" %% "zio-test-sbt" % zioVersion % Test,
)

fork := true

javaOptions ++= Seq(
  "--enable-native-access=ALL-UNNAMED",
  "--sun-misc-unsafe-memory-access=allow",
)

// -Deval.* options given to ./sbta (it restarts its server with them) are not inherited by the forked eval JVM,
// so pass them on: ./sbta -Deval.arms=go-stdlib,java-stdlib -Deval.samples=1 run
Compile / run / javaOptions ++= Def.uncached(
  sys.props.toSeq.sorted.collect { case (k, v) if k.startsWith("eval.") => s"-D$k=$v" }
)

// The judge runs `claude -p` on the host. Give it its own config directory, so nothing from the user's ~/.claude
// (CLAUDE.md, skills, plugins, settings, memory) reaches it; Main copies only the credentials in.
Compile / run / envVars += "CLAUDE_CONFIG_DIR" -> (baseDirectory.value / "target" / "claude-config").getAbsolutePath

// SkillsJars: extract agent Skills with `./sbt extractSkillsJars`
skillsJarsOutputDir := Some(file(".kiro/skills"))

libraryDependencies += "com.jamesward" % "skills" % "0.0.28" % Skills

// `run` is the eval.
Compile / run / mainClass := Some("doeslangmatter.Main")

// sbt-dotenv: the forked test JVM gets `.env`'s variables (TYPESAFE_API_KEY);
// `.env` is gitignored.
Test / envFileName := ".env"
Test / envVars := (Test / envFromFile).value
