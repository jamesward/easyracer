name := "easyracer-agent-benchmark"

scalaVersion := "3.10.1"

scalacOptions ++= Seq(
  "-language:strictEquality",
  "-deprecation",
  "-Werror",
)

val zioVersion = "2.1.27"

testFrameworks += new TestFramework("zio.test.sbt.ZTestFramework")

// To build against a zio-evals checkout (and zio-decisions', zio-acp's) instead of the release, list it in the
// gitignored .local-deps (sbt-local-deps), e.g. ../../zio-evals.

// The harness is the build's root project (sbt would otherwise make a loaded source dependency's build current).
lazy val harness = project in file(".")

Global / onLoad := (Global / onLoad).value.andThen(state => "project harness" :: state)

libraryDependencies ++= Seq(
  "com.jamesward" %% "zio-evals"     % "0.6.0",
  "com.jamesward" %% "zio-decisions" % "0.2.1",
  // zio-evals' trajectory inspector (the `inspector` alias): a tool, so not on the eval's own classpath
  "com.jamesward" %% "zio-evals-inspector" % "0.6.0" % Test,
)

// zio-decisions publishes as semver-spec, where any 0.x change is a conflict; zio-evals still depends on 0.2.0.
// Early-semver treats 0.2.x patches as compatible and still flags 0.3.
libraryDependencySchemes += "com.jamesward" %% "zio-decisions" % VersionScheme.EarlySemVer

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

libraryDependencies += "com.jamesward" % "skills" % "0.0.33" % Skills

// `run` is the eval.
Compile / run / mainClass := Some("doeslangmatter.Main")

// zio-evals' trajectory inspector, http://127.0.0.1:8079 (soness's is on the default, 8078): `./sbta inspector` on the
// runs' live trajectories (target/trajectories), `./sbta "inspector results/<run>/trajectories"` on a finished run's.
addCommandAlias("inspector", "Test/runMain com.jamesward.zio_evals.inspector.TrajectoryInspector --port 8079")

// sbt-dotenv: the forked test JVM gets `.env`'s variables (TYPESAFE_API_KEY);
// `.env` is gitignored.
Test / envFileName := ".env"
Test / envVars := (Test / envFromFile).value
