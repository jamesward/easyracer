package doeslangmatter

import com.jamesward.zio_evals.*
import zio.*
import zio.json.*
import zio.json.ast.Json

import java.time.Instant

// Where an agent's time went, so network-dependent setup can be read apart
// from the rest. Two measurements:
//
//   * tool time, from Claude Code's own session log in the workspace
//     (~/.claude/projects/-workspace/*.jsonl, which timestamps each tool call
//     and its result): time inside tools, by kind (build and dependencies,
//     tests, running the client, docker, file tools, other). Model time is the
//     agent's duration minus tool time (Report).
//   * cold dependency fetch: after the run, the finished project's dependencies
//     are fetched again into empty caches with the arm's build tool (no
//     compiling) and timed. It approximates what downloading cost the agent on
//     this network, since the agent's own first build had to do it too.
object Timing:

  final case class ToolSpan(name: String, command: Option[String], startMs: Long, endMs: Long):
    def durationMs: Long = math.max(0L, endMs - startMs)

  // Tool spans from session-log lines: a tool_use block's message timestamp to
  // its tool_result's. Duplicate lines (a resumed session repeats history) are
  // collapsed by tool_use id.
  def spans(lines: Iterator[String]): List[ToolSpan] =
    final case class Use(name: String, command: Option[String], at: Long)
    val (uses, results) = lines.flatMap(_.fromJson[Json.Obj].toOption).foldLeft((Map.empty[String, Use], Map.empty[String, Long])) {
      case ((us, rs), line) =>
        val at = line.get("timestamp").flatMap(_.asString).flatMap(t => scala.util.Try(Instant.parse(t).toEpochMilli).toOption)
        val blocks = line.get("message").flatMap(_.asObject).flatMap(_.get("content")).flatMap(_.asArray).toList.flatten.flatMap(_.asObject)
        at.fold((us, rs)) { ms =>
          blocks.foldLeft((us, rs)) { case ((u, r), b) =>
            b.get("type").flatMap(_.asString) match
              case Some("tool_use") =>
                val id   = b.get("id").flatMap(_.asString)
                val name = b.get("name").flatMap(_.asString).getOrElse("?")
                val cmd  = b.get("input").flatMap(_.asObject).flatMap(_.get("command")).flatMap(_.asString)
                id.fold((u, r))(i => (if u.contains(i) then u else u.updated(i, Use(name, cmd, ms)), r))
              case Some("tool_result") =>
                b.get("tool_use_id").flatMap(_.asString).fold((u, r))(i => (u, if r.contains(i) then r else r.updated(i, ms)))
              case _ => (u, r)
          }
        }
    }
    uses.toList.flatMap((id, u) => results.get(id).map(end => ToolSpan(u.name, u.command, u.at, end))).sortBy(_.startMs)

  private val test  = """easyracer-verify|verify\.sh|\./test\.sh|\bgo\s+test\b|\bcargo\s+(?:test|nextest)\b|\bsbt\b[^|;&]*\btest|\bmvnw?\b[^|;&]*\b(?:test|verify|install)\b|\bgradlew?\b[^|;&]*\b(?:test|check)\b|\bnpm\s+(?:run\s+)?test\b|\b(?:vitest|jest|mocha)\b|\bnode\s+--test\b""".r
  private val run   = """\./run\.sh|\bgo\s+run\b|\bcargo\s+run\b|\bsbt\b[^|;&]*\brun|\bjava\s|\bnode\s|\bnpx\s+tsx\b|\btsx\s|\bexec:java\b""".r
  private val build = """\./build\.sh|\b(?:sbt|mvnw?|gradlew?|cargo|go|npm|npx|pnpm|yarn|tsc|javac|scala-cli|coursier|cs|rustup|jbang|mix|cabal|ghc|dotnet|swift|clojure|clj|elm|bundle|gem|pip|uv|opam|dune)\b""".r
  private val dock  = """\bdocker\b""".r

  def category(span: ToolSpan): String = span.name match
    case "Bash" =>
      val c = span.command.getOrElse("")
      if test.findFirstIn(c).isDefined then "test"
      else if run.findFirstIn(c).isDefined then "run"
      else if build.findFirstIn(c).isDefined then "build"
      else if dock.findFirstIn(c).isDefined then "docker"
      else "other"
    case "Read" | "Write" | "Edit" | "MultiEdit" | "Glob" | "Grep" | "NotebookEdit" => "files"
    case _                                                                       => "other"

  val categories: List[String] = List("build", "test", "run", "docker", "files", "other")

  // Union length of the spans (parallel tool calls count once).
  def unionMs(spans: List[ToolSpan]): Long =
    spans.sortBy(_.startMs).foldLeft((0L, Long.MinValue)) { case ((total, end), s) =>
      if s.endMs <= end then (total, end)
      else (total + s.endMs - math.max(s.startMs, end), s.endMs)
    }._1

  def toolTime(ws: Workspace): Task[List[Measurement]] =
    ws.run("cat /home/agent/.claude/projects/*/*.jsonl 2>/dev/null", 2.minutes).mapError(_.toThrowable).map { r =>
      val ss = spans(r.stdout.linesIterator)
      Measurement("time.tools", unionMs(ss).toDouble, s"${ss.size} tool calls") ::
        categories.map { c =>
          val in = ss.filter(category(_) == c)
          Measurement(s"time.tools.$c", unionMs(in).toDouble, s"${in.size} calls")
        }
    }

  // The build tool's dependency fetch for a project, by its build file.
  private val fetchScript =
    """set -u
      |rm -rf /tmp/dlm-fetch && mkdir -p /tmp/dlm-fetch/home /tmp/dlm-fetch/src
      |cd /workspace && tar --exclude=target --exclude=node_modules --exclude=.gradle --exclude=build --exclude=dist \
      |  --exclude=.bsp --exclude=.metals --exclude=.bloop --exclude=.git -cf - . | tar -xf - -C /tmp/dlm-fetch/src
      |cd /tmp/dlm-fetch/src
      |H=/tmp/dlm-fetch/home
      |export HOME=$H JAVA_TOOL_OPTIONS=-Duser.home=$H CARGO_HOME=$H/.cargo GOPATH=$H/go GOMODCACHE=$H/go/pkg/mod \
      |  GOFLAGS=-modcacherw NPM_CONFIG_CACHE=$H/.npm XDG_CACHE_HOME=$H/.cache COURSIER_CACHE=$H/.cache/coursier
      |if [ -f go.mod ]; then tool=go; cmd='go mod download'
      |elif [ -f Cargo.toml ]; then tool=cargo; cmd='cargo fetch'
      |elif [ -f build.sbt ]; then tool=sbt; cmd='sbt -batch "update; Test/update; scalaInstance"'
      |elif [ -f pom.xml ]; then tool=maven; if [ -x ./mvnw ]; then cmd='./mvnw -B -q dependency:go-offline'; else cmd='mvn -B -q dependency:go-offline'; fi
      |elif [ -f build.gradle ] || [ -f build.gradle.kts ]; then tool=gradle; if [ -x ./gradlew ]; then cmd='./gradlew --no-daemon -q dependencies'; else cmd='gradle --no-daemon -q dependencies'; fi
      |elif [ -f package.json ]; then tool=npm; if [ -f package-lock.json ]; then cmd='npm ci --no-audit --no-fund --ignore-scripts'; else cmd='npm install --no-audit --no-fund --ignore-scripts'; fi
      |elif grep -rlqs '^//DEPS' --include='*.java' .; then tool=jbang; export JBANG_DIR=$H/.jbang; cmd='for f in $(grep -rl "^//DEPS" --include="*.java" .); do jbang info classpath "$f" >/dev/null || exit 1; done'
      |elif [ -f mix.exs ]; then tool=mix; export MIX_HOME=$H/.mix HEX_HOME=$H/.hex; cmd='mix local.hex --force >/dev/null && mix deps.get'
      |elif [ -f deps.edn ]; then tool=clojure; export CLJ_CACHE=$H/.clojure; cmd='clojure -P'
      |elif ls *.cabal >/dev/null 2>&1; then tool=cabal; export CABAL_DIR=$H/.cabal; cmd='cabal update && cabal build --only-dependencies'
      |elif [ -f Package.swift ]; then tool=swift; cmd='swift package resolve'
      |elif ls *.fsproj *.csproj */*.fsproj */*.csproj >/dev/null 2>&1; then tool=dotnet; export NUGET_PACKAGES=$H/.nuget; cmd='dotnet restore'
      |elif [ -f Gemfile ]; then tool=bundler; export BUNDLE_PATH=$H/.bundle; cmd='bundle install'
      |else echo "FETCH tool=none ms=0 exit=0"; exit 0; fi
      |start=$(date +%s%3N)
      |sh -c "$cmd" > /tmp/dlm-fetch/log 2>&1; code=$?
      |end=$(date +%s%3N)
      |du -sk $H 2>/dev/null | awk '{print "FETCHKB " $1}'
      |echo "FETCH tool=$tool ms=$((end - start)) exit=$code"
      |[ $code -eq 0 ] || tail -20 /tmp/dlm-fetch/log
      |cd / && rm -rf /tmp/dlm-fetch
      |""".stripMargin

  private val fetchLine = """FETCH tool=(\S+) ms=(\d+) exit=(\d+)""".r
  private val sizeLine  = """FETCHKB (\d+)""".r

  def coldFetch(ws: Workspace): Task[List[Measurement]] =
    ws.run(fetchScript, 30.minutes).mapError(_.toThrowable).map { r =>
      val kb = sizeLine.findFirstMatchIn(r.stdout).map(_.group(1).toLong).getOrElse(0L)
      fetchLine.findFirstMatchIn(r.stdout).toList.map { m =>
        val exit = m.group(3).toInt
        val note = if exit == 0 then s"${m.group(1)}, ${kb / 1024} MB" else s"${m.group(1)} exited $exit: ${r.stdout.takeRight(600)}"
        Measurement("time.fetch", if exit == 0 then m.group(2).toDouble else -1.0, note)
      }
    }
