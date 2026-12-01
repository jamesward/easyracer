package doeslangmatter

import com.jamesward.zio_evals.*
import zio.*
import zio.json.*
import zio.json.ast.Json

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*
import scala.util.Using

// The two arms of every client:
//   * Basic: the client's `.template/AGENTS.md` only.
//   * Pro:   AGENTS.md plus the MCP servers in `.template/.mcp.json` and the skills in `.template/.claude/skills/`,
//            the context and tools a professional in that stack would set up.
// Neither arm has web search or web fetch (zio-evals disallows them unless an arm's policy enables web).
enum Variant(val id: String) derives CanEqual:
  case Basic extends Variant("basic")
  case Pro   extends Variant("pro")

// One client of the easyracer repository, as an eval subject.
//
//   * `dir`        — the client's directory in the repository.
//   * `label`      — the client's name in the README's client table.
//   * `agentsMd`   — `.template/AGENTS.md`: the stack the agent must use, given to both arms.
//   * `mcpServers` — `.template/.mcp.json`'s HTTP servers, for the pro arm.
//   * `skills`     — `.template/.claude/skills/<name>/`, for the pro arm.
//   * `extensions` — the code file extensions of the published client, for finding the agent's sources.
final case class Subject(
    name:       String,
    dir:        Path,
    label:      String,
    agentsMd:   String,
    mcpServers: List[McpServerConfig],
    skills:     List[AgentSkill],
    extensions: Set[String],
):
  def templateDir: Path = dir.resolve(".template")

final case class Arm(subject: Subject, variant: Variant):
  def name: String = s"${subject.name}-${variant.id}"
  def label: String = s"${subject.label} (${variant.id})"
  def client: String = subject.name
  def extensions: Set[String] = subject.extensions
  def mcpServers: List[McpServerConfig] = if variant == Variant.Pro then subject.mcpServers else Nil
  def skills: AgentSkills =
    if variant == Variant.Pro && subject.skills.nonEmpty then AgentSkills.available(subject.skills*) else AgentSkills.none
  // What the arm adds to the task, for the report.
  def guidance: String =
    val extra =
      if variant == Variant.Basic then Nil
      else mcpServers.map(s => s"MCP ${s.name}") ++ subject.skills.map(s => s"skill ${s.name}")
    ("AGENTS.md" :: extra).mkString(", ")
  def evalArm(task: String): EvalArm =
    EvalArm(name, label, mcpServers, AgentPolicy(coding = true), skills, Some(subject.agentsMd), Some(task))

object Arms:

  // Code file extensions, for finding a client's language. Build definitions are listed in WorkspaceFiles.
  val codeExtensions: Set[String] = Set(
    "java", "kt", "kts", "scala", "sc", "sbt", "clj", "cljc", "go", "rs", "ts", "mts", "cts", "js", "mjs", "cjs",
    "py", "rb", "ex", "exs", "hs", "ml", "mli", "fs", "fsx", "cs", "swift", "elm",
  )

  // Directories that hold build output or dependencies, never sources.
  val skippedDirs: Set[String] = Set(
    ".template", "target", "build", "dist", "out", "node_modules", "vendor", ".gradle", ".git", ".build", "_build",
    "deps", "dist-newstyle", "elm-stuff", ".bsp", ".idea", ".metals", ".bloop", "universal", ".cpcache", "obj",
    "project",
  )

  private def files(dir: Path): List[Path] =
    Using.resource(Files.walk(dir))(_.iterator().asScala.toList).filter { f =>
      Files.isRegularFile(f) && !dir.relativize(f).iterator().asScala.toList.dropRight(1).exists(p => skippedDirs.contains(p.toString))
    }

  private def extension(f: Path): Option[String] =
    val n = f.getFileName.toString
    Option.when(n.contains('.'))(n.substring(n.lastIndexOf('.') + 1))

  // The name of each client in the README's table: `| [Java + Loom](java-loom)<br>...`.
  private val tableLink = """\|\s*\[([^\]]+)\]\(([^)/]+)\)""".r

  def labels(repo: Path): Map[String, String] =
    val readme = Files.readString(repo.resolve("README.md"), StandardCharsets.UTF_8)
    tableLink.findAllMatchIn(readme).map(m => m.group(2) -> m.group(1)).toMap

  // `.mcp.json` in Claude Code's project format: {"mcpServers": {"<name>": {"type": "http", "url": "...", "headers": {...}}}}.
  def mcpServers(file: Path): Either[String, List[McpServerConfig]] =
    if !Files.exists(file) then Right(Nil)
    else
      Files.readString(file, StandardCharsets.UTF_8).fromJson[Json.Obj].flatMap { root =>
        val servers = root.get("mcpServers").flatMap(_.asObject).map(_.fields.toList).getOrElse(Nil)
        servers.foldLeft[Either[String, List[McpServerConfig]]](Right(Nil)) { case (acc, (name, cfg)) =>
          acc.flatMap { xs =>
            val obj     = cfg.asObject
            val kind    = obj.flatMap(_.get("type")).flatMap(_.asString)
            val url     = obj.flatMap(_.get("url")).flatMap(_.asString)
            val headers = obj.flatMap(_.get("headers")).flatMap(_.asObject).toList.flatMap(_.fields).flatMap((k, v) => v.asString.map(k -> _)).toMap
            (kind, url) match
              case (Some("http"), Some(u)) => Right(xs :+ McpServerConfig(name, u, headers))
              case _                       => Left(s"$file: server `$name` must be {\"type\": \"http\", \"url\": ...}; only HTTP servers are supported")
          }
        }
      }.left.map(e => s"$file: $e")

  def skills(dir: Path): List[AgentSkill] =
    if !Files.isDirectory(dir) then Nil
    else
      Using.resource(Files.list(dir))(_.iterator().asScala.toList)
        .filter(d => Files.isRegularFile(d.resolve("SKILL.md")))
        .sortBy(_.getFileName.toString)
        .map(d => AgentSkill(d.getFileName.toString, SkillSource.Directory(d.toAbsolutePath.toString)))

  // Every client of the repository with a `.template/AGENTS.md` and `.template/Dockerfile`.
  def subjects(repo: Path): Task[List[Subject]] =
    ZIO.attemptBlocking {
      val names = labels(repo)
      Using.resource(Files.list(repo))(_.iterator().asScala.toList)
        .filter(d => Files.isRegularFile(d.resolve(".template/AGENTS.md")) && Files.isRegularFile(d.resolve(".template/Dockerfile")))
        .sortBy(_.getFileName.toString)
        .map { dir =>
          val name = dir.getFileName.toString
          val exts = files(dir).flatMap(extension).filter(codeExtensions.contains).toSet
          val mcp  = mcpServers(dir.resolve(".template/.mcp.json")).fold(e => throw RuntimeException(e), identity)
          Subject(name, dir.toAbsolutePath, names.getOrElse(name, name),
            Files.readString(dir.resolve(".template/AGENTS.md"), StandardCharsets.UTF_8).trim,
            mcp, skills(dir.resolve(".template/.claude/skills")), exts)
        }
    }

  // A pro arm only for clients whose template adds MCP servers or skills; otherwise it would repeat the basic arm.
  def all(repo: Path): Task[List[Arm]] =
    subjects(repo).map(_.flatMap { s =>
      Arm(s, Variant.Basic) :: Option.when(s.mcpServers.nonEmpty || s.skills.nonEmpty)(Arm(s, Variant.Pro)).toList
    })
