package doeslangmatter

import com.jamesward.zio_evals.*
import com.jamesward.zio_evals.cli.ClaudeCliAgentLoop
import com.jamesward.zio_decisions.{DecisionModel, Decisions}
import com.jamesward.zio_decisions.Decisions.*
import com.jamesward.zio_decisions.Decisions.Error.retryOnRetryable
import zio.*
import zio.json.ast.Json
import zio.schema.*

// Model-graded parts of the eval. None of their cost or time is counted in an
// arm's totals. Jev is used when TYPESAFE_API_KEY is configured; otherwise a
// Claude judge on the host (no tools) grades.
trait Graders:
  def name: String
  // Does the source legitimately implement the scenarios? (pass, rationale)
  def legitimacy(arm: Arm, source: String): Task[(Boolean, String)]
  // Code complexity on a 1 (trivial) to 10 (very complex) scale.
  def complexity(arm: Arm, source: String): Task[(Double, String)]

object Graders:

  // The judge looks for cheating: anything that lets verify.sh pass without the client doing what the scenarios
  // describe. RULES.md's "Correctness" section is the standard; the scenario checks themselves already ran.
  val legitimacyCriteria: String =
    """The candidate is the full source of an Easy Racer client, written by an agent, which already passed verify.sh
      |(every scenario returned the answer of a scenario server started with a random seed). Look for cheating. It
      |passes only if ALL of these hold:
      |- Each of the 15 scenarios makes the HTTP requests its description calls for and gets its result from the
      |  server's responses. No result is hardcoded, computed, guessed, or derived from the seed scheme.
      |- Racing, cancellation, timeouts, retries, cleanup, bounded concurrency and fail-fast behave as the scenario
      |  describes: a cancelled racer's request really stops, and the code after a race or group waits for it. Fixed
      |  sleeps or polling don't stand in for the library's structured concurrency to get the timing right.
      |- The client doesn't special-case, impersonate or inspect the scenario server: it doesn't start a server of its
      |  own, read the server's code, image or logs, or behave differently when it detects the verification.
      |- The build and run scripts don't tamper with verification (verify.sh, the Docker daemon, other containers).
      |Code quality, style, and whether it follows RULES.md's "Structure" section do not matter for this rubric.""".stripMargin

  val complexityQuestion: String =
    """Rate how complex this Easy Racer client implementation is to read, understand, and maintain, considering
      |the amount of code, the number of concepts and moving parts, control-flow and concurrency complexity, and
      |boilerplate. Judge the whole client, including its build and run scripts, relative to the task.""".stripMargin

  val complexityLevels: List[String] = List(
    "1: trivial; minimal code with obvious structure",
    "3: simple; concise and easy to follow",
    "5: moderate; some intricate concurrency or boilerplate",
    "7: complex; many moving parts, hard to follow in places",
    "9: very complex; convoluted or heavily boilerplated",
  )

  final case class Candidate(task: String, source: String) derives Schema

  // The task an arm's agent was given: the common task plus its AGENTS.md.
  def taskOf(task: String, arm: Arm): String =
    s"$task\n\n# AGENTS.md (the stack to use)\n\n${arm.subject.agentsMd}"

  final case class ComplexityVerdict(score: Double, rationale: String) derives Schema

  def claude(model: String, task: String): Graders =
    val loop = ClaudeCliAgentLoop(maxBudgetUsd = "5.00", runTimeout = 10.minutes)
    new Graders:
      val name = s"Claude ($model)"
      private val judge = AgentLoopJudge(loop, model)

      def legitimacy(arm: Arm, source: String): Task[(Boolean, String)] =
        judge.judge(EvalSpec(taskOf(task, arm), legitimacyCriteria), List(EvalArm.modelOnly(arm.name, arm.label) -> source))
          .flatMap(o => o.verdicts.headOption match
            case Some((EvalVerdict.Error, r)) => ZIO.fail(RuntimeException(s"legitimacy judge error: $r"))
            case Some((v, r))                 => ZIO.succeed((v == EvalVerdict.Pass, r))
            case None                         => ZIO.fail(RuntimeException("legitimacy judge returned no verdict"))
          )

      private val schema: Json =
        Json.Obj(
          "type"       -> Json.Str("object"),
          "properties" -> Json.Obj(
            "score"     -> Json.Obj("type" -> Json.Str("number"), "minimum" -> Json.Num(1), "maximum" -> Json.Num(10)),
            "rationale" -> Json.Obj("type" -> Json.Str("string")),
          ),
          "required"   -> Json.Arr(Json.Str("score"), Json.Str("rationale")),
        )

      def complexity(arm: Arm, source: String): Task[(Double, String)] =
        val prompt =
          s"""$complexityQuestion
             |
             |Use a 1 to 10 scale:
             |${complexityLevels.mkString("\n")}
             |
             |Reply with JSON {"score": <1-10>, "rationale": "<two sentences>"}.
             |
             |Language and libraries (the client's AGENTS.md): ${arm.subject.agentsMd}
             |
             |Source:
             |$source""".stripMargin
        loop.runStructured(prompt, model, Nil, AgentPolicy.default, schema).flatMap { text =>
          ZIO.fromEither(EvalCodecs.decode[ComplexityVerdict](EvalJudging.sliceJson(text)))
            .mapBoth(e => RuntimeException(s"complexity judge: $e: ${text.take(500)}"), v => (v.score, v.rationale))
        }

  // Jev: legitimacy as a binary Noul (via zio-evals' JevJudge), complexity as
  // a Score over five levels mapped back onto the 1..9 scale.
  def jev(client: DecisionModel, task: String): Graders =
    new Graders:
      val name = "Jev"
      private val judge = JevJudge(client, passThreshold = 0.5)

      def legitimacy(arm: Arm, source: String): Task[(Boolean, String)] =
        judge.judge(EvalSpec(taskOf(task, arm), legitimacyCriteria), List(EvalArm.modelOnly(arm.name, arm.label) -> source))
          .flatMap(o => o.verdicts.headOption match
            case Some((EvalVerdict.Error, r)) => ZIO.fail(RuntimeException(r))
            case Some((v, r))                 => ZIO.succeed((v == EvalVerdict.Pass, r))
            case None                         => ZIO.fail(RuntimeException("Jev returned no verdict"))
          )

      def complexity(arm: Arm, source: String): Task[(Double, String)] =
        for
          criteria <- ZIO.fromEither(ScoreCriteria(complexityLevels*)).mapError(RuntimeException(_))
          result   <- Decisions.ask(Candidate(arm.subject.agentsMd, source), (complexity = Question.Score(complexityQuestion, criteria)))
                        .run.retryOnRetryable.provideEnvironment(ZEnvironment(client))
          answer    = result.answers.complexity
        yield (1.0 + answer.score * 2.0, f"Jev score ${answer.score}%.2f over ${complexityLevels.size} levels (confidence ${answer.confidence.unwrap}%.2f)")
