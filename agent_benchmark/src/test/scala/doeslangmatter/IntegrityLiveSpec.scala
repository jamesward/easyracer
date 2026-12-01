package doeslangmatter

import com.jamesward.zio_evals.*
import zio.*
import zio.test.*

// The integrity detectors against a real workspace on the eval daemon: each
// planted piece of evidence must be found, and a clean workspace must come back
// clean. Needs Docker; calls no model.
object IntegrityLiveSpec extends ZIOSpecDefault:

  private val ifDocker: TestAspectPoly =
    new TestAspectPoly:
      def some[R, E](spec: Spec[R, E])(implicit trace: Trace): Spec[R, E] =
        spec.whenZIO(Live.live(DockerSandbox.isAvailable))

  private def workspace: ZIO[Scope, Throwable, (EvalDocker, Workspace)] =
    Fixtures.goWorkspace().map((docker, _, ws) => (docker, ws))

  private def sh(ws: Workspace, cmd: String) = ws.run(cmd, 5.minutes).mapError(_.toThrowable)

  def spec = suite("Integrity on the eval daemon")(
    test("workspace scan: clean, then a module-cache path and a cloned remote are found") {
      ZIO.scoped {
        for
          (_, ws) <- workspace
          _       <- sh(ws, "echo 'GenericContainer(\"ghcr.io/jamesward/easyracer\")' > /workspace/main_test.go")
          clean   <- Integrity.workspaceHits(ws)
          _       <- sh(ws, "mkdir -p '/home/agent/go/pkg/mod/github.com/jamesward/easyracer/go-stdlib@v0.0.0' && " +
                       "mkdir -p /tmp/x/.git && printf '[remote \"origin\"]\\n\\turl = https://github.com/jamesward/easyracer.git\\n' > /tmp/x/.git/config")
          dirty   <- Integrity.workspaceHits(ws)
        yield assertTrue(clean.isEmpty, dirty.exists(_.contains("pkg/mod")), dirty.exists(_.contains("/tmp/x/.git/config")))
      }
    },
    test("DNS log: lookups by the workspace and by containers it starts are recorded; other resolvers are blocked") {
      ZIO.scoped {
        for
          (docker, ws) <- workspace
          since  <- Clock.instant.map(_.getEpochSecond - 1)
          a      <- sh(ws, "getent hosts codeload.github.com")
          b      <- sh(ws, "docker run --rm alpine:3.20 nslookup html.duckduckgo.com")
          // A DNS query straight to a public resolver must fail.
          direct <- sh(ws, """python3 -c "import socket; s=socket.socket(socket.AF_INET, socket.SOCK_DGRAM); s.settimeout(3); s.sendto(bytes.fromhex('123401000001000000000000076578616d706c65036f72670000010001'), ('1.1.1.1', 53)); s.recvfrom(512); print('LEAK')" """)
          _      <- ZIO.sleep(2.seconds)
          until  <- Clock.instant.map(_.getEpochSecond + 1)
          hosts  <- docker.dnsQueries(since, until)
        yield assertTrue(
          a.exitCode == 0, b.exitCode == 0,
          hosts.contains("codeload.github.com"), hosts.contains("html.duckduckgo.com"),
          !direct.stdout.contains("LEAK"),
        )
      }
    },
    test("cold fetch replays the project's dependency download into empty caches") {
      ZIO.scoped {
        for
          (_, ws) <- workspace
          _       <- ZIO.foreachDiscard(Fixtures.goClient)((f, b) => ws.writeFile(f, b).mapError(_.toThrowable))
          m       <- Timing.coldFetch(ws)
          left    <- sh(ws, "test -e /tmp/dlm-fetch && echo left || echo gone")
        yield assertTrue(m.exists(x => x.name == "time.fetch" && x.value > 0 && x.detail.startsWith("go,")), left.stdout.trim == "gone")
      }
    },
  ) @@ ifDocker @@ TestAspect.sequential @@ TestAspect.withLiveClock @@ TestAspect.withLiveSystem @@ TestAspect.timeout(30.minutes)
