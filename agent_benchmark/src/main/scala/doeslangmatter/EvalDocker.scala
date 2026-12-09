package doeslangmatter

import com.jamesward.zio_evals.*
import zio.*

import java.nio.channels.FileChannel
import java.nio.file.{Files, Path, Paths, StandardOpenOption}
import java.nio.file.attribute.PosixFilePermissions
import java.security.MessageDigest

// The Docker daemon evals run on: a dedicated docker-in-docker daemon (see
// `Dind`), never the host's. Arm images, the scenario image, workspaces, the
// scenario servers verify.sh starts, and every container an agent starts live there, so agent
// code that controls "the" Docker daemon controls only this one.
//
//   * `host`     — the daemon's socket as the host CLI reaches it (`-H`).
//   * `network`  — the user-defined network workspaces join.
//   * `gateway`  — that network's gateway, where ports that containers publish
//                  are reachable from a workspace.
final case class EvalDocker(host: String, network: String, gateway: String):

  private val cli = List("docker", "-H", host)

  def run(args: List[String], timeout: Duration = 2.minutes): Task[HostProcess.Result] =
    HostProcess.run(cli ++ args, timeout)

  def runOk(args: List[String], timeout: Duration = 2.minutes): Task[String] =
    run(args, timeout).flatMap { r =>
      if r.exitCode == 0 then ZIO.succeed(r.stdout.trim)
      else ZIO.fail(RuntimeException(s"docker ${args.mkString(" ").take(200)} exited ${r.exitCode}: ${r.stderr.trim.take(2000)}"))
    }

  // Environment every workspace command sees. The socket is the dind daemon's
  // (mounted at the default path); ports published by containers the agent
  // starts are reachable at the network gateway, which Testcontainers clients
  // read from TESTCONTAINERS_HOST_OVERRIDE.
  def workspaceEnv(scenarioImage: String = Prompt.image): Map[String, String] =
    Map(
      "DOCKER_HOST"                           -> "unix:///var/run/docker.sock",
      "TESTCONTAINERS_DOCKER_SOCKET_OVERRIDE" -> "/var/run/docker.sock",
      "TESTCONTAINERS_HOST_OVERRIDE"          -> gateway,
      // verify.sh publishes the scenario server on every interface and reaches it at the gateway, and starts the
      // scenario image chosen for this run (`-Deval.scenarioImage`, by default the published one).
      "EASYRACER_SERVER_HOST"                 -> gateway,
      "EASYRACER_IMAGE"                       -> scenarioImage,
      "HOME"                                  -> "/home/agent",
    )

  // Each workspace gets its own network namespace with a wide ephemeral port
  // range and TIME_WAIT reuse (scenario 3 opens 10,000 connections; the
  // default range runs out between back-to-back runs), and enough file
  // descriptors. Workspaces run as container root inside the dind daemon so
  // they can use its socket; that is not root on the host.
  def sandbox(image: String, cpus: Option[String] = None, scenarioImage: String = Prompt.image): DockerSandbox =
    DockerSandbox(
      defaultImage = image,
      user         = Some("0"),
      network      = Some(network),
      mounts       = List(DockerMount("/var/run/docker.sock", "/var/run/docker.sock")),
      env          = workspaceEnv(scenarioImage),
      extraRunArgs = EvalDocker.clientTuning ++ cpus.toList.flatMap(c => List("--cpuset-cpus", c)),
      namePrefix   = "dlm",
      dockerHost   = Some(host),
    )

  // Builds the base image and each client's image (its `.template/Dockerfile`, built on the base) inside the
  // daemon, tagged with a hash of their inputs so a change rebuilds. The base image's build context is `baseDir`
  // plus the repository's verify.sh, which the base Dockerfile installs as `easyracer-verify`. Returns the tag per
  // client.
  def ensureImages(baseDir: Path, verifySh: Array[Byte], subjects: List[Subject]): Task[Map[String, String]] =
    def hash(parts: Array[Byte]*): String =
      val md = MessageDigest.getInstance("SHA-256")
      parts.foreach(md.update)
      md.digest().take(6).map(b => f"$b%02x").mkString
    def read(f: Path): Task[Array[Byte]] = ZIO.attemptBlocking(Files.readAllBytes(f))
    val baseContext: ZIO[Scope, Throwable, Path] =
      ZIO.acquireRelease(ZIO.attemptBlocking(Files.createTempDirectory("dlm-base")))(d =>
        ZIO.attemptBlocking(Files.walk(d).sorted(java.util.Comparator.reverseOrder()).forEach(Files.delete)).ignoreLogged
      ).tap { d =>
        ZIO.attemptBlocking {
          Files.list(baseDir).forEach(f => if Files.isRegularFile(f) then Files.copy(f, d.resolve(f.getFileName)))
          Files.write(d.resolve("verify.sh"), verifySh)
        }
      }
    for
      baseDockerfile <- read(baseDir.resolve("Dockerfile"))
      baseTag         = s"dlm-base:${hash(baseDockerfile, verifySh)}"
      _              <- ZIO.scoped(baseContext.flatMap(ctx => DockerSandbox.ensureImage(baseTag, ctx, dockerHost = Some(host))))
      tags           <- ZIO.foreach(subjects) { s =>
                          read(s.templateDir.resolve("Dockerfile")).flatMap { df =>
                            val tag = s"dlm-${s.name}:${hash(baseDockerfile, verifySh, df)}"
                            DockerSandbox.ensureImage(tag, s.templateDir, Map("BASE" -> baseTag), dockerHost = Some(host)).as(s.name -> tag)
                          }
                        }
    yield tags.toMap

  // Fails unless a container started with `--cpuset-cpus cpus` really runs on those CPUs (Docker only warns when the
  // cpuset controller isn't available, and then runs the container on every CPU).
  def checkCpuset(image: String, cpus: String): Task[Unit] =
    run(List("run", "--rm", "--cpuset-cpus", cpus, "--entrypoint", "sh", image, "-c", "grep Cpus_allowed_list /proc/self/status"), 2.minutes)
      .flatMap { r =>
        val allowed = r.stdout.split("\\s+").lastOption.getOrElse("")
        ZIO.fail(RuntimeException(
          s"workspaces can't be pinned to CPUs $cpus (they got `$allowed`; ${r.stderr.trim.take(300)}). Delegate the cpuset " +
            "cgroup controller to user sessions (systemd user@.service Delegate=\"cpu cpuset io memory pids\") or run with -Deval.cpus=none"
        )).unless(r.exitCode == 0 && allowed == cpus).unit
      }

  // Pulls the scenario server image so no run pays (or races) for the pull, and returns its reference (the digest
  // for the report). An image that exists only in this daemon (a locally built one, `-Deval.scenarioImage`) is used
  // as is, identified by its id.
  def pullScenarioImage(image: String = Prompt.image): Task[String] =
    runOk(List("image", "inspect", "--format", "{{.Id}}", image), 30.seconds).either.flatMap {
      case Right(id) => ZIO.succeed(s"$image@$id")
      case Left(_)   =>
        runOk(List("pull", "-q", image), 10.minutes) *>
          runOk(List("image", "inspect", "--format", "{{index .RepoDigests 0}}", image), 30.seconds)
    }

  def easyracerContainers(image: String = Prompt.image): Task[Set[String]] =
    runOk(List("ps", "-aq", "--filter", s"ancestor=$image"), 30.seconds)
      .map(_.linesIterator.map(_.trim).filter(_.nonEmpty).toSet)

  def removeContainers(ids: Set[String]): UIO[Unit] =
    ZIO.when(ids.nonEmpty)(run(List("rm", "-f") ++ ids.toList)).ignoreLogged.unit

  // Images of containers started in [sinceEpoch, untilEpoch].
  def containersStarted(sinceEpoch: Long, untilEpoch: Long): Task[List[String]] =
    runOk(
      List("events", "--since", sinceEpoch.toString, "--until", untilEpoch.toString,
        "--filter", "type=container", "--filter", "event=start", "--format", "{{.Actor.Attributes.image}}"),
      1.minute,
    ).map(_.linesIterator.map(_.trim).filter(_.nonEmpty).toList)

  // Hostnames looked up through the eval daemon's resolver in [since, until]
  // (epoch seconds), with counts.
  def dnsQueries(sinceEpoch: Long, untilEpoch: Long): Task[Map[String, Int]] =
    run(List("logs", "--since", sinceEpoch.toString, "--until", untilEpoch.toString, Dind.dnsContainer), 2.minutes).map { r =>
      EvalDocker.queryLine.findAllMatchIn(r.stdout + "\n" + r.stderr).map(_.group(1).stripSuffix(".").toLowerCase)
        .toList.groupBy(identity).view.mapValues(_.size).toMap
    }

// The CPUs workspaces are pinned to by default (`docker run --cpuset-cpus`): the upper half of the machine's cores,
// or none on a machine with fewer than 4. The kernel then runs everything in a workspace (the agent, the builds and
// clients it runs, the harness's verification) only on those cores, and runtimes see that many cores
// (`availableProcessors`, `NumCPU`, `available_parallelism`), so a client that keeps "every core" busy (scenario
// 10) measures the cores it has. Host processes may still use those cores, but the scheduler moves them to the idle
// ones. Containers the agent starts through the Docker socket (the scenario server) are not pinned. With rootless
// Docker this needs the cpuset cgroup controller delegated to user sessions (systemd `Delegate=`); without it Docker
// ignores the option with a warning, which `checkCpuset` turns into an error.
object Cpus:
  def default: Option[String] =
    val n = java.lang.Runtime.getRuntime.availableProcessors
    Option.when(n >= 4)(s"${n / 2}-${n - 1}")

object EvalDocker:
  // A CoreDNS `log` line: `[INFO] 10.213.0.5:4000 - 123 "A IN example.com. udp 40 false 1232" NOERROR ...`.
  val queryLine = """"(?:A|AAAA|CNAME|HTTPS|SVCB) IN (\S+) """.r

  val clientTuning: List[String] = List(
    "--ulimit", "nofile=65536:65536",
    "--sysctl", "net.ipv4.ip_local_port_range=1024 65000",
    "--sysctl", "net.ipv4.tcp_tw_reuse=1",
  )

// Starts (or reuses) the dedicated docker-in-docker daemon evals run on, as a
// privileged container on the host's Docker. Its image store is a named
// volume, so images built inside survive restarts. Its socket is bind-mounted
// to `<stateDir>/docker.sock` for the harness.
//
//   * `--userland-proxy=false` makes published ports plain iptables DNAT (the
//     userland proxy drops connections under scenario 3's 10,000-connection
//     burst).
//   * Every container's DNS goes to a logging resolver (CoreDNS, `dnsContainer`)
//     on the daemon's default-bridge gateway (`--bip`, `--dns`), and DNS or
//     DNS-over-TLS to anywhere else is rejected, so the log is a complete record
//     of the hostnames looked up by the agent and everything it starts
//     (Integrity uses it). Image pulls and builds by the daemon itself are not
//     agent activity.
object Dind:
  val image        = "docker:29.8.1-dind"
  val container    = "dlm-dind"
  val volume       = "dlm-dind-data"
  val network      = "dlm"
  val dnsImage     = "coredns/coredns:1.14.7"
  val dnsContainer = "dlm-dns"
  val bridgeIp     = "10.213.0.1"

  private val daemonArgs = List(
    "dockerd", "--host=unix:///var/run/docker.sock", "--host=unix:///run/dlm/docker.sock",
    "--userland-proxy=false", s"--bip=$bridgeIp/24", s"--dns=$bridgeIp",
  )

  // Identifies the daemon configuration, so a change recreates the container.
  private val configLabel: String =
    val md = MessageDigest.getInstance("SHA-256")
    md.update((image :: daemonArgs).mkString(" ").getBytes)
    md.digest().take(6).map(b => f"$b%02x").mkString

  def defaultStateDir: UIO[Path] =
    System.env("XDG_RUNTIME_DIR").orElseSucceed(None).map(_.filter(_.nonEmpty).fold(Paths.get("/tmp/dlm-dind"))(d => Paths.get(d, "dlm-dind")))

  private def host(args: String*): Task[HostProcess.Result] = HostProcess.run("docker" :: args.toList, 5.minutes)

  private def hostOk(args: String*): Task[String] =
    host(args*).flatMap(r =>
      if r.exitCode == 0 then ZIO.succeed(r.stdout.trim)
      // the end of stderr: the error follows any progress output (an image's pull)
      else ZIO.fail(RuntimeException(s"docker ${args.mkString(" ").take(200)} failed: ${r.stderr.trim.takeRight(1500)}"))
    )

  private def responds(socket: String): UIO[Boolean] =
    HostProcess.run(List("docker", "-H", socket, "info", "--format", "{{.ServerVersion}}"), 30.seconds).map(_.exitCode == 0).orElseSucceed(false)

  def start: Task[EvalDocker] = defaultStateDir.flatMap(start)

  // A command in the daemon's container succeeds.
  private def inside(command: String*): UIO[Boolean] =
    HostProcess.run(List("docker", "exec", container) ++ command, 30.seconds).map(_.exitCode == 0).orElseSucceed(false)

  // The daemon's socket, usable by this user. Its dockerd creates it as root: rootless Docker (a developer's machine)
  // maps that root to the user, but rootful Docker (CI's runners) doesn't, so it's opened to all, in a state directory
  // only the user can enter.
  private def reachable(stateDir: Path, socket: String): Task[Unit] =
    for
      _ <- ZIO.attemptBlocking(Files.setPosixFilePermissions(stateDir, PosixFilePermissions.fromString("rwx------")))
      _ <- inside("chmod", "666", "/run/dlm/docker.sock")
      _ <- responds(socket).repeatUntil(identity).timeoutFail(RuntimeException(s"$socket does not respond"))(1.minute)
    yield ()

  // Specs share the daemon and start it concurrently, in this JVM and in others (sbt runs test suites in more than
  // one); creating its containers must not race: one at a time here, and a file lock across processes.
  private val startLock: Semaphore = Unsafe.unsafe(unsafe => Semaphore.unsafe.make(1L)(using unsafe))

  def start(stateDir: Path): Task[EvalDocker] =
    startLock.withPermit(ZIO.scoped(processLock(stateDir) *> startUnlocked(stateDir)))

  private def processLock(stateDir: Path): RIO[Scope, Unit] =
    ZIO.acquireRelease(ZIO.attemptBlocking {
      Files.createDirectories(stateDir)
      val channel = FileChannel.open(stateDir.resolve("start.lock"), StandardOpenOption.CREATE, StandardOpenOption.WRITE)
      channel -> channel.lock()
    })((channel, lock) => ZIO.attemptBlocking { lock.release(); channel.close() }.ignoreLogged).unit

  private def startUnlocked(stateDir: Path): Task[EvalDocker] =
    val socket = s"unix://${stateDir.toAbsolutePath}/docker.sock"
    for
      state   <- host("inspect", "-f", "{{.State.Running}} {{index .Config.Labels \"dlm.config\"}}", container)
      current  = state.exitCode == 0 && state.stdout.trim == s"true $configLabel"
      ok      <- if current then reachable(stateDir, socket).as(true).catchAllCause(c =>
                   ZIO.logInfoCause(s"$container is running but $socket doesn't respond: starting it again", c).as(false))
                 else ZIO.succeed(false)
      _       <- ZIO.unless(ok) {
                   for
                     _ <- ZIO.logInfo(s"starting $container ($image, config $configLabel), socket $socket")
                     _ <- host("rm", "-f", container)
                     _ <- ZIO.attemptBlocking(Files.createDirectories(stateDir))
                     _ <- hostOk("pull", "-q", image)
                     _ <- hostOk(List("run", "-d", "--name", container, "--privileged", "--restart", "unless-stopped",
                            "--label", s"dlm.config=$configLabel",
                            "-e", "DOCKER_TLS_CERTDIR=",
                            "-v", s"$volume:/var/lib/docker",
                            "-v", s"${stateDir.toAbsolutePath}:/run/dlm",
                            image) ++ daemonArgs*).tapError(_ =>
                            host("logs", "--tail", "30", container).flatMap(l => ZIO.logWarning(s"$container's log: ${l.stdout}${l.stderr}")).ignore)
                     _ <- inside("docker", "info").repeatUntil(identity).timeoutFail(RuntimeException(s"$container did not come up"))(2.minutes)
                     _ <- reachable(stateDir, socket)
                   yield ()
                 }
      _       <- startDns(stateDir, socket)
      cli      = List("docker", "-H", socket)
      exists  <- HostProcess.run(cli ++ List("network", "inspect", network), 30.seconds).map(_.exitCode == 0)
      _       <- ZIO.unless(exists)(HostProcess.run(cli ++ List("network", "create", network), 30.seconds))
      gateway <- HostProcess.run(cli ++ List("network", "inspect", "-f", "{{(index .IPAM.Config 0).Gateway}}", network), 30.seconds)
                   .map(_.stdout.trim).filterOrFail(_.nonEmpty)(RuntimeException(s"no gateway for network $network"))
      _       <- ZIO.logInfo(s"eval docker: $socket network=$network gateway=$gateway dns=$bridgeIp")
    yield EvalDocker(socket, network, gateway)

  // The logging resolver, on the daemon's host network (reachable at
  // `bridgeIp` from every container), forwarding to the dind container's own
  // upstream resolver; plus the egress rules that make it the only resolver.
  private def startDns(stateDir: Path, socket: String): Task[Unit] =
    val cli = List("docker", "-H", socket)
    def dind(args: String*): Task[HostProcess.Result] = HostProcess.run(List("docker", "exec", container) ++ args, 1.minute)
    for
      upstream <- dind("awk", "/^nameserver/{print $2; exit}", "/etc/resolv.conf").map(_.stdout.trim)
                    .filterOrFail(u => u.nonEmpty && !u.startsWith("127."))(RuntimeException("dind has no usable upstream DNS server"))
      corefile  = s".:53 {\n    log\n    errors\n    forward . $upstream\n}\n"
      corePath  = stateDir.resolve("Corefile")
      // When the state directory is wiped (a reboot clears $XDG_RUNTIME_DIR) while the daemon's volume keeps the
      // resolver container, the daemon recreates the missing bind-mount source as a directory. Replace it with the
      // file, and recreate the container so it mounts the file.
      stray    <- ZIO.attemptBlocking(Files.isDirectory(corePath))
      _        <- ZIO.when(stray)(
                    ZIO.attemptBlocking(Files.delete(corePath)) *> HostProcess.run(cli ++ List("rm", "-f", dnsContainer), 1.minute)
                  )
      _        <- ZIO.attemptBlocking(Files.writeString(corePath, corefile))
      isRunning = HostProcess.run(cli ++ List("inspect", "-f", "{{.State.Running}}", dnsContainer), 30.seconds)
                    .map(r => r.exitCode == 0 && r.stdout.trim == "true").orElseSucceed(false)
      running  <- isRunning
      _        <- ZIO.unless(running) {
                    HostProcess.run(cli ++ List("rm", "-f", dnsContainer), 30.seconds) *>
                      HostProcess.run(cli ++ List("run", "-d", "--name", dnsContainer, "--network", "host", "--restart", "unless-stopped",
                        "-v", "/run/dlm/Corefile:/Corefile:ro", dnsImage, "-conf", "/Corefile"), 5.minutes).flatMap(r =>
                        // Under load (another spec running scenario 3) the first inspect can miss a running resolver,
                        // and then the name is taken: that resolver is fine to use.
                        ZIO.unless(r.exitCode == 0)(
                          isRunning.flatMap(ok => ZIO.fail(RuntimeException(s"starting $dnsContainer failed: ${r.stderr.trim}")).unless(ok))
                        )
                      )
                  }
      // Containers may resolve only through dlm-dns (INPUT on the daemon's
      // host), not directly with DNS or DNS-over-TLS to anywhere (FORWARD).
      _        <- ZIO.foreachDiscard(List("udp 53", "tcp 53", "tcp 853", "udp 853")) { rule =>
                    val Array(proto, port) = rule.split(" "): @unchecked
                    val spec = List("DOCKER-USER", "-p", proto, "--dport", port, "-j", "REJECT")
                    dind(("iptables" :: "-C" :: spec)*).flatMap(c => ZIO.unless(c.exitCode == 0)(dind(("iptables" :: "-I" :: spec)*)))
                  }
      ready    <- HostProcess.run(cli ++ List("run", "--rm", "alpine:3.20", "nslookup", "dl-cdn.alpinelinux.org"), 2.minutes)
                    .repeatUntil(_.exitCode == 0).timeout(1.minute)
      _        <- ZIO.fail(RuntimeException(s"$dnsContainer does not resolve")).when(ready.isEmpty)
    yield ()
