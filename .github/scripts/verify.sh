#!/usr/bin/env bash
# Runs all 15 scenarios of a client against one scenario server started with a random seed,
# and checks that each scenario's result is that scenario's answer.
#
# Usage, from the client's directory:
#   ../.github/scripts/verify.sh <run command...>
#
# The run command is called once per scenario as:
#   <run command...> <scenario number> <scenario server base url>
# and must print the scenario's result as the last line of its stdout.
#
# Environment variables:
#   EASYRACER_IMAGE      scenario server image (default: ghcr.io/jamesward/easyracer)
#   EASYRACER_SEED       seed for the server (default: random); set it to empty for the default answer "right"
#   EASYRACER_TIMEOUT    seconds allowed per scenario (default: 60)
#   EASYRACER_SCENARIOS  scenarios to run (default: "1 2 3 4 5 6 7 8 9 10 11 12 13 14 15")
#   EASYRACER_SERVER_HOST
#                        the host where the server's published port is reachable, when it isn't localhost (for example
#                        a Docker network's gateway, from inside a container that uses the daemon's socket). The port is
#                        then published on every interface, and the client isn't run in a container.
#   EASYRACER_CLIENT_IN_CONTAINER
#                        1 to run the client in a container on the same Docker network as the server, 0 not to
#                        (default: 1 with rootless Docker, whose port forwarding can't handle scenario 3's
#                        10,000 connections, otherwise 0)
#   EASYRACER_CLIENT_IMAGE
#                        image for running the client in a container (default: debian:stable-slim).
#                        /nix, /run/current-system, /etc/profiles, and $HOME are mounted read-only, and the
#                        client's directory read-write, so a client built on the host runs as is when its
#                        runtime is in one of those (e.g. on NixOS)

set -uo pipefail

if [ $# -eq 0 ]; then
  sed -n '2,31p' "$0" | sed 's/^# \{0,1\}//'
  exit 2
fi

image=${EASYRACER_IMAGE:-ghcr.io/jamesward/easyracer}
seed=${EASYRACER_SEED-$(od -An -N16 -tx1 /dev/urandom | tr -d ' \n')}
per_scenario_timeout=${EASYRACER_TIMEOUT:-60}
scenarios=${EASYRACER_SCENARIOS:-1 2 3 4 5 6 7 8 9 10 11 12 13 14 15}

server_host=${EASYRACER_SERVER_HOST:-}
publish_address=127.0.0.1
if [ -n "$server_host" ]; then
  EASYRACER_CLIENT_IN_CONTAINER=0
  publish_address=0.0.0.0
fi
if [ -z "${EASYRACER_CLIENT_IN_CONTAINER:-}" ]; then
  if docker info --format '{{.SecurityOptions}}' 2>/dev/null | grep -q rootless; then
    EASYRACER_CLIENT_IN_CONTAINER=1
  else
    EASYRACER_CLIENT_IN_CONTAINER=0
  fi
fi
in_container=$EASYRACER_CLIENT_IN_CONTAINER
client_image=${EASYRACER_CLIENT_IMAGE:-debian:stable-slim}
name=easyracer-verify-$$

# must match EasyRacerServer.answer
answer() {
  if [ -z "$seed" ]; then
    echo right
  else
    printf '%s' "$seed:$1" | sha256sum | cut -c1-10
  fi
}

# get the latest published image, unless it's a local image that isn't in a registry
docker pull -q "$image" >/dev/null 2>&1 || true

cleanup() {
  docker rm -f "$name-client" >/dev/null 2>&1
  docker stop "$name-server" >/dev/null 2>&1
  if [ "$in_container" = 1 ]; then docker network rm "$name" >/dev/null 2>&1; fi
}
trap cleanup EXIT

if [ "$in_container" = 1 ]; then
  docker image inspect "$client_image" >/dev/null 2>&1 || docker pull -q "$client_image" >/dev/null || exit 1
  docker network create "$name" >/dev/null || exit 1
  docker run -d --rm --name "$name-server" --network "$name" -e EASYRACER_SEED="$seed" "$image" >/dev/null || exit 1
  url="http://$name-server:8080"

  client_prefix=(docker run --rm --init --name "$name-client" --network "$name" -w "$PWD")
  for dir in /nix /run/current-system /etc/profiles "$HOME"; do
    if [ -e "$dir" ]; then client_prefix+=(-v "$(readlink -f "$dir"):$dir:ro"); fi
  done
  for var in PATH HOME JAVA_HOME LANG; do
    if [ -n "${!var:-}" ]; then client_prefix+=(-e "$var=${!var}"); fi
  done
  # the client's directory is usually under $HOME, so it's mounted read-write after $HOME
  client_prefix+=(-v "$PWD:$PWD" "$client_image")
else
  # retry, because rootless Docker can briefly keep a host port bound after a container stops
  started=
  for attempt in 1 2 3 4 5; do
    docker run -d --rm --name "$name-server" -p "$publish_address::8080" -e EASYRACER_SEED="$seed" "$image" >/dev/null && started=1 && break
    docker rm -f "$name-server" >/dev/null 2>&1
    sleep $((attempt * 2))
  done
  if [ -z "$started" ]; then
    echo "Could not start the scenario server" >&2
    exit 1
  fi
  port=$(docker port "$name-server" 8080/tcp | head -n1 | sed 's/.*://')
  url="http://${server_host:-localhost}:$port"
  client_prefix=()
fi

for _ in $(seq 1 60); do
  docker logs "$name-server" 2>&1 | grep -q "Started server" && break
  sleep 1
done
if ! docker logs "$name-server" 2>&1 | grep -q "Started server"; then
  echo "The scenario server did not start" >&2
  docker logs "$name-server" >&2
  exit 1
fi

log_dir=$(mktemp -d)
failures=0

for n in $scenarios; do
  expected=$(answer "$n")
  start=$(date +%s)
  timeout -k 5 "$per_scenario_timeout" "${client_prefix[@]}" "$@" "$n" "$url" > "$log_dir/$n.out" 2> "$log_dir/$n.err"
  status=$?
  # stopping the docker CLI doesn't stop the container it started
  docker rm -f "$name-client" >/dev/null 2>&1
  elapsed=$(( $(date +%s) - start ))
  got=$(tail -n1 "$log_dir/$n.out" | tr -d '\r')

  if [ $status -eq 0 ] && [ "$got" = "$expected" ]; then
    printf 'PASS  scenario %2s  %3ss\n' "$n" "$elapsed"
  else
    failures=$((failures + 1))
    if [ $status -eq 124 ] || [ $status -eq 137 ]; then
      reason="timed out after ${per_scenario_timeout}s"
    elif [ $status -ne 0 ]; then
      reason="exited with status $status"
    else
      reason="got \"$got\""
    fi
    printf 'FAIL  scenario %2s  %3ss  %s\n' "$n" "$elapsed" "$reason"
    echo "  --- stdout (last 20 lines)"
    tail -n 20 "$log_dir/$n.out" | sed 's/^/  /'
    echo "  --- stderr (last 20 lines)"
    tail -n 20 "$log_dir/$n.err" | sed 's/^/  /'
  fi

  # Scenario 3 leaves up to 9,999 connections for the server to tear down, which can take it a few seconds on a small
  # machine. A scenario started meanwhile gets slow responses: scenario 4's server then starts timing the timed-out
  # request late and sees it cancelled too early. Let the server settle first.
  if [ "$n" = 3 ]; then sleep 5; fi
done

rm -rf "$log_dir"

if [ $failures -ne 0 ]; then
  echo "$failures scenario(s) failed"
  exit 1
fi
echo "All scenarios passed"
