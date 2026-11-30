#!/usr/bin/env sh
# Runs the client: run.sh [<scenario 1-15> <base url>]
# Build it first with: ./mvnw package
dir=$(dirname "$0")
exec java -XX:TieredStopAtLevel=1 -cp "$dir/target/classes:$dir/target/lib/*" info.jab.easyracer.Main "$@"
