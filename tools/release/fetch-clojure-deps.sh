#!/usr/bin/env bash
# Download every Maven and git dependency of the jar build into ~/.m2 and
# ~/.gitlibs, so that the build itself downloads nothing.
#
# Maven Central answers HTTP 429 to GitHub's shared runners (the installers
# run of 2026-12-14 failed on maxmind-db-3.1.1.pom). The first try asks Maven
# Central. A later try asks Google's mirror of Maven Central, through a
# :mvn/repos override of "central". The override changes only the URL, so the
# files and the classpath are the same.
#
# Used by .github/workflows/installers.yml and .github/workflows/caches.yml.
set -euo pipefail

mirror='{:mvn/repos {"central" {:url "https://maven-central.storage-download.googleapis.com/maven2/"}}}'

for attempt in 1 2 3; do
  if [ "$attempt" = 1 ]; then
    clojure -P -X:build:prod && exit 0
  else
    clojure -Sdeps "$mirror" -P -X:build:prod && exit 0
  fi
  if [ "$attempt" = 3 ]; then
    echo "::error::Could not download the Clojure dependencies from Maven Central or from its Google mirror."
    exit 1
  fi
  echo "Try $attempt failed. Try $((attempt + 1)) uses the Google mirror of Maven Central in $((attempt * 20)) s."
  sleep $((attempt * 20))
done
