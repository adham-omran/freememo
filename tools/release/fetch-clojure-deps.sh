#!/usr/bin/env bash
# Download every Maven and git dependency of the jar build into ~/.m2 and
# ~/.gitlibs, so that the build itself downloads nothing.
#
# The uberjar resolves two classpaths: the CLI's -X:build:prod, and the basis
# that src-build/build.clj creates with the :prod alias alone. Without :build,
# version selection can pick other versions, so both are prepared here. The
# installers run of 2026-12-14 (v26.12.19428) prepared only the first, and the
# uberjar step then asked Maven Central again and got HTTP 429.
#
# Maven Central answers HTTP 429 to GitHub's shared runners. The first try asks
# Maven Central. When it fails, a later try asks Google's mirror of Maven
# Central through a user deps.edn that overrides the URL of "central", in the
# directory CLJ_CONFIG names. In GitHub Actions, CLJ_CONFIG also goes to
# GITHUB_ENV, so the later steps of the job (the uberjar and its basis) use the
# mirror too. The override changes only the URL, so the files are the same.
#
# Used by .github/workflows/installers.yml and .github/workflows/caches.yml.
set -euo pipefail

mirror_url='https://maven-central.storage-download.googleapis.com/maven2/'

prepare() {
  clojure -P -X:build:prod && clojure -P -A:prod
}

use_mirror() {
  local dir="${RUNNER_TEMP:-${TMPDIR:-/tmp}}/clj-config-mirror"
  mkdir -p "$dir"
  printf '{:mvn/repos {"central" {:url "%s"}}}\n' "$mirror_url" > "$dir/deps.edn"
  export CLJ_CONFIG="$dir"
  if [ -n "${GITHUB_ENV:-}" ]; then echo "CLJ_CONFIG=$dir" >> "$GITHUB_ENV"; fi
}

for attempt in 1 2 3; do
  prepare && exit 0
  if [ "$attempt" = 3 ]; then
    echo "::error::Could not download the Clojure dependencies from Maven Central or from its Google mirror."
    exit 1
  fi
  use_mirror
  echo "Try $attempt failed. Try $((attempt + 1)) uses the Google mirror of Maven Central in $((attempt * 20)) s."
  sleep $((attempt * 20))
done
