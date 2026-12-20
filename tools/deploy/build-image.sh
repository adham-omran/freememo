#!/usr/bin/env bash
# Build the FreeMemo image and push it to the registry.
#
# Runs in the job `image` of deploy-truenas.yml, on the runner
# `fedora-dev-build` (label `build`). The socket of that job container reaches
# the Docker daemon of fedora-dev, so the compile uses fedora-dev and not
# TrueNAS. On TrueNAS a build took the available memory to 632 MB and stalled
# every app (2026-12-20).
#
# Contract:
#   Precondition  — a git checkout with tags (fetch-depth 0). REGISTRY_TOKEN is
#                   set. /var/run/docker.sock reaches the build daemon.
#   Postcondition — $REGISTRY/$APP:<short commit> and $REGISTRY/$APP:unstable
#                   are in the registry. deploy-truenas.sh pulls the first one,
#                   because it derives the same tag from the same commit.
#   Postcondition — the stages `build` and `push` are on the dashboard
#                   `freememo`, with the Docker step of the build as N of M.
set -euo pipefail

REPO_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
cd "$REPO_DIR"

REGISTRY=${REGISTRY:-forge.adham-omran.com/adham}
APP=${APP:-electric-card-maker}
: "${REGISTRY_TOKEN:?REGISTRY_TOKEN required}"

APP_VERSION="$(git describe --tags --long --always --dirty)"
GIT_COMMIT="$(git rev-parse --short HEAD)"
RELEASE_VERSION="$(tools/release/release-version.sh)"
APP_IMAGE="$REGISTRY/$APP:$GIT_COMMIT"

# shellcheck source=tools/deploy/pipeline-metrics.sh
source tools/deploy/pipeline-metrics.sh
trap stage_fail_open EXIT

echo "build: ${APP_VERSION} (${GIT_COMMIT}) on ${PIPELINE_HOST}"
echo "build: image ${APP_IMAGE}"
pipeline_reset
stage_start build

# --- file times for the shadow-cljs cache -----------------------------------
# The Dockerfile keeps the shadow-cljs cache in a BuildKit cache mount. Before
# shadow-cljs reuses a cached namespace, it compares the mtime of every CLJ file
# that the namespace's macros reach, and every Electric .cljc reaches most of
# the app. actions/checkout gives every file the checkout time, so without this
# step every deploy recompiled all ~478 namespaces (run 447,
# plans/deploy-speed.md §8.3). COPY keeps the mtime from the build context.
#
# Pre: the working tree is a git checkout.
# Post: each tracked file with no change from the index has an mtime made from
# the first 28 bits of its blob id, so the same content gets the same mtime on
# every checkout. A changed file gets another mtime, except about 1 time in
# 2^28. A file with a change from the index keeps its real mtime, so it
# recompiles. Symlinks and submodules are left alone.
# A failure here only costs a cold compile, so it cannot fail the build.
stamp_mtimes_from_content() {
  local meta path mode blob stamped=0
  local -A changed=()
  while IFS= read -r -d '' path; do changed[$path]=1; done < <(git diff --name-only -z)
  while IFS=$'\t' read -r -d '' meta path; do
    mode=${meta%% *}
    blob=${meta#* }; blob=${blob%% *}
    [[ $mode == 100* && -z ${changed[$path]:-} ]] || continue
    touch -m -d "@$(( 0x${blob:0:7} + 1000000000 ))" -- "$path" && stamped=$((stamped + 1))
  done < <(git ls-files -s -z)
  echo "build: set the mtime of ${stamped} files from their content"
}
stamp_mtimes_from_content || echo "build: WARNING — could not set file times, the client compiles cold"

# --- build ------------------------------------------------------------------
echo "$REGISTRY_TOKEN" | docker login "${REGISTRY%%/*}" -u adham --password-stdin
docker build --progress=plain \
  --build-arg "VERSION=$APP_VERSION" \
  --build-arg "GIT_COMMIT=$GIT_COMMIT" \
  --build-arg "RELEASE_VERSION=$RELEASE_VERSION" \
  --label "org.opencontainers.image.revision=$GIT_COMMIT" \
  -t "$APP_IMAGE" -t "$REGISTRY/$APP:unstable" . 2>&1 | report_build_steps
stage_end 1

# --- push -------------------------------------------------------------------
stage_start push
docker push "$APP_IMAGE"
docker push "$REGISTRY/$APP:unstable"
stage_end 1

if [[ -n ${GITHUB_OUTPUT:-} ]]; then echo "image=$APP_IMAGE" >> "$GITHUB_OUTPUT"; fi

# --- reclaim ----------------------------------------------------------------
# Keep the three newest versions on this daemon. In-use images are skipped by
# docker itself.
docker images "$REGISTRY/$APP" --format '{{.Repository}}:{{.Tag}}' \
  | grep -v ':unstable$' \
  | tail -n +4 \
  | xargs -r docker image rm 2>/dev/null || true
echo "build: done — ${APP_IMAGE}"
