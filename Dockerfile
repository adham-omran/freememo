# JDK 25 since 2026-11-04 (plans/jdk-25-upgrade.md). The JDK floats within 25.
# The Clojure CLI stays pinned, as it was on 17.
FROM clojure:temurin-25-tools-deps-1.12.6.1673 AS build
WORKDIR /app

# The build's heap, CHOSEN rather than inherited. Nothing set one before, so the
# JVM took its default MaxRAMPercentage=25 — a quarter of whatever the host has.
# On the 7.9 GB deploy box that is 1982 MB (measured with PrintFlagsFinal), and
# the `:prod` ClojureScript compile has grown past it: three deploys died with
# `OutOfMemoryError: Java heap space` inside `uberjar` at ~176 s, while the same
# commits built fine on a 16 GB machine whose quarter is 3996 MB. A build that
# fails or passes according to the builder's RAM.
#
# 3g sat above the measured need — 2560 MB produced a complete 64.6 MB jar,
# 1982 MB did not — and inside the old fedora box's headroom: 7.9 GB total,
# less the live color's 3 GiB mem_limit and ~0.3 GB of postgres/ontop/caddy.
#
# 4g since 2026-10-27. Run 414 (afc4005, 584 files) died with
# `OutOfMemoryError: Java heap space` at 242 s of the `:prod` compile under
# 3g, where run 413 (581 files) had completed at 241 s. The same tree built
# under 3g on a workstation, so the need sits at the 3g edge.
# The build now runs on truenas (deploy-truenas.sh), which evicts the resident
# model before building to free the memory. RAISING THIS WITHOUT THAT HEADROOM
# risks the kernel OOM killer choosing the LIVE container, which is an outage
# rather than a failed build.
#
# Absolute, not MaxRAMPercentage. docker-compose.prod.yml uses a percentage for
# the RUNTIME and is right to: that container has a `mem_limit` for the
# percentage to be a percentage OF. This stage has no limit, so a percentage is
# a share of the host — the accident being fixed. What the compile needs is a
# property of the codebase, not of the machine that happens to build it.
ENV JAVA_TOOL_OPTIONS="-Xmx4g"

COPY deps.edn deps.edn
# The preloads build again only when deps.edn changes. The version build args
# come later, just above the uberjar step: an ARG or ENV builds every layer
# after it again, and these values change on every commit. Before 2026-12-08
# they stood here, and each deploy spent about 20 s on the preloads and the
# vendor fetch (plans/deploy-speed.md §9).
#
# A cached preload layer does not freeze the Electric SNAPSHOT jars. The
# uberjar step resolves its own classpath and checks Clojars for each
# SNAPSHOT again.
RUN clojure -A:prod -M -e ::ok       # preload
RUN clojure -A:build:prod -M -e ::ok # preload

# Third-party client assets (PDF.js, Quill, Konva, KaTeX, …) are NOT in git.
# They are downloaded here and every byte is checked against the committed
# vendor-lock.sha256, so a compromised or drifted upstream fails the build
# instead of shipping. JDK-only — no curl, node or python in this stage.
#
# This runs BEFORE `COPY src` so editing a namespace does not re-download 3.4 MB;
# the layer is keyed on the lockfile and the fetcher alone.
COPY vendor-lock.sha256 vendor-lock.sha256
COPY src-build src-build
RUN clojure -X:build vendor/fetch!

COPY shadow-cljs.edn shadow-cljs.edn
COPY src src
COPY src-prod src-prod
COPY resources resources
COPY CHANGELOG.md CHANGELOG.md

# `COPY resources` above merges into the directory the fetch already populated.
# If that assumption ever breaks, the vendor tree would vanish and we would ship
# a jar whose every asset 404s — silently. This fails the build instead.
RUN clojure -X:build vendor/verify! && clojure -X:build vendor/check-refs!

# These change on every commit, so they come after every layer that does not
# need them. Only the uberjar step below reads them.
ARG VERSION
ENV VERSION=$VERSION
ARG GIT_COMMIT
ARG RELEASE_VERSION
ENV GIT_COMMIT=$GIT_COMMIT
ENV RELEASE_VERSION=$RELEASE_VERSION

# The shadow-cljs cache survives between builds in a BuildKit cache mount.
# Without it every deploy compiled all ~470 namespaces cold. A warm cache took
# the CLJS phase from about 100 s to about 7 s locally (plans/deploy-speed.md).
# The mount is not part of any image layer.
#
# shadow-cljs keys each namespace on the sha1 of its own source and of every
# source and jar it depends on, so a changed file or a new Electric SNAPSHOT jar
# recompiles what depends on it. It also compares the mtime of every CLJ file
# that a namespace's macros reach. A checkout gives every file a new mtime, so
# deploy-truenas.sh sets each mtime from the file's content before the build.
# Without that step the cache is never used.
#
# The same mtime check covers a macro in a .clj file, which is outside the
# cache key. With content-made mtimes, a change to such a macro recompiles
# every namespace that uses it.
#
# To empty the cache, run on the build host:
#   docker builder prune --filter type=exec.cachemount
RUN --mount=type=cache,id=freememo-shadow-cljs,target=/app/.shadow-cljs,sharing=locked \
    clojure -X:prod:build uberjar :version "\"$VERSION\"" :git-commit "\"$GIT_COMMIT\"" :release-version "\"$RELEASE_VERSION\"" :build/jar-name "app.jar"

FROM eclipse-temurin:25-jre AS app
WORKDIR /app
# ImageMagick + libheif provide HEIC/HEIF decode for Live Document photo
# uploads — the JVM's ImageIO has no HEIC codec, so /api/heic-preview shells
# out to `magick`. (Base switched from amazoncorretto:17 / Amazon Linux 2,
# whose ImageMagick package lacks a reliable HEIF delegate.)
# curl backs the compose healthcheck. graphviz provides `sfdp`, which lays out
# the knowledge-graph view server-side (freememo.kg-graph). On Ubuntu the
# `graphviz` package ships the sfdp BINARY but not its layout engine — that
# lives in libgvplugin-neato-layout8 (neato/fdp/sfdp family). Without it sfdp
# exits with "no layout engine support for sfdp", so it MUST be installed
# explicitly (it is not a graphviz dependency or recommend).
# ffmpeg (which also provides ffprobe) backs the video pipeline: probe duration,
# extract a 32 kbps mono MP3, and split it into Whisper-sized chunks
# (freememo.ffmpeg / plans/incremental-video.md §4.4). Without it a video still
# uploads and plays; it just gets no duration, waveform, or transcript.
# git carries every byte of an imported repository: a blob-less bare clone per
# repository, fetched on Update (freememo.git-clone,
# plans/commit-range-walkthrough.md §6.1.1). `check-attr --source` needs git
# 2.40 or later.
RUN apt-get update \
 && apt-get install -y --no-install-recommends imagemagick libheif1 curl graphviz libgvplugin-neato-layout8 ffmpeg git \
 && rm -rf /var/lib/apt/lists/*
# Typst renders the comprehension answer sheet as a PDF (freememo.answer-sheet).
# No Ubuntu release packages it, so this fetches one pinned release and checks
# its sha256 before unpacking, as vendor-lock.sha256 does for client assets. The
# digests are the ones GitHub lists for the v0.15.1 release assets. Without
# typst, the print endpoint serves its HTML sheet instead. xz-utils unpacks the
# .tar.xz, and is not in the base image on every architecture.
ARG TYPST_VERSION=0.15.1
ARG TARGETARCH
RUN apt-get update && apt-get install -y --no-install-recommends xz-utils && rm -rf /var/lib/apt/lists/* \
 && case "${TARGETARCH:-amd64}" in \
      amd64) triple=x86_64-unknown-linux-musl; sum=a6d077d0a95eed5a2eba715b2dae06be954f624ccbf85758a03f389ded33118c ;; \
      arm64) triple=aarch64-unknown-linux-musl; sum=5aa8d74a3d906e60ea12a66ac2f37f8eef1b14cbad7182a745e393a10c23dcee ;; \
      *) echo "no pinned typst for ${TARGETARCH}" >&2; exit 1 ;; \
    esac \
 && curl -fsSL -o /tmp/typst.tar.xz "https://github.com/typst/typst/releases/download/v${TYPST_VERSION}/typst-${triple}.tar.xz" \
 && echo "${sum}  /tmp/typst.tar.xz" | sha256sum -c - \
 && tar -xJf /tmp/typst.tar.xz -C /tmp \
 && install -m 0755 "/tmp/typst-${triple}/typst" /usr/local/bin/typst \
 && rm -rf /tmp/typst.tar.xz "/tmp/typst-${triple}" \
 && typst --version
COPY --from=build /app/target/app.jar app.jar

EXPOSE 8080
CMD java -cp app.jar clojure.main -m prod
