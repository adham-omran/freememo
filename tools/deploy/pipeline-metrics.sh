# shellcheck shell=bash
# Stage metrics of one deploy pipeline, for the Grafana dashboard `freememo`.
# Sourced by tools/deploy/build-image.sh (fedora-dev) and deploy-truenas.sh
# (TrueNAS). Neither push can fail a build or a deploy: losing a metric must
# never cost a release.
#
# Each stage has its own Pushgateway group, job/freememo-pipeline/stage/<name>,
# because a push replaces every series of a metric name inside its group.
#
#   freememo_pipeline_stage_start_timestamp_seconds  when the stage started
#   freememo_pipeline_stage_end_timestamp_seconds    when it ended, 0 while it runs
#   freememo_pipeline_stage_state                    2 running, 1 done, 0 failed
#   freememo_build_step_current, _total              the Docker build step, as N of M
#
# Every series carries host, commit and version, so the dashboard names the
# machine that did the work.
#
# Pre: APP_VERSION and GIT_COMMIT are set.

PUSHGATEWAY="${PUSHGATEWAY:-http://192.168.0.8:31004}"
PIPELINE_HOST="${PIPELINE_HOST:-$(cat /etc/hostname 2>/dev/null || hostname)}"
PIPELINE_STAGES=(build push pull start health promote)
PIPELINE_OPEN_STAGE=""

_pipeline_push() {
  # $1 is the group path after /metrics/job/. The body arrives on stdin.
  curl -sf --max-time 5 --data-binary @- "$PUSHGATEWAY/metrics/job/$1" >/dev/null 2>&1 \
    || echo "pipeline: WARNING — Pushgateway at ${PUSHGATEWAY} did not take ${1}" >&2
}

_pipeline_labels() {
  printf 'host="%s",commit="%s",version="%s"' "$PIPELINE_HOST" "$GIT_COMMIT" "$APP_VERSION"
}

# Delete the groups of the previous pipeline, so the dashboard shows this one
# from its first stage. Called once, by the first job of the pipeline.
pipeline_reset() {
  local s
  for s in "${PIPELINE_STAGES[@]}"; do
    curl -sf --max-time 5 -X DELETE "$PUSHGATEWAY/metrics/job/freememo-pipeline/stage/$s" >/dev/null 2>&1 || true
  done
  printf '%s\n' \
    '# TYPE freememo_pipeline_info gauge' \
    "freememo_pipeline_info{$(_pipeline_labels)} 1" \
    '# TYPE freememo_pipeline_start_timestamp_seconds gauge' \
    "freememo_pipeline_start_timestamp_seconds $(date +%s)" \
    | _pipeline_push freememo-pipeline
}

# $1 is the stage. $2 is the state, $3 the end time.
_pipeline_stage() {
  local labels; labels=$(_pipeline_labels)
  printf '%s\n' \
    '# TYPE freememo_pipeline_stage_start_timestamp_seconds gauge' \
    "freememo_pipeline_stage_start_timestamp_seconds{$labels} ${PIPELINE_STAGE_START}" \
    '# TYPE freememo_pipeline_stage_end_timestamp_seconds gauge' \
    "freememo_pipeline_stage_end_timestamp_seconds{$labels} $3" \
    '# TYPE freememo_pipeline_stage_state gauge' \
    "freememo_pipeline_stage_state{$labels} $2" \
    | _pipeline_push "freememo-pipeline/stage/$1"
}

stage_start() {
  PIPELINE_OPEN_STAGE="$1"
  PIPELINE_STAGE_START=$(date +%s)
  echo "pipeline: stage $1 started on ${PIPELINE_HOST}"
  _pipeline_stage "$1" 2 0
}

# $1 is 1 for done and 0 for failed. It closes the open stage.
stage_end() {
  [[ -n "$PIPELINE_OPEN_STAGE" ]] || return 0
  _pipeline_stage "$PIPELINE_OPEN_STAGE" "$1" "$(date +%s)"
  echo "pipeline: stage ${PIPELINE_OPEN_STAGE} $([[ $1 == 1 ]] && echo done || echo failed) after $(( $(date +%s) - PIPELINE_STAGE_START ))s"
  PIPELINE_OPEN_STAGE=""
}

# For an EXIT trap: a stage still open when the script stops has failed.
stage_fail_open() {
  stage_end 0
}

# Read `docker build --progress=plain` on stdin, copy it to stdout, and push
# the step of each `[target N/M]` line. The Dockerfile has the targets `build`
# and `app`, and BuildKit runs them side by side. Each push carries every
# target seen so far, because a push replaces every series of its metric name.
# A push happens only when a step changes, so a long step costs one push.
report_build_steps() {
  local line target n m body
  local -A cur=() tot=()
  while IFS= read -r line; do
    printf '%s\n' "$line"
    [[ $line =~ \[([a-z0-9_-]+)\ ([0-9]+)/([0-9]+)\] ]] || continue
    target=${BASH_REMATCH[1]}; n=${BASH_REMATCH[2]}; m=${BASH_REMATCH[3]}
    (( n > ${cur[$target]:-0} )) || continue
    cur[$target]=$n; tot[$target]=$m
    body='# TYPE freememo_build_step_current gauge'$'\n'
    for target in "${!cur[@]}"; do
      body+="freememo_build_step_current{$(_pipeline_labels),target=\"$target\"} ${cur[$target]}"$'\n'
    done
    body+='# TYPE freememo_build_step_total gauge'$'\n'
    for target in "${!tot[@]}"; do
      body+="freememo_build_step_total{$(_pipeline_labels),target=\"$target\"} ${tot[$target]}"$'\n'
    done
    printf '%s' "$body" | _pipeline_push freememo-pipeline/stage/build
  done
}
