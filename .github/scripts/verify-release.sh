#!/usr/bin/env bash
# Targets: bash 5 on GitHub's Ubuntu runners, with gh (authenticated by GH_TOKEN), jq and curl. Takes a
# release tag and the id of the CI run that built it, and exits 0 once the tag is a v-semver tag, the run is
# build.yml's push run on that tag's commit, and the release's POM is on Maven Central. Exits 1 with an ::error::
# line naming the check or the read that failed, and 2 on a usage error.
set -euo pipefail
shopt -s inherit_errexit
unset CDPATH

readonly WORKFLOW=.github/workflows/build.yml
readonly TAG_PATTERN='^v[0-9]+\.[0-9]+\.[0-9]+(-[0-9A-Za-z.-]+)?$'

fail() {
  printf '::error::%s\n' "$1"
  exit 1
}

main() {
  if (($# != 2)); then
    printf 'usage: %s <tag> <ci-run-id>\n' "$0" >&2
    exit 2
  fi
  local tag=$1 run_id=$2
  [[ "${tag}" =~ ${TAG_PATTERN} ]] || fail "${tag} is not a release tag."
  [[ "${run_id}" =~ ^[0-9]+$ ]] || fail "${run_id} is not a run id."
  [[ -n "${GITHUB_REPOSITORY:-}" ]] || fail "GITHUB_REPOSITORY is unset."
  local repo=${GITHUB_REPOSITORY} object type commit run
  # fail runs outside every substitution, so its ::error:: line reaches the log rather than a variable.
  object=$(gh api "repos/${repo}/git/ref/tags/${tag}" --jq '.object.type + " " + .object.sha') ||
    fail "Reading the tag ref ${tag} failed."
  read -r type commit <<<"${object}"
  # An annotated tag names a tag object; peel to what it tags.
  while [[ "${type}" == tag ]]; do
    object=$(gh api "repos/${repo}/git/tags/${commit}" --jq '.object.type + " " + .object.sha') ||
      fail "Reading the tag object ${commit} of ${tag} failed."
    read -r type commit <<<"${object}"
  done
  [[ "${type}" == commit ]] || fail "${tag} names a ${type}, not a commit."
  run=$(gh api "repos/${repo}/actions/runs/${run_id}") || fail "Reading run ${run_id} failed."
  local event path branch sha conclusion
  event=$(jq -r .event <<<"${run}")
  path=$(jq -r .path <<<"${run}")
  branch=$(jq -r .head_branch <<<"${run}")
  sha=$(jq -r .head_sha <<<"${run}")
  conclusion=$(jq -r '.conclusion // ""' <<<"${run}")
  if [[ "${event}" != push || "${path}" != "${WORKFLOW}" || "${branch}" != "${tag}" || "${sha}" != "${commit}" ]]; then
    fail "Run ${run_id} is not ${WORKFLOW}'s push run on ${tag} (${commit})."
  fi
  # Called from that run itself, the run has not concluded; its release job, which this one needs, has succeeded.
  if [[ "${run_id}" != "${GITHUB_RUN_ID:-}" && "${conclusion}" != success ]]; then
    fail "Run ${run_id} did not succeed."
  fi
  local version=${tag#v} pom attempt
  pom="https://repo1.maven.org/maven2/africa/shuwari/boilerplate_3/${version}/boilerplate_3-${version}.pom"
  for ((attempt = 0; attempt < 20; attempt++)); do
    if curl -sfI "${pom}" >/dev/null; then
      return 0
    fi
    sleep 30
  done
  fail "${version} is not on Maven Central after ten minutes."
}

if ! (return 0 2>/dev/null); then
  main "$@"
  exit
fi
