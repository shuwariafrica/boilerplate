#!/usr/bin/env bash
# Targets: bash 5 on GitHub's Ubuntu runners, with gh (authenticated by GH_TOKEN). Takes a release tag and
# writes newest=true to GITHUB_OUTPUT when it is the highest stable vX.Y.Z tag in the repository, and
# newest=false with a notice otherwise: a pre-release, a patch on an older line, or a release redeployed
# after a later one.
set -euo pipefail
shopt -s inherit_errexit
unset CDPATH

main() {
  if (($# != 1)); then
    printf 'usage: %s <tag>\n' "$0" >&2
    exit 2
  fi
  local tag=$1
  local repo=${GITHUB_REPOSITORY:?GITHUB_REPOSITORY is unset} output=${GITHUB_OUTPUT:?GITHUB_OUTPUT is unset}
  local refs highest
  refs=$(gh api --paginate "repos/${repo}/git/matching-refs/tags/v" --jq '.[].ref')
  highest=$(sed -n 's|^refs/tags/\(v[0-9]\{1,\}\.[0-9]\{1,\}\.[0-9]\{1,\}\)$|\1|p' <<<"${refs}" | sort -V | tail -n 1)
  if [[ "${tag}" == "${highest}" ]]; then
    printf 'newest=true\n' >>"${output}"
  else
    printf '::notice::%s is not the newest release (%s): the site and the README stay as they are.\n' \
      "${tag}" "${highest}"
    printf 'newest=false\n' >>"${output}"
  fi
}

if ! (return 0 2>/dev/null); then
  main "$@"
  exit
fi
