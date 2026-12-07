#!/usr/bin/env bash
# Targets: bash 5 on GitHub's Ubuntu runners. Takes one "<what was checked>=<step outcome>" argument
# per check, names each whose outcome is not success in the log, as an error annotation and in the
# job summary, and exits 1 when any is named.
set -euo pipefail
shopt -s inherit_errexit
unset CDPATH

main() {
  if (($# == 0)); then
    printf 'usage: %s "<check>=<outcome>"...\n' "$0" >&2
    exit 2
  fi
  local arg what outcome
  local -a failed=()
  for arg in "$@"; do
    if [[ "${arg}" != *=* ]]; then
      printf '%s: not <check>=<outcome>: %s\n' "$0" "${arg}" >&2
      exit 2
    fi
    what=${arg%=*}
    outcome=${arg##*=}
    case "${outcome}" in
    success) ;;
    # A skipped or cancelled check did not pass either.
    *) failed+=("${what} (${outcome})") ;;
    esac
  done
  if ((${#failed[@]} == 0)); then
    printf 'All %d checks passed.\n' "$#"
    return 0
  fi
  local summary=${GITHUB_STEP_SUMMARY:-/dev/null}
  printf '### %d of %d checks failed\n\n' "${#failed[@]}" "$#" >>"${summary}"
  for what in "${failed[@]}"; do
    printf '::error::Check failed: %s\n' "${what}"
    printf -- '- %s\n' "${what}" >>"${summary}"
  done
  return 1
}

if ! (return 0 2>/dev/null); then
  main "$@"
  exit
fi
