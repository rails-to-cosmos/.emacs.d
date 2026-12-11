#!/usr/bin/env bash
# Build and run the Emacs-configuration integration tests across several Emacs
# versions using podman. Each version gets its own image and a persistent
# package-cache volume so repeat runs are fast.
#
# Usage:
#   test/integration/run.sh [VERSION ...]
#
# Defaults to 29.4 30.2 31.1 latest. Honours:
#   EMACS_CONFIG_STRICT=1   fail on unexpected byte-compile warnings
#   EMACS_CONFIG_FRESH=1    do not restore or save the package cache
#   EMACS_STARTUP_BUDGET=20  maximum interactive startup seconds
#   ENGINE=docker           use docker instead of podman
set -euo pipefail

REPO_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
ENGINE="${ENGINE:-podman}"
STRICT="${EMACS_CONFIG_STRICT:-0}"
FRESH="${EMACS_CONFIG_FRESH:-0}"

VERSIONS=("$@")
if [ "${#VERSIONS[@]}" -eq 0 ]; then
  VERSIONS=(29.4 30.2 31.1 latest)
fi

echo "Engine:   $ENGINE"
echo "Versions: ${VERSIONS[*]}"
echo "Strict:   $STRICT"
echo "Fresh:    $FRESH"
echo

RESULT=()
fail=0

for v in "${VERSIONS[@]}"; do
  img="emacs-config-test:${v}"
  vol="emacs-config-elpa-${v//./_}"

  echo "############################################################"
  echo "# Emacs ${v}"
  echo "############################################################"

  "$ENGINE" build \
    --build-arg "EMACS_VERSION=${v}" \
    -t "$img" \
    -f "$REPO_ROOT/test/integration/Containerfile" \
    "$REPO_ROOT"

  run_args=(--rm
            -e "EMACS_CONFIG_STRICT=${STRICT}"
            -e "EMACS_STARTUP_BUDGET=${EMACS_STARTUP_BUDGET:-20}"
            -v "$REPO_ROOT:/src:ro")
  if [ "$FRESH" != "1" ]; then
    "$ENGINE" volume inspect "$vol" >/dev/null 2>&1 || "$ENGINE" volume create "$vol" >/dev/null
    run_args+=(-v "${vol}:/elpa-cache")
  fi

  if "$ENGINE" run "${run_args[@]}" "$img"; then
    result=PASS
  else
    result=FAIL
    fail=1
  fi
  # Repeated versions share the latest result in the summary.
  for i in "${!VERSIONS[@]}"; do
    if [[ ${VERSIONS[i]} == "$v" ]]; then
      RESULT[i]=$result
    fi
  done
  echo
done

echo "############################################################"
echo "# Summary"
echo "############################################################"
for i in "${!VERSIONS[@]}"; do
  printf "  Emacs %-6s %s\n" "${VERSIONS[i]}" "${RESULT[i]}"
done

exit "$fail"
