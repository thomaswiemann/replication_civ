#!/usr/bin/env bash
# Local build of the replication_civ image (same Dockerfile as GitHub Actions).
# Optional .sif conversion when SIF=1.
#
# Usage: ./container/build.sh [extra docker-build args]
set -euo pipefail

TAG="${TAG:-ghcr.io/thomaswiemann/replication_civ:latest}"
HERE="$(cd "$(dirname "$0")" && pwd)"

CTX="$(mktemp -d)"
trap 'rm -rf "$CTX"' EXIT

cp "$HERE/Dockerfile" "$CTX/Dockerfile"
if [ -f "$HERE/.dockerignore" ]; then
  cp "$HERE/.dockerignore" "$CTX/.dockerignore"
fi

docker build \
  -t "$TAG" \
  "$@" "$CTX"

if [ "${SIF:-}" = "1" ]; then
  docker save "$TAG" -o "$CTX/img.tar"
  mkdir -p "$HERE/sif"
  docker run --rm -v "$CTX":/ctx -v "$HERE/sif":/out \
    -e APPTAINER_TMPDIR=/ctx \
    kaczmarj/apptainer:latest build --force /out/replication_civ.sif docker-archive:/ctx/img.tar
  ls -lh "$HERE/sif/replication_civ.sif"
fi
