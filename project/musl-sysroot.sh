#!/usr/bin/env bash
set -euo pipefail

mkdir -p "$1"
docker run --rm alpine:3.24 sh -c '
  apk add --no-cache gcc musl-dev gc-dev gc-static libidn2-dev libidn2-static libunistring-dev \
    libunistring-static openssl-dev openssl-libs-static zlib-dev zlib-static >&2
  tar -c -C / usr/include usr/lib' | tar -x -C "$1"
