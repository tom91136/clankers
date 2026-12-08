#!/usr/bin/env bash
set -euo pipefail

npm install -g @anthropic-ai/claude-code @openai/codex command-code

curl -fsSL https://antigravity.google/cli/install.sh | bash -s -- --dir /usr/local/bin

# the npm package and the default installer stay on OpenCode 1
OPENCODE_VERSION=2.4.3
OPENCODE_ARCH="$(dpkg --print-architecture)"
[ "$OPENCODE_ARCH" = "amd64" ] && OPENCODE_ARCH=x64
curl -fsSL "https://github.com/anomalyco/opencode/releases/download/v$OPENCODE_VERSION/opencode-linux-$OPENCODE_ARCH.tar.gz" |
  tar -xz -C /usr/local/bin opencode

for cli in claude codex agy opencode command-code; do
  echo "$cli: $("$cli" --version)"
done
