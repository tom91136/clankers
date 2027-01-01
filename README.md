# Clankers

A quota usage dashboard for Claude Code, Codex, Antigravity (`agy`), OpenCode, Command Code, and Tarka subscriptions.

Providers start a quota window at the first prompt, so an account left idle after a reset loses that time. Clankers
starts the next window by sending a one-line prompt to a cheap model as soon as the last one resets.

## Features

- Usage against elapsed time for every quota window, with the trend and rate across each one
- Multiple accounts per provider, each with an isolated CLI profile
- Sign-in from the dashboard
- Automatic kicks for expired windows
- A plain-text usage table for coding agents, and an OpenAPI description of the rest of the API
- Ships as a static Scala Native binary, and also runs on the JVM

## Quick start

Follow the notes of the latest release, whose `Dockerfile` downloads that release. To run from source instead, clone the
project and then in project root:

```bash
export MUSL_SYSROOT=$PWD/target/musl-sysroot
project/musl-sysroot.sh "$MUSL_SYSROOT"
sbt dist
docker compose up --build
```

Open the dashboard at `http://localhost:8080` and sign in to each account. The API reference is at `/docs`. Set
`HOST`, `PORT`, or `CLANKERS_DATA_DIR` to override the defaults.

## Signing in

All accounts start signed out:

| Provider | Steps |
|---|---|
| Claude | Open the page, then paste the code it shows |
| Codex | Open the page and enter the code from the dashboard, or add an API key |
| Antigravity | Open the page, then paste the code it shows within 60 seconds |
| OpenCode | Open the page and enter the code for the Console, or add a Go API key |
| Command Code | Add an API key |
| Tarka | Paste a console request copied as cURL, as described below |

Outside the container, Antigravity sign-in needs `script` from util-linux.

To reuse existing logins instead, copy them into the data directory and restart:

| Source | Destination under `data/profiles/` |
|---|---|
| `~/.claude/.credentials.json` | `claude-primary/.claude/.credentials.json` |
| `~/.codex/auth.json` | `codex-primary/.codex/auth.json` |
| `~/.gemini/antigravity-cli/antigravity-oauth-token` | `agy-primary/.gemini/antigravity-cli/antigravity-oauth-token` |
| `~/.commandcode/auth.json` | `commandcode-primary/.commandcode/auth.json` |

`agy` only writes that token file without a keyring, so log in with
`DBUS_SESSION_BUS_ADDRESS=unix:path=/nonexistent agy`. OpenCode keeps credentials in a database, so import them into
the account's profile:

```bash
opencode auth export | docker compose exec -T -e HOME=/app/data/profiles/<id> clankers opencode auth import --standalone
```

## Claude API credits

Max and Ultra plans include a monthly Claude API credit, which expires at each renewal. Anthropic has no endpoint for the
remaining balance, so Clankers subtracts the organisation's reported cost from the monthly amount. The report is usually up
to 4 hours behind and covers every API key in the organisation.

It needs an [admin key](https://platform.claude.com/keys/admin-keys), which only an organisation can create and which cannot
be made read-only. Write it to `data/profiles/<id>/api-credits.json`, with any renewal date from the Console's billing page:

```json
{ "adminKey": "sk-ant-admin01-...", "monthlyUSD": 200, "renewsOn": "2026-12-20" }
```

## Tarka

A Tarka Unlimited seat has no quota window, so its cards show the tokens used, what they would have cost at Tarka's
pay-as-you-go rate and at DeepSeek's list price, a chart of output tokens per second, and the model's uptime from
[Tarka's status page](https://status.tarkahq.com/status/platform). Tarka's command-line tool and API keys report
neither the slots nor cache hits, so Clankers reads the web console's billing endpoint with your session cookie.

Sign in to `tarkahq.com/console` in a private window. In the developer tools, open the Network tab, right-click the
`workspace?days=30` request, and copy it as cURL. Paste that into the dashboard, then close the window without signing
out. Clankers keeps only the cookie and the workspace ID. The cookie gives the same access to the console as your own
login, including billing.

The endpoint reports totals, so Clankers builds the history from the increases between polls and stores it in
`data/profiles/<id>/tarka-usage.json`. Whether it accepts more than 30 days is not yet known.

## Automatic kicks

| Provider | Pools kicked |
|---|---|
| Claude | 5-hour, or weekly all-models on accounts without a 5-hour limit |
| Codex | The main limit's primary window |
| Antigravity | 5-hour pools |
| OpenCode | Go 5-hour and free |
| Command Code | 5-hour window |

Clankers skips a kick while the window is running, unless you force it.

## Agent skill

[SKILL.md](SKILL.md) teaches coding agents to read the usage table at `/api/usage`. Install it with your server's URL:

```bash
url=http://localhost:8080
# Claude Code and OpenCode read ~/.claude/skills, Codex and Antigravity read ~/.agents/skills
for dir in ~/.claude/skills ~/.agents/skills; do
  mkdir -p "$dir/clankers-usage"
  sed "s|http://localhost:8080|$url|g" SKILL.md > "$dir/clankers-usage/SKILL.md"
done
```

## How to build

Prerequisites:

- JDK 25 and sbt
- Node for the Scala.js tests
- clang, libidn2, and OpenSSL for Scala Native
- lld and Docker for the static binary
- The provider CLIs on the `PATH` to run the server outside the container

Clone the project and then in project root:

```bash
# run all tests
sbt testFull
# run the server, restarting it on each change
sbt ~reStart
# stop it
sbt reStop
# format
sbt 'scalafmtAll; scalafmtSbt'
# link the native binary
sbt backendNative/nativeLink
```

With `MUSL_SYSROOT` set, the native link is static and in release mode, against the Alpine sysroot that
`project/musl-sysroot.sh` writes.

The `bonsai` checks only load where `sbt-bonsai` is published to `~/.ivy2/local`, so CI skips them:

```bash
sbt 'Test/compile; bonsaiAnalyse; scalafixAll --check'
```

## Licence

    Copyright 2026 Wei-Chen Lin

    Licensed under the Apache License, Version 2.0 (the "License");
    you may not use this file except in compliance with the License.
    You may obtain a copy of the License at

       http://www.apache.org/licenses/LICENSE-2.0

    Unless required by applicable law or agreed to in writing, software
    distributed under the License is distributed on an "AS IS" BASIS,
    WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
    See the License for the specific language governing permissions and
    limitations under the License.
