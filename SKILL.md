---
name: clankers-usage
description: Read and interpret AI subscription quota usage for Claude, Codex, Antigravity (agy), OpenCode, Command Code, and Tarka from the Clankers API. Use when asked how much quota is used or left, which account or provider to use next, when a limit resets, or whether usage is on pace.
---

# Clankers usage

Run `curl -fsS http://localhost:8080/api/usage`. It prints one row per quota pool with the direction already resolved, and the first line says how often the server re-reads providers.

## Columns

- `used%`: share of the pool consumed. 100 means exhausted.
- `left%`: share still available. 100 means untouched. `used% + left% = 100`. `?` means the provider reports no usage, never zero.
- `time%`: share of the current window that has elapsed.
- `pace`: `used% - time%` in points. Positive means spending faster than an even spend that lands on the reset; negative means headroom.
- `status`: `exhausted` (nothing left until `resets`), `ahead` (pace above +5, runs out before reset at this rate), `under` (pace below -5), `on-track`, `not-running` (no window running; the next use starts a full new window), `unknown-usage`.
- `rate`: latest spending speed relative to the speed that uses the whole pool over one full window. `1.0x` is even, `2.0x` twice as fast.
- `resets`: time until the window resets. `lapsed` means the reset passed and no new window has started.
- `kick`: `auto` means Clankers starts the next window with a one-line prompt as soon as the reset passes. `off` means it does not.
- A line starting with `!` means that account's usage could not be read for that long. Treat its figures as stale.
- Tarka prints its own lines instead of table rows: tokens, their cost at Tarka's and DeepSeek's rates, and the seat's active and waiting requests. It has no quota to run out of.

## Reading the numbers

- A pool at 100 `used%` blocks its models until `resets`, even when other pools on the account have room.
- Limits nest. Usage in a 5hr pool also counts towards the same group's 1wk and 1mo pools, so the headroom for a model is the lowest `left%` among the pools that cover it.
- Projected use at reset, at the average rate so far, is `used% / time% * 100`.
- `curl -fsS -X POST http://localhost:8080/api/sync/all >/dev/null` re-reads every provider now. It does not spend quota.

## Providers

| Provider | Pools | Notes |
|---|---|---|
| Claude | `default` 5hr, `claude-weekly` all models, `claude-weekly-<model>` such as Fable, `api-credits` 1mo | Accounts without a 5hr limit (Max 20x) have no `default` and auto-kick `claude-weekly`. Whole-percent precision. `api-credits` is the prepaid Claude API credit of the plan: separate from the plan limits, spent only through an API key, and usually up to 4 hours behind. |
| Codex | `default` is the main limit, `<limitId>-primary` and `-secondary` for others | The window length depends on the plan, 1mo on a free plan. |
| Antigravity | `gemini` and `claude` (Claude and GPT models) 5hr, `gemini-weekly` and `claude-weekly` 1wk | Each group's 5hr and 1wk pools share usage. A group's 5hr pool can be missing, for example while its 1wk pool is exhausted. |
| OpenCode | `free`, `go` 5hr, `go-weekly`, `go-monthly` | `free` never reports usage. `go-weekly` resets on Monday at 00:00 UTC and `go-monthly` on the billing date. Whole-percent precision. |
| Command Code | `default` 5hr, `weekly` 1wk, `monthly` credits | `weekly` and `monthly` are budget pools and never auto-kick. `monthly` follows the billing period. |
| Tarka | `this cycle`, `since <date>` | A flat-rate seat with a limit on requests in flight. Never kicked. |

Prefer this table to `/api/overview`. If you must read the raw JSON, `remainingFraction` is the share left (0 to 1) while `usedHistory` is the percentage used, and omitted fields take their defaults. Do not call the kick, logout, delete, or auth endpoints unless asked.
