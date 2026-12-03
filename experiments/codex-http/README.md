# Codex HTTP cache experiment

This optional adapter sends Ende's real, growing conversations through Codex's
HTTP transport instead of a new curl HTTP client for each response. By default it
keeps Ende's authentication, request construction, SSE parsing, tools, and history.
No WebSockets or Codex agent/tool loop are involved. Authentication refresh and
model discovery still use their existing transports.

The worker builds against **unmodified production Rust sources from Codex
`rust-v0.166.0`, commit `6ff1e1ca3b30fc8b914720681fcf5fe62e95f856`** in the supplied
local repository. It uses `codex-http-client::ReqwestTransport`,
`HttpClientBuilder`, and Codex's infrastructure cookie store. A short-lived Python
adapter preserves Ende's process/stdin/stdout/cancellation interface; the actual
HTTP client and its connection pool remain alive in the Rust worker.

## What the source comparison found

The existing report establishes 58 completed Codex responses with no numeric
zero, including 14 responses in a confirmed HTTP run. That is an observation,
not evidence that Codex guarantees a nonzero cache read. Every sampled Codex
session already started with substantial cached input, so a widely warmed
Codex prefix is another confound. Partial regressions occurred over both HTTP
and WebSockets.

The pinned SSE decoder copies provider `cached_tokens` directly into
`TokenUsage.cached_input_tokens`, and `core/src/state/session.rs` clones that
usage into `token_usage_record.usage`. There is no positive minimum in this path
and the supplied `codex-cache.sh` preserves numeric zero. The protocol's
`BASELINE_TOKENS = 12000` constant adjusts the context-window percentage display;
it is not a cache floor.

Three concrete differences can now be tested:

1. **Persistent HTTP clients/connections.** Ende creates a curl process for each
   inference. Codex retains its HTTP client and pool. Earlier connection reuse
   experiments did still miss, so persistence alone is not an established fix.
2. **Infrastructure cookies, overlooked in the earlier report.** The pinned
   `login/src/auth/default_client.rs` enables
   `with_chatgpt_cloudflare_cookie_store()`. The implementation in
   `http-client/src/chatgpt_cloudflare_cookies.rs` accepts selected infrastructure
   cookies, including `__oailb` and `__cflb`, and preserves their scope/expiry.
   It explicitly excludes account/session/auth cookies. Ende's normal curl
   command has no cookie jar. This is source evidence of different behavior;
   the earlier captures retained Set-Cookie hashes without cookie names, so
   they cannot show that a particular routing cookie caused a particular miss.
3. **Per-turn routing token.** `core/src/client.rs` owns a fresh `OnceLock` per
   turn. `codex-api/src/sse/responses.rs` captures the first successful
   `x-codex-turn-state` header; subsequent requests in that turn send it unchanged.
   Ende currently discards it. This adapter separates jobs and title/work phases
   and also resets routing state when account/session/access-token identity changes.
   Refreshing an access token is deliberately conservative: it resets affinity
   even if the logical account is unchanged.

The combined condition tests these mechanisms. It does **not** duplicate
Codex's instructions, tool schemas, beta features, attestation, or all request
metadata, and cannot by itself identify provider-internal cache placement.
Public [prompt-caching documentation](https://developers.openai.com/api/docs/guides/prompt-caching)
describes prefix and routing sensitivity, but its public API rules should not
be assumed to describe the subscription backend identically.

## Live pilot result (2026-11-05)

The real Ende chat loop completed a read-only pilot through this worker:
9 responses (one title response and eight work responses), with work cache reads
`3328, 0, 3328, 4736, 6144, 7552, 8960, 10496`. The title response also had zero,
but it is a separate routing turn. The model was `gpt-6.1-sol`; the request used
`reasoning: {"summary":"auto"}` without an explicit effort override. Optional
Codex identity headers and zstd were off, preserving Ende's identity/body bytes.

At the **3328 → 0** transition (worker request 3):

- The full preceding input and raw completed output were replayed, by structural hash.
- All non-input fields and all headers other than the intentionally added
  first-turn token matched. The cookie fingerprint stayed the same.
- The first work response's turn-state fingerprint matched the outgoing token.
- The worker's Codex cookie store held `__oailb`, `__cflb`, and `__cf_bm` for
  this request, not just for a later successful request.
- Raw provider usage reported zero cache for the 1,955 tool-definition tokens
  and initial 1,325-token message too.

Evidence: `/tmp/ende-codex-http-7CxB5J/metrics.jsonl`; failed response
`resp_0b36cb32db67468c016aecde61f35c87d28275f8df64cf037c`.
All seven work continuations passed both history checks; no routing-token replay
mismatches or transport errors occurred. The pilot completed successfully.

**Using Codex's HTTP transport plus these two routing mechanisms is not sufficient
to prevent complete misses for Ende's request body.** This is not a matched rate
comparison and does not measure whether either mechanism reduces misses.
The reason the original Codex samples always retained cache remains unproven;
their larger/warmed prompts, different settings, and other request metadata
still differ. The adapter remains useful for normal-workload experiments and the
independent conditions below.

## Tools after the first prompt

The title-only-tool hypothesis does not match the current implementation:
`ende-agent--send` supplies the full registry via `ende-tool-definitions` in both
title and work phases. `ende-agent--title-control` and local execution rules
restrict which tool may execute; they do not reduce the API's definition list to
`generate_title`. The baseline pilot's title/work `tools` fingerprints match.

Moving a `tools` JSON member later in the request does not determine its position
in the model's context. The documented
[`additional_tools` input item](https://developers.openai.com/api/docs/guides/tools-tool-search#add-tools-at-a-specific-point-in-the-input)
does provide that control. The adapter has an independent, opt-in placement:

```elisp
(ende-codex-http-experiment-mode -1)
(setq ende-codex-http-experiment-tool-placement 'after-prompt)
(ende-codex-http-experiment-mode 1)
```

This moves the **same namespaced definitions** out of top-level `tools`, producing:

`developer prompt → additional_tools → user task → subsequent history`

The tools item uses `role: "developer"`; it remains at the same position in every
request. No schemas, namespace names, tool handlers, or execution permissions are
changed. It requires an initial developer message. Restore the original placement
by setting `ende-codex-http-experiment-tool-placement` to `request` between turns
and restarting the mode. `settings.json` beside each run's metrics records the
placement and other experiment controls.

The native backend accepted this layout in a second completed read-only pilot:
one initial title response with zero cache, then eight work responses with reads
`3200, 3200, 3200, 4608, 5888, 7424, 8704, 10240`. All seven work continuations
passed input/output replay checks, with no continuation zeros, regressions,
turn-state mismatches, or transport errors. The 1,325-token initial developer
message and the additional-tools item appear separately in provider attribution.
The latter renders as 1,781 tokens here, versus 1,955 top-level tool tokens in
the baseline; exact model-side rendering is not claimed identical.

Frozen pilot evidence: `/tmp/ende-codex-http-js4bsE/pilot-metrics.jsonl` and its
`pilot-summary.json` and `settings.json`. The active worker continues appending
ordinary requests to `metrics.jsonl` in the same directory.
Model, omitted effort override, HTTP transport, cookies, and turn-state handling
match the previous pilot; this is a fresh chat with its own session/cache key.
One clean seven-continuation sample does not prove that placement fixes misses.
The preceding setup attempt failed before sending a request due to an adapter
object-type error; it was corrected and the eight adapter tests pass.

## Build

From the Ende repository:

```sh
python3 experiments/codex-http/build.py /home/peter/Documents/Programming/codex
```

Requires Cargo/Rust supporting edition 2024, and Python 3.11+ or Python 3.10 with
`tomli`. The builder reads the local Codex tag without modifying that repository.
It copies only the HTTP crate and its Rustls helper into ignored `.build/`,
omits their manifest dev-dependencies, and generates a small standalone workspace.
Its first dependency resolution starts from the release lockfile; the resulting
`.build/Cargo.lock` records the actual bridge dependency versions. No unrelated
Codex workspace patches are applied. Subsequent builds use that lockfile.
The build defaults to offline; use `--online` only if dependencies are missing.
`.build/source.json` records the source commit and original file hashes.

## Enable for ordinary Ende chats

Evaluate in Emacs, between user turns:

```elisp
(load "/home/peter/Documents/Programming/LLM-Projects/ende-mode/experiments/codex-http/ende-codex-http-experiment.el")
(setq ende-codex-http-experiment-condition 'codex)
(ende-codex-http-experiment-mode 1)
```

Then use your normal native Codex profile and ask a task that makes repeated tool
calls. Every native Codex inference request in this Emacs session goes through
the worker while the mode is enabled. Other provider requests are unaffected.
This does not edit your Emacs configuration. Disable between turns with:

```elisp
(ende-codex-http-experiment-mode -1)
```

Disabling kills any experiment inference still in progress. Metrics are retained.

## Conditions

Restart the mode between conditions, and use fresh chats with the same model,
effort, tools, and workload. Repeat runs: one clean run does not establish a fix.

| `ende-codex-http-experiment-condition` | Persistent Codex HTTP client | Infrastructure cookies | Per-turn token |
| --- | --- | --- | --- |
| `transport` | Yes | No | No |
| `cookies` | Yes | Yes | No |
| `turn-state` | Yes | No | Yes |
| `codex` (default) | Yes | Yes | Yes |

```elisp
(ende-codex-http-experiment-mode -1)
(setq ende-codex-http-experiment-condition 'cookies)
(ende-codex-http-experiment-mode 1)
```

Keep these independent controls at their default `nil` initially:

- `ende-codex-http-experiment-compress`: enable Codex's zstd JSON encoder.
  Codex itself enables compression conditionally, including by provider identity.
- `ende-codex-http-experiment-codex-headers`: add `originator: codex_cli_rs`,
  a Codex-style user agent identifying this experiment, `thread-id`, and
  `x-client-request-id`. This is a separate identity experiment; it is not an exact
  reproduction of the CLI's complete user agent or metadata.

The default uncompressed condition sends Ende's original request body bytes
unchanged. Both conditions use Ende's existing proxy choice, connect/request
timeouts, response-size limit, idle watcher, header files, and SSE parser.
There are no application-level retries or attempts to hide a successful zero.
The helper synthesizes the curl-compatible status line in the header file; that
line does not measure the negotiated HTTP version.

## Read the evidence

`ende-codex-http-experiment-log-directory` contains private `metrics.jsonl` and
`source.json` files. Run:

```sh
python3 experiments/codex-http/summarize.py /tmp/ende-codex-http-XXXXXX
```

Each response records raw provider usage, including explicit zero; request and
history-item hashes; prior-input and prior-output replay checks; response IDs;
header fingerprints; first-turn token fingerprints; and cookie **names** sent
and received. Prompt text, tool content, credentials, encrypted reasoning, raw
cookie values, and raw turn tokens are not written to metrics. Ordinary Ende
debugging, if enabled separately, still follows its own settings.

The worker's records describe the application/HTTP boundary, not a packet capture
or the backend's rendered prompt. Its cookie fingerprint is sampled from Codex's
store immediately before sending; concurrent requests can update that shared
infrastructure store. A failed continuity check must be examined before attributing
a cache miss to routing. Compare complete zeros separately from partial regressions.

## Verification

```sh
python3 -m unittest discover -s experiments/codex-http -p test_bridge.py -v
cargo test --offline --manifest-path experiments/codex-http/.build/Cargo.toml -p ende-codex-http
make test TEST_SELECTOR='"ende-codex-http-experiment-"'
```

The Python checks use a local mock backend and the actual compiled worker. They
verify connection reuse, first-token retention, reset across turns/auth owners,
history continuity, zero usage, split Unicode SSE, HTTP errors, zstd, optional
headers, and cancellation. Rust tests exercise the real Codex cookie allowlist,
scope, expiry, and the usage observer. Eight ERT adapter tests cover routing,
lifecycle identity, opt-in tool placement, and preservation of history order.
These checks validate the experiment, not a live cache fix.
