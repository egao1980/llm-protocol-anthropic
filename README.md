# llm-protocol-anthropic

Anthropic **Messages** HTTP backend for [`llm-protocol`](https://github.com/egao1980/llm-protocol). Same class for `api.anthropic.com`, [vLLM](https://docs.vllm.ai/) `POST /v1/messages`, and [llama.cpp server](https://github.com/ggml-org/llama.cpp) `/v1/messages`. Not the protocol. Not CFFI `llm-backend-llama-cpp`.

Transport is `http-protocol` — bind [`http-backend-async`](https://github.com/egao1980/http-backend-async) × [`event-backend-libuv`](https://github.com/egao1980/event-backend-libuv).

```lisp
(asdf:load-system "llm-protocol-anthropic")
(asdf:load-system "event-backend-libuv")
(asdf:load-system "http-backend-async")

(setf http-backend-async:*event-backend-maker*
      #'event-backend-libuv:make-libuv-backend)
(setf http-protocol:*http-backend*
      (http-backend-async:make-async-backend))

(let ((b (stack-llm-anthropic:make-anthropic-backend)))
  (stack-llm:llm-response-text
   (stack-llm:generate b "ping" :settings '(:temperature 0 :max-tokens 32)))
  (stack-llm:stream-generate b "ping" :on-part #'print))
```

vLLM / llama-server (same class, **`:dialect :compat`**):

```lisp
(stack-llm-anthropic:make-vllm-anthropic-backend)          ; http://127.0.0.1:8000/v1
(stack-llm-anthropic:make-llama-server-anthropic-backend)  ; http://127.0.0.1:8080/v1
```

Compat **flattens** Anthropic-native tools (`web_search_20260209`, …) to `{name, input_schema}` — vLLM / llama-server do not speak official tool types. Server-side `server_tool_use` is rewritten to `tool_use` on the way out. `:native-tools` is **official only**. vLLM tools need `--enable-auto-tool-choice`. Official default: `https://api.anthropic.com/v1`, model `+default-anthropic-model+` = **`claude-opus-5-5`** (0.6.1, #15: the earlier `claude-sonnet-4-20250514` was retired on 2026-06-15 and answers 404). The default is an alias without a date, kept on a model the [Models API](https://platform.claude.com/docs/en/api/models/list) (`GET /v1/models`) serves; the live test (`LLM_ANTHROPIC_LIVE=1`) checks it. `:default-model` or `ANTHROPIC_MODEL` picks another (`claude-sonnet-5-5` is cheaper and faster). Env: `ANTHROPIC_API_KEY` / `ANTHROPIC_AUTH_TOKEN` / `ANTHROPIC_BASE_URL` / `ANTHROPIC_MODEL` / `ANTHROPIC_VERSION` / `ANTHROPIC_BETA`. Headers: `x-api-key` **and** `Authorization: Bearer` (vLLM wants bearer) + `anthropic-version: 2023-06-01`. `max_tokens` is required — default **4096**.

**Timeouts** (seconds; `nil`, `0` or env `none` = no limit). Left out, each reads its env var, then the default:

| Initarg | Env | Default | Bounds |
|---|---|---|---|
| `:request-timeout` | `ANTHROPIC_TIMEOUT` | 600 | a non-streaming request, in all (the server says nothing until the whole answer is ready) |
| `:stream-idle-timeout` | `ANTHROPIC_STREAM_IDLE_TIMEOUT` | 300 | silence on a streaming response. Streams have no total cap: one that keeps producing tokens runs to the end |
| `:connect-timeout` | `ANTHROPIC_CONNECT_TIMEOUT` | 30 | TCP + TLS setup |

They map onto `http-protocol` phases: `(:connect C :read IDLE)` for streams and `(:connect C :total T)` otherwise. The read (idle) phase needs `http-backend-async` 0.2.25 or later. A timeout signals `http-protocol:http-timeout-error` ("read timed out: no data for N s …"). It is not retried: model calls are POSTs, and `http-retry` only retries idempotent methods. A custom `:request-fn` owns its own timeouts. Readers: `anthropic-request-timeout`, `anthropic-stream-idle-timeout`, `anthropic-connect-timeout`.

**API key** (`:api-key`): `:env` reads `ANTHROPIC_API_KEY` then `ANTHROPIC_AUTH_TOKEN`. Left out, it reads them too, but only when the base URL is `https://api.anthropic.com` or a loopback host (`localhost`, `127.0.0.0/8`, `::1`; any scheme). For any other base URL, including one from `ANTHROPIC_BASE_URL` or plain `http` to the official host, no key is sent unless you pass one, or `:env` to send the environment key there on purpose (0.9.0, #24). `make-vllm-anthropic-backend` and `make-llama-server-anthropic-backend` default to `:api-key :none`. Requests follow no redirect, so a key never goes on to another host. `nil`, `:none` or `""` means no key: no `x-api-key` or `Authorization` header, and the environment is not read. A string or an `http-protocol:secret` is used as given. The backend keeps the key as a `secret`, and both header values are secrets, so backtraces, condition reports and `describe` print `#<SECRET [redacted]>`. `anthropic-api-key` returns the plain string. A custom `:request-fn` gets header values that may be secrets: call `http-protocol:reveal` on them.

Native tools (`make-web-search-tool`, `:bash`, …): official wire uses Anthropic `type`s; client tools (`bash` / `text_editor` / `computer` / `memory`) → you execute `tool_use`; server tools (`web_search` / `web_fetch` / `code_execution` / `tool_search`) → `server_tool_use` + `*_tool_result` in the same assistant message (`stop_reason` usually `end_turn`, finish `:stop`). Stream finish is `:tool-use` only when a **client** tool call is present.

System turns → top-level `system`. Tool turns → user `tool_result` blocks. Thinking + `signature` round-trip on `llm-thinking-part`. `tool_choice`: `:auto` / `:none` / `:required` → `any` / string → `{type:tool,name}`. `list-models` `GET /models`; **404 → default model**. `backend-supports-p`: `:tools` `:stream` `:vision` `:thinking` + `:native-tools` (official). No `:embeddings`. Default `respond` = items→turns→`generate`.

**Prompt cache.** On by default for the official API (`:prompt-cache :auto`; `t` / `nil` force it; per call settings `:extra (:prompt-cache nil)`). Each request marks 4 breakpoints — the last tool, the system prompt and the last two messages — so a long agent run re-reads tools, system and history from cache. Thinking blocks are never marked; the caller's blocks are copied, not mutated. `llm-usage` reports `cache-read-tokens` / `cache-write-tokens`.


**Refusals, preserved thinking (0.8.0).** Responses are `anthropic-response` (an `llm-response`). Stop reason `refusal` → finish `:refusal`, `pause_turn` → `:pause-turn` (#19); `anthropic-response-stop-details` is the `stop_details` plist (`:type` `:category` `:explanation`). `anthropic-response-input-transformations` lists `input_transformations` entries as plists (`:type` `:path` `:reason`), e.g. `thinking_dropped` when a replayed block failed the conversation check. To get them, pass `:betas ('"thinking-binding-controls-2026-08-01")` and put `block_binding` in the `:thinking` extra, e.g. `(:thinking {"type": "adaptive", "block_binding": {"prefix_mismatch_behavior": "drop_block"}})`. `redacted_thinking` comes back as a thinking part with signature `:redacted` and goes back as `redacted_thinking`; `part-state` / `part-from-state` store and restore either kind. `stream-generate` returns the same parts as `generate`: one thinking part per block, in block order, each with its own signature (0.8.1, #21).

**Review fixes (0.9.0).** A stream that ends before `message_stop` (or a `message_delta` with a stop reason) signals `llm-protocol:llm-incomplete-response` carrying the partial response (finish `:incomplete`); `use-partial-response` returns it, and its tool calls are not passed to `on-part` (#23). A streamed stop reason `max_tokens` (`:length`) or `refusal` is kept even when a tool call was under way; that cut call stays in the response but is not passed to `on-part` (#26). On the `:official` dialect a thinking part without a signature (another provider's reasoning, a store that lost it) is left out of the request: the API refuses unsigned thinking blocks (#25). Needs `llm-protocol` 0.13.0.
**API-side compaction** (beta `compact-2026-01-12`): `:server-compaction` on the backend or per call — `t` (API default trigger, 150K input tokens), an integer trigger (≥ 50000), or `(:trigger n :instructions "…" :pause-after-compaction t)`. The request gets a `compact_20260112` edit plus the beta header (`*request-betas*`; any `context_management` you pass in `:extra` gets its beta too). The `compaction` block comes back as an `anthropic-block-part` (`compaction-part-p` is true), is sent back verbatim, and `llm-usage-total-tokens` includes the compaction iteration. Streaming handles `compaction_delta`. Stop reason `compaction` → finish `:compaction`.

**Compaction on demand** (beta `compact-2026-09-04`, the API's recommended mode): `(llm-protocol:server-compact backend turns :instructions "…" :tools ts)` sends `"compaction": {"type": "summarize"}` and returns `(values turns compacted-p response)`: the system turns, then an assistant turn holding the signed `compaction` block. Send that history on; the block is passed back byte for byte, every request that carries it gets the beta header, and threshold `:server-compaction` is left off those requests (the API refuses both). No summary (`max_tokens`, `refusal`, …: see the response's finish reason) → the turns back and NIL. Refused before sending: a tool call with no result in the last assistant turn, blank or > 16384-char instructions. `backend-supports-p :compaction` is true for the `:official` dialect; with `llm-protocol/capability` it is the `:llm-compaction` capability. For an agent: `conversation-protocol:make-provider-compaction-memory` as settings extra `:compaction`. Anthropic parts (blocks, cited text, server tool calls) have `part-state` methods, so a journal replays them exactly.

**Context windows** (0.6.0). `(llm-protocol:context-window backend model)` is the model's own `llm-model-info` window, else the `*llm-catalog*` entry, else the Models API's `max_input_tokens` (`GET /models/{id}`, once per model and backend, cached, NIL included), else a table of Claude families from the [models overview](https://platform.claude.com/docs/en/about-claude/models/overview) (`+anthropic-context-windows+`; dated, Vertex `@` and Bedrock `anthropic.` ids match their family), else the catalog provider's window, else NIL. A failed lookup (`llm-error`, `http-protocol:http-error`) falls back to the table and signals nothing. `list-models` fills `context-window` from `max_input_tokens` too. Live check: `LLM_ANTHROPIC_LIVE=1 ANTHROPIC_API_KEY=… cl-repo test`.

**Errors** (0.7.0, rules in `src/errors.lisp`). Every failure is an llm-protocol type with provider `"anthropic"`, the base URL and the model: 429 → `llm-rate-limited`, 529 / 503 / `overloaded_error` → `llm-overloaded`, 401 / 403 → `llm-auth-error`, 404 → `llm-not-found`, 400 / 413 "prompt is too long" → `llm-context-overflow`, anything else a plain `llm-http-error`. Restarts `retry` and `use-value`. The API key is scrubbed from messages and bodies. `Retry-After` (seconds or an HTTP date; a `request-fn` may return it as a third value) reaches `llm-http-error-retry-after`. Mid-stream `error` events: `overloaded_error` → `llm-overloaded` (529), `rate_limit_error` → 429, overflow text → `llm-context-overflow`, anything else a retryable 500. Connection, TLS, timeout and cut-stream failures are `llm-transport-error`s that stay their `http-protocol` type too (`llm-protocol/http`); errors from your `:on-part` pass through untouched.

**Structured output** (0.7.0). `:output` (a schema, as in llm-protocol) on the `:official` dialect sends `output_config.format = {type: json_schema, schema}`, so the reply is JSON the first time, with no repair round-trip. Other `output_config` keys from `:extra` (for example `effort`) are kept. `:compat` sends nothing extra. `backend-supports-p :structured-output` is true for `:official`.

**Audio.** The Messages API takes no audio input: an `llm-audio-part` signals `llm-unsupported` with a `use-value` restart (another block, or NIL to drop the part).

Register in the protocol catalog (llm-protocol **0.2.1**):

```lisp
(let ((cat (stack-llm:make-in-memory-provider-catalog))
      (b (stack-llm-anthropic:make-anthropic-backend)))
  (stack-llm:register-provider cat "anthropic" b)
  (stack-llm:register-provider cat "vllm"
                               (stack-llm-anthropic:make-vllm-anthropic-backend))
  (stack-llm:resolve-backend cat "anthropic:claude-sonnet-5-5"))
```

Tests inject `request-fn`. Live: bind HTTP + set `ANTHROPIC_API_KEY`. CI needs published `llm-protocol` on GHCR.

Part of [cl-stack](https://github.com/egao1980/cl-stack) ([#195](https://github.com/egao1980/cl-stack/issues/195)).

## License

MIT — see [LICENSE](LICENSE).
