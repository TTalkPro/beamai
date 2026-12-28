# Tool Safety Extension Points

> Chinese version: [TOOL_SAFETY.md](TOOL_SAFETY.md)

BeamAI tool execution already has process isolation, timeouts, and batch
isolation. This page describes tool-level safety declarations and execution
policies.

## Example Declaration

```erlang
Tool = #{
    name => <<"search_files">>,
    handler => fun(Args, Ctx) -> search_files(Args, Ctx) end,
    parameters => #{
        query => #{type => string, required => true}
    },
    permissions => #{
        filesystem => true,
        network => false,
        process => false,
        env => false
    },
    result_redaction => [
        {<<"sk-[A-Za-z0-9]+">>, <<"[REDACTED]">>}
    ],
    max_result_bytes => 262144
}.
```

## Field Semantics

| Field | Default | Meaning |
|---|---|---|
| `strict_args` | `true` | Before invocation, coerce boundary types, fill defaults, and validate against the JSON Schema projected from `parameters`; failures return `invalid_tool_args`. Set `false` for the legacy passthrough behavior |
| `permissions` | undeclared | Metadata convention for filesystem/network/process/env access; `beamai_tool:validate/1` validates its shape |
| `result_redaction` | `[]` | Ordered regex replacements applied after the tool result is encoded to text |
| `max_result_bytes` | unlimited | Hard limit for the final encoded text; excess results produce `tool_result_too_large` |

Except for `strict_args`, these policies are opt-in. **Argument validation is
on by default from 3.0.0.** Use `strict_args => false` to restore the old
behavior explicitly.

From 3.2.1, argument coercion parses numeric strings as exact decimal values:
integer values do not pass through floating point and are never truncated;
float / number accepts scientific notation and rejects overflow. Argument keys
only look up existing atoms, so input cannot grow the atom table.

From 3.5.0, JSON float literals in tool arguments are decoded with exact decimal
arithmetic (`beamai_json`): a float literal that denotes a large integer
(`9007199254740993.0`) decodes to the exact integer instead of being rejected
as "outside +/-2^53".

## Tool Name Rules

Tool names must match `^[a-zA-Z0-9_-]{1,64}$` (the intersection of the OpenAI
and Anthropic rules).

- `beamai_tool:validate/1`: an invalid name yields `{invalid_name, Name, Suggested}`.
- `beamai_tool:sanitize_name/1`: deterministic cleanup (illegal characters become
  `_`; names longer than 64 characters are truncated and get a 6-character hash suffix).
- `beamai_tool_registry:add/2` (used by `ChatClient:add_tool` and friends) now **fails
  at registration time** (from 3.2.0): an invalid name raises
  `error({invalid_tool_name, Name, Suggested})`; the suggestion is `undefined` when
  the name is not a binary. In 3.x it only logged a `logger:warning` and the tool was
  still registered.

External tools (MCP servers and friends) should be sanitized on ingestion: register
with the sanitized name and keep the original name for the server call (held in the
handler closure or in metadata).

## Provider-Aware Strict (3.1.0)

With `strict => true` on the tool, or `strict_tools => true` in the provider
configuration (a tool-level `strict => false` wins),
`beamai_llm_tool_adapter` picks the dialect per provider and sends `"strict": true`:

| Provider | Dialect / behavior |
|---|---|
| OpenAI Chat / Responses | `openai_strict` + `"strict": true` |
| Anthropic | `anthropic_strict` + `"strict": true` |
| DeepSeek | routes strict requests to `/beta/chat/completions` (required by the vendor) |
| Others (DashScope, Zhipu, xAI, OpenRouter, Moonshot, SiliconFlow, Ollama) | original schema, no strict |

If the transform fails or a per-request limit is exceeded (Anthropic: 20 strict
tools, 24 optional parameters, 16 union types; OpenAI: 10 nesting levels, 5000
properties, 1000 enum values, 120000 characters), that tool falls back to the
original schema without strict and a `logger:warning` is emitted.

`dialect => openai_strict | anthropic_strict | gemini` still forces a dialect
(also applied in the adapter). Strict only affects the wire form sent to the
model — **runtime validation always uses the original schema**.

## Execution Order

The innermost terminal in `beamai_tool_executor` runs after a successful handler:

1. Argument validation: before the handler when `strict_args` is enabled (the default).
2. Handler execution: still uses the existing child process, timeout, and retry
   mechanisms.
3. Result redaction: only for tools with `result_redaction`.
4. Result size check: only for tools with `max_result_bytes`.
5. `around_tool` filters: outer filters can still rewrite the terminal result.

## Relationship to Approval and Streaming Redaction

- `sensitive => true` is consumed by `beamai_filters:approval_filter/1,2` for
  pre-execution approval.
- `token_redact_filter/2` handles streaming tokens.
- `result_redaction` handles the full tool result before it is returned to the
  model.

They solve different problems and compose cleanly.
