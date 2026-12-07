# BeamAI Core

English | [中文](README.md)

The core module of the BeamAI framework, providing the ChatClient architecture, Filter/conversation memory, HTTP client, and behaviour definitions.

## Module Overview

### ChatClient Subsystem

Core abstraction based on Semantic Kernel concepts, managing Tool registration and invocation:

- **beamai_chat_client** - ChatClient: holds the LLM config, default tool declarations and default filters, and makes one call (stateless, stores no messages)
- **beamai_tool_registry** - Tool declaration side: registration, name resolution, model-facing definitions, framework metadata
- **beamai_tool_executor** - Tool runtime side: single execution through the around_tool onion
- **beamai_tool** - Tool definitions, wraps callable tool functions
- **beamai_tool_behaviour** - Tool module behavior interface
- **beamai_context** - Context: carries agent state vars, conversation id, ChatClient ref, trace (stores no messages/history)
- **beamai_filter** / **beamai_filter_chain** - Onion-style filters (one filter bundles around_turn/around_step/around_chat/around_tool hooks, with a per-filter isolated private context) wrapping the tool loop, each iteration, each round's LLM call, and tool execution (see [docs/FILTER_EN.md](../../docs/FILTER_EN.md))
- **beamai_prompt** - Prompt template management
- **beamai_result** - Tool call result types

### Conversation Memory Subsystem

History storage and injection, decoupled from the ChatClient and keyed by `conversation_id` (see [docs/MEMORY_EN.md](../../docs/MEMORY_EN.md)):

- **beamai_chat_memory** - ChatMemory storage behaviour + dispatch API (handle `{Module, Ref}`)
- **beamai_chat_memory_ets** - Default ETS conversation store
- **beamai_chat_memory_dets** - DETS-backed persistent conversation store
- **beamai_memory_filter** - Memory Filter (ChatClient-level: around_chat stores delta + expands history before the call, stores reply after)
- **beamai_memory_provider** - Agent memory policy behaviour (history/append/prepare/clear)
- **beamai_memory_provider_default** - Default policy implementation (wraps a store; `new/2` adds an optional sliding window)

### LLM Subsystem

Unified abstraction layer for LLM responses:

- **beamai_chat_response** - Unified LLM response accessors (content, tool_calls, usage, etc.)
- **beamai_chat_request** - A single invocation input (messages + per-call options), mirroring Spring AI's Prompt
- **beamai_message** - Message structure (role/content/content_blocks) with provider-native format conversion; `parts/1` gives typed parts
- `beamai_chat_response:finish_category/1`, `raw_finish_reason/1`, `is_refusal/1`; unknown Anthropic content blocks are kept as `#{type := unknown, raw := map()}` and replayed verbatim

### Filter Subsystem

- **beamai_filter** - Filter hook types (around_turn/around_step/around_chat/around_tool + token_transform)
- **beamai_filter_chain** - Filter chain composition and execution
- **beamai_filters** - Built-in filter combinations (validation filters do not retry refusals; `on_refusal => return | error`)

### Platform Subsystem

- **beamai_telemetry** - Telemetry event dispatch and default logger backend
- **beamai_token_stream** - Streaming token stream transformation (token_transform)
- **beamai_json_schema** - JSON Schema validation (tool parameters, etc.)
- **beamai_tool_error** - Unified tool-call error structure
- **beamai_tool_search** - Tool search (works with the tool index)
- **beamai_tool_index** / **beamai_tool_index_keyword** / **beamai_tool_index_regex** - Tool index (keyword / regex implementations)
- **beamai_parallel** - parallel branches with a selection policy (`all`, `first`, `{first, N}`, `{first_matching, Pred}`, `{at_least, N, T}`, `{succeeded_within, T}`, `{with_timeout, P, T}`)

### HTTP Subsystem

Pluggable HTTP client (backend swappable via `beamai_http_behaviour`; Gun is the only built-in):

- **beamai_http** - Unified HTTP client interface
- **beamai_http_gun** - Gun HTTP/2 backend implementation (the only built-in backend)
- **beamai_http_pool** - HTTP connection pool management

### Behaviour Definitions

Framework behavior interface definitions:

- **beamai_chat_behaviour** - LLM chat interface (formerly beamai_llm_behaviour)
- **beamai_chat_memory** - Conversation store interface (storage layer: mem_get/mem_add/mem_clear)
- **beamai_http_behaviour** - HTTP backend behavior interface
- **beamai_memory_provider** - Agent memory policy interface (policy layer: history/append/prepare/clear)
- **beamai_tool_behaviour** - Tool module behavior interface

### Utilities and Protocols

- **beamai_id** - Unique ID generation (UUID)
- **beamai_jsonrpc** - JSON-RPC 2.0 encoding/decoding
- **beamai_sse** - Server-Sent Events (SSE) support
- **beamai_utils** - General utility functions

### Application Entry

- **beamai** - Main entry module
- **beamai_core_app** - OTP application callback
- **beamai_core_sup** - Top-level supervisor tree

## API Documentation

### beamai_chat_client

```erlang
%% Create ChatClient instance (filters given once; registration order is layer order:
%% earlier in the list = more outer)
beamai_chat_client:new() -> chat_client().
beamai_chat_client:new(Settings) -> chat_client().
beamai_chat_client:new(Settings, Filters) -> chat_client().       %% onion-style filter, see docs/FILTER_EN.md
%% Conversation memory = put the memory filter first in Filters, see docs/MEMORY_EN.md:
%% beamai_chat_client:new(#{}, [beamai_memory_filter:memory_filter(Store)])

%% Add Tools
beamai_chat_client:add_tool(ChatClient, ToolSpec) -> chat_client().
beamai_chat_client:add_tools(ChatClient, [ToolSpec]) -> chat_client().
beamai_chat_client:add_tool_module(ChatClient, Module) -> chat_client().

%% Add services
beamai_chat_client:add_chat_model(ChatClient, Service) -> chat_client().

%% Invoke API (ChatClient is single-shot only; the ReAct tool-calling loop lives in beamai_agent)
beamai_tool_executor:invoke(ChatClient, ToolName, Args, Context) -> {ok, Result, Context} | {error, Reason}.
beamai_chat_client:invoke_chat(ChatClient, Messages, Opts) -> {ok, Response, Context} | {error, Reason}.

%% Query API
beamai_tool_registry:resolve(beamai_chat_client:tools(ChatClient), Name) -> {ok, Tool} | error.
beamai_tool_registry:list(beamai_chat_client:tools(ChatClient)) -> [Tool].
beamai_tool_registry:by_tag(beamai_chat_client:tools(ChatClient), Tag) -> [Tool].
beamai_tool_registry:specs(beamai_chat_client:tools(ChatClient)) -> [ToolSpec].
beamai_tool_registry:schemas(beamai_chat_client:tools(ChatClient)) -> [Schema].
beamai_tool_registry:schemas(beamai_chat_client:tools(ChatClient), Provider) -> [Schema].
beamai_chat_client:chat_model(ChatClient) -> {ok, Service} | error.
```

### beamai_tool

```erlang
%% Create tool
beamai_tool:new(Name, Handler, Opts) -> tool_spec().

%% Name: Tool name (binary)
%% Handler: fun(Args, Context) -> {ok, Result} | {error, Reason}
%% Opts: #{description => Description, parameters => Schema, ...}
```

## Usage Examples

### ChatClient + Tool

```erlang
%% Create ChatClient
ChatClient = beamai_chat_client:new(),

%% Define tool
ReadFile = beamai_tool:new(
    <<"read_file">>,
    fun(#{<<"path">> := Path}, _Ctx) ->
        case file:read_file(Path) of
            {ok, Content} -> {ok, Content};
            {error, Reason} -> {error, Reason}
        end
    end,
    #{
        description => <<"Read file contents">>,
        parameters => #{
            type => object,
            properties => #{
                <<"path">> => #{type => string, description => <<"File path">>}
            },
            required => [<<"path">>]
        }
    }
),

%% Register to ChatClient
ChatClient1 = beamai_chat_client:add_tools(ChatClient, [ReadFile]),

%% Invoke a single tool
{ok, Content, _Ctx} = beamai_tool_executor:invoke(ChatClient1, <<"read_file">>, #{
    <<"path">> => <<"/tmp/test.txt">>
}, beamai_context:new()).
```

### Load Tool Module

```erlang
%% Load a tool module implementing beamai_tool_behaviour
ChatClient = beamai_chat_client:new(),
ChatClient1 = beamai_chat_client:add_tool_module(ChatClient, beamai_tool_file),

%% List registered tools
Tools = beamai_tool_registry:specs(beamai_chat_client:tools(ChatClient1)).
```

### Conversation Memory (multi-turn)

The ChatClient is stateless; each invoke passes only the latest message, and history is managed
by the Memory Filter keyed by `conversation_id`. See [docs/MEMORY_EN.md](../../docs/MEMORY_EN.md).

```erlang
%% Start a conversation store; put the memory filter first (outermost) when building the ChatClient
{ok, _} = beamai_chat_memory_ets:start_link(my_mem),
Store = beamai_chat_memory_ets:handle(my_mem),
K0 = beamai_chat_client:new(#{}, [beamai_memory_filter:memory_filter(Store)]),
K = beamai_chat_client:add_chat_model(K0, LlmConfig),

%% Identify the conversation with a conversation_id; pass only the latest message
Ctx = beamai_context:with_conversation_id(beamai_context:new(), <<"session-1">>),
{ok, R1, _} = beamai_chat_client:invoke_chat(K, [#{role => user, content => <<"My name is Alice">>}], #{context => Ctx}),
{ok, R2, _} = beamai_chat_client:invoke_chat(K, [#{role => user, content => <<"What's my name?">>}], #{context => Ctx}).
%% The second round's LLM sees the full history; without memory it is a stateless single-shot call.
%% For automatic tool execution with a multi-round loop, use beamai_agent (ReAct).
```

## Dependencies

- OTP's built-in `json` module - JSON encoding/decoding (requires OTP 27+)
- gun - HTTP/2 client

## License

Apache-2.0
