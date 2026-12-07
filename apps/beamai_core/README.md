# BeamAI Core

[English](README_EN.md) | 中文

BeamAI 框架的核心模块，提供 ChatClient 架构、Filter/会话记忆、HTTP 客户端和行为定义。

## 模块概览

### ChatClient 子系统

基于 Semantic Kernel 理念的核心抽象，管理 Tool 的注册与调用：

- **beamai_chat_client** - ChatClient：持有 LLM 配置 / 默认工具声明 / 默认 filter，发起一次调用（无状态，不记录消息）
- **beamai_tool_registry** - 工具声明侧：注册、按名解析、给模型看的定义、框架元数据
- **beamai_tool_executor** - 工具运行侧：单次执行（经 around_tool 洋葱）
- **beamai_tool** - 工具定义，封装可调用的工具
- **beamai_tool_behaviour** - 工具模块行为接口
- **beamai_context** - 上下文（三分区）：env（只读运行环境：ChatClient 引用/会话标识/注入变量）、
  state（用户状态槽，工具经 writes 折叠、跨轮穿线，可序列化）、filter 私有状态（框架自管）。
  不记录消息/历史
- **beamai_filter** / **beamai_filter_chain** - 洋葱式 filter（一个 filter 含 around_turn/around_step/around_chat/around_tool 四个可选 around hook，带按名字隔离的私有上下文），包裹工具循环、每轮迭代、每轮 LLM 调用与工具执行（详见 [docs/FILTER.md](../../docs/FILTER.md)）
- **beamai_prompt** - 提示词模板管理
- **beamai_result** - 工具调用结果类型

### 会话记忆子系统

会话历史的存储与注入，从 ChatClient 中剥离，按 `conversation_id` 管理（详见 [docs/MEMORY.md](../../docs/MEMORY.md)）：

- **beamai_chat_memory** - ChatMemory 存储行为接口 + 调度 API（句柄 `{Module, Ref}`）
- **beamai_chat_memory_ets** - 默认 ETS 会话存储实现
- **beamai_chat_memory_dets** - DETS 持久化会话存储实现
- **beamai_memory_filter** - Memory Filter（ChatClient 级：around_chat 前置存 delta+展开历史、后置存回复）
- **beamai_memory_provider** - Agent 记忆策略行为（history/append/prepare/clear）
- **beamai_memory_provider_default** - 默认策略实现（包存储后端；`new/2` 带可选滑动窗口）

### LLM 子系统

LLM 响应的统一抽象层：

- **beamai_chat_request** - ChatRequest：一次调用的输入（messages + 本次调用参数），对标 Spring AI 的 Prompt
- **beamai_chat_response** - LLM 统一响应访问器，抽象不同 Provider 的响应差异
- **beamai_message** - 消息结构（role/content/content_blocks）与 provider 原生格式互转；`parts/1` 把一条消息
  拆成有类型的部件（text / reasoning / tool_call / tool_result / media / unknown）
- `beamai_chat_response:finish_category/1`（completed / truncated / tool_call / filtered / other /
  unspecified）、`raw_finish_reason/1`、`is_refusal/1`；Anthropic 不认识的内容块原样保留为
  `#{type := unknown, raw := map()}` 并在下一轮原样回放

### Filter 子系统

- **beamai_filter** - Filter 钩子类型定义（around_turn/around_step/around_chat/around_tool + token_transform）
- **beamai_filter_chain** - Filter 链组合与执行
- **beamai_filters** - 内置 Filter 组合。`validation_turn_filter/3`、`schema_validation_turn_filter/3`
  遇到拒答不重试（`on_refusal => return | error`）；`safeguard_filter` 合成的拒答带
  `metadata.guardrail_refusal`

### 平台子系统

- **beamai_telemetry** - Telemetry 事件分发与默认日志后端
- **beamai_token_stream** - 流式 token 流变换（token_transform）
- **beamai_json_schema** - JSON Schema 校验（工具参数等）
- **beamai_tool_error** - 工具调用统一错误结构
- **beamai_tool_search** - 工具搜索（配合工具索引）
- **beamai_tool_index** / **beamai_tool_index_keyword** / **beamai_tool_index_regex** - 工具索引（关键词 / 正则实现）
- **beamai_parallel** - 并发分支 + 选择策略：`run(Branches, Policy)`，Policy 为 `all` / `first` / `{first, N}` /
  `{first_matching, Pred}` / `{at_least, N, T}` / `{succeeded_within, T}` / `{with_timeout, P, T}`；
  未选中分支被 kill，结果按声明序

### HTTP 子系统

可插拔的 HTTP 客户端（后端经 `beamai_http_behaviour` 替换，内置只有 Gun）：

- **beamai_http** - HTTP 客户端统一接口
- **beamai_http_gun** - Gun HTTP/2 后端实现（唯一内置后端）
- **beamai_http_pool** - HTTP 连接池管理

### Behaviour 定义

框架的行为接口定义：

- **beamai_chat_behaviour** - LLM 聊天接口（原 beamai_llm_behaviour）
- **beamai_chat_memory** - 会话存储接口（存储层：mem_get/mem_add/mem_clear）
- **beamai_http_behaviour** - HTTP 后端行为接口
- **beamai_memory_provider** - Agent 记忆策略接口（策略层：history/append/prepare/clear）
- **beamai_tool_behaviour** - 工具模块行为接口

### 工具与协议

- **beamai_id** - 唯一 ID 生成（UUID）
- **beamai_jsonrpc** - JSON-RPC 2.0 编解码
- **beamai_sse** - Server-Sent Events (SSE) 支持
- **beamai_utils** - 通用工具函数

### 应用入口

- **beamai** - 主入口模块
- **beamai_core_app** - OTP 应用回调
- **beamai_core_sup** - 顶级监督树

## API 文档

### beamai_chat_client

```erlang
%% 创建 ChatClient 实例（filter 一次性给出，注册顺序即层序：列表靠前 = 外层）
beamai_chat_client:new() -> chat_client().
beamai_chat_client:new(Settings) -> chat_client().
beamai_chat_client:new(Settings, Filters) -> chat_client().        %% 洋葱式 filter，详见 docs/FILTER.md
%% 会话记忆 = memory filter 放 Filters 列表首位，详见 docs/MEMORY.md：
%% beamai_chat_client:new(#{}, [beamai_memory_filter:memory_filter(Store)])

%% 添加 Tool
beamai_chat_client:add_tool(ChatClient, ToolSpec) -> chat_client().
beamai_chat_client:add_tools(ChatClient, [ToolSpec]) -> chat_client().
beamai_chat_client:add_tool_module(ChatClient, Module) -> chat_client().

%% 添加服务
beamai_chat_client:add_chat_model(ChatClient, Service) -> chat_client().

%% 调用（ChatClient 只提供单次能力；ReAct 工具调用循环属于 Agent 层，见 beamai_agent）
%% invoke_chat/3：单次 Chat Completion（经 around_chat 链；provider 重试在 terminal 之内）。Messages 为本轮新消息；
%% 若 context 带 conversation_id 且挂了 Memory Filter，则按 id 存储并展开历史。
beamai_chat_client:invoke_chat(ChatClient, Messages, Opts) -> {ok, Response, Context} | {error, Reason}.
beamai_tool_executor:invoke(ChatClient, ToolName, Args, Context) -> {ok, Result, Context} | {error, Reason}.

%% 查询工具
beamai_tool_registry:resolve(beamai_chat_client:tools(ChatClient), Name) -> {ok, ToolSpec} | error.
beamai_tool_registry:specs(beamai_chat_client:tools(ChatClient)) -> [ToolSpec].
beamai_tool_registry:by_tag(beamai_chat_client:tools(ChatClient), Tag) -> [ToolSpec].
```

### beamai_tool

```erlang
%% 创建工具
beamai_tool:new(Name, Handler) -> tool_spec().
beamai_tool:new(Name, Handler, Opts) -> tool_spec().

%% 或直接定义 Map
ToolSpec = #{
    name := binary(),                    % 必填：工具名称
    handler := handler(),                % 必填：处理器
    description => binary(),             % 可选：描述
    parameters => parameters_schema(),   % 可选：参数定义
    tag => binary() | [binary()]         % 可选：分类标签
}.

%% Handler 形式
%% fun/1：fun(Args) -> {ok, Result} | {error, Reason}
%% fun/2：fun(Args, Context) -> {ok, Result} | {ok, Result, NewContext} | {error, Reason}
%% {M, F}：模块函数
%% {M, F, ExtraArgs}：带额外参数

%% 转换为 LLM schema
beamai_tool:to_tool_schema(ToolSpec, openai | anthropic) -> map().
```

## 使用示例

### ChatClient + Tool

```erlang
%% 创建 ChatClient
ChatClient = beamai_chat_client:new(),

%% 定义工具
ReadFile = #{
    name => <<"read_file">>,
    description => <<"读取文件内容"/utf8>>,
    parameters => #{
        <<"path">> => #{
            type => string,
            required => true,
            description => <<"文件路径"/utf8>>
        }
    },
    handler => fun(#{<<"path">> := Path}, _Ctx) ->
        case file:read_file(Path) of
            {ok, Content} -> {ok, Content};
            {error, Reason} -> {error, Reason}
        end
    end
},

%% 注册到 ChatClient
ChatClient1 = beamai_chat_client:add_tool(ChatClient, ReadFile),

%% 调用单个工具（第三元为工具写意图 Writes，多数工具为空 map）
{ok, Content, _Writes} = beamai_tool_executor:invoke(ChatClient1, <<"read_file">>, #{
    <<"path">> => <<"/tmp/test.txt">>
}, beamai_context:new()).
```

### 加载工具模块

```erlang
%% 加载实现 beamai_tool_behaviour 的工具模块
ChatClient = beamai_chat_client:new(),
ChatClient1 = beamai_chat_client:add_tool_module(ChatClient, beamai_tool_file),

%% 列出已注册的工具
Tools = beamai_tool_registry:specs(beamai_chat_client:tools(ChatClient1)).
```

### 会话记忆（多轮对话）

ChatClient 无状态，每次 invoke 只传单条最新消息；历史由 Memory Filter 按
`conversation_id` 管理。详见 [docs/MEMORY.md](../../docs/MEMORY.md)。

```erlang
%% 启动会话存储；构建 ChatClient 时把 memory filter 放 filters 列表首位（最外层）
{ok, _} = beamai_chat_memory_ets:start_link(my_mem),
Store = beamai_chat_memory_ets:handle(my_mem),
K0 = beamai_chat_client:new(#{}, [beamai_memory_filter:memory_filter(Store)]),
K = beamai_chat_client:add_chat_model(K0, LlmConfig),

%% 用 conversation_id 标识会话，每次只传最新消息
Ctx = beamai_context:with_conversation_id(beamai_context:new(), <<"session-1">>),
{ok, R1, _} = beamai_chat_client:invoke_chat(K, [#{role => user, content => <<"我叫张三">>}], #{context => Ctx}),
{ok, R2, _} = beamai_chat_client:invoke_chat(K, [#{role => user, content => <<"我叫什么？">>}], #{context => Ctx}).
%% 第二轮 LLM 能看到完整历史；未挂 memory 则为单次无状态调用
%% 需要"自动执行工具并多轮循环"请用 beamai_agent（ReAct）
```

## 依赖

- OTP 内置 `json` 模块 - JSON 编解码（需 OTP 27+）
- gun - HTTP/2 客户端

## 许可证

Apache-2.0
