# Agent LLM

[English](README_EN.md) | 中文

大语言模型（LLM）客户端层，支持多个 LLM 提供商。

## 支持的提供商

| 提供商 | 模块 | API 模式 | 说明 |
|--------|------|----------|------|
| OpenAI | `beamai_llm_provider_openai` | OpenAI | GPT-4, GPT-3.5-turbo 等 |
| OpenAI Responses | `beamai_llm_provider_openai_responses` | OpenAI Responses | `/v1/responses` 新接口：推理项回放、扁平工具、内置工具透传；兼容 LiteGate / OpenRouter 等 Responses 网关 |
| Anthropic | `beamai_llm_provider_anthropic` | Anthropic | Claude 3, Claude 2 等 |
| DeepSeek | `beamai_llm_provider_deepseek` | OpenAI 兼容 | deepseek-flash, deepseek-v4-pro |
| Ollama | `beamai_llm_provider_ollama` | OpenAI 兼容 | 本地模型部署 |
| 智谱 AI | `beamai_llm_provider_zhipu` | OpenAI 兼容 | GLM-4.7 等国产模型 |
| 阿里云百炼 | `beamai_llm_provider_dashscope` | DashScope 原生 | 通义千问系列 (qwen-plus, qwen-max 等) |
| xAI | `beamai_llm_provider_xai` | OpenAI 兼容 | Grok 系列（reasoning_effort / 思维链） |
| Moonshot / Kimi | `beamai_llm_provider_moonshot` | OpenAI 兼容 | Kimi 系列（thinking / 国内站与国际站） |
| OpenRouter | `beamai_llm_provider_openrouter` | OpenAI 兼容 | 多厂商网关（模型回退、供应商路由、成本统计） |
| SiliconFlow | `beamai_llm_provider_siliconflow` | OpenAI 兼容 | 硅基流动托管模型（enable_thinking） |

> `provider` 取值：`openai | openai_responses | anthropic | deepseek | ollama | zhipu | dashscope | xai | moonshot | kimi | openrouter | siliconflow`（`kimi` 为 `moonshot` 的别名）。

### 向量化（Embedding）提供商

| 提供商 | 模块 | 默认模型 | 单次上限 |
|--------|------|----------|----------|
| OpenAI | `beamai_embedding_provider_openai` | text-embedding-3-small | 2048 |
| 阿里云百炼 | `beamai_embedding_provider_dashscope` | text-embedding-v4 | 10 |
| 智谱 AI | `beamai_embedding_provider_zhipu` | embedding-3 | 64 |
| SiliconFlow | `beamai_embedding_provider_siliconflow` | BAAI/bge-m3 | 32 |
| Ollama | `beamai_embedding_provider_ollama` | nomic-embed-text | 64 |
| Mock（测试） | `beamai_embedding_provider_mock` | mock-embedding | 1000 |

### 重排序（Rerank）提供商

| 提供商 | 模块 | 默认模型 | 单次文档上限 |
|--------|------|----------|--------------|
| SiliconFlow | `beamai_rerank_provider_siliconflow` | BAAI/bge-reranker-v2-m3 | 1000 |
| 阿里云百炼 | `beamai_rerank_provider_dashscope` | gte-rerank-v2 | 500 |
| Jina AI | `beamai_rerank_provider_jina` | jina-reranker-v2-base-multilingual | 1000 |
| Cohere | `beamai_rerank_provider_cohere` | rerank-v3.5 | 1000 |
| Voyage AI | `beamai_rerank_provider_voyage` | rerank-2.5 | 1000 |
| Mock（测试） | `beamai_rerank_provider_mock` | mock-rerank | 10000 |

### 结构化决策（Decision，TypeSafe System One 协议）提供商

| 提供商 | 模块 | 默认站点 / 模型 | 说明 |
|--------|------|----------------|------|
| TypeSafe | `beamai_decision_provider_typesafe` | api.typesafe.ai / jev-latest | System One 协议出处，需 api_key |
| 阿里云百炼 | `beamai_decision_provider_dashscope` | token-plan.cn-beijing.maas.aliyuncs.com / decision-model-preview | 工作空间 Key 用 `workspace_base_url/1` 生成 base_url |
| 通用 System One | `beamai_decision_provider_systemone` | 无（`base_url` / `model` 必填） | LiteGate 网关、本地 Laya / vLLM 等兼容服务，api_key 可选 |
| Mock（测试） | `beamai_decision_provider_mock` | mock-decision | 确定性回答，`answers` 可逐题覆盖 |
| 聊天模型兜底 | `beamai_decision_provider_chat` | 无（`chat_model` 必填） | 任意聊天模型自报概率，**未校准**，只用于排序 / 粗阈值 |

## 分层：provider 声明底层信息，chat_model 干重活

```
beamai_chat_model          重活：重试（可配）、请求归一为 ChatRequest、流式 token 投递
  beamai_llm_http_provider  怎么发：超时取值、连接池路由、rate-limit 头、同步/流式拼装
    beamai_llm_provider_*   底层信息：base_url / endpoint / headers / body / parser / 累加器 / finalizer
```

新增一个 HTTP provider 只要实现 7 个**声明式回调**，再把 `chat/2`、`stream_chat/3` 一行委托：

```erlang
-behaviour(beamai_llm_provider_behaviour).

base_url(_Config)            -> <<"https://api.example.com">>.
endpoint(_Config, _Request)  -> <<"/v1/chat/completions">>.
headers(Config, _Request)    -> beamai_llm_provider_common:build_bearer_auth_headers(Config).
body(Config, Request)        -> build_request_body(Config, Request).   %% provider 特定
parser(_Config)              -> beamai_llm_response_parser:parser_openai().
stream_accumulator(_Config)  -> fun beamai_llm_provider_common:accumulate_openai_event/2.
stream_finalizer(_Config)    -> fun(Acc) -> beamai_llm_provider_common:finalize_openai_stream(Acc, example) end.

chat(Config, Request) ->
    beamai_llm_http_provider:chat(?MODULE, Config, Request).
stream_chat(Config, Request, Callback) ->
    beamai_llm_http_provider:stream_chat(?MODULE, Config, Request, Callback).
```

回调都带 `Config`（或 `Request`）是有原因的：moonshot / siliconflow 按 `region` 选站点、
zhipu 按 `api_mode` 在两套兼容协议间整套切换、dashscope 流式要额外的 SSE 头、deepseek 的
prefix 补全要换 beta 端点。

非 HTTP 的 provider（mock、测试桩）不实现这 7 个回调，自己写 `chat/2` 即可。
provider 的**非 chat 扩展 API**（deepseek FIM、zhipu 异步）也保留各自的传输代码——
它们不是 chat，请求形状自成一套。

## 模块概览

### 客户端

- **llm_client** - LLM 客户端主入口
- **beamai_llm_http_client** - HTTP 请求处理
- **beamai_llm_helper** - 辅助函数

### 提供商

- **beamai_llm_provider_behaviour** - 提供商行为定义（7 个声明式回调，见下）
- **beamai_llm_http_provider** - HTTP provider 的统一调用实现（超时/连接池/rate-limit/两条路径拼装）
- **beamai_llm_provider_common** - 提供商公共函数（URL 构建、认证头、事件累加等）
- **beamai_llm_provider_openai** - OpenAI 实现
- **beamai_llm_provider_anthropic** - Anthropic 实现
- **beamai_llm_provider_deepseek** - DeepSeek 实现 (OpenAI 兼容 API)
- **beamai_llm_provider_ollama** - Ollama 实现
- **beamai_llm_provider_zhipu** - 智谱 AI 实现
- **beamai_llm_provider_dashscope** - 阿里云百炼实现 (DashScope 原生 API)
- **beamai_llm_provider_xai** - xAI Grok 实现（自动剔除 xAI 不支持的采样参数）
- **beamai_llm_provider_moonshot** - Moonshot / Kimi 实现（thinking、区域站点）
- **beamai_llm_provider_openrouter** - OpenRouter 网关实现（模型回退、供应商路由）
- **beamai_llm_provider_siliconflow** - 硅基流动实现（混合推理开关）

### 向量化

- **beamai_embedding** - 向量化统一入口（多 Provider 路由、自动分批、重试、向量工具）
- **beamai_embedding_provider_behaviour** - 向量化提供商行为定义
- **beamai_embedding_common** - 向量化公共函数（请求体构建、响应解析、分批合并）

### 决策（System One）

- **beamai_decision** - 结构化决策门面（decide / classify / judge / rate、题目构造与回答访问）
- **beamai_decision_provider_behaviour** - 决策 Provider 行为定义
- **beamai_decision_common** - System One 请求构建 / 响应解析 / HTTP 调用
- **beamai_decision_provider_typesafe / dashscope / systemone / mock / chat** - 各 Provider
- **beamai_decision_uses** - `rerank/4`（一次调用给全部文档打分重排）、`filter/4`（相关 / 注入 / 矛盾筛查）
- **beamai_decision_tool_index** - 决策模型版 `beamai_tool_index`（一道 choice 题选工具，可答"都不能"）
- **beamai_decision_judge** - 多条准则各带阈值、一次调用评审；`self_refine_filter/2,3` 不过关带反馈重答

### 重排序

- **beamai_rerank** - 重排序统一入口（多 Provider 路由、结果归一与文档回填、重试）
- **beamai_rerank_provider_behaviour** - 重排序提供商行为定义
- **beamai_rerank_common** - 重排序公共函数（请求体构建、三类响应解析、usage 归一）

### 适配器

- **beamai_llm_message_adapter** - 消息格式适配（含多模态：图片/音频/视频/PDF）
- **beamai_llm_content** - 多模态内容部件构造（text/image/audio/video/document）
- **beamai_llm_media** - 媒体源构造与 MIME 嗅探、data URI 编解码
- **beamai_llm_tool_adapter** - 工具格式适配
- **beamai_llm_response_parser** - Provider 响应解析（OpenAI/Anthropic/DashScope 等格式 → 统一 `beamai_chat_response` 结构）

### 错误处理

- **beamai_llm_error** - 统一错误结构。把各 Provider/HTTP 层杂乱的错误（`{http_error, ...}` / `{api_error, ...}` / `{request_failed, ...}` 等）归一化为带类型/状态码/是否可重试/建议退避的结构化 map。
  拒答错误族 `{content_filtered, #{kind => guardrail_refusal | provider_filter, ...}}`（类型 `content_filtered`，
  不可重试）：`content_filtered/2`、`is_content_filtered/1`、`content_filter_kind/1`

> **注意**: 核心响应数据结构 `beamai_chat_response` 位于 `beamai_core`，提供统一的类型定义和访问器。

> **流式一致性**: 所有 Provider（含 zhipu/dashscope/ollama）的同步与流式调用均返回统一的 `beamai_chat_response` 结构，含分片工具调用累加、usage 统计、reasoning/thinking 内容。

## API 文档

### llm_client

```erlang
%% 发送聊天请求
llm_client:chat(Config, Messages) -> {ok, Response} | {error, Reason}.

%% 发送带工具的聊天请求
llm_client:with_tools(Config, Messages, Tools) -> {ok, Response} | {error, Reason}.

%% 简单聊天（单轮对话）
llm_client:simple_chat(Config, Prompt) -> {ok, Content} | {error, Reason}.

%% 流式聊天
llm_client:stream_chat(Config, Messages, Callback) -> {ok, Response} | {error, Reason}.
```

### 创建配置

LLM 配置必须使用 `llm_client:create/2` 创建：

```erlang
%% 创建 LLM 配置
LLM = llm_client:create(Provider, #{
    model => <<"gpt-4">>,                 %% 模型名称（必需）
    api_key => <<"sk-xxx">>,              %% API 密钥（必需，ollama 除外）
    base_url => <<"https://...">>,        %% 可选，自定义 API 地址
    temperature => 0.7,                   %% 可选，温度参数
    max_tokens => 4096                    %% 可选，最大 token 数
}).

%% Provider 类型：openai | anthropic | deepseek | ollama | zhipu | dashscope
```

## 使用示例

### 基本聊天

```erlang
%% 创建 OpenAI 配置
LLM = llm_client:create(openai, #{
    model => <<"gpt-4">>,
    api_key => list_to_binary(os:getenv("OPENAI_API_KEY"))
}),

%% 发送消息
Messages = [
    #{role => system, content => <<"You are a helpful assistant.">>},
    #{role => user, content => <<"Hello!">>}
],

{ok, Response} = llm_client:chat(LLM, Messages),
Content = maps:get(content, Response).
```

### 使用 DeepSeek

DeepSeek API 与 OpenAI Chat Completions 兼容。当前模型为 `deepseek-flash`（V4.1-Flash）
与 `deepseek-v4-pro`（V4-Pro），思考模式通过 `thinking` / `reasoning_effort` 控制。

```erlang
%% 创建 DeepSeek 配置
LLM = llm_client:create(deepseek, #{
    model => <<"deepseek-flash">>,
    api_key => list_to_binary(os:getenv("DEEPSEEK_API_KEY")),
    thinking => #{type => enabled},
    reasoning_effort => high
}),

%% 发送消息
Messages = [
    #{role => user, content => <<"你好！"/utf8>>}
],

{ok, Response} = llm_client:chat(LLM, Messages).
```

**支持的模型：**

| 模型 | 说明 | 推荐场景 |
|------|------|----------|
| `deepseek-flash` | V4.1-Flash（默认）；思考与非思考模式，默认思考；支持图像理解 | 日常对话、代码生成、图文输入 |
| `deepseek-v4-pro` | V4-Pro；仅思考模式；不支持图像理解 | 复杂推理、代码任务 |

**思考模式：**

| 选项 | 取值 | 说明 |
|------|------|------|
| `thinking` | `#{type => enabled \| disabled}`（也接受裸原子） | 思考模式开关 |
| `reasoning_effort` | `none \| low \| high \| max` | 思考强度，默认 `high`；兼容别名 `minimal`→`low`、`medium`/`xhigh`→`high` |

- 思维链内容通过 `beamai_chat_response:reasoning_content/1` 访问（同步与流式均支持）
- 思考模式下 `temperature` 不生效、`top_p` 有效区间 0.95-1.0（由服务端规整）
- 思考模式下 `tool_choice` 不支持 `required` 与指定具体 tool（API 返回 400），构建请求时降级为 `auto`；
  需要强制调用请显式 `thinking => disabled`

**特性：**
- 完整支持工具调用（Function Calling），流式分片工具调用自动累加
- 支持流式输出与多模态输入（图片 `image_url` / 文件 `file`）
- 支持 `stop` / `logprobs` / `top_logprobs` / `user_id` / `response_format`（`json_object`）配置
- `frequency_penalty` / `presence_penalty` 官方已标注 deprecated，不再发送
- `response_format` 不支持 `json_schema`（配置了会被剔除）
- 上下文硬盘缓存统计：`usage.details` 中的 `prompt_cache_hit_tokens` / `prompt_cache_miss_tokens` /
  `cached_tokens`（等价于 `prompt_tokens_details.cached_tokens`）
- `finish_reason` 支持 `insufficient_system_resource` / `aborted`（归一化为 `insufficient_resource` / `aborted`）

**DeepSeek 特有机制（Beta）：**

```erlang
%% 对话前缀续写：末尾 assistant 消息标 prefix => true，
%% 强制模型从该内容续写（自动路由到 /beta 端点）
Messages = [
    #{role => user, content => <<"写一段 Python 快排"/utf8>>},
    #{role => assistant, content => <<"```python\n">>, prefix => true}
],
{ok, Resp} = llm_client:chat(LLM, Messages),

%% FIM 填空补全：根据前缀 + 后缀补全中间内容（代码补全场景，仅非思考模式支持）
{ok, Resp2} = beamai_llm_provider_deepseek:fim(Config, #{
    prompt => <<"def fib(n):">>,
    suffix => <<"    return fib(n-1) + fib(n-2)">>
}),
Completion = beamai_chat_response:content(Resp2),

%% 流式 FIM
{ok, Resp3} = beamai_llm_provider_deepseek:stream_fim(Config, #{prompt => P}, Callback).
```

### 使用阿里云百炼 (DashScope 原生 API)

阿里云百炼 Provider 使用 DashScope 原生 API，支持：
- 文本生成：`/api/v1/services/aigc/text-generation/generation`
- 多模态生成：`/api/v1/services/aigc/multimodal-generation/generation`（自动根据模型选择）

```erlang
%% 创建百炼配置（通义千问）
LLM = llm_client:create(dashscope, #{
    model => <<"qwen-plus">>,  %% 推荐：均衡性价比
    api_key => list_to_binary(os:getenv("DASHSCOPE_API_KEY"))
}),

%% 注意：中文字符串需要 /utf8 后缀
Messages = [
    #{role => user, content => <<"你好！"/utf8>>}
],

{ok, Response} = llm_client:chat(LLM, Messages).
```

**支持的模型：**

| 模型 | 说明 | 推荐场景 |
|------|------|----------|
| `qwen-max` | 旗舰模型，效果最好 | 复杂推理、专业任务 |
| `qwen-plus` | 均衡模型（推荐） | 通用场景 |
| `qwen-turbo` | 快速模型，成本最低 | 简单任务、高并发 |
| `qwen-vl-plus` | 视觉语言模型 | 图像理解（自动使用多模态端点） |

**特有功能：**

```erlang
%% 启用联网搜索
LLM = llm_client:create(dashscope, #{
    model => <<"qwen-plus">>,
    api_key => ApiKey,
    enable_search => true  %% 启用联网搜索
}).
```

### 使用智谱 AI

智谱 AI 支持两种调用方式：

**方式一：原生 API（推荐）**

```erlang
LLM = llm_client:create(zhipu, #{
    model => <<"glm-4.7">>,
    api_key => list_to_binary(os:getenv("ZHIPU_API_KEY"))
}),

Messages = [
    #{role => user, content => <<"你好！"/utf8>>}
],

{ok, Response} = llm_client:chat(LLM, Messages).
```

**方式二：Anthropic 兼容接口**

```erlang
%% 智谱 AI 提供 Anthropic 兼容接口
LLM = llm_client:create(anthropic, #{
    model => <<"glm-4.7">>,
    api_key => list_to_binary(os:getenv("ZHIPU_API_KEY")),
    base_url => <<"https://open.bigmodel.cn/api/anthropic">>
}),

Messages = [
    #{role => user, content => <<"你好！"/utf8>>}
],

{ok, Response} = llm_client:chat(LLM, Messages).
```

### 工具调用

```erlang
%% 定义工具
Tools = [
    #{
        type => function,
        function => #{
            name => <<"get_weather">>,
            description => <<"查询城市天气"/utf8>>,
            parameters => #{
                type => object,
                properties => #{
                    <<"city">> => #{
                        type => string,
                        description => <<"城市名称"/utf8>>
                    }
                },
                required => [<<"city">>]
            }
        }
    }
],

%% 发送带工具的请求
{ok, Response} = llm_client:with_tools(LLM, Messages, Tools),

%% 检查是否有工具调用
case maps:get(tool_calls, Response, []) of
    [] ->
        %% 普通文本响应
        Content = maps:get(content, Response);
    ToolCalls ->
        %% 处理工具调用
        lists:foreach(fun(#{name := Name, arguments := Args}) ->
            io:format("Tool: ~s, Args: ~s~n", [Name, Args])
        end, ToolCalls)
end.
```

### 流式响应

```erlang
%% 流式回调函数
Callback = fun(Event) ->
    case Event of
        #{<<"output">> := #{<<"choices">> := [#{<<"message">> := #{<<"content">> := Content}} | _]}} ->
            io:format("~ts", [Content]);
        _ ->
            ok
    end
end,

llm_client:stream_chat(LLM, Messages, Callback).
```

> 回调收到的是各 Provider 的**原始 SSE 事件**（用于实时 token 展示）；而 `stream_chat` 的最终返回值是与同步一致的统一 `beamai_chat_response`。

## 高级能力

### 多模态输入（图片 / 音频 / 视频 / PDF）

消息的 `content` 除 binary 文本外，还可以是**内容部件列表**，由 `beamai_llm_message_adapter` 自动转换为各 Provider 的格式（OpenAI `image_url` / `input_audio` / `file`，Anthropic `image` / `document`）。纯文本 binary 完全向后兼容。

部件可以手写 map，也可以用 `beamai_llm_content` 构造（推荐，自动嗅探 MIME 类型）：

```erlang
%% 本地文件：读取 + base64 + MIME 推断一步到位
{ok, ImgPart} = beamai_llm_content:image_path(<<"/tmp/chart.png">>),

Messages = [
    #{role => user, content => [
        beamai_llm_content:text(<<"这张图里是什么？"/utf8>>),
        ImgPart,
        %% 远程图片，并指定精细度（OpenAI detail）
        beamai_llm_content:image_url(<<"https://x/y.jpg">>, <<"high">>)
    ]}
],
{ok, Resp} = beamai_chat_model:chat(LLM, Messages).
```

媒体源有三种形态，`beamai_llm_media` 负责构造与转换：

```erlang
beamai_llm_media:base64(<<"image/png">>, Base64),      %% 内联数据
beamai_llm_media:url(<<"https://x/y.png">>),           %% 远程 URL（data URI 自动解析）
beamai_llm_media:file_id(<<"file-abc">>).              %% 供应商 Files API 文件
```

各类部件的落地格式：

- **图片**（`image`）：OpenAI `image_url`（支持 `detail`）/ Anthropic `image`；`file_id` 源转 `file` 部件
- **音频**（`audio`）：OpenAI `input_audio`，未显式给 `format` 时由 MIME 推断（wav / mp3）；Anthropic 不支持，自动忽略
- **视频**（`video`）：转 `video_url`，供 Qwen-VL / GLM-4V 等兼容 VL 模型使用；Anthropic 不支持，自动忽略
- **PDF / 文档**（`document`）：OpenAI `file`（`filename` + `file_data`）/ Anthropic `document`，可带 `title`、`context`、`citations => true`
- **缓存断点**：任意部件加 `cache_control`（或 `beamai_llm_content:cache_breakpoint/1`）在 Anthropic 侧生成 `cache_control`，其他 Provider 忽略

### 文本向量化（Embedding）

`beamai_embedding` 与 `beamai_chat_model` 对等：统一创建配置、多 Provider 路由、超过厂商上限时自动分批并按序拼接、瞬态错误按 `beamai_llm_retry` 退避重试。

```erlang
Config = beamai_embedding:create(openai, #{
    api_key => ApiKey,
    model => <<"text-embedding-3-small">>,
    dimensions => 512
}),

%% 单条 / 批量（返回顺序与输入一致）
{ok, Vector}  = beamai_embedding:embed(Config, <<"你好"/utf8>>),
{ok, Vectors} = beamai_embedding:embed_many(Config, Docs),

%% 需要 usage 统计时取完整响应
{ok, #{embeddings := Vs, usage := Usage}} = beamai_embedding:embed_full(Config, Docs),

Score = beamai_embedding:cosine_similarity(V1, V2).
```

- 检索场景可传 `#{text_type => <<"query">>}` / `#{text_type => <<"document">>}`（DashScope 等支持）
- Provider 不支持 `dimensions` 时（如 Ollama）自动剔除该参数，避免 400
- `#{batch_size => N}` 可调小单批条数，但不会超过 Provider 上限

### 文档重排序（Rerank）

RAG 两阶段检索的第二阶段：向量召回一批候选后，用 Cross-Encoder 重排序模型按 query 相关性重新打分，取 top_n 入上下文。

```erlang
Config = beamai_rerank:create(siliconflow, #{
    api_key => ApiKey,
    model => <<"BAAI/bge-reranker-v2-m3">>
}),

{ok, Results} = beamai_rerank:rerank(Config, Query, Candidates, #{top_n => 5}),

%% 每条结果：#{index => 原始下标, score => 相关性得分, document => 文档原文}
TopDocs = beamai_rerank:documents(Results),
Indices = beamai_rerank:indices(Results).
```

- 结果统一按得分**降序**，`index` 指回入参 `Candidates` 的下标（从 0 开始），便于把得分挂回上层元数据
- 服务端未回传原文时按 `index` **自动回填** `document`，无需再对着原列表取值
- 文档条数超过 Provider 上限时返回 `{error, {too_many_documents, Count, Max}}`：重排序是全局比较，不能像向量化那样分批，是否先粗筛由上层决定
- 需要 usage / 原始响应时用 `beamai_rerank:rerank_full/3,4`

### OpenAI Responses API

`openai_responses` provider 走 `/v1/responses`，统一消息 / 工具 / 响应结构与其他 provider 完全一致，
只是线上协议不同：system 消息变成 `instructions`，其余消息展开为 `input` 项，工具是扁平函数定义。

```erlang
Config = beamai_chat_model:create(openai_responses, #{
    api_key => <<"sk-...">>,
    model => <<"gpt-5">>,
    %% 走 Responses 网关时改 base_url 即可（如 LiteGate）
    %% base_url => <<"http://127.0.0.1:4000">>,
    reasoning_effort => <<"medium">>,   %% → reasoning.effort
    max_output_tokens => 2000
}),

{ok, Resp} = beamai_chat_model:chat(Config, Messages, #{
    tools => [WeatherTool],              %% 扁平化；#{<<"type">> => <<"web_search">>} 等内置工具原样透传
    response_format => #{type => json_schema, json_schema => #{name => <<"out">>, schema => Schema, strict => true}},
    previous_response_id => PrevId       %% 本次调用参数覆盖 Config 同名项
}),
beamai_chat_response:reasoning_content(Resp),   %% reasoning 项文本
beamai_chat_response:usage(Resp).               %% details 含 cached_tokens / reasoning_tokens
```

要点：

- **推理项回放**：响应的 `reasoning` 输出项进 `content_blocks`（含 `id` / `encrypted_content`），
  `beamai_message:from_response/1` 会保留它，多轮工具调用时适配器原样拼回，推理上下文不丢
- **tool_calls 的 id 是 `call_id`**，回传 `function_call_output` 用的正是它
- **不默认发 temperature / max_output_tokens**：推理模型拒绝 temperature，推理 token 又计入输出上限
- 流式：语义事件（`response.output_text.delta` 等）累加，`response.completed` 携带的完整对象为准；
  流被截断时用已收到的项与 delta 片段重建，`finish_reason` 为 `length_limit`
- `on_llm_new_token` 只投递 `output_text.delta`，推理 / 参数片段不投

### 结构化决策（TypeSafe System One）

决策模型不生成文本：给它一段 `state`（待判断的消息及上下文）和几道带 id 的题，几十毫秒内返回
每道题**带概率**的结构化回答。适合 agent 前置路由（这轮走哪条规则 / 用多强的模型）、HITL 判定、
内容分级等。三种题型：`choice`（多选一）、`noul`（是 / 否）、`score`（有序等级打分）。

```erlang
%% 经 LiteGate 网关问百炼的 decision-model-preview
Config = beamai_decision:create(systemone, #{
    base_url => <<"http://127.0.0.1:4000/v1">>,
    api_key => <<"lgk-...">>,
    model => <<"decision-model-preview">>
}),

Questions = #{
    department => beamai_decision:choice_question(<<"该由哪个部门处理 `message`？"/utf8>>,
                      #{billing => <<"付款、账单、退款"/utf8>>, tech => <<"故障、报错"/utf8>>}),
    escalate   => beamai_decision:noul_question(<<"是否需要转人工？"/utf8>>),
    severity   => beamai_decision:score_question(<<"问题多严重？"/utf8>>,
                      [<<"轻微"/utf8>>, <<"一般"/utf8>>, <<"严重"/utf8>>, <<"紧急"/utf8>>])
},
{ok, Resp} = beamai_decision:decide(Config, <<"账单扣了两次，要退款！"/utf8>>, Questions),
{<<"billing">>, 1.0} = beamai_decision:choice(Resp, department),
0.94 = beamai_decision:probability(Resp, escalate),
2.81 = beamai_decision:score(Resp, severity),          %% 0 ~ N-1 的连续值
beamai_decision:probabilities(Resp, severity),         %% #{<<"0">> => 0.01, ..., <<"3">> => 0.85}

%% 决策支持便捷接口
{ok, #{intent := Intent, confidence := C}} =
    beamai_decision:classify(Config, Text, [<<"写测试"/utf8>>, <<"改界面"/utf8>>], #{min_confidence => 0.6}),
{ok, P} = beamai_decision:judge(Config, Text, <<"这条 `message` 是否包含危险的破坏性操作？"/utf8>>),
{ok, #{level := Level}} = beamai_decision:rate(Config, Text, <<"需要多少推理量？"/utf8>>,
                                               [<<"low">>, <<"medium">>, <<"high">>]).
```

- `classify` 自动追加「都不是」选项，选中它或置信度低于阈值时 `intent` 为 `none`；
  选项内部用 ASCII 的 `i1..iN` 编号，不依赖模型回显中文意图名
- `state` 可给 map，携带 `previous_message_kind` 之类的上下文字段供题干引用
- 题目形状在发请求前校验（`{error, {invalid_question, Id, Reason}}`），重试策略与对话层相同

题目也可以给 `[{Id, Question}]` 列表：回答按题序返回（`ordered_answers/1`）。单题可以被拒答
（`#{type := refused, reason}`，`is_refused/2`），其它题照常。更多访问器：

```erlang
{ok, Resp} = beamai_decision:decide(Config, Text, [{escalate, Q1}, {department, Q2}, {severity, Q3}]),
[{<<"escalate">>, _}, {<<"department">>, _}, {<<"severity">>, _}] = beamai_decision:ordered_answers(Resp),
true = beamai_decision:is_yes(Resp, escalate),                 %% P(是) >= 0.5；is_yes/3 自定阈值
[{<<"billing">>, 0.9}, {<<"tech">>, 0.1}] = beamai_decision:ranked_options(Resp, department),
%% score 题：做决定用 nearest_level（最可能的一级）；expected_level / rounded_level 是期望值
%% 概率 0.5 / 0 / 0.5 时期望值是中间那级，而中间那级概率为 0
Level = beamai_decision:nearest_level(Resp, severity).
```

没有专用决策 API 时可用聊天模型兜底（模型自报概率，未校准；响应 `metadata.calibrated = false`）：

```erlang
Config = beamai_decision:create(chat, #{chat_model => llm_client:create(openai, #{...}),
                                        chat_opts => #{temperature => 0}}).
```

内置用法（都是一次决策调用答完全部文档 / 准则）：

```erlang
{ok, [{Doc, P} | _]} = beamai_decision_uses:rerank(Config, Query, Docs, #{top_k => 5}),
{ok, Kept, Dropped} = beamai_decision_uses:filter(Config, Query, Docs,
                                                  #{checks => [relevance, injection, contradiction]}),
Index = beamai_tool_index:new(beamai_decision_tool_index, Tools, #{decision => Config}),
Judge = beamai_decision_judge:new(Config, [
    {grounded, yes_no, <<"Is every claim supported by the sources?">>, 0.7},
    {helpful, score, <<"How helpful is it?">>, [<<"no">>, <<"partly">>, <<"yes">>], 2}]),
{ok, #{pass := Pass, failed := Failed}} = beamai_decision_judge:evaluate(Judge, Answer),
%% 挂到 agent：最终答案不过评审就带反馈重答，最多 2 次
Filter = beamai_decision_judge:self_refine_filter(Judge, 2).
```

### Anthropic Prompt 缓存（cache_control）

通过 `cache_control` 配置在 system / 工具定义 / 会话历史上注入 `cache_control: ephemeral` 断点，降低重复上下文的费用。

```erlang
LLM = llm_client:create(anthropic, #{
    model => <<"claude-sonnet-4-5-20250929">>,
    api_key => ApiKey,
    %% 策略：none | system_only | tools_only | system_and_tools | conversation
    %%       | full（= system_and_tools + conversation，多轮 Agent 推荐）
    cache_control => system_and_tools
    %% 或带 TTL：#{strategy => system_only, ttl => <<"1h">>}
}).
```

缓存命中统计在 `usage.details`（`cache_creation_input_tokens` / `cache_read_input_tokens`）。

### Anthropic 内置 Web Search

启用服务端内置搜索工具；Claude 自动搜网并在一次调用内生成回答。

```erlang
LLM = llm_client:create(anthropic, #{
    model => <<"claude-sonnet-4-5-20250929">>,
    api_key => ApiKey,
    %% true 或 #{max_uses => N, allowed_domains => [...], blocked_domains => [...]}
    web_search => #{max_uses => 3}
}),
{ok, Resp} = llm_client:chat(LLM, Messages),
%% 搜索结果（title/url/page_age 等）落到 metadata
Results = maps:get(web_search_results, beamai_chat_response:metadata(Resp), []).
```

### Anthropic 引用（Citations）

document 部件设 `citations => true` 后，响应中的引用会汇总到 `metadata.citations`。

```erlang
Citations = maps:get(citations, beamai_chat_response:metadata(Resp), []).
```

### 速率限制响应头

同步与流式调用都会把响应头中的速率限制信息（`anthropic-ratelimit-*` / `x-ratelimit-*` / `retry-after`）解析到 `metadata.rate_limit`。

```erlang
case maps:get(rate_limit, beamai_chat_response:metadata(Resp), undefined) of
    undefined -> ok;
    RL -> io:format("剩余请求数: ~p~n", [maps:get(<<"requests-remaining">>, RL, undefined)])
end.
```

### 自动重试与 Retry-After

`beamai_chat_model:chat/2,3` **内建**按错误分类的退避重试（与 `beamai_embedding` /
`beamai_rerank` 共用 `beamai_llm_retry`）。遇到 429 / 5xx / 网络超时时，若服务端返回
`Retry-After` 头则**按其建议退避**（上限 60s），否则按 `retry_delay * 重试次数` 退避；
4xx 参数错、鉴权失败等语义错误不重试。

参数三级取值——**单次 Opts > provider Config > 框架默认**，`max_retries => 0` 即关闭：

```erlang
%% 这个 provider 一律重试 5 次
LLM = beamai_chat_model:create(anthropic, #{model => M, api_key => Key, max_retries => 5}),

%% 单次调用覆盖（本次不重试）
{ok, Resp} = beamai_chat_model:chat(LLM, Messages, #{max_retries => 0}),

%% 观测每次真实尝试
{ok, Resp2} = beamai_chat_model:chat(LLM, Messages, #{
    on_retry => fun(State) ->
        io:format("第 ~p 次重试，延迟 ~pms：~p~n",
                  [maps:get(attempt, State), maps:get(delay, State), maps:get(error, State)])
    end
}).
```

**位置很关键**：重试在 provider 调用内部，也就是整个 filter 栈**之下**。filter 看到的是
「一次逻辑调用」，重试重入碰不到任何 filter——`around_chat` 上的记忆/记账因此每轮只跑
一次。反过来，filter 也**看不到**单次尝试，要观测就用 `on_retry`。

**流式路径不重试**：token 已投递给 sink，重跑会让下游看到重复内容；要容错请在 turn 层
重跑整轮。

### 统一错误结构（beamai_llm_error）

把各 Provider 杂乱的错误归一化，便于上层一致判断类型 / 是否可重试 / 建议退避。各 Provider 仍返回原 legacy 错误元组，按需调用归一化：

```erlang
case llm_client:chat(LLM, Messages) of
    {ok, Resp} -> ...;
    {error, Reason} ->
        Err = beamai_llm_error:from_reason(Reason, anthropic),
        case beamai_llm_error:type(Err) of
            rate_limit -> %% 限流，可重试
                RetryMs = beamai_llm_error:retry_after_ms(Err);
            auth       -> %% 鉴权失败（API key 等），不可重试
                io:format("~ts~n", [beamai_llm_error:message(Err)]);
            _          -> ...
        end
end.
```

错误类型 `type`：`rate_limit | server_error | client_error | auth | timeout | network | invalid_response | api_error | unknown`。访问器：`type/1`、`status/1`、`message/1`、`provider/1`、`retryable/1`、`retry_after_ms/1`、`raw/1`。

## 环境变量

| 变量名 | 说明 |
|--------|------|
| `OPENAI_API_KEY` | OpenAI API 密钥 |
| `ANTHROPIC_API_KEY` | Anthropic API 密钥 |
| `DEEPSEEK_API_KEY` | DeepSeek API 密钥 |
| `ZHIPU_API_KEY` | 智谱 AI API 密钥 |
| `DASHSCOPE_API_KEY` | 阿里云百炼 API 密钥 (DashScope) |
| `OLLAMA_BASE_URL` | Ollama 服务地址（默认 http://localhost:11434） |

## Provider 技术细节

### DeepSeek (OpenAI 兼容 API)

DeepSeek API 完全兼容 OpenAI API 格式，使用相同的请求/响应结构。

**API 端点：**
- 默认地址：`https://api.deepseek.com`
- 聊天接口：`/chat/completions`

**请求格式：**
```json
{
  "model": "deepseek-chat",
  "messages": [...],
  "max_tokens": 4096,
  "temperature": 1.0,
  "tools": [...],
  "stream": false
}
```

**响应格式：**
```json
{
  "id": "xxx",
  "object": "chat.completion",
  "model": "deepseek-chat",
  "choices": [{
    "index": 0,
    "message": {
      "role": "assistant",
      "content": "...",
      "tool_calls": [...]
    },
    "finish_reason": "stop"
  }],
  "usage": {
    "prompt_tokens": 10,
    "completion_tokens": 20,
    "total_tokens": 30
  }
}
```

### 阿里云百炼 (DashScope 原生 API)

**请求格式：**
```json
{
  "model": "qwen-plus",
  "input": {
    "messages": [...]
  },
  "parameters": {
    "result_format": "message",
    "max_tokens": 4096,
    "temperature": 0.7
  }
}
```

**响应格式：**
```json
{
  "output": {
    "choices": [{
      "message": {
        "role": "assistant",
        "content": "...",
        "tool_calls": [...]
      },
      "finish_reason": "stop"
    }]
  },
  "usage": {
    "input_tokens": 26,
    "output_tokens": 66,
    "total_tokens": 92
  },
  "request_id": "xxx"
}
```

**流式输出：**
- 请求头：`X-DashScope-SSE: enable`
- 参数：`parameters.incremental_output: true`

## 架构说明

### Provider 公共模块 (beamai_llm_provider_common)

所有 Provider 共享的通用函数已抽取到 `beamai_llm_provider_common` 模块：

```erlang
%% URL 构建
beamai_llm_provider_common:build_url(Config, DefaultEndpoint, DefaultBaseUrl) -> URL.

%% Bearer 认证头
beamai_llm_provider_common:build_bearer_auth_headers(Config) -> Headers.

%% 可选参数处理
beamai_llm_provider_common:maybe_add_stream(Body, Request) -> NewBody.
beamai_llm_provider_common:maybe_add_tools(Body, Request) -> NewBody.
beamai_llm_provider_common:maybe_add_tool_choice(Body, Request) -> NewBody.
beamai_llm_provider_common:maybe_add_top_p(Body, Request) -> NewBody.
beamai_llm_provider_common:maybe_add_params(Body, Source, Specs) -> NewBody.

%% OpenAI 格式事件累加（流式响应）
%% 支持 content / reasoning_content / 分片 tool_calls / usage 累加
beamai_llm_provider_common:accumulate_openai_event(Event, Acc) -> NewAcc.
beamai_llm_provider_common:finalize_openai_stream(Acc, Provider) -> {ok, Response}.

%% Anthropic 格式事件累加（流式响应）
%% 支持 message_start / content_block_* / message_delta 事件流，
%% 包括 tool_use 块的 input_json_delta 拼接和 thinking 块累加
beamai_llm_provider_common:accumulate_anthropic_event(Event, Acc) -> NewAcc.
beamai_llm_provider_common:finalize_anthropic_stream(Acc) -> {ok, Response}.

%% 工具调用解析
beamai_llm_provider_common:parse_tool_calls(Message) -> [ToolCall].
beamai_llm_provider_common:parse_single_tool_call(Call) -> ToolCall.

%% 使用统计解析
beamai_llm_provider_common:parse_usage(Usage) -> #{prompt_tokens, completion_tokens, total_tokens}.

%% 响应头：速率限制与 Retry-After（用作 on_headers 处理器 / 重试退避）
beamai_llm_provider_common:rate_limit_metadata(Headers) -> #{rate_limit => map()} | #{}.
beamai_llm_provider_common:retry_after_ms(Headers) -> non_neg_integer() | undefined.
```

### LLM 响应结构 (beamai_chat_response)

> **注意**: `beamai_chat_response` 模块已移至 `beamai_core`，作为核心数据结构被 ChatClient 层消费。

统一的 LLM 响应结构，抽象不同 Provider 的响应差异：

```erlang
%% 通过 Parser 函数解析响应（由 beamai_llm_http_client 内部使用）
beamai_llm_response_parser:parser_openai()      %% OpenAI 格式
beamai_llm_response_parser:parser_anthropic()   %% Anthropic 格式
beamai_llm_response_parser:parser_deepseek()    %% DeepSeek 格式（含 reasoning_content）
beamai_llm_response_parser:parser_dashscope()   %% 阿里云百炼 DashScope 格式
beamai_llm_response_parser:parser_ollama()      %% Ollama 格式
beamai_llm_response_parser:parser_zhipu()       %% 智谱特定格式（含 reasoning_content）

%% 统一访问接口
Content = beamai_chat_response:content(Response),
ToolCalls = beamai_chat_response:tool_calls(Response),
HasTools = beamai_chat_response:has_tool_calls(Response),
Usage = beamai_chat_response:usage(Response),

%% 标准化响应格式
#{
    id => binary(),              %% 请求 ID
    model => binary(),           %% 模型名称
    provider => atom(),          %% Provider 类型
    content => binary() | null,  %% 响应内容
    content_blocks => [map()],   %% 结构化内容块（text/tool_use/thinking 等）
    tool_calls => [map()],       %% 工具调用列表
    finish_reason => atom(),     %% 结束原因
    usage => #{..., details => #{...}},  %% Token 统计（details 含缓存命中等）
    metadata => #{...},          %% Provider 特有信息（见下）
    raw => map()                 %% 原始响应
}
```

**`metadata` 中可能出现的键（按能力）：**

| 键 | 来源 | 说明 |
|----|------|------|
| `reasoning_content` | deepseek-reasoner / GLM | 思维链内容（也可用 `beamai_chat_response:reasoning_content/1` 访问） |
| `rate_limit` | 同步/流式响应头 | `#{<<"requests-remaining">> => ..., ...}` |
| `citations` | Anthropic | 引用列表 |
| `web_search_results` | Anthropic Web Search | 搜索结果（title/url/page_age 等） |

## 依赖

- beamai_core
- OTP 内置 `json` 模块 - JSON 编解码（需 OTP 27+）

HTTP 请求经 beamai_core 的 `beamai_http` 抽象层发出，不直接依赖具体客户端。

## 许可证

Apache-2.0
