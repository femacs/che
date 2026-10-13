# 057 — Provider 协议、兼容接口与会话字段

Status: implemented (2026-09-25; 三条线协议、兼容 provider 注册、请求信封与会话字段分层按本文；052 继续拥有 URL 分类、header 归属和 custom-gateway 服务策略)

## 目的

一次模型调用同时经过两层决定：请求怎么变成某家服务能收的 JSON，以及哪些会话事实放进哪一段文本。两层分开写就会在 review 时各说各的。本文是这两层的合同。052 继续规定信封只准备一次、服务路由和 custom-gateway 的 URL 分类；本文规定线协议、兼容接口、抽象边界，以及 system / user 里字段的位置。

## 线协议

代码里的协议身份是 provider plist 的 `:protocol` 符号，由 `che-llm-provider-protocol` 读出，写进请求信封。活着的符号只有三个：

| 符号 | 官方接口 | 请求体里 system 的位置 | tools 的位置 |
| --- | --- | --- | --- |
| `openai` | OpenAI Chat Completions：`POST {base}/chat/completions`，body 为 `model`、`messages`、`stream`，可选 `max_tokens`、`temperature`、`top_p`、penalty、`reasoning_effort`、`thinking`、`tools`、`tool_choice` | `messages` 里 `role: system` 的条目，保持调用方给出的顺序 | body 的 `tools`，OpenAI function 形状 |
| `anthropic` | Anthropic Messages：`POST {base}/v1/messages`，body 为 `model`、`messages`、`max_tokens`、`stream` | 全部 `:system` 消息抽成顶层 `system` 字符串，块与块之间用空行拼接；`messages` 里只留 user / assistant / tool | body 的 `tools`，由 OpenAI function 形状转换成 Anthropic `name` / `description` / `input_schema` |
| `gemini` | Gemini `generateContent`：URL 由 provider 的 `:request-url-fn` 生成 | 全部 `:system` 消息抽成 `systemInstruction.parts[0].text`，块与块之间用空行拼接 | 本协议的请求构造不附带 tools |

052 信封条文里的 `openai-chat-completions` 与 `anthropic-messages` 是这两家接口的名字。运行时不使用这两个字符串。Gemini 是第三条线，052 没有命名它。

三条线共用同一份 `che-message` 列表。转换发生在各协议的请求函数里，不在会话存储里：

- `openai`：`che-llm--format-messages`。丢掉空的 assistant 消息，保留 `tool_call_id`，assistant 的工具调用写成 provider `tool_calls`。
- `anthropic`：`che-llm-claude--build-request`。`max_tokens` 必须是正整数，否则拒绝构造。
- `gemini`：`che-llm-gemini--build-request`。system 消息不得带附件。生成参数进 `generationConfig`，`reasoning-effort` 写成 `thinkingConfig.thinkingLevel`。

因此字段顺序在进入协议转换之前就已经定了。Anthropic 和 Gemini 会把多条 system 收成一块，收的时候保持原顺序并用空行隔开。OpenAI 保持多条 system。前缀缓存从请求开头比对，所以慢变的块必须排在快变的块前面；把标题放在人设前面，会让后面整段规则在改名时一起失效。

## 兼容接口

兼容不是第四条线。兼容 provider 注册到上面三个符号之一，换的是 host、路径、密钥和模型表。

OpenAI Chat Completions 兼容，`:protocol 'openai`，工厂是 `che-llm-register-openai-compatible-provider`：

| provider | 基址 |
| --- | --- |
| `openai` | `https://api.openai.com/v1` |
| `kimi` | `https://api.moonshot.cn/v1` |
| `kimi-code` | `https://api.kimi.com/coding/v1` |
| `deepseek` | `https://api.deepseek.com/v1` |
| `deepseek-intl` | `https://api.deepseek.com/v1` |
| `qwen` | `https://dashscope.aliyuncs.com/compatible-mode/v1` |
| `grok` | `https://api.x.ai/v1` |
| `mistral` | `https://api.mistral.ai/v1` |
| `glm` | `https://open.bigmodel.cn/api/paas/v4` |
| `doubao` | `https://ark.cn-beijing.volces.com/api/v3` |
| `hunyuan` | `https://api.hunyuan.cloud.tencent.com/v1` |
| `minimax` | `https://api.minimax.chat/v1` |
| `ollama` | 配置的 origin 加 `/v1`，`:auth-required nil` |
| `custom-gateway` | `https://custom-gateway.ai/zen/go/v1` |

Anthropic Messages 兼容，`:protocol 'anthropic`，工厂是 `che-llm-register-anthropic-compatible-provider`：

| provider | 基址 |
| --- | --- |
| `claude` | `https://api.anthropic.com` |
| `deepseek-anthropic` | `https://api.deepseek.com/anthropic` |
| `deepseek-intl-anthropic` | `https://api.deepseek.com/anthropic` |
| `custom-gateway-anthropic` | `https://custom-gateway.ai/zen/go` |

同一 vendor 同时有两条线时，菜单里的默认入口是 `openai` 那条。另一条仍可用名字选中。`deepseek` 与 `deepseek-anthropic`、`deepseek-intl` 与 `deepseek-intl-anthropic`、`custom-gateway` 与 `custom-gateway-anthropic` 都是这个关系。国际站与官方站是两个 vendor、两套密钥，不共用菜单槽。

Gemini 只有 `gemini`，`:protocol 'gemini`，基址 `https://generativelanguage.googleapis.com`。没有 OpenAI 兼容别名。

custom-gateway 的 `/responses` 路径没有适配器。服务端策略、`x-custom-gateway-*` header 和模型分流仍由 052 与 `che-llm-custom-gateway.el` 拥有。本文不改那份合同。

## 抽象层

一次调用从内到外是五层。内层不知道 URL，外层不改会话字段。

1. 会话消息。`che-message` 是唯一的内部形状。role 为 `:system`、`:user`、`:assistant`、`:tool`。工具决策段落、会话身份、逐步事实都先变成这种消息，再交给协议层。
2. 请求选项。`:model`、`:stream`、`:max-tokens`、`:temperature`、`:tools`、`:reasoning-effort`、`:thinking` 由 agent 循环按当前模型和 `che-agent-native-tools` 填好。native tools 打开时，schema 走 `:tools`，不写进 system 正文。
3. 协议序列化。`:request-fn` 把消息和选项变成该线的 plist。缺省的 OpenAI 兼容路径是 `che-llm-build-openai-compatible-request`。
4. 信封。`che-llm-request-build-envelope` 在建连之前收齐 provider、model、protocol、最终 URL、方法、header、body 字节、超时和请求身份。信封不进会话存档。body 只编码一次。
5. 服务路由。URL 冻结之后，`che-llm-provider-router` 只允许补服务自己的 header 和策略。`Content-Type` 与 `User-Agent` 归 core。`Authorization`、`x-api-key`、`anthropic-version` 归 auth。custom-gateway 的 `x-custom-gateway-*` 归该服务。

传输只发送信封。重试和流重连保持同一个具体 provider、模型和协议。

## 会话字段

system 与 user 的分工不变。user 只放用户这一轮的话。会话标题、路径、规则、工具说明都不进 user。

前缀缓存从请求开头比对。一段会变的字段不得放在一大段稳定正文前面。家目录作为工作目录不是缺陷。常驻规则长也不是缺陷：这是面向项目的助手，效果优先于省 token。可以去掉的只有重复副本。

一条 user 轮次的模型请求按这个顺序组装：

1. 跨会话稳定的 system。人设、工具认知、回复语言、Markdown 格式、步数上限的说明、上下文预算政策、工具决策段落。工具认知是工作方式：难度不构成缩小结果的理由，证据足够就自行决定并用否决形式汇报，只有方向未定或不可撤回才先问，工作量用任务画像而不是人类工时。决策段落保留 `apply_patch` 与 `files_write` 这类判断，因为 schema 里没有。`che-agent-native-tools` 非 nil 时不写 “Available tools” 目录：名字、描述和参数已经在 `tools` 里，目录是第二份。此时规则改口为只使用 provider 工具列表里的名字和 schema 里的参数名。native tools 关闭时保留完整 MDP 目录，否则没有工具 API 的模型看不到参数名。MDP 形状说明两条路都保留。
2. 同一次 run 内稳定、但短的 system 尾。Run Stage 说明由 kernel 插在规则之后、会话身份之前。正文不写当前 stage 的值。
3. 会话稳定的 system。会话 id、transcript 路径、scratch 路径、目录范围。不含显示名、开始时间、模型 id。改名、改模型不得让这段前面的规则失效。
4. 会变、但不是逐步事实的 system 尾。长期记忆、笔记索引、知识索引。它们排在会话身份之后，一次记忆更新只让尾部失效。
5. 逐步事实，单独一条 system。`che-session-runtime-context-fragment` 已经携带显示名、轮次、步、阶段、revision、队列、模型和目录。标题只出现在这里。
6. 历史，然后是本轮 user。

`che-tool-caller-build-system-prompt` 负责 1、3、4，以及调用方传入的第 2 段。agent 循环把 Run Stage 说明作为这段传入，不再把它接到整段 prompt 最后。逐步事实仍由 `che-agent--insert-context-messages` 插在开头的 system 之后。

显示名继续可以出现在逐步事实里。`che-session-log-self-description` 的完整形和简短形都只报 id 和路径。

## 验收

- 三条协议的请求函数保持上表的 system 位置和 tools 位置。
- 新增兼容 host 必须注册到 `openai`、`anthropic`、`gemini` 之一，并写进上表。
- native tools 打开时，system 正文不含 `Available tools:`，仍含工具决策段落和 Run Stage 说明。
- native tools 关闭时，system 正文含已启用工具的参数名。
- 同一条 system 合同里，人设和规则先于会话 id；会话 id 先于记忆索引；显示名、开始时间不在会话身份段。
- user 消息不因本设计加入会话字段。

OpenAI-compatible requests omit `max_tokens` when neither request options nor
provider configuration specifies an output limit. Absence must not become JSON
null. Explicit limits and provider defaults remain numeric and unchanged.
