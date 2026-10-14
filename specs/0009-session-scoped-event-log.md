# 009: Session-Scoped Event Log Spec

Status: implemented

## Overview

一个 119MB 的全局文本文件,其中 106.6MB —— 90% —— 是同一段对话的 77 份副本,每份
1.4MB。这不是日志写多了,是日志没有形状:所有会话往同一个文件追加自由文本,没有
轮转,没有分片,没有 schema,诊断信息和对话内容混在一起,写完就再也查不回来。

但要先把话说准:**che 并不是没有 per-session 存储。**
`~/.che/sessions/<id>.jsonl` 早就是分会话的、带类型的 JSONL。真正缺的是另一半 ——
一份**按会话记录的事件流**。`~/.che/chat.log` 一直在试图充当那一半,而它是用
`che-log` 这个自由格式的字符串接口写的,所以它注定只能被人眼读一次,不能被程序查。

这份 spec 要做的事,不是发明一套记录格式,而是**把已经存在的事件流落到盘上**。
`che-agent--emit` 已经是所有事件的唯一出口,十五种事件类型全从那里过。它现在只喂
给 UI 一个回调,UI 认识八种,剩下七种落进一个 `cond` 的兜底分支——而那个兜底分支就是
上面那 106.6MB 的来源,因为每个事件都挂着 `:run`,`:run` 里是整个会话。

## Division Of Responsibility

三种东西必须分成三个流。它们的读者不同、生命周期不同、容量纪律不同,混在一起就是
现在这个局面。

- **context —— 模型续跑用的上下文。** 已存在,`~/.che/sessions/<id>.jsonl`。
  只装会进下一次请求的东西:角色、最终内容、工具调用与结果、压缩检查点。它的读者
  是请求构造器。判断标准:**如果它不会被送回模型,它就不属于这里。**
- **wire —— UI 与回放用的事件流。** 本 spec 新增,按会话落盘。装会话真实发生过的
  过程:每一步的开始与结束、思考、流式片段的边界、工具调用的每个阶段、运行中输入的
  纳入、压缩、取消、错误、每段耗时与 token 用量。它的读者是"这次到底发生了什么"
  这个问题——事后重放、事后归因。判断标准:**如果重放这次会话需要它,它属于这里。**
- **diagnostics —— 程序自身的诊断。** 已存在,`~/.che/chat.log`,但要收窄。装程序
  自己的健康状况:加载、配置解析、外部命令、异常栈。它的读者是修 bug 的人。判断
  标准:**如果它讲的是程序而不是对话,它属于这里。**

由此得到一条贯穿全文的硬约束:**wire 里不许出现无界载荷。** 上面那 1.4MB 的教训是
结构性的,不是手误——`%S` 打一个挂着 `:run` 的事件,打出来的是整个会话。wire 记录
只写标量、标识符和有界摘要;真正的内容已经在 context 里了,wire 引用它,不复制它。

终止事实归属于原 Session/Run/请求，不归属于 buffer。关闭或切换界面不取消结束记录的
异步提交；提交确认后原会话仍可重放终止行、原因和 turn/step。请求诊断按原 request ID
结束。界面清理只操作仍属于原 Session 和请求的 buffer，不能清空后续请求或其他会话的
句柄。捕获原请求时间用于结束记录；当前可见 buffer 的计时不能代替它。

## Current Status

`session_log` performs transcript-only queries in an owned asynchronous child.
It scans a captured file-size boundary in bounded chunks, skips state/header
payloads and decodes only message records through the canonical message codec.
It never restores Tasks, Runs or recovery state and never writes the Session.
Filters and chronological last-N grouping retain their existing semantics;
plain provider role names such as `assistant` map to message-role keywords.
Partial final records are ignored as uncommitted input. A record exceeding the
query decoder bound fails explicitly rather than returning fabricated matches.
Changed file identity, size or modification time during the scan causes refusal;
the query never combines records from concurrently replaced file generations.
The parent remains responsive and owns cancellation/timeout/result-size limits.
This query projection is not the full owned restoration reader in Spec068.
Records missing producer turn/category/step classification appear in a separate
explicitly unclassified diagnostic section. No turn is inferred and grouped
transcript rendering continues to reject incomplete records. Historical files
are not rewritten to conceal producer defects.

已经存在,并且是对的:

- **分会话的 context 存储。** `~/.che/sessions/<id>.jsonl`,记录分
  `header` / `state` / `message` 三种,`message` 上带 `metadata`,里面已经有
  `:turn` / `:step` / `:category` / `:reasoning`。今晚写入的时间戳是正确的
  (`2026-08-27T01:58:25`);更早的文件里有 1970 的,是旧版本留下的历史数据
- **对 transcript 的查询层。** `lisp/core/che-session-log.el` 已经能按 turn、
  category、work、时间把一个 run 自己的 transcript 过滤回来
- **单一的事件出口。** `che-agent--emit`(`lisp/agent/che-agent-loop.el:35`)
  给每个事件挂上 `:type` / `:step` / `:run`,十五种类型全从这里过:
  `agent-start` `context-transformed` `turn-start` `stream-chunk`
  `stream-reasoning` `stream-result` `tool-batch-start` `tool-event`
  `tool-batch-end` `message-appended` `truncated` `response` `followup`
  `incorporation-admitted` `incorporation-applied` `run-stage-changed`
  `run-stage-invalid` `agent-end`
- **分段计时。** `che-log-timing-*`(`lisp/core/che-log.el`)已经能按阶段打点
  并归因 GC,产出的 `[TIMING]` 行是这套东西里信息密度最高的一行

确认的缺口:

- **事件流不落盘。** 唯一的消费者是 UI 的那个回调。UI 没认的七种类型
  (`agent-start` `context-transformed` `turn-start` `stream-result`
  `tool-batch-start` `tool-batch-end` `incorporation-admitted`)既不显示也不记录,只在兜底分支
  里被打印一次就消失。会话结束后,"第 2 个 Step 是由纳入输入触发的""厂商首字节等了
  38 秒"这类事实无法复原
- **诊断日志没有容量纪律。** `che-log.el` 里没有任何 rotate / max-size /
  truncate。119MB 是攒了几个月的结果,不是峰值
- **诊断日志不分会话。** 所有会话写同一个文件,没有 session_id 字段,所以无法回答
  "这个会话发生过什么"——只能按时间戳靠人眼在几十万行里对齐
- **token 用量没有落点。** 现在只有 `che-context-budget` 的内部估算,请求真实
  消耗多少、缓存命中多少,没有任何地方记录
- **`[TIMING]` 与它描述的会话没有关联。** 那一行不带 session_id 也不带 turn,
  所以它只能被当场读,不能被聚合

## 参考实现

四个工具的做法(实测于本机),取其共识而非其细节。

| | 分会话键 | 事件流 | 上下文流 | 诊断 | 容量纪律 |
| --- | --- | --- | --- | --- | --- |
| Cursor | 路径 slug + uuid | JSONL,`role`/`message` + `turn_ended` | 另有 SQLite blob | 独立 `.log` / DB | 只有清理标记 |
| structured | 日期树 + uuid | JSONL rollout,统一信封 `{timestamp, ordinal, type, payload}` | 同一份 rollout + SQLite 投影 | 独立 SQLite | **无上限,实测 2.7GB** |
| Kimi | md5(工作目录) + uuid | `wire.jsonl` | `context.jsonl`,压缩后归档为 `context_N.jsonl` | 独立按日轮转 `.log` | wire 无上限,context 压缩 |
| app-bridge | RuntimeSession id | notebook `entries.jsonl` | 会话控制面 `session.json` | 独立 `logs/` 与 audit | **显式上限**:保留 8 次调用 / 64MiB |

四家的共识,也是本 spec 直接采纳的部分:

1. **append-only JSONL** 作为持久事件流。不用 SQLite:Emacs 里没有随手可用的
   sqlite 依赖,而追加一行 JSON 是 `write-region` 一次调用
2. **统一信封 + 类型化载荷。** structured 的
   `{timestamp, ordinal, type, payload}` 是最干净的形状,它让"加一种事件"不需要改
   读取方
3. **两级键:工作区身份 × 会话身份。** che 已有会话 id,沿用
4. **软索引另存。** 列会话不该靠遍历大文件
5. **诊断与 transcript 分开**,四家都这么做
6. **压缩是一条被记录的事件,不是对文件的静默改写。** structured 的 `compacted`、
   Kimi 的 `Compaction*` 都是这么做的。che 现在的压缩会重写整个会话文件,
   这一点要改

两个明确不采纳的:

- **structured 的无上限。** 2.7GB 的 rollout 证明"文件不会自己变小"。容量纪律必须在
  设计里,不能靠期望
- **Cursor 把工具结果从 transcript 里省掉。** 我们的 context 需要它——它就是要送回
  模型的东西

一个必须对齐的:che 活在 app-bridge 的仓库里,所以字段名跟 app-bridge 的 notebook
对齐(`kind` / `turn_id` / `timestamp_ms` / `seq`),而不是再造第三套账本。

## Requirements

### 1. wire 流

**1.1** 每个会话有且仅有一份 wire 文件:`~/.che/sessions/wire/<id>.jsonl`。

放在**独立子目录**而不是与 context 文件同目录并列命名。原本设计的
`<id>.wire.jsonl` 在施工时被 `che-session-list` 否掉了:它按 `*.jsonl` 通配、取
`file-name-base` 当 session id,所以同目录下的任何 `.jsonl` 都会在每次列会话时被当作
会话交给 `che-session-load`。子目录让这件事在结构上不可能发生,而不是靠一条要维护的
过滤规则。索引文件同理放在会话目录**之外**(`~/.che/index.jsonl`),否则重建索引的那
一次遍历会把索引本身当成会话读进来。

**1.1a** 追加用 `write-region ... t`,不用 context 流的「整份复制再改名」。
`che-session--atomic-append-jsonl` 每追加一条就把整个文件复制一遍,是 O(记录数²);
context 流每轮追加几条还能忍,事件流一轮就有几十条,不能走同一条路。

**1.2** 每条记录是一行 JSON,信封固定为
`{"schema_version":1,"seq":N,"timestamp_ms":T,"session_id":S,"kind":K,"payload":{…}}`。
`seq` 在会话内单调递增,`kind` 是事件类型的名字。读取方遇到不认识的 `kind` 必须
跳过而不是报错——这是"加一种事件不改读取方"的前提。

**1.3** wire 由 `che-agent--emit` 的一个订阅者写入,不是由 UI 写入。理由:UI 只认
八种类型,而缺的正是它不认的那七种;把落盘挂在 UI 上,等于把记录能力绑在显示能力上。

**1.4** `che-agent--emit` 实际发出的全部事件类型必须落盘,一种不漏。事件总数由测试
从代码读取并与投影分支比较,不得在 spec 或测试里维护一份会过期的手写计数。新增事件
类型时必须同时给出它的 payload 形状,由测试断言覆盖率——**没有兜底分支**,因为兜底
分支就是这次事故的成因。

**1.4a** 投影函数对任何形状的事件都必须是全函数,包括 run 为空、字段缺失的事件。
观察者一旦有能力抛错,就有能力把一次本来跑得通的 run 变成一次「被观察时失败」的 run。

**1.5** payload 只许出现标量、标识符和有界摘要。`:run`、buffer、process、
session 结构体一律不得序列化。大内容(消息正文、工具结果)以 context 里的
`message_id` / `tool_call_id` 引用,不复制。这条要由测试直接断言,而不是靠 review。

**1.6** 每条 `turn-start` 与其后的事件共享 `turn_id`,使一次 Input 和它引发的所有 Step
可以被聚合。当前 Run 纳入的消息必须带上接收它的 `turn_id`、`step`、源 Run、admission
时的 Run Stage 与完整 Incorporation Point；Successor Run 纳入还必须关联后继 Run ID。

### 2. 过程事实

**2.1** `incorporation-admitted` 记录每条 Input 的 `message_id`、源 Run、admission 时的
Run Stage 与 Incorporation Point。`incorporation-applied` 记录实际进入的 Run、Step 与顺序；
`run-stage-changed` 记录模型声明及 replay 状态。这是"为什么这个 Run 增加了 Step"或
"为什么输入延迟到 Successor Run"的可回溯依据。

**2.2** 请求的时间事实落到 wire:发出时刻、首字节时刻、结束时刻。首字节延迟是
厂商侧成本,和本地耗时必须能分开看——实测有 38–53 秒的首字节,而这在现在的日志里
只能靠两行的时间戳相减手算。

施工结论:信封自带 `timestamp_ms`,所以 `turn-start` 与该轮第一条 `stream-chunk` 的时间
差**就是**首字节延迟,不需要再单独埋一个字段。这条因此按「由信封时间戳可导出」满足,
不新增计时管线。

**2.3** `che-log-timing-*` 产出的分段计时以一条 wire 记录落盘,带
`session_id` 与 `turn_id`,而不只是打一行文本。GC 归因一并保留。

**2.4** token 用量落盘:每次请求的输入、输出、缓存命中(厂商返回什么就记什么),
以及本地预算估算值。两者并存是有意的——它们不一致的时候,那本身就是要查的 bug。

**2.4a** 每次真实模型请求在 transport 启动后记录 `model-request-started`，payload 至少
包含实际 `provider`、具体 `model` 和 `request_id`。该记录来自模型 runtime 实际发出的
started event，不得由 campaign 描述、UI 选择或 readiness 请求代替。它是判断一次 Run
是否发生模型身份漂移的事实来源。

**本条未实现,已确认是缺口而不是遗漏。** 施工时核实:厂商返回的 `usage` 目前在整个
代码库里没有任何一处被读取。OpenAI 兼容的流式接口默认不返回 usage,要在请求里带
`stream_options.include_usage`,各厂商的字段名与返回时机又不一致——这是一条独立的传输层
改动,不该塞进这次落盘的施工里。落盘侧已经就位:`usage` 一旦被解析出来,记一条
`kind:"usage"` 即可,不需要再改本流的任何结构。

**2.5** 压缩记录为事件,payload 记录压缩前后的消息数与估算 token 数。context 文件
的重写必须可以从 wire 复原出"何时压缩、压掉了什么"。

### 3. 容量纪律

**3.1** wire 文件有字节上限(默认 32MiB,可配置)。超限时归档为
`<id>.wire.<n>.jsonl` 并新开一份,不截断、不静默丢弃。归档动作本身记一条事件。

**3.2** 诊断日志按日轮转,并有总量上限;超限时删最旧的。默认值要能在长期使用下
把总量压在百 MB 量级以内——现在是 119MB 且只会涨。

**3.3** 单条 wire 记录有字节上限(默认 64KiB)。超限的 payload 截断并标记
`"truncated":true`。这是 1.5 的兜底:即使有人往 payload 里塞了不该塞的东西,
也不会再出现 1.4MB 一条。

### 4. 诊断日志收窄

**4.1** `che-log` 的调用点分流:讲对话过程的改走 wire,讲程序健康的留在诊断。

**4.2** 诊断日志里的量必须是上线的量。`[BUILD-REQUEST]` 现在报"51k chars",那是
**只统计了消息正文**;同一次请求实际上线 325KB,差六倍。差额是工具结果和工具
schema,而它们恰恰是首字节延迟的主要来源,所以这个口径必须改成上线字节数,并把
差额的构成分开报。

**4.3** 日志参数的求值必须和日志开关一起被短路。`che-log` 本身有
`che-log-enabled` 前置判断,但**参数在进入它之前就已经求值完了**——
`che-llm--message-shape` 要遍历全部消息,`che-ui--event-payload-keys` 要走一遍
plist,关掉日志也照付。凡是参数本身有计算量的调用点,要么改成宏形式延迟求值,
要么把计算挪进被判断的一侧。

施工选择:把 `che-log` 本身改成宏,展开成
`(when che-log-enabled (che-log--write …))`,一次性覆盖全部调用点,而不是逐个改。
前提是仓库不带 `.elc`、且没有任何地方把 `che-log` 当函数值传递(施工前核实过,只有两处
`funcall 'che-log`,都是本次新写的,已改回直接调用)。

### 5. 索引

**5.1** 一份软索引记录每个会话的 id、标题、模型、创建与更新时刻、轮次数、wire 与
context 的字节数。列会话只读索引,不遍历会话文件。

**5.2** 索引可以从会话文件重建。索引丢失或损坏不构成数据丢失——它是投影,不是
事实来源。

### 6. 自动标题状态持久化

自动标题的 requesting、failed、complete 状态、尝试次数与请求时刻是 Session
状态，不是消息。已有会话文件必须通过统一状态追加写入器保存这些变化，保留之前的
所有字节，不得重新编码或改写历史消息。缺失会话文件仍由写入器执行首次完整保存。
请求先保存 requesting 状态再异步分发；回调保存结果，失败不能影响 Agent 终态。
重启以最后一条完整状态恢复重试上限、请求时刻与命名决策；手工命名继续阻止迟到
回调覆盖。这个边界减少历史规模的同步工作，并不声称状态编码和写盘已异步化。

## 非目标

- **不做 SQLite。** 追加一行 JSON 就够,引依赖不值得
- **不做跨会话的全局搜索。** 那是索引之上的一层,等真的需要再说
- **不把 wire 当成 context 的替代品。** 两者会有重叠字段,这是有意的:一个要能
  重放,一个要能续跑,压缩会让它们分叉,而分叉本身就是要记录的事实
- **不在这份 spec 里做 UI。** 那七种事件该怎么显示在状态栏,是 004 的范围;这里
  只保证它们被记下来

## 验收

- 一次带工具调用、带运行中纳入、带压缩、带取消的会话跑完后,只读 wire 文件就能
  复原:有多少 Input、Run 和 Step、每个 Step 为什么继续、工具跑了什么、首字节等了多久、
  压缩发生在哪里、token 花了多少
- 代码实际发出的每一种事件类型都有投影测试,且断言 payload 里没有 `:run`
- 一次两轮 Agent Run 产生两条 `model-request-started`，每条都带实际 provider、具体
  model 与 request id
- 一条 wire 记录的字节数上限被测试覆盖:构造一个超限 payload,断言它被截断并标记
- 关掉诊断日志后,发送路径上不产生任何日志相关的开销,包括参数求值(可由分配
  计数断言:同一次发送在开关两侧的分配差应当只剩写盘那部分)
- 索引删掉后能从会话文件重建,重建结果与删除前一致
- 诊断日志在一次典型会话后的增量,由测试给出一个具体的字节上界


## Ordered Asynchronous Write Successor

Spec 059 (`0059-ordered-asynchronous-session-persistence.md`) defines the accepted
replacement write owner, commit acknowledgement and full-result descriptor
contract. Production activation is pending and must jointly replace all writers,
event/continuation ordering, restart and viewer/export/retention surfaces. This
Spec's implemented status describes the current runtime, not completed Spec 059
acceptance. No timer-based fire-and-forget persistence, guessed inline/reference
formats, integrity bypass or deletion of useful pending work is authorized.
