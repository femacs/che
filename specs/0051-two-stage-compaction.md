# 051 — Two-Stage Compaction And The Contracts Around It

状态: implemented（生效 2026-09-16；本文所载决定由维护者授权的设计方作出，代码、测试、文档已同步）

## 1. 两个机制

**阈值处（turn 之间）**：越过 `che-context-compact-at-ratio` 时，用会话自己的模型
对被丢弃的那段对话写摘要。给模型的是**真实消息**（装不下则降级为确定性 digest），
上一份摘要以 `<previous-summary>` 原样传入，段落表固定为
`che-context-summary-sections`。摘要请求本身也受窗口约束
（`che-context-summarization-input-max-ratio`），失败只是退回 digest，不影响这一轮。

**溢出之后（请求已被拒）**：provider 什么都没执行，所以这一轮可救。顺序是
"先粗压（digest，落库）→ 把被丢弃的对话 dump 到会话 scratch → 用只读工具读 dump
写精确摘要 → 同一轮重试一次"。每次 run 只恢复一次；再被拒就带着 provider 原文失败。

阈值摘要通过统一的异步模型事件请求运行，模型选择使用会话自己的模型名；
未指定时使用 provider 已配置的模型。明确声明支持流式时选择流式，能力未知或
不支持时选择非流式。若模型声明固定 `:stream`，调用方不提供冲突的偏好值，
由统一能力预检注入并验证该固定值。取消句柄、超时和唯一终止事件仍由统一请求
运行时负责；流式中间片段不能提前落库为摘要，只有 completed 的完整内容能落库。

预算估算保持现有规则：ASCII 字符总数除以 4 向上取整，非 ASCII 每字符
计一个 token。字符分类按实际码点而非大小写折叠；估算不能改写输入或调用方的
匹配状态。长文本使用原生字符串扫描，不逐字符执行 Lisp 循环；这项优化不改变
预算值，也不把本地估算冒充 provider 的真实 token 用量。

结构化工具参数的预算使用与现行 wire 编码相同的 JSON 打印器；字符串参数
保持原样，空参数仍按现有规则处理。预算检查复用一个 che 独占的隐藏工作缓冲区，
调用结束或错误时清空内容，不关闭用户缓冲区、不触发每个参数一次的缓冲区关闭
advice。重入调用使用独立临时缓冲区，结束后释放；卸载 context 模块时释放常驻
工作缓冲区。依赖当前支持的 Emacs JSON 打印器，不能改用不同键、数组、重复键或
布尔/null 语义的序列化结果来计数。用户的 hooks、advice 和 JSON 设置均不修改。

摘要输入序列化按前缀累计精确预算：包含消息之间的分隔符，ASCII 字符总数
合并后只向上取整一次。已构造前缀超过输入份额时，停止格式化其余消息，选择
原有确定性 digest；没有超限则保持原消息文本。这个提前停止只减少最终会丢弃
的长文本构造，不能改变 `messages`/`digest` 的选择或 digest 内容。

## 2. 摘要器的最小权限：**只读它自己要读的那份 dump**

摘要器是一个**临时会话**，其 root 与 working directory 都设成 dump 所在目录
（`che-agent--read-only-session` 的 `readable-directory`）。

理由是一条真实的层叠规则，不是一个偏好：**路由生效时，文件工具的允许目录被替换为
唯一效果根**（`che-tool-caller--allowed-directories`）。摘要器若继承原会话的
root，效果根就是用户的项目，而 dump 在会话 scratch 下 —— 它会**读不到自己被要求
读的那份 dump**，精确阶段退化为"摘要的摘要"。最小权限与可达性在这里是同一个要求。

## 3. 摘要契约：**有界、非空、覆盖情况被报告**

短的合成上下文摘要由 `che-context-summary-max-chars` 控制（默认 600）；
替代整段消息的压缩摘要由 `che-context-compaction-summary-max-chars` 控制
（默认 12000）。两个用途各有唯一声明，修改其中一个不能改变另一个。

`che-context-normalize-summary`：

- 空/纯空白 → `nil`，调用方保留确定性 digest。摘要要替换的是整段对话，空的不是摘要。
- 超过 `che-context-compaction-summary-max-chars`（默认 12000）→ 截断并带 `(summary truncated)`
  标记。它下一轮要进入请求，所以必须像请求里的任何东西一样有界。
- 其余原样保留（仅 trim）。

**段落覆盖只报告、不强制**：段落表是提示词向模型提出的要求，不是给回答判分的模式。
模型用更少的段落但把内容讲清楚，仍然是它对这段对话的读取，把它因标题不合而丢弃，
换回来的只会是更粗的 digest。缺了哪些段由 `che-context-summary-missing-sections`
算出来，并在落库时写进日志（`[COMPACT] summary (kind) is missing: …`）——短板的代价
是"被看见"，不是"被隐藏"。

## 4. 模型菜单的诚实规则：**不可用的目标要标出来**

菜单里每个模型都跑一次请求用的同一套预检（`che-model-selection-unavailable-reason`），
预检拒绝的模型在标签后带 ` (unavailable)`。把用不了的东西列成可选项，等于把配置缺口
变成一次什么都没发生的点击。

## 5. 窗口上限未知：**保持 fail-closed，并指出写在哪里**

`che-model-capabilities-effective-context-window` 在模型上限未知时拒绝，错误信息
明确指出修法：在 provider 注册上声明 `:context-window`，或注册 capability recipe。
不用全局默认值兜成"上限"——那是猜测，而猜测会把一个本地可判定的错误变成 provider 的
运行时错误。

## 6. 边界（本设计明确不做）

- 不做摘要的"内容质量"评分，不做第二次重写；覆盖情况只报告。
- 不给摘要器写工具：它在描述项目，不改项目。
- 不在请求路径上做兼容读取；旧摘要记录照旧按当前记录形状读取。
- 不为 MDS 预留钩子（见 006 与下面的决定）。

## 6.5 实测（真机跑过之后）

用 `deepseek-flash` 对一份真实的 12 万字符会话跑了两条路径，四判据的实测值：

| | 阈值摘要（`kind=llm`） | 精确摘要（`kind=overflow-precise`） |
| --- | --- | --- |
| 长度 | 582 字符（上限 12000）✓ | 582 字符 ✓ |
| 段落 | 答了 3/6 | 答了 2/6 |
| 缺失（已报告） | Key Decisions / Next Steps / Critical Context | 另加 Progress |
| 绝对路径保留 | 0/17 | 3/17（粗压 digest 0/17） |

精确阶段本身是通的：摘要器那次 run 的事件序列里有 `tool-event` 与 `tool-batch-end`，
说明它**真的用文件工具读了 dump**，写出的摘要替换了同一范围上的粗压 digest。

**覆盖偏薄时不强制**：把提示词收紧一次（明确"漏掉标题＝失败摘要，诚实的一行说明不算"）
让阈值摘要从缺 4 段变成缺 3 段；继续提高覆盖的两个正当手段——换更强的摘要模型、
或加一趟"只补缺口"的第二遍——记在未来工作里，不用猜测去替代。

**传输层的一条硬经验**（真机才暴露）：`url-http` 的重发路径会把正文从文本 buffer 读回，
非 ASCII 正文因此变成多字节并被它自己的守卫拒绝（`Multibyte text in HTTP request`，不指
名头也不给原因）。实测：20k 字符会话 0 次拒绝、120k 字符 1 次，被拒的正文约 18 kB。
现在非纯 ASCII 且超过 `che-llm-url-transport-max-bytes`（4096）的正文走 curl（字节落文件，
不可能犯这个错），请求头值在同一处编码；重跑 0 次拒绝。

## 7. 开放项与已作出的决定

- **已做过真机验证**（2026-09-16）：两条路径都在 `deepseek-flash` 上跑通，阈值与精确摘要各拿到一份，
  数据见 §6.5；`tests/live/run-compaction-quality.el` 可重复这项验证。仍未验证的是 GUI 窗口行为
  （需要图形帧，脚本 `tests/live/run-transcript-stability-gui.el` 已就绪）。
- **MDS（E）**：维持推迟，理由是它仍是允许破坏性变更的草案，现在实现等于把草案烧进代码；
  触发条件仍是 006 所载（草案定稿 + 有具体用途；候选用途：从工具注册表**发射** MDS）。
  解析器继续不做语义类型推断、不预留钩子。
- **旧格式会话（1663 个）**：决定做**只读导出工具**，不做迁移、不在加载路径上兼容。
  这是下一步实现项。
- **日志噪音**：`[UI] Unhandled agent event:` 对已知且不处理的事件类型降级/合并，属于
  下一步的清理项。
- **specs 验收清单陈旧**：005/006/002 的未勾选项需要逐条判定（已验证 / 已过时 / 推迟），
  否则 spec 不再是可信依据。

## 终止时的自动摘要边界

任何终止结果（完成、失败、停止、取消）均不触发额外模型摘要请求，也不
在 `agent-end` 后启动脱离 Task/Run 生命周期的后台模型工作。已有消息和
副作用证据正常结算；下次真实请求的准备阶段按既有预算、确定性 digest
和 overflow 恢复合同处理上下文。模型摘要仅保留显式手动入口和已有受控
overflow 恢复，不保留自动终止摘要配置、单飞注册表或后台重试。
此修订替换成功终止可发自动摘要的旧策略；不改变摘要 ACK、工具原子组、
冷恢复权限和 Spec073 仍待实现的稳定 epoch/分段历史合同。

## Explicit transient request windows

The manual/no-Session bounded fallback window treats an assistant tool-call message and all matching
parallel tool replies as an indivisible exchange, including internal methods
represented by native tool calls. It never chooses individual replies by size.
The exact current user request and latest exchange are mandatory; optional
exchanges are admitted whole under the remaining token budget. If mandatory
content cannot fit, the normal request budget check refuses the request instead
of sending an incomplete tool protocol. Durable summaries still retain their
existing safe-cut and publication contracts.

## Local digest freshness

The deterministic fallback is a bounded excerpt, not a lossless semantic summary.
Each new digest reserves room for newly covered observations even when the prior
summary fills the entire digest cap. It retains a bounded suffix of the prior
digest and the newest covered message excerpts, in chronological order within
each section. Unselected older excerpts remain in canonical Session history.
The character cap includes section labels and separators; Unicode is counted by
characters, not display columns. Empty new coverage does not fabricate progress.
This replaces prefix-only truncation, which could permanently exclude every new
observation after one long prior summary. It adds no model call, archive write,
permission or additional per-turn window movement. Compaction anchors, exchange
atomicity and ordered publication remain unchanged. Spec073 is still planned.

## Owned Agent summary preparation

A native Agent request with a Session uses committed summary coverage. When
threshold preparation creates or reuses a pending summary, it suspends through
the owning journal continuation, then rebuilds the request after publication.
A physical ACK, handle observer, or temporary clipped view is not its send boundary.
Only the same Run/Session/step may resume once. Duplicate preparation while
suspended cannot queue another model request. Cancel/finish or failed publication
cannot send through a late callback; normal pause/hold gates still apply.

The native Session path does not substitute a per-request transient window when
a summary is absent, disabled, blocked or cannot cover a safe prefix. It retains
that prepared view and lets the final usable-window check refuse an actual
overflow. No-session/manual bounded views keep their explicit transient behavior.
This replaces only the native Session transient fallback; it does not activate
Spec073 segmented history, indexed recall or capability-bound epoch metadata.
No new model call, retry allowance or synchronous UI wait is introduced.


Each newly published summary captures the exact user-message ID retained at its
window boundary. Projection preserves that captured user alongside the tail even
when a later user input arrives; the new input appends in the tail. The anchor is
an ID in canonical history, never a duplicate message body. Missing/wrong-role
anchors refuse rather than guessing another message. The next genuine compaction
may select a new anchor. This prevents a new user input alone from changing the
cached prefix and survives the sole owned cold reader.
