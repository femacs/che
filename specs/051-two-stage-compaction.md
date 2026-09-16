# 051 — Two-Stage Compaction And The Contracts Around It

状态: implemented（生效 2026-09-16；本文所载决定由维护者授权的设计方作出，代码、测试、文档已同步）

## 1. 两个机制

**阈值处（turn 之间）**：越过 `chat-context-compact-at-ratio` 时，用会话自己的模型
对被丢弃的那段对话写摘要。给模型的是**真实消息**（装不下则降级为确定性 digest），
上一份摘要以 `<previous-summary>` 原样传入，段落表固定为
`chat-context-summary-sections`。摘要请求本身也受窗口约束
（`chat-context-summarization-input-max-ratio`），失败只是退回 digest，不影响这一轮。

**溢出之后（请求已被拒）**：provider 什么都没执行，所以这一轮可救。顺序是
"先粗压（digest，落库）→ 把被丢弃的对话 dump 到会话 scratch → 用只读工具读 dump
写精确摘要 → 同一轮重试一次"。每次 run 只恢复一次；再被拒就带着 provider 原文失败。

## 2. 摘要器的最小权限：**只读它自己要读的那份 dump**

摘要器是一个**临时会话**，其 root 与 working directory 都设成 dump 所在目录
（`chat-agent--read-only-session` 的 `readable-directory`）。

理由是一条真实的层叠规则，不是一个偏好：**路由生效时，文件工具的允许目录被替换为
唯一效果根**（`chat-tool-caller--allowed-directories`）。摘要器若继承原会话的
root，效果根就是用户的项目，而 dump 在会话 scratch 下 —— 它会**读不到自己被要求
读的那份 dump**，精确阶段退化为"摘要的摘要"。最小权限与可达性在这里是同一个要求。

## 3. 摘要契约：**有界、非空、覆盖情况被报告**

`chat-context-normalize-summary`：

- 空/纯空白 → `nil`，调用方保留确定性 digest。摘要要替换的是整段对话，空的不是摘要。
- 超过 `chat-context-summary-max-chars`（默认 12000）→ 截断并带 `(summary truncated)`
  标记。它下一轮要进入请求，所以必须像请求里的任何东西一样有界。
- 其余原样保留（仅 trim）。

**段落覆盖只报告、不强制**：段落表是提示词向模型提出的要求，不是给回答判分的模式。
模型用更少的段落但把内容讲清楚，仍然是它对这段对话的读取，把它因标题不合而丢弃，
换回来的只会是更粗的 digest。缺了哪些段由 `chat-context-summary-missing-sections`
算出来，并在落库时写进日志（`[COMPACT] summary (kind) is missing: …`）——短板的代价
是"被看见"，不是"被隐藏"。

## 4. 模型菜单的诚实规则：**不可用的目标要标出来**

菜单里每个模型都跑一次请求用的同一套预检（`chat-model-selection-unavailable-reason`），
预检拒绝的模型在标签后带 ` (unavailable)`。把用不了的东西列成可选项，等于把配置缺口
变成一次什么都没发生的点击。

## 5. 窗口上限未知：**保持 fail-closed，并指出写在哪里**

`chat-model-capabilities-effective-context-window` 在模型上限未知时拒绝，错误信息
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
现在非纯 ASCII 且超过 `chat-llm-url-transport-max-bytes`（4096）的正文走 curl（字节落文件，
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
