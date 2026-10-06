# 010: 运行中再次发送 Spec

Status: implemented and canonically verified

## 目标

当一个 Run 尚未结束时，用户再次发送输入，产品必须准确表达用户意图，同时保持输入流畅、
工作身份稳定、调度行为可解释。运行中发送有三种模式：

- **纳入 / incorporate**：把新方向纳入正在推进的工作；
- **排队 / queue**：让当前 Run 先结束，再把输入作为后续独立 Run 调度；
- **打断 / interrupt**：终止当前 Run，保留可用的部分结果，再立即开始新的 Run。

纳入模式是一个完整、单一的模式。运行阶段只决定输入在当前 Run 的下一处边界生效，还是在
当前 Run 结束后的后继 Run 生效；这不是模式切换，也绝不能表述为“变成 Queue”。

本 Spec 使用 [`docs/concepts.md`](../docs/concepts.md) 的统一术语。Session 属于交互与上下文
承载层，Task 属于工作负载层，Run 是一次执行周期，Step 是一次模型决策周期。任何发送模式
都不能单独决定两条输入是否属于同一个 Task。

## 命令形式

```text
/send                              发送当前暂存批次
/send <消息>                       使用当前默认模式发送
/send incorporate <消息>           以纳入模式发送这一条
/send queue <消息>                 以排队模式发送这一条
/send interrupt <消息>             以打断模式发送这一条
/send incorporate|queue|interrupt  修改后续默认模式
```

模式词只在显式 `/send` 中解析。普通输入即使以 `incorporate`、`queue` 或 `interrupt` 开头，
也必须保留完整正文。显式 `/send <模式>` 且没有消息时只修改默认模式，不产生空输入。

命令提示列表只负责展示候选，不拥有选中项，不接管方向键或 `RET`。`TAB` 补全只依据唯一
候选或候选的最长公共前缀，与提示列表是否可见无关。

## 1. 纳入模式

### 1.1 单一模式与可扩展纳入位置

每一条以纳入模式发送的 Input 都保持同一个模式身份、稳定 ID、到达时间和提交顺序。系统
根据当前 Run Stage 选择一个 Incorporation Point。纳入位置是闭合的结构化值，而不是可以任意
拼写的字符串：

```text
{ "kind": "next-step" }
{ "kind": "successor-run" }
```

一期阶段映射只有两条：

- `working`：在当前 Run 的下一次合格 Step 之前纳入；
- `summary`：等当前 Run 结束后，在 Successor Run 中纳入。

第二种情况仍然是纳入模式。它不进入 Queue store，不获得 Queue 的编辑、取消、合并、拆分
或立即发送语义，也不显示为 queued message。

纳入位置合同必须为未来的有限步延迟保留扩展点，例如
`{ "kind": "after-steps", "count": N }`。一期不实现该值，读到它或任何未知 `kind` 都必须
明确拒绝，不能猜测、降级为 `next-step` 或改投 Queue。后续只有在 Spec 明确规定计数边界、
崩溃恢复与预算语义后才能增加新的正式值。

### 1.2 Run Stage

每个 Run 有一个持久化、单调的语义阶段：

```text
working -> summary
```

`working` 是默认阶段。进入 `summary` 表示 Agent 已经开始最终综合：可能正生成最后一次输出，
也可能还需要少量模型调用或工具结果来完成综合。它不要求当前调用就是字面上的最后一次调用。

阶段由模型通过 provider-neutral 的结构化控制调用声明，不能依赖自然语言关键词解析：

```text
run_stage_set({ "stage": "summary" })
```

这是由 Agent 内核截获的控制调用，不进入普通工具审批、权限判定或外部工具执行。模型必须单独
返回该调用，不能在同一个 Model Response 中混入业务 Tool Call；内核验证成功后先持久化阶段
变化，再开始下一 Step。重复声明同一个阶段是幂等重放，未知值、逆向转换、参数缺失、额外参数
以及与业务工具混合都明确失败。Provider adapter 只负责把各协议原生 tool call 归一化，不能
为某个模型增加私有文本解析或降级路径。

声明格式失败只拒绝本次响应，不直接终止整个 Run：不改变阶段、不执行该响应里的任何业务调用，
为每个实际 call ID 返回关联的错误工具结果，要求单独发送合法声明。在同一个 Run 内继续，保留
既有 Task、工作上下文和费用。失败计入已有失败/异常检测，不重置计数、不作为进度证据，也不
添加新的轮数限额。重复错误仍可由现有异常检测停止；持久化或运行时状态故障不属于此格式恢复。

系统提示必须告诉模型：只有真正进入最终综合时才能声明 `summary`；过早声明会延迟用户的新
方向，过晚声明会让即将完成的总结被重新打开。模型必须严肃判断并对声明负责，不能把它当成
“我可能快做完了”的礼貌标记。

### 1.3 Input、子问题与 Run

Input 不是“问题”或 Run 的一对一包装。它可能启动一个新 Run，也可能在当前 Run 的某个 Step
边界纳入，还可能等待 Successor Run；连续多条 Input 也可以在保持各自身份的同时组成一个纳入
批次。因此，系统不能用 Input 数量推断 Run、Task 或子问题数量。

一个 Run 在语义上服务于一个当前主子问题和一个可验证的 Run Objective。通常可以把“一轮”理解
为围绕这个主子问题展开的一次 Run，但这不是存储层的一一对应约束：同一子问题可以因暂停、失败
或新的执行边界跨越多个 Run，一个 Run 中也可以接收多条补充 Input。Task 是更高层的独立工作
身份，可以包含多个子问题和多个 Run。

Task ownership markers follow the ordered Session publication boundary. Starting
or closing a foreground Task stages `activeTaskId` against the owned predecessor;
it never mutates live metadata while an earlier candidate is being verified.
The new Run dispatches only after its ordinary committed open boundary. A failed
or frozen owner retains its last committed marker and terminal evidence instead
of overwriting them. Marker changes do not resume a failed Task or replay effects. Asynchronous
initial-dispatch exceptions close the same Task through its native error event;
they cannot escape a committed continuation and leave the Run silently running.

### 1.4 当前 Run 纳入

在 `working` 阶段到达的输入进入本 Run 的待纳入记录，并在下一次模型上下文构造前按提交顺序
排空。每条输入保持独立 user message，并带稳定的模型侧协议标记：

```text
[input 2 of 3 · 02:41:07 · arrived while you were working]
修一下这个
```

标记包含批次位置、批次大小、到达时间和运行中到达事实。它只加在运行中纳入的消息上，并使用
固定英文协议文本，不随 UI 语言变化。

有限预算下，每次新的当前 Run 纳入都把剩余 Step 预算抬到“当前 Step + 配置预算”，使最后一条
真人输入也获得完整处理空间。无限预算下，纳入保持无限预算，不进行 Step 上限算术；输入仍须
正常入队、持久化并恢复被暂停的请求。预算刷新只能由真实用户 Input 触发，模型不能自行刷新。刷新后的预算和输入
ID 必须进入 Session 事件流。

### 1.5 后继 Run 纳入

在 `summary` 阶段到达的输入先持久化为待后继纳入记录。当前 Run 继续完成既有最终综合，不重新
打开工作阶段。当前 Run 达到 completed、failed、cancelled 或 stopped 终态后，调度器原子取得
这些记录，并按提交顺序建立一个 Successor Run。

同一 `summary` 阶段连续到达的多条纳入输入，默认共同构成一个 Successor Run 的有序输入批次，
因为它们表达的是对同一正在进行工作的连续补充。每条 Input 仍保留独立身份和来源，不拼成一段
无法审计的文本。

后继 Run 继续使用当前 Task 还是创建新 Task，由任务语义与独立完成条件决定。调度边界、输入
模式和 UI 位置都不能替代这个判断。

### 1.6 已发送待纳入投影

用户按下 `RET` 后，Input 已离开输入控制权，但在真正纳入前必须显示一份不可编辑的临时投影。
它位于持久化正文与输入工作架之间，视觉上属于消息正文，始终贴在正文最下方。新的流式输出和
持久消息插在它之前，不能把它推入历史区。

临时投影使用明确但克制的待纳入外观，不提供编辑、取消、重排或选中操作。Input 真正进入当前
Run 或 Successor Run 的持久上下文后，临时投影原子移除，不能短暂显示两份正文。

### 1.7 恢复与幂等

待纳入记录属于 Session 的可执行恢复上下文，包含稳定 Input ID、Run ID、Run revision、提交
顺序、纳入位置和正文引用。崩溃恢复必须满足：

- 同一个控制身份重放只产生一次纳入；
- 已经写入模型上下文的 Input 不重复注入；
- `summary` 阶段的记录不会恢复到当前 Run 的工作阶段；
- Successor Run 创建与待纳入记录消费是同一持久化决策；
- 无法确认是否消费的记录进入 needs-attention，而不是猜测性重复发送。
- 下一次模型请求从已提交的执行上下文恢复。历史工具批次已完成时，已清理的模型响应不阻止
  `dispatch-model` 或 `prepare-next-request`，也不重放工具结果；批次尚未完成时禁止派发下一次请求。
  解析响应及继续工具批次仍须核对原始持久化响应和调用身份。

## 2. 排队模式

排队输入进入唯一权威 Queue store，等当前 Run 完全结束后，按顺序分别建立新的 Run。当前 Run
无论 completed、failed、cancelled 还是 stopped 都算已经得到结果，随后可以调度 Queue。

Queue 有两种完整视图：输入工作架视图和聊天记录视图。两者展示同一稳定消息 ID、顺序、
revision、投递状态和操作集合，不能维护会漂移的副本。聊天记录视图中的编辑结果显示紧凑的
“已编辑”标记；悬停入口不得抢占键盘焦点或改变 `RET` 语义。

Queue 与 staged draft 是不同状态机。Queue 已经承诺未来执行；stage 仍是未提交草稿。两者即使
都有编辑能力，也不能互相隐式转换。

### 2.1 编辑栅栏

召回 queued message 编辑时，Queue store 先原子标记 `editing` 并记录 revision，再把内容交给
输入区。调度器取得消息时必须比较状态与 revision；正在编辑的项即使轮到也必须等待，不能发送
旧正文。只有用户以递增 revision 重新入队后才可调度。取消编辑必须显式恢复原 revision 或取消
该项，调度器不能凭缓存恢复旧内容。

### 2.2 合并与拆分

只有尚未取得 dispatch lease 的项可以合并或拆分。操作生成新 ID，并保留来源 ID/revision、
原始顺序、typed content-part 边界和操作者；来源项进入可审计终态。若调度器已取得任一来源
revision，操作因 CAS 冲突明确失败，不能同时发送旧项和新项。

## 3. 打断模式

打断模式立即请求终止当前 Run。已经完成的 Step 保持不变；本 Step 已经流出的文本作为一条
assistant message 持久化，并明确标记中断位置：

```text
[interrupted after 1,204 characters]
```

尚未产生正文时不写空 assistant message。当前 Run 记录 interrupted 或 stopped 终态后，新
Input 建立新的 Run；新上下文包含部分回答、此前完成的 Step 和新的用户输入。

打断不是 pause 后偷偷创建 Run，也不是取消后丢弃半成品。终止、部分结果提交和新 Run admission
必须具有可审计的顺序。

## 4. 共同约束

### 4.1 空闲时行为

没有 Run 在执行时，三种模式都立即建立新 Run。模式只在运行中决定 admission 行为。

### 4.2 默认与持久化

默认模式是 `incorporate`，可由 Session 配置显式修改。状态栏和输入提示符在非默认模式时显示
当前模式；存在 Queue 或待纳入记录时显示数量，但不让状态文案抢占输入位置。

本设计采用 clean break。实现时，命令、配置、schema、事件、持久化字段、Prompt、UI、测试和
文档一次性收敛到本 Spec 的唯一名称和语义，不保留旧别名、迁移读取、双写、fallback 或静默
格式猜测。不可重建且不符合当前合同的状态明确拒绝；可重建投影直接重建。

### 4.3 Task 归属独立判断

发送模式解决“何时、在哪个 Run 边界生效”，Task 归属解决“这是不是同一项独立工作”。两者是
相互独立的判断轴：

- 当前 Run 纳入可以继续同一 Task；
- 后继 Run 纳入也可以继续同一 Task；
- 同一 Session 中的普通发送可以创建新 Task；
- Queue 中相邻两项既可能是两个 Task，也可能是同一 Task 的连续工作。

只有目标、范围、独立完成标准、结果归属和用户意图可以决定 Task 身份。

### 4.4 Pause、Hold、Resume 与 Stop

这些是 Run control operations，不是发送模式：

- pause 在安全边界冻结当前 Run；待纳入与 Queue 顺序不变；
- hold 在下一次模型请求前等待；一条新的纳入输入可以作为明确的纳入并恢复操作；
- resume 不带 Input 时只解除控制门，不改变消息顺序；
- stop 终止当前 Run，但不删除 Queue 或待后继纳入记录；
- interrupt 保持替换执行语义，不能实现成 pause 加隐藏的新 Run。

所有边界竞态都使用稳定 ID、revision 和 CAS 解决，不能根据 UI 是否已经刷新来判断所有权。

## 事件与日志

每次运行中 Input 至少记录：

- Session、Task（若已确定）、Run 和 Input ID；
- 模式、提交时间、提交顺序和正文引用；
- admission 时的 Run Stage 与完整 Incorporation Point；未来若支持有限步延迟，还要记录原始
  `count`、剩余边界数及每次递减事件；
- Stage 声明来源、Step、Run revision 和验证结果；
- 预算刷新前后值；
- 当前 Run 注入、Successor Run 建立、Queue lease 或 interrupt 提交结果；
- 恢复、重放、冲突和 needs-attention 原因。

日志必须使用 `Run`、`Step`、`Model Call`、`Tool Batch`、`Tool Call` 等限定词，不能只写“下一轮”
或“这一步”。敏感正文由引用关联，不在高频诊断日志中重复复制。

## 验收标准

### 纳入模式

- `working` 阶段输入只在当前 Run 的下一次合格 Step 生效一次；
- `summary` 阶段输入不重新打开当前综合，只在一个 Successor Run 中生效一次；
- 两种路径保持同一个模式身份，均不进入 Queue store；
- 多条输入保留稳定 ID、提交顺序和结构化到达标记；
- 每条真人输入获得完整剩余 Step 预算，模型不能自增预算；
- 临时投影始终位于正文末尾、不可编辑，持久化后原子消失；
- 阶段声明单调、持久、可恢复，非法声明明确失败；
- 阶段控制调用独立返回、由内核截获，并且不进入普通工具审批或执行；
- 未实现或未知的 Incorporation Point 明确失败，不静默降级；
- Task 归属不由 Run Stage 或 Incorporation Point 推断。

### 排队模式

- 多条 queued message 按稳定顺序分别建立 Run；
- 两种视图对同一 store 操作且 revision 一致；
- 编辑中的项永不发送旧正文；
- lease、编辑、合并和拆分竞态只有一个 CAS 胜出；
- Queue 与 stage 不会互相误判或转换。

### 打断模式

- 有流式正文时持久化一条带中断标记的 assistant message；
- 无正文时不产生空消息；
- 新 Run 上下文包含可用部分结果且不重复提交；
- 当前 Run 的终止和新 Run admission 顺序可审计。

### 交叉与恢复

- 空闲时三种模式行为一致；
- pause、hold、stop、restart 的每个持久化边界两侧都覆盖纳入和 Queue 竞态；
- 崩溃恢复不会丢失、重复、改序或错误改换输入模式；
- UI 文案、命令帮助、补全、schema、事件和持久化只存在本设计的一套正式名称；
- 典型流程中的 Session、Task、Run、Step、Model Call 与 Tool Call 计数符合概念合同。

A terminal Task marker cleanup reads its already registered storage owner before
opening any writer. A frozen owner retains the committed marker and refuses
further publication, but cannot suppress the native terminal event to the caller.
The failed Task and exact storage reason remain observable; no retry or recovered
Session authority follows from terminal event delivery.
