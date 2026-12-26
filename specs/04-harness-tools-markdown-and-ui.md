> [← Spec 03](03-agent-loop-session-and-telemetry.md) · [README](../README.md) · **Spec 04** · [Spec 05 →](05-customization-skills-mcp-memory.md)

# 04 — Harness 策略、窄腰工具、统一 Markdown 引擎与双端 UI

## 1. 确定性治理与 Spill（`components/policy` & `components/spill`）

- **零大模型审批 Guard**：`che-policy` 提供 `readonly`、`default`、`auto-workspace`、`full-auto` 四种确定性模式，结合 `takeover-generation` 校验，不引入额外的审批模型调用延迟。
- 在有会话目录时，`bash`、`grep`、`glob` 超过 2,048 字符的输出写入 `<session>/spills/<call-id>.log`，`read` 的阈值为 8,192 字符，其余工具默认阈值为 16,384 字符。摘要保留头尾和完整路径。后续相同长输出引用最早的结果。

---

## 2. 窄腰原子工具集（`components/tools`）

| 类别 | 工具列表 | 核心约束 |
| --- | --- | --- |
| **只读探索（可并发）** | `read`、`glob`、`grep`、`history_search`、`self_inspect`、`web_search`、`web_fetch`、`bash_status` | 按原始调用顺序回填结果；`read` 支持偏移分页、单行 2000 字截断与图片 `base64` 多模态块；`web_search` 支持可插拔提供方与结构化 HTML→Markdown |
| **串行检查** | `replace_preview`、`git_check` | 扫描已跟踪文件并生成替换预览，或检查 Git 差异。均不写工作区。 |
| **变更执行（串行）** | `write`、`edit`、`apply_patch`、`bash`、`bash_kill`、`todo`、`skill_load`、`self_operate` | `edit`/`apply_patch` 保留 CRLF/LF、提供近似行诊断与统一 diff、按路径串行写锁队列；`bash` 支持 `tool_output_delta` 实时输出、`background: true` 与 Fiber 清理 |

---

### 工作区编程流程

- `replace_preview` 在 Git 已跟踪文件中按原文同时匹配 1 至 32 组 `old_string` 和 `new_string`，区分大小写，优先匹配长串。新旧相同的规则只计数并保留命中文字，可作为短串替换的例外。可用非空 `paths` 指定相对文件或目录，`rename_files: true` 同时替换文件名。只保留当前会话最新预览，退出后失效。传 `apply_patch` 的 `preview_id` 时不再传补丁正文或目录，写入前复查授权、内容摘要和移动目标，写入后在释放锁前逐一读回核对，并报告变更文件中仍有可替换原串的文件数。
- 一次扫描最多 4,096 个文件、共 32 MiB，跳过超过 2 MiB、含 NUL、无读取权限的文件及符号链接。一次预览最多 256 个变更文件、8 MiB 新内容。超出限制时缩小范围重试。
- `git_check` 执行 `git diff --check`，指定 `cached: true` 检查暂存区。新建且未跟踪的文件须另查。命令行 `run` 和带提示词的 `resume` 可用 `--tools` 指定本次允许调用的工具，逗号分隔，原有权限检查继续生效。
- 会话摘要 `workspace` 对比首次可能写入前与结束时的 Git 状态和文件元数据。移动按新旧两个路径计数。它能显示 Shell 留下的变化，也可能包含并发修改，无法归属具体进程。忽略项、子模块、已还原或已提交且工作区干净的中间修改以及结束后发生的变化不在统计范围内。检查失败单独报告。文件工具的行数估算仍单独显示。

- `glob` 和 `grep` 的 `path`、`bash` 和 `apply_patch` 的 `cwd` 均相对会话工作目录解析。`grep` 可用 `literal`、`ignore_case`，设置 `files_only` 只列命中的文件名。工具错误与零命中分开返回。
- 单文件 `edit` 可以传入一组 `old_string`、`new_string`，也可以传入 `edits` 数组（1 至 256 项）。每项在同一份原稿上定位，重复匹配需要显式 `replace_all`，重叠、缺少新值、任何一项未命中均不写入。显式空字符串代表删除。
- 会话在读取文本、预览补丁或完成写入后于内存记录文件内容摘要。再次修改时如内容改变，先重新读取并检查变化。当前宿主内有未保存修改的文件、符号链接、含 NUL 的原稿均拒绝覆盖。重新打开会话后需要重新读取，其他进程仍可能在最后检查后写入。
- `apply_patch` 接受带行号和计数的统一差异，或 `*** Begin Patch` 至 `*** End Patch` 的 Add、Update、Delete 操作。Update 后可接 `*** Move to: 新路径`；`@@` 后可写完整定位行，`*** End of File` 约束末尾。统一差异按原行号匹配，结构化差异可在唯一匹配时忽略两端空白。每个路径只出现一次，新增和移动拒绝覆盖。
- 权限判断与实际操作共用解析结果。工作区内 `dry_run: true` 仅生成变更预览，不计入已修改文件。正式操作先验证全部文件，按路径加锁，保留原权限，移动记为创建和删除。写入失败时逆序恢复已完成项；恢复期间如有外部修改则报告冲突。此机制不提供跨进程锁或断电恢复。
- 规划期间可审批 `plan_exit` 恢复进入前的权限。原本处于只读的会话不能借此提高权限。编辑器审批栏的 `Review` 显示待执行提案，不代表批准。历史回复的文件按钮可查看每个文件最近一次变更的有界摘录，包含已删除文件。终端 `/steps` 和编辑器 Work Shelf 显示命令状态及已知退出码，后台任务仅启动时不计为成功。

## 3. 统一双宿主 Markdown 引擎与双端 UI（`components/markdown` & `bases/tui|emacs`）

共享单趟 `O(N)` 矢量解析器与增量流式前缀检测（`che-markdown-stable-prefix-length`）：

- **语法支持**：严格嵌套反引号围栏（支持 `4+` 反引号包裹内部代码块）、多反引号行内代码、CJK 强调边界、5 类 GFM Callout、TUI 双宽箱线表与 Emacs 上下箱线表、LaTeX 数学与 `$100` 货币防误判、`#L10-L20` / OSC-8 链接跳转。

| 宿主前端 | 交互与视觉设计细节 |
| --- | --- |
| **Emacs Workbench (`che-base-emacs`)** | `M-x che` 统一单缓冲对话+底部可编辑输入页、五区 Marker `O(tail)` 增量流式渲染（零历史重写与输入光标保活）、`'invisible` 源码零破坏复制、真 LRU Fontify（15+ 语言）、代码块 `[Copy]`/`[Fold]`、内联 `[Allow]/[Session]/[Deny]` 审批、输入相邻可折叠 Work Shelf（`[Open]`/`[Diff]`）、`che-log-view` 面板与 6 个带完整 JSON Schema 的反向编辑器工具（含 `emacs_apply_diff_review`）。 |
| **终端 TUI (`che-base-tui`)** | 异步 raw-mode PTY 输入/还原、双缓冲 UTF-8 全屏视口、光标/方向键/历史/多行输入、`[y/a/n]` 交互审批条、实时工具进度与增量 Markdown 缓存，内置 `/copy`、`/files`、`/steps`、`/logs`、`/expand`、`/compact`、`/branch`、`/model`、`/effort`、`/clear` 快捷指令。 |
