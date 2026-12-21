> [← Spec 03](03-agent-loop-session-and-telemetry.md) · [README](../README.md) · **Spec 04** · [Spec 05 →](05-customization-skills-mcp-memory.md)

# 04 — Harness 策略、窄腰工具、统一 Markdown 引擎与双端 UI

## 1. 确定性治理与 Spill（`components/policy` & `components/spill`）

- **零大模型审批 Guard**：`che-policy` 提供 `readonly`、`default`、`auto-workspace`、`full-auto` 四种确定性模式，结合 `takeover-generation` 校验，不引入额外的审批模型调用延迟。
- **Spill 溢出保护**：`che-spill` 在单次工具输出超过 `16,384` 字符时原子写盘 `<session>/spills/<call-id>.log`，仅返回头 60% / 尾 40% 摘要与完整路径，防止上下文被巨量日志撑爆。

---

## 2. 窄腰原子工具集（`components/tools`）

| 类别 | 工具列表 | 核心约束 |
| --- | --- | --- |
| **只读探索（可并发）** | `read`、`glob`、`grep`、`history_search`、`self_inspect`、`web_search`、`web_fetch`、`bash_status` | 按原始调用顺序回填结果；`read` 支持偏移分页、单行 2000 字截断与图片 `base64` 多模态块；`web_search` 支持可插拔提供方与结构化 HTML→Markdown |
| **变更执行（串行）** | `write`、`edit`、`apply_patch`、`bash`、`bash_kill`、`todo`、`skill_load`、`self_operate` | `edit`/`apply_patch` 保留 CRLF/LF、提供近似行诊断与统一 diff、按路径串行写锁队列；`bash` 支持 `tool_output_delta` 实时输出、`background: true` 与 Fiber 清理 |

---

## 3. 统一双宿主 Markdown 引擎与双端 UI（`components/markdown` & `bases/tui|emacs`）

共享单趟 `O(N)` 矢量解析器与增量流式前缀检测（`che-markdown-stable-prefix-length`）：

- **语法支持**：严格嵌套反引号围栏（支持 `4+` 反引号包裹内部代码块）、多反引号行内代码、CJK 强调边界、5 类 GFM Callout、TUI 双宽箱线表与 Emacs 上下箱线表、LaTeX 数学与 `$100` 货币防误判、`#L10-L20` / OSC-8 链接跳转。

| 宿主前端 | 交互与视觉设计细节 |
| --- | --- |
| **Emacs Workbench (`che-base-emacs`)** | `M-x che` 统一单缓冲对话+底部可编辑输入页、五区 Marker `O(tail)` 增量流式渲染（零历史重写与输入光标保活）、`'invisible` 源码零破坏复制、真 LRU Fontify（15+ 语言）、代码块 `[Copy]`/`[Fold]`、内联 `[Allow]/[Session]/[Deny]` 审批、输入相邻可折叠 Work Shelf（`[Open]`/`[Diff]`）、`che-log-view` 面板与 6 个带完整 JSON Schema 的反向编辑器工具（含 `emacs_apply_diff_review`）。 |
| **终端 TUI (`che-base-tui`)** | 异步 raw-mode PTY 输入/还原、双缓冲 UTF-8 全屏视口、光标/方向键/历史/多行输入、`[y/a/n]` 交互审批条、实时工具进度与增量 Markdown 缓存，内置 `/copy`、`/files`、`/steps`、`/logs`、`/expand`、`/compact`、`/branch`、`/model`、`/effort`、`/clear` 快捷指令。 |
