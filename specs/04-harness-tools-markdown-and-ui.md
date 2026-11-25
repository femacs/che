> [← Spec 03](03-agent-loop-session-and-telemetry.md) · [README](../README.md) · **Spec 04** · [Spec 05 →](05-customization-skills-mcp-memory.md)

# 04 — Harness 策略、窄腰工具、统一 Markdown 引擎与双端 UI

## 1. 确定性治理与 Spill（`components/policy` & `components/spill`）

- **零大模型审批 Guard**：`che-policy` 提供 `readonly`、`default`、`auto-workspace`、`full-auto` 四种确定性模式，结合 `takeover-generation` 校验，不引入额外的审批模型调用延迟。
- **Spill 溢出保护**：`che-spill` 在单次工具输出超过 `16,384` 字符时原子写盘 `<session>/spills/<call-id>.log`，仅返回头 60% / 尾 40% 摘要与完整路径，防止上下文被巨量日志撑爆。

---

## 2. 窄腰原子工具集（`components/tools`）

| 类别 | 工具列表 | 核心约束 |
| --- | --- | --- |
| **只读探索（可并发）** | `read`、`glob`、`grep`、`history_search`、`self_inspect` | 按原始调用顺序回填结果；`read` 支持偏移与范围分页 |
| **变更执行（串行）** | `write`、`edit`（含 `apply_patch`）、`bash`、`todo`、`skill_load`、`self_operate` | `bash` 经 `/bin/sh -c` 异步流式执行，受 4MB 硬限与即时取消约束 |

---

## 3. 统一双宿主 Markdown 引擎与双端 UI（`components/markdown` & `bases/tui|emacs`）

共享单趟 `O(N)` 矢量解析器与增量流式前缀检测（`che-markdown-stable-prefix-length`）：

- **语法支持**：严格嵌套反引号围栏（支持 `4+` 反引号包裹内部代码块）、多反引号行内代码、CJK 强调边界、5 类 GFM Callout、TUI 双宽箱线表与 Emacs 上下箱线表、LaTeX 数学与 `$100` 货币防误判、`#L10-L20` / OSC-8 链接跳转。

| 宿主前端 | 交互与视觉设计细节 |
| --- | --- |
| **Emacs Workbench (`che-base-emacs`)** | `'invisible` 源码零破坏复制、LRU Fontify、代码块 `[Copy]`/`[Fold]`、Turn 页脚按钮栏（`[Copy]`/`[⏱ 耗时·步数·思考]`/`[⚙ 次数/类数]`/`[📁 文件列表]`/`[Tok·Cache]`/`[Raw]`）、60ms 流式节流与回看滚动锁定、单色 Dingbats/SVG 徽标、`che-log-view` 面板与 5 个反向编辑器工具。 |
| **终端 TUI (`che-base-tui`)** | 双缓冲 UTF-8 全屏视口、紧凑单行遥测卡、全异步本机剪贴板 + OSC-52 兜底，内置 `/copy`、`/files`、`/steps`、`/logs`、`/expand` 快捷指令。 |
