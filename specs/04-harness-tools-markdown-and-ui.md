# 04 — Harness 策略、窄腰工具、统一 Markdown 引擎与双端 UI

## 1. 确定性治理与 Spill

- `che-policy` 提供 `readonly`、`default`、`auto-workspace`、`full-auto` 四模式与 `takeover-generation` 校验，零大模型审批 Guard。
- `che-spill` 在单次工具输出超 16,384 字符时原子写盘 `<session>/spills/<call-id>.log`，返回头 60% / 尾 40% 摘要与绝对路径。

## 2. 窄腰原子工具集

- M0 核心 11 工具：`read`、`write`、`edit`（含 `apply_patch`）、`glob`、`grep`、`bash`（真 Shell `/bin/sh -c`，4MB 硬限与秒杀取消）、`todo`、`skill_load`、`history_search`、`self_inspect`、`self_operate`。

## 3. 统一双宿主 Markdown 引擎与 UI 美化（`components/markdown` & `bases/tui|emacs`）

- 共享 O(N) 矢量解析器与增量流式前缀（`che-markdown-stable-prefix-length`）：支持严格嵌套围栏、多反引号行内代码、CJK 强调边界、5 类 GFM Callout、TUI 双宽箱线表格与 Emacs 上下箱线、LaTeX 与 `$100` 货币区分、`#L10-L20` / OSC 8 跳转。
- Emacs 坚持 `'invisible` 源码零破坏复制 + LRU Fontify + 代码块 `[Copy]`/`[Fold]` + Turn 页脚交互栏（`[Copy]`/`[⏱ 耗时·步数·思考]`/`[⚙ 次数/类数]`/`[📁 文件列表]`/`[Tok·Cache]`/`[Raw]`）+ 60ms 节流与回看滚动锁定 + 单色 Dingbats/SVG 徽标 + `che-log-view`。
- TUI 提供双缓冲全屏视口、紧凑单行遥测卡、全异步剪贴板 + OSC 52 兜底与快捷命令（`/copy`、`/files`、`/steps`、`/logs`、`/expand`）。
