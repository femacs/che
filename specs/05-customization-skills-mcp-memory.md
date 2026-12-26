> [← Spec 04](04-harness-tools-markdown-and-ui.md) · [README](../README.md) · **Spec 05** · [Spec 06 →](06-daemon-acp-and-multi-agent.md)

# 05 — KV Cache 压缩、定制化体系、全异步 MCP 与隔离记忆

## 1. KV Cache 冻结前缀与 80%/30% 自动压缩（`components/context`）

> [!TIP]
> 相同历史应保持前缀稳定。实际缓存命中率取决于服务端策略、任务长度和请求间隔。

- **冻结前缀结构**。统一由执行循环加载。系统正文按内建指引、自定义要求、个人指令、记忆快照、分层规则和技能索引排列。内建指引取决于有效工具集合，工具定义通过模型接口单独传递。工具名不变时复用本轮系统正文，`system_sha256` 仅覆盖该正文。动态 `<runtime_context>` 放在第一条用户消息，不在工具结果后伪造消息。
- **校准型 80%/30% 自动压缩**：按 CJK/ASCII 差异化估算 token；当上下文占用触及窗口 `80%` 时触发压缩，仅追加一条记录 `first_kept_id`、`active_files` 与摘要的 `compaction` 节点（**零重复写盘**），保留最近约 `30%` 原文且**严禁拆散成对的 `tool_call` / `tool_result`**；提供 `che-context-branch-summary` 支持切分支摘要；若摘要模型调用失败则确定性降级兜底。

---

## 2. 规则、标准 Skill 与全异步 MCP（`rules` / `skills` / `mcp`）

| 模块 | 职责与行为 |
| --- | --- |
| **`che-rules`** | 先加载 Profile 的 `AGENTS.md` 与 `rules/*.md`，再从最近的仓库根到工作目录逐层加载 `AGENTS.md` 和 `.che/rules/*.md`，同一文件只读取一次。 |
| **`che-skills`** | 仅在开放 `skill_load` 时扫描标准 `SKILL.md` 的 YAML frontmatter 建立轻量索引，按需由 `skill_load` 加载正文。 |
| **`che-mcp`** | 全异步 stdio NDJSON 与 Streamable HTTP/SSE 客户端；服务连接和动态工具由管理组件统一回收；接入工具总数 `> 15` 时启用真 Deferred 延迟索引，初始仅注册 `mcp_search` + `mcp_activate`（`<= 2` 工具），按需激活后方可调用。 |

---

## 3. 多 Profile 物理隔离与三层记忆（`components/config` & `components/memory`）

- **物理 + 作用域双隔离**：`personal`、`work`、`team-*` Profile 分别拥有独立磁盘目录与 `che-kernel` `isolate` 隔离子 Context，跨 Profile 交叉检索泄露严格为 0。
- **三层记忆架构**：
  1. **衰减情节记忆**：基线保留下限 `floor = 0.2`，按召回频率与重要度强化；
  2. **Markdown 主题笔记**：人类可直接查阅和编辑的结构化长期笔记；
  3. **只读知识挂载**：面向工程文档与参考资料的只读知识源。
- **安全与重建保障**：写入前强制经过 **Secret Guard** 阻断秘钥与敏感凭据；异步 `sqlite3` CLI 维护可随时删库重建的 **FTS5** 派生索引；运行中段写入记忆仅标记挂起，直到下一 Epoch 边界才注入前缀，绝不破坏当前 Epoch KV Cache。
