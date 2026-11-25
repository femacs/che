# 05 — KV Cache 压缩、定制化体系、全异步 MCP 与隔离记忆

## 1. KV Cache 冻结前缀与 80%/30% 自动压缩（`components/context`）

- 同 Epoch 内 `System Core (<2,000字) + Sorted Tool Schemas + Rules + Skill Index + Resident Memory Snapshot` 保持字节级冻结，动态信息仅附最新尾注。
- 达 80% 上下文窗口时触发压缩：保留最近约 30% 原文且绝不拆散成对 tool_call/tool_result；摘要模型失败确定性降级裁剪兜底；开启新 Epoch 并支持 `history_search` 回查。

## 2. 规则、标准 Skill 与全异步 MCP

- `che-rules` 自动加载 Profile/全局/祖先链 `AGENTS.md`；`che-skills` 索引标准 `SKILL.md` YAML frontmatter 并按需 `skill_load`。
- `che-mcp` 支持全异步 stdio NDJSON 与 Streamable HTTP/SSE，每个 Server 作为独立 Fiber 托管清理，`>15` 工具自动切换 Deferred `mcp_search`。

## 3. 多 Profile 物理隔离与三层记忆（`components/config` & `components/memory`）

- `personal`/`work`/`team-*` 拥有独立磁盘目录与 `isolate` 隔离子 Context，交叉检索泄露为 0。
- 三层记忆：衰减情节记忆（`floor = 0.2`、召回强化）、Markdown 主题笔记与只读知识挂载；Secret Guard 阻断秘钥；异步 `sqlite3` CLI 维护可随时删库重建的 FTS5 派生索引；中段写记忆绝不破坏当前 Epoch 前缀缓存。
