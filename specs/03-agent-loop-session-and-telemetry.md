> [← Spec 02](02-plugin-kernel-and-self-model.md) · [README](../README.md) · **Spec 03** · [Spec 04 →](04-harness-tools-markdown-and-ui.md)

# 03 — 执行循环、Append-Only 会话、遥测与可筛选日志

## 1. Append-Only 树状会话（`components/session`）

- 废除全状态树深拷贝、CAS Seal 与写锁阻塞；单会话仅追加写入 `events.jsonl`，并维护轻量派生索引 `sessions.index.jsonl`。
- `branch` / `fork` / `rewind` 零历史改写；残缺尾行自愈隔离；叶节点未完成 `tool_calls` 标记为 `pending-tool-calls`。

| 节点类型 | 语义用途 | 是否进入 LLM Prompt |
| --- | --- | --- |
| `meta` | 会话元信息、分支父指针与 Profile 归属 | 否 |
| `user` | 用户输入消息 | 是 |
| `assistant` | 模型回复文本、思考片段与 `tool_calls` | 是 |
| `tool_result` | 原子工具或 MCP 执行结果 | 是 |
| `compaction` | 80%/30% 上下文压缩摘要与 Epoch 边界 | 是（新 Epoch） |
| `action_trace` | `che-self-model` 7 阶段自操作审计轨迹 | **否（严格隔离）** |
| `run_summary` | 回合步数、耗时、工具与 Token 缓存统计 | **否（严格隔离）** |
| `label` | 人工书签、标签或分支标注 | **否（严格隔离）** |

---

## 2. 极简执行循环与流式适配（`components/loop` & `components/llm`）

- **`che-loop` 紧致契约（`< 850` 行）**：支持 `steer`、`follow-up`、`abort`；只读工具并发执行（严格按原始下标回填结果）+ 写工具串行执行。
- **分级超时与重试**：`first-byte-timeout` 45s、`idle-timeout` 30s、半流分级重试并在任一成功步后清零退避。
- **多厂商 LLM 与模型表（`che-llm*` & `che-llm-models`）**：统一注册上下文窗口、输出上限、能力标签、默认思考档位与估算定价并自动接入 `che-loop`；Anthropic 支持 `cache_control` 断点、`thinking` 预算、`signature_delta` 回放与 `image/base64` 多模态块；OpenAI Chat/Responses 支持 `image_url`/`input_image`、Responses `function_call`/`function_call_output` 往返与 `reasoning.effort` 透传；未设可选参数一律省略（禁止发送 `max_tokens: null`）。

---

## 3. 精细遥测与三层存储分离（`components/telemetry`）

```mermaid
flowchart LR
    T["Run / Step Telemetry<br/>步数·TTFT·思考时长/深度·工具统计·Cache·Diff"] --> S1["events.jsonl<br/>持久回放"]
    T --> S2["logs/events.log.jsonl<br/>20MB×5 脱敏轮转与多维筛选"]
    S1 -. "che-context-active-messages<br/>剔除遥测与 UI 节点" .-> P["LLM Context (零污染)"]
```

- `usage.input` 是各步输入总和，包含缓存读取和写入。仅当每步均有缓存数据时计算 `cache_hit_pct` 和 `uncached_input`，后者含缓存写入。`last_input` 和 `context_pct` 取最后一步的输入量和窗口占比。缺失数据用空值表示。
- 组装请求时，工作目录、权限模式和会话日期放在当前上下文第一条用户消息。工具描述随协议参数发送。后续重复的大段输出可引用首次结果。新增消息不回改已发出的内容，压缩、切换工作目录和权限变化会重新构建前缀。达到压缩阈值时，上一请求已经包含的历史不再重复累加。
- 最近一次文件工具修改或 Shell 操作之后的 `git_check` 按暂存区和工作区分别展示。相同参数再次出现相同错误时，工具结果提示检查原因，摘要 `repeated_failures` 记录重复失败次数。连续检查的提示只参与请求组装。
- **采集维度**：总步数、每步耗时、TTFT、思考时长 / 字符数 / 思考深度、工具调用总次数 / 种类数与分项计数、Token 与 KV Cache 命中率、改动/生成文件列表（含 `+added/-removed`）。
- **日志治理**：`logs/events.log.jsonl` 按 `20MB × 5` 秘钥脱敏轮转，支持 CLI（`./bin/che logs --level ... --min-ms ... --since ...`）与 Emacs `che-log-view` 实时筛选。
