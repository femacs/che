# 03 — 执行循环、Append-Only 会话、遥测与可筛选日志

## 1. Append-Only 树状会话（`components/session`）

- 废除状态树深拷贝、CAS Seal 与写锁阻塞；单会话仅追加 `events.jsonl`（节点类型：`meta`、`user`、`assistant`、`tool_result`、`compaction`、`action_trace`、`run_summary`、`label`）与轻量派生索引 `sessions.index.jsonl`。
- `branch`/`fork`/`rewind` 零历史改写；残缺尾行自愈隔离；叶节点未完成 `tool_calls` 标记为 `pending-tool-calls`。

## 2. 极简执行循环与流式适配（`components/loop` & `components/llm`）

- `che-loop` 控制在 850 行内：支持 `steer`、`follow-up`、`abort`、只读工具并发（按原始下标回填）+ 写工具串行、`first-byte-timeout`（45s）/ `idle-timeout`（30s）/ 半流分级重试并在成功步清零。
- `che-llm*` 兼容 OpenAI Chat/Responses 与 Anthropic Messages；保留已知厂商路由策略；未设可选参数一律省略（零 `max_tokens: null`）。

## 3. 精细遥测与三层存储分离（`components/telemetry`）

- 采集步数、每步耗时、TTFT、思考时长/字符数/思考深度、工具调用总次数与种类数及分项统计、Token/缓存命中率、改动/生成文件（含 `+added/-removed`）。
- 严格三层分流：`events.jsonl` 持久回放；`che-context-active-messages` 严格剔除所有遥测/UI 节点零污染 Prompt；`logs/events.log.jsonl` 按 20MB×5 秘钥脱敏轮转并支持 CLI/UI 多维筛选。
