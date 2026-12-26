> [← Spec 05](05-customization-skills-mcp-memory.md) · [README](../README.md) · **Spec 06** · [Spec 07 →](07-scheduler-bot-gateway-and-evolution.md)

# 06 — Headless Daemon、双向 ACP 与多 Agent 协同

## 1. Headless Daemon 与位置透明代理（`bases/daemon`）

- 绑定回环地址 `127.0.0.1:0`，以 `0600` 权限落盘 `~/.che/profiles/<p>/daemon.json`（含随机 256-bit Bearer Token 与 PID/端口元数据）。
- 启动时自动核查并回收僵尸 `daemon.json`，退出时等待进行中请求优雅排空；远程 Port 调用通过位置透明绑定转发，**诚实区分“提交成功”、“明确拒绝”与“断连状态未知 (`unknown`)”**。

| 端点 | 方法与安全约束 | 功能 |
| --- | --- | --- |
| `GET /health` | 无需或轻量探活 | 返回 Daemon 状态、运行时与存活探测 |
| `POST /rpc` | `Authorization: Bearer`；请求体上限（401 / 413）及 `expected_generation` 代际防呆（409 `stale_generation`） | 执行 `health`、`session.create|list|page`、`run.start|steer|queue|cancel|status`、自省/自操作、调度与日志查询 JSON-RPC |
| `GET /events` | Bearer 鉴权 + `?after=<seq>` / `Last-Event-ID` 断线补帧 + 15s keepalive `Effect` | 持续推送带 `seq`、`generation`、`run_id`、`session_id` 与完整负载的结构化 SSE 事件环 |

---

## 2. 双向 ACP 协同（`bases/acp-server` & `components/acp-client`）

```mermaid
sequenceDiagram
    participant IDE as External Editor / Peer
    participant Bridge as bin/che acp (Non-blocking stdio)
    participant Engine as che-base-acp-server (Loopback TCP)
    IDE->>Bridge: JSON-RPC 2.0 session/prompt
    Bridge->>Engine: Forward async frame
    Engine-->>Bridge: session/update stream
    IDE->>Bridge: session/cancel (mid-stream)
    Bridge->>Engine: Immediate out-of-band forward (<200ms)
```

- **ACP Server (`che-base-acp-server`)**：完整覆盖 `initialize`、`session/*`、`session/update`（`agent_thought_chunk`、`agent_message_chunk`、`tool_call`、`tool_call_update`）与双向 `session/request_permission` 异步审批往返；主引擎运行在异步回环 TCP，`bin/che acp` 充当极薄非阻塞 stdio 桥确保流中 `session/cancel < 200ms` 送达。
- **ACP Client (`che-acp-client`)**：作为 `Fiber` 托管外部 ACP Agent 子进程，统一寻址为 `acp://<peer>/<sid>`。

---

## 3. Prefix-Fork Subagent 与持久信箱（`components/tools` & `components/mailbox`）

| 机制 | 能力边界 |
| --- | --- |
| **`subagent`** | `fresh` 从空历史开始，`prefix-fork` 延续父分支。两者均继承本轮工具范围、规则、审批方式、模型配置、单次运行步数上限与记忆快照。返回子运行实际系统正文的 SHA-256 摘要。最大嵌套深度为 3，父任务取消级联中止，结束后移除监听器。 |
| **`che-mailbox`** | 持久化至 `mailbox.jsonl`，统一路由 `local://` 与 `acp://` 地址，支持 `steer`、`queue` 与 `wake`（空闲自动唤醒）三种投递模式。 |
