# 06 — Headless Daemon、双向 ACP 与多 Agent 协同

## 1. Headless Daemon 与位置透明代理（`bases/daemon`）

- 监听 `127.0.0.1:0`，以 `0600` 写入 `~/.che/profiles/<p>/daemon.json`（含随机 256-bit Bearer Token）；提供 `GET /health`、`POST /rpc`（4MB 体限，413/401 精确状态码）与 `GET /events`（SSE + 15s keepalive Effect）。
- 支持僵尸 `daemon.json` 核查回收与优雅排空退出，并为远程 Port 调用提供位置透明绑定（诚实区分提交成功、拒绝与断连 `unknown`）。

## 2. 双向 ACP 协同（`bases/acp-server` & `components/acp-client`）

- 标准 JSON-RPC 2.0 ACP Server 完整覆盖 `initialize`/`authenticate`/`session/*`/`session/update`/`session/request_permission`；引擎原生运行在异步回环 TCP，`bin/che acp` 提供轻薄非阻塞 stdio 桥使流中 `session/cancel < 200ms` 送达。
- `che-acp-client` 作为 Fiber 托管外部 ACP Agent 子进程，统一寻址 `acp://<peer>/<sid>`。

## 3. Prefix-Fork Subagent 与持久信箱（`components/tools` & `components/mailbox`）

- `subagent` 支持 `fresh` 与精确克隆父冻结前缀 SHA-256 的 `prefix-fork`（最大嵌套深 3，父取消级联中止）。
- `che-mailbox` 落盘 `mailbox.jsonl`，统一支持 `local://` 与 `acp://` 投递模式 `steer`/`queue`/`wake`。
