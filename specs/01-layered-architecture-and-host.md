# 01 — 分层架构、双宿主适配端口与全异步铁律

## 1. 分层架构边界

- `lisp/components/<name>/`：领域逻辑组件，唯一公开入口为 `che-<name>.el`，内部文件为 `che-<name>-*.el`。禁止跨组件直接 `(require 'che-<other>-<part>)`，禁止组件反向引用 `bases/` 或 `assemblies/`，组件间依赖图保持严格有向无环。
- `lisp/bases/<name>/`：瘦入口适配（`cli`、`tui`、`emacs`、`daemon`、`acp-server`、`webhook`），零领域权威、零重复状态机。
- `lisp/assemblies/`：声明式系统组装（`embedded`、`emacs-client`、`daemon`、`acp-stdio`），零复制拼装不同部署形态。

## 2. 双宿主契约（`components/host`）

- 全部核心逻辑运行在 GNU Emacs 31/32 与 Eliscript 公共语义子集（`lexical-binding: t`、`cl-defstruct`、`pcase`、`seq`、`when-let*`/`if-let*`）。
- JSON 统一由 `che-host-json-encode`/`che-host-json-decode` 处理：空哈希表编码 `{}`、`:false` 编码 `false`、`:null` 编码 `null`、vector 编码 JSON 数组，强制 `utf-8-unix`。
- 本地 Daemon 与 ACP 使用 `127.0.0.1:0` + `0600` Bearer/Nonce 鉴权；`bin/che acp` 采用非阻塞管道↔回环 TCP 桥；索引使用纯 Lisp `sessions.index.jsonl`（M3 FTS5 使用异步 `sqlite3` CLI）。

## 3. 彻底全异步

除 `lisp/components/host/che-host-common.el` 中受控事件排空原语外，全仓禁止 `url-retrieve-synchronously`、`call-process`、`call-process-region`、`shell-command-to-string`、`sleep-for` 与阻塞轮询 `accept-process-output`。由 `make check-boundaries` 静态拦截。
