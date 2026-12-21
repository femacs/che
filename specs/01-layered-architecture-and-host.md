> [README](../README.md) · **Spec 01** · [Spec 02 →](02-plugin-kernel-and-self-model.md)

# 01 — 分层架构、双宿主适配端口与全异步铁律

## 1. 分层架构边界

```mermaid
flowchart LR
    A["声明式组装<br/>lisp/assemblies/ (4)"] --> B["瘦入口基座<br/>lisp/bases/ (6)"]
    B --> C["领域组件<br/>lisp/components/ (22)"]
    C --> H["L0 宿主端口<br/>components/host/"]
```

| 层级 | 目录约定 | 导出与依赖红线 |
| --- | --- | --- |
| **Components (22)** | `lisp/components/<name>/` | 唯一公开入口 `che-<name>.el`，内部文件 `che-<name>-*.el`。禁止跨组件直接 `(require 'che-<other>-<part>)`，禁止反向引用 `bases/` 或 `assemblies/`，依赖图严格有向无环。 |
| **Bases (6)** | `lisp/bases/<name>/` | `cli`、`tui`、`emacs`、`daemon`、`acp-server`、`webhook`。只做界面或传输协议适配，零领域权威、零重复状态机。 |
| **Assemblies (4)** | `lisp/assemblies/` | `embedded`、`emacs-client`、`daemon`、`acp-stdio`。声明式拼装 Base、Profile 与 Component 绑定，零业务逻辑复制。 |

---

## 2. 双宿主契约（`components/host`）

- **公共语义子集**：全部核心逻辑严格限定在 **FEmacs 0.0.4 / GNU Emacs 31/32 ∩ Eliscript 0.1.6** 公共子集（`lexical-binding: t`、`cl-defstruct`、`pcase`、`seq`、`when-let*`/`if-let*`）。
- **JSON 与编码规范**：统一经由 `che-host-json-encode` / `che-host-json-decode` 编解码，强制 `utf-8-unix`：

| Lisp 值 | JSON 序列化约定 | 说明 |
| --- | --- | --- |
| 空哈希表 | `{}` | 与空表 `nil` 严格区分 |
| `:false` | `false` | 与 `:null`、`nil` 严格区分 |
| `:null` | `null` | 显式空值标记 |
| `vector` | `[...]` | 统一编码为 JSON 数组 |

- **进程间与存储实现**：
  - 本地 Daemon 与 ACP 监听 `127.0.0.1:0` + `0600` Bearer/Nonce 鉴权；`bin/che acp` 采用非阻塞管道 ↔ 回环 TCP 桥。
  - 会话索引使用纯 Lisp `sessions.index.jsonl`；M3 记忆全文检索使用异步 `sqlite3` CLI 维护可重建 FTS5 索引。

---

## 3. 彻底全异步铁律

> [!IMPORTANT]
> 除 `lisp/components/host/che-host-common.el` 中受控事件排空原语外，全仓业务、工具与 UI 代码**零例外禁止**同步阻塞原语，由 `make check-boundaries` 静态拦截。

- 禁用清单：`url-retrieve-synchronously`、`call-process`、`call-process-region`、`shell-command-to-string`、`sleep-for`、阻塞轮询 `accept-process-output`。
