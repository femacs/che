# AGENTS.md — `che` 工程约束

## 1. 架构与模块边界

- 全仓严格分为三层：`lisp/components/<name>/`（领域积木，唯一公开接口 `che-<name>.el`，内部文件 `che-<name>-*.el`）、`lisp/bases/<name>/`（瘦入口适配 `che-base-<name>.el`，零领域权威）与 `lisp/assemblies/`（声明式组装 `che-assembly-<name>.el`）。
- 组件之间仅允许 `(require 'che-<other>)` 公开入口，禁止引用他方内部实现文件，禁止组件反向依赖 `bases/` 或 `assemblies/`，依赖图必须严格无环。

## 2. 彻底全异步与双宿主一致性

- 全部核心与工具代码必须兼容 GNU Emacs 31/32 与 Eliscript 公共子集：`;;; -*- lexical-binding: t; -*-`，禁用已弃用的 `when-let`/`if-let`（统一 `when-let*`/`if-let*`），JSON 编解码统一走 `che-host-json-encode`/`che-host-json-decode`（空哈希表表示 `{}`，`:false`/`:null`/向量严格区分），文件/进程/终端 I/O 强制 UTF-8。
- 除 `lisp/components/host/che-host-common.el` 的受控事件排空原语外，全仓禁止出现 `url-retrieve-synchronously`、`call-process`、`call-process-region`、`shell-command`、`shell-command-to-string`、`sleep-for` 或阻塞轮询 `accept-process-output`。

## 3. Clean Evolution 与开发节奏

- 当前处于干净重建与持续演进期，**禁止内部 `schema_version`、`v1`/`v2` 分支、旧格式迁移器或兼容垫片**；仅外部线协议（JSON-RPC `"2.0"`、ACP、MCP）保留规范版本字段。
- 严格遵守三段式推进：全量业务实现 → 全量集成/端到端验收 → 保护性单测 + Clean Rebuild + GPG 签名提交推送。

## 4. 提交洁净与隔离追踪

- 所有进入 Git 的源码、规格、文档、测试、构建脚本与提交信息，**严禁包含任何第三方参考架构/外源工具库名称、私人绝对路径或明文密钥**。
- 开发期间若需临时对照笔记，只准写入 `.gitignore` 屏蔽的 `.local/design-tracker.md`，交付前务必清理。
- 每次提交前必须跑通 `make check-boundaries && make check-compile`。
