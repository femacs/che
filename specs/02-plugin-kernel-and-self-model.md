# 02 — 作用域插件微内核与全系统自感知/自操作

## 1. 作用域插件微内核（`components/kernel`）

- 核心对象：`Context`、`Port`、`Binding`（支持 `'direct` 与 `'loopback-rpc` 位置透明绑定）、`Fiber`（`declared -> pending -> activating -> active -> deactivating -> disposed | failed`）、`Effect`（`reversible` / `restorable` / `compensatable` / `irreversible`）。
- 规则：缺必需依赖停 `pending`；Provider 停用按消费者优先原则级联停用并在恢复后重新激活；成环或同域重复 Provider 立即拒绝；`isolate` 子域写隔离不修改父作用域；在线 `swap` 制备失败完整保留旧绑定；LIFO 释放 `Effect`，清理未确认绝不报 `disposed`；支持不可变 `Event` 与瞬时 `Signal`（`emit`/`parallel`/`serial`/`bail`/`waterfall`）。

## 2. 全系统自感知与自操作（`components/self-model`）

- **三面分离**：描述面由组件自拥有（`ModuleDescriptor`）；状态面采用 8 维 `CapabilityAssessment`（`declared`/`implemented`/`bound`/`healthy`/`authorized`/`enabled`/`confirmation`/`freshness`）；控制面仅开放真正可执行的受控动作。
- **`self_inspect`**：纯只读、有界、无副作用，在构造 DTO 阶段直接排除 `:secret` 字段。
- **7 阶段 Action 流水线**：所有变更动作经过 `prepare -> authorize -> validate -> execute -> reconcile -> finalize -> observe`，记录完整脱敏 `ActionTrace`，诚实区分 `confirmed_success`、`confirmed_failure`、`partial`、各取消态与 `unknown`。
- **完整手动挡与接管优先**：无模型/断网时人类通过确定性 CLI/Emacs 命令使用同源能力；人工接管递增 `takeover-generation`，立即阻断过时自动计划。
