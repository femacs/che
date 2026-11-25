> [← Spec 01](01-layered-architecture-and-host.md) · [README](../README.md) · **Spec 02** · [Spec 03 →](03-agent-loop-session-and-telemetry.md)

# 02 — 作用域插件微内核与全系统自感知/自操作

## 1. 作用域插件微内核（`components/kernel`）

### 核心对象与语义

| 概念 | 职责与不变式 |
| --- | --- |
| **Context** | 分层作用域容器；`isolate` 子域写隔离，绝不污染父作用域绑定。 |
| **Port / Binding** | 声明式能力契约与绑定解析，统一支持 `'direct` 与 `'loopback-rpc` 位置透明绑定。 |
| **Fiber** | 资源与任务作用域；遵循状态机流转，Provider 停用时按“消费者优先”级联停用并在恢复后重激活。 |
| **Effect** | 副作用登记与分级：`reversible` / `restorable` / `compensatable` / `irreversible`；按 LIFO 释放，清理未确认绝不报 `disposed`。 |
| **Swap / Guard** | 缺必需依赖停留在 `pending`；成环或同域重复 Provider 立即拒绝；在线 `swap` 制备失败完整保留旧绑定。 |
| **Event & Signal** | 不可变 `Event` 广播与瞬时 `Signal` 流水线（`emit`/`parallel`/`serial`/`bail`/`waterfall`）。 |

### Fiber 生命周期

```mermaid
stateDiagram-v2
    [*] --> declared
    declared --> pending: 缺少必需依赖
    pending --> activating: 依赖就绪
    declared --> activating: 依赖满足
    activating --> active: Port/Effect 绑定成功
    activating --> failed: 初始化失败
    active --> deactivating: Stop / Swap / Provider 停用
    deactivating --> disposed: LIFO Effect 全部确认清理
    deactivating --> failed: 清理失败（禁止标为 disposed）
```

---

## 2. 全系统自感知与自操作（`components/self-model`）

### 三面分离与 8 维健康评估

- **描述面**：由各组件自拥有静态与运行时元数据（`ModuleDescriptor`）。
- **状态面**：通过 8 维 `CapabilityAssessment` 诚实反映实时健康度：
  `declared` · `implemented` · `bound` · `healthy` · `authorized` · `enabled` · `confirmation` · `freshness`。
- **控制面**：仅暴露真正可执行、带授权与确认边界的受控动作。
- **纯只读自省（`self_inspect`）**：有界、零副作用，并在构造 DTO 阶段直接剔除 `:secret` 字段。

### 7 阶段受控 Action 流水线

```mermaid
flowchart LR
    P["prepare"] --> A["authorize"] --> V["validate"] --> E["execute"] --> R["reconcile"] --> F["finalize"] --> O["observe"]
```

- 每次状态变更产出完整脱敏 `ActionTrace`，诚实区分 `confirmed_success`、`confirmed_failure`、`partial`、各取消态与 `unknown`。

> [!NOTE]
> **完整手动挡与接管优先**：无模型或断网环境下，人类可通过确定性 CLI（`./bin/che self ...`）与 Emacs 命令直接操作同源能力；人工接管自动递增 `takeover-generation`，立即阻断过时自动计划。
