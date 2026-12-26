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

### 可观察的运行契约

- `modules` 将组件的用途、提供接口、必需与可选依赖同实际缺失项、生命周期和健康证据放在一起。用 `target` 指定组件。声明和绑定不一致时激活失败，已发布的绑定与副作用一并回收。停用只影响真正使用该实例的消费者。
- `interfaces` 按工具名称展示归属、参数名、必填项、并发性和风险。运行中的 `capabilities` 与 `interfaces` 只列本轮可见项。可见性不代表对具体操作的批准。`explain_capability` 遇到依赖参数的决策返回 `unknown`，实际调用仍走审批。
- `run` 按需报告当前分支的最近用户请求引用、进行中的任务序号（从 1 开始）、完成数量、深度、步数、输入占用、规则数和系统提示摘要。任务列表随分支回退、重开和派生恢复。未运行时只报告未激活。诊断不复制请求正文、清单正文、密钥或思考内容。
- 列表支持 `limit` 和 `offset`，每页至多 100 项。`reflect` 仅返回推测和证据，不更新注册表。工具插件通过 `tools` 端口的 `publisher` 成批发布，名称冲突时不覆盖已有工具。撤回会同时使旧选择中的对应实例失效。

### 7 阶段受控 Action 流水线

```mermaid
flowchart LR
    P["prepare"] --> A["authorize"] --> V["validate"] --> E["execute"] --> R["reconcile"] --> F["finalize"] --> O["observe"]
```

- 每次状态变更产出完整脱敏 `ActionTrace`，诚实区分 `confirmed_success`、`confirmed_failure`、`partial`、各取消态与 `unknown`。

> [!NOTE]
> **完整手动挡与接管优先**：无模型或断网环境下，人类可通过确定性 CLI（`./bin/che self ...`）与 Emacs 命令直接操作同源能力；人工接管自动递增 `takeover-generation`，立即阻断过时自动计划。
