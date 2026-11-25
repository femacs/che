> [← Spec 06](06-daemon-acp-and-multi-agent.md) · [README](../README.md) · **Spec 07**

# 07 — 灵活日历公式调度、常驻 Bot 网关与受控演进

## 1. 分层日历与安全公式调度引擎（`components/scheduler`）

```mermaid
flowchart LR
    B["Base Recurrence ∪ RDATE"] --> F["∩ Calendar & Condition Filters \ Exclusions"]
    F --> R["Roll Convention"]
    R --> T["Timezone Exact Fire Instant"]
```

### 六模触发与五种顺延策略

| 维度 | 支持能力 |
| --- | --- |
| **1. 一次性与生命周期** | 精确时间戳触发，支持 `expires_at` 与 `max_runs` 自动收敛 |
| **2. 固定间隔** | 周期步长 + 随机抖动（jitter）+ `misfire` / `overlap` 冲突处理 |
| **3. 扩展 Cron** | 标准 5/6 段及日历扩展符 `L`（月末/末周）、`W`（最近工作日）、`#`（第 N 个星期几） |
| **4. 周期日历规则** | 倒数日 `-1`、序数星期 `+1MO`、`bysetpos` 集合定位、`offset_workdays` 工作日偏移 |
| **5. 可插拔节假日与顺延** | 可组合周末、法定节假日与调休补班日历；支持 5 种顺延规则：`strict`、`skip`、`following`、`preceding`、`modified_following` |
| **6. 集合代数与安全公式 DSL** | `union` / `intersect` / `exclude` 组合；**零 `eval` 声明式公式与运行时条件 DSL**（如 `(and (workday?) (not (holiday?)))`）及确定性 `preview` |

- **幂等与统一暴露**：持久化至 `bot/jobs.jsonl`，凭 `last_fired_slot` 防止进程重启重复触发；通过内部 `Port`、`self_inspect`/`self_operate`、CLI `./bin/che schedule`、Daemon RPC/SSE 与 Emacs 面板对内对外一致暴露。

---

## 2. 静默 Heartbeat、Webhook 与 Channel Port（`components/bot` & `bases/webhook`）

- **静默 Heartbeat**：条件不满足时产生 **0 条外发消息**，支持 `quiet_hours` 静默时段与 `cooldown_sec` 冷却窗口。
- **Webhook 路由**：`/hooks/<route-id>` 校验 HMAC-SHA256 / Bearer 凭据，并基于 `delivery_id` 实现幂等去重。
- **可插拔 `channel` Port**：提供抽象通讯端口与本地 / HTTP 回环参考适配器，支撑离线多群并发、断连自愈与长稳无泄漏压测。

---

## 3. 受控自我演进（M5 规划 · 默认严格关闭）

> [!CAUTION]
> 未经显式 `--allow-self-evolve` 授权，**严禁**任何运行中 Agent 修改 `che` 核心源码目录。开启授权后强制走以下闭环：独立 Git Worktree 修改 → 全量 `check-boundaries` 与测试回归 → 生成变更解释与回滚指令 → GPG 签名提交。
