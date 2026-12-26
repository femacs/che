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

- 调度状态写入 `bot/jobs.jsonl`。`last_fired_slot` 防止时钟回拨或重启重复触发已处理的时段。
- 通过同一内核调度端口调用 `tick` 时，异步任务返回带 `:status` 查询函数和可选 `:abort` 函数的运行句柄。上次运行未结束时，`skip_if_running` 跳过到期时段，`coalesce_one` 仅保留最近一个待执行时段。运行句柄及合并中的时段只在内存中有效。

---

## 2. 静默 Heartbeat、Webhook 与 Channel Port（`components/bot` & `bases/webhook`）

- **静默 Heartbeat**：条件不满足时产生 **0 条外发消息**，支持 `quiet_hours` 静默时段与 `cooldown_sec` 冷却窗口。
- **Webhook 路由**：`/hooks/<route-id>` 校验 HMAC-SHA256 / Bearer 凭据，并基于 `delivery_id` 实现幂等去重。
- 默认本地通道按 Profile 和适配器隔离，按群复用稳定会话 ID。每个适配器在内存中缓存最近 32 个群会话及 32 条已投递消息。待发队列默认上限为 256 条，持久化文件上限为 4 MiB，超限拒绝新消息。
- 持久化通道使用单写者，先保存消息和冷却状态，再按入队顺序发送。发送函数须在接收端确认后正常返回，失败时抛错或返回 `:false`。失败项和后续消息仍在队列中。`queued` 仅表示入队，`delivered` 表示适配器确认。进程可能在发送后、写回前退出，接收方应按消息 `id` 去重。重启时若有积压，先恢复传输，再调用 `(che-kernel-call ctx 'channel 'reconnect)`。

### 周期检查

由可信宿主在启动时按需注册。`probe` 接受一个回调，异步完成时调用 `(funcall callback value)` 或 `(funcall callback nil error)`，可返回取消函数。返回给回调的字符串作为提醒正文，空值表示无需提醒。

```elisp
(che-kernel-call ctx 'bot 'watch
                 (list :id "queue" :probe probe :group_id "alerts"
                       :interval_sec 60 :timeout_sec 15
                       :quiet_hours '(22 . 7) :cooldown_sec 600))
(che-kernel-call ctx 'bot 'status)
;; 停止时调用
(che-kernel-call ctx 'bot 'unwatch "queue")
```

首次检查在一个间隔后开始。静默时间使用 UTC。静默、冷却或已有同组同一检查的待发消息时跳过探测。每项检查只允许一个未完成请求，超时或失败后按两倍逐次延长间隔，最多为原间隔的 32 倍。停止或卸载时取消定时器和在途探测，忽略迟到的回调。重启需重新注册函数。

---

## 3. 受控自我演进（M5 规划 · 默认严格关闭）

> [!CAUTION]
> 未经显式 `--allow-self-evolve` 授权，**严禁**任何运行中 Agent 修改 `che` 核心源码目录。开启授权后强制走以下闭环：独立 Git Worktree 修改 → 全量 `check-boundaries` 与测试回归 → 生成变更解释与回滚指令 → GPG 签名提交。
