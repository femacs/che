# 07 — 灵活日历公式调度、常驻 Bot 网关与受控演进

## 1. 分层日历与安全公式调度引擎（`components/scheduler`）

- 核心模型：`Final Fire Times = ((Base Recurrence ∪ RDATE) ∩ Calendar & Condition Filters \ Exclusions) -> Roll Convention -> Timezone Exact Fire Instant`。
- 六模触发：一次性与 `expires_at`/`max_runs`；固定间隔 + 抖动 + misfire/overlap 策略；扩展 Cron 5/6 段（`L`/`W`/`#`）；周期日历（倒数日 `-1`、序数 `+1MO`、`bysetpos`、`offset_workdays`）；可插拔节假日/周末/调休补班日历 + 5 种顺延（`strict`/`skip`/`following`/`preceding`/`modified_following`）；集合代数（`union`/`intersect`/`exclude`）+ **安全无 `eval` 声明式公式与运行时条件 DSL** + 确定性 `preview`。
- 持久化至 `bot/jobs.jsonl` 并以 `last_fired_slot` 保障重启防重幂等；通过内部 Port、`self_inspect`/`self_operate`、CLI `bin/che schedule`、Daemon RPC/SSE 与 Emacs 面板统一对内对外暴露。

## 2. 静默 Heartbeat、Webhook 与 Channel Port（`components/bot` & `bases/webhook`）

- Heartbeat 未满足条件时产生 **0 条外发消息**，支持 `quiet_hours` 与 `cooldown_sec`。
- `/hooks/<route-id>` 校验 HMAC-SHA256/Bearer 并凭 `delivery_id` 幂等去重；定义可插拔 `channel` Port 并内建本地/HTTP 回环参考适配器支撑全离线并发、断连恢复与长稳压测。

## 3. 受控自我演进（M5 规划 · 默认严格关闭）

未经显式 `--allow-self-evolve` 授权严禁修改核心源码目录；开启后强制走独立 Git Worktree 修改 → 全量门禁回归 → 生成解释与回滚指令 → GPG 签名提交。
