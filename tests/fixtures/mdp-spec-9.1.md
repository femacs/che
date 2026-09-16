- mdp: "1.0"
- type: response
- id: task-20260721-001
- status: success

# User

本次任务的用户主数据。**注意：Agent 收到后需先校验 region。**

- name: 张三
- age: 28
- region: cn-hangzhou
- vip: true
- balance: 128.5
- avatar: null
- nickname: "123"

## Address

收货地址，仅当需要物流时使用。

- province: 浙江
- city: 杭州

# Orders

近 30 天订单，按创建时间倒序。amount 单位为分。

| order_id | amount | status | created_at |
| -------- | ------ | ------ | ---------- |
| A-1001   | 9900   | paid   | 2026-07-01 |
| A-1002   | 300    | refund | 2026-07-03 |

# OrderSummary

- total: 2
- refunded: 1
