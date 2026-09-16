- mdp: "1.0"
- type: response
- api: get_order_detail

# Order

- id: A-1001
- status: paid

# User

- id: u-007
- name: 张三
- Contact:
  - phone: "138****1234"
  - Address:
    - city: 杭州
    - Geo:
      - lat: 30.2741
      - lng: 120.1551

# Logistics

- carrier: SF
- tracking_no: SF1234567890
- Events:
  | time             | location | action |
  | ---------------- | -------- | ------ |
  | 2026-07-21 09:12 | 杭州     | 已揽收 |
  | 2026-07-22 08:05 | 北京     | 派送中 |
