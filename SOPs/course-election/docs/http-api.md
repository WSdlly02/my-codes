# 通过 TCP/IP HTTP 接口操作选课服务

脚本、自动化工具或本地 GUI 只需要运行中的 `course-electiond`（可在同机或远程主机）和任意 HTTP 客户端。无须桌面或 GPUI。协议类型由 [protocol.rs](../crates/course-election-core/src/protocol.rs) 定义。

每个数据目录只有一个服务实例（由 `cache/runtime/daemon.lock` 保证）。服务默认监听 `127.0.0.1:4150`，可通过 `--listen` 指定内网/组网地址（如 `--listen 0.0.0.0:4150` 或 Tailscale/WireGuard IP）。所有请求都是 `POST /v1/command`，请求体为 JSON。

> 接口使用明文 HTTP，不校验调用者身份。回环地址限制连接来源，但同一主机上的其他用户也可能访问端口并执行选退课。`cache/runtime/` 的 `0700` 权限不能限制 TCP 请求。多用户主机请隔离网络访问，跨机访问请使用受防火墙保护的私密组网或 SSH 隧道。

```bash
# 默认本机 4150 端口；连接远程 daemon 时替换为 http://<远程IP>:4150
server="http://127.0.0.1:4150"
curl -sS --fail-with-body --noproxy '*' \
  --json '{"command":"status"}' "$server/v1/command"
```

成功响应的 HTTP 状态码为 200，JSON 外层包含 `type`，有返回内容时另有 `data`。服务拒绝操作时返回 409 和文本错误。请求结构或内容类型错误会返回相应的 4xx。**HTTP 成功不等于选课成功**，还需检查任务的 `progress.phase`。不要给提交请求启用自动重试。

## 建立会话

后面的示例沿用这个 Bash 函数。需要提取单个字段时使用 `jq`。

```bash
course_rpc() {
  curl -sS --fail-with-body --noproxy '*' \
    --json "$1" "$server/v1/command"
}

course_rpc '{"command":"maintenance","op":"login"}'
course_rpc '{"command":"maintenance","op":"sync_profiles"}'
```

`login` 只发送登录信号，daemon 从启动时指定的 `--credentials` 文件及自身环境中读取凭据。不要把密码、TOTP 密钥或 API key 放进 HTTP 请求。成功返回 `{"type":"logged_in"}`。登录会重置旧会话。每次 `use_profile` 都会结束此前任务的等待和重试，即使再次进入同一轮次。已发出的请求会记录实际结果。同步课程、同步已选不会取消任务。先检查 `status` 和 `jobs`，避免打断其他客户端的操作。

从 `sync_profiles` 返回数组的 `profileId` 选择轮次。下例的轮次和教学班 ID 都需要换成实际值。

```bash
course_rpc '{"command":"maintenance","op":"use_profile","id":"3113"}'
course_rpc '{"command":"maintenance","op":"sync_courses"}'
course_rpc '{"command":"maintenance","op":"sync_selected"}'
```

| `maintenance` 的 `op` | 额外字段 | 返回的 `type` 和内容 |
| --- | --- | --- |
| `login` / `logout` | 无 | `logged_in` / `logged_out`，无 `data` |
| `sync_profiles` | 无 | `profiles`，轮次列表 |
| `use_profile` | `id` 为数字字符串 | `profile_in_use`，包含 `profile` |
| `sync_courses` | 无 | `courses_synced`，包含教学班数 `courses`、可空的名额记录数 `counts`、是否沿用旧名额 `counts_from_cache` |
| `sync_selected` | 无 | `selected`，包含 `profile`、`at_ms` 和以教学班 ID 为键的 `selected` 布尔表 |
| `export_schedule` | `semester` 为数字学期 ID 字符串 | `schedule`，包含 `semester` 和 `html` |

维护操作之间按顺序执行。课表导出期间仍可登记、取消任务，已设定的定时任务也会照常调度。

## 查询课程、轮次与课表

远程和本地客户端都可以直接通过 HTTP 读取 daemon 缓存的轮次、课程目录、名额和已选快照，无需共享文件系统，也不会访问教务系统或切换服务当前轮次。JSON 结构见 [model.rs](../crates/course-election-core/src/model.rs)。

```bash
# 获取轮次列表及已缓存轮次 ID
course_rpc '{"command":"rounds"}'

# 获取某轮次的课程目录、名额和已选快照（传入 since_*_ms 可跳过未变化的字段）
course_rpc '{"command":"catalog","profile":"3113"}'

# 按课程名查询（远程通用）
course_rpc '{"command":"catalog","profile":"3113"}' \
  | jq '.data.mapping.lessons[] | select(.name | contains("航运")) | {id,no,name,teachers,arrangeInfo}'

# 余量为容量 lc 减去已选 sc 和预留 wc，下限为 0。没有读数时保持 null。
course_rpc '{"command":"catalog","profile":"3113"}' \
  | jq '.data.counts.counts["252282"] | if . then [0, (.lc - .sc - .wc)] | max else null end'
```

如果在 daemon 本机操作，也可以继续直接用 `jq` 读取 `<数据目录>/cache/` 下的 `channels.json`、`mapping_<id>.json`、`counts_<id>.json`、`selected_<id>.json`。

个人学期课表使用独立接口，只需已登录，无需 `use_profile`。服务返回 HTML 正文，由调用方决定保存路径。

```bash
(
  set -o pipefail
  set -C
  umask 077
  course_rpc '{"command":"maintenance","op":"export_schedule","semester":"415"}' \
    | jq -erj '.data.html' > class-schedule-415.html
)
```

## 监控与提交

`add` 需要 `spec` 和布尔值 `wait`。建议传入预期轮次 `profile`，若已被其他客户端切换，服务会在登记前拒绝。旧脚本省略该字段时仍使用服务当前轮次。`spec.lesson` 可传教学班 ID 字符串，或能在当前目录唯一匹配的完整课程名。按名称查询时，服务会核对缓存所属轮次。如果从查询开始到登记前切换过轮次，即使切回原轮次，服务也会返回 HTTP 409。请核对轮次和课程后重新提交。

同一轮次、同一教学班只允许一个运行中的任务。多个不同教学班的提交会在同一会话下并发发出。

下面的监控**只观察，不提交**。所有监控共用一个名额轮询器，只处理开始等待后的新读数。`timeout_ms` 为 0 表示持续等待。

```bash
course_rpc '{"command":"add","profile":"3113","wait":false,"spec":{"lesson":"252282","kind":"watch","timeout_ms":60000,"dry_run":true}}'
course_rpc '{"command":"jobs"}'
```

将 `dry_run` 设为 `false` 后，发现空位会自动提交选课。下方 `fire` 请求会**实际选课**，不检查名额。将 `select` 改为 `false` 会**实际退课**。

```json
{
  "command": "add",
  "profile": "3113",
  "wait": true,
  "spec": {
    "kind": "fire",
    "lesson": "252282",
    "select": true,
    "at_ms": null,
    "attempts": 1,
    "interval_ms": 500
  }
}
```

- `at_ms` 为空时立即提交。定时请传 Unix 毫秒时间戳，调用前检查 **daemon 所在机器的时钟与时区**，过去的时间会立即触发。
- `attempts` 至少为 1。`interval_ms` 为两次尝试间的毫秒数。只有明确拒绝或确认尚未发出时才会重试。
- `wait: false` 返回登记时的任务快照。`wait: true` 持有本次 HTTP 请求直到任务结束，适合需要可靠取得最终结果的调用方。断开客户端不会取消任务。
- 结果为 `unknown`，或提交后连接意外断开时，请先核对运行任务、日志和已选记录，避免重复提交。

## 状态、轮询、任务和日志

表内请求体均可直接传给 `course_rpc`。任务 ID 使用返回的数字 `data.id`，与轮次 ID、教学班 ID 不同。

| 请求体 | 返回 |
| --- | --- |
| `{"command":"poll","since_instance":0,"since_log":0,"view_profile":"3113"}` | `poll`，单次聚合返回 `instance_id`、`status`、`jobs`、增量或重置后的 `logs`（含 `logs_reset` 与 `latest_log`）及 `versions`（轮次与目标 profile 的内存缓存时间戳，零磁盘 I/O）；字段均可省略 |
| `{"command":"rounds"}` | `rounds`，daemon 缓存的 `channels`、同步时间 `channels_at_ms` 与 `cached` 轮次 ID 列表 |
| `{"command":"catalog","profile":"3113"}` | `catalog`，按需返回 `mapping`/`counts`/`selected` 及各自时间戳（可附 `since_mapping_ms`/`since_counts_ms`/`since_selected_ms` 跳过未变快照） |
| `{"command":"status"}` | `status`，本地登录记录、当前轮次、页面就绪状态、名额读取时间和错误、运行任务数 |
| `{"command":"jobs"}` | `jobs`，运行中的任务数组 |
| `{"command":"job","id":1}` | `job`，单个运行中任务的快照 |
| `{"command":"wait","id":1}` | `job`，等待尚在运行的任务结束 |
| `{"command":"cancel","id":1}` | `job`，请求停止等待时的快照。已交给执行器的请求会继续完成 |
| `{"command":"logs"}` | `logs`，包含 `events` 和最新序号 `latest`，最多 512 条 |

任务有 `id`、`profile`、`spec` 和 `progress`。`progress.phase` 在运行时为 `waiting` 或 `submitting`，结束时为 `succeeded`、`failed`、`cancelled`、`expired` 或 `unknown`。结束后任务从服务列表移除，之后再按 ID 查询可能得到 409。可查看 `logs` 或同步已选记录。任务 ID 和日志序号都只在本次 daemon 进程内有效。

`status` 不会发请求验证教务会话。`logged_in_at_ms` 是最近一次登录的记录，`login_lost_at_ms` 是受保护的教务请求首次被重定向到 CAS 或已知网关登录入口的时间。`context_ready` 只表示当前轮次的页面已在本地准备好。即使它为 `true`，若 `login_lost_at_ms` 有值也需要重新登录。不同数据目录之间不会协调同一账号的会话。

请保护数据目录与服务监听端口。能访问 `POST /v1/command` 的主机可以执行选退课。`cache/runtime/` 权限为 `0700`，同一目录通过进程锁限制为单实例。退出登录清除 Cookie 和登录时间，保留各轮次的快照。请勿分享凭据、缓存或个人课表。
