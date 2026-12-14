# course-election

上海海事大学选课与课表工具，仅支持类 Unix 系统。前台进程 `course-electiond` 管理凭据、教务会话和选退课任务。`course-election` 负责查询本地缓存、发送指令和展示结果。

## 快速开始

在工作区根目录构建两个程序。升级时请一起更新 CLI 和 daemon，并重启 daemon。新版把 `--credentials` 移到了 daemon，旧版 CLI 的登录请求与新版协议不兼容。Cargo 只更新 `target/` 下的文件。

```bash
cargo build --release --locked --workspace --bins
```

在 daemon 的启动目录准备 `.env`，限制为本人可读写。用户名和密码从文件读取，daemon 进程环境中的 `TOTP_BASE32`、`DEEPSEEK_API_KEY` 优先于文件中的同名值。

```dotenv
USERNAME=学号
PASSWORD='密码'
TOTP_BASE32=已绑定身份验证器的Base32密钥
DEEPSEEK_API_KEY=你的DeepSeek密钥
```

在终端 A 启动 daemon。数据目录必须已存在。`--credentials` 默认为 `.env`，相对路径按 **daemon 启动目录** 解析，与 `--data-dir` 和 CLI 所在目录无关。所有 watch 共用 `--poll` 间隔，默认 5 秒，最短 1 秒。

```bash
./target/release/course-electiond --data-dir "$PWD" --credentials "$PWD/.env" --poll 2s
```

在终端 B 进入同一目录。CLI 默认使用当前目录作为数据目录，也可以显式指定 `--data-dir`。示例中的轮次和教学班 ID 需按查询结果替换。

```bash
ce=./target/release/course-election
$ce login
$ce profile list --sync
$ce profile use 3112
$ce course sync
$ce course find 航运
$ce course selected --sync
$ce watch 252282 --dry-run --timeout 1m
$ce job
```

每次 `login` 都会重新读取凭据文件，可以直接更新文件内容。文件缺失、格式错误或缺少必填项时，原会话保留。凭据读取成功后，daemon 会清除旧会话并重新认证，即使认证失败也不会恢复旧会话。

认证时 daemon 将验证码 PNG 发给 DeepSeek 的 `deepseek-flash`，在本地计算返回的算式并生成 TOTP。密码与动态口令只提交给学校 CAS。daemon 跳过信任设备，校验 ticket 回调与本次 service 一致，验证教务会话后保存 Cookie。验证码图片和部分登录错误页会保存到临时目录，权限为 `0600`，路径见 daemon 终端。

## 命令与数据来源

所有子命令支持 `--help`。全局选项 `--json` 让 CLI 每行输出一个 JSON 值。

| 命令 | 行为 |
| --- | --- |
| status | daemon 概况：登录时长或失效时间、当前 profile、选课页面、名额读取、运行中意图 |
| login / logout | 由 daemon 读取凭据并登录，或清除本地登录状态。重新认证和退出都会结束原轮次的等待任务 |
| profile list [--sync] | 选课轮次及其 profile ID；默认读缓存，`--sync` 先从服务器同步 |
| profile use ID | 进入轮次：**实际打开 defaultPage**（即使 ID 相同）取得 token；其他 profile 的意图随之结束 |
| course sync | 下载当前 profile 的课程目录和名额到缓存；会重新打开选课页面 |
| course find [名称] [--id ID\|--code CODE] [--selected] [--profile ID] | 按名称、教学班 ID、课程号或课序号查询缓存，`--selected` 需已选快照。省略 `--profile` 需 daemon 提供当前轮次，不访问教务网站 |
| course selected [--sync] [--profile ID] | 默认读已选缓存；省略 `--profile` 需 daemon 提供当前轮次，只有 `--sync` 会访问教务网站 |
| fire 课程 [--at 时刻] [--attempts 1] [--interval 500ms] [--wait] | 到点（缺省立即）直接提交选课，不看名额；`--at` 接受 `13:00`（今天）或 RFC 3339，提前 5 秒预热 |
| drop 课程 （选项同 fire） | 同 fire，提交退课 |
| watch 课程 [--timeout 30m] [--dry-run] [--wait] | 捡漏：名额读取出现空位才提交选课；`--timeout 0s` 不设截止，dry-run 只记录机会 |
| job [ID] | 列出全部运行中的意图，或查看一个 |
| job wait ID | 等待意图结束；Ctrl-C 只停止等待 |
| job cancel ID | 停止意图的等待；已交给执行器的提交仍会完成并记录。这不是退课 |
| logs [--follow] | daemon 内存日志（512 条），含每个意图的最终结果 |
| schedule [--semester ID] [--output FILE] | 导出课表 HTML；学期缺省按当前日期推算 |

查询课程名支持模糊匹配。选退课和监控使用 lessonID，也接受目录缓存中能唯一匹配的完整课程名。一个轮次的同一教学班只能有一个运行中任务。

### 离线查询

`profile list` 默认读轮次缓存。`course find` 和 `course selected` 默认读对应轮次的快照，省略 `--profile` 时只通过本机 socket 获取当前轮次。显式指定后可以在 daemon 停止时查询。缺少缓存会报错。

```bash
$ce course find 航运 --profile 3112
$ce course selected --profile 3112
```

`course sync` 更新课程目录和名额，读取名额失败时可能沿用旧快照。**已选课程单独同步**。提交后需要核对结果时，执行 `course selected --sync`，它只同步当前轮次，不能与 `--profile` 同用。

### 课表导出

`schedule` 复用 daemon 的登录会话，无需进入选课轮次。学期 ID 与选课轮次 ID 相互独立。CLI 依次采用 `--semester`、环境变量 `COURSE_ELECTION_SEMESTER_ID`、按北京时间推算的学期。默认输出到数据目录下的 `class-schedule-<学期ID>.html`，相对输出路径也以数据目录为准。需要 ICS 时可将 HTML 交给相邻的 [course-schedule-conversion](../course-schedule-conversion/)。

```bash
$ce schedule --semester 415 --output schedule.html
```

### 提交与取消

下列命令会实际选课或退课。短时间格式按北京时间当天解释，跨天请写完整 RFC 3339 时间。定时精度取决于本机时钟、连接状态和执行器队列。

```bash
$ce fire 252279 --at 13:00 --attempts 3 --wait
$ce watch 252282 --timeout 30m
$ce drop 252279 --wait
```

- 任务被接受后，CLI 默认立即返回。加 `--wait` 或执行 `job wait ID` 可等待结果，只有成功时退出码为 0。Ctrl-C 仅停止客户端等待。
- `job cancel ID` 取消任务的等待和后续重试。已交给执行器的请求会继续处理并记录结果。
- 服务器明确拒绝或确认未发出请求时可以重试。HTTP 错误、断连或无法识别的提交响应会结束任务，记为 `unknown`，不会自动重发。请先同步已选课程核对结果。
- 任务和最近 512 条日志只存在于内存。任务结束后从 `job` 列表移除，结果可查 `logs`。在 daemon 终端按 Ctrl-C 或发送 SIGTERM 会取消等待，并等已交付的提交收尾。重启会尝试恢复 Cookie，仍需重新进入轮次并下达任务。

## 工作区与运行时

根目录为 Cargo 虚拟工作区，统一管理版本、公共依赖、构建配置和锁文件。可用 `cargo build -p course-election` 单独构建 CLI。

| 成员 | 职责 |
| --- | --- |
| [course-election](crates/course-election/src/) | 命令解析、离线查询、学期推算、RPC 与结果展示 |
| [course-election-core](crates/course-election-core/src/) | IPC 协议、课程模型、缓存读写和时间工具 |
| [course-electiond](crates/course-electiond/src/) | 凭据、认证、会话持久化、教务请求与任务运行时 |

CLI 和 daemon 都依赖 core。两者通过 `cache/runtime/daemon.sock` 上的 HTTP `POST /v1/command` 通信。登录请求只含 `{"command":"maintenance","op":"login"}`，协议见 [protocol.rs](crates/course-election-core/src/protocol.rs)。能访问 socket 的进程可以执行选退课，请保护数据目录。`cache/runtime/` 权限为 `0700`，进程锁限制每个数据目录只运行一个实例。

```text
CLI → Unix socket → Runtime → 每个任务独立等待触发 → Executor → Session
                       │                ↑
                       └─ 共享名额轮询 ──┘
```

- [Runtime](crates/course-electiond/src/runtime/mod.rs) 注册运行中任务。仅有 watch 且页面就绪时才轮询名额，通过 watch channel 分发最新读取。watch 只响应开始等待后的新数据，空位按「容量 − 已选 − 保留」计算。
- [Intent](crates/course-electiond/src/runtime/intent.rs) 等待指定时刻或空位。定时 fire 在目标前 5 秒尝试预热连接，watch 每轮等待前确认页面就绪。切换轮次、退出或重新认证会让失去所属轮次的任务结束。
- [Executor](crates/course-electiond/src/runtime/executor.rs) 独占 Session，按到达顺序串行处理提交和维护操作。名额读取可与提交并行，切换页面时通过读写锁隔离读取。排在切换操作之后的旧轮次提交会在发送前被拒绝。
- [Session](crates/course-electiond/src/http.rs) 从 `defaultPage` 的隐藏字段取得 `elecSessionTime`，在同一页面内跨任务复用。退课也依赖页面上下文，时间参数为 `undefined`。`profile use`、`course sync` 和 `course selected --sync` 会重新打开页面。服务端明确提示多页面冲突时，旧页面作废。页面仍有效时触发后只需一次提交，缺失时执行器会先尝试重开。

### 连接与缓存

预热只请求轮次列表入口，避免轮换页面 token。客户端连接池空闲超时为 60 秒，HTTP/2 每 10 秒发送 PING，5 秒无响应时丢弃连接。2026 年 9 月实测中，新连接请求约 63 ms，复用连接约 31 ms，服务端空闲约 65 秒后断开。这些数字仅反映当时的网络环境。页面行为的原始观察见[选课路径实测](docs/selection-path-study-2026-09-22.md)。

`status` 展示本地记录的登录时间和首次发现 CAS 重定向的时间，不主动向学校验证登录态。外部浏览器或其他 daemon 可能使当前页面失效。不同数据目录之间不会协调同一账号的会话。

Cookie、登录时间、轮次、课程目录、名额和已选快照均保存在 `cache/`，JSON 文件通过临时文件原子替换。课程快照按轮次区分，退出登录不会删除它们。请勿提交或分享凭据、缓存和个人课表。

## 验证

在工作区根目录运行。Python 集成测试依赖 Python 3 和 OpenSSL，使用临时数据目录与本地 TLS 代理模拟学校和 DeepSeek。

```bash
cargo fmt --all --check
cargo clippy --locked --workspace --all-targets -- -D warnings
cargo test --locked --workspace
cargo build --locked --workspace --bins
python3 tests/cas_login.py
python3 tests/daemon_path.py
```

`cas_login.py` 验证凭据路径、轮换、环境变量优先级和 MFA 流程。`daemon_path.py` 验证课表导出、离线查询、共享轮询、取消、重试、登录失效和退出清理。Rust 测试使用 Tokio 暂停时钟验证任务时序。真实账号登录测试默认跳过。以上测试不能验证真实学校在高峰期的表现。
