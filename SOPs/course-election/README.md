# 海大选课 · course-election

上海海事大学选课与课表工具。**`course-election` 是 GPUI 桌面客户端**，用于浏览课程、查看周课表和管理任务。`course-electiond` 持有凭据和教务会话，负责同步、定时提交与空位监控。两者通过 **TCP/IP HTTP 接口**通信，支持**远程 daemon + 本地 GUI**。关闭窗口不会停止服务或取消任务。

4.0 移除了原有 CLI 子命令。脚本和其他 agent 可以用 [curl 调用 daemon 的 HTTP 接口](docs/http-api.md)。高峰期选课策略与 2026-12 路径实测见 [高峰期选课热路径与实战手册](docs/peak-election-guide.md)。升级时请一起更新两个程序并重启服务。Cargo 和 Nix 都不会更新工作目录里以前手工复制的二进制文件。

## 构建

在 `SOPs/course-election` 目录执行。Linux 桌面支持 Wayland 和 X11。需要可用的图形驱动和中文字体，界面优先使用更纱黑体 UI SC。

### NixOS

[包定义](../../Nix/pkgs/course-election.nix) 同时安装两个程序、应用菜单入口和图标。在当前工作树直接构建，使用本机的 `<nixpkgs>`。

```bash
nix-build --expr 'let pkgs = import <nixpkgs> {}; in (import ../../Nix/pkgs { inherit pkgs; }).course-election'
bin="$PWD/result/bin"
```

仓库根 flake 也导出了这个包。新增源码和包定义已纳入 Git 后，可改用 `nix build "$MY_CODES#course-election"`，输出目录同上。无需把凭据和课程缓存放入 Nix store。

### Cargo

GUI 需要 Rust 1.100 或更新版本。Linux 上需准备 C 编译工具、pkg-config、Fontconfig、FreeType、XCB 和 xkbcommon 开发库，以及 Wayland、Vulkan 或 OpenGL 运行库。只运行 HTTP 服务的机器可以单独构建 `cargo build --release --locked -p course-electiond`，不依赖 GPUI。

```bash
cargo build --release --locked --workspace --bins
bin="$PWD/target/release"
```

## 启动

1. 在运行 `course-electiond` 的机器上选择一个私密数据目录（`--data-dir`，默认当前目录）。已有的 `cache/` 可继续使用。
2. 在服务的启动目录准备 `.env` 并执行 `chmod 600 .env`。也可以通过 **daemon 的** `--credentials` 指定其他文件。相对凭据路径以 daemon 的启动目录为准，与数据目录无关。
3. 启动服务，再启动本地 GUI。`course-electiond` 默认仅监听 `127.0.0.1:4150`；跨机部署时在受防火墙保护的私密组网（如 Tailscale/WireGuard）上指定 `--listen`，并在本地 GUI 使用 `--server`（或环境变量 `COURSE_ELECTION_SERVER`）连接。仅浏览本地缓存时可以直接打开 GUI。

```dotenv
USERNAME=学号
PASSWORD='密码'
TOTP_BASE32=已绑定身份验证器的Base32密钥
DEEPSEEK_API_KEY=你的DeepSeek密钥
```

```bash
# 服务端（本机或远程节点）：监听回环或私密组网地址
"$bin/course-electiond" --listen 127.0.0.1:4150 --data-dir "$PWD" --credentials "$PWD/.env" --poll 5s

# 本地桌面端：连接默认本机服务，或通过 --server 指向远程 daemon
"$bin/course-election" --server http://127.0.0.1:4150 --data-dir "$PWD"
```

登录时服务会重新读取凭据。学号和密码来自文件，服务环境中的 `TOTP_BASE32` 和 `DEEPSEEK_API_KEY` 优先于文件中的同名值。当前登录流程将验证码图片交给 DeepSeek 识别。GUI 只发送登录指令。

登录从教务入口开始，可以直达 CAS，也可以经过学校网关再回到 CAS。无需配置中间地址或 `service` 参数。登录组件最多跟随 20 次 HTTP 重定向，每次都用 GET，不转发表单内容。只访问 HTTPS 地址，校内 HTTP 回调自动升级为 HTTPS。含 `ticket` 的地址限学校域名和标准 HTTPS 端口。

填写密码和动态口令前，组件会校验页面和表单提交目标均为 `https://sso.shmtu.edu.cn/cas/login`，并检查 POST 方法、认证步骤及 `execution` 字段。回调完成后，服务会单独访问选课通道验证会话。只有验证成功才保存教务 Cookie。登录时用到的网关和 CAS Cookie 只保留在内存中。

点击窗口右上角可查看服务地址、本地目录、上次登录和首次发现登录失效的时间、服务使用的轮次及名额读取状态。显示离线时，核对 `--server` 地址、网络与服务进程。客户端会自动重连。在线时 GUI 直接从服务端按需拉取轮次、课程、名额和已选快照，并在后台镜像到本地 `--data-dir/cache/` 供离线回退浏览。

## 使用

### 找课和选课

1. 首次使用时，进入右上角的服务面板并点击「登录教务系统」。上次登录时间只是一条本地记录，不能保证会话仍有效。
2. 在「课程目录」顶部打开轮次列表，点击「同步轮次」，找到目标后点击「进入」并确认。也可手动输入数字轮次 ID。**浏览缓存**只切换本窗口的视图，**进入轮次**会改变整个服务的选课上下文，旧轮次的等待任务会结束。
3. 点击「同步课程」获取目录和名额。在「我的课表」或「已选」筛选下点击「同步已选」。这两种快照独立更新，选退课后请同步已选核对实际结果。
4. 搜索课程名、教师、课程号、课程序号、院系或教学班 ID。空格分开的关键词需要同时匹配。可按星期、余量和已选状态筛选。`#252282` 只查对应教学班 ID，目录缺失时也可按 ID 操作。
5. 右侧展示教师、学分、名额、上课时间和地点。冲突提示依据**本轮已选快照**，仅当星期、节次和教学周都重叠时提示。无快照、排课不完整或记录已过期时，请到教务系统核对。

| 操作 | 行为 |
| --- | --- |
| 选课、退课 | 确认后按设定提交。时间留空表示立即提交，`13:00`、`13:00:05` 表示北京时间当天，跨天可用带时区的 RFC 3339 时间。默认尝试一次。多门课程到点后并发提交。 |
| 监控空位 | 默认仅观察 30 分钟。取消「仅观察」并确认后，发现空位会自动选课。`0s` 表示不限时。所有监控共用服务的 `--poll` 间隔，默认 5 秒，最短 1 秒。 |
| 停止等待 | 取消尚未触发的任务和后续重试。已交给执行器的请求仍会完成。不会撤销已选课程。 |
| 结果未知 | 请求可能已经执行，服务不会自动重发。请先同步已选记录，再决定下一步。 |

「任务中心」展示服务的运行中任务及本窗口收到的最近 100 条结果。「运行日志」保留本次服务启动以来的最近 512 条事件。退出登录、重新认证或切换轮次会影响所有连接到该服务的客户端。在服务终端按 Ctrl+C 或发送 SIGTERM 会取消等待，并等已交出的请求收尾。重启后服务会尝试恢复 Cookie，轮次和任务需重新设置。

### 查看与导出课表

- 「我的课表」按节次和星期排列本轮已选课程。可切换教学周，点击课程返回目录查看详情。没有时间安排的课程在表格下方单列。已选教学班在目录中缺失时，仍会列出 ID，并暂停显示学分合计。请先同步课程补全资料。
- 「导出教务课表」通过登录会话单独获取教务系统的 HTML，无需进入轮次。**学期 ID** 与**轮次 ID** 相互独立。可直接编辑学期 ID，默认采用 `COURSE_ELECTION_SEMESTER_ID`，未设置时按北京时间推算。
- 可用系统文件选择器或手输路径。留空时保存为数据目录中的 `class-schedule-<学期ID>.html`，相对路径从数据目录起算。导出不会覆盖已有文件。需要 ICS 时可将 HTML 交给相邻的 [course-schedule-conversion](../course-schedule-conversion/)。

### 键盘操作

| 快捷键 | 功能 |
| --- | --- |
| Ctrl+1 / 2 / 3 / 4 | 课程目录、我的课表、任务中心、运行日志 |
| Ctrl+F、↑ / ↓ | 聚焦课程搜索、切换当前教学班 |
| Ctrl+R | 重新拉取服务端/本地快照与服务状态，不向教务系统发起同步 |
| Tab / Shift+Tab | 向后或向前移动焦点 |
| Esc | 关闭对话框，在目录中清除筛选 |
| Ctrl+Q | 关闭客户端 |

## 工作区与运行时

Cargo 虚拟工作区统一管理版本、公共依赖、构建配置和锁文件。

| 成员 | 职责 |
| --- | --- |
| [course-election](crates/course-election/src/) | GPUI Kit 桌面界面、远端/离线目录、表单校验、学期推算和 TCP HTTP 客户端 |
| [course-election-core](crates/course-election-core/src/) | 共享协议、课程模型、名额计算、缓存读写和时间工具 |
| [course-election-login](crates/course-election-login/src/) | 凭据解析、登录跳转、CAS 表单、验证码和多因素认证 |
| [course-electiond](crates/course-electiond/src/) | TCP 服务、凭据路径、登录触发、教务会话验证与持久化、并发提交和任务执行 |

桌面端用 `gpui-kit` 提供输入框、复选框、图标和滚动条。[style.rs](crates/course-election/src/ui/style.rs) 集中定义主题、按钮和插画。课程目录使用 GPUI 虚拟列表，只渲染可见行。[周课表](crates/course-election/src/ui/timetable.rs) 按星期和节次布局，同一时段可以显示多个教学班。

GUI 通过 TCP/IP 连接服务，每 2 秒发起一次聚合 `poll`（含增量日志），并按时间戳条件拉取课程/名额/已选快照。读取缓存、等待 HTTP 响应和写出 HTML 均在界面线程之外完成。浏览其他轮次的缓存只影响当前窗口。提交任务时，GUI 会带上确认时的轮次 ID。如果其他客户端已切换服务轮次，服务将拒绝登记该任务。

[Runtime](crates/course-electiond/src/runtime/mod.rs) 为每个任务创建独立的 [Intent](crates/course-electiond/src/runtime/intent.rs)。定时任务提前 5 秒并行预热多条静态资源连接（`HEAD /shmtu/static/scripts/history/json2.js`）。空位监控只响应开始等待后的新读数，通过代际号校验避免阻塞维护操作。维护操作与页面重建经 [Executor](crates/course-electiond/src/runtime/executor.rs) 串行处理；已就绪轮次的多个 `batchOperator` 提交在同一会话下并发发出。

[Session](crates/course-electiond/src/http.rs) 在同一页面下跨任务复用 `elecSessionTime`（仅在 Cookie 实际变化时落盘）。进入轮次、同步课程或同步已选会重新打开页面。提交遇到明确的多页面冲突时，执行器按代际号令旧页面失效，必要时重新准备。历史与最新网络实测见 [选课路径实测](docs/selection-path-study-2026-09-22.md) 和 [高峰期选课热路径与实战手册](docs/peak-election-guide.md)。

daemon 访问教务系统和 CAS 时，启用 `TCP_NODELAY` 与 15 秒 OS TCP Keep-Alive，单主机空闲连接池上限为 8 条（适配直连 HTTP/1.1 并发提交），空闲超时 60 秒；建连最多等待 30 秒，单次请求最多 60 秒（名额轮询单次限时 10 秒，静态预热限时 2 秒）；同时保留 HTTP/2 10 秒 PING / 30 秒应答超时以兼容代理环境。

## 验证

Python 集成测试使用临时目录与本地 TLS 代理模拟学校和 DeepSeek，需要 Python 3 和 OpenSSL。真实账号测试默认跳过。`tests/fetch_student_table_by_id.py` 会访问真实教务系统，不属于下面的离线测试。

```bash
cargo fmt --all --check
cargo clippy --locked --workspace --all-targets -- -D warnings
cargo test --locked --workspace
cargo build --locked -p course-electiond
python3 tests/cas_login.py
python3 tests/daemon_path.py
```

集成测试默认运行 Cargo 的 debug 产物。也可以在 Nix 构建后直接测试打包的服务。

```bash
COURSE_ELECTIOND_BIN=./result/bin/course-electiond python3 tests/cas_login.py
COURSE_ELECTIOND_BIN=./result/bin/course-electiond python3 tests/daemon_path.py
```

遇到学校登录路径变化时，可单独检查当前公开入口。此命令会联网跟随跳转并解析账号密码表单，不读取凭据、不提交表单，也不调用 DeepSeek。

```bash
cargo test --locked -p course-election-login live_login_form -- --ignored
```
