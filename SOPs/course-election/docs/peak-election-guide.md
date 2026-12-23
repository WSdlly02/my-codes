# 高峰期选课热路径分析与实战手册

本文汇总 **2026-12-23** 对上海海事大学教务系统（`jwxt.shmtu.edu.cn`，树维 EAMS / Struts2 + Spring + Hibernate + Tomcat 集群）的受控路径实测结论、传输层抓包数据、`course-electiond` 热路径优化机制，以及高峰期（正选开抢、定时释放保留容量、捡漏）的标准化操作手册。

---

## 一、实测结论（2026-12-23 23:58–00:00）

实验环境：开放中的预选通道 `3147`（通识选修）、`3128`（其他课程），未开放的正选通道 `3150`（12-29 12:30 开放）。所有写入测试均在验证后立即退课还原，并核对最终已选集合与基线完全一致。

### 1. 传输层与接入架构实测

| 测量项 | 实测结果 | 工程含义 |
| :--- | :--- | :--- |
| 直连 ALPN 协商 | **`http/1.1`**（TLSv1.3, `TLS_AES_256_GCM_SHA384`） | 当前直连不走 HTTP/2，**无多路复用**；并发发 $N$ 个请求必须拥有 $N$ 条独立 TCP+TLS 连接。仅靠 HTTP/2 PING 对直连无效，必须启用 OS 层 **TCP Keep-Alive**。 |
| 握手与建连耗时 | DNS `0.5ms` + TCP `0.6ms` + TLS 1.3 **`23ms`** | 复用连接可直接省去 ~24ms 建连与 TLS 握手。 |
| 动态页预热 `GET /shmtu/stdElectCourse.action` | 冷建连 `112ms` / 复用 `65ms`，响应体 `26 KB` | 经 Tomcat + Struts2 动态渲染，高峰期本身就会进 Tomcat 排队甚至超时。 |
| 静态资源预热 `HEAD /shmtu/static/scripts/history/json2.js` | 冷建连 `43ms` / 复用 **`20ms`**，响应体 **`0 B`**，`Cache-Control: public` | 边缘/静态层直接返回，不触碰业务线程，既能提前完成 TCP+TLS 握手，又不给 Tomcat 增压。 |
| 后端集群与粘性会话 | `Set-Cookie: JSESSIONID=....181` + `srv_id=...` | 多 Tomcat 节点集群（`jvmRoute=181`），靠 `srv_id` 和 `JSESSIONID` 保持会话粘性。 |

### 2. 选课路径假设验证矩阵（H1–H7）

| 编号 | 测试路径 | 实测结果 | 结论 |
| :--- | :--- | :--- | :--- |
| **H1a** | 已持有 `3147` token，直接 POST 未开放正选频道 `3150` | HTTP 200（`27ms`）：`登录失败:当前未开放` | 服务端按 `profileId` 校验开放窗口，轻量快速拒绝。 |
| **H1b/c** | 已打开 `3147`，提交选课时 `elecSessionTime=undefined` 或 `""` | HTTP 200（`30ms`）：`选课失败:同时打开多个选课页面，请至最新页面进行操作` | 选课必须带有效 14 位 `elecSessionTime`（退课仍可传 `undefined`）。 |
| **H2a** | 仅打开 `3147`，用 `profileId=3147` + `tok_3147` 提交属于 `3128` 的课程 | HTTP 200（`69ms`）：**`选课成功`** | 课程 `lessonId` 全局唯一；只要 `profileId` 开放且规则允许，服务端不拦截跨频道提交。 |
| **H2b** | 仅打开 `3147`（未开 `3128`），用 `profileId=3128` + `tok_3147` 提交 `3128` 的课 | HTTP 200（`60ms`）：**`选课成功`** | **无需为每个已开放频道各开一次 `defaultPage`**；拿到任意有效 `elecSessionTime` 即可直接提交其他已开放频道。 |
| **H2d** | 用 `profileId=3128` 退掉 `3147` 的课 | HTTP 200（`41ms`）：**`退课成功`** | 退课同样可跨频道提交。 |
| **H3a/b/c** | 先开 `defaultPage(3147)` 得 `tok_A`，再开 `defaultPage(3128)` 得 `tok_B` | 用 `tok_A` 提交 `3147` → **被拒**（多页面冲突）；用 **`tok_B`** 提交 `3147` 与 `3128` → **均成功**（`56ms` / `60ms`） | **`elecSessionTime` 在 `HttpSession` 中是全局单槽位覆盖，而非按 `profileId` 分槽**。重开任一频道都会让旧 token 作废，但新 token 立即对所有已开放频道生效。 |
| **H4** | 纯只读探测未开放频道 `3150` | `defaultPage` 返回 `NullPointerException`；`data.action` 返回 `[]`；**`queryStdCount` 返回 87 KB 全量名额** | 开抢前无法提前拿未开放频道的 `elecSessionTime` 和课表 JSON，但可提前看到 `queryStdCount` 容量分布。 |
| **H5** | 同一 `JSESSIONID` 并行发 2 个 `batchOperator` POST（不同课程） | 课程 1 `58.1ms` 成功、课程 2 `62.8ms` 成功，总墙钟 `66.4ms` | **同一会话允许并发提交**，两个请求并行进入 Tomcat 线程池执行，无互斥报错。 |
| **H7** | 单次 POST 携带 `operator0` + `operator1` 批量选 2 门课 | HTTP 200（`24ms`）：`登录失败:操作失败,当前禁止批量选课` | 服务端关闭了单请求多课程批量选课，多门课并发必须走多条独立 POST（H5）。 |

> **重要合规与规则提示**：虽然 H2a 验证了服务端在技术上允许用开放频道 A 的 `profileId` 提交频道 B 的课，但不同 `profileId` 绑定了不同的教务规则（预选不限容、实习实践允许时间冲突、正选限容等）。**实操中请始终使用课程归属的正确 `profileId` 提交**，仅利用 H2b/H3 的特性来**避免重复打开 `defaultPage` 浪费 RTT**。

---

## 二、为什么高峰期会卡顿，以及 `course-electiond` 的热路径优化

服务端链条为：**客户端 → 边缘代理/WAF（HTTP/1.1 + TLS 1.3）→ Tomcat 线程池（FIFO 队列）→ Struts2 Action → Spring 事务 + Hibernate → 数据库行锁**。

高峰期（如正选开抢 12:30:00、保留容量释放 10:00:00）的瓶颈不在带宽，而在 **Tomcat 工作线程 FIFO 排队时间** 与 **数据库并发事务延迟**：单次 `batchOperator` 耗时可能从平时的 `50ms` 暴涨至 `5–30s`。

针对该模型，`course-electiond` 已实施以下热路径优化：

1. **OS 层 TCP Keep-Alive + `TCP_NODELAY` + 扩大 HTTP/1.1 连接池**
   - 启用 `tcp_nodelay(true)`、`tcp_keepalive(15s)`、`pool_idle_timeout(60s)`、`pool_max_idle_per_host(8)`（同时保留 HTTP/2 PING 兼容代理场景）。
   - 因为直连为 HTTP/1.1，扩大单主机空闲连接上限才能保证多门课并发时各自命中已预热的 TCP+TLS 1.3 连接，避免冷握手排队。
2. **并行静态资源预热（`T - 5s`）**
   - 定时 `Fire` 在触发前 5 秒并行发送多条 `HEAD /shmtu/static/scripts/history/json2.js`（0 字节、2s 超时），提前建立并保温多条 TCP+TLS 1.3 连接，不消耗 Tomcat 业务线程，也不会轮换 `elecSessionTime`。
3. **同会话并发提交，消除队头阻塞**
   - `Executor` 仅串行处理页面/会话变更（`defaultPage`、登录、切轮次）；验证页面就绪后直接克隆不可变 `Submitter` 并发 `tokio::spawn` 发出 `batchOperator` POST。
   - 同时到点的 3 门课在同一毫秒并发入队 Tomcat FIFO 队首，而不是串行等待 15s + 15s。
   - 若多门课同时遇到页面过期，首个请求在 `Executor` 中重新加载 `defaultPage` 后，其余排队提交直接复用新 `elecSessionTime` 并发扇出，避免重复刷 `defaultPage`。
4. **移除跨网络 I/O 的 `RwLock` 阻塞**
   - 名额轮询 `CountReader` 单独设 10s 超时，改用单调 `generation` 校验丢弃切轮次前的过期读数，彻底消除慢名额查询阻塞 `use_profile` / 页面重建长达 60s 的风险。
5. **消除热路径磁盘 `fsync` 与正则重编译**
   - Cookie 仅在服务端实际下发变更时才落盘；所有响应/HTML 解析正则改为 `LazyLock<Regex>` 一次编译，提交响应单趟分类。

---

## 三、高峰时间段实战选课手册

### 0. 战前准备（开抢前 15–30 分钟）

1. **部署与网络**：
   - 将 `course-electiond` 部署在到 `jwxt.shmtu.edu.cn` RTT 最低、网络最稳定的主机（如校内机/近源服务器），本地用 `course-election --server <内网IP>:4150` 远程操作。
   - 确认运行 `course-electiond` 的机器已做好 **NTP 时钟同步**（Linux 可用 `chronyc tracking` 或 `timedatectl status` 检查偏差应在 `< 20ms` 内），定时任务以 **daemon 所在机器的时钟** 为准。
2. **提前登录与备好教学班 ID**：
   - 在开抢前 15–20 分钟点击「登录教务系统」获取新会话（避开开抢前 2 分钟 CAS 拥堵，同时会话远未过期）。
   - 记录好目标课程的**数字教学班 ID**（正选的课程与预选课程 ID 通常一致或可提前核对；如需直接按 ID 操作，在 GUI 搜索框输入 `#<教学班ID>` 即可跳过本地目录缺失限制）。
3. **单一会话纪律**：
   - **开抢期间切勿用浏览器、手机或其他 daemon 实例登录同一学号并打开选课页**！由 H3 实测可知，任何外部打开 `defaultPage` 的动作都会瞬间覆盖服务端全局 `elecSessionTime`，导致正在触发的任务全部返回“同时打开多个选课页面”。

---

### 场景 A：定时释放保留容量（如 12-30 / 12-31 10:00:00，频道已处于开放状态）

这是**最理想的热路径场景**，因为 `defaultPage` 已经可以提前打开。

1. **提前进入轮次**：在 `09:50` 前点击「进入」目标轮次（拿到有效 `elecSessionTime`），同步一次课程与已选核对状态，之后**不要再点同步课程/同步已选**（避免额外刷新 `defaultPage`）。
2. **挂入定时 `Fire` 任务**：
   - 为每门目标课程分别创建「选课」任务（建议 1–4 门核心课）。
   - **提交时间**：设为精确释放时刻（如 `10:00:00`；实测若服务端时钟略有漂移，可按优先级错开或设 `attempts = 3`、`interval = 300ms`~`500ms`）。
   - **底层行为**：`09:59:55` daemon 自动并发预热静态 `HEAD` 连接；`10:00:00.000` 所有目标课程零 `defaultPage` 开销、直接并发发出 `batchOperator` POST 冲入 Tomcat FIFO 队首。
3. **善用重试次数**：
   - 若 `10:00:00.000` 服务端尚未翻过释放判断，会快速返回明确拒绝（如 `人数已满`），`Fire` 会按 `interval` 自动重试（仅明确拒绝才重试；若连接超时进入 `Unknown`，绝不重发）。

---

### 场景 B：新轮次开抢瞬间（如 12-29 12:30:00 正选开放，开抢前频道未开放）

由 H4 实测可知，开抢前未开放正选频道的 `defaultPage` 会直接返回 `NullPointerException`，无法提前 `use_profile` 获取该轮次的 `elecSessionTime`。

1. **12:25 前完成登录与通道列表同步**：
   - 登录并确认右上角状态为在线；确保无任何运行中的 `watch` 任务（避免开抢瞬间和自己抢连接）。
2. **12:29:59 – 12:30:00 抢入频道**：
   - 切忌提前 1 分钟狂点「进入」，避免被限流或卡在慢请求里。
   - 在 `12:30:00` 准点（或发现开放瞬间）执行 `use_profile` 进入优先级最高的正选轮次（例如通识 `3150` 或专业 `3151`）。
   - 一旦 `use_profile` 返回成功，**全局 `elecSessionTime` 已经就绪**。
3. **立即并发提交多门课（跳过同步课程！）**：
   - **千万不要在 `12:30:00` 刚进轮次就点「同步课程」**！`sync_courses` 会重新请求一次 `defaultPage`（旋转 token）+ 下载几百 KB 的 `data.action` + `queryStdCount`，会白白浪费最宝贵的前 2–5 秒！
   - 直接用预先记好的 `#<教学班ID>`（或调用 HTTP 接口并发发 `add` + `wait: false`），把全部目标课程一次性并发推入 `course-electiond` 执行。
   - 若你的目标分散在同时开放的两个正选频道（如 `3150` 和 `3151`），优先先抢最紧俏的那个频道，完成后再切另一个频道（或按 H2b/H3 特性，切轮次只发生一次 `defaultPage`）。

---

### 场景 C：正选期间与补退选捡漏（Watch 空位监控）

1. **合理设置 `--poll` 间隔**：
   - 所有 `watch` 任务共享 daemon 唯一一个名额轮询器（10 门课也只发 1 个 `queryStdCount`）。
   - 高峰期建议 `--poll 3s` ~ `5s`；平时捡漏建议 `5s` ~ `10s`。不要压到极短间隔，避免触发 WAF（实测响应头含 `x-wrd-vacl-strategy`）或拖垮会话。
2. **先观察再自动选**：
   - 默认勾选「仅观察」确认名额读数正常后再取消勾选开启自动选课。
   - 监控期间不要频繁手工点「同步课程」或「同步已选」，因为这两个操作都会重新加载 `defaultPage`。

---

### 四、异常与反模式速查

| 现象 / 状态 | 原因 | 正确处置 |
| :--- | :--- | :--- |
| 任务结果为 **`结果未知 (Unknown)`** | POST 已发出但响应超时（>60s）、连接断开或返回 5xx/非标准 HTML；服务端**可能已经选上**。 | **切勿立刻重发！** 等几秒后执行「同步已选」核对实际课表，确认未选中再操作。 |
| 报错 **`同时打开多个选课页面`** | 外部浏览器/另一客户端打开了 `defaultPage`，覆盖了全局 `elecSessionTime`。 | 立刻关闭外部浏览器选课页；daemon 已自动将本地页面标记失效，下次提交/重试会自动重开一次。 |
| 报错 **`登录已失效`** | 被重定向到 CAS 或网关（`ng.shmtu.edu.cn`）。 | 在服务面板重新登录，然后重新进入目标轮次。 |
| 误区：开抢时边点「同步课程」边选课 | `sync_courses` 会触发 `reload_page` 并与提交争夺 Tomcat 线程与 token。 | **开抢前查好 ID，开抢时只做 `use_profile` + `batchOperator`，抢完再同步。** |
| 误区：多开多个 daemon 抢同一个号 | 同一学号在 CAS/JWXT 会互踢会话或互相覆盖全局 `elecSessionTime`。 | 同一学号只运行**一个** `course-electiond`，利用其内置并发提交能力。 |
