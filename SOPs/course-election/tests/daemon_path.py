#!/usr/bin/env python3
"""Daemon HTTP integration using local TLS CONNECT only. No real course writes.

Run after cargo build -p course-electiond: python3 tests/daemon_path.py
"""

import concurrent.futures
import http.server
import json
from pathlib import Path
import subprocess
import tempfile
import time
import urllib.parse
import fixture
from fixture import until


class Reply(http.server.BaseHTTPRequestHandler):
    def log_message(self, *args):
        pass

    def do_HEAD(self):
        self.reply(head_only=True)

    def do_GET(self):
        self.reply()

    def do_POST(self):
        self.reply()

    def reply(self, head_only=False):
        server = self.server
        url = urllib.parse.urlsplit(self.path)
        query = urllib.parse.parse_qs(url.query)
        body = self.rfile.read(int(self.headers.get("Content-Length", 0))).decode()
        server.log.append((self.command, url.path, query, body))
        status = 200
        if url.path.endswith("/courseTableForStd.action"):
            data = 'if(jQuery("#courseTableType").val()=="std"){bg.form.addInput(form,"ids","123456");}'
        elif "courseTableForStd!courseTable" in url.path:
            form = urllib.parse.parse_qs(body)
            assert form["semester.id"] == ["415"] and form["ids"] == ["123456"]
            data = "<table>fixture schedule</table>"
        elif "stdElectCourse!data.action" in url.path:
            data = "var lessonJSONs=[{id:105,code:'ABC',no:'ABC_001',name:'Test'}];"
        elif "defaultPage" in url.path:
            server.token += 1
            data = (
                fixture.page(str(server.token))
                + '<script>var electedIds={};electedIds["l105"]=true;</script>'
            )
        elif server.login_lost and (
            "queryStdCount" in url.path or "batchOperator" in url.path
        ):
            self.send_response(302)
            location = (
                "https://ng.shmtu.edu.cn/wengine-auth/login?from=fixture"
                if "queryStdCount" in url.path
                else "https://sso.shmtu.edu.cn/cas/login?service=fixture"
            )
            self.send_header("Location", location)
            self.send_header("Content-Length", "0")
            self.end_headers()
            return
        elif "queryStdCount" in url.path:
            count = 1 if server.full else 0
            data = (
                "window.lessonId2Counts={"
                + ",".join(f"'{i}':{{sc:{count},lc:1,wc:0}}" for i in range(101, 115))
                + "};"
            )
        elif "batchOperator" in url.path:
            server.post_times.append(time.time())
            operator = urllib.parse.parse_qs(body)["operator0"][0]
            expected = "undefined" if ":false" in operator else str(server.token)
            if query.get("elecSessionTime") != [expected]:
                server.errors.append("wrong token")
            time.sleep(server.delay)
            status = server.post_status
            data = server.post_reply if status == 200 else "server error"
        elif url.path == "/shmtu/static/scripts/history/json2.js":
            server.prewarms += 1
            data = ""
        elif url.path == "/shmtu/stdElectCourse.action":
            data = ""
        else:
            server.errors.append(url.path)
            status, data = 500, "unexpected"
        raw = data.encode()
        self.send_response(status)
        self.send_header("Content-Type", "text/html; charset=utf-8")
        self.send_header("Content-Length", str(len(raw)))
        self.end_headers()
        if not head_only:
            self.wfile.write(raw)


def main():
    with tempfile.TemporaryDirectory() as directory:
        proxy, env = fixture.start_proxy(directory, Reply)
        proxy.log, proxy.post_times, proxy.prewarms = [], [], 0
        proxy.full, proxy.delay, proxy.token = True, 0, 20260923100000
        proxy.post_status, proxy.post_reply = 200, "选课成功"
        proxy.login_lost = False
        cwd = Path(directory)
        addr = f"127.0.0.1:{fixture.free_port()}"
        daemon_cmd = [
            fixture.DAEMON,
            "--data-dir",
            directory,
            "--listen",
            addr,
            "--poll",
            "1s",
        ]
        with (cwd / "daemon.log").open("w+") as log:
            daemon = subprocess.Popen(daemon_cmd, env=env, stdout=log, stderr=log)
            try:
                fixture.wait_tcp(addr)

                def rpc(command):
                    return fixture.post(addr, command).get("data")

                def maintain(op, **fields):
                    return rpc({"command": "maintenance", "op": op, **fields})

                def watch(lesson):
                    spec = {
                        "lesson": str(lesson),
                        "kind": "watch",
                        "timeout_ms": 60000,
                        "dry_run": False,
                    }
                    return rpc({"command": "add", "spec": spec, "wait": False})["id"]

                def fire(lesson, select=True, attempts=1, at_ms=None):
                    spec = {
                        "lesson": str(lesson),
                        "kind": "fire",
                        "select": select,
                        "at_ms": at_ms,
                        "attempts": attempts,
                        "interval_ms": 300,
                    }
                    return rpc({"command": "add", "spec": spec, "wait": True})[
                        "progress"
                    ]

                def running(i):
                    return i in [j["id"] for j in rpc({"command": "jobs"})]

                def ended(i, phase):
                    return any(
                        f"意图 {i} 结束：{phase}" in e["message"]
                        for e in rpc({"command": "logs"})["events"]
                    )

                def posts():
                    return sum(
                        row[0] == "POST" and "batchOperator" in row[1]
                        for row in proxy.log
                    )

                def reads():
                    return sum("queryStdCount" in row[1] for row in proxy.log)

                # Second daemon on same data-dir is rejected by daemon.lock.
                second_cmd = [
                    fixture.DAEMON,
                    "--data-dir",
                    directory,
                    "--listen",
                    f"127.0.0.1:{fixture.free_port()}",
                    "--poll",
                    "1s",
                ]
                second = subprocess.run(second_cmd, capture_output=True, timeout=5)
                assert (
                    second.returncode != 0
                    and rpc({"command": "status"})["profile"] is None
                )
                schedule = maintain("export_schedule", semester="415")
                assert schedule == {
                    "semester": "415",
                    "html": "<table>fixture schedule</table>",
                }
                assert rpc({"command": "status"})["profile"] is None
                maintain("use_profile", id="3112")
                maintain("sync_courses")
                maintain("sync_selected")

                # Aggregated Poll (incremental logs) + Remote Rounds & conditional Catalog snapshots.
                polled = rpc({"command": "poll", "since_log": 0})
                assert polled["status"]["profile"] == "3112"
                assert polled["latest_log"] == len(polled["logs"]) and polled["latest_log"] > 0
                polled_again = rpc({"command": "poll", "since_log": polled["latest_log"]})
                assert polled_again["logs"] == []

                rounds = rpc({"command": "rounds"})
                assert "3112" in rounds["cached"]
                cat = rpc({"command": "catalog", "profile": "3112"})
                assert cat["mapping"]["lessons"][0]["no"] == "ABC_001"
                assert cat["selected"]["selected"] == {"105": True}
                cat_cached = rpc(
                    {
                        "command": "catalog",
                        "profile": "3112",
                        "since_mapping_ms": cat["mapping_at_ms"],
                        "since_counts_ms": cat["counts_at_ms"],
                        "since_selected_ms": cat["selected_at_ms"],
                    }
                )
                assert (
                    "mapping" not in cat_cached
                    and "counts" not in cat_cached
                    and "selected" not in cat_cached
                )

                # A dialog opened before another client switched rounds cannot act on the new one.
                add = {
                    "command": "add",
                    "profile": "3113",
                    "wait": False,
                    "spec": {
                        "lesson": "105",
                        "kind": "watch",
                        "timeout_ms": 30000,
                        "dry_run": True,
                    },
                }
                assert "3112" in fixture.post(addr, add, 409)
                assert not rpc({"command": "jobs"}) and not posts()
                add["profile"] = "3112"
                observed = rpc(add)
                assert (
                    rpc({"command": "job", "id": observed["id"]})["profile"] == "3112"
                )
                rpc({"command": "cancel", "id": observed["id"]})
                until(lambda: not running(observed["id"]))

                # Concurrent fire submissions fly in parallel instead of queuing behind a slow POST.
                proxy.delay, count = 1.2, posts()
                t0 = time.monotonic()
                with concurrent.futures.ThreadPoolExecutor(max_workers=2) as pool:
                    f1 = pool.submit(fire, 111)
                    f2 = pool.submit(fire, 112)
                    assert f1.result()["phase"] == "succeeded"
                    assert f2.result()["phase"] == "succeeded"
                elapsed = time.monotonic() - t0
                assert posts() == count + 2 and elapsed < 2.1, f"expected parallel POSTs, took {elapsed:.2f}s"
                proxy.delay = 0

                # Two watches share one poller and never POST while the course is full.
                a, b = watch(101), watch(102)
                until(lambda: reads() >= 2)
                before = reads()
                time.sleep(3.2)
                assert (
                    reads() - before <= 4
                ), "one shared read per poll, not one per watch"
                assert posts() == count + 2

                # Cancel stops waiting; a handed-off POST still completes and is recorded.
                rpc({"command": "cancel", "id": a})
                until(lambda: not running(a))
                assert ended(a, "已取消")
                base_posts = posts()
                proxy.full, proxy.delay = False, 1.5
                until(lambda: posts() == base_posts + 1)
                t = time.monotonic()
                assert (
                    rpc({"command": "cancel", "id": b})["progress"]["phase"]
                    == "submitting"
                )
                assert time.monotonic() - t < 0.5
                until(lambda: ended(b, "成功"))

                # Reads keep going while a POST is pending.
                c = watch(103)
                until(lambda: posts() == base_posts + 2)
                pending = reads()
                until(lambda: reads() > pending)
                until(lambda: ended(c, "成功"))

                # Intents end once their context is replaced.
                proxy.full, proxy.delay = True, 0
                d = watch(106)
                maintain("use_profile", id="3113")
                until(lambda: ended(d, "已取消"))
                assert rpc({"command": "status"})["profile"] == "3113"

                # A slow response past the former 10s deadline must still settle the original POST.
                proxy.delay, count = 11, posts()
                assert fire(104, select=False)["phase"] == "succeeded"
                assert posts() == count + 1
                proxy.delay = 0

                proxy.post_reply, count = "选课失败:未开放", posts()
                end = fire(108, attempts=3)
                assert (end["phase"], end["attempts"], posts()) == (
                    "failed",
                    3,
                    count + 3,
                )

                proxy.post_status, count = 500, posts()
                assert (
                    fire(105, attempts=3)["phase"] == "unknown" and posts() == count + 1
                )

                assert all(
                    "elecSessionTime" not in e["message"]
                    for e in rpc({"command": "logs"})["events"]
                )

                # A timed fire warms up parallel connections early and fires on its own timer.
                proxy.post_status, proxy.post_reply, count = 200, "选课成功", posts()
                warmed = proxy.prewarms
                at_ms = int(time.time() * 1000) + 1500
                assert fire(107, at_ms=at_ms)["phase"] == "succeeded"
                late_ms = proxy.post_times[-1] * 1000 - at_ms
                assert (
                    posts() == count + 1
                    and proxy.prewarms >= warmed + 1
                    and 0 <= late_ms < 200
                ), late_ms
                print(f"timed fire sent {late_ms:.0f}ms after at_ms")

                # A CAS redirect on submit is unknown and also updates login status.
                proxy.login_lost = True
                count = posts()
                assert (
                    fire(109, attempts=3)["phase"] == "unknown" and posts() == count + 1
                )
                assert rpc({"command": "status"})["login_lost_at_ms"] is not None
                maintain("logout")
                maintain("use_profile", id="3113")

                # Repeated gateway redirects while polling are reported once per session.
                e = watch(109)
                proxy.login_lost = True
                until(
                    lambda: rpc({"command": "status"})["login_lost_at_ms"] is not None
                )
                time.sleep(2.2)
                lost = [
                    m["message"]
                    for m in rpc({"command": "logs"})["events"]
                    if m["message"].startswith("登录已失效：")
                ]
                assert len(lost) == 2, lost
                proxy.login_lost = False

                # Logout cancels everything and clears the login record.
                maintain("logout")
                until(lambda: ended(e, "已取消") and rpc({"command": "jobs"}) == [])
                assert rpc({"command": "status"})["login_lost_at_ms"] is None

                assert not proxy.errors, proxy.errors
                daemon.terminate()
                assert daemon.wait(timeout=10) == 0
                # Snapshots remain usable after shutdown.
                cache = cwd / "cache"
                mapping = json.loads((cache / "mapping_3112.json").read_text())
                assert mapping["lessons"][0]["no"] == "ABC_001"
                selected = json.loads((cache / "selected_3112.json").read_text())
                assert selected["selected"] == {"105": True}
                print(
                    "PASS: tcp, poll, remote catalog, concurrent submit, lock, profile guard, shared poller, cancel boundary, reads during POST, profile switch, drop, retries, unknown, timed fire, login loss, logout, cleanup"
                )
            finally:
                if daemon.poll() is None:
                    daemon.kill()
                    daemon.wait()
                if daemon.returncode != 0:
                    log.seek(0)
                    print(log.read())
                proxy.shutdown()


if __name__ == "__main__":
    main()
