#!/usr/bin/env python3
"""Daemon HTTP integration using local TLS CONNECT only. No real course writes.

Run after cargo build -p course-electiond: python3 tests/daemon_path.py
"""

import concurrent.futures
import errno
import http.server
import json
import os
from pathlib import Path
import subprocess
import tempfile
import threading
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
        semester = "semester.id=415" in self.headers.get("Cookie", "").split("; ")
        if semester != ("courseTableForStd" in url.path):
            server.errors.append(f"wrong semester cookie scope: {url.path}")
        token_at_arrival = server.token
        if "batchOperator" in url.path and server.hold_post:
            server.post_started.set()
            assert server.resume_post.wait(10), "test did not release the pending POST"
        status = 200
        if url.path.endswith("/courseTableForStd.action"):
            if server.hold_export:
                server.export_started.set()
                assert server.resume_export.wait(10), "test did not release the export"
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
            expected = "undefined" if ":false" in operator else str(token_at_arrival)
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
        if server.rotate_cookie:
            if "defaultPage" in url.path:
                self.send_header("Set-Cookie", "SESSION=initial; Path=/; Secure")
            if "batchOperator" in url.path:
                self.send_header("Set-Cookie", "SESSION=refreshed; Path=/; Secure")
        self.send_header("Content-Type", "text/html; charset=utf-8")
        self.send_header("Content-Length", str(len(raw)))
        self.end_headers()
        if not head_only:
            self.wfile.write(raw)


def open_fifo_writer(path):
    # ENXIO means the daemon has not opened the read end yet. Bound the wait
    # so a failed lookup cannot leave the test stuck opening the FIFO.
    deadline = time.monotonic() + 5
    while True:
        try:
            return os.fdopen(os.open(path, os.O_WRONLY | os.O_NONBLOCK), "w")
        except OSError as error:
            if error.errno != errno.ENXIO or time.monotonic() >= deadline:
                raise
            time.sleep(0.01)


def main():
    with tempfile.TemporaryDirectory() as directory:
        proxy, env = fixture.start_proxy(directory, Reply)
        proxy.hold_export = proxy.hold_post = proxy.rotate_cookie = False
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

                def fire_command(lesson, select=True, attempts=1, at_ms=None, wait=True):
                    spec = {
                        "lesson": str(lesson),
                        "kind": "fire",
                        "select": select,
                        "at_ms": at_ms,
                        "attempts": attempts,
                        "interval_ms": 300,
                    }
                    return {"command": "add", "spec": spec, "wait": wait}

                def fire(lesson, **options):
                    return rpc(fire_command(lesson, **options))["progress"]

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

                def delayed_fire(switch, attempts=1):
                    proxy.post_started = threading.Event()
                    proxy.resume_post = threading.Event()
                    proxy.hold_post = True
                    with concurrent.futures.ThreadPoolExecutor(1) as pool:
                        pending = pool.submit(fire, 105, attempts=attempts)
                        try:
                            assert proxy.post_started.wait(5)
                            switch()
                        finally:
                            proxy.hold_post = False
                            proxy.resume_post.set()
                        return pending.result(timeout=5)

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

                # Hold a real name lookup inside load_mapping_cache, without timing sleeps.
                # Returning to the same ID must not make the old lookup valid again.
                mapping_path = cwd / "cache/mapping_3112.json"
                os.mkfifo(mapping_path)
                with concurrent.futures.ThreadPoolExecutor(1) as pool:
                    for switch_back in (False, True):
                        lookup = pool.submit(fixture.post, addr, fire_command("Test"), 409)
                        with open_fifo_writer(mapping_path) as writer:
                            maintain("use_profile", id="3113")
                            if switch_back:
                                maintain("use_profile", id="3112")
                            json.dump(
                                {"profileId": "3112", "lessons": [{"id": 105, "name": "Test"}]},
                                writer,
                            )
                        assert "轮次已切换" in lookup.result(timeout=5)
                        assert not posts() and not rpc({"command": "jobs"})
                        if not switch_back:
                            maintain("use_profile", id="3112")
                mapping_path.unlink()
                mapping_path.write_text(json.dumps({
                    "profileId": "3113", "lessons": [{"id": 105, "name": "Test"}],
                }))
                assert "目录与当前轮次不符" in fixture.post(addr, fire_command("Test"), 409)
                assert not posts()
                maintain("sync_courses")
                maintain("sync_selected")

                # Aggregated Poll (instance_id + incremental/reset logs + CacheVersions) + Remote Rounds & conditional Catalog snapshots.
                polled = rpc({"command": "poll", "since_log": 0, "view_profile": "3112"})
                assert polled["instance_id"] > 0
                assert polled["status"]["profile"] == "3112"
                assert not polled["logs_reset"]
                assert polled["latest_log"] == len(polled["logs"]) and polled["latest_log"] > 0
                assert polled["versions"]["view_profile"] == "3112"
                assert "3112" in polled["versions"]["cached_profiles"]
                assert polled["versions"]["mapping_at_ms"] is not None
                assert polled["versions"]["counts_at_ms"] is not None
                assert polled["versions"]["selected_at_ms"] is not None

                polled_again = rpc(
                    {
                        "command": "poll",
                        "since_instance": polled["instance_id"],
                        "since_log": polled["latest_log"],
                        "view_profile": "3112",
                    }
                )
                assert polled_again["instance_id"] == polled["instance_id"]
                assert not polled_again["logs_reset"]
                assert polled_again["logs"] == []

                # Mismatched since_instance resets logs in one round-trip even when since_log == latest_log.
                polled_restarted = rpc(
                    {
                        "command": "poll",
                        "since_instance": polled["instance_id"] + 1,
                        "since_log": polled["latest_log"],
                        "view_profile": "3112",
                    }
                )
                assert polled_restarted["logs_reset"]
                assert len(polled_restarted["logs"]) == polled["latest_log"]

                rounds = rpc({"command": "rounds"})
                assert "3112" in rounds["cached"]
                assert rounds["cached"] == polled["versions"]["cached_profiles"]
                assert rounds["channels_at_ms"] == polled["versions"]["channels_at_ms"]
                cat = rpc({"command": "catalog", "profile": "3112"})
                assert cat["mapping"]["lessons"][0]["no"] == "ABC_001"
                assert cat["selected"]["selected"] == {"105": True}
                assert cat["mapping_at_ms"] == polled["versions"]["mapping_at_ms"]
                assert cat["counts_at_ms"] == polled["versions"]["counts_at_ms"]
                assert cat["selected_at_ms"] == polled["versions"]["selected_at_ms"]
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

                # A blocked schedule export must allow cancellation and independent
                # timer-driven submissions before the school replies to the export.
                proxy.export_started = threading.Event()
                proxy.resume_export = threading.Event()
                proxy.hold_export = True
                with concurrent.futures.ThreadPoolExecutor(2) as pool:
                    at_ms = int(time.time() * 1000) + 1000
                    job = rpc(fire_command("Test", at_ms=at_ms, wait=False))
                    assert job["spec"]["lesson"] == "105"
                    export = pool.submit(maintain, "export_schedule", semester="415")
                    try:
                        assert proxy.export_started.wait(5)
                        cancel = pool.submit(rpc, {"command": "cancel", "id": job["id"]})
                        progress = cancel.result(timeout=3)["progress"]
                        assert progress["phase"] == "cancelled" and progress["attempts"] == 0
                        assert fire(108, at_ms=at_ms + 100)["phase"] == "succeeded"
                        assert posts() == 1 and not export.done()
                    finally:
                        proxy.hold_export = False
                        proxy.resume_export.set()
                    assert export.result(timeout=5) == schedule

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

                # Logout cancels everything and clears the login record and stale capacity errors.
                maintain("logout")
                until(lambda: ended(e, "已取消") and rpc({"command": "jobs"}) == [])
                st_after_logout = rpc({"command": "status"})
                assert st_after_logout["login_lost_at_ms"] is None
                assert st_after_logout["read_error"] is None
                assert st_after_logout["counts_at_ms"] is None

                # A -> B -> A during an in-flight rejection must not revive an old retry.
                def switch_back():
                    maintain("use_profile", id="3113")
                    maintain("use_profile", id="3112")

                maintain("use_profile", id="3112")
                proxy.post_reply, count = "选课失败:未开放", posts()
                end = delayed_fire(switch_back, attempts=2)
                assert (end["phase"], posts()) == ("cancelled", count + 1), end

                # A page refresh alone must not cancel the retry or invalidate the new page.
                proxy.post_reply = "选课失败:同时打开多个选课页面，请至最新页面进行操作"
                assert delayed_fire(lambda: maintain("sync_selected"))["phase"] == "failed"
                assert rpc({"command": "status"})["context_ready"]
                proxy.post_reply = "选课失败:未开放"
                assert delayed_fire(lambda: maintain("sync_selected"), attempts=2)["attempts"] == 2

                # Each new session starts with the same first page generation.
                def replace_session():
                    maintain("logout")
                    maintain("use_profile", id="3113")

                replace_session()
                proxy.post_reply = "选课失败:同时打开多个选课页面，请至最新页面进行操作"
                assert delayed_fire(replace_session)["phase"] == "failed"
                assert rpc({"command": "status"})["context_ready"]
                proxy.login_lost = True
                assert delayed_fire(replace_session)["phase"] == "unknown"
                assert rpc({"command": "status"})["login_lost_at_ms"] is None
                proxy.login_lost = False

                # The last POST rotates a cookie. No subsequent maintenance can flush it.
                proxy.rotate_cookie, proxy.post_reply = True, "选课成功"
                maintain("use_profile", id="3112")
                assert fire(106)["phase"] == "succeeded"

                def cookie_saved():
                    file = cwd / "cache/cookies.json"
                    if not file.exists():
                        return False
                    cookies = json.loads(file.read_text())["cookies"]
                    return {c["name"]: c["value"] for c in cookies}.get("SESSION") == "refreshed"

                until(cookie_saved)
                assert not proxy.errors, proxy.errors
                daemon.terminate()
                assert daemon.wait(timeout=10) == 0
                # Snapshots remain usable after shutdown.
                cache = cwd / "cache"
                assert cookie_saved()
                mapping = json.loads((cache / "mapping_3112.json").read_text())
                assert mapping["lessons"][0]["no"] == "ABC_001"
                selected = json.loads((cache / "selected_3112.json").read_text())
                assert selected["selected"] == {"105": True}
                print(
                    "PASS: tcp, poll, remote catalog, concurrent submit, lock, profile guard, stale name lookup, cancellation during export, shared poller, cancel boundary, reads during POST, profile switch, drop, retries, unknown, timed fire, login loss, logout, stale replies, cookie rotation, cleanup"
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
