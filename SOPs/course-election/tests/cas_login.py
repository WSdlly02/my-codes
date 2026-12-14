"""Exercise daemon login, including CAS MFA, against a local TLS proxy."""
import json
from http.server import BaseHTTPRequestHandler
from pathlib import Path
import subprocess
import tempfile
from urllib.parse import parse_qs, urlencode, urlsplit

import fixture
from fixture import ROOT, until

JWXT = "jwxt.shmtu.edu.cn"
CAS = "sso.shmtu.edu.cn"
GATEWAY = "ng.shmtu.edu.cn"
GATEWAY_PATH = "/wengine-auth/login"
GATEWAY_SERVICE = f"https://{GATEWAY}{GATEWAY_PATH}?cas_login=true"
RELAY = "relay.example.org"
OCR = "api.deepseek.com"
HOME = "/shmtu/home.action"
SERVICE = f"http://{JWXT}{HOME};jsessionid=fixture"
PAGES = json.loads((ROOT / "tests/fixtures/cas-mfa.json").read_text())["pages"]
STEPS = ["fixture-password", "fixture-choice", "fixture-totp", "fixture-trust"]


class Reply(BaseHTTPRequestHandler):
    def log_message(self, *args):
        pass

    def reply(self, body="", status=200, headers=()):
        self.send_response(status)
        self.send_header("Content-Length", str(len(body.encode())))
        for key, value in headers:
            self.send_header(key, value)
        self.end_headers()
        self.wfile.write(body.encode())

    def do_GET(self):
        host = self.headers["Host"]
        path = urlsplit(self.path).path
        mode = self.server.mode
        if (host, path) == (JWXT, HOME):
            if mode == "direct":
                location = f"https://{CAS}/cas/login?service={SERVICE}"
            elif mode == "relay":
                location = f"https://{RELAY}/new-route"
            else:
                location = f"https://{GATEWAY}{GATEWAY_PATH}?from=fixture&id=x&path=y"
            self.reply(status=302, headers=[("Location", location)])
        elif (host, path) == (RELAY, "/new-route"):
            self.reply(status=308, headers=[("Location", f"//{GATEWAY}{GATEWAY_PATH}")])
        elif (host, path) == (GATEWAY, GATEWAY_PATH):
            if mode == "loop":
                self.reply(status=302, headers=[("Location", "?loop")])
            elif mode == "copy":
                self.reply(PAGES["password"].replace('action="login"', f'action="https://{CAS}/cas/login"'))
            elif "ticket=" in self.path:
                assert self.path == f"{GATEWAY_PATH}?cas_login=true&ticket=gateway"
                assert "gateway=fixture" in self.headers["Cookie"]
                assert not self.headers.get("Content-Length") and not self.headers.get("Referer")
                self.reply(status=303, headers=[("Location", "/return")])
            else:
                query = urlencode({"service": GATEWAY_SERVICE})
                self.reply(status=302, headers=[
                    ("Set-Cookie", "gateway=fixture; Path=/; Secure"),
                    ("Location", f"https://{CAS}/cas/login?{query}"),
                ])
        elif (host, path) == (GATEWAY, "/return"):
            # After authenticating the gateway, JWXT can start another CAS round trip.
            self.reply(status=302, headers=[("Location", f"https://{CAS}/cas/login?service={SERVICE}")])
        elif (host, path) == (CAS, "/cas/login"):
            if "sso=fixture" in self.headers.get("Cookie", ""):
                self.reply(status=302, headers=[("Location", f"{SERVICE}?ticket=test")])
            else:
                self.reply(PAGES["password"])
        elif (host, path) == (CAS, "/cas/captcha"):
            self.reply(json.dumps(dict(image="data:image/png;base64,iVBORw0KGgo=", token="challenge", expiresAt=2**62)))
        elif host == JWXT and self.path == f"{HOME};jsessionid=fixture?ticket=test":
            self.reply(headers=[("Set-Cookie", "JSESSIONID=fixture; Path=/shmtu; Secure")])
        elif host == JWXT and path == "/shmtu/stdElectCourse.action":
            assert "JSESSIONID=fixture" in self.headers["Cookie"]
            if mode == "login-page":
                self.reply(PAGES["password"])
            elif mode == "denied":
                self.reply(status=302, headers=[("Location", f"https://{GATEWAY}{GATEWAY_PATH}")])
            else:
                self.reply()
        else:
            self.send_error(404)

    def do_POST(self):
        body = self.rfile.read(int(self.headers["Content-Length"]))
        if self.headers["Host"] == OCR:
            assert self.path == "/v1/chat/completions"
            assert self.headers["Authorization"] == "Bearer test-key"
            assert self.headers.get("Cookie") is None
            self.reply(json.dumps({"choices": [{"finish_reason": "stop", "message": {"content": '{"e":"4*3"}'}}]}))
            return

        assert self.headers["Host"] == CAS and self.path == "/cas/login"
        form = parse_qs(body.decode())
        step = form["execution"][0]
        self.server.steps.append(step)
        if step == "fixture-password":
            assert [form[k][0] for k in ("username", "password", "validateCode", "captchaToken")] == [self.server.username, "pass", "12", "challenge"]
            self.reply(PAGES["mfa_choice"])
        elif step == "fixture-choice":
            assert form["mfaProvider"] == ["mfa-gauth"]
            self.reply(PAGES["totp"])
        elif step == "fixture-totp":
            assert form["accountId"] == ["424242"] and len(form["token"][0]) == 6
            self.reply(PAGES["trust_device"])
        elif step == "fixture-trust":
            assert form["_eventId"] == ["skip"] and "trustDevice" not in form
            if self.server.mode == "direct":
                self.reply(status=302, headers=[("Location", f"{SERVICE}?ticket=test")])
            else:
                self.reply(status=307, headers=[
                    ("Set-Cookie", "sso=fixture; Path=/; Secure"),
                    ("Location", f"{GATEWAY_SERVICE}&ticket=gateway"),
                ])
        else:
            self.send_error(400)


if __name__ == "__main__":
    with tempfile.TemporaryDirectory() as directory:
        proxy, env = fixture.start_proxy(directory, Reply, (JWXT, GATEWAY, RELAY, CAS, OCR))
        proxy.steps = []
        env.pop("DEEPSEEK_API_KEY", None)
        env.pop("TOTP_BASE32", None)
        env["TMPDIR"] = directory
        root = Path(directory)
        daemon_dir, data = root / "daemon", root / "data"
        for folder in (daemon_dir, data):
            folder.mkdir()
        values = "USERNAME=user\nPASSWORD='pass'\nTOTP_BASE32=GEZDGNBVGY3TQOJQGEZDGNBVGY3TQOJQ\nDEEPSEEK_API_KEY=test-key\n"
        socket_path = data / "cache/runtime/daemon.sock"
        login = {"command": "maintenance", "op": "login"}

        def status():
            return fixture.post(socket_path, {"command": "status"})["data"]

        try:
            for explicit in (False, True):
                args = [fixture.DAEMON, "--data-dir", data]
                daemon_env = env.copy()
                credentials = daemon_dir / (".env" if not explicit else "other.env")
                content = values
                if explicit:
                    args += ["--credentials", credentials.name]
                    daemon_env.update(DEEPSEEK_API_KEY="test-key", TOTP_BASE32="GEZDGNBVGY3TQOJQGEZDGNBVGY3TQOJQ")
                    content = values.replace("test-key", "unused").replace("GEZDGNBVGY3TQOJQGEZDGNBVGY3TQOJQ", "invalid")
                daemon = subprocess.Popen(args, cwd=daemon_dir, env=daemon_env)
                try:
                    until(socket_path.exists)
                    assert credentials.name in fixture.post(socket_path, login, 409)
                    for username, route in [("user", "gateway"), ("rotated", "relay" if explicit else "direct")]:
                        proxy.mode = route
                        proxy.steps.clear()
                        proxy.username = username
                        credentials.write_text(content.replace("USERNAME=user", "USERNAME=" + username))
                        assert fixture.post(socket_path, login) == {"type": "logged_in"}
                        assert proxy.steps == STEPS
                        saved = json.loads((data / "cache/cookies.json").read_text())
                        assert [c["domain"] for c in saved["cookies"]] == [JWXT]

                    before = status()["logged_in_at_ms"]
                    assert before is not None
                    credentials.write_text("USERNAME=user\n")
                    assert "PASSWORD" in fixture.post(socket_path, login, 409)
                    assert status()["logged_in_at_ms"] == before
                    credentials.write_text("SECRET VALUE SHOULD NEVER APPEAR\n")
                    assert "SECRET VALUE" not in fixture.post(socket_path, login, 409)
                    assert status()["logged_in_at_ms"] == before

                    if explicit:
                        credentials.write_text(content)
                        proxy.username = "user"
                        for mode, expected, steps in [
                            ("copy", "登录表单页面", []),
                            ("loop", "跳转超过", []),
                            ("denied", "登录态验证失败", STEPS),
                            ("login-page", "仍返回密码表单", STEPS),
                        ]:
                            proxy.mode = mode
                            proxy.steps.clear()
                            assert expected in fixture.post(socket_path, login, 409)
                            assert proxy.steps == steps
                            assert status()["logged_in_at_ms"] is None
                            assert not (data / "cache/cookies.json").exists()
                finally:
                    daemon.terminate()
                    assert daemon.wait(timeout=5) == 0
            assert not proxy.errors, proxy.errors
            print("PASS: credentials, CAS MFA, direct and gateway login, cookies, fake form, loop, refused session")
        finally:
            proxy.shutdown()
            proxy.server_close()
