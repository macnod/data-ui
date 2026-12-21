"""Hermetic tests for docs/examples/check-model.py.

Plain unittest, Python 3 standard library only, no Data UI app. A
threaded HTTP server on 127.0.0.1 stands in for the app and answers
the four calls the client makes. The client itself runs as a
subprocess, exactly as a script or a CI job runs it, so what is
tested is argument parsing, exit status, stdout and stderr, and the
HTTP requests as they go out. Nothing here reaches beyond the loopback
interface.

Run from the repository root:

    python3 -B -m unittest tests/scripts/test_check_model.py

(-B leaves no __pycache__ behind.)
"""
import contextlib
import http.server
import json
import os
import pathlib
import socket
import subprocess
import sys
import tempfile
import threading
import unittest
import urllib.parse
import uuid

REPO_ROOT = pathlib.Path(__file__).resolve().parents[2]
SCRIPT = REPO_ROOT / "docs" / "examples" / "check-model.py"

USERNAME = "alice"
PASSWORD = "hunter2-secret"
TOKEN = "token-0123456789"

# Text a JSON body has to carry intact: non-ASCII, an em dash, quotes,
# a comment line, and newlines.
MODEL = """;; A model with characters a JSON body must carry intact
'(:title "T\u00ebst \u2014 model" :name "cm-test" :version "0.1"
  :types (:notes (:table t
    :fields (:body (:type :text)))))
"""

# What the client asks for when it looks for its scratch row.
def scratch_query(name):
    return urllib.parse.urlencode({
        "type": "models",
        "filters": json.dumps([["models", "name", "eq", name]]),
        "limit": "1",
    })


class Request:
    """One request as the stand-in received it."""

    def __init__(self, method, target, headers, body):
        self.method = method
        self.target = target  # the request target: path and query
        self.headers = {name.lower(): value
                        for name, value in headers.items()}
        self.body = body  # raw bytes

    @property
    def path(self):
        return urllib.parse.urlsplit(self.target).path

    def json(self):
        return json.loads(self.body.decode("utf-8"))

    def __repr__(self):
        return "Request({} {})".format(self.method, self.target)


class FakeApp:
    """A scripted stand-in for a Data UI app.

    It answers the four calls check-model.py makes (/api/login,
    /api/list, /api/insert, /api/actions) from attributes a test can
    set, and records every request in `requests`, in arrival order.
    `overrides` maps a path to the (status code, body) a test scripts
    in place of the normal answer; a body that is bytes goes out as
    is, anything else is JSON.
    """

    def __init__(self, url):
        self.url = url
        self.requests = []
        self.records = []  # the scratch-row lookup's answer
        self.inserted_id = str(uuid.uuid4())
        self.actions_result = {"status": "complete", "keep-open": True}
        self.overrides = {}

    def fail(self, path, code, body):
        """Script an error answer for PATH."""
        self.overrides[path] = (code, body)

    def answer(self, target):
        """(status code, body) for a request to TARGET."""
        path = urllib.parse.urlsplit(target).path
        if path in self.overrides:
            return self.overrides[path]
        if path == "/api/login":
            return 200, {"status": "success",
                         "result": {"access-token": TOKEN,
                                    "refresh-token": "refresh-token"}}
        if path == "/api/list":
            return 200, {"status": "success", "result": {
                "records": self.records}}
        if path == "/api/insert":
            return 200, {"status": "success",
                         "result": {"id": self.inserted_id,
                                    "inserted": True}}
        if path == "/api/actions":
            return 200, {"status": "success", "result": self.actions_result}
        return 404, {"status": "fail", "status-code": 404,
                     "error": "no such endpoint: " + path}

    def sent_to(self, path):
        """The one request sent to PATH (the list's query ignored)."""
        sent = [r for r in self.requests if r.path == path]
        if len(sent) != 1:
            raise AssertionError(
                "expected one request to {}, got {!r}".format(
                    path, self.requests))
        return sent[0]


class Handler(http.server.BaseHTTPRequestHandler):
    """Serves one FakeApp: every request is recorded, then answered."""

    def do_GET(self):
        self.serve()

    def do_POST(self):
        self.serve()

    def serve(self):
        app = self.server.app
        length = int(self.headers.get("Content-Length") or 0)
        body = self.rfile.read(length) if length else b""
        app.requests.append(
            Request(self.command, self.path, self.headers, body))
        code, payload = app.answer(self.path)
        data = (payload if isinstance(payload, bytes)
                else json.dumps(payload).encode("utf-8"))
        self.send_response(code)
        self.send_header("Content-Type", "application/json")
        self.send_header("Content-Length", str(len(data)))
        self.end_headers()
        self.wfile.write(data)

    def log_message(self, format, *args):
        pass  # the stand-in keeps quiet under unittest


@contextlib.contextmanager
def fake_app():
    """A FakeApp served on a loopback port of its own, for the block."""
    server = http.server.ThreadingHTTPServer(("127.0.0.1", 0), Handler)
    server.daemon_threads = True
    app = FakeApp("http://127.0.0.1:{}".format(server.server_address[1]))
    server.app = app
    thread = threading.Thread(target=server.serve_forever, daemon=True)
    thread.start()
    try:
        yield app
    finally:
        server.shutdown()
        server.server_close()
        thread.join(timeout=10)


def closed_port():
    """A loopback port nothing listens on."""
    with socket.socket() as probe:
        probe.bind(("127.0.0.1", 0))
        return probe.getsockname()[1]


class ClientTestCase(unittest.TestCase):
    """Shared fixtures: an empty home directory, and the client runner."""

    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.home = pathlib.Path(tmp.name)

    def file(self, name, text, mode=None):
        """Write TEXT (str or bytes) under the home directory."""
        path = self.home / name
        path.parent.mkdir(parents=True, exist_ok=True)
        if isinstance(text, bytes):
            path.write_bytes(text)
        else:
            path.write_text(text, encoding="utf-8")
        if mode is not None:
            path.chmod(mode)
        return path

    def settings_file(self, body, name="check.conf", mode=None):
        """A settings file holding BODY; return its path. Private (mode
        600) unless the test says otherwise: a proper settings file."""
        return self.file(name, body, 0o600 if mode is None else mode)

    def env(self, url=None, **settings):
        """An environment built from scratch, so nothing of the machine's
        own leaks in: HOME is the empty temp home (the default config
        path is absent), then the DATA_UI_* variables named by the
        keyword arguments (url, username, password, scratch_name,
        check_conf)."""
        env = {"HOME": str(self.home),
               "PATH": os.environ.get("PATH", ""),
               "PYTHONUTF8": "1"}
        for key, value in settings.items():
            env["DATA_UI_" + key.upper()] = value
        if url is not None:
            env["DATA_UI_URL"] = url
        return env

    def ready(self, app, **extra):
        """An environment that configures the client fully for APP."""
        env = self.env(url=app.url, username=USERNAME, password=PASSWORD)
        env.update(extra)
        return env

    def run_client(self, env, *args, stdin=""):
        """Run check-model.py with ENV and ARGS; return the run, its
        output decoded. STDIN may be text or raw bytes."""
        done = subprocess.run(
            [sys.executable, str(SCRIPT), *args],
            input=(stdin.encode("utf-8") if isinstance(stdin, str)
                   else stdin),
            capture_output=True, env=env, timeout=60)
        done.stdout = done.stdout.decode("utf-8")
        done.stderr = done.stderr.decode("utf-8")
        return done

    def model_path(self, text=MODEL):
        """A model file under the home directory; return its path."""
        return str(self.file("model.lisp", text))

    def assert_calls(self, app, expected):
        """The (method, path) pairs APP received, in order."""
        self.assertEqual(
            [(r.method, r.path) for r in app.requests], expected)


class ArgumentsAndSettingsFailFast(ClientTestCase):
    """Nothing is checked, and nothing is sent, when the run cannot be
    configured or the model file cannot be read: exit 2, the reason on
    stderr, and not one request."""

    def test_model_file_argument_is_required(self):
        with fake_app() as app:
            done = self.run_client(self.ready(app))
            self.assertEqual(done.returncode, 2)
            self.assertEqual(done.stdout, "")
            self.assertIn("usage:", done.stderr)
            self.assertIn("model-file", done.stderr)
            self.assertEqual(app.requests, [])

    def test_password_is_never_a_command_line_argument(self):
        with fake_app() as app:
            done = self.run_client(
                self.ready(app), "--password", PASSWORD, self.model_path())
            self.assertEqual(done.returncode, 2)
            self.assertEqual(done.stdout, "")
            self.assertIn("unrecognized arguments", done.stderr)
            self.assertEqual(app.requests, [])

    def test_model_file_that_does_not_exist(self):
        with fake_app() as app:
            missing = str(self.home / "no-such-model.lisp")
            done = self.run_client(self.ready(app), missing)
            self.assertEqual(done.returncode, 2)
            self.assertEqual(done.stdout, "")
            self.assertIn("cannot read model file " + missing, done.stderr)
            self.assertIn("No such file or directory", done.stderr)
            self.assertEqual(app.requests, [])

    def test_model_file_that_is_a_directory(self):
        with fake_app() as app:
            done = self.run_client(self.ready(app), str(self.home))
            self.assertEqual(done.returncode, 2)
            self.assertIn("cannot read model file", done.stderr)
            self.assertEqual(app.requests, [])

    def test_model_file_that_is_not_utf8(self):
        with fake_app() as app:
            path = str(self.file("model.lisp", b"'(:a \xff\xfe)"))
            done = self.run_client(self.ready(app), path)
            self.assertEqual(done.returncode, 2)
            self.assertEqual(done.stdout, "")
            self.assertIn("is not UTF-8 text", done.stderr)
            self.assertIn(path, done.stderr)
            self.assertEqual(app.requests, [])

    def test_nothing_configured(self):
        with fake_app() as app:
            env = self.env()  # not even a url
            done = self.run_client(env, self.model_path())
            self.assertEqual(done.returncode, 2)
            self.assertIn(
                "url is required: set it in the config file or in "
                "DATA_UI_URL", done.stderr)
            done = self.run_client(self.env(url=app.url), self.model_path())
            self.assertIn("username is required", done.stderr)
            self.assertIn("DATA_UI_USERNAME", done.stderr)
            done = self.run_client(
                self.env(url=app.url, username=USERNAME), self.model_path())
            self.assertIn("password is required", done.stderr)
            self.assertIn("DATA_UI_PASSWORD", done.stderr)
            self.assertEqual(app.requests, [])

    def test_blank_settings_count_as_missing(self):
        with fake_app() as app:
            env = self.env(url=app.url, username="   ", password="\t")
            done = self.run_client(env, self.model_path())
            self.assertEqual(done.returncode, 2)
            self.assertIn("username is required", done.stderr)
            # An empty value in the file is no setting either
            config = self.settings_file(
                "[data-ui]\nurl = {}\nusername = \n".format(app.url))
            done = self.run_client(
                self.env(password=PASSWORD), "--config", str(config),
                self.model_path())
            self.assertEqual(done.returncode, 2)
            self.assertIn("username is required", done.stderr)
            self.assertEqual(app.requests, [])

    def test_url_must_be_the_origin(self):
        with fake_app() as app:
            for url in ("modelbank.example.com", "ftp://modelbank.example.com",
                        "https://modelbank.example.com/api",
                        "https://modelbank.example.com?x=1",
                        "https://modelbank.example.com#top", "https://"):
                with self.subTest(url=url):
                    done = self.run_client(
                        self.ready(app, DATA_UI_URL=url),
                        self.model_path())
                    self.assertEqual(done.returncode, 2)
                    self.assertEqual(done.stdout, "")
                    self.assertIn("url must be the app's origin", done.stderr)
                    self.assertIn(repr(url), done.stderr)
            self.assertEqual(app.requests, [])

    def test_named_settings_file_that_does_not_exist(self):
        with fake_app() as app:
            env = self.ready(app)
            env.pop("DATA_UI_URL")
            env.pop("DATA_UI_USERNAME")
            env.pop("DATA_UI_PASSWORD")
            missing = str(self.home / "elsewhere.conf")
            done = self.run_client(env, "--config", missing,
                                   self.model_path())
            self.assertEqual(done.returncode, 2)
            self.assertIn("config file not found: " + missing,
                          done.stderr)
            done = self.run_client(
                self.ready(app, DATA_UI_CHECK_CONF=missing),
                self.model_path())
            self.assertEqual(done.returncode, 2)
            self.assertIn("config file not found: " + missing,
                          done.stderr)
            self.assertEqual(app.requests, [])

    def test_named_settings_file_that_cannot_be_read(self):
        with fake_app() as app:
            done = self.run_client(
                self.ready(app), "--config", str(self.home),
                self.model_path())
            self.assertEqual(done.returncode, 2)
            self.assertIn("is not a regular file", done.stderr)
            for body in ("[data-ui]\nurl\n",  # a line with no =
                         "url = http://x\n"):  # no section header
                with self.subTest(body=body):
                    broken = self.settings_file(body)
                    done = self.run_client(
                        self.ready(app), "--config", str(broken),
                        self.model_path())
                    self.assertEqual(done.returncode, 2)
                    self.assertIn("cannot read config file " + str(broken),
                                  done.stderr)
            done = self.run_client(
                self.ready(app), "--config",
                str(self.file("broken.conf", b"\xff\xfe")), self.model_path())
            self.assertEqual(done.returncode, 2)
            self.assertIn("cannot read config file", done.stderr)
            self.assertEqual(app.requests, [])

    def test_unreadable_stdin_is_not_utf8(self):
        with fake_app() as app:
            done = self.run_client(self.ready(app), "-", stdin=b"\xff\xfe")
            self.assertEqual(done.returncode, 2)
            self.assertIn("is not UTF-8 text", done.stderr)
            self.assertEqual(app.requests, [])


class SettingsPrecedence(ClientTestCase):
    """Where each setting comes from: the settings file, [data-ui] over
    [DEFAULT], and the environment over both."""

    def test_settings_file_supplies_everything(self):
        with fake_app() as app:
            config = self.settings_file(
                "[data-ui]\n"
                "url = {}\n"
                "username = bob\n"
                "password = ini-secret\n"
                "scratch_name = bobs-row\n".format(app.url))
            done = self.run_client(self.env(), "--config", str(config),
                                   self.model_path())
            self.assertEqual((done.returncode, done.stdout, done.stderr),
                             (0, "compiles\n", ""))
            self.assertEqual(app.sent_to("/api/login").json(),
                             {"username": "bob", "password": "ini-secret"})
            self.assertEqual(app.sent_to("/api/list").target,
                             "/api/list?" + scratch_query("bobs-row"))

    def test_environment_overrides_the_file(self):
        with fake_app() as named, fake_app() as chosen:
            config = self.settings_file(
                "[data-ui]\nurl = {}\nusername = bob\n"
                "password = ini-secret\nscratch_name = bobs-row\n".format(
                    named.url))
            done = self.run_client(
                self.env(url=chosen.url, username=USERNAME, password=PASSWORD,
                         scratch_name="alice-row"),
                "--config", str(config), self.model_path())
            self.assertEqual((done.returncode, done.stderr), (0, ""))
            self.assertEqual(named.requests, [])
            self.assertEqual(chosen.sent_to("/api/login").json(),
                             {"username": USERNAME, "password": PASSWORD})
            self.assertEqual(chosen.sent_to("/api/list").target,
                             "/api/list?" + scratch_query("alice-row"))

    def test_empty_environment_variable_counts_as_unset(self):
        with fake_app() as app:
            config = self.settings_file(
                "[data-ui]\nurl = {}\nusername = bob\n"
                "password = ini-secret\n".format(app.url))
            done = self.run_client(
                self.env(username="", password="   "),
                "--config", str(config), self.model_path())
            self.assertEqual((done.returncode, done.stderr), (0, ""))
            self.assertEqual(app.sent_to("/api/login").json(),
                             {"username": "bob", "password": "ini-secret"})

    def test_default_section_is_the_fallback(self):
        with fake_app() as app:
            config = self.settings_file(
                "[DEFAULT]\nurl = {}\nusername = bob\n"
                "password = ini-secret\n".format(app.url))
            done = self.run_client(self.env(), "--config", str(config),
                                   self.model_path())
            self.assertEqual((done.returncode, done.stderr), (0, ""))
            self.assertEqual(app.sent_to("/api/login").json()["username"],
                             "bob")

    def test_data_ui_section_wins_over_default(self):
        with fake_app() as app:
            config = self.settings_file(
                "[DEFAULT]\nurl = {}\nusername = carol\n"
                "password = ini-secret\n"
                "[data-ui]\nusername = bob\n".format(app.url))
            done = self.run_client(self.env(), "--config", str(config),
                                   self.model_path())
            self.assertEqual((done.returncode, done.stderr), (0, ""))
            self.assertEqual(app.sent_to("/api/login").json(),
                             {"username": "bob", "password": "ini-secret"})

    def test_default_path_is_optional_and_quiet(self):
        with fake_app() as app:
            # No file at ~/.config/data-ui/check.conf: the environment
            # alone configures the client.
            done = self.run_client(self.ready(app), self.model_path())
            self.assertEqual((done.returncode, done.stderr), (0, ""))

    def test_settings_file_at_the_default_path(self):
        with fake_app() as app:
            self.settings_file(
                "[data-ui]\nurl = {}\nusername = bob\n"
                "password = ini-secret\n".format(app.url),
                name=pathlib.Path(".config/data-ui/check.conf"))
            done = self.run_client(self.env(), self.model_path())
            self.assertEqual((done.returncode, done.stderr), (0, ""))
            self.assertEqual(app.sent_to("/api/login").json()["username"],
                             "bob")

    def test_settings_file_named_in_the_environment(self):
        with fake_app() as app:
            config = self.settings_file(
                "[data-ui]\nurl = {}\nusername = bob\n"
                "password = ini-secret\n".format(app.url))
            done = self.run_client(self.env(check_conf=str(config)),
                                   self.model_path())
            self.assertEqual((done.returncode, done.stderr), (0, ""))
            self.assertEqual(app.sent_to("/api/login").json()["username"],
                             "bob")

    def test_values_are_verbatim(self):
        with fake_app() as app:
            password = "p#ss%40word ; (intact)"  # comment, percent, list
            config = self.settings_file(
                "[data-ui]\nurl = {}\nusername = bob\n"
                "password = {}\n".format(app.url, password))
            done = self.run_client(self.env(), "--config", str(config),
                                   self.model_path())
            self.assertEqual((done.returncode, done.stderr), (0, ""))
            self.assertEqual(app.sent_to("/api/login").json()["password"],
                             password)

    def test_scratch_name_defaults_to_the_account(self):
        with fake_app() as app:
            done = self.run_client(
                self.ready(app, DATA_UI_USERNAME="bob"), self.model_path())
            self.assertEqual(done.returncode, 0)
            self.assertEqual(
                app.sent_to("/api/login").json()["username"], "bob")
            self.assertEqual(
                app.sent_to("/api/list").target,
                "/api/list?" + scratch_query("check-scratch-bob"))

    def test_world_readable_settings_file_draws_a_warning(self):
        with fake_app() as app:
            body = ("[data-ui]\nurl = {}\nusername = bob\n"
                    "password = ini-secret\n".format(app.url))
            exposed = self.settings_file(body, mode=0o644)
            done = self.run_client(self.env(), "--config", str(exposed),
                                   self.model_path())
            self.assertEqual(done.returncode, 0)
            self.assertEqual(done.stdout, "compiles\n")
            self.assertIn("warning", done.stderr)
            self.assertIn(str(exposed), done.stderr)
            self.assertIn("chmod 600", done.stderr)
            self.assertNotIn("ini-secret", done.stderr)

    def test_private_settings_file_draws_no_warning(self):
        with fake_app() as app:
            body = ("[data-ui]\nurl = {}\nusername = bob\n"
                    "password = ini-secret\n".format(app.url))
            private = self.settings_file(body, mode=0o600)
            done = self.run_client(self.env(), "--config", str(private),
                                   self.model_path())
            self.assertEqual((done.returncode, done.stderr), (0, ""))


class TheRestFlow(ClientTestCase):
    """Sign in, find or create the scratch row, check, read the verdict."""

    def test_existing_scratch_row_is_reused(self):
        with fake_app() as app:
            row = str(uuid.uuid4())
            app.records = [{"id": row, "name": "check-scratch-alice"}]
            done = self.run_client(self.ready(app), self.model_path())
            self.assertEqual((done.returncode, done.stdout, done.stderr),
                             (0, "compiles\n", ""))
            # Exactly three calls: sign in, look up the row, check. No
            # insert, and nothing is ever written to the row.
            self.assert_calls(app, [
                ("POST", "/api/login"), ("GET", "/api/list"),
                ("POST", "/api/actions")])
            login, listing, actions = app.requests
            self.assertEqual(login.json(),
                             {"username": USERNAME, "password": PASSWORD})
            self.assertNotIn("authorization", login.headers)
            # The lookup is by exact name, one row asked for
            self.assertEqual(
                             urllib.parse.parse_qs(
                                 urllib.parse.urlsplit(listing.target).query),
                             {"type": ["models"],
                              "filters": [json.dumps(
                                  [["models", "name", "eq",
                                    "check-scratch-alice"]])],
                              "limit": ["1"]})
            self.assertEqual(listing.headers["authorization"],
                             "Bearer " + TOKEN)
            self.assertEqual(actions.json(), {
                "type": "models", "id": row, "field": "check",
                "data": {"model": MODEL}})
            self.assertEqual(actions.headers["authorization"],
                             "Bearer " + TOKEN)

    def test_missing_scratch_row_is_created_private(self):
        with fake_app() as app:
            app.actions_result = {"status": "failed",
                                  "message": "model text is empty"}
            done = self.run_client(
                self.ready(app), self.model_path(text=""))
            self.assertEqual((done.returncode, done.stdout, done.stderr),
                             (1, "failed: model text is empty\n", ""))
            self.assert_calls(app, [
                ("POST", "/api/login"), ("GET", "/api/list"),
                ("POST", "/api/insert"), ("POST", "/api/actions")])
            insert = app.sent_to("/api/insert")
            # No roles: the row is private to its creator and admin
            self.assertEqual(insert.json(),
                             {"type": "models",
                              "data": {"name": "check-scratch-alice"}})
            self.assertNotIn("roles", insert.json())
            self.assertNotIn("roles", insert.json()["data"])
            self.assertEqual(insert.headers["authorization"],
                             "Bearer " + TOKEN)
            self.assertEqual(app.sent_to("/api/actions").json()["id"],
                             app.inserted_id)

    def test_insert_that_finds_the_row_already_there_is_fine(self):
        with fake_app() as app:
            # Another run created the row between the lookup and the
            # insert: the app answers with the existing row.
            existing = str(uuid.uuid4())
            app.overrides["/api/insert"] = (
                200, {"status": "success",
                      "result": {"id": existing, "inserted": False}})
            done = self.run_client(self.ready(app), self.model_path())
            self.assertEqual(done.returncode, 0)
            self.assertEqual(app.sent_to("/api/actions").json()["id"],
                             existing)

    def test_every_post_carries_the_json_content_type(self):
        with fake_app() as app:
            done = self.run_client(self.ready(app), self.model_path())
            self.assertEqual(done.returncode, 0)
            posts = [r for r in app.requests if r.method == "POST"]
            self.assertEqual([r.path for r in posts],
                             ["/api/login", "/api/insert", "/api/actions"])
            for post in posts:
                self.assertEqual(post.headers["content-type"],
                                 "application/json", post)
            self.assertEqual(app.sent_to("/api/list").body, b"")
            self.assertNotIn("content-type", app.sent_to("/api/list").headers)

    def test_model_text_travels_untouched(self):
        with fake_app() as app:
            text = (";; caf\u00e9 \u2014 \u201cquoted\u201d\r\n"
                    "'(:a \"b\\\\c\" :d #.(e))\n(f\"o\" \"bar\")\n")
            done = self.run_client(self.ready(app),
                                   self.model_path(text=text))
            self.assertEqual(done.returncode, 0)
            self.assertEqual(app.sent_to("/api/actions").json()["data"],
                             {"model": text})

    def test_stdin_as_the_model_file(self):
        with fake_app() as app:
            done = self.run_client(self.ready(app), "-", stdin=MODEL)
            self.assertEqual((done.returncode, done.stdout, done.stderr),
                             (0, "compiles\n", ""))
            self.assertEqual(app.sent_to("/api/actions").json()["data"],
                             {"model": MODEL})

    def test_failed_message_is_the_compilers_own(self):
        with fake_app() as app:
            message = ("model text must be a quoted plist (leading ') \u2014 "
                       "line 1\nsecond line")
            app.actions_result = {"status": "failed", "message": message}
            done = self.run_client(self.ready(app), self.model_path())
            self.assertEqual((done.returncode, done.stderr), (1, ""))
            self.assertEqual(done.stdout, "failed: " + message + "\n")

    def test_failed_without_a_message_still_says_failed(self):
        with fake_app() as app:
            # A nil :message reaches the wire as [], and reads as no
            # message at all
            for result in ({"status": "failed"},
                           {"status": "failed", "message": []}):
                with self.subTest(result=result):
                    app.actions_result = result
                    done = self.run_client(self.ready(app),
                                           self.model_path())
                    self.assertEqual(done.returncode, 1)
                    self.assertEqual(done.stdout, "failed: \n")
            # A message of some other shape is shown, not dropped
            app.actions_result = {"status": "failed", "message": {"a": 1}}
            done = self.run_client(self.ready(app), self.model_path())
            self.assertEqual(done.stdout, 'failed: {"a": 1}\n')


class ProtocolChanges(ClientTestCase):
    """An answer this script does not know is never guessed at: a verdict
    it cannot read exits 1, and a broken envelope before the check
    exits 2. Neither is ever 0."""

    def test_unknown_verdict_exits_1_with_the_raw_answer(self):
        with fake_app() as app:
            app.actions_result = {"status": "accepted", "async": True,
                                  "message": "Deploy started"}
            done = self.run_client(self.ready(app), self.model_path())
            self.assertEqual(done.returncode, 1)
            self.assertEqual(done.stdout, "")
            self.assertIn("unexpected answer from /api/actions", done.stderr)
            self.assertIn('"accepted"', done.stderr)

    def test_verdict_that_is_not_an_object_exits_1(self):
        with fake_app() as app:
            app.overrides["/api/actions"] = (
                200, {"status": "success", "result": []})
            done = self.run_client(self.ready(app), self.model_path())
            self.assertEqual(done.returncode, 1)
            self.assertEqual(done.stdout, "")
            self.assertIn("unexpected answer from /api/actions", done.stderr)

    def test_failure_envelope_on_a_200_exits_1(self):
        with fake_app() as app:
            app.overrides["/api/actions"] = (
                200, {"status": "fail", "error": "something else"})
            done = self.run_client(self.ready(app), self.model_path())
            self.assertEqual(done.returncode, 1)
            self.assertEqual(done.stdout, "")
            self.assertIn('"fail"', done.stderr)

    def test_login_without_a_token_exits_2(self):
        with fake_app() as app:
            app.overrides["/api/login"] = (
                200, {"status": "success", "result": {}})
            done = self.run_client(self.ready(app), self.model_path())
            self.assertEqual((done.returncode, done.stdout), (2, ""))
            self.assertIn("unexpected answer from /api/login", done.stderr)
            self.assert_calls(app, [("POST", "/api/login")])

    def test_listing_without_records_exits_2_before_any_insert(self):
        with fake_app() as app:
            app.overrides["/api/list"] = (
                200, {"status": "success", "result": {}})
            done = self.run_client(self.ready(app), self.model_path())
            self.assertEqual(done.returncode, 2)
            self.assertIn("unexpected answer from /api/list", done.stderr)
            self.assert_calls(
                app, [("POST", "/api/login"), ("GET", "/api/list")])

    def test_record_without_an_id_exits_2(self):
        with fake_app() as app:
            app.records = [{"name": "check-scratch-alice"}]
            done = self.run_client(self.ready(app), self.model_path())
            self.assertEqual(done.returncode, 2)
            self.assertIn("unexpected answer from /api/list", done.stderr)

    def test_insert_without_an_id_exits_2(self):
        with fake_app() as app:
            app.overrides["/api/insert"] = (
                200, {"status": "success", "result": {"inserted": True}})
            done = self.run_client(self.ready(app), self.model_path())
            self.assertEqual(done.returncode, 2)
            self.assertIn("unexpected answer from /api/insert", done.stderr)
            self.assertNotIn("/api/actions", [r.path for r in app.requests])


class FailuresOnTheWire(ClientTestCase):
    """An HTTP error is reported with the server's own answer and exits 2:
    a call that was rejected is not a verdict about the model."""

    def test_rejected_login(self):
        with fake_app() as app:
            app.fail("/api/login", 401, {
                "status": "fail", "status-code": 401,
                "error": "Invalid username or password"})
            done = self.run_client(self.ready(app), self.model_path())
            self.assertEqual((done.returncode, done.stdout), (2, ""))
            self.assertIn("HTTP 401 from POST /api/login", done.stderr)
            self.assertIn("Invalid username or password", done.stderr)
            self.assertNotIn(PASSWORD, done.stderr)
            self.assert_calls(app, [("POST", "/api/login")])

    def test_rejected_login_that_echoes_the_request_hides_the_password(self):
        with fake_app() as app:
            app.fail("/api/login", 401, {
                "status": "fail", "status-code": 401, "error": "denied",
                "request": {"username": USERNAME, "password": PASSWORD}})
            done = self.run_client(self.ready(app), self.model_path())
            self.assertEqual((done.returncode, done.stdout), (2, ""))
            self.assertIn("denied", done.stderr)
            self.assertIn(USERNAME, done.stderr)
            self.assertNotIn(PASSWORD, done.stdout + done.stderr)
            self.assertIn('"***"', done.stderr)

    def test_rejected_action(self):
        with fake_app() as app:
            message = ("Action already in progress for :MODELS "
                       + str(uuid.uuid4()) + " field :CHECK.")
            app.fail("/api/actions", 400, {
                "status": "fail", "status-code": 400, "error": message})
            done = self.run_client(self.ready(app), self.model_path())
            self.assertEqual((done.returncode, done.stdout), (2, ""))
            # Not "failed: ..." — the model was never judged
            self.assertIn("HTTP 400 from POST /api/actions", done.stderr)
            self.assertIn(message, done.stderr)
            self.assertIn("Action already in progress", done.stderr)

    def test_rejected_action_with_a_500(self):
        with fake_app() as app:
            app.fail("/api/actions", 500, {
                "status": "fail", "status-code": 500,
                "error": "Database error 23505"})
            done = self.run_client(self.ready(app), self.model_path())
            self.assertEqual((done.returncode, done.stdout), (2, ""))
            self.assertIn("HTTP 500 from POST /api/actions", done.stderr)
            self.assertIn("Database error 23505", done.stderr)

    def test_rejected_insert(self):
        with fake_app() as app:
            app.fail("/api/insert", 500, {
                "status": "fail", "status-code": 500,
                "error": "Database error 23505"})
            done = self.run_client(self.ready(app), self.model_path())
            self.assertEqual((done.returncode, done.stdout), (2, ""))
            self.assertIn("HTTP 500 from POST /api/insert", done.stderr)
            self.assertIn("Database error 23505", done.stderr)

    def test_error_body_that_is_not_json(self):
        with fake_app() as app:
            app.fail("/api/actions", 502, b"<html><body>Bad gateway"
                                             b" \xe2\x80\x94 try again"
                                             b"</body></html>")
            done = self.run_client(self.ready(app), self.model_path())
            self.assertEqual((done.returncode, done.stdout), (2, ""))
            self.assertIn("HTTP 502 from POST /api/actions", done.stderr)
            self.assertIn("<html><body>Bad gateway \u2014 try again",
                          done.stderr)

    def test_error_body_that_is_empty(self):
        with fake_app() as app:
            app.fail("/api/login", 401, b"")
            done = self.run_client(self.ready(app), self.model_path())
            self.assertEqual(done.returncode, 2)
            self.assertIn("HTTP 401 from POST /api/login", done.stderr)
            self.assertIn("(empty body)", done.stderr)

    def test_app_that_cannot_be_reached(self):
        with fake_app() as app:
            url = "http://127.0.0.1:{}".format(closed_port())
            done = self.run_client(self.ready(app, DATA_UI_URL=url),
                                   self.model_path())
            self.assertEqual((done.returncode, done.stdout), (2, ""))
            self.assertIn("cannot reach " + url, done.stderr)
            self.assertEqual(app.requests, [])

    def test_answer_that_is_not_json(self):
        with fake_app() as app:
            app.overrides["/api/login"] = (200, b"not json at all")
            done = self.run_client(self.ready(app), self.model_path())
            self.assertEqual((done.returncode, done.stdout), (2, ""))
            self.assertIn("the answer from POST /api/login is not JSON",
                          done.stderr)
            self.assertIn("not json at all", done.stderr)
            self.assert_calls(app, [("POST", "/api/login")])


if __name__ == "__main__":
    unittest.main()
