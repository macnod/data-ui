#!/usr/bin/env python3
"""Check a Data UI model file against a running Data UI app's compiler.

check-model.py is a worked example of scripting a Data UI app over
its REST API (Python 3 standard library only, nothing to install) and
a headless front door to Model Bank's Check button: it answers "does
this model compile?" from a client script or a CI job.

It never parses the model itself. A validator written a second time,
in Python, would be a second compiler, free to drift from the real
one. Instead the text goes, untouched, to the app's own :check-model
action hook, which runs the validator Deploy and Generate run
(validate-deploy-model-text: a closed-vocabulary read, then
validate-model). Same engine, same verdict string, zero drift.

Usage

    check-model.py [--config PATH] <model-file>

    <model-file>   a Data UI model file (Lisp source), or - for stdin
    --config PATH  the settings file (see below)

Exit status

    0  the model compiles; prints "compiles"
    1  the model does not compile; prints "failed: <the compiler's
       message>". Also 1 when the app answered with a status this
       script does not know: the raw answer goes to stderr, so a
       changed API can never pass a broken model through a CI gate.
    2  nothing was checked: usage, configuration, file, network, or
       HTTP error; the reason goes to stderr

Configuration

The app's address and the account to sign in with come from a file
and the environment, never from the command line: arguments are
visible to every user in ps and land in shell history and CI
transcripts. The file is INI:

    [data-ui]
    url = https://modelbank.example.com
    username = alice
    password = ...

url is the app's origin (scheme and host, nothing more); username and
password are an ordinary account. No special role is needed: Check is
roleless. An optional scratch_name names the scratch row described
below. Values are read verbatim but for surrounding whitespace (no
inline comments, no % interpolation), so a password may contain # or %.

The file is looked for at --config PATH, else at the path in
$DATA_UI_CHECK_CONF, else at ~/.config/data-ui/check.conf. Keys are
read from the [data-ui] section, else from [DEFAULT]. The default
path is optional (the environment alone can configure the script); a
path named explicitly and missing is an error.

Environment variables override the file; an empty one counts as
unset:

    DATA_UI_URL           the app's origin
    DATA_UI_USERNAME      the account name
    DATA_UI_PASSWORD      its password
    DATA_UI_SCRATCH_NAME  the name of the scratch row

Give the file mode 600: it holds a password. A file that lets group
or others read it draws a warning on stderr and is still used.

What it does

1. Signs in: POST /api/login returns an access token.
2. Finds the caller's scratch row on the app's models type, creating
   it on first use. Buttons act on a saved row, so a check needs one.
   The row is named check-scratch-<username> unless scratch_name says
   otherwise, and it is created without roles, which makes it private
   to its creator and admin: it never shows in anyone's gallery. A
   name per account keeps accounts from colliding on models.name,
   which is unique.
3. Posts the file's text to POST /api/actions on that row's check
   button. The row's own stored model is never written; the check
   runs on the text in the request.
4. Reads the verdict: complete means the model compiles, failed means
   it does not.

Notes

- Every call that reaches a verdict writes one row to the app's usage
  log. That is the accepted cost of a CI loop.
- Two runs under one account at the same instant can collide on the
  scratch row's status. The second gets HTTP 400, "Action already in
  progress", and exits 2. It never reports a wrong verdict.
- A model that passes Check can still fail a full deploy. Check runs
  the validator Deploy runs before handing off; the top-level settings
  and the later compile stages are the deploy's to check.
"""
import argparse
import configparser
import json
import os
import pathlib
import stat
import sys
import traceback
import urllib.error
import urllib.parse
import urllib.request

EXIT_COMPILES = 0  # the model compiles
EXIT_INVALID = 1  # the model does not compile, or the answer was unknown
EXIT_ERROR = 2  # nothing was checked: usage, config, file, network, HTTP

# Seconds allowed for every request, connecting and reading alike.
TIMEOUT_SECONDS = 30

DEFAULT_CONFIG_PATH = "~/.config/data-ui/check.conf"
CONFIG_SECTION = "data-ui"
# Settings key -> the environment variable that overrides it.
ENV_OVERRIDES = {
    "url": "DATA_UI_URL",
    "username": "DATA_UI_USERNAME",
    "password": "DATA_UI_PASSWORD",
    "scratch_name": "DATA_UI_SCRATCH_NAME",
}
# The most that is printed of a server's error body.
ERROR_BODY_LIMIT = 4000
# Passwords at least this long are struck out of error output; a
# shorter one would only garble the message (every "a" of a one-letter
# password) without protecting anything.
REDACT_MIN_LENGTH = 4


class CheckError(Exception):
    """Nothing was checked: a usage, configuration, file, network, or HTTP
    problem. The message is one line; detail, when set, is the server's
    answer and is printed under the message."""

    def __init__(self, message, detail=""):
        super().__init__(message)
        self.detail = detail


# ---------------------------------------------------------------------------
# Settings
# ---------------------------------------------------------------------------

def config_path(config_arg):
    """(path, explicitly named): --config, else $DATA_UI_CHECK_CONF, else
    the default path."""
    if config_arg:
        return pathlib.Path(config_arg).expanduser(), True
    from_env = os.environ.get("DATA_UI_CHECK_CONF", "")
    if from_env.strip():
        return pathlib.Path(from_env).expanduser(), True
    return pathlib.Path(DEFAULT_CONFIG_PATH).expanduser(), False


def warn_if_exposed(path):
    """Warn when PATH lets group or others at a file that holds a password."""
    try:
        mode = path.stat().st_mode
    except OSError:
        return
    if mode & (stat.S_IRWXG | stat.S_IRWXO):
        print("check-model: warning: {} is accessible to group or others; "
              "chmod 600 it, it holds a password".format(path),
              file=sys.stderr)


def read_config_file(path, explicit):
    """The settings file's keys, or {} when the optional default is absent."""
    if not path.exists():
        if explicit:
            raise CheckError("config file not found: {}".format(path))
        return {}
    if not path.is_file():
        raise CheckError(
            "config file is not a regular file: {}".format(path))
    warn_if_exposed(path)
    parser = configparser.ConfigParser(interpolation=None)
    try:
        with path.open(encoding="utf-8") as handle:
            parser.read_file(handle)
    except (OSError, UnicodeDecodeError, configparser.Error) as exc:
        raise CheckError(
            "cannot read config file {}: {}".format(path, exc)) from None
    if parser.has_section(CONFIG_SECTION):
        return dict(parser[CONFIG_SECTION])
    return dict(parser.defaults())


def load_settings(config_arg):
    """url, username, password, scratch_name: from the settings file, then
    the environment."""
    path, explicit = config_path(config_arg)
    settings = read_config_file(path, explicit)
    for key, variable in ENV_OVERRIDES.items():
        value = os.environ.get(variable, "")
        if value.strip():
            settings[key] = value
    return settings


def required(settings, key):
    """A non-blank setting, or the error that says where to set it."""
    value = settings.get(key, "").strip()
    if not value:
        raise CheckError("{} is required: set it in the config file or "
                         "in {}".format(key, ENV_OVERRIDES[key]))
    return value


def app_url(settings):
    """The app's origin: http or https, a host, nothing else, and no
    trailing slash."""
    url = required(settings, "url")
    parts = urllib.parse.urlsplit(url)
    if (parts.scheme not in ("http", "https") or not parts.netloc
            or parts.path not in ("", "/") or parts.query or parts.fragment):
        raise CheckError(
            "url must be the app's origin, scheme and host only (for "
            "example https://modelbank.example.com); got {!r}".format(url))
    return url.rstrip("/")


# ---------------------------------------------------------------------------
# The model file
# ---------------------------------------------------------------------------

def read_model_text(model_file):
    """The model file's text as UTF-8, or stdin's when MODEL_FILE is "-".
    Bytes first, decoded once: the text reaches the app as written, with
    its own line endings."""
    if model_file == "-":
        source = "stdin"
        raw = sys.stdin.buffer.read()
    else:
        source = model_file
        try:
            raw = pathlib.Path(model_file).read_bytes()
        except (OSError, ValueError) as exc:
            reason = getattr(exc, "strerror", None) or exc
            raise CheckError("cannot read model file {}: {}".format(
                model_file, reason)) from None
    try:
        return raw.decode("utf-8")
    except UnicodeDecodeError as exc:
        raise CheckError(
            "{} is not UTF-8 text ({})".format(source, exc)) from None


# ---------------------------------------------------------------------------
# HTTP
# ---------------------------------------------------------------------------

def shown(raw):
    """A response body for the screen: UTF-8 with undecodable bytes
    replaced, trimmed, and capped at ERROR_BODY_LIMIT."""
    text = raw.decode("utf-8", errors="replace").strip()
    if len(text) > ERROR_BODY_LIMIT:
        text = text[:ERROR_BODY_LIMIT] + " ... [truncated]"
    return text or "(empty body)"


def call(method, url, payload=None, token=None):
    """Make one API call and return its answer as parsed JSON.

    Every POST carries Content-Type: application/json, the contract the
    API documents (urllib would default to a form encoding). An error
    status is reported, never swallowed: the message names the status
    and the call, and the server's body rides along as detail.
    """
    headers = {"Accept": "application/json"}
    data = None
    if payload is not None:
        data = json.dumps(payload, ensure_ascii=False).encode("utf-8")
        headers["Content-Type"] = "application/json"
    if token:
        headers["Authorization"] = "Bearer " + token
    request = urllib.request.Request(
        url, data=data, headers=headers, method=method)
    name = "{} {}".format(method, urllib.parse.urlsplit(url).path)
    try:
        with urllib.request.urlopen(
                request, timeout=TIMEOUT_SECONDS) as response:
            raw = response.read()
    except urllib.error.HTTPError as exc:
        try:
            body = shown(exc.read())
        except Exception:
            body = "(body lost)"
        raise CheckError(
            "HTTP {} from {}".format(exc.code, name), body) from None
    except OSError as exc:
        # URLError (connection refused, name not known), timeouts, and a
        # dropped connection are all OSError under urllib.
        raise CheckError("cannot reach {} ({})".format(
            url, getattr(exc, "reason", None) or exc)) from None
    try:
        return json.loads(raw.decode("utf-8"))
    except (UnicodeDecodeError, ValueError):
        raise CheckError("the answer from {} is not JSON".format(name),
                         shown(raw)) from None


def result_of(answer, name):
    """The answer's result object, or the error that shows the whole
    answer: a shape this script does not know is never guessed at."""
    result = answer.get("result") if isinstance(answer, dict) else None
    if not isinstance(result, dict):
        raise CheckError(
            "unexpected answer from {} (the API may have changed): "
            "{}".format(name, json.dumps(answer, sort_keys=True)))
    return result


def text_of(result, key, name):
    """A non-empty string field of a result object, or the same error."""
    value = result.get(key)
    if not isinstance(value, str) or not value:
        raise CheckError(
            "unexpected answer from {} (the API may have changed): "
            "{}".format(name, json.dumps(result, sort_keys=True)))
    return value


def sign_in(url, username, password):
    """An access token for the account."""
    answer = call("POST", url + "/api/login",
                  {"username": username, "password": password})
    return text_of(result_of(answer, "/api/login"),
                   "access-token", "/api/login")


def scratch_row_id(url, token, name):
    """The id of the caller's scratch row on models, creating it on first
    use. The row is created without roles, which makes it private to its
    creator and admin. A duplicate name (another run got there first)
    is not an error: the app answers with the existing row's id."""
    query = urllib.parse.urlencode({
        "type": "models",
        "filters": json.dumps([["models", "name", "eq", name]]),
        "limit": "1",
    })
    listing = result_of(call("GET", url + "/api/list?" + query, token=token),
                        "/api/list")
    records = listing.get("records")
    if not isinstance(records, list):
        raise CheckError(
            "unexpected answer from /api/list (the API may have changed): "
            "{}".format(json.dumps(listing, sort_keys=True)))
    if records:
        first = records[0]
        if not isinstance(first, dict):
            raise CheckError(
                "unexpected answer from /api/list (the API may have "
                "changed): {}".format(json.dumps(listing, sort_keys=True)))
        return text_of(first, "id", "/api/list")
    answer = call("POST", url + "/api/insert",
                  {"type": "models", "data": {"name": name}}, token=token)
    return text_of(result_of(answer, "/api/insert"),
                   "id", "/api/insert")


def check(url, token, row_id, model_text):
    """Post the model text to the scratch row's check button and return the
    app's answer."""
    return call("POST", url + "/api/actions",
                {"type": "models", "id": row_id, "field": "check",
                 "data": {"model": model_text}}, token=token)


def verdict(answer):
    """(exit status, stdout line, stderr text) for an /api/actions answer.

    complete: the model compiles. failed: it does not, and the
    compiler's message rides stdout for the caller to show. Anything
    else, a status this script does not know or a shape it cannot read,
    is reported raw and exits 1. Never 0: a changed API must not pass a
    broken model through a CI gate.
    """
    result = answer.get("result") if isinstance(answer, dict) else None
    status = result.get("status") if isinstance(result, dict) else None
    if status == "complete":
        return EXIT_COMPILES, "compiles", ""
    if status == "failed":
        message = result.get("message", "")
        if message == []:  # the wire spelling of a nil :message
            message = ""
        # Any other shape is shown as it came, not dropped.
        if not isinstance(message, str):
            message = json.dumps(message)
        return EXIT_INVALID, "failed: " + message, ""
    return EXIT_INVALID, "", (
        "unexpected answer from /api/actions (the API may have changed): "
        "{}".format(json.dumps(answer, sort_keys=True)))


# ---------------------------------------------------------------------------
# Entry point
# ---------------------------------------------------------------------------

def hide(text, password):
    """TEXT with the password struck out of it: the one secret that must
    never reach a log or a transcript."""
    if password and len(password) >= REDACT_MIN_LENGTH:
        return text.replace(password, "***")
    return text


def report(exc, password):
    """Print a CheckError to stderr, the server's answer under the message
    when there is one, with the password kept out of both."""
    print("check-model: " + hide(str(exc), password), file=sys.stderr)
    if exc.detail:
        for line in hide(exc.detail, password).splitlines() or [""]:
            print("  " + line, file=sys.stderr)


def main(argv=None):
    parser = argparse.ArgumentParser(
        prog="check-model.py",
        description="Check whether a Data UI model file compiles, against "
                    "a running Data UI app.",
        epilog="Settings come from a file and the environment, never from "
               "the command line. Exit status: 0 the model compiles, 1 it "
               "does not, 2 nothing was checked. The password is read from "
               "the config file or DATA_UI_PASSWORD.")
    parser.add_argument(
        "model_file", metavar="model-file",
        help="a Data UI model file, or - to read it from stdin")
    parser.add_argument(
        "--config", metavar="PATH",
        help="settings file (default: $DATA_UI_CHECK_CONF, else "
             "~/.config/data-ui/check.conf)")
    args = parser.parse_args(argv)
    password = ""
    try:
        settings = load_settings(args.config)
        url = app_url(settings)
        username = required(settings, "username")
        password = required(settings, "password")
        scratch_name = (settings.get("scratch_name", "").strip()
                        or "check-scratch-" + username)
        # Everything above is checked before the first request goes out:
        # a bad setting or an unreadable file never reaches the app.
        model_text = read_model_text(args.model_file)
        token = sign_in(url, username, password)
        row_id = scratch_row_id(url, token, scratch_name)
        status, line, problem = verdict(check(url, token, row_id, model_text))
    except CheckError as exc:
        report(exc, password)
        return EXIT_ERROR
    except Exception:
        # A fault in this script is not a verdict about the model. The
        # traceback is left for the bug report; the status says
        # "nothing was checked".
        traceback.print_exc()
        print("check-model: unexpected error, a fault in this script and "
              "not a verdict", file=sys.stderr)
        return EXIT_ERROR
    if line:
        print(line)
    if problem:
        print("check-model: " + problem, file=sys.stderr)
    return status


if __name__ == "__main__":
    sys.exit(main())
