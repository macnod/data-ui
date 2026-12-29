#!/bin/bash
# tests/scripts/checkout-tests.sh — shell regression suite for the
# deployment-cleanup work (checkout selection, the re-exec envelope,
# locks, the remote forwarder, handoff candidates/promotion/recovery,
# routing, Model Bank quiescence/activation, and the staging update
# supervisor).
#
# Plain Bash; temporary directories; no Bats; not the legacy tests/run.
# Real local Git (bare public + private repos seeded from the CURRENT
# working tree), real flock, real filesystem/symlink/process/signal
# behavior. SSH networking, sudo, Docker, k3d, HAProxy, systemd,
# journalctl, curl, npm, psql (except the one real-PostgreSQL drain
# test), and ros are recording/stateful stubs on PATH; the remote
# forwarder's command strings are re-evaluated with the declared shell
# (bash -c) exactly as the remote login shell would reparse them. The
# ssh stub carries standard input as the real client does — `-n`
# excepted — so a remote that reads none of it costs this side its
# feed. Tests never touch real /data/data-ui profiles, snapshots,
# locks, or services — everything goes through overrides and the stub
# PATH.
#
# Usage: tests/scripts/checkout-tests.sh [test-name-substring...]
#   RUN_SLOW_SBCL=0 skips the real two-checkout SBCL load test
#   SKIP_DOCKER=1   skips the real-PostgreSQL drain test

set -u

REPO_ROOT="$(cd "$(dirname "$(dirname "$(dirname "$(readlink -f "$0")")")")" && pwd)"
REAL_HOST="$(hostname)"
ORIG_PATH="$PATH"

TOTAL=0; PASSED=0; FAILED=0; SKIPPED=0
CURRENT=""
H=""

# ---------------------------------------------------------------------------
# Tiny framework
# ---------------------------------------------------------------------------

fail() {
    echo "$*" >> "$H/fails.current"
    echo "    FAIL: $*" >&2
}

note() { echo "    note: $*" >&2; }

skip_test() {
    echo "    SKIP: $*" >&2
    echo "SKIP: $*" >> "$H/skips"
}

assert_eq() {
    [[ "$1" == "$2" ]] || fail "assert_eq: got [$1] wanted [$2]${3:+ — $3}"
}

assert_contains() {
    [[ "$1" == *"$2"* ]] || fail "assert_contains: [${2}] not found in: ${1:0:400}${3:+ — $3}"
}

assert_not_contains() {
    [[ "$1" != *"$2"* ]] || fail "assert_not_contains: [${2}] unexpectedly found in: ${1:0:400}${3:+ — $3}"
}

assert_file() { [[ -f "$1" ]] || fail "missing file: $1"; }
assert_no_file() { [[ ! -f "$1" ]] || fail "unexpected file: $1"; }
assert_no_dir() { [[ ! -d "$1" ]] || fail "unexpected directory: $1"; }
assert_dir() { [[ -d "$1" ]] || fail "missing directory: $1"; }

t() {
    local name="$1"; shift
    local filter_ok=0 f
    if (( ${#TEST_FILTERS[@]} > 0 )); then
        for f in "${TEST_FILTERS[@]}"; do
            [[ "$name" == *"$f"* ]] && filter_ok=1
        done
        (( filter_ok )) || return 0
    fi
    CURRENT="$name"; TOTAL=$((TOTAL+1))
    setup_harness
    : > "$H/fails.current"; : > "$H/skips"
    rm -f "$H/completed"
    echo "== $name"
    local sub_st=0
    (
        "test_$name" "$@"
        _sub_rc=$?
        : > "$H/completed"
        exit "$_sub_rc"
    )
    sub_st=$?
    if [[ ! -e "$H/completed" ]]; then
        fail "test body died before completing (exit ${sub_st})"
    elif (( sub_st != 0 )) && [[ ! -s "$H/fails.current" ]]; then
        fail "test body exited nonzero (${sub_st}) without recording a failure"
    fi
    if [[ -s "$H/fails.current" ]]; then
        FAILED=$((FAILED+1))
        sed 's/^/    FAIL: /' "$H/fails.current"
    elif [[ -s "$H/skips" ]]; then
        SKIPPED=$((SKIPPED+1)); TOTAL=$((TOTAL-1)); PASSED=$((PASSED)) # skipped ≠ failed
        note "skipped ($(cat "$H/skips" | head -1))"
    else
        PASSED=$((PASSED+1))
    fi
    CURRENT=""
}

expect_die() {
    # expect_die <needle> cmd... — command must exit nonzero and its
    # combined output must contain the needle.
    local needle="$1"; shift
    local out st
    out=$(run_cmdline "$@" 2>&1); st=$?
    (( st != 0 )) || fail "expected nonzero exit from: $* (output: ${out:0:300})"
    [[ "$out" == *"$needle"* ]] || fail "expected output to contain [$needle]; got: ${out:0:300}"
    LAST_DIE_OUTPUT="$out"
}

run_cmdline() {
    # run_cmdline WORDS... — run a command line that may begin with an
    # `env VAR=... ` prefix. env(1) cannot execute shell functions, so
    # the assignments are hoisted into exported variables around the
    # remaining words (typically suite helpers like run_cli). Without
    # this, `env DRY_RUN=1 run_cli ...` died with
    # `env: 'run_cli': No such file or directory`.
    if [[ "${1:-}" == "env" ]]; then
        shift
        local -a pre=()
        while [[ $# -gt 0 && "$1" =~ ^[A-Za-z_][A-Za-z0-9_]*= ]]; do
            pre+=("$1"); shift
        done
        if (( ${#pre[@]} > 0 )); then
            ( export "${pre[@]}"; "$@" )
        else
            "$@"
        fi
    else
        "$@"
    fi
}

expect_ok() {
    local out st
    out=$(run_cmdline "$@" 2>&1); st=$?
    (( st == 0 )) || fail "expected success from: $* — exit ${st}: ${out:0:400}"
    LAST_OK_OUTPUT="$out"
}

# ---------------------------------------------------------------------------
# Harness: temp world, real git fixtures, stub PATH
# ---------------------------------------------------------------------------

setup_harness() {
    H=$(mktemp -d /tmp/data-ui-checkout-tests.XXXXXX)
    if [[ -n "${H_OLD:-}" ]]; then rm -rf "$H_OLD" 2>/dev/null || true; fi
    H_OLD="$H"
    export STUB="$H/stub"
    local bin="$H/bin"
    mkdir -p "$STUB" "$bin" "$H/repos" "$H/state" "$H/ops" "$H/systemd" \
             "$H/haproxy/conf.d" "$H/work"

    # ---- seed: the CURRENT working tree, committed (carries this
    # implementation, including any not-yet-committed edits). Runtime
    # logs are excluded: tests/*.log includes the REPL's and test
    # runner's DEBUG logs, which have reached MULTIPLE GIGABYTES on
    # this host — seeding them into tmpfs /tmp once per test once
    # filled the filesystem and destabilized the whole machine. ----
    mkdir -p "$H/seed"
    ( tar -C "$REPO_ROOT" \
          --exclude=./.git \
          --exclude=./web/node_modules \
          --exclude=./web/dist \
          --exclude=./web/.vite \
          --exclude=./models/local \
          --exclude=./tests/init.sql \
          --exclude='./tests/*.log' \
          -cf - . ) | tar -C "$H/seed" -xf -
    local _ps=( "${PIPESTATUS[@]}" )
    if (( ${_ps[0]} != 0 || ${_ps[1]} != 0 )); then
        echo "FATAL: seeding the sandbox from the working tree failed" \
             "(tar statuses: ${_ps[*]}; $(df -h /tmp | tail -1))." >&2
        exit 1
    fi
    git -C "$H/seed" init -q -b master
    git -C "$H/seed" add -A
    git -C "$H/seed" -c user.email=t@t -c user.name=t commit -qm "seed"

    # ---- bare remotes: public and private (same seed initially;
    # individual tests push divergent content explicitly) ----
    git -C "$H/seed" clone -q --bare . "$H/public.git"
    git -C "$H/seed" clone -q --bare . "$H/private.git"

    # ---- development clone (the invoking script for every test) ----
    git -C "$H" clone -q "$H/public.git" devclone

    # ---- stub state defaults ----
    mkdir -p "$STUB/k8s" "$STUB/ss" "$STUB/fields" "$STUB/hooks" \
             "$STUB/journal" "$STUB/systemd-units"
    : > "$STUB/systemctl.log"; : > "$STUB/sudo.log"; : > "$STUB/ros.log"
    : > "$STUB/ssh.log"; : > "$STUB/npm.log"; : > "$STUB/docker.log"
    : > "$STUB/scp.log"
    sd_set_unit "dataui-reset.timer" enabled active
    sd_set_unit "dataui-reset.service" disabled inactive
    # A plausible host haproxy config, so bootstrap's greps behave.
    printf 'EXTRAOPTS="-f /etc/haproxy/conf.d"\n' > "$H/haproxy/haproxy.defaults"
    printf 'defaults\n    use_backend %%[req.hdr(host),lower,map(/etc/haproxy/data-ui.map)] if { req.hdr(host),lower,map(/etc/haproxy/data-ui.map) -m found }\n' > "$H/haproxy/haproxy.cfg"

    write_stubs "$bin"
}

sd_set_unit() {
    # sd_set_unit UNIT ENABLED ACTIVE  [invid]  (UNIT may omit .service,
    # like real systemctl; the state file always carries the suffix)
    local unit="$1" en="$2" ac="$3" inv="${4:-dead0000beef}"
    case "$unit" in *.service|*.timer|*.socket|*.target) ;; *) unit="${unit}.service" ;; esac
    echo "$en $ac $inv" > "$STUB/systemd-units/$unit"
}

sd_unit_state() {
    local unit="$1"
    case "$unit" in *.service|*.timer|*.socket|*.target) ;; *) unit="${unit}.service" ;; esac
    cat "$STUB/systemd-units/$unit" 2>/dev/null || echo "missing unknown unknown"
}

sd_journal_append() {
    # sd_journal_append UNIT "line"...
    local unit="$1"; shift
    local f="$STUB/journal/$unit"
    touch "$f"
    printf '%s\n' "$@" >> "$f"
}

set_fields() {
    # set_fields MODEL key=val...
    local model="$1"; shift
    mkdir -p "$STUB/fields/$model"
    local kv
    for kv in "$@"; do
        echo "${kv#*=}" > "$STUB/fields/$model/${kv%%=*}"
    done
}

default_fields() {
    # The canonical deploy fixture most tests use.
    set_fields todos \
        name=todos "title=Todos Demo" version=1.0 \
        domain=todos.demo.data-ui.com repl=NIL
    set_fields books \
        name=books "title=Books" version=2.0 \
        domain=books.demo.data-ui.com repl=true
}

cli_env_statements() {
    cat <<ENVE
export PATH="$H/bin:$ORIG_PATH"
# Default-assignment, not export: a test's run_cmdline env prefix
# (exported around run_cli) must survive into the subject — the
# unwritable-lock-root test depends on overriding this one.
export CHECKOUT_LOCK_ROOT="${CHECKOUT_LOCK_ROOT:-$H/repos}"
# The local-projects clone root update_local_projects refreshes on
# every compile-taking deploy. Default-assignment for the same reason
# (the update_local cases point it at their git fixtures); the harness
# default keeps every OTHER deploy test's refresh off the operator's
# real ~/.roswell clones — the missing-clone self-heal answers from
# the ros stub instead.
export UPDATE_LOCAL_PROJECTS_ROOT="${UPDATE_LOCAL_PROJECTS_ROOT:-$H/local-projects}"
export DEPLOY_CHECKOUT="$H/repos/production"
export STAGING_CHECKOUT="$H/repos/staging"
export DATA_UI_PUBLIC_URL="$H/public.git"
export DATA_UI_PRIVATE_URL="$H/private.git"
export DEPLOY_HOST="${CLI_DEPLOY_HOST:-$REAL_HOST}"
export STAGING_HOST="${CLI_STAGING_HOST:-$REAL_HOST}"
export DEPLOY_STATE_DIR="$H/state/deploy"
export K3D_CLUSTER=testcluster
export DEPLOY_BOOTSTRAP_CHECKOUT="${CLI_BOOTSTRAP_CHECKOUT:-$H/devclone}"
export HAPROXY_CFG="$H/haproxy/haproxy.cfg"
export HAPROXY_CONF_D="$H/haproxy/conf.d"
export HAPROXY_MAP="$H/haproxy/data-ui.map"
export HAPROXY_DEFAULTS="$H/haproxy/haproxy.defaults"
export OPS_LIB_DIR="$H/ops"
export SYSTEMD_UNIT_DIR="$H/systemd"
export DATA_UI_CHECKOUT="$H/repos/staging"
export STAGING_HEALTH_TIMEOUT="${CLI_HEALTH_TIMEOUT:-8}"
export DEPLOY_HEALTH_TIMEOUT="${CLI_HEALTH_TIMEOUT:-8}"
export MODELBANK_DRAIN_TIMEOUT="${CLI_DRAIN_TIMEOUT:-5}"
# Item environments: a scratch driver root, so no test reads a real
# item's ports under /data/driver; and item stop's container wait,
# shrunk the way the other wait limits are. NO_TTY=1 (read by the run_*
# helpers) runs the subject in a new session: no controlling terminal,
# so a verb that asks on /dev/tty refuses the same way from a terminal
# and from a headless runner.
export DATA_UI_DRIVER_ROOT="$H/driver"
export ITEM_STOP_WAIT=1
export TMPDIR="$H/work"
ENVE
    # DATA_UI_STATE can carry arbitrary metacharacters (the remote
    # reparse test injects spaces and quotes); the heredoc above is
    # expanded and then EVALed by run_cli, so this one value goes
    # through %q to survive that eval byte-for-byte.
    printf 'export DATA_UI_STATE=%q\n' "${CLI_DATA_UI_STATE:-$H/state}"
}

# The launcher of the run_* helpers: the script itself, or — under
# NO_TTY=1 — setsid --wait in front of it. A new session has no
# controlling terminal (opening /dev/tty then fails), stdin is left as
# the caller's (a feed still feeds), and the child's status comes back.
subject_exec() { # subject_exec SCRIPT ARGS...
    if [[ -n "${NO_TTY:-}" ]]; then
        exec setsid --wait "$@"
    else
        exec "$@"
    fi
}

run_cli() {
    # Run the development clone's script in the harness environment.
    ( eval "$(cli_env_statements)"
      cd "${CLI_CWD:-$H/work}" || exit 1
      subject_exec "$H/devclone/scripts/data-ui" "$@" )
}

run_prod_cli() {
    # Run the PRODUCTION clone's script directly (forged-envelope tests).
    ( eval "$(cli_env_statements)"
      cd "${CLI_CWD:-$H/work}" || exit 1
      exec "$H/repos/production/scripts/data-ui" "$@" )
}

run_staging_cli() {
    ( eval "$(cli_env_statements)"
      cd "${CLI_CWD:-$H/work}" || exit 1
      exec "$H/repos/staging/scripts/data-ui" "$@" )
}

run_clone_cli() {
    # Run any checkout's own script, from inside the checkout (where a
    # run, a hand or a unit's shim stands).
    local clone="$1"; shift
    ( eval "$(cli_env_statements)"
      cd "$clone" || exit 1
      subject_exec "$clone/scripts/data-ui" "$@" )
}

run_item_cli() {
    # Run an item clone's OWN script, from inside the clone (ITEM is the
    # short name <agent-config>_<item-slug>): the launcher every clone
    # carries.
    local item="$1"; shift
    run_clone_cli "$(item_folder "${item%%_*}" "${item#*_}")/repo" "$@"
}

prod_sha() { git -C "$H/repos/production" rev-parse HEAD 2>/dev/null; }
public_master_sha() { git -C "$H/public.git" rev-parse refs/heads/master; }
private_master_sha() { git -C "$H/private.git" rev-parse refs/heads/master; }

make_staging_clone() {
    # A hand-made staging clone (as the first staging update would
    # bootstrap), for tests that exercise routine staging routing.
    git -C "$H" clone -q -o private "$H/private.git" repos/staging
    mkdir -p "$H/repos/staging/web"
    cp "$REPO_ROOT/web/package.json" "$REPO_ROOT/web/package-lock.json" \
       "$H/repos/staging/web/" 2>/dev/null || true
}

make_profile() {
    # make_profile NAME [HTTP_PORT [DEMO_CLASS]]
    local name="$1" port="${2:-8100}" class="${3:-demo}"
    mkdir -p "$H/state/profiles/$name/files" "$H/state/profiles/$name/temp"
    cat > "$H/state/profiles/$name/profile.env" <<ENV
HTTP_PORT=$port
SWANK_PORT=$((port + 3000))
SWANK_INTERFACE=127.0.0.1
DB_PORT=$((port + 1000))
DB_NAME=$name
DB_USER=$name
DB_PASSWORD=pw-$name
DB_CONTAINER=pg-$name
DB_SERVICE=pg
DB_DOCKER_COMPOSE=ops/pg-profile.yaml
PGDATA_DIR=$H/state/profiles/$name/pgdata
PG_UID=$(id -u)
PG_GID=$(id -g)
ADMIN_PASSWORD=admin-$name
JWT_SECRET=jwt-$name
DOCUMENT_ROOT=$H/state/profiles/$name/files
FS_TEMP_DIRECTORY=$H/state/profiles/$name/temp
LOG_FILE=$H/state/profiles/$name/repl.log
MODEL_NAME=$name
PUBLIC_ORIGIN=http://127.0.0.1:$port
HTTP_HOST=127.0.0.1
DB_HOST=127.0.0.1
WEB_DIRECTORY=web/dist
LOG_SEVERITY=INFO
RUN_TESTS=false
DEMO_CLASS=$class
ENV
    chmod 600 "$H/state/profiles/$name/profile.env"
}

# The fake Model Bank behind a deploy, a staging update or an
# activation: the account and password its creds file holds, and the
# three helpers a test sets it up with. The curl stub hands the fake
# every /api/ call under the base URL the first one declares.
MODEL_BANK_FAKE_USER=deploy
MODEL_BANK_FAKE_PASSWORD=deploy-pass-1

start_modelbank_fake() { # start_modelbank_fake BASE
    # The fake Model Bank (tests/scripts/fake-modelbank.sh, copied
    # from the development clone) at BASE — the loopback of a
    # modelbank profile on the staging host, the public HTTPS address
    # on any other site: no row, no note and no call yet, the Canonical
    # field live (has-canonical), and the account deploy known.
    mkdir -p "$STUB/modelbank"
    printf '%s\n' "$1" > "$STUB/modelbank/base"
    cp "$H/devclone/tests/scripts/fake-modelbank.sh" "$STUB/modelbank/fake.sh"
    printf '%s\n%s\n' "$MODEL_BANK_FAKE_USER" "$MODEL_BANK_FAKE_PASSWORD" \
        > "$STUB/modelbank/creds"
    printf '[]\n' > "$STUB/modelbank/models.json"
    printf '[]\n' > "$STUB/modelbank/notes.json"
    : > "$STUB/modelbank/calls.log"
    : > "$STUB/modelbank/has-canonical"
}

modelbank_creds() { # modelbank_creds [URL]
    # $DATA_UI_STATE/modelbank-sync.env as the rollout writes it: mode
    # 600, the user and password the fake knows, and MODELBANK_SYNC_URL
    # when given (on a site that is not the staging host, where Model
    # Bank is reached at its public address).
    (
        umask 077
        {
            printf 'MODELBANK_SYNC_USER=%s\n' "$MODEL_BANK_FAKE_USER"
            printf 'MODELBANK_SYNC_PASSWORD=%s\n' "$MODEL_BANK_FAKE_PASSWORD"
            [[ -n "${1:-}" ]] && printf 'MODELBANK_SYNC_URL=%s\n' "$1"
        } > "$H/state/modelbank-sync.env"
    )
}

modelbank_fake_row() { # modelbank_fake_row MODEL-NAME MODEL-FILE [unticked]
    # One models row in the fake, by its Model Name — free text, as in
    # Model Bank, where the row of code whose :name is todos is "To Do
    # List": the code is MODEL-FILE's bytes exactly, the row is shared
    # with models-user and public, and it is ticked Canonical unless
    # the third argument says unticked. A row of that Model Name is
    # replaced in place, under the same id, so a test can set a row's
    # code again between two deploys.
    local ticked=true
    [[ "${3:-}" == unticked ]] && ticked=false
    jq --arg name "$1" --rawfile model "$2" --argjson ticked "$ticked" '
        (map(select(.name == $name)) | first | .id // null) as $id
        | ([.[] | select(.id | type == "string" and startswith("mb-"))
             | .id[3:] | tonumber] | max // 0) as $n
        | map(select(.name != $name))
          + [{id: ($id // ("mb-" + (($n + 1) | tostring))),
              name: $name, user: "Donnie", description: "a row of the fixture",
              "app-url": null, model: $model, canonical: $ticked,
              roles: ["models-user", "public"], update: true}]' \
        "$STUB/modelbank/models.json" > "$STUB/modelbank/models.json.tmp" \
        && mv "$STUB/modelbank/models.json.tmp" "$STUB/modelbank/models.json"
}

modelbank_fake_calls() { # modelbank_fake_calls [METHOD] — the fake's calls, all or one method's
    if [[ -n "${1:-}" ]]; then
        jq -r --arg m "$1" 'select(.m == $m) | .path' "$STUB/modelbank/calls.log" 2>/dev/null
    else
        jq -r '.path' "$STUB/modelbank/calls.log" 2>/dev/null
    fi
}

modelbank_fake_writes() { # modelbank_fake_writes — the fake's write calls, the login not counted
    # Every POST but /api/login: a note or row insert, a row update.
    modelbank_fake_calls POST | grep -vc '^/api/login$'
}

modelbank_sync_temp_leftovers() { # the step's own temp directories still under TMPDIR
    ls -d "$H"/work/data-ui-modelbank-sync.* 2>/dev/null | wc -l
}

modelbank_model_field() { # modelbank_model_field FILE KEY — the field as the harness's ros stub reads it
    grep -oP -m1 ":${2}\s+\"\K[^\"]*" "$1" 2>/dev/null | head -1
}

modelbank_older_code() { # modelbank_older_code MODEL — the committed model file at version 0.0, in a file
    # What a row held before today's code: the development clone's
    # models/<MODEL>.lisp with its first :version reading "0.0" — the
    # real file otherwise, so the reader answers its :name and :title
    # and the versions move.
    local f="$H/work/$1-old.lisp"
    sed -E '0,/:version "[^"]*"/s//:version "0.0"/' "$H/devclone/models/$1.lisp" > "$f"
    echo "$f"
}

assert_line_before() { # assert_line_before LINE MARKER-REGEX OUTPUT MSG — LINE prints before the first MARKER line
    local a b
    a=$(grep -nF -- "$1" <<< "$3" | head -1 | cut -d: -f1)
    b=$(grep -nE -- "$2" <<< "$3" | head -1 | cut -d: -f1)
    if [[ -z "$a" ]]; then fail "$4: the line [$1] did not print"; return 0; fi
    if [[ -z "$b" ]]; then fail "$4: no line matches [$2]"; return 0; fi
    (( a < b )) || fail "$4: line ${a} does not stand before line ${b}"
}

assert_line_after() { # assert_line_after MARKER-REGEX LINE OUTPUT MSG — LINE prints after the first MARKER line
    local a b
    a=$(grep -nE -- "$1" <<< "$3" | head -1 | cut -d: -f1)
    b=$(grep -nF -- "$2" <<< "$3" | head -1 | cut -d: -f1)
    if [[ -z "$b" ]]; then fail "$4: the line [$2] did not print"; return 0; fi
    if [[ -z "$a" ]]; then fail "$4: no line matches [$1]"; return 0; fi
    (( a < b )) || fail "$4: line ${b} does not stand after line ${a}"
}

item_folder() { # item_folder CONFIG SLUG — where the driver puts an item
    echo "$H/driver/$1/$2"
}

item_env_value() { # item_env_value ENV KEY — one line's value, parsed never sourced
    grep -oP "^$2=\K.*" "$1" 2>/dev/null
}

make_item_folder() { # make_item_folder CONFIG SLUG — the folder as the driver makes it
    # before its app: the clone in repo/ (this working tree, so the
    # clone's own script is the launcher under test) and run/; no
    # settings file and no marker.
    local folder
    folder="$(item_folder "$1" "$2")"
    mkdir -p "$folder/run"
    [[ -d "$folder/repo/.git" ]] || git -C "$H" clone -q "$H/public.git" "$folder/repo"
}

make_item() { # make_item NAME [HTTP_PORT [SWANK_PORT [DB_PORT]]]
    # An item with its settings file, in the shape item create writes
    # one (ports default to the item bases; each test port is the next
    # one), and its two pgdata directories and load directories.
    local name="$1" http="${2:-8183}" swank="${3:-4112}" db="${4:-5547}"
    local config="${name%%_*}" slug="${name#*_}" folder
    make_item_folder "$config" "$slug"
    folder="$(item_folder "$config" "$slug")"
    mkdir -m 700 -p "$folder/pgdata" "$folder/pgdata-test"
    mkdir -p "$folder/run/files" "$folder/run/temp"
    cat > "$folder/run/profile.env" <<ENV
HTTP_PORT=$http
SWANK_PORT=$swank
SWANK_INTERFACE=127.0.0.1
DB_PORT=$db
DB_NAME=dataui
DB_USER=dataui
DB_PASSWORD=pw-$name
DB_HOST=127.0.0.1
HTTP_HOST=127.0.0.1
DB_CONTAINER=pg-data-ui-item-$name
DB_SERVICE=pg-data-ui
DB_DOCKER_COMPOSE=$folder/repo/ops/pg-profile.yaml
PGDATA_DIR=$folder/pgdata
PG_UID=$(id -u)
PG_GID=$(id -g)
TEST_HTTP_PORT=$((http + 1))
TEST_SWANK_PORT=$((swank + 1))
TEST_DB_PORT=$((db + 1))
TEST_DB_CONTAINER=pg-data-ui-item-test-$name
TEST_PGDATA_DIR=$folder/pgdata-test
ADMIN_PASSWORD=admin-password-1
JWT_SECRET=jwt-$name
DOCUMENT_ROOT=$folder/run/files
FS_TEMP_DIRECTORY=$folder/run/temp
MODEL_NAME=todos
WEB_DIRECTORY=web/dist
LOG_SEVERITY=INFO
RUN_TESTS=false
PUBLIC_ORIGIN=http://127.0.0.1:$http
ITEM_NAME=$name
ITEM_DIR=$folder
ENV
    chmod 640 "$folder/run/profile.env"
}

make_vip_model_file() {
    # make_vip_model_file NAME — a hand-written model file (content is
    # irrelevant to the stubbed ros; identity comes from the fields
    # fixture set with set_fields).
    local path="$H/work/vip-$1.lisp"
    printf "'(:name %s :title \"%s\" :version 9.9 :domain %s.demo.data-ui.com :types (:items (:fields (:name (:type :text)))))\n" \
        "$1" "$1" "$1" > "$path"
    echo "$path"
}

write_stubs() {
    local bin="$1"

    _write_stub "$bin/ros" <<'EOF'
#!/bin/bash
# ros stub: records argv + full env; answers model-field reads from
# $STUB/fields/<model>/<field>; optional compile/prewarm failure knobs.
# Calls made under the ssh stub (the simulated remote side) log to
# $ROS_LOG so caller-side and remote-side compiles stay attributable.
n=$(ls "$STUB" 2>/dev/null | grep -c '^ros-env-')
env > "$STUB/ros-env-$n" 2>/dev/null
{ printf 'ros-call:%s\n' "$*"; } >> "${ROS_LOG:-$STUB/ros.log}"
for a in "$@"; do
    case "$a" in
        *init-database*)
            [[ -f "$STUB/ros-compile-fails" ]] && exit 1
            ;;
        *"pre-warm"*)
            [[ -f "$STUB/ros-prewarm-fails" ]] && exit 1
            echo "pre-warm: :data-ui loaded"
            ;;
    esac
done
if [[ -n "${DATA_UI_MODEL_PATHS:-}" ]]; then
    # modelbank_sync_read_model_fields (scripts/lib/modelbank.sh) reads
    # the :name, :title and :version of every model file its paths
    # file names, three lines per path — the reader's own contract
    # (top-level-model-field prints one value a call). By regex over
    # each file, the first match each, NIL when absent; UNREADABLE
    # three times for a path that cannot be read or is not absolute
    # (the real reader seeks a relative one under the checkout, where
    # no file of the run stands). The paths come through the
    # environment, nothing is spliced into the eval text.
    cp "$DATA_UI_MODEL_PATHS" "$STUB/ros-model-paths"
    while IFS= read -r p; do
        for key in name title version; do
            v=""
            if [[ "$p" == /* && -f "$p" ]]; then
                v=$(grep -oP -m1 ":${key}\s+\"[^\"]*\"" "$p" 2>/dev/null \
                        | head -1 | sed -E 's/^[^"]*"(.*)"$/\1/')
            fi
            if [[ -n "$v" ]]; then
                echo "$v"
            elif [[ "$p" == /* && -r "$p" ]]; then
                echo NIL
            else
                echo UNREADABLE
            fi
        done
    done < "$DATA_UI_MODEL_PATHS"
    exit 0
fi
if [[ -n "${DATA_UI_FIELD_NAME:-}" ]]; then
    # Handoff snapshots and installed candidates have unpredictable
    # basenames (mktemp / deploy tokens); they belong to MODEL_NAME —
    # the real reader ignores the basename when :model-path is given,
    # so mirror that. Canonical reads keep the basename key.
    case "${DATA_UI_MODEL_PATH:-}" in
        # deploy-from-modelbank's staged Model Bank row is read from
        # the file itself — the real reader does, and no fixture
        # overrides it (the handoff arm below stays fixture-keyed:
        # test_delete_validates_identity_before_snapshot_or_confirmation
        # depends on set_fields winning there). $STUB/ros-field-fails
        # is the unreadable-model knob (the reader's non-zero exit).
        *data-ui-modelbank.*)
            [[ -f "$STUB/ros-field-fails" ]] && exit 1
            name=$(grep -oP ':name[[:space:]]+"\K[^"]+' "$DATA_UI_MODEL_PATH" 2>/dev/null | head -1)
            echo "${name:-NIL}"
            exit 0
            ;;
        *data-ui-handoff.*|*data-ui-remote-handoff.*|*models/local/deploy-incoming/*.lisp)
            model="${MODEL_NAME:-unknown}" ;;
        *)
            model=$(basename "${DATA_UI_MODEL_PATH:-models/unknown}" .lisp) ;;
    esac
    f="$STUB/fields/$model/$DATA_UI_FIELD_NAME"
    if [[ -f "$f" ]]; then cat "$f"; else echo "NIL"; fi
fi
exit 0
EOF

    _write_stub "$bin/kubectl" <<'EOF'
#!/bin/bash
# kubectl stub: stateful via $STUB/k8s.
echo "kubectl $*" >> "$STUB/kubectl.log"
# $STUB/kubectl-unreachable: a cluster nobody can ask — kubectl's own
# connection-refused line on stderr, exit 1, for every call.
if [[ -f "$STUB/kubectl-unreachable" ]]; then
    echo "The connection to the server 127.0.0.1:6443 was refused - did you specify the right host or port?" >&2
    exit 1
fi
mode=""; ns=""; name=""
a=("$@")
i=0
while (( i < ${#a[@]} )); do
    case "${a[$i]}" in
        -n) ns="${a[$((i+1))]}"; i=$((i+2)); continue ;;
        get) mode=get ;;
        apply) mode=apply ;;
        delete) mode=delete ;;
        create) mode=create ;;
        rollout) mode=rollout ;;
        scale) mode=scale ;;
        exec) mode=exec ;;
        logs) mode=logs ;;
    esac
    i=$((i+1))
done
last="${a[$(( ${#a[@]} - 1 ))]}"
case "$mode" in
    logs)
        # The logs verb's knobs, logs alone: $STUB/kubectl-logs holds
        # the log lines a `kubectl logs` call prints, and
        # $STUB/kubectl-logs-exit the status it returns (a reader that
        # failed on the site) — the twin of kubectl-exec-exit, which is
        # exec's. A call with neither prints nothing and exits 0.
        [[ -f "$STUB/kubectl-logs" ]] && cat "$STUB/kubectl-logs"
        if [[ -f "$STUB/kubectl-logs-exit" ]]; then
            read -r st < "$STUB/kubectl-logs-exit"
            [[ "$st" =~ ^[0-9]+$ ]] && exit "$st"
        fi
        exit 0 ;;
    get)
        case "$*" in
            *"get ns -o name"*|*"get namespaces -o name"*)
                for d in "$STUB"/k8s/ns/*; do
                    [[ -e "$d" ]] && echo "namespace/$(basename "$d")"
                done
                exit 0 ;;
            *"get nodes"*) echo "10.0.0.1"; exit 0 ;;
            *"get ns "*)
                name=$(echo "$*" | grep -oP 'get ns \K\S+')
                [[ -e "$STUB/k8s/ns/$name" ]] && echo "$name found" && exit 0
                # A missing namespace answers as real kubectl does: the
                # API's reason word on stderr, exit 1. Callers that key
                # on the status alone discard it, as before.
                echo "Error from server (NotFound): namespaces \"$name\" not found" >&2
                exit 1 ;;
        esac
        if [[ "$*" == *"jsonpath={.spec.ports[0].nodePort}"* ]]; then
            svc=$(echo "$*" | grep -oP 'get svc( -n \S+)? \K\S+')
            f="$STUB/k8s/nodeport/${svc}"
            [[ -f "$f" ]] && cat "$f"
            exit 0
        fi
        if [[ "$*" == *"jsonpath={.data."* ]]; then
            key=$(echo "$*" | grep -oP 'jsonpath=\{\.data\.\K[a-z-]+')
            sname=$(echo "$*" | grep -oP 'get secret -n \S+ \K\S+')
            f="$STUB/k8s/secret/${sname}/${key}"
            [[ -f "$f" ]] && base64 -w0 "$f"
            exit 0
        fi
        if [[ "$*" == *"jsonpath={.spec.hostPath.path}"* ]]; then
            pv=$(echo "$*" | grep -oP 'get pv \K\S+')
            f="$STUB/k8s/pv/${pv}"
            [[ -f "$f" ]] && cat "$f"
            exit 0
        fi
        if [[ "$*" == *"get secret"* ]]; then
            sname=$(echo "$*" | grep -oP 'get secret -n \S+ \K\S+')
            [[ -d "$STUB/k8s/secret/${sname}" ]] && exit 0
            exit 1
        fi
        if [[ "$*" == *"get deploy"* ]]; then
            ns=$(echo "$*" | grep -oP '(?:^| )-n \K\S+')
            dep=$(echo "$*" | grep -oP 'get deploy \K\S+')
            f="$STUB/k8s/deploy/${ns}/${dep}"
            [[ -f "$f" ]] || exit 1
            if [[ "$*" == *"SWANK_PORT"* ]]; then
                cat "$f"
            fi
            exit 0
        fi
        exit 0 ;;
    apply)
        [[ -f "$STUB/kubectl-apply-fails" ]] && exit 1
        echo "applied:$*" >> "$STUB/kubectl.log"
        exit 0 ;;
    delete) exit 0 ;;
    create)
        # create configmap ... --dry-run=client -o yaml (stdout flows
        # into the caller's redirect)
        echo "apiVersion: v1"
        echo "kind: ConfigMap"
        exit 0 ;;
    rollout)
        [[ -f "$STUB/kubectl-rollout-fails" ]] && exit 1
        exit 0 ;;
    scale|exec)
        # exec knob: $STUB/psql-answers (a file of lines) is cat'd to
        # stdout for every exec that invokes psql (the post-restore
        # sweep's derivation runs through kubectl exec exactly so);
        # $STUB/psql-exit-fails makes those execs exit 1 (a failed
        # db_exec = a failed sweep). Everything else stays exit 0
        # empty (the sweep's sentinel-absent success arm).
        if [[ "$mode" == "exec" && -f "$STUB/psql-answers" ]]; then
            for a in "$@"; do
                [[ "$a" == "psql" ]] && { cat "$STUB/psql-answers"; exit 0; }
            done
        fi
        if [[ "$mode" == "exec" && -f "$STUB/psql-exit-fails" ]]; then
            for a in "$@"; do
                [[ "$a" == "psql" ]] && exit 1
            done
        fi
        # The psql target tests' knobs, exec only: $STUB/kubectl-records-stdin
        # copies standard input to $STUB/kubectl.stdin (a feed's bytes as
        # the pod would receive them); $STUB/kubectl-exec-exit holds the
        # status every exec returns (psql's, handed back through exec).
        if [[ "$mode" == "exec" && -f "$STUB/kubectl-records-stdin" ]]; then
            cat > "$STUB/kubectl.stdin"
        fi
        if [[ "$mode" == "exec" && -f "$STUB/kubectl-exec-exit" ]]; then
            read -r st < "$STUB/kubectl-exec-exit"
            [[ "$st" =~ ^[0-9]+$ ]] && exit "$st"
        fi
        exit 0 ;;
esac
exit 0
EOF

    _write_stub "$bin/docker" <<'EOF'
#!/bin/bash
# docker stub. `docker run` is passed through to the REAL docker (the
# drain test's throwaway PostgreSQL); everything else is recorded.
if [[ "${1:-}" == "run" ]]; then
    exec /usr/bin/docker "$@"
fi
echo "docker $*" >> "$STUB/docker.log"
if [[ "${1:-}" == "build" ]]; then
    n=$(ls "$STUB" | grep -c '^build-context-')
    ctx=""
    prev=""
    for a in "$@"; do
        [[ "$prev" == "-t" ]] && tag="$a"
        prev="$a"
    done
    ctx="${@: -1}"
    [[ -f "$STUB/docker-build-fails" ]] && exit 1
    {
        echo "BUILD tag=$tag ctx=$ctx"
        (cd "$ctx" 2>/dev/null && find . -type f | sort)
        # hashed at build time — the deploy's cleanup trap removes the
        # context before the test can look at it
        (cd "$ctx" 2>/dev/null && find models/local -type f -exec sha256sum {} \; 2>/dev/null | sort)
    } > "$STUB/build-context-$n" 2>/dev/null || echo "BUILD ctx-missing" > "$STUB/build-context-$n"
    echo "$tag" >> "$STUB/built-tags"
    exit 0
fi
if [[ "${1:-}" == "image" && "${2:-}" == "inspect" ]]; then
    # Architecture answer for the registry probe's platform check.
    case "$(uname -m)" in
        aarch64) echo arm64 ;;
        x86_64)  echo amd64 ;;
        *)       echo unknown ;;
    esac
    exit 0
fi
if [[ "${1:-}" == "image" ]]; then
    [[ -f "$STUB/docker-import-fails" ]] && exit 1
    exit 0
fi
if [[ "${1:-}" == "login" ]]; then
    [[ -f "$STUB/docker-login-fails" ]] && exit 1
    exit 0
fi
if [[ "${1:-}" == "pull" ]]; then
    ref="${@: -1}"
    [[ -f "$STUB/docker-pull-fails" ]] && { echo "docker stub: pull failure knob" >&2; exit 1; }
    if grep -qxF "$ref" "$STUB/ecr-images" 2>/dev/null; then
        mkdir -p "$STUB/docker-local"
        echo "$ref" >> "$STUB/docker-local/images" 2>/dev/null || true
        exit 0
    fi
    { echo "docker stub: no such image ${ref}" >&2; exit 1; }
fi
if [[ "${1:-}" == "push" ]]; then
    ref="${@: -1}"
    [[ -f "$STUB/docker-push-fails" ]] && { echo "docker stub: push failure knob" >&2; exit 1; }
    mkdir -p "$STUB"
    echo "$ref" >> "$STUB/ecr-images"
    exit 0
fi
if [[ "${1:-}" == "ps" ]]; then
    # The lines of $STUB/docker-ps (container names) when a test holds
    # containers up; nothing otherwise.
    [[ -f "$STUB/docker-ps" ]] && cat "$STUB/docker-ps"
    exit 0
fi
if [[ "${1:-}" == "compose" ]]; then
    case "$*" in
        *" pg_isready "*|*"pg_isready"*) exit 0 ;;
        *) exit 0 ;;
    esac
fi
exit 0
EOF

    _write_stub "$bin/k3d" <<'EOF'
#!/bin/bash
echo "k3d $*" >> "$STUB/k3d.log"
[[ -f "$STUB/k3d-import-fails" ]] && exit 1
exit 0
EOF

    _write_stub "$bin/aws" <<'EOF'
#!/bin/bash
# aws stub: records argv and answers from fixtures under $STUB.
#   s3 cp <src> <dst>                 one side s3://bucket/key; copies
#                                     to/from $STUB/s3/<bucket>/<key>
#   s3api list-objects-v2             Contents[].Key from the fixture
#                                     tree (keys are the files)
#   iam put-role-policy               save the document by role and policy
#   ecr get-login-password            fixture password (exit 1 knob)
#   ecr describe/create + lifecycle   per-repository state in $STUB/ecr
#   route53 list-resource-record-sets start-at-or-after over
#                                     $STUB/r53/<zone>.json
#   route53 change-resource-record-sets / wait ... / get-change
#                                     log + INSYNC
#   ec2 describe-addresses            $STUB/ec2-addresses.json
#   ec2 describe-images               $STUB/aws-describe-images
#   ec2 (everything else)             log; exit 0 (failure knobs:
#                                     $STUB/aws-fails-<verb>)
echo "aws $*" >> "$STUB/aws.log"
fail=""
for a in "$@"; do
    case "$a" in
        s3|s3api|ecr|route53|ec2|dlm|sts|iam|budgets|ce) ;; # services
        *) for w in $a; do :; done ;;
    esac
done
if [[ -f "$STUB/aws-fails" ]]; then echo "aws stub: failure knob" >&2; exit 1; fi
if [[ "$1 $2" == "s3 cp" && -f "$STUB/aws-fails-s3cp" ]]; then
    echo "aws stub: s3 cp failure knob" >&2; exit 1
fi
case "$1 $2" in
    "iam put-role-policy")
        role="" policy="" doc=""
        while (( $# )); do
            case "$1" in
                --role-name) role="$2" ;;
                --policy-name) policy="$2" ;;
                --policy-document) doc="$2" ;;
            esac
            shift
        done
        [[ -n "$role" && -n "$policy" && "$doc" == file://* ]] || exit 1
        mkdir -p "$STUB/iam/$role" || exit 1
        cp "${doc#file://}" "$STUB/iam/$role/$policy.json"
        exit $? ;;
    "s3 cp")
        src="$3"; dst="$4"
        if [[ "$src" == s3://* ]]; then
            key="${src#s3://}"; bucket="${key%%/*}"; key="${key#*/}"
            if [[ -f "$STUB/s3/$bucket/$key" ]]; then
                cp "$STUB/s3/$bucket/$key" "$dst" 2>/dev/null || exit 1
                exit 0
            fi
            echo "aws stub: no such object $src" >&2; exit 1
        elif [[ "$dst" == s3://* ]]; then
            key="${dst#s3://}"; bucket="${key%%/*}"; key="${key#*/}"
            mkdir -p "$STUB/s3/$bucket/$(dirname "$key")"
            cp "$src" "$STUB/s3/$bucket/$key" 2>/dev/null || exit 1
            exit 0
        fi
        exit 1 ;;
    "s3 ls")
        # s3 ls s3://bucket/prefix/ → "PRE name/" lines from the tree
        target="${@: -1}"; target="${target#s3://}"
        bucket="${target%%/*}"; prefix="${target#*/}"
        [[ -d "$STUB/s3/$bucket/$prefix" ]] || exit 0
        for d in "$STUB/s3/$bucket/$prefix"/*/; do
            [[ -d "$d" ]] && echo "PRE $(basename "$d")/"
        done
        exit 0 ;;
esac
case "$1" in
    s3api)
        case "$2" in
            list-objects-v2)
                bucket=""; prefix=""
                prev=""
                for a in "${@:3}"; do
                    [[ "$prev" == "--bucket" ]] && bucket="$a"
                    [[ "$prev" == "--prefix" ]] && prefix="$a"
                    prev="$a"
                done
                {
                    echo '{ "Contents": ['
                    first=1
                    while IFS= read -r f; do
                        [[ -f "$f" ]] || continue
                        key="$prefix$(basename "$f")"
                        (( first )) || echo ","
                        printf '  {"Key": "%s", "Size": %s}' "$key" "$(stat -c %s "$f")"
                        first=0
                    done < <(ls "$STUB/s3/$bucket/$prefix"* 2>/dev/null | sort)
                    echo ''
                    echo '] }'
                } | jq -c . 2>/dev/null || echo '{"Contents": []}'
                exit 0 ;;
            head-object)
                key=""; bucket=""
                prev=""
                for a in "${@:3}"; do
                    [[ "$prev" == "--bucket" ]] && bucket="$a"
                    [[ "$prev" == "--key" ]] && key="$a"
                    prev="$a"
                done
                f="$STUB/s3/$bucket/$key"
                if [[ -f "$f" ]]; then
                    out=""
                    prev=""
                    for a in "${@:3}"; do
                        [[ "$prev" == "--query" ]] && out="$a"
                        prev="$a"
                    done
                    case "$out" in
                        ContentLength) stat -c %s "$f"; exit 0 ;;
                        LastModified) echo "2026-11-19T00:00:00Z"; exit 0 ;;
                    esac
                    exit 0
                fi
                exit 1 ;;
            get-bucket-lifecycle-configuration)
                cat "$STUB/s3-lifecycle.json" 2>/dev/null || exit 1
                exit 0 ;;
        esac
        exit 0 ;;
    ecr)
        case "$2" in
            describe-repositories)
                [[ -d "$STUB/ecr/$4" ]]; exit $? ;;
            create-repository)
                mkdir -p "$STUB/ecr/$4"; exit $? ;;
            put-lifecycle-policy)
                cp "${6#file://}" "$STUB/ecr/$4/lifecycle.json"; exit $? ;;
            get-login-password)
                [[ -f "$STUB/ecr-login-fails" ]] && exit 1
                echo "stub-ecr-password"
                exit 0 ;;
        esac
        exit 0 ;;
    route53)
        case "$2" in
            list-resource-record-sets)
                [[ -f "$STUB/aws-fails-route53" ]] && exit 1
                zone=""; start=""; starttype=""
                prev=""
                for a in "${@:3}"; do
                    [[ "$prev" == "--hosted-zone-id" ]] && zone="$a"
                    [[ "$prev" == "--start-record-name" ]] && start="$a"
                    [[ "$prev" == "--start-record-type" ]] && starttype="$a"
                    prev="$a"
                done
                jq -c --arg s "${start,,}" \
                   '[.[] | select((.Name | ascii_downcase) >= $s)] | sort_by(.Name) | .[0:1] | {ResourceRecordSets: .}' \
                   "$STUB/r53/$zone.json" 2>/dev/null || echo '{"ResourceRecordSets": []}'
                exit 0 ;;
            change-resource-record-sets)
                echo "route53 change $*" >> "$STUB/r53-changes.log"
                [[ -f "$STUB/r53-change-fails" ]] && exit 1
                echo "/change/StubChange1"
                exit 0 ;;
            wait|get-change)
                exit 0 ;;
        esac
        exit 0 ;;
    ec2)
        case "$2" in
            describe-addresses)
                [[ -f "$STUB/aws-fails-describe-addresses" ]] && exit 1
                cat "$STUB/ec2-addresses.json" 2>/dev/null || echo '{"Addresses": []}'
                exit 0 ;;
            describe-instances)
                cat "$STUB/aws-describe-instances" 2>/dev/null || true
                exit 0 ;;
            describe-images)
                cat "$STUB/aws-describe-images" 2>/dev/null || true
                exit 0 ;;
            stop-instances)
                [[ -f "$STUB/aws-stop-fails" ]] && { echo "aws stub: stop failure knob" >&2; exit 1; }
                exit 0 ;;
            terminate-instances)
                [[ -f "$STUB/aws-terminate-fails" ]] && exit 1
                exit 0 ;;
            wait)
                [[ -f "$STUB/aws-wait-fails" ]] && exit 1
                exit 0 ;;
            create-tags)
                exit 0 ;;
        esac
        exit 0 ;;
    sts)
        [[ "$2" == get-caller-identity ]] && { echo 232168665831; exit 0; }
        exit 0 ;;
esac
exit 0
EOF

    _write_stub "$bin/dig" <<'EOF'
#!/bin/bash
# dig stub: answers +short A lookups from $STUB/dig/<name> (one IPv4
# per line). A missing name or the $STUB/dig-fails knob means a
# resolver failure (empty output, exit 9), never a silent wrong
# answer.
[[ -f "$STUB/dig-fails" ]] && exit 9
name=""
for a in "$@"; do
    case "$a" in
        @*) ;;
        A) ;;
        *) [[ "$a" != -* && "$a" != +* ]] && name="$a" ;;
    esac
done
f="$STUB/dig/${name,,}"
[[ -f "$f" ]] && cat "$f"
exit 0
EOF

    _write_stub "$bin/sudo" <<'EOF'
#!/bin/bash
# sudo stub: logs, then runs the command (stub binaries resolve via
# PATH; real binaries like install/rm/tee/sed/mkdir run for real).
# /data/k8s paths are redirected into the sandbox (the script's
# hardcoded hostPath root must not be touched by tests).
if [[ "${1:-}" == "-n" && "${2:-}" == "true" ]]; then exit 0; fi
args=()
for a in "$@"; do
    case "$a" in
        /data/k8s/*) a="$STUB/data-k8s/${a#/data/k8s/}" ;;
    esac
    args+=("$a")
done
echo "sudo ${args[*]}" >> "$STUB/sudo.log"
exec "${args[@]}"
EOF

    _write_stub "$bin/ssh" <<'EOF'
#!/bin/bash
# ssh stub: records the full command and evaluates the remote command
# string with bash -c — the same single reparse the remote login shell
# performs. Standard input is carried as the real client carries it
# (the foot of this stub). Set STUB_NO_SSH_EXEC=1 to record only;
# $STUB/ssh-fails exits 1; $STUB/ssh-unreachable answers like a host
# nobody can reach (its message on stderr, exit 255). The destination
# is the first argument that is neither an option nor the value of an
# -o.
host=""; skip=0
for a in "$@"; do
    if (( skip )); then skip=0; continue; fi
    if [[ "$a" == "-o" ]]; then skip=1; continue; fi
    [[ "$a" == -* ]] && continue
    host="$a"; break
done
printf 'ssh %q\n' "$*" >> "$STUB/ssh.log"
if [[ -f "$STUB/ssh-unreachable" ]]; then
    echo "ssh: connect to host ${host} port 22: No route to host" >&2
    exit 255
fi
[[ -f "$STUB/ssh-fails" ]] && exit 1
if [[ "${STUB_NO_SSH_EXEC:-}" == "1" ]]; then exit 0; fi
if [[ "${1:-}" == "-t" || "${1:-}" == "-tt" ]]; then shift; fi
cmd="${@: -1}"
# Arrival simulation: this stub plays the deploy host, so rewrite the
# forwarded host pins to this sandbox's site before evaluating the
# remote command — otherwise the "remote" launcher still believes it
# is not on the deploy host and forwards again, forever. The site is
# the sandbox's site marker when it has one (local_site reads it
# there, exactly as the script does: a stamped evo-x2 sandbox behaves
# the same on evo-x2 and on a CI runner), else the hostname.
# DEPLOY_HOST is rewritten to whatever the forwarded export pins it
# to — the caller's ambient host, or the site deploy-from-modelbank
# selected with --site — never from this stub's own environment, which
# holds only the caller's. STAGING_HOST still comes from there.
real=$(hostname)
marker="${STUB%/stub}/state/site"
[[ -s "$marker" ]] && real=$(head -n1 "$marker")
# A simulated second site: with STUB_REMOTE_SITES set and a root
# for the destination (make_remote_site), the "remote" is that site —
# its marker is the arrival site, and every forwarded DATA_UI_STATE
# pin in the command is retargeted to its root, so the site's script
# reads its own pool (and its own marker: the cross-site snapshot
# verbs check it). Otherwise the stub behaves exactly as it did.
if [[ -n "${STUB_REMOTE_SITES:-}" && -n "$host" && -d "${STUB_REMOTE_SITES}/${host}" ]]; then
    site_root="${STUB_REMOTE_SITES}/${host}"
    [[ -s "${site_root}/site" ]] && real=$(head -n1 "${site_root}/site")
    shopt -s extglob
    cmd=${cmd//DATA_UI_STATE=+([A-Za-z0-9._\/-])/DATA_UI_STATE=$site_root}
fi
shopt -s extglob
cmd=${cmd//DEPLOY_HOST=+([A-Za-z0-9._-])/DEPLOY_HOST=$real}
if [[ -n "${STAGING_HOST:-}" && "$STAGING_HOST" != "$real" ]]; then
    cmd=${cmd//STAGING_HOST=$STAGING_HOST/STAGING_HOST=$real}
fi
# Everything executed below this line is the simulated REMOTE side;
# its ros calls log separately so tests can attribute compiles to a
# side (the caller forwards, the remote launcher works). And like a
# real ssh login, the remote side starts from a SCRUBBED environment:
# PATH/HOME/TERM/TMPDIR plus the stub plumbing only. The caller's
# environment (secrets included) must not leak across — the forwarded
# allowlist inside the command string is the only channel.
# UPDATE_LOCAL_PROJECTS_ROOT rides the stub plumbing, not the
# forwarded allowlist (production never forwards it; the remote host
# has its own local-projects): the simulated remote host's root IS the
# harness root, so a remote-side deploy's update_local_projects can
# never reach the operator's real ~/.roswell clones.
export ROS_LOG="${ROS_LOG:-$STUB/ros-remote.log}"
# Standard input, as the real client carries it. With -n the remote
# reads /dev/null. Without it the remote reads this side's standard
# input, and what stands unread when the remote exits is thrown
# away: the real client has been reading all along, and everything
# it read that the remote never took is gone with the connection.
# The stub used to hand every call the same untouched standard
# input, which is how `psql <site>:prd:<name> < fix.sql` passed its
# relay test while the identity check's ssh ate the feed. Two
# standard inputs are left alone: a terminal (handed to the remote
# as before, so nothing stays behind reading it), and one with
# nothing to read — read -t 0 answers at once, true when bytes or
# an end stand on it (a drain then returns at once), false when
# nothing does — an idle pipe must not hold the stub open.
remote=(env -i PATH="$PATH" HOME="${STUB_REMOTE_HOME:-$HOME}" TERM="${TERM:-xterm}" \
     TMPDIR="${TMPDIR:-/tmp}" STUB="$STUB" ROS_LOG="$ROS_LOG" STUB_SSH_REMOTE=1 \
     UPDATE_LOCAL_PROJECTS_ROOT="${UPDATE_LOCAL_PROJECTS_ROOT:-${STUB%/stub}/local-projects}" \
     bash -c "$cmd")
n_opt=0 skip=0 a
for a in "$@"; do
    if (( skip )); then skip=0; continue; fi
    case "$a" in -o) skip=1 ;; -n) n_opt=1 ;; -*) ;; *) break ;; esac
done
if (( n_opt )); then exec "${remote[@]}" </dev/null; fi
if [[ -t 0 ]]; then exec "${remote[@]}"; fi
"${remote[@]}"; st=$?
if IFS= read -r -t 0 _; then cat >/dev/null; fi
exit "$st"
EOF

    _write_stub "$bin/scp" <<'EOF'
#!/bin/bash
# scp stub: copies to/from the local path behind host:path. An -o and
# its value are skipped (never read as an operand); a host: prefix is
# stripped from either operand only before the first slash, which is
# scp's own rule. $STUB/scp.log holds one `scp <src> <dst>` line per
# call, operands as given. Knobs: $STUB/scp-fails (exit 1, copies
# nothing) and $STUB/scp-flip (copies, then flips one byte in the
# middle of the destination: the size holds, only a hash check can
# catch it).
args=()
skip=0
for a in "$@"; do
    if (( skip )); then skip=0; continue; fi
    if [[ "$a" == "-o" ]]; then skip=1; continue; fi
    [[ "$a" == -* ]] && continue
    args+=("$a")
done
src="${args[0]}"
dst="${args[1]}"
echo "scp ${src} ${dst}" >> "$STUB/scp.log"
[[ -f "$STUB/scp-fails" ]] && exit 1
strip_host() {
    local op="$1" before_slash="${1%%/*}" before_colon="${1%%:*}"
    if [[ -n "$before_colon" && "$before_colon" != "$op" \
          && ( "$before_slash" == "$op" || ${#before_colon} -lt ${#before_slash} ) ]]; then
        printf '%s\n' "${op#*:}"
    else
        printf '%s\n' "$op"
    fi
}
src="$(strip_host "$src")"
dst="$(strip_host "$dst")"
cp -- "$src" "$dst"
if [[ -f "$STUB/scp-flip" && -f "$dst" ]]; then
    size=$(stat -c %s "$dst")
    if (( size > 0 )); then
        off=$((size / 2))
        byte=$(dd if="$dst" bs=1 skip="$off" count=1 2>/dev/null | od -An -tu1 | tr -d ' ')
        printf "$(printf '\\%03o' $(( byte ^ 255 )))" \
            | dd of="$dst" bs=1 seek="$off" conv=notrunc status=none
    fi
fi
EOF

    _write_stub "$bin/systemctl" <<'EOF'
#!/bin/bash
# Stateful systemd fake. Unit state lives in $STUB/systemd-units/<unit>
# as "<enabled|disabled> <active|inactive|activating|reloading|failed|masked|unknown> <invocation-id>".
echo "systemctl $*" >> "$STUB/systemctl.log"
# What the caller did for the user manager's runtime directory (the
# item verbs set it when nothing did).
echo "XDG_RUNTIME_DIR=${XDG_RUNTIME_DIR:-unset}" >> "$STUB/systemctl-xdg.log"
# The verb is the first word that is not a leading global flag
# (--user, --quiet): `systemctl --user enable --now UNIT` enables. The
# item verbs talk to the user manager, so without this every call of
# theirs read as the verb `--user` and fell through to the silent arm.
while [[ "${1:-}" == -* ]]; do shift; done
cmd="${1:-}"; shift || true
# --now rides enable (which then starts the unit too) and disable
# (which then stops it), as the real systemctl does.
now=0
for a in "$@"; do [[ "$a" == "--now" ]] && now=1; done
# strip global flags, keep positional words
pos=()
for a in "$@"; do
    case "$a" in
        --*) ;;
        -*) ;;
        *) pos+=("$a") ;;
    esac
done
u="${pos[0]}"
# Like real systemctl, a unit without a suffix means .service (sd_set_unit
# callers and the script both say "dataui@books"; list-units matches
# dataui@*.service files).
case "$u" in *.service|*.timer|*.socket|*.target) ;; *) u="${u}.service" ;; esac
sd_dir="$STUB/systemd-units"
[[ "${STUB_SSH_REMOTE:-}" == "1" && -d "$STUB/systemd-units-remote" ]] && sd_dir="$STUB/systemd-units-remote"
sf="$sd_dir/$u"
read -r en ac inv < <(cat "$sf" 2>/dev/null || echo missing unknown unknown)
case "$cmd" in
    is-enabled)
        echo "$en"
        [[ "$en" == "enabled" ]] && exit 0 || exit 1 ;;
    is-active)
        echo "$ac"
        [[ "$ac" == "active" ]] && exit 0 || exit 3 ;;
    show)
        # show UNIT -p InvocationID --value  (any flag order)
        for a in "$@"; do
            if [[ "$prev" == "-p" && "$a" == "InvocationID" ]]; then want=1; fi
            prev="$a"
        done
        if [[ "${want:-}" == "1" ]]; then echo "$inv"; fi
        exit 0 ;;
    enable)
        [[ -f "$STUB/systemctl-fails" ]] && exit 1
        (( now )) && ac=active
        echo "enabled $ac $inv" > "$sf"; exit 0 ;;
    disable)
        [[ -f "$STUB/systemctl-fails" ]] && exit 1
        (( now )) && ac=inactive
        echo "disabled $ac $inv" > "$sf"; exit 0 ;;
    reset-failed)
        # A failed unit is inactive again afterwards; any other state
        # is left as it is.
        [[ -f "$STUB/systemctl-fails" ]] && exit 1
        [[ "$ac" == failed ]] && ac=inactive
        echo "$en $ac $inv" > "$sf"; exit 0 ;;
    start)
        [[ -f "$STUB/systemctl-fails" ]] && exit 1
        if [[ "$u" == "dataui-reset.service" ]]; then
            beh="ok"; [[ -f "$STUB/reset-behavior" ]] && beh=$(cat "$STUB/reset-behavior")
            case "$beh" in
                block) echo "disabled activating $inv" > "$sf"; exit 0 ;;
                fail)  echo "disabled failed $inv" > "$sf"; exit 1 ;;
                *)     echo "disabled inactive ran$(date +%s%N)" > "$sf"; exit 0 ;;
            esac
        fi
        echo "$en active $inv" > "$sf"; exit 0 ;;
    stop)
        [[ -f "$STUB/systemctl-fails" ]] && exit 1
        echo "$en inactive $inv" > "$sf"
        # catch-up emulation: a test hook can flip another unit's
        # state when this one stops (systemd starting the reset
        # service as the timer pauses)
        if [[ -x "$STUB/hooks/$u.on-stop" ]]; then
            bash "$STUB/hooks/$u.on-stop" || true
        fi
        exit 0 ;;
    restart)
        [[ -f "$STUB/systemctl-fails" ]] && exit 1
        newinv="$(head -c 16 /dev/urandom | od -An -tx1 | tr -d ' \n')"
        echo "$en active $newinv" > "$sf"
        # profile-run.sh reads the origin once, at process start. A
        # later edit to profile.env cannot change the running server.
        if [[ "$u" == dataui@modelbank.service ]]; then
            sed -n 's/^PUBLIC_ORIGIN=//p' \
                "$DATA_UI_STATE/profiles/modelbank/profile.env" \
                > "$STUB/modelbank-origin"
        fi
        # The unit's wrapper "prints" its startup lines into the journal
        # (what profile-run.sh + the ASDF load contract would emit).
        ck="${DATA_UI_CHECKOUT:-/data/data-ui/repos/staging}"
        if [[ ! -f "$STUB/journal-silent/$u" ]]; then
            mkdir -p "$STUB/journal"
            printf '%s\n' \
                "profile-run: checkout: $ck" \
                "DATA-UI-ASDF-SOURCE=$ck/" \
                "DATA-UI-PACKAGE-ROOT=$ck/" \
                >> "$STUB/journal/$u"
        fi
        if [[ -x "$STUB/hooks/$u.post-restart" ]]; then
            bash "$STUB/hooks/$u.post-restart" || true
        fi
        exit 0 ;;
    daemon-reload)
        [[ -f "$STUB/systemctl-fails" ]] && exit 1
        exit 0 ;;
    list-units)
        pattern="${pos[0]}"
        for f in "$sd_dir"/*; do
            [[ -e "$f" ]] || continue
            unit=$(basename "$f")
            # ${pattern%@*} cannot recover the base ('dataui@*.service'
            # would yield 'dataui', never 'dataui@') — test the pattern
            # shape directly instead.
            [[ "$unit" == "$pattern" \
               || ( "$pattern" == dataui@* && "$unit" == dataui@*.service ) \
               || ( "$pattern" == dataui-swank-* && "$unit" == $pattern ) ]] || continue
            read -r e2 a2 i2 < "$f"
            echo "$unit loaded $a2 $a2 Data UI unit"
        done
        exit 0 ;;
    *)
        exit 0 ;;
esac
EOF

    _write_stub "$bin/journalctl" <<'EOF'
#!/bin/bash
# journalctl fake over $STUB/journal/<unit> (one line per entry; the
# cursor is the line count). A unit without a suffix means .service,
# matching the systemctl stub's state files. Every call's argv is
# recorded on $STUB/journalctl.log, as kubectl.log and psql.log record
# theirs (the logs verb's tests read the reader's argv there). --user
# and -M <user>@ are accepted and ignored: the fake holds one journal.
# A plain read prints the unit's entries — the last N under -n N — and
# -f changes nothing (nothing appends to the fake while it runs).
echo "journalctl $*" >> "$STUB/journalctl.log"
unit=""; after=""; showcursor=""; lines=""
prev=""
for a in "$@"; do
    case "$prev" in
        -u) unit="$a" ;;
        --after-cursor) after="${a#*:}" ;;
        -n) lines="$a" ;;
    esac
    case "$a" in
        --show-cursor) showcursor=1 ;;
    esac
    prev="$a"
done
case "$unit" in *.service|*.timer|*.socket|*.target) ;; *) unit="${unit}.service" ;; esac
f="$STUB/journal/$unit"
cur=0
[[ -f "$f" ]] && cur=$(wc -l < "$f")
if [[ -n "$showcursor" ]]; then
    echo "-- cursor: $cur"
    exit 0
fi
if [[ -n "$after" ]]; then
    tail -n +"$((after + 1))" "$f" 2>/dev/null
    exit 0
fi
if [[ -n "$lines" ]]; then
    tail -n "$lines" "$f" 2>/dev/null
    exit 0
fi
cat "$f" 2>/dev/null
exit 0
EOF

    _write_stub "$bin/curl" <<'EOF'
#!/bin/bash
# curl stub: URL is the last non-flag argument (or after -d payloads).
# Full argv is recorded to $STUB/curl.log (the --resolve pin assertions
# read it).
echo "curl $*" >> "$STUB/curl.log"
url=""
prev=""
for a in "$@"; do
    case "$a" in
        http://*|https://*) url="$a" ;;
    esac
    prev="$a"
done
# The fake Model Bank (tests/scripts/fake-modelbank.sh): while
# $STUB/modelbank/fake.sh stands, every /api/ call under the base URL a
# test declared in $STUB/modelbank/base is the fake's — it prints the
# reply and the status line itself, as this stub does. A /health or
# /robots.txt on the same port stays below, so the gates are untouched.
if [[ -n "$url" && -f "$STUB/modelbank/fake.sh" ]]; then
    base=$(cat "$STUB/modelbank/base" 2>/dev/null)
    if [[ -n "$base" && "$url" == "$base"/api/* ]]; then
        FAKE_MODELBANK_DIR="$STUB/modelbank" bash "$STUB/modelbank/fake.sh" "$@"
        exit $?
    fi
fi
case "$url" in
    http://127.0.0.1:*/robots.txt)
        read -r origin < "$STUB/modelbank-origin" || exit 7
        printf 'User-agent: *\nAllow: /\nSitemap: %s/sitemap.xml\n' "$origin"
        exit 0 ;;
    # IMDSv2 (the EC2 metadata service): token via PUT, values via GET,
    # from $STUB/imds-* fixtures. A missing fixture is a dead metadata
    # service (empty output, exit 7) — what site_public_ip sees off-EC2.
    http://169.254.169.254/latest/api/token)
        [[ -f "$STUB/imds-token" ]] && { cat "$STUB/imds-token"; exit 0; }
        exit 7 ;;
    http://169.254.169.254/latest/meta-data/public-ipv4)
        [[ -f "$STUB/imds-public-ip" ]] && { cat "$STUB/imds-public-ip"; exit 0; }
        exit 7 ;;
    http://169.254.169.254/latest/meta-data/instance-id)
        [[ -f "$STUB/imds-instance-id" ]] && { cat "$STUB/imds-instance-id"; exit 0; }
        exit 7 ;;
esac
port=""
if [[ "$url" =~ :([0-9]+) ]]; then port="${BASH_REMATCH[1]}"; fi
# Simulated connection refusal: a countdown file curl-refuse-<port>
# makes each call on that port exit 1 while the count lasts (a service
# briefly unreachable right after rollout -- the hop probe's transient
# case). Checked before the hook and the responses: a refused
# connection has neither.
if [[ -n "$port" && -f "$STUB/curl-refuse-$port" ]]; then
    n=$(cat "$STUB/curl-refuse-$port" 2>/dev/null)
    if [[ "$n" =~ ^[0-9]+$ ]] && (( n > 0 )); then
        echo $(( n - 1 )) > "$STUB/curl-refuse-$port"
        exit 1
    fi
fi
if [[ -n "$port" && -x "$STUB/hooks/curl-$port" ]]; then
    bash "$STUB/hooks/curl-$port" "$url" || true
fi
code=""
if [[ -f "$STUB/curl-responses" ]]; then
    while read -r pat c; do
        [[ -z "$pat" ]] && continue
        if [[ "$url" == *"$pat"* ]]; then code="$c"; break; fi
    done < "$STUB/curl-responses"
fi
if [[ -z "$code" ]]; then
    case "$url" in
        */health) code=200 ;;
        *) code=000 ;;
    esac
fi
printf '%s\n' "$code"
exit 0
EOF

    _write_stub "$bin/npm" <<'EOF'
#!/bin/bash
echo "npm $* (cwd=$(pwd))" >> "$STUB/npm.log"
[[ -f "$STUB/npm-fails" ]] && exit 1
exit 0
EOF

    _write_stub "$bin/haproxy" <<'EOF'
#!/bin/bash
echo "haproxy $*" >> "$STUB/haproxy.log"
[[ "$1" == "-c" ]] || exit 0
[[ -f "$STUB/haproxy-validate-fails" ]] && exit 1
exit 0
EOF

    _write_stub "$bin/psql" <<'EOF'
#!/bin/bash
# psql stub: the drain query's rows come from $STUB/psql-rows. Tests
# that run a REAL postgres create $STUB/psql-pass-through to exec the
# real binary instead.
echo "psql $*" >> "$STUB/psql.log"
# $STUB/psql-records-stdin: copy standard input to $STUB/psql.stdin
# before anything else (the psql target tests: a question read from the
# terminal must leave the SQL on standard input whole). Only a test
# that feeds a pipe or a file sets it.
[[ -f "$STUB/psql-records-stdin" ]] && cat > "$STUB/psql.stdin"
# What the item tests read back: the password the script exported for
# host psql (one line a call), and the file of the last -f call.
echo "PGPASSWORD=$PGPASSWORD" >> "$STUB/psql.env"
prev=""
row_name=""
for a in "$@"; do
    if [[ "$prev" == "-f" && -f "$a" ]]; then cp "$a" "$STUB/psql-last-file"; fi
    # deploy-from-modelbank's row read names its row as a psql variable.
    [[ "$prev" == "-v" && "$a" == row_name=* ]] && row_name="${a#row_name=}"
    prev="$a"
done
if [[ -f "$STUB/psql-pass-through" ]]; then
    exec /usr/bin/psql "$@"
fi
[[ -f "$STUB/psql-fails" ]] && { echo "psql: stub failure (psql-fails)" >&2; exit 2; }
# $STUB/psql-row-pass-through: only the row read reaches the real
# binary (a test that deploys needs the rest of the calls stubbed).
if [[ -n "$row_name" && -f "$STUB/psql-row-pass-through" ]]; then
    exec /usr/bin/psql "$@"
fi
if [[ "$*" == *"-Atc"* && -f "$STUB/psql-rows" ]]; then
    cat "$STUB/psql-rows"
fi
# The row read (-v row_name=NAME, SQL on stdin — ignored here): the one
# JSON object the real query answers. $STUB/psql-json replaces the
# whole answer (malformed shapes, a NULL :model); otherwise the rows
# of $STUB/psql-models.json ({row name: model text}, a JSON null being
# SQL NULL) answer, and a name they do not hold is {found:false}.
if [[ -n "$row_name" ]]; then
    if [[ -f "$STUB/psql-json" ]]; then
        cat "$STUB/psql-json"
    elif [[ -f "$STUB/psql-models.json" ]]; then
        # -n: the model text is fixture data, and stdin is the ignored
        # SQL — jq must not try to read either as input.
        jq -n -c --arg k "$row_name" --slurpfile db "$STUB/psql-models.json" \
           '($db[0] | has($k)) as $found
            | if $found then {found:true, name:$k, model:$db[0][$k]} else {found:false} end'
    else
        echo '{"found":false}'
    fi
fi
exit 0
EOF

    _write_stub "$bin/ss" <<'EOF'
#!/bin/bash
# ss stub: prints a listener line for every marker in $STUB/ss/
# (or $STUB/ss-remote/ when running on the simulated remote side).
ss_dir="$STUB/ss"
[[ "${STUB_SSH_REMOTE:-}" == "1" ]] && ss_dir="$STUB/ss-remote"
for f in "$ss_dir"/*; do
    [[ -e "$f" ]] || continue
    echo "LISTEN 0 128 127.0.0.1:$(basename "$f") users:((\"fake\"))"
done
exit 0
EOF

    _write_stub "$bin/stat" <<'EOF'
#!/bin/bash
# stat stub: the real stat, except the one call that answers an item
# folder's owner — item_owner's `stat -c '%u %g %U' -- FOLDER`. While
# $STUB/item-owner stands, that call answers with the file's contents
# (the owner a test wants: the harness cannot switch users) — for a
# folder that is there, since a missing one is the verb's own refusal;
# every other call, in the script as in a test, reaches the real stat.
if [[ "${1:-}" == -c && "${2:-}" == '%u %g %U' && "${3:-}" == -- \
      && -e "${4:-}" && -f "$STUB/item-owner" ]]; then
    cat "$STUB/item-owner"
    exit 0
fi
exec /usr/bin/stat "$@"
EOF
}

_write_stub() {
    local path="$1"
    {
        echo '#!/bin/bash'
        echo "STUB=\"$STUB\""
        echo "export STUB"
        cat
    } > "$path"
    chmod +x "$path"
}

# ---------------------------------------------------------------------------
# Helpers shared by tests
# ---------------------------------------------------------------------------

require_pty() { # require_pty — the tools the terminal tests need, or skip
    # The psql target tests that answer a question run the subject under
    # a pseudo-terminal (pty_run, util-linux script) or in a session
    # without one (NO_TTY=1, util-linux setsid). Without the tools the
    # test is skipped, as the suite skips its Docker and SBCL tests.
    if ! command -v script >/dev/null 2>&1 || ! command -v setsid >/dev/null 2>&1; then
        skip_test "util-linux script/setsid missing; the terminal tests are skipped"
        return 1
    fi
    return 0
}

pty_run() { # pty_run REPLY SQL WORDS...
    # pty_run REPLY SQL WORDS... — WORDS under a pseudo-terminal
    # (util-linux script), in the harness environment as run_cli builds
    # it and from PTY_CWD (default: the harness work directory), with
    # REPLY typed at that terminal and — when SQL is given — SQL on the
    # command's standard input through a pipe: the shape of `psql
    # <target> < fix.sql` answered by hand. The terminal's output (the
    # echo of the reply, the question, stderr) is in PTY_OUTPUT; the
    # status is the command's (script -e). With no SQL the command's
    # standard input IS the terminal, as in an interactive session —
    # and then nothing in WORDS may read it to an end. One bash composes
    # and one bash parses: the command is written to a runner file with
    # %q for every word, because script hands its command line to
    # /bin/sh, which may be dash and does not read that quoting.
    local reply="$1" sql="$2" cmd="" w runner="$H/pty-run.sh"
    shift 2
    for w in "$@"; do cmd+=" $(printf '%q' "$w")"; done
    cmd="${cmd# }"
    [[ -z "$sql" ]] || cmd="printf '%s\\n' $(printf '%q' "$sql") | $cmd"
    {
        cli_env_statements
        printf 'cd %q || exit 1\n' "${PTY_CWD:-$H/work}"
        printf '%s\n' "$cmd"
    } > "$runner"
    PTY_OUTPUT=$(printf '%s\n' "$reply" \
        | script -qec "bash $(printf '%q' "$runner")" /dev/null)
}

green_deploy() { # green_deploy MODEL — a fully stubbed-green deploy
    default_fields >/dev/null
    [[ -d "$H/repos/production" ]] || true
    run_cli deploy "$1"
}

stub_count() {
    # stub_count PATTERN LOG — number of lines matching PATTERN in LOG,
    # normalized to a bare "0" when the log is absent or nothing
    # matches. grep -c already prints 0 (and exits 1) on no match and
    # prints nothing on a missing file; the old `|| echo 0` idiom
    # appended a SECOND 0 on the no-match path, producing "0\n0" and
    # corrupting every assertion that consumed it.
    local n
    n=$(grep -cF -- "$1" "$2" 2>/dev/null) || true
    echo "${n:-0}"
}

compile_calls() { stub_count 'init-database' "$STUB/ros.log"; }
remote_compile_calls() { stub_count 'init-database' "$STUB/ros-remote.log"; }
grep_sudo()    { grep -F -- "$1" "$STUB/sudo.log" 2>/dev/null || true; }
grep_systemctl() { grep -F -- "$1" "$STUB/systemctl.log" 2>/dev/null || true; }

stable_copy() { echo "$H/repos/production/models/local/$1.lisp"; }
incoming_dir() { echo "$H/repos/production/models/local/deploy-incoming"; }

forge_envelope_deploy() {
    # forge_envelope_deploy ROLE LOCK_FD SHA KIND CAND_PATH CAND_SHA MODEL
    # Slot layout must mirror parse_internal_envelope exactly:
    # ROLE REMOTE BRANCH FULL_SHA LOCK_FD PROD_LOCK_FD KIND PATH SHA
    # ACTION ARGS... (LOCK_FD and PROD_LOCK_FD must differ; KIND none
    # requires '-' path/sha).
    local role="$1" fdv="$2" sha="$3" kind="$4" cand="$5" csha="$6" model="$7"
    [[ -x "$H/repos/production/scripts/data-ui" ]] || { echo "no prod clone"; return 127; }
    run_prod_cli "__DATA_UI_REEXEC_V1__" "$role" public master "$sha" \
        "$fdv" - "$kind" "$cand" "$csha" deploy "$model"
}

deploy_envelope_sha() { public_master_sha; }

make_ns_fixture() { # make_ns_fixture NAME [NODEPORT]
    local name="$1" port="${2:-30310}"
    mkdir -p "$STUB/k8s/ns" "$STUB/k8s/nodeport" "$STUB/k8s/secret/dataui-$name-secrets" "$STUB/k8s/pv"
    touch "$STUB/k8s/ns/dataui-$name"
    echo "$port" > "$STUB/k8s/nodeport/dataui-$name"
    echo "dbpw" > "$STUB/k8s/secret/dataui-$name-secrets/db-password"
    echo "adminpw" > "$STUB/k8s/secret/dataui-$name-secrets/admin-password"
    echo "jwt" > "$STUB/k8s/secret/dataui-$name-secrets/jwt-secret"
    echo "$H/state/k8s/$name/files" > "$STUB/k8s/pv/dataui-$name-demo-files-pv"
}

make_remote_site() { # make_remote_site ROOT SITE — a second site for the ssh stub
    # Its root holds the snapshot pool and the site marker: with
    # STUB_REMOTE_SITES naming the parent, the stub plays this site for
    # every ssh to SITE (its marker is the arrival site, a forwarded
    # DATA_UI_STATE is retargeted to the root).
    mkdir -p "$1/snapshots"
    printf '%s\n' "$2" > "$1/site"
}

start_swank_fake() {
    # start_swank_fake PORT VALUE — a real listener speaking the
    # CLASSIC swank wire protocol (6-hex length-prefixed s-expressions,
    # as swank/rpc.lisp serves and swank_eval_string speaks): reads one
    # (:emacs-rex (swank:interactive-eval ...)) request per connection
    # and answers (:return (:ok "[[VALUE]]") 1). The deploy-script
    # probe (its expression mentions scripts/data-ui) gets
    # VALUE + scripts/data-ui, like the real image would.
    local port="$1" value="$2"
    python3 - "$port" "$value" <<'PYEOF' &
import socket, sys
port, value = int(sys.argv[1]), sys.argv[2]
def frame(p): return b"%06x" % len(p) + p
srv = socket.socket(); srv.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
srv.bind(("127.0.0.1", port)); srv.listen(4)
while True:
    try: c, _ = srv.accept()
    except OSError: break
    try:
        f = c.makefile("rb")
        hdr = b""
        while len(hdr) < 6:
            ch = f.read(6 - len(hdr))
            if not ch: raise EOFError
            hdr += ch
        body = f.read(int(hdr, 16))
        result = value + ("scripts/data-ui" if b"scripts/data-ui" in body else "")
        reply = b'(:return (:ok "[[' + result.encode() + b']]") 1)'
        c.sendall(frame(reply))
    except Exception:
        pass
    finally:
        try: c.close()
        except Exception: pass
PYEOF
    SWANK_FAKE_PIDS+=($!)
}

cleanup_swank_fakes() {
    local p
    for p in "${SWANK_FAKE_PIDS[@]:-}"; do kill "$p" 2>/dev/null || true; done
    SWANK_FAKE_PIDS=()
}
SWANK_FAKE_PIDS=()

git_in() { git -C "$2" "${@:3}" 2>/dev/null; }

# ---------------------------------------------------------------------------
# Sources
# ---------------------------------------------------------------------------

test_sources_default_public_master() {
    default_fields
    expect_ok run_cli deploy todos
    assert_eq "$(prod_sha)" "$(public_master_sha)" "prod HEAD == public/master"
    assert_contains "$LAST_OK_OUTPUT" "remote/branch: public/master"
    local lb
    lb=$(git -C "$H/repos/production" branch --show-current)
    assert_eq "$lb" "deploy/public/master" "per-upstream branch"
}

test_sources_explicit_private() {
    default_fields
    expect_ok run_cli deploy todos --from private/master
    assert_eq "$(prod_sha)" "$(private_master_sha)" "prod HEAD == private/master"
}

test_sources_slash_branch() {
    default_fields
    git -C "$H/seed" checkout -q -b feat/x
    echo x > "$H/seed/PROBE"; git -C "$H/seed" add -A
    git -C "$H/seed" -c user.email=t@t -c user.name=t commit -qm "feat"
    git -C "$H/seed" push -q "$H/private.git" HEAD:refs/heads/feature/foo/bar
    git -C "$H/seed" checkout -q master
    expect_ok run_cli deploy todos --from private/feature/foo/bar
    local lb
    lb=$(git -C "$H/repos/production" branch --show-current)
    assert_eq "$lb" "deploy/private/feature/foo/bar" "slash branch name preserved"
    assert_file "$H/repos/production/PROBE"
}

test_sources_switch_keeps_independent_branches() {
    default_fields
    git -C "$H/seed" checkout -q -b privwork
    echo priv > "$H/seed/PRIV"; git -C "$H/seed" add -A
    git -C "$H/seed" -c user.email=t@t -c user.name=t commit -qm "priv"
    git -C "$H/seed" push -q "$H/private.git" HEAD:refs/heads/master
    git -C "$H/seed" checkout -q master
    expect_ok run_cli deploy todos --from public/master
    local pub_sha; pub_sha=$(prod_sha)
    expect_ok run_cli deploy todos --from private/master
    assert_eq "$(prod_sha)" "$(private_master_sha)" "private selected"
    expect_ok run_cli deploy todos --from public/master
    assert_eq "$(prod_sha)" "$pub_sha" "back to public at the same SHA"
    local b1 b2
    b1=$(git -C "$H/repos/production" rev-parse refs/heads/deploy/public/master)
    b2=$(git -C "$H/repos/production" rev-parse refs/heads/deploy/private/master)
    assert_eq "$b1" "$pub_sha" "public branch independent"
    assert_eq "$b2" "$(private_master_sha)" "private branch independent"
}

test_sources_tags_stay_local() {
    default_fields
    expect_ok run_cli deploy todos
    local tag
    tag=$(git -C "$H/repos/production" tag -l 'todos-*')
    [[ -n "$tag" ]] || fail "expected a local deploy tag in the production clone"
    assert_eq "$(git -C "$H/public.git" tag -l 'todos-*')" "" "tag not pushed to public"
    assert_eq "$(git -C "$H/private.git" tag -l 'todos-*')" "" "tag not pushed to private"
}

# ---------------------------------------------------------------------------
# Parsing (all die before side effects)
# ---------------------------------------------------------------------------

assert_parse_dies_clean() {
    local desc="$1"; shift
    local out st
    out=$(run_cli "$@" 2>&1); st=$?
    (( st != 0 )) || fail "[$desc] expected nonzero exit"
    assert_no_file "$H/repos/production.lock" "[$desc] no lock taken"
    assert_no_dir "$H/repos/production" "[$desc] no clone made"
    (( $(compile_calls) == 0 )) || fail "[$desc] ros was invoked"
}

test_parsing_deploy_flags() {
    assert_parse_dies_clean "missing operand" deploy
    assert_parse_dies_clean "duplicate --from" deploy todos --from public/master --from public/master
    assert_parse_dies_clean "unknown flag" deploy todos --what
    assert_parse_dies_clean "extra positional" deploy todos extra
    assert_parse_dies_clean "--from= spelling" deploy todos --from=public/master
    assert_parse_dies_clean "--from no value" deploy todos --from
    assert_parse_dies_clean "bad remote char" deploy todos --from 'public=/master'
    assert_parse_dies_clean "leading dash branch" deploy todos --from public/-x
    assert_parse_dies_clean "HEAD branch" deploy todos --from public/HEAD
    assert_parse_dies_clean "@ branch" deploy todos --from public/@
    assert_parse_dies_clean "dotdot branch" deploy todos --from 'public/a..b'
    assert_parse_dies_clean "@{ branch" deploy todos --from 'public/x@{y'
    assert_parse_dies_clean "refs spelling" deploy todos --from public/refs/heads/master
    assert_parse_dies_clean "tilde rev" deploy todos --from public/master~1
}

test_parsing_model_operand_grammar() {
    local bad
    for bad in /abs/path ../x "a b" "a'b" 'a"b' 'a\b' 'a$b' "$(printf 'a\nb')" -x Profile PROFILE profile profile-x _x 'x_y'; do
        assert_parse_dies_clean "operand [$bad]" deploy "$bad"
        assert_parse_dies_clean "delete operand [$bad]" delete "$bad"
    done
}

test_parsing_name_mismatch_before_mutation() {
    set_fields todos name=other "title=T" version=1.0 domain=d.demo.data-ui.com repl=NIL
    expect_die "must match" run_cli deploy todos
    assert_no_dir "$H/state/deploy/todos/releases" "no manifests rendered"
    assert_no_file "$H/state/deploy/todos/secrets.env"
    assert_eq "$(stub_count 'BUILD tag=' "$STUB/docker.log")" 0 "no image built"
    assert_eq "$(git -C "$H/repos/production" tag -l 'todos-*' 2>/dev/null)" "" "no tag"
}

# ---------------------------------------------------------------------------
# Invocation
# ---------------------------------------------------------------------------

test_invocation_from_root_and_tmp_and_dirty_dev() {
    default_fields
    CLI_CWD=/ expect_ok run_cli deploy todos
    rm -rf "$H/repos"
    CLI_CWD="$H/work" default_fields
    # dirty development clone: an uncommitted change must not matter
    echo dirt > "$H/devclone/DIRT"
    expect_ok run_cli deploy todos
    assert_eq "$(prod_sha)" "$(public_master_sha)" "prod still selects public/master"
    assert_file "$H/devclone/DIRT" "dev dirt untouched"
}

# ---------------------------------------------------------------------------
# Bootstrap
# ---------------------------------------------------------------------------

test_bootstrap_missing_checkout_clones() {
    default_fields
    expect_ok run_cli deploy todos
    assert_dir "$H/repos/production"
    assert_eq "$(git -C "$H/repos/production" remote get-url public)" "$H/public.git"
    assert_eq "$(git -C "$H/repos/production" remote get-url private)" "$H/private.git"
    assert_eq "$(git -C "$H/repos/production" remote | tr '\n' ' ' | tr -d ' ')" "privatepublic" "no origin ever"
}

test_bootstrap_nonrepo_nonempty_fails_untouched() {
    mkdir -p "$H/repos/production"
    echo precious > "$H/repos/production/keepme"
    default_fields
    expect_die "not a git repository" run_cli deploy todos
    assert_file "$H/repos/production/keepme" "untouched"
}

test_bootstrap_wrong_url_and_origin_only() {
    mkdir -p "$H/repos/production"
    git -C "$H/repos/production" init -q
    git -C "$H/repos/production" remote add public "$H/private.git"
    default_fields
    expect_die "unexpected URL" run_cli deploy todos
    rm -rf "$H/repos/production"
    mkdir -p "$H/repos/production"
    git -C "$H/repos/production" init -q
    git -C "$H/repos/production" remote add origin "$H/public.git"
    default_fields
    expect_die "legacy 'origin'" run_cli deploy todos
    assert_eq "$(git -C "$H/repos/production" remote get-url origin)" "$H/public.git" "origin never renamed"
}

test_bootstrap_only_mode() {
    default_fields
    expect_ok run_cli deploy-bootstrap
    assert_dir "$H/repos/production"
    assert_eq "$(compile_calls)" 0 "no compilation"
    assert_eq "$(cat "$STUB/kubectl.log" 2>/dev/null | wc -l)" 0 "no cluster access"
    assert_contains "$LAST_OK_OUTPUT" "Bootstrap-only mode complete"
}

# ---------------------------------------------------------------------------
# Selection
# ---------------------------------------------------------------------------

test_selection_noop_and_ff() {
    default_fields
    expect_ok run_cli deploy todos
    local s1; s1=$(prod_sha)
    expect_ok run_cli deploy todos
    assert_eq "$(prod_sha)" "$s1" "no-op re-deploy keeps HEAD"
    git -C "$H/seed" checkout -q -b more
    echo more >> "$H/seed/README.md"
    git -C "$H/seed" add -A
    git -C "$H/seed" -c user.email=t@t -c user.name=t commit -qm "more"
    git -C "$H/seed" push -q "$H/public.git" HEAD:refs/heads/master
    git -C "$H/seed" checkout -q master
    expect_ok run_cli deploy todos
    assert_eq "$(prod_sha)" "$(public_master_sha)" "fast-forward applied"
}

test_selection_dirty_aborts_without_destruction() {
    default_fields
    expect_ok run_cli deploy todos
    local s1; s1=$(prod_sha)
    echo tracked-dirt >> "$H/repos/production/README.md"
    git -C "$H/seed" checkout -q -b more2
    echo more2 >> "$H/seed/README.md"; git -C "$H/seed" add -A
    git -C "$H/seed" -c user.email=t@t -c user.name=t commit -qm "m"
    git -C "$H/seed" push -q "$H/public.git" HEAD:refs/heads/master
    git -C "$H/seed" checkout -q master
    expect_die "not clean" run_cli deploy todos
    assert_contains "$(cat "$H/repos/production/README.md")" "tracked-dirt" "no reset/stash"
    assert_eq "$(prod_sha)" "$s1" "HEAD untouched"
    assert_eq "$(stub_count 'BUILD tag=' "$STUB/docker.log")" 0 "no build"
    rm -f "$H/repos/production/README.md.bak" 2>/dev/null || true
    git -C "$H/repos/production" checkout -q -- README.md 2>/dev/null || true
    echo untracked > "$H/repos/production/UNTRACKED"
    git -C "$H/seed" checkout -q -b more3; echo x >> "$H/seed/README.md"
    git -C "$H/seed" add -A; git -C "$H/seed" -c user.email=t@t -c user.name=t commit -qm m
    git -C "$H/seed" push -q "$H/public.git" HEAD:refs/heads/master
    git -C "$H/seed" checkout -q master
    expect_die "not clean" run_cli deploy todos
    assert_file "$H/repos/production/UNTRACKED" "untracked file survives"
}

test_selection_ahead_diverged_rewound_nonff() {
    default_fields
    expect_ok run_cli deploy todos
    # local-ahead: commit on the deploy branch locally
    git -C "$H/repos/production" -c user.email=t@t -c user.name=t commit -q --allow-empty -m ahead
    expect_die "recheck failed" run_cli deploy todos
    # reset to upstream, then move the upstream forward (d1) and let
    # the checkout fast-forward to it — the normal update path, and the
    # recovery from the local-ahead abort above. (The fixture must
    # actually FETCH the divergence: rewinding the upstream before any
    # fetch leaves branch == upstream == wanted, and the deploy
    # legitimately succeeds — the abort below would never trigger.)
    git -C "$H/repos/production" reset -q --hard refs/remotes/public/master
    git -C "$H/seed" checkout -q -b d1
    echo d1 >> "$H/seed/README.md"; git -C "$H/seed" add -A
    git -C "$H/seed" -c user.email=t@t -c user.name=t commit -qm d1
    git -C "$H/seed" push -q "$H/public.git" +HEAD:refs/heads/master
    git -C "$H/seed" checkout -q master
    expect_ok run_cli deploy todos
    # upstream rewound (force-pushed older history): the checkout is at
    # seed+d1, the upstream is back at seed — abort, never force
    git -C "$H/public.git" update-ref refs/heads/master "$(git -C "$H/public.git" rev-list --max-parents=0 HEAD)"
    local builds
    builds=$(stub_count 'BUILD tag=' "$STUB/docker.log")
    expect_die "recheck failed" run_cli deploy todos
    assert_eq "$(stub_count 'BUILD tag=' "$STUB/docker.log")" "$builds" "the aborted builds added no image builds"
}

test_selection_dirty_aborts_under_dryrun_and_modelfile() {
    default_fields
    expect_ok run_cli deploy todos
    echo dirt >> "$H/repos/production/README.md"
    git -C "$H/repos/production" checkout -q -- README.md 2>/dev/null || true
    # dirty tracked again, this time DRY_RUN:
    echo dirt2 >> "$H/repos/production/README.md"
    expect_die "not clean" env DRY_RUN=1 run_cli deploy todos
    local vip; vip=$(make_vip_model_file vipone)
    set_fields vipone name=vipone "title=V" version=1 domain=vipone.demo.data-ui.com repl=NIL
    expect_die "not clean" env MODEL_FILE="$vip" run_cli deploy vipone
}

test_selection_ignored_files_pass() {
    default_fields
    expect_ok run_cli deploy todos
    mkdir -p "$H/repos/production/web/dist" "$H/repos/production/web/node_modules/p" \
             "$H/repos/production/models/local/deploy-incoming"
    echo x > "$H/repos/production/web/dist/app.js"
    echo x > "$H/repos/production/web/node_modules/p/index.js"
    echo x > "$H/repos/production/models/local/old.lisp"
    expect_ok run_cli deploy todos
}

test_selection_git_env_contamination() {
    default_fields
    expect_ok env GIT_DIR=/nonexistent GIT_WORK_TREE=/nonexistent \
        GIT_INDEX_FILE=/nonexistent run_cli deploy todos
    assert_eq "$(prod_sha)" "$(public_master_sha)"
}

test_selection_missing_remote_branch() {
    default_fields
    expect_die "git fetch of nosuch/master failed" run_cli deploy todos --from nosuch/master
}

# ---------------------------------------------------------------------------
# Envelope
# ---------------------------------------------------------------------------

test_envelope_body_runs_once_and_status_propagates() {
    default_fields
    expect_ok run_cli deploy todos
    assert_eq "$(compile_calls)" 1 "selected body ran exactly once"
    assert_contains "$LAST_OK_OUTPUT" "Deployed Todos Demo"
    # nonzero exit from the inner propagates: make compile fail
    echo ok > "$STUB/ros-compile-fails"
    git -C "$H/seed" checkout -q -b f1; echo f >> "$H/seed/README.md"
    git -C "$H/seed" add -A; git -C "$H/seed" -c user.email=t@t -c user.name=t commit -qm f
    git -C "$H/seed" push -q "$H/public.git" HEAD:refs/heads/master
    git -C "$H/seed" checkout -q master
    local out st
    out=$(run_cli deploy todos 2>&1); st=$?
    assert_eq "$st" 1 "failure exit propagates"
    assert_contains "$out" "Model failed to compile"
}

test_envelope_wrong_root_host_sha_lock() {
    default_fields
    expect_ok run_cli deploy todos
    local sha; sha=$(prod_sha)
    # wrong root: a STAGING envelope presented to the production
    # script (deploy actions require ROLE=production, so the staging
    # role travels with the staging action, which carries BOTH lock
    # slots per the envelope's action shape)
    expect_die "root mismatch" run_prod_cli __DATA_UI_REEXEC_V1__ \
        staging private master "$sha" 9 8 none - - staging-update-child
    # wrong SHA — well-formed 40-hex but not the checkout's HEAD: the
    # checkout "moved" under the envelope between selection and exec
    local wrong="${sha:0:39}"
    [[ "${sha:39:1}" == "0" ]] && wrong+="1" || wrong+="0"
    expect_die "Checkout moved under the envelope" \
        forge_envelope_deploy production 9 "$wrong" none - - todos
    # no inherited lock at all: fd 9 is not open
    expect_die "Lock descriptor 9 is not open" \
        forge_envelope_deploy production 9 "$sha" none - - todos
    # the outer arm consumes MODEL_FILE; the inner envelope never
    # sees it (the old form pointed MODEL_FILE at a missing file and
    # expected the outer arm to ignore it — but MODEL_FILE is the VIP
    # handoff channel and the outer arm must honor it)
    local vip2; vip2=$(make_vip_model_file vipamb)
    set_fields vipamb name=vipamb "title=V" version=1 domain=vipamb.demo.data-ui.com repl=NIL
    : > "$STUB/ros.log"; rm -f "$STUB"/ros-env-*
    expect_ok env MODEL_FILE="$vip2" run_cli deploy vipamb
    # the identity read (outer arm) legitimately still sees MODEL_FILE;
    # the INNER arm's compile must not (deploy_outer unsets it before
    # the envelope exec). Env file N corresponds to ros.log line N.
    local cn
    cn=$(grep -n 'init-database' "$STUB/ros.log" | head -1 | cut -d: -f1)
    [[ -n "$cn" ]] || fail "no compile invocation found for the VIP deploy"
    assert_not_contains "$(cat "$STUB/ros-env-$((cn-1))" 2>/dev/null)" "MODEL_FILE=" \
        "MODEL_FILE not passed through to the inner arm's compile"
    # marker-shaped argument in the public grammar is rejected
    expect_die "protocol mismatch" run_cli __DATA_UI_REEXEC_V2__ x
    local out2
    out2=$(run_cli __DATA_UI_REEXEC_V1__ production public master "$sha" 9 - none - - deploy todos 2>&1); st=$?
    (( st != 0 )) || fail "forged envelope from public dispatch must die"
    assert_contains "$out2" "root mismatch" "public dispatch dies on the root guard before any lock probe"
}

test_envelope_cwd_of_selected_checkout_rejected() {
    default_fields
    expect_ok run_cli deploy todos
    local sha; sha=$(prod_sha)
    CLI_CWD="$H/repos/production" \
        expect_die "not open" run_prod_cli __DATA_UI_REEXEC_V1__ \
        production public master "$sha" 9 - none - - deploy todos
}

# ---------------------------------------------------------------------------
# Lock probe
# ---------------------------------------------------------------------------

test_lockprobe_free_lock_and_wrong_file() {
    default_fields
    expect_ok run_cli deploy todos
    make_staging_clone
    local sha; sha=$(prod_sha)
    local lock="$H/repos/production.lock"
    # a FRESH descriptor on a FREE lock: the ordering regression
    local out
    out=$(bash -c "
        source '$H/repos/production/scripts/lib/checkout.sh' >/dev/null 2>&1
        export CHECKOUT_LOCK_ROOT='$H/repos'
        exec {f}<>\"\$CHECKOUT_LOCK_ROOT/production.lock\"
        forge() { :; }
        checkout_probe_lock_fd \$f \"\$CHECKOUT_LOCK_ROOT/production.lock\"
    " 2>&1) && fail "fresh-descriptor probe on a free lock must die" || true
    assert_contains "$out" "held by nobody"
    # fd 0 / an unrelated file while the REAL lock is held
    bash -c "
        exec {fk}<>$lock
        flock -x \$fk || exit 9
        exec {ft}<>$H/work/unrelated.txt
        export CHECKOUT_LOCK_ROOT='$H/repos'
        source '$H/repos/production/scripts/lib/checkout.sh' >/dev/null 2>&1
        checkout_probe_lock_fd \$ft \"\$CHECKOUT_LOCK_ROOT/production.lock\"" \
        > "$H/work/probe-out" 2>&1 && fail "wrong-file probe must die" || true
    assert_contains "$(cat "$H/work/probe-out")" "not open on"
    # staging envelope with PROD_LOCK_FD == LOCK_FD is malformed at parse
    expect_die "PROD_LOCK_FD equals LOCK_FD" run_staging_cli \
        __DATA_UI_REEXEC_V1__ staging private master "$sha" 9 9 none - - staging-update-child
}

test_lockprobe_held_by_another_process() {
    default_fields
    expect_ok run_cli deploy todos
    local sha; sha=$(prod_sha)
    bash -c "exec {f}<>$H/repos/production.lock; flock -x \$f; sleep 8" &
    local holder=$!
    sleep 0.3
    expect_die "held by another process" forge_envelope_deploy_holder "$sha"
    kill "$holder" 2>/dev/null || true; wait "$holder" 2>/dev/null || true
}

forge_envelope_deploy_holder() {
    # Open a NEW descriptor on the production lock (not inherited from a
    # holder) and present it in the envelope: must be rejected.
    local sha="$1"
    bash -c "
        exec {f}<>$H/repos/production.lock
        exec \"\$0\" \"\$@\"
    " bash -c "
        cd $H/repos/production
        export PATH='$H/bin:$ORIG_PATH'
        export DEPLOY_CHECKOUT='$H/repos/production'
        export CHECKOUT_LOCK_ROOT='$H/repos'
        export DEPLOY_HOST='$REAL_HOST'
        exec '$H/repos/production/scripts/data-ui' __DATA_UI_REEXEC_V1__ \
            production public master '$sha' 10 - none - - deploy todos
    "
}

# ---------------------------------------------------------------------------
# Contention
# ---------------------------------------------------------------------------

test_contention_serializes_and_lock_survives_exec() {
    default_fields
    # First deploy holds the inner lock while "compiling" slowly.
    echo ok > "$STUB/ros-slow-compile"
    ( sleep 4; rm -f "$STUB/ros-slow-compile" ) &
    local slower=$!
    run_cli deploy todos >/dev/null 2>&1 &
    local first=$!
    sleep 1
    default_fields
    local out
    out=$(run_cli deploy todos 2>&1) && st=0 || st=$?
    wait "$first" 2>/dev/null || true
    kill "$slower" 2>/dev/null || true
    assert_contains "$out" "Acquired the production lock" "second deploy waited and proceeded"
    assert_eq "$(compile_calls)" 2 "both deploys completed"
}

test_contention_independent_roles_and_root() {
    default_fields
    bash -c "exec {f}<>$H/repos/staging.lock; flock -x \$f; sleep 5" &
    local holder=$!
    sleep 0.3
    expect_ok run_cli deploy todos
    kill "$holder" 2>/dev/null || true; wait "$holder" 2>/dev/null || true
    # CHECKOUT_LOCK_ROOT isolates: another root's lock never blocks
    mkdir -p "$H/repos2"
    bash -c "exec {f}<>$H/repos2/production.lock; flock -x \$f; sleep 5" &
    holder=$!
    sleep 0.3
    expect_ok run_cli deploy todos
    kill "$holder" 2>/dev/null || true; wait "$holder" 2>/dev/null || true
}

test_contention_holder_death_with_surviving_child() {
    default_fields
    bash -c '
        exec {f}<>"'"$H"'/repos/production.lock"
        flock -x $f || exit 9
        # child inherits the descriptor and outlives the holder
        sleep 6 &
        echo $! > "'"${H:?}"'/work/lock-child.pid"
        exit 0
    ' &
    local holder=$!
    wait "$holder" 2>/dev/null || true
    # The lock is still held through the child's inherited descriptor.
    local out
    out=$(timeout 3 bash -c "
        source '$H/repos/production/scripts/lib/checkout.sh' >/dev/null 2>&1
        export CHECKOUT_LOCK_ROOT='$H/repos'
        with_checkout_lock production >/dev/null 2>&1" && echo ACQUIRED || echo BLOCKED)
    assert_eq "$out" BLOCKED "surviving child keeps the lock"
    kill "$(cat "$H/work/lock-child.pid")" 2>/dev/null || true
}

# ---------------------------------------------------------------------------
# Remote forwarder
# ---------------------------------------------------------------------------

arm_remote() { CLI_DEPLOY_HOST="otherhost"; }

test_remote_production_launcher_arm() {
    default_fields
    # Bootstrap production locally first (as on the real one host).
    CLI_DEPLOY_HOST="$REAL_HOST" expect_ok run_cli deploy todos
    : > "$STUB/ros.log"; : > "$STUB/ros-remote.log"
    arm_remote
    expect_ok run_cli deploy todos
    assert_contains "$(cat "$STUB/ssh.log")" "bash\\ -c" "single-reparse command"
    assert_contains "$(head -1 "$STUB/ssh.log")" " -t\\ " "ssh -t"
    assert_eq "$(compile_calls)" 0 "caller only forwards"
    assert_eq "$(remote_compile_calls)" 1 "remote launcher ran the production script"
}

test_remote_bootstrap_launcher_arm() {
    default_fields
    arm_remote
    # No production clone yet: the bootstrap checkout's script answers.
    expect_ok run_cli deploy todos
    assert_dir "$H/repos/production" "bootstrap arm built production via the devclone launcher"
    assert_eq "$(remote_compile_calls)" 1
}

test_remote_neither_launcher_fails() {
    default_fields
    arm_remote
    # Hide BOTH remote launchers: production is absent, and the
    # bootstrap checkout points somewhere that does not exist. (The
    # old form chmod'd -x the devclone script — which also disabled
    # the CALLER, since caller and simulated remote share the
    # filesystem.) Nothing was mutated locally.
    CLI_BOOTSTRAP_CHECKOUT="$H/gone-bootstrap" \
        expect_die "no deploy launcher" run_cli deploy todos
    assert_no_file "$H/repos/production.lock" "no lock taken by the caller"
}

test_remote_metacharacter_safety_and_allowlist() {
    default_fields
    CLI_DEPLOY_HOST="$REAL_HOST" expect_ok run_cli deploy todos
    : > "$STUB/ros.log"; rm -f "$STUB"/ros-env-*
    arm_remote
    # An env value with spaces/quotes crosses the reparse intact, and a
    # secret is NOT forwarded (never on the command line, never in env).
    # (The weird DATA_UI_STATE rides the CLI_DATA_UI_STATE knob — the
    # harness env itself would otherwise overwrite a plain DATA_UI_STATE
    # prefix before the script ever sees it.)
    local weird="$H/work/sta te 'x'\"y\""
    mkdir -p "$weird"
    out=$(run_cmdline env CLI_DATA_UI_STATE="$weird" DB_PASSWORD="secret-value-xyz" \
          run_cli deploy todos 2>&1) || fail "remote deploy failed: $out"
    local envfile
    envfile=$(ls "$STUB"/ros-env-* | head -1)
    assert_contains "$(cat "$envfile")" "DATA_UI_STATE=$weird" "env value survived the reparse"
    assert_not_contains "$(cat "$envfile")" "secret-value-xyz" "secrets never forwarded"
    assert_not_contains "$(cat "$STUB/ssh.log")" "secret-value-xyz" "no secret on the command line"
}

test_remote_no_local_selection_under_dryrun() {
    default_fields
    arm_remote
    rm -f "$STUB/ros.log"
    expect_ok env DRY_RUN=1 run_cli deploy todos
    # The ssh stub runs the "remote" side in the SAME sandbox, and the
    # deploy host legitimately bootstraps production even under a dry
    # run (selection precedes the manifests stop) — so the checkout's
    # existence cannot attribute. No-local-selection is proven by
    # attribution: exactly one ssh forward (the caller's only act),
    # zero local compiles, one remote compile — a caller-side
    # bootstrap+selection would necessarily compile locally.
    assert_eq "$(wc -l < "$STUB/ssh.log")" 1 "exactly one forward, no local work first"
    assert_eq "$(compile_calls)" 0 "caller never compiles"
    assert_eq "$(remote_compile_calls)" 1 "the ssh-executed remote side did the real work"
}

test_remote_delete_forwards_confirmation_over_ssh_t() {
    default_fields
    make_ns_fixture todos
    CLI_DEPLOY_HOST="$REAL_HOST" expect_ok run_cli deploy todos
    arm_remote
    expect_ok env FORCE=1 run_cli delete todos
    assert_contains "$(head -1 "$STUB/ssh.log")" " -t\\ " "confirmation tty forwarded"
}

# ---------------------------------------------------------------------------
# Handoff (MODEL_FILE)
# ---------------------------------------------------------------------------

test_handoff_relative_and_absolute_resolution() {
    default_fields
    set_fields vipone name=vipone "title=V" version=1 domain=vipone.demo.data-ui.com repl=NIL
    # relative path resolves against the ORIGINAL cwd (production is
    # bootstrapped by this very deploy)
    rm -rf "$H/repos"
    make_vip_model_file vipone >/dev/null
    mv "$H/work/vip-vipone.lisp" "$H/work/vip-one.lisp"
    CLI_CWD="$H/work" expect_ok env MODEL_FILE=vip-one.lisp run_cli deploy vipone
    assert_file "$(stable_copy vipone)" "promoted stable copy"
    # absolute path
    rm -rf "$H/repos"
    local vip; vip=$(make_vip_model_file viptwo)
    set_fields viptwo name=viptwo "title=V" version=1 domain=viptwo.demo.data-ui.com repl=NIL
    CLI_CWD=/ expect_ok env MODEL_FILE="$vip" run_cli deploy viptwo
    assert_file "$(stable_copy viptwo)"
}

test_handoff_invalid_inputs_die_before_mutation() {
    default_fields
    local vip; vip=$(make_vip_model_file vipx)
    set_fields vipx name=vipx "title=V" version=1 domain=vipx.demo.data-ui.com repl=NIL
    expect_die "MODEL_FILE 'missing.lisp' not found" env MODEL_FILE=missing.lisp run_cli deploy vipx
    : > "$H/work/empty.lisp"
    expect_die "MODEL_FILE is empty" env MODEL_FILE="$H/work/empty.lisp" run_cli deploy vipx
    mkdir -p "$H/work/dir.lisp"
    expect_die "not a regular file" env MODEL_FILE="$H/work/dir.lisp" run_cli deploy vipx
    ln -sfn "$vip" "$H/work/link.lisp"
    expect_die "must not be a symlink" env MODEL_FILE="$H/work/link.lisp" run_cli deploy vipx
    head -c 1048577 /dev/zero | tr '\0' 'x' > "$H/work/big.lisp"
    expect_die "larger than 1 MiB" env MODEL_FILE="$H/work/big.lisp" run_cli deploy vipx
    assert_no_dir "$H/repos/production" "no clone/git/network before validation"
}

test_handoff_stable_copy_changes_only_after_both_gates() {
    default_fields
    local vip; vip=$(make_vip_model_file vipg)
    set_fields vipg name=vipg "title=V" version=1 domain=vipg.demo.data-ui.com repl=NIL
    CLI_CWD="$H/work" run_cmdline env MODEL_FILE=vip-vipg.lisp run_cli deploy vipg >/dev/null 2>&1
    assert_file "$(stable_copy vipg)" "first deploy promoted"
    local before
    before=$(sha256sum "$(stable_copy vipg)" | cut -d' ' -f1)
    # a redeploy with a failing loopback NodePort gate: every loopback
    # probe answers 503 (the public domain still answers — irrelevant,
    # the loopback gate fires first); no route is ever installed for
    # the hop, and the stable copy must not move
    printf '127.0.0.1 503\nvipg.demo.data-ui.com/health 200\n' > "$STUB/curl-responses"
    local out st
    out=$(run_cmdline env CLI_HEALTH_TIMEOUT=4 MODEL_FILE="$vip" run_cli deploy vipg 2>&1); st=$?
    rm -f "$STUB/curl-responses"
    assert_eq "$(sha256sum "$(stable_copy vipg)" | cut -d' ' -f1)" "$before" \
        "stable copy byte-identical after a failed gate"
    [[ "$out" == *"health gate"* || "$out" == *"did not"* || "$st" -ne 0 ]] || fail "expected gate failure"
}

test_handoff_failure_at_stage_leaves_stable_identical() {
    default_fields
    local vip; vip=$(make_vip_model_file viph)
    set_fields viph name=viph "title=V" version=1 domain=viph.demo.data-ui.com repl=NIL
    CLI_CWD="$H/work" run_cmdline env MODEL_FILE=vip-viph.lisp run_cli deploy viph >/dev/null 2>&1
    local before; before=$(sha256sum "$(stable_copy viph)" | cut -d' ' -f1)
    # compile failure
    echo ok > "$STUB/ros-compile-fails"
    run_cmdline env MODEL_FILE="$vip" run_cli deploy viph >/dev/null 2>&1 || true
    rm -f "$STUB/ros-compile-fails"
    # apply failure
    echo ok > "$STUB/kubectl-apply-fails"
    run_cmdline env MODEL_FILE="$vip" run_cli deploy viph >/dev/null 2>&1 || true
    rm -f "$STUB/kubectl-apply-fails"
    # build failure
    echo ok > "$STUB/docker-build-fails"
    run_cmdline env MODEL_FILE="$vip" run_cli deploy viph >/dev/null 2>&1 || true
    rm -f "$STUB/docker-build-fails"
    assert_eq "$(sha256sum "$(stable_copy viph)" | cut -d' ' -f1)" "$before" \
        "stable copy survived every failure stage"
}

test_handoff_tags_come_from_envelope_sha() {
    default_fields
    expect_ok run_cli deploy todos
    local sha; sha=$(prod_sha)
    local tag
    tag=$(git -C "$H/repos/production" tag -l 'todos-1.0-*')
    assert_eq "$(git -C "$H/repos/production" rev-parse "${tag}^{commit}")" "$sha" \
        "tag points at the envelope SHA"
}

test_handoff_dry_run_leaves_incoming_identical() {
    default_fields
    local vip; vip=$(make_vip_model_file vipd)
    set_fields vipd name=vipd "title=V" version=1 domain=vipd.demo.data-ui.com repl=NIL
    local out
    out=$(run_cmdline env DRY_RUN=1 MODEL_FILE="$vip" run_cli deploy vipd 2>&1) || fail "dry run failed: $out"
    assert_contains "$out" "DRY_RUN"
    assert_contains "$out" "would promote"
    assert_eq "$(ls -A "$(incoming_dir)" 2>/dev/null | wc -l)" 0 "deploy-incoming byte-identical (empty)"
    assert_no_file "$(stable_copy vipd)" "nothing promoted"
    # a following real deploy is unaffected
    expect_ok env MODEL_FILE="$vip" run_cli deploy vipd
    assert_file "$(stable_copy vipd)"
}

# ---------------------------------------------------------------------------
# Build context
# ---------------------------------------------------------------------------

test_buildcontext_canonical_is_curated() {
    default_fields
    # ignored runtime debris in the production clone must not enter
    mkdir -p "$H/repos/production" # (deploy will clone anyway)
    expect_ok run_cli deploy todos
    local ctxfile
    ctxfile=$(ls "$STUB"/build-context-* | tail -1)
    local listing; listing=$(cat "$ctxfile")
    assert_contains "$listing" "BUILD tag="
    assert_not_contains "$listing" "./.git/" "no .git in context"
    assert_not_contains "$listing" "models/local" "no local models in a canonical context"
    assert_not_contains "$listing" "web/dist" "no frontend output in context"
    assert_not_contains "$listing" ".fasl" "no FASLs in context"
}

test_buildcontext_tracked_models_local_refuses() {
    default_fields
    # Force-track a models/local file upstream.
    git -C "$H/seed" add -f models/local/evil.lisp 2>/dev/null || {
        mkdir -p "$H/seed/models/local"; echo x > "$H/seed/models/local/evil.lisp"
        git -C "$H/seed" add -f models/local/evil.lisp
    }
    git -C "$H/seed" -c user.email=t@t -c user.name=t commit -qm "evil tracked"
    git -C "$H/seed" push -q "$H/public.git" HEAD:refs/heads/master
    expect_die "tracks files under models/local" run_cli deploy todos
}

test_buildcontext_vip_context_contains_exactly_its_handoff() {
    default_fields
    local vip; vip=$(make_vip_model_file vipc)
    local sha256
    sha256=$(sha256sum "$vip" | cut -d' ' -f1)
    set_fields vipc name=vipc "title=V" version=1 domain=vipc.demo.data-ui.com repl=NIL
    expect_ok env MODEL_FILE="$vip" run_cli deploy vipc
    local ctxfile listing
    ctxfile=$(ls "$STUB"/build-context-* | tail -1)
    listing=$(cat "$ctxfile")
    assert_contains "$listing" "./models/local/vipc.lisp" "handoff in context"
    assert_not_contains "$listing" "./models/vipc.lisp" "no canonical file"
    assert_eq "$(grep -c '^\./models/local/' <<<"$listing")" 1 "exactly one models/local/ path"
    # the compile consumed the candidate itself (runtime identity)
    local envfile
    envfile=$(grep -l 'DATA_UI_MODEL_PATH=models/local/deploy-incoming/' "$STUB"/ros-env-* | tail -1)
    [[ -n "$envfile" ]] || fail "compile did not read the handoff candidate"
    # the context copy is byte-identical to the handoff — hashed by the
    # stub AT BUILD TIME (the deploy's trap removes the context before
    # this test can see it)
    assert_contains "$listing" "$sha256  models/local/vipc.lisp" \
        "context handoff hash"
}

test_buildcontext_vip_collision_refused_before_compile() {
    default_fields
    # canonical models/vipcq.lisp exists upstream
    cp "$REPO_ROOT/models/todos.lisp" "$H/seed/models/vipcq.lisp"
    git -C "$H/seed" add -A
    git -C "$H/seed" -c user.email=t@t -c user.name=t commit -qm "canonical vipcq"
    git -C "$H/seed" push -q "$H/public.git" HEAD:refs/heads/master
    local vip; vip=$(make_vip_model_file vipcq)
    set_fields vipcq name=vipcq "title=V" version=1 domain=vipcq.demo.data-ui.com repl=NIL
    : > "$STUB/ros.log"
    expect_die "exists in public/master" env MODEL_FILE="$vip" run_cli deploy vipcq
    assert_eq "$(compile_calls)" 0 "no compilation before the collision refusal"
}

test_buildcontext_adoption_sequence() {
    default_fields
    local vip; vip=$(make_vip_model_file vipa)
    set_fields vipa name=vipa "title=V" version=1 domain=vipa.demo.data-ui.com repl=NIL
    expect_ok env MODEL_FILE="$vip" run_cli deploy vipa
    assert_file "$(stable_copy vipa)" "1: VIP deployed, stable copy present"
    # upstream gains the canonical file
    cp "$REPO_ROOT/models/todos.lisp" "$H/seed/models/vipa.lisp"
    git -C "$H/seed" add -A
    git -C "$H/seed" -c user.email=t@t -c user.name=t commit -qm "canonical vipa"
    git -C "$H/seed" push -q "$H/public.git" HEAD:refs/heads/master
    expect_ok run_cli deploy vipa
    assert_no_file "$(stable_copy vipa)" "3: canonical deploy removed the stale stable copy"
    make_ns_fixture vipa
    expect_ok env FORCE=1 run_cli delete vipa
    # 5: a VIP re-deploy of that name is refused, naming the canonical file
    expect_die "models/vipa.lisp exists in public/master" env MODEL_FILE="$vip" run_cli deploy vipa
}

test_buildcontext_reexec_preserves_worker_env() {
    default_fields
    local vip; vip=$(make_vip_model_file vipe)
    set_fields vipe name=vipe "title=V" version=1 domain=vipe.demo.data-ui.com repl=NIL
    expect_ok env MODEL_FILE="$vip" DOCKER_CONFIG=/worker/docker/cfg run_cli deploy vipe
    local envfile
    envfile=$(grep -l 'DATA_UI_MODEL_PATH=models/local/deploy-incoming/' "$STUB"/ros-env-* | tail -1)
    assert_contains "$(cat "$envfile")" "DOCKER_CONFIG=/worker/docker/cfg" \
        "worker environment survived the re-exec"
}

test_datachannel_no_interpolated_evals() {
    local script="$H/devclone/scripts/data-ui"
    assert_not_contains "$(grep -n 'top-level-model-field' "$script")" '"\${' "no spliced field name"
    assert_not_contains "$(grep -n 'read-model-text (u:slurp' "$script")" '${model_file}' "no spliced model path"
    assert_contains "$(grep -n 'read-model-text' "$script" | grep -v '^\s*#')" 'read-model-text' \
        "compile path still reads through read-model-text"
    # nasty MODEL_FILE path: nothing injected anywhere
    local nasty="$H/work/weird'name (paren) \\ back.lisp"
    printf "'(:name vipn :types ())\n" > "$nasty"
    set_fields vipn name=vipn "title=V" version=1 domain=vipn.demo.data-ui.com repl=NIL
    expect_ok env MODEL_FILE="$nasty" run_cli deploy vipn
    assert_not_contains "$(cat "$STUB/ros.log")" "weird'name" "nasty name never reached an eval argv"
}

# ---------------------------------------------------------------------------
# Recovery records and leftovers
# ---------------------------------------------------------------------------

test_recovery_post_rollout_failure_writes_record() {
    default_fields
    expect_ok run_cli deploy todos
    # a VIP handoff deploy whose public gate fails (post-manifests):
    # the recovery record is the CANDIDATE (a canonical deploy has no
    # candidate to preserve — its model lives in git at the SHA)
    local vip; vip=$(make_vip_model_file vipr2)
    set_fields vipr2 name=vipr2 "title=V" version=1 domain=vipr2.demo.data-ui.com repl=NIL
    printf '%s\n' "127.0.0.1 200" "vipr2.demo.data-ui.com/health 503" > "$STUB/curl-responses"
    local out st
    out=$(run_cmdline env CLI_HEALTH_TIMEOUT=4 MODEL_FILE="$vip" run_cli deploy vipr2 2>&1); st=$?
    rm -f "$STUB/curl-responses"
    (( st != 0 )) || fail "expected the public gate to fail the deploy"
    assert_contains "$out" "did not resolve or route"
    local rec
    rec=$(ls "$H"/state/deploy/vipr2/recovery/*.lisp 2>/dev/null | head -1)
    [[ -n "$rec" ]] || fail "no recovery record written"
    assert_eq "$(stat -c %a "$rec")" 600 "recovery record mode 600"
    assert_contains "$out" "MODEL_FILE='${rec}'"
    assert_contains "$out" "scripts/data-ui delete 'vipr2'"
}

test_hop_probe_polls_past_transient_refusal() {
    default_fields
    expect_ok run_cli deploy todos
    # A service can be briefly unreachable in the moments after its
    # rollout completes; the hop probe must poll past it (5s cadence,
    # DEPLOY_HEALTH_TIMEOUT deadline) and the deploy must finish. The
    # live VIP deploy of 2026-11-06 died exactly here when the probe
    # was single-shot.
    local name=hopp1
    local vip; vip=$(make_vip_model_file "$name")
    set_fields "$name" name="$name" "title=H" version=1 \
        domain=hopp1.demo.data-ui.com repl=NIL
    # Deterministic port: ports.lock is the cache assign_node_port
    # reads first; 30377 sits far above anything suite deploys assign.
    echo "$name demo 30377" >> "$H/state/deploy/ports.lock"
    echo 1 > "$STUB/curl-refuse-31377"    # one refused attempt, then reachable
    local out st
    out=$(run_cmdline env MODEL_FILE="$vip" run_cli deploy "$name" 2>&1); st=$?
    assert_eq "$(cat "$STUB/curl-refuse-31377")" 0 \
        "the refusal was consumed (the probe retried)"
    rm -f "$STUB/curl-refuse-31377"
    (( st == 0 )) || fail "a transient hop refusal must not fail the deploy: $out"
    assert_contains "$out" "Reusing NodePort 30377"
    assert_contains "$out" "Loopback hop 127.0.0.1:31377 (nodePort 30377) answers."
    assert_contains "$out" "NodePort /health gate passed"
    assert_file "$(stable_copy "$name")" "VIP promotion completed"
}

test_hop_probe_unreachable_band_fails_closed() {
    default_fields
    expect_ok run_cli deploy todos
    # A genuinely unpublished -p band: every attempt refused; the probe
    # polls to its deadline, then dies fail-closed into the recovery
    # path (no HAProxy update -- the route is never added).
    local name=hopp2
    local vip; vip=$(make_vip_model_file "$name")
    set_fields "$name" name="$name" "title=H" version=1 \
        domain=hopp2.demo.data-ui.com repl=NIL
    echo "$name demo 30378" >> "$H/state/deploy/ports.lock"
    echo 99 > "$STUB/curl-refuse-31378"
    local out st
    out=$(run_cmdline env CLI_HEALTH_TIMEOUT=3 MODEL_FILE="$vip" run_cli deploy "$name" 2>&1); st=$?
    rm -f "$STUB/curl-refuse-31378"
    (( st != 0 )) || fail "an unreachable hop must fail the deploy closed"
    assert_contains "$out" "did not answer within 3s"
    assert_contains "$out" "refusing to keep a bridge-IP target"
    assert_not_contains "$out" "Updating HAProxy"
    local rec
    rec=$(ls "$H"/state/deploy/$name/recovery/*.lisp 2>/dev/null | head -1)
    [[ -n "$rec" ]] || fail "no recovery record written"
}

test_recovery_record_drives_delete_and_route_removal() {
    default_fields
    expect_ok run_cli deploy todos
    make_ns_fixture todos
    # the route exists (map line from the deploy)
    assert_contains "$(cat "$H/haproxy/data-ui.map")" "todos.demo.data-ui.com"
    # simulate a failed :domain change whose identity lives only in a
    # recovery record
    local rec="$H/state/deploy/todos/recovery/manual.lisp"
    mkdir -p "$(dirname "$rec")"
    cp "$(stable_copy todos)" "$rec" 2>/dev/null || cp "$REPO_ROOT/models/todos.lisp" "$rec"
    expect_ok env FORCE=1 MODEL_FILE="$rec" run_cli delete todos
    assert_not_contains "$(cat "$H/haproxy/data-ui.map" 2>/dev/null)" "todos.demo.data-ui.com" \
        "the new route was removed"
}

test_leftovers_move_to_orphaned_candidates() {
    default_fields
    # production must exist first (a leftover lives in a bootstrapped
    # clone from a previous deploy; a nonempty non-repo checkout is
    # correctly refused untouched)
    expect_ok run_cli deploy todos
    mkdir -p "$(incoming_dir)"
    echo "stale bytes" > "$(incoming_dir)/tok12345.lisp"
    expect_ok run_cli deploy todos
    local moved
    moved=$(ls "$H"/state/deploy/orphaned-candidates/*-tok12345.lisp 2>/dev/null | head -1)
    [[ -n "$moved" ]] || fail "leftover candidate not moved"
    assert_contains "$(cat "$moved")" "stale bytes" "bytes intact"
    assert_eq "$(ls -A "$(incoming_dir)" | grep -v "$(basename "$(ls "$H"/state/deploy/orphaned-candidates/*-tok12345.lisp)")" | grep -c 'tok12345' || true)" 0 \
        "deploy-incoming no longer holds the leftover"
}

test_remote_transfer_never_writes_production_before_clean_check() {
    default_fields
    CLI_DEPLOY_HOST="$REAL_HOST" expect_ok run_cli deploy todos
    # dirty the production clone, then a remote deploy with MODEL_FILE:
    # selection aborts BEFORE any candidate install.
    echo dirt >> "$H/repos/production/README.md"
    local vip; vip=$(make_vip_model_file vipr)
    set_fields vipr name=vipr "title=V" version=1 domain=vipr.demo.data-ui.com repl=NIL
    arm_remote
    expect_die "not clean" env MODEL_FILE="$vip" run_cli deploy vipr
    assert_eq "$(ls -A "$(incoming_dir)" 2>/dev/null | wc -l)" 0 \
        "nothing written to production before the clean check"
    # host temp dirs were cleaned
    local leftovers
    leftovers=$(ls -d "$H"/work/data-ui-remote-handoff.* 2>/dev/null | wc -l)
    assert_eq "$leftovers" 0 "remote temp cleaned"
}

# ---------------------------------------------------------------------------
# Delete
# ---------------------------------------------------------------------------

test_delete_no_fetch_no_clean_required() {
    default_fields
    git -C "$H/seed" checkout -q -b newer; echo n >> "$H/seed/README.md"
    git -C "$H/seed" add -A; git -C "$H/seed" -c user.email=t@t -c user.name=t commit -qm n
    git -C "$H/seed" push -q "$H/public.git" HEAD:refs/heads/master
    git -C "$H/seed" checkout -q master
    expect_ok run_cli deploy todos
    local sha; sha=$(prod_sha)
    make_ns_fixture todos
    echo dirt >> "$H/repos/production/README.md"   # dirty must not block delete
    expect_ok env FORCE=1 run_cli delete todos
    assert_eq "$(prod_sha)" "$sha" "delete never advances source"
}

test_delete_cds_before_identity_from_any_cwd() {
    default_fields
    expect_ok run_cli deploy todos
    make_ns_fixture todos
    CLI_CWD=/ expect_ok env FORCE=1 run_cli delete todos
}

test_delete_explicit_model_file_via_its_own_envelope() {
    default_fields
    expect_ok run_cli deploy todos
    make_ns_fixture todos
    # identity only from an explicit archived file (the identity reader
    # asks the ros stub, which keys answers off the FILE's basename)
    local vip="$H/work/only-copy.lisp"
    sed 's/:name todos/:name todos/' "$REPO_ROOT/models/todos.lisp" > "$vip"
    set_fields only-copy name=todos "title=T" version=1 domain=todos.demo.data-ui.com repl=NIL
    expect_ok env FORCE=1 MODEL_FILE="$vip" run_cli delete todos
    # The identity read crosses to ros as environment (constant eval
    # text), so prove it happened via the captured env: a field read
    # of :name under MODEL_NAME=todos.
    local ef hit=""
    for ef in "$STUB"/ros-env-*; do
        [[ -f "$ef" ]] || continue
        if grep -q '^DATA_UI_FIELD_NAME=name$' "$ef" 2>/dev/null \
           && grep -q '^MODEL_NAME=todos$' "$ef" 2>/dev/null; then
            hit=1
        fi
    done
    [[ -n "$hit" ]] || fail "identity was read"
}

test_delete_validates_identity_before_snapshot_or_confirmation() {
    default_fields
    expect_ok run_cli deploy todos
    set_fields todos name=other "title=T" version=1 domain=d.demo.data-ui.com repl=NIL
    make_ns_fixture todos
    : > "$STUB/psql.log"
    expect_die "must match" env FORCE=1 run_cli delete todos
    assert_eq "$(stub_count 'pg_dump' "$STUB/psql.log")" 0 \
        "no farewell snapshot before identity validation"
}

test_delete_legacy_identity_migration_then_delete() {
    default_fields
    # a legacy VIP identity living only in the development checkout
    local legacy="$H/devclone/models/local/legacyapp.lisp"
    mkdir -p "$(dirname "$legacy")"
    cp "$REPO_ROOT/models/todos.lisp" "$legacy"
    sed -i 's/:name todos/:name legacyapp/' "$legacy"
    set_fields legacyapp name=legacyapp "title=L" version=1 domain=legacyapp.demo.data-ui.com repl=NIL
    expect_ok run_cli deploy-bootstrap
    assert_file "$H/repos/production/models/local/legacyapp.lisp" "migrated"
    make_ns_fixture legacyapp
    expect_ok env FORCE=1 run_cli delete legacyapp
}

# ---------------------------------------------------------------------------
# Drain query (real PostgreSQL)
# ---------------------------------------------------------------------------

test_drain_query_real_postgres() {
    if [[ "${SKIP_DOCKER:-}" == "1" ]] || ! /usr/bin/docker info >/dev/null 2>&1; then
        skip_test "docker unavailable; drain query test skipped"
        return 0
    fi
    local port=5599 cname="dui-drain-$$"
    /usr/bin/docker rm -f "$cname" >/dev/null 2>&1 || true
    /usr/bin/docker run -d --rm --name "$cname" -p "127.0.0.1:${port}:5432" \
        -e POSTGRES_PASSWORD=drainpw postgres:16 >/dev/null || {
        skip_test "could not start throwaway postgres"; return 0; }
    local i
    # Readiness must probe TCP, not the default socket: the postgres
    # image's initdb runs a TEMPORARY server (socket-only) that answers
    # socket probes and then shuts down — a socket-ready loop breaks
    # early and the setup queries land in the shutdown window (failed
    # twice on 2026-11-20). The real server is the TCP listener.
    for i in $(seq 1 30); do
        /usr/bin/docker exec "$cname" pg_isready -h 127.0.0.1 -U postgres >/dev/null 2>&1 && break
        sleep 1
    done
    /usr/bin/docker exec "$cname" pg_isready -h 127.0.0.1 -U postgres >/dev/null 2>&1 \
        || { /usr/bin/docker rm -f "$cname" >/dev/null 2>&1 || true
             fail "postgres never reached TCP readiness in 30s"; return 0; }
    /usr/bin/docker exec "$cname" psql -U postgres -c \
        "create table rt_models (model_name text, model_deploy_status text, model_generate_status text)" >/dev/null
    /usr/bin/docker exec "$cname" psql -U postgres -c \
        "insert into rt_models values ('m1','running','complete'), ('m2','complete','running'), ('m3','complete','complete')" >/dev/null
    make_profile modelbank "$((port - 1000))" demo
    sed -i "s/^DB_PORT=.*/DB_PORT=$port/; s/^DB_NAME=.*/DB_NAME=postgres/; s/^DB_USER=.*/DB_USER=postgres/; s/^DB_PASSWORD=.*/DB_PASSWORD=drainpw/" \
        "$H/state/profiles/modelbank/profile.env"
    make_staging_clone
    # the drain query must reach the REAL postgres, not the stub
    : > "$STUB/psql-pass-through"
    local out
    out=$(run_staging_cli staging modelbank-running 2>&1) || fail "drain query failed: $out"
    assert_contains "$out" "m1" "running deploy row returned"
    assert_contains "$out" "m2" "running generate row returned"
    assert_not_contains "$out" "m3" "completed rows not returned"
    # a query error is a failed drain, never empty
    /usr/bin/docker exec "$cname" psql -U postgres -c "drop table rt_models" >/dev/null
    local out2 st2
    out2=$(run_staging_cli staging modelbank-running 2>&1); st2=$?
    (( st2 != 0 )) || fail "dropped table must fail the drain (never read as empty)"
    rm -f "$STUB/psql-pass-through"
    /usr/bin/docker rm -f "$cname" >/dev/null 2>&1 || true
}

# ---------------------------------------------------------------------------
# deploy-from-modelbank: a Model Bank row read on this host, staged as a
# private MODEL_FILE, and handed to the unchanged deploy path
# ---------------------------------------------------------------------------

mb_rows() { echo "$STUB/psql-models.json"; }

mb_row() { # mb_row NAME MODEL-TEXT — one rt_models row the psql stub answers from ("-" is SQL NULL)
    # The text crosses on stdin, never as an argument: an oversized row
    # is one of the shapes the tests stage.
    local f v
    f="$(mb_rows)"
    if [[ "$2" == "-" ]]; then
        v=$(jq -n --arg k "$1" '{($k): null}')
    else
        v=$(printf '%s' "$2" | jq -R -s --arg k "$1" '{($k): .}')
    fi
    if [[ -s "$f" ]]; then
        jq -n --slurpfile rows "$f" --slurpfile v <(printf '%s' "$v") \
           '$rows[0] * $v[0]' > "$f.tmp" && mv "$f.tmp" "$f"
    else
        printf '%s\n' "$v" > "$f"
    fi
}

mb_model_text() { # mb_model_text NAME — a small model text that declares :name NAME
    printf ";; a Model Bank row's :model text\n'(:name \"%s\"\n  :title \"VIP MB\"\n  :version 1.0\n  :domain %s.demo.data-ui.com\n  :types (:items (:fields (:name (:type :text)))))\n" \
        "$1" "$1"
}

mb_sha() { printf '%s' "$1" | sha256sum | cut -d' ' -f1; } # the bytes of a model text

mb_temp_leftovers() { # the verb's own temp files still under TMPDIR (the staged row, the row's JSON)
    ls "$H"/work/data-ui-modelbank.* "$H"/work/data-ui-mb-row.* 2>/dev/null | wc -l
}

handoff_temp_leftovers() { # deploy_outer's snapshots and the forwarder's remote temp dirs
    ls -d "$H"/work/data-ui-handoff.* "$H"/work/data-ui-remote-handoff.* 2>/dev/null | wc -l
}

mb_profile_leaks() { # mb_profile_leaks FILE... — the files that carry a Model Bank profile value
    grep -lE 'pw-modelbank|admin-modelbank|jwt-modelbank|^DB_NAME=modelbank$|/profiles/modelbank/' \
        "$@" 2>/dev/null || true
}

run_cli_entry_env() {
    # run_cli_entry_env [VAR=VALUE...] -- VERB ARGS... — run_cli with more
    # variables in the script's ENTRY environment. cli_env_statements
    # re-exports DEPLOY_HOST and STAGING_HOST from its own knobs, so an
    # env prefix on run_cli cannot set those; this can.
    local -a pre=()
    while [[ "${1:-}" != "--" ]]; do pre+=("$1"); shift; done
    shift
    ( eval "$(cli_env_statements)"
      export "${pre[@]}"
      cd "${CLI_CWD:-$H/work}" || exit 1
      exec "$H/devclone/scripts/data-ui" "$@" )
}

assert_deploy_from_modelbank_touched_nothing() {
    # Every refusal that comes before the deploy: no production checkout,
    # no lock, no compile, no forward — and the verb's temp files went
    # with it.
    assert_no_dir "$H/repos/production" "$1: no production checkout"
    assert_no_file "$H/repos/production.lock" "$1: no lock taken"
    assert_eq "$(compile_calls)" 0 "$1: ros never compiled"
    assert_eq "$(cat "$STUB/ssh.log")" "" "$1: nothing forwarded"
    assert_eq "$(mb_temp_leftovers)" 0 "$1: no temp file left behind"
}

test_deploy_from_modelbank_arg_parsing() {
    # The grammar is as strict as deploy's, and nothing below reaches
    # the row: no database, Git, SSH, ros, lock or temp file.
    assert_parse_dies_clean "missing row name" deploy-from-modelbank
    assert_parse_dies_clean "extra positional" deploy-from-modelbank "My VIP App" extra
    assert_parse_dies_clean "unknown long flag" deploy-from-modelbank "My VIP App" --bogus
    assert_parse_dies_clean "unknown short flag" deploy-from-modelbank "My VIP App" -x
    assert_parse_dies_clean "leading-dash row name" deploy-from-modelbank -weird
    assert_parse_dies_clean "--site= spelling" deploy-from-modelbank "My VIP App" --site=prod-2
    assert_parse_dies_clean "--from= spelling" deploy-from-modelbank "My VIP App" --from=public/master
    assert_parse_dies_clean "duplicate --site" deploy-from-modelbank "My VIP App" --site evo-x2 --site prod-2
    assert_parse_dies_clean "duplicate --from" deploy-from-modelbank "My VIP App" --from public/master --from private/master
    assert_parse_dies_clean "--site without a value" deploy-from-modelbank "My VIP App" --site
    assert_parse_dies_clean "--from without a value" deploy-from-modelbank "My VIP App" --from
    assert_parse_dies_clean "unknown site" deploy-from-modelbank "My VIP App" --site foo
    assert_parse_dies_clean "source without a branch" deploy-from-modelbank "My VIP App" --from public
    assert_parse_dies_clean "empty row name" deploy-from-modelbank ""
    assert_parse_dies_clean "newline in the row name" deploy-from-modelbank $'two\nlines'
    # Conflicting inputs. The model comes from the row, never MODEL_FILE;
    # without --site the site is evo-x2, so an exported DEPLOY_HOST
    # aimed elsewhere (muscle memory from deploy) is refused rather
    # than ignored; and the rows are read on the staging host only.
    expect_die "MODEL_FILE is set" \
        env MODEL_FILE=/tmp/some-model.lisp run_cli deploy-from-modelbank "My VIP App"
    expect_die "DEPLOY_HOST=prod-2 is exported" \
        run_cli_entry_env DEPLOY_HOST=prod-2 -- deploy-from-modelbank "My VIP App"
    expect_die "must run on otherhost" \
        env CLI_STAGING_HOST=otherhost run_cli deploy-from-modelbank "My VIP App"
    [[ ! -s "$STUB/psql.log" ]] \
        || fail "a row was looked up before the refusals: $(head -3 "$STUB/psql.log")"
    assert_deploy_from_modelbank_touched_nothing "refusals"
}

test_deploy_from_modelbank_row_errors() {
    # Every way a row can be unusable: the verb dies before the deploy
    # starts, and takes its temp files with it.
    # No modelbank host profile — which also shows a well-formed command
    # line (both options; -- ending them) gets past the parser.
    expect_die "No Model Bank host profile" \
        run_cli deploy-from-modelbank "My VIP App" --site evo-x2 --from private/master
    expect_die "No Model Bank host profile" run_cli deploy-from-modelbank -- -weird-row-name
    assert_deploy_from_modelbank_touched_nothing "no profile"
    make_profile modelbank
    # psql itself failed (connection or SQL): loud, never "no such row".
    : > "$STUB/psql-fails"
    expect_die "psql exited non-zero" run_cli deploy-from-modelbank "My VIP App"
    rm -f "$STUB/psql-fails"
    # No such row, then an answer that is not the expected shape.
    mb_row "Other App" "$(mb_model_text vipmb)"
    expect_die "has no :models row named 'My VIP App'" run_cli deploy-from-modelbank "My VIP App"
    printf '[{"found":true}]\n' > "$STUB/psql-json"
    expect_die "did not answer one JSON object" run_cli deploy-from-modelbank "Other App"
    rm -f "$STUB/psql-json"
    # SQL NULL and the empty string.
    mb_row "Null Model" -
    mb_row "Empty Model" ""
    expect_die "has empty :model text" run_cli deploy-from-modelbank "Null Model"
    expect_die "has empty :model text" run_cli deploy-from-modelbank "Empty Model"
    # Larger than the 1 MiB every MODEL_FILE deploy allows: refused
    # before SBCL is started.
    mb_row "Huge Model" "$(mb_model_text vipmb)$(jq -rn '"x" * 1048577')"
    expect_die "larger than 1 MiB" run_cli deploy-from-modelbank "Huge Model"
    # :model does not read as a model (the reader's non-zero exit).
    mb_row "My VIP App" "$(mb_model_text vipmb)"
    : > "$STUB/ros-field-fails"
    expect_die "does not read as a model" run_cli deploy-from-modelbank "My VIP App"
    rm -f "$STUB/ros-field-fails"
    # No :name, then :names that are not deploy operands.
    mb_row "No Name" "'(:title \"VIP MB\" :version 1.0 :domain vipmb.demo.data-ui.com
  :types (:items (:fields (:name (:type :text)))))
"
    expect_die "has a :model with no :name" run_cli deploy-from-modelbank "No Name"
    mb_row "Bad Name" "$(mb_model_text 'Bad Name')"
    expect_die "Invalid Model Bank model :name 'Bad Name'" run_cli deploy-from-modelbank "Bad Name"
    mb_row "Reserved Name" "$(mb_model_text profile-x)"
    expect_die "'profile-x' is reserved for host profiles" run_cli deploy-from-modelbank "Reserved Name"
    assert_deploy_from_modelbank_touched_nothing "unusable rows"
    assert_eq "$(grep -c 'PGPASSWORD=pw-modelbank$' "$STUB/psql.env")" 10 \
        "every row read was one query as Model Bank's database user, and nothing else was queried"
}

test_deploy_from_modelbank_local_evo_x2() {
    write_site_marker evo-x2
    make_profile modelbank
    set_fields vipmb name=vipmb "title=VIP MB" version=1.0 domain=vipmb.demo.data-ui.com repl=NIL
    local text sha out
    text=$(mb_model_text vipmb)
    sha=$(mb_sha "$text")
    # The row's name is free text; the deploy operand is the :name its
    # model declares (vipmb has no canonical models/vipmb.lisp).
    mb_row "My VIP App" "$text"
    # private/master gets a commit of its own, so --from is provable.
    git -C "$H/seed" checkout -q -b privwork
    echo priv > "$H/seed/PRIV"
    git -C "$H/seed" add -A
    git -C "$H/seed" -c user.email=t@t -c user.name=t commit -qm "priv"
    git -C "$H/seed" push -q "$H/private.git" HEAD:refs/heads/master
    git -C "$H/seed" checkout -q master
    # A dry run first, on a fresh sandbox: every gate, nothing kept.
    out=$(run_cmdline env DRY_RUN=1 run_cli deploy-from-modelbank "My VIP App" 2>&1) \
        || fail "dry run failed: ${out:0:400}"
    assert_contains "$out" "DRY_RUN set; stopping after manifest generation"
    assert_eq "$(ls -A "$(incoming_dir)" 2>/dev/null | wc -l)" 0 "dry run: deploy-incoming left as it was"
    assert_no_file "$(stable_copy vipmb)" "dry run: nothing promoted to models/local"
    assert_eq "$(mb_temp_leftovers)" 0 "dry run: the staged file went with the verb"
    rm -rf "$H/repos/production"
    : > "$STUB/ros.log"; : > "$STUB/ssh.log"; : > "$STUB/psql.log"; : > "$STUB/psql.env"
    rm -f "$STUB"/ros-env-*
    # The real deploy, from / with a dirty development checkout: the
    # caller's tree is never a production input. The verb pins the site
    # itself (the harness's DEPLOY_HOST is this host's name, which on a
    # runner is not evo-x2), so the marker's site runs it locally.
    echo dirt > "$H/devclone/DIRT"
    CLI_CWD=/ expect_ok run_cli deploy-from-modelbank "My VIP App"
    assert_contains "$LAST_OK_OUTPUT" "Model Bank row:   My VIP App" "the summary names the row"
    assert_contains "$LAST_OK_OUTPUT" "model :name:   vipmb" "... and the model it deploys"
    assert_contains "$LAST_OK_OUTPUT" "site:          evo-x2" "... the site ..."
    assert_contains "$LAST_OK_OUTPUT" "source:        public/master" "... and the source"
    assert_contains "$LAST_OK_OUTPUT" "sha256 ${sha}" "the staged bytes are the row's"
    assert_eq "$(cat "$STUB/ssh.log")" "" "evo-x2 is the local site: nothing forwarded"
    assert_eq "$(grep -c -- '-v row_name=' "$STUB/psql.log")" 1 \
        "exactly one row read (the compile's own psql call is the deploy's)"
    assert_eq "$(compile_calls)" 1 "exactly one compile"
    assert_file "$(stable_copy vipmb)" "the stable copy was promoted"
    assert_eq "$(sha256sum "$(stable_copy vipmb)" | cut -d' ' -f1)" "$sha" \
        "byte-for-byte the row's :model text"
    assert_eq "$(ls -A "$(incoming_dir)" 2>/dev/null | wc -l)" 0 "deploy-incoming left empty"
    assert_eq "$(mb_temp_leftovers)" 0 "no staged or row temp file remains"
    assert_eq "$(handoff_temp_leftovers)" 0 "no handoff snapshot remains"
    assert_no_file "$H/devclone/tests/init.sql" "load_profile never ran in the invoking checkout"
    assert_file "$H/devclone/DIRT" "the dirty development checkout is untouched"
    assert_eq "$(prod_sha)" "$(public_master_sha)" "default source: public/master"
    # Model Bank's profile never reached the deploy's environment.
    assert_eq "$(mb_profile_leaks "$STUB"/ros-env-*)" "" \
        "no Model Bank profile value in any ros environment"
    # --from selects the source exactly as deploy --from does.
    expect_ok run_cli deploy-from-modelbank "My VIP App" --from private/master
    assert_eq "$(prod_sha)" "$(private_master_sha)" "--from private/master is selected"
    assert_eq "$(git -C "$H/repos/production" branch --show-current)" "deploy/private/master" \
        "on its own deploy branch"
    assert_contains "$LAST_OK_OUTPUT" "source:        private/master"
    assert_eq "$(sha256sum "$(stable_copy vipmb)" | cut -d' ' -f1)" "$sha" \
        "the redeploy promoted the same bytes"
    assert_eq "$(mb_temp_leftovers)" 0 "no staged or row temp file remains"
    assert_eq "$(handoff_temp_leftovers)" 0 "no handoff snapshot remains"
}

test_deploy_from_modelbank_canonical_collision_refused() {
    # A row whose model declares a name that is canonical upstream
    # (models/todos.lisp exists in public/master): the ordinary
    # refusal, right after selection and before any compile.
    make_profile modelbank
    default_fields >/dev/null
    mb_row "My VIP App" "$(mb_model_text todos)"
    : > "$STUB/ros.log"
    expect_die "exists in public/master" run_cli deploy-from-modelbank "My VIP App"
    assert_eq "$(compile_calls)" 0 "no compilation before the collision refusal"
    assert_no_file "$(stable_copy todos)" "no stable copy"
    assert_eq "$(ls -A "$(incoming_dir)" 2>/dev/null | wc -l)" 0 "no candidate installed"
    assert_eq "$(mb_temp_leftovers)" 0 "the verb's temp files went with it"
    # (Not asserted: deploy_outer's own handoff snapshot, which every
    # MODEL_FILE deploy leaves behind when its outer arm dies after
    # taking one — the same for an operator's MODEL_FILE deploy, and
    # not this verb's file.)
}

test_deploy_from_modelbank_site_prod2() {
    # --site prod-2 from the staging host (the sandbox marked evo-x2,
    # and the harness's DEPLOY_HOST this host's name): the row is read
    # HERE, then the forwarder carries it — the same ssh/scp handoff
    # as DEPLOY_HOST=prod-2 MODEL_FILE=... deploy. The ssh stub executes
    # what it forwards (record-only would leave the host temp dir it
    # creates for the transfer empty, and the run would stop there).
    write_site_marker evo-x2
    make_profile modelbank
    set_fields vipmb name=vipmb "title=VIP MB" version=1.0 domain=vipmb.demo.data-ui.com repl=NIL
    local text sha cmd
    text=$(mb_model_text vipmb)
    sha=$(mb_sha "$text")
    mb_row "My VIP App" "$text"
    expect_ok run_cli deploy-from-modelbank "My VIP App" --site prod-2
    assert_contains "$LAST_OK_OUTPUT" "site:          prod-2" "the summary names the site"
    assert_contains "$LAST_OK_OUTPUT" "Not on prod-2; forwarding the deploy there."
    assert_eq "$(grep -c '^ssh ' "$STUB/ssh.log")" 3 \
        "three forwards: the host temp dir, its verification, the deploy"
    # (The stub quotes each argument, so the line reads ssh -t\ prod-2\ bash\ -c\ ...)
    cmd=$(grep -F 'ssh -t\ prod-2\ bash\ -c' "$STUB/ssh.log")
    assert_contains "$cmd" "DEPLOY_HOST=prod-2" "the site crosses as the forwarded DEPLOY_HOST"
    assert_contains "$cmd" "MODEL_FILE=" "the transferred file crosses as MODEL_FILE"
    assert_contains "$cmd" "/model.lisp" "... the host temp dir's copy"
    assert_contains "$cmd" "DEPLOY_HANDOFF_ORIGIN=remote" "... marked as the remote handoff"
    assert_eq "$(grep -c -- '-v row_name=' "$STUB/psql.log")" 1 "one row read, on this host"
    assert_eq "$(compile_calls)" 0 "the caller never compiles"
    assert_eq "$(remote_compile_calls)" 1 "the forwarded side compiled once"
    assert_file "$(stable_copy vipmb)" "the stable copy was promoted on the deploy host"
    assert_eq "$(sha256sum "$(stable_copy vipmb)" | cut -d' ' -f1)" "$sha" \
        "byte-for-byte the row's :model text"
    assert_eq "$(ls -A "$(incoming_dir)" 2>/dev/null | wc -l)" 0 "deploy-incoming left empty"
    assert_eq "$(mb_temp_leftovers)" 0 "no staged or row temp file remains"
    assert_eq "$(handoff_temp_leftovers)" 0 "no local snapshot or host temp dir remains"
    assert_eq "$(mb_profile_leaks "$STUB/ssh.log")" "" "no Model Bank profile value crossed"
    # The forward's allowlist in a minimal entry environment: what the
    # operator set (DRY_RUN, REBUILD, MOVE) crosses; what the script
    # defaults itself (K3D_CLUSTER, DATA_UI_PUBLIC_URL) stays local so
    # the site's own defaults win there. No ambient DEPLOY_HOST — the
    # pinned DEPLOY_HOST=prod-2 is --site's alone. (Both launchers are
    # missing here, so the remote side ends cleanly after the transfer.)
    : > "$STUB/ssh.log"
    ( export PATH="$H/bin:$ORIG_PATH" STUB="$STUB" TMPDIR="$H/work"
      export DEPLOY_CHECKOUT="$H/gone-production" STAGING_CHECKOUT="$H/repos/staging"
      export DEPLOY_BOOTSTRAP_CHECKOUT="$H/gone-bootstrap"
      export CHECKOUT_LOCK_ROOT="$H/repos" DATA_UI_STATE="$H/state"
      export DEPLOY_STATE_DIR="$H/state/deploy" STAGING_HOST="$REAL_HOST"
      export DRY_RUN=1 REBUILD=1 MOVE=1
      cd "$H/work" || exit 1
      "$H/devclone/scripts/data-ui" deploy-from-modelbank "My VIP App" --site prod-2 ) >/dev/null 2>&1 || true
    cmd=$(grep -F 'ssh -t\ prod-2\ bash\ -c' "$STUB/ssh.log")
    assert_eq "$(grep -c '^ssh ' "$STUB/ssh.log")" 3 "the transfer ran: its two ssh calls, then the deploy"
    assert_contains "$cmd" "DEPLOY_HOST=prod-2" "--site alone pins the forwarded site"
    assert_contains "$cmd" "DRY_RUN=1" "DRY_RUN forwards"
    assert_contains "$cmd" "REBUILD=1" "REBUILD forwards"
    assert_contains "$cmd" "MOVE=1" "MOVE forwards"
    assert_not_contains "$cmd" "K3D_CLUSTER=" "script-defaulted K3D_CLUSTER stays local"
    assert_not_contains "$cmd" "DATA_UI_PUBLIC_URL=" "script-defaulted DATA_UI_PUBLIC_URL stays local"
    assert_eq "$(mb_profile_leaks "$STUB/ssh.log")" "" "no Model Bank profile value crossed"
    assert_eq "$(mb_temp_leftovers)" 0 "no staged or row temp file remains"
    assert_eq "$(handoff_temp_leftovers)" 0 "no local snapshot or host temp dir remains"
}

test_deploy_from_modelbank_real_postgres() {
    # The row read against a REAL PostgreSQL 16 (Model Bank's own
    # image), not the psql stub: the parameterized query, the
    # :'row_name' quoting, and the verbatim staging of a model text
    # with newlines, both quote characters and backslashes.
    if [[ "${SKIP_DOCKER:-}" == "1" ]] || ! /usr/bin/docker info >/dev/null 2>&1; then
        skip_test "docker unavailable; deploy-from-modelbank real-PostgreSQL test skipped"
        return 0
    fi
    local port=5598 cname="dui-dfmb-$$" pgdata="$H/mb-pgdata"
    /usr/bin/docker rm -f "$cname" >/dev/null 2>&1 || true
    # Started the way ops/pg-profile.yaml starts this image — as the
    # invoking user, on a mode-700 directory of its own — so no
    # root hand-off (chown, gosu) is involved; and with a pids limit,
    # because a client that spells "unlimited" as 0 gets, under
    # podman's Docker API, a container that cannot fork.
    mkdir -m 700 -p "$pgdata"
    /usr/bin/docker run -d --rm --name "$cname" --pids-limit 2048 \
        --user "$(id -u):$(id -g)" \
        --mount "type=bind,source=${pgdata},destination=/var/lib/postgresql/data" \
        -p "127.0.0.1:${port}:5432" -e POSTGRES_PASSWORD=mbpw postgres:16 >/dev/null || {
        skip_test "could not start throwaway postgres"; return 0; }
    local i
    # Readiness must probe TCP (the image's temporary server is
    # socket-only), as in the drain test.
    for i in $(seq 1 30); do
        /usr/bin/docker exec "$cname" pg_isready -h 127.0.0.1 -U postgres >/dev/null 2>&1 && break
        sleep 1
    done
    /usr/bin/docker exec "$cname" pg_isready -h 127.0.0.1 -U postgres >/dev/null 2>&1 \
        || { /usr/bin/docker rm -f "$cname" >/dev/null 2>&1 || true
             fail "postgres never reached TCP readiness in 30s"; return 0; }
    /usr/bin/docker exec "$cname" psql -U postgres -v ON_ERROR_STOP=1 -c \
        "create table rt_models (model_name text not null unique, model_model text)" >/dev/null
    local text file="$H/work/mb-row.lisp"
    cat > "$file" <<'LISP'
;; Mel's first app: "double" and 'single' quotes, a backslash (\) and
;; a second comment line all ride along, byte for byte.
'(:name "vipmb"
  :title "VIP \"MB\""
  :version 1.0
  :domain vipmb.demo.data-ui.com
  :types (:items (:fields (:name (:type :text))
                         (:note (:type :text)))))
LISP
    text=$(cat "$file"; printf x); text="${text%x}"
    /usr/bin/docker exec -i "$cname" psql -U postgres -v ON_ERROR_STOP=1 \
        -v name="Mel's App" -v model="$text" >/dev/null <<'SQL' \
        || { /usr/bin/docker rm -f "$cname" >/dev/null 2>&1 || true; fail "could not seed rt_models"; return 0; }
insert into rt_models (model_name, model_model) values (:'name', :'model');
insert into rt_models (model_name, model_model) values ('Null Model', NULL);
insert into rt_models (model_name, model_model) values ('Empty Model', '');
SQL
    assert_eq "$(/usr/bin/docker exec "$cname" psql -U postgres -Atc \
        "select md5(model_model) from rt_models where model_name = 'Mel''s App'")" \
        "$(md5sum "$file" | cut -d' ' -f1)" "the fixture row holds the file's exact bytes"
    make_profile modelbank "$((port - 1000))" demo
    sed -i "s/^DB_PORT=.*/DB_PORT=$port/; s/^DB_NAME=.*/DB_NAME=postgres/; s/^DB_USER=.*/DB_USER=postgres/; s/^DB_PASSWORD=.*/DB_PASSWORD=mbpw/" \
        "$H/state/profiles/modelbank/profile.env"
    set_fields vipmb name=vipmb "title=VIP MB" version=1.0 domain=vipmb.demo.data-ui.com repl=NIL
    # The row read must reach the REAL postgres, not the stub (the
    # deploy's own psql call, the compile database's init, stays
    # stubbed).
    : > "$STUB/psql-row-pass-through"
    expect_ok run_cli deploy-from-modelbank "Mel's App"
    assert_file "$(stable_copy vipmb)" "the deploy promoted its stable copy"
    assert_eq "$(md5sum "$(stable_copy vipmb)" | cut -d' ' -f1)" "$(md5sum "$file" | cut -d' ' -f1)" \
        "the stable copy is byte-for-byte the row's :model text"
    assert_eq "$(grep -c -- '-v row_name=' "$STUB/psql.log")" 1 "one row read"
    assert_eq "$(mb_temp_leftovers)" 0 "no staged or row temp file remains"
    # A missing row, SQL NULL, and the empty string are each a clean
    # refusal.
    expect_die "has no :models row named 'No Such Row'" run_cli deploy-from-modelbank "No Such Row"
    expect_die "has empty :model text" run_cli deploy-from-modelbank "Null Model"
    expect_die "has empty :model text" run_cli deploy-from-modelbank "Empty Model"
    # A failed query is loud: psql's own error, then the verb's.
    /usr/bin/docker exec "$cname" psql -U postgres -c "drop table rt_models" >/dev/null
    local out st
    out=$(run_cli deploy-from-modelbank "Mel's App" 2>&1); st=$?
    (( st != 0 )) || fail "a dropped table must fail the row read (never read as no row)"
    assert_contains "$out" "does not exist" "psql's own error is shown"
    assert_contains "$out" "psql exited non-zero" "... and then the verb's"
    assert_eq "$(ls -A "$(incoming_dir)" 2>/dev/null | wc -l)" 0 \
        "the failed read stopped the verb before any deploy work"
    assert_eq "$(mb_temp_leftovers)" 0 "no staged or row temp file remains"
    rm -f "$STUB/psql-row-pass-through"
    /usr/bin/docker rm -f "$cname" >/dev/null 2>&1 || true
}

# ---------------------------------------------------------------------------
# A deploy writes its model's row in Model Bank (scripts/lib/modelbank.sh):
# the step off, a row updated then found current, a row created, ambiguous
# rows, Model Bank down, and the public address off the staging host. The
# fake Model Bank stands in for the REST API.
# ---------------------------------------------------------------------------

test_deploy_modelbank_step_off_without_credentials() {
    # The step is one skipped line until its credentials file stands —
    # no /api/ call, no SBCL run — and a dry run or a handoff deploy
    # never reaches it, with or without the file.
    make_profile modelbank 8100 demo
    start_modelbank_fake "http://127.0.0.1:8100"
    default_fields >/dev/null
    expect_ok run_cli deploy todos
    local out="$LAST_OK_OUTPUT"
    assert_contains "$out" "Deployed " "a canonical deploy still deploys"
    assert_contains "$out" "Model Bank: skipped — no credentials file at $H/state/modelbank-sync.env; rows not updated." \
        "no credentials file: the one skipped line"
    assert_not_contains "$out" "WARNING: Model Bank:" "... and no WARNING"
    assert_eq "$(modelbank_fake_calls | wc -l)" 0 "no /api/ call without the file"
    assert_eq "$(compile_calls)" 1 "the step started no SBCL: the compile's call alone"
    # A dry run returns before the call site.
    expect_ok env DRY_RUN=1 run_cli deploy todos
    assert_not_contains "$LAST_OK_OUTPUT" "Model Bank:" "a dry run prints no Model Bank line"
    # A handoff deploy takes its code from a row — the source, never a
    # target — though the credentials and the fake stand.
    modelbank_creds
    set_fields vipoff name=vipoff "title=VIP Off" version=9.9 domain=vipoff.demo.data-ui.com repl=NIL
    expect_ok env MODEL_FILE="$(make_vip_model_file vipoff)" run_cli deploy vipoff
    assert_contains "$LAST_OK_OUTPUT" "Deployed " "the handoff deploy deploys"
    assert_not_contains "$LAST_OK_OUTPUT" "Model Bank:" "a handoff deploy prints no Model Bank line"
    assert_eq "$(modelbank_fake_calls | wc -l)" 0 "... and makes no /api/ call"
    assert_eq "$(grep -c '/api/' "$STUB/curl.log")" 0 "no /api/ call reached curl in any of the three"
    assert_eq "$(modelbank_sync_temp_leftovers)" 0 "no temp directory left behind"
}

test_deploy_modelbank_row_updated_then_current() {
    # A row that holds older code: the deploy brings it to the deployed
    # code — the old-code note first — after both gates and before its
    # closing summary. A second deploy finds the row current and writes
    # nothing; a note that reads back different leaves the row alone,
    # and the deploy is still a deploy.
    make_profile modelbank 8100 demo
    modelbank_creds
    start_modelbank_fake "http://127.0.0.1:8100"
    default_fields >/dev/null
    local old version title updated out writes
    old=$(modelbank_older_code todos)
    version=$(modelbank_model_field "$H/devclone/models/todos.lisp" version)
    title=$(modelbank_model_field "$H/devclone/models/todos.lisp" title)
    modelbank_fake_row "To Do List" "$old"
    expect_ok run_cli deploy todos
    out="$LAST_OK_OUTPUT"
    updated="Model Bank: todos — row \"To Do List\" updated to the deployed code (v0.0 → v${version}); old-code note \"Model code before v${version}: v0.0\"."
    assert_contains "$out" "$updated" "the updated line, naming the old-code note"
    assert_line_before "$updated" '^Deployed ' "$out" "the Model Bank line stands before the closing summary"
    assert_contains "$out" "Deployed " "... which still prints"
    # The row's model is the deployed blob, byte for byte, and nothing
    # else on the row moved.
    local row_model="$H/work/row-model.lisp" blob="$H/work/deployed-blob.lisp"
    jq -j '.[0].model' "$STUB/modelbank/models.json" > "$row_model"
    git -C "$H/repos/production" show "$(prod_sha):models/todos.lisp" > "$blob"
    cmp -s "$row_model" "$blob" || fail "the row's model is not the deployed blob"
    assert_eq "$(jq -r '.[0].name' "$STUB/modelbank/models.json")" "To Do List" "the row keeps its Model Name"
    assert_eq "$(jq -c '.[0].roles' "$STUB/modelbank/models.json")" '["models-user","public"]' "... and its roles"
    assert_eq "$(jq -r '.[0].canonical' "$STUB/modelbank/models.json")" "true" "... and its tick"
    assert_eq "$(jq 'length' "$STUB/modelbank/notes.json")" 1 "one old-code note was filed"
    assert_eq "$(jq -r '.[0].model' "$STUB/modelbank/notes.json")" "To Do List" "on the row, by its Model Name"
    assert_eq "$(jq -r ".[0].title" "$STUB/modelbank/notes.json")" "Model code before v${version}: v0.0" "titled by the two versions"
    # The deployed code, the row's code, one note, one update: the
    # calls the one SBCL run and the skill's procedure make.
    assert_eq "$(modelbank_fake_calls | tr '\n' ' ')" \
        "/api/login /api/list /api/item /api/insert /api/item /api/update /api/item " \
        "login, list, item, note, note read-back, update, read-back"
    # A second deploy finds the row current: nothing is written — one
    # login, one list, one item read, and no more.
    local writes calls_before
    writes=$(modelbank_fake_writes)
    calls_before=$(modelbank_fake_calls | tr '\n' ' ')
    expect_ok run_cli deploy todos
    assert_contains "$LAST_OK_OUTPUT" 'Model Bank: todos — row "To Do List" already holds the deployed code.'
    assert_contains "$LAST_OK_OUTPUT" "Deployed " "... and still deploys"
    assert_eq "$(modelbank_fake_writes)" "$writes" "a current row adds no write"
    assert_eq "$(modelbank_fake_calls | tr '\n' ' ')" \
        "${calls_before}/api/login /api/list /api/item " \
        "... only its login, list and item read were added"
    assert_eq "$(jq 'length' "$STUB/modelbank/notes.json")" 1 "and no second note"
    # The row behind again, and the note reads back changed: the row is
    # left alone and the deploy still succeeds.
    local updates
    updates=$(modelbank_fake_calls POST | grep -c /api/update)
    modelbank_fake_row "To Do List" "$old"
    : > "$STUB/modelbank/garble-note-readback"
    expect_ok run_cli deploy todos
    out="$LAST_OK_OUTPUT"
    assert_contains "$out" 'WARNING: Model Bank: todos — the old-code note could not be filed and verified (the old-code note read back different from the one filed (its model, title, roles or body); the note was filed); nothing was written; the deployment is unaffected.' \
        "the WARNING names what failed"
    assert_not_contains "$out" 'row "To Do List" updated' "... and no updated line"
    assert_contains "$out" "Deployed " "... while the deploy still deploys"
    jq -j '.[0].model' "$STUB/modelbank/models.json" > "$row_model"
    cmp -s "$row_model" "$old" || fail "the row still holds its older code"
    assert_eq "$(modelbank_fake_calls POST | grep -c /api/update)" "$updates" "... and no update was sent"
    assert_eq "$(jq 'length' "$STUB/modelbank/notes.json")" 2 "the note was filed and left, as the skill leaves it"
    assert_eq "$(modelbank_sync_temp_leftovers)" 0 "no temp directory left behind"
}

test_deploy_modelbank_row_created_ambiguous_down() {
    # No row declares the model: one is created, private and ticked —
    # but not before Model Bank can take the tick, and then the WARNING
    # says what creates it. Two rows declare it and none is ticked: a
    # WARNING names both and nothing is written. Model Bank down: a
    # WARNING, and the deploy is still a deploy.
    make_profile modelbank 8100 demo
    modelbank_creds
    start_modelbank_fake "http://127.0.0.1:8100"
    default_fields >/dev/null
    local old version title out
    old=$(modelbank_older_code todos)
    version=$(modelbank_model_field "$H/devclone/models/todos.lisp" version)
    title=$(modelbank_model_field "$H/devclone/models/todos.lisp" title)
    # Created: named by the deployed :title, the deployed code, the
    # application URL of the deploy, private to models-user, ticked.
    expect_ok run_cli deploy todos
    assert_contains "$LAST_OK_OUTPUT" "Model Bank: todos — row \"${title}\" created (v${version}), private: shared with models-user, no public role; Canonical ticked."
    assert_eq "$(jq 'length' "$STUB/modelbank/models.json")" 1 "one row was created"
    assert_eq "$(jq -c '.[0].roles' "$STUB/modelbank/models.json")" '["models-user"]' "shared with models-user alone"
    assert_eq "$(jq -r '.[0].canonical' "$STUB/modelbank/models.json")" "true" "ticked"
    assert_eq "$(jq -r '.[0]."app-url"' "$STUB/modelbank/models.json")" "https://todos.demo.data-ui.com" "with the deploy's address"
    cmp -s <(jq -j '.[0].model' "$STUB/modelbank/models.json") \
        <(git -C "$H/repos/production" show "$(prod_sha):models/todos.lisp") \
        || fail "the new row holds the deployed blob"
    assert_eq "$(jq 'length' "$STUB/modelbank/notes.json")" 0 "a created row files no note"
    # The same, before the Canonical field is live: no row is created.
    start_modelbank_fake "http://127.0.0.1:8100"
    rm -f "$STUB/modelbank/has-canonical"
    expect_ok run_cli deploy todos
    assert_contains "$LAST_OK_OUTPUT" 'WARNING: Model Bank: todos — no row declares "todos" and this Model Bank does not carry the Canonical field yet, so no row was created; the next deployment after the field is live creates it. The deployment is unaffected.'
    assert_eq "$(jq 'length' "$STUB/modelbank/models.json")" 0 "no row was created"
    assert_eq "$(modelbank_fake_writes)" 0 "and no /api/insert was made"
    # Two rows declare todos and neither is ticked: both are named.
    start_modelbank_fake "http://127.0.0.1:8100"
    modelbank_fake_row "To Do List" "$old" unticked
    modelbank_fake_row "Todos (copy)" "$old" unticked
    expect_ok run_cli deploy todos
    assert_contains "$LAST_OK_OUTPUT" 'WARNING: Model Bank: todos — no row declaring "todos" is ticked Canonical (the candidates: "To Do List", "Todos (copy)"); nothing was written; the deployment is unaffected. Tick the Canonical checkbox on the mirror'"'"'s row.'
    assert_eq "$(jq 'length' "$STUB/modelbank/models.json")" 2 "still the two rows"
    assert_eq "$(modelbank_fake_writes)" 0 "nothing was written"
    # Model Bank down: the WARNING, exit 0, Deployed.
    : > "$STUB/modelbank/down"
    expect_ok run_cli deploy todos
    out="$LAST_OK_OUTPUT"
    assert_contains "$out" "WARNING: Model Bank: Model Bank at http://127.0.0.1:8100 cannot be reached (curl exit 52); no row was written; the deployment is unaffected."
    assert_contains "$out" "Deployed " "... and the deploy deploys"
    assert_eq "$(modelbank_sync_temp_leftovers)" 0 "no temp directory left behind"
}

test_deploy_modelbank_prod2_uses_the_url() {
    # Off the staging host Model Bank is reached at the public HTTPS
    # address in MODELBANK_SYNC_URL: without it the step says so and
    # writes nothing; with it every call goes there.
    write_site_marker prod-2
    default_fields >/dev/null
    modelbank_creds
    expect_ok run_prod2 deploy todos
    assert_contains "$LAST_OK_OUTPUT" "WARNING: Model Bank: MODELBANK_SYNC_URL is not set, and this host (prod-2) is not ${REAL_HOST}, where Model Bank lives; no row was written; the deployment is unaffected."
    assert_contains "$LAST_OK_OUTPUT" "Deployed " "... and the deploy deploys"
    assert_eq "$(grep -c '/api/' "$STUB/curl.log")" 0 "no /api/ call without the address"
    modelbank_creds "https://modelbank.demo.data-ui.com"
    start_modelbank_fake "https://modelbank.demo.data-ui.com"
    : > "$STUB/curl.log"
    local version title calls reached
    version=$(modelbank_model_field "$H/devclone/models/todos.lisp" version)
    title=$(modelbank_model_field "$H/devclone/models/todos.lisp" title)
    expect_ok run_prod2 deploy todos
    assert_contains "$LAST_OK_OUTPUT" "Model Bank: todos — row \"${title}\" created (v${version}), private: shared with models-user, no public role; Canonical ticked."
    calls=$(modelbank_fake_calls | wc -l)
    (( calls >= 3 )) || fail "the fake saw ${calls} calls, wanted login, list and insert at least"
    assert_eq "$(modelbank_fake_calls | head -1)" "/api/login" "the first call is the login"
    # Every curl line that reaches Model Bank ends in an /api/ URL under
    # its public address; neither the token nor the password is on any
    # of them — the header and body files carry both.
    reached=$(grep -c 'https://modelbank.demo.data-ui.com/api/' "$STUB/curl.log")
    assert_eq "$reached" "$calls" "each call is one curl line"
    assert_eq "$(grep 'modelbank.demo.data-ui.com' "$STUB/curl.log" \
                  | grep -Evc 'https://modelbank\.demo\.data-ui\.com/api/[a-z]*(\?.*)?$')" 0 \
        "every Model Bank curl line ends in an /api/ URL"
    assert_eq "$(grep -c 'Bearer\|deploy-pass-1' "$STUB/curl.log")" 0 "no secret on a command line"
    assert_eq "$(modelbank_sync_temp_leftovers)" 0 "no temp directory left behind"
}

# ---------------------------------------------------------------------------
# Routing
# ---------------------------------------------------------------------------

test_routing_preserved_and_local_defaults() {
    make_staging_clone
    # routed verb runs the STAGING script
    local out
    out=$(run_cli profile list 2>&1) || fail "profile list failed: $out"
    assert_contains "$out" "Routing to the staging checkout"
    # an absent clone prints the instruction
    rm -rf "$H/repos/staging"
    expect_die "run 'scripts/data-ui staging update' first" run_cli profile list
    # non-routed verbs from / and /tmp enter their own root
    make_staging_clone
    CLI_CWD=/ expect_ok run_cli field todos name
    CLI_CWD=/tmp expect_ok run_cli field todos name
    # dev: and prd: stay local; stg: routes
    mkdir -p "$H/state/snapshots"
    : > "$H/state/snapshots/devish.dump"
    printf 'model=dev:todos\nsource-address=dev:todos\n' > "$H/state/snapshots/devish.meta"
    # stg: routing to staging (no profile yet → dies there, but AFTER routing)
    local out2
    out2=$(run_cli snapshot save name1 stg:books 2>&1); st=$?
    assert_contains "$out2" "Routing to the staging checkout"
    (( st != 0 )) || fail "save stg: without a profile must fail inside staging"
}

test_snapshot_copy_triple_and_retarget() {
    # snapshot copy: pool-only, no database. Covers plain copy,
    # model retarget, missing source, existing destination, FORCE=1,
    # invalid names, and a meta-less source; the source is never
    # modified.
    local P="$H/state/snapshots" before
    mkdir -p "$P"
    echo dump-golden > "$P/stg-todos-golden.dump"
    echo tar-golden > "$P/stg-todos-golden.files.tar.gz"
    printf 'model=todos\nsource-address=stg:todos\ntimestamp=2026-11-01T04:10:00Z\nmodel-version=3\n' \
        > "$P/stg-todos-golden.meta"
    before=$(cd "$P" && sha256sum stg-todos-golden.*)
    # plain copy: triple duplicated, model kept, copied-from added
    expect_ok run_cli snapshot copy stg-todos-golden plain-copy
    assert_eq "$(cat "$P/plain-copy.dump")" "dump-golden"
    assert_eq "$(cat "$P/plain-copy.files.tar.gz")" "tar-golden"
    assert_eq "$(cat "$P/plain-copy.meta")" "$(printf 'model=todos\nsource-address=stg:todos\ntimestamp=2026-11-01T04:10:00Z\nmodel-version=3\ncopied-from=stg-todos-golden')"
    # retarget: model replaced, other keys kept, provenance recorded
    expect_ok run_cli snapshot copy stg-todos-golden hannah-todos-seed todos-hannah
    assert_eq "$(cat "$P/hannah-todos-seed.meta")" "$(printf 'source-address=stg:todos\ntimestamp=2026-11-01T04:10:00Z\nmodel-version=3\nmodel=todos-hannah\ncopied-from=stg-todos-golden\ncopied-model-from=todos')"
    # a copy of a copy replaces the copy keys instead of stacking them
    expect_ok run_cli snapshot copy hannah-todos-seed second-hop todos2
    assert_eq "$(grep -c '^copied-from=' "$P/second-hop.meta")" "1"
    assert_contains "$(cat "$P/second-hop.meta")" "copied-from=hannah-todos-seed"
    assert_contains "$(cat "$P/second-hop.meta")" "copied-model-from=todos-hannah"
    # missing source
    expect_die "snapshot 'nope' not found" run_cli snapshot copy nope x1
    assert_no_file "$P/x1.dump"
    # existing destination refused, untouched
    echo old > "$P/taken.dump"
    expect_die "already exists; FORCE=1" run_cli snapshot copy stg-todos-golden taken
    assert_eq "$(cat "$P/taken.dump")" "old"
    # a stray .meta alone also counts as existing
    echo model=x > "$P/half.meta"
    expect_die "already exists" run_cli snapshot copy stg-todos-golden half
    # FORCE=1 overwrites
    expect_ok env FORCE=1 run_cli snapshot copy stg-todos-golden taken
    assert_eq "$(cat "$P/taken.dump")" "dump-golden"
    assert_file "$P/taken.meta"
    # invalid names (both slots, and the model). A colon is a site
    # prefix now: the address in a name slot stays a local refusal —
    # an address qualifier is not a site — with no ssh.
    expect_die "is an address qualifier, not a site" run_cli snapshot copy stg:todos x2
    assert_eq "$(cat "$STUB/ssh.log" "$STUB/scp.log" | wc -l)" "0" "the address-in-a-name-slot typo never reaches ssh or scp"
    expect_die "Invalid snapshot name '-bad'" run_cli snapshot copy stg-todos-golden -bad
    expect_die "Invalid model name 'a:b'" run_cli snapshot copy stg-todos-golden x3 a:b
    expect_die "same name" run_cli snapshot copy stg-todos-golden stg-todos-golden
    expect_die "needs a source and a destination" run_cli snapshot copy stg-todos-golden
    expect_die "two or three arguments" run_cli snapshot copy a b c d
    assert_no_file "$P/x2.dump"; assert_no_file "$P/x3.dump"
    # meta-less source: plain copy stays meta-less; retarget stubs one
    echo dump-bare > "$P/bare.dump"
    expect_ok run_cli snapshot copy bare bare-copy
    assert_file "$P/bare-copy.dump"
    assert_no_file "$P/bare-copy.meta"
    assert_no_file "$P/bare-copy.files.tar.gz"
    expect_ok run_cli snapshot copy bare bare-retarget todos-hannah
    assert_eq "$(cat "$P/bare-retarget.meta")" "$(printf 'model=todos-hannah\ncopied-from=bare')"
    # FORCE over a destination with a tar the source lacks drops it
    expect_ok env FORCE=1 run_cli snapshot copy bare taken
    assert_no_file "$P/taken.files.tar.gz"
    assert_no_file "$P/taken.meta"
    # no temp files left behind; source untouched
    assert_eq "$(ls -A "$P" | grep -c '^\.tmp-')" "0"
    assert_eq "$(cd "$P" && sha256sum stg-todos-golden.*)" "$before"
}

test_routing_inner_arms_enter_staging_first() {
    make_staging_clone
    # a model present ONLY in staging resolves for routed profile create
    cp "$REPO_ROOT/models/todos.lisp" "$H/repos/staging/models/stgonly.lisp"
    git -C "$H/repos/staging" add -A
    git -C "$H/repos/staging" -c user.email=t@t -c user.name=t commit -qm stgonly
    set_fields stgonly name=stgonly "title=S" version=1 domain=stgonly.demo.data-ui.com repl=NIL
    expect_ok run_cli profile create stgonly
    assert_dir "$H/state/profiles/stgonly"
    # A new profile is written at LOG_SEVERITY=INFO — the variable reaches
    # the sink now — and the instructions no longer open with the edit
    # that setting DEBUG used to need; the start and golden-snapshot lines
    # still follow.
    assert_eq "$(item_env_value "$H/state/profiles/stgonly/profile.env" LOG_SEVERITY)" "INFO"
    assert_not_contains "$LAST_OK_OUTPUT" "Next: edit"
    assert_contains "$LAST_OK_OUTPUT" "then: data-ui e-demo start stgonly"
    assert_contains "$LAST_OK_OUTPUT" "snapshot save stg-stgonly-golden stg:stgonly"
}

test_routing_named_repl_db_psql_run_no_npm() {
    make_staging_clone
    mkdir -p "$H/repos/staging/web/dist"
    make_profile books 8123 demo
    : > "$STUB/npm.log"
    local out
    # A named profile asks now: FORCE=1 answers the question (the
    # profile's database is not listening here, so the verb then stops
    # at start_psql's check — after the point under test).
    out=$(FORCE=1 NO_TTY=1 run_cli psql books <<< '\q' 2>&1) || true
    assert_not_contains "$(cat "$STUB/npm.log")" "install" "psql PROFILE runs no npm"
    assert_not_contains "$(cat "$STUB/npm.log")" "run build"
}

test_routing_active_profile_repl_refusal_mutates_nothing() {
    make_staging_clone
    make_profile books 8123 demo
    touch "$STUB/ss/8123"      # the app port is listening
    local out st
    out=$(run_cli repl books 2>&1); st=$?
    (( st != 0 )) || fail "repl against an active profile must refuse"
    assert_contains "$out" "already in use"
}

test_routing_wrong_hosts_fail_before_mutation() {
    CLI_STAGING_HOST="otherhost" expect_die "must name the same host" run_cli staging update
    assert_no_file "$H/repos/staging.lock" "no lockfile created"
    assert_no_dir "$H/repos/staging" "no clone made"
}

# ---------------------------------------------------------------------------
# psql targets: psql [TARGET] [psql options...] — a host profile by its
# name or as stg:<profile>, any item's database as itm:<item>, a
# production deploy as prd:<instance> or <site>:prd:<instance>. A named
# target asks on the terminal (FORCE=1 skips it; itm: naming the clone's
# own item, typed in that clone, asks nothing) and opens a read/write
# session; a prd: session runs in the postgres pod. A test that reaches
# a named target runs under NO_TTY=1 or under pty_run, never bare: bare,
# it would wait at a developer's /dev/tty when the suite is run from a
# terminal. The session tests also take their own standard input from
# /dev/null, so a run from a terminal and a headless one answer alike
# (a feed is a here-string or pty_run's pipe, never the suite's stdin).
# ---------------------------------------------------------------------------

test_psql_target_grammar() {
    # With FORCE=1 the grammar stands alone: every malformed shape dies
    # with its own message, before anything is resolved, asked or run.
    : > "$STUB/psql.log"; : > "$STUB/kubectl.log"; : > "$STUB/ssh.log"
    expect_die "Unknown target qualifier 'a' in 'a:b'. Known qualifiers: stg, itm, prd." \
        env FORCE=1 NO_TTY=1 run_cli psql a:b -c 'select 1'
    expect_die "bare 'data-ui psql' connects to the development database" \
        env FORCE=1 NO_TTY=1 run_cli psql dev:todos -c 'select 1'
    expect_die "a site qualifies a prd: address only" \
        env FORCE=1 NO_TTY=1 run_cli psql prod-2:stg:books -c 'select 1'
    expect_die "the site comes first" \
        env FORCE=1 NO_TTY=1 run_cli psql prd:prod-2:backlog -c 'select 1'
    expect_die "empty instance name after 'prod-2:prd:'" \
        env FORCE=1 NO_TTY=1 run_cli psql prod-2:prd: -c 'select 1'
    expect_die "empty instance name after 'prd:'" \
        env FORCE=1 NO_TTY=1 run_cli psql prd: -c 'select 1'
    expect_die "empty site before the colon" \
        env FORCE=1 NO_TTY=1 run_cli psql :x -c 'select 1'
    expect_die "empty address after the site 'x:'" \
        env FORCE=1 NO_TTY=1 run_cli psql x: -c 'select 1'
    expect_die "Invalid site 'Prod-2' in 'Prod-2:prd:x'" \
        env FORCE=1 NO_TTY=1 run_cli psql Prod-2:prd:x -c 'select 1'
    expect_die "Invalid instance name '-x' in psql target 'prd:-x'" \
        env FORCE=1 NO_TTY=1 run_cli psql prd:-x -c 'select 1'
    expect_die "Invalid instance name '-x' in psql target 'prod-2:prd:-x'" \
        env FORCE=1 NO_TTY=1 run_cli psql prod-2:prd:-x -c 'select 1'
    assert_eq "$(cat "$STUB/psql.log" "$STUB/kubectl.log" "$STUB/ssh.log")" "" \
        "every refusal is local: no host psql, no kubectl, no ssh"
    # dev: in an item's clone keeps the standing refusal
    item_fixture
    expect_die "dev: address names the development database" \
        env FORCE=1 NO_TTY=1 run_item_cli "$ITEM_NAME" psql dev:todos -c 'select 1'
}

test_psql_named_targets_confirm_on_the_terminal() {
    # Every named target asks on the terminal. No terminal and no FORCE
    # is a refusal with nothing opened; FORCE=1 connects and asks
    # nothing; the reply is read from the terminal, never from the SQL
    # on standard input; the clone's own item, named in its clone, is
    # the one shape that asks nothing; and resolution comes first.
    exec </dev/null
    make_staging_clone
    make_profile books 8123 demo
    item_fixture
    make_ns_fixture todos
    touch "$STUB/ss/9123" "$STUB/ss/5547"
    local cli="$H/devclone/scripts/data-ui" target out st sql feed
    sql="select 'it''s one';
select 2"
    feed="$(printf '%s\n' "$sql")"
    # --- no terminal and no FORCE: a refusal naming FORCE=1, nothing opened
    for target in books "stg:books" "itm:$ITEM_NAME" "prd:todos"; do
        : > "$STUB/psql.log"; : > "$STUB/kubectl.log"
        expect_die "set FORCE=1 to skip the confirmation" \
            env NO_TTY=1 run_cli psql "$target" -c 'select 1'
        if [[ "$target" == *:* ]]; then
            assert_not_contains "$LAST_DIE_OUTPUT" "Routing to the staging checkout" \
                "an address stays on the invoking script: $target"
        fi
        assert_eq "$(stub_count 'psql -P pager=off' "$STUB/psql.log")" "0" \
            "no host psql session opened for $target"
        assert_eq "$(stub_count 'kubectl exec' "$STUB/kubectl.log")" "0" \
            "no pod session opened for $target"
    done
    # --- the question on the terminal, the SQL on standard input: the
    # reply is read from /dev/tty and the feed reaches the session whole
    require_pty || return 0
    touch "$STUB/psql-records-stdin" "$STUB/kubectl-records-stdin"
    for target in books "stg:books" "itm:$ITEM_NAME" "prd:todos"; do
        rm -f "$STUB/psql.stdin" "$STUB/kubectl.stdin"
        : > "$STUB/psql.log"; : > "$STUB/kubectl.log"
        pty_run "$target" "$sql" "$cli" psql "$target" -c 'select 1'; st=$?
        (( st == 0 )) || fail "with the right reply typed, $target must connect (exit ${st}): ${PTY_OUTPUT:0:300}"
        assert_contains "$PTY_OUTPUT" "Type the target ('$target') to confirm: " \
            "the question names the target: $target"
        if [[ "$target" == prd:* ]]; then
            assert_eq "$(cat "$STUB/kubectl.stdin" 2>/dev/null)" "$feed" \
                "the feed reached the pod session whole: $target"
        else
            assert_eq "$(cat "$STUB/psql.stdin" 2>/dev/null)" "$feed" \
                "the feed reached the host session whole: $target"
        fi
    done
    # A wrong reply, and an end-of-file at the terminal, both abort
    # with no connection.
    : > "$STUB/psql.log"; : > "$STUB/kubectl.log"
    pty_run "nope" "$sql" "$cli" psql stg:books -c 'select 1'; st=$?
    (( st != 0 )) || fail "a wrong reply must abort"
    assert_contains "$PTY_OUTPUT" "Confirmation did not match; aborting."
    pty_run "" "$sql" "$cli" psql stg:books -c 'select 1'; st=$?
    (( st != 0 )) || fail "an end-of-file at the terminal must abort"
    assert_contains "$PTY_OUTPUT" "Confirmation did not match; aborting."
    assert_eq "$(stub_count 'psql -P pager=off' "$STUB/psql.log")" "0" "neither opened a connection"
    rm -f "$STUB/psql-records-stdin" "$STUB/kubectl-records-stdin"
    # --- FORCE=1 with no terminal: the session opens, the log names
    # the database, and nothing is asked
    for target in books "stg:books" "itm:$ITEM_NAME" "prd:todos"; do
        : > "$STUB/psql.log"; : > "$STUB/kubectl.log"
        expect_ok env FORCE=1 NO_TTY=1 run_cli psql "$target" -c 'select 1'
        assert_contains "$LAST_OK_OUTPUT" "Opening a read/write psql session on $target — " \
            "FORCE=1 names the database it opened: $target"
        assert_not_contains "$LAST_OK_OUTPUT" "to confirm" "and asks nothing: $target"
    done
    assert_eq "$(stub_count 'kubectl exec' "$STUB/kubectl.log")" "1" "the prd: target opened its pod session"
    # The prompt option: after start_psql's own options, before the
    # operator's — never the first word of the line, which is why an
    # operator's later -v of the same name wins.
    FORCE=1 NO_TTY=1 run_cli psql stg:books -c 'select 1' >/dev/null 2>&1; st=$?
    assert_eq "$st" "0" "stg:books under FORCE=1 connects"
    assert_eq "$(tail -1 "$STUB/psql.log")" \
        "psql -P pager=off -h 127.0.0.1 -p 9123 -d books -U books -v PROMPT1=stg:books=%#  -c select 1" \
        "the prompt option follows start_psql's own options"
    # --- in an item's clone: a target that is not the clone's own item
    # asks, on the clone's own script; the clone's own item does not
    expect_die "set FORCE=1 to skip the confirmation" \
        env NO_TTY=1 run_item_cli "$ITEM_NAME" psql stg:books -c 'select 1'
    assert_not_contains "$LAST_DIE_OUTPUT" "Routing to the staging checkout" \
        "an address stays on the clone's own script"
    NO_TTY=1 run_item_cli "$ITEM_NAME" psql "itm:$ITEM_NAME" -c 'select 1' \
        >"$H/own.out" 2>"$H/own.err"; st=$?
    (( st == 0 )) || fail "the clone's own item, named, asks nothing and connects (exit ${st}): $(cat "$H/own.err")"
    assert_not_contains "$(cat "$H/own.out" "$H/own.err")" "Routing to the staging checkout"
    assert_eq "$(cat "$H/own.out")" "" "standard output is psql's alone"
    assert_contains "$(cat "$H/own.err")" "Opening a read/write psql session on itm:$ITEM_NAME — " \
        "the session's line is on standard error"
    assert_eq "$(tail -1 "$STUB/psql.log")" \
        "psql -P pager=off -h 127.0.0.1 -p 5547 -d dataui -U dataui -v PROMPT1=itm:$ITEM_NAME=%#  -c select 1" \
        "it connects to the item's database"
    # --test after a target is refused before any question
    expect_die "bare 'data-ui psql --test' inside the item's clone opens it" \
        env NO_TTY=1 run_item_cli "$ITEM_NAME" psql stg:books --test -c x
    assert_not_contains "$LAST_DIE_OUTPUT" "to confirm"
    # --- what this side can resolve comes before the question
    expect_die "Unknown profile 'nosuch'" env NO_TTY=1 run_cli psql stg:nosuch -c 'select 1'
    assert_not_contains "$LAST_DIE_OUTPUT" "FORCE" "an unknown profile is refused before any question"
    expect_die "Unknown item 'simple-plan-sg_never'" env NO_TTY=1 run_cli psql itm:simple-plan-sg_never -c 'select 1'
    assert_not_contains "$LAST_DIE_OUTPUT" "FORCE" "an unknown item is refused before any question"
    # --- the no-target arms ask nothing, with neither a terminal nor
    # FORCE (the clone arm's block is in test_item_clone_dev_verbs_use_the_item)
    touch "$STUB/ss/5444"
    NO_TTY=1 run_cli psql <<< 'select 1' >"$H/bare.out" 2>&1; st=$?
    (( st == 0 )) || fail "bare psql with no terminal and no FORCE connects (exit ${st}): $(cat "$H/bare.out")"
    assert_not_contains "$(cat "$H/bare.out")" "to confirm"
    assert_eq "$(tail -1 "$STUB/psql.log")" "psql -P pager=off -h 127.0.0.1 -p 5444 -d dataui -U dataui" \
        "bare psql keeps psql's default: no prompt option"
}

test_psql_addresses_never_route() {
    # An address stays on the invoking script — before a staging clone
    # exists, after one does, and from an item's clone — while a bare
    # profile name still routes; routed, the options after the name now
    # reach psql there.
    exec </dev/null
    make_profile books 8123 demo
    item_fixture
    touch "$STUB/ss/9123" "$STUB/ss/5547"
    local line="psql -P pager=off -h 127.0.0.1 -p 9123 -d books -U books -v PROMPT1=stg:books=%#  -c select 1"
    local routed="psql -P pager=off -h 127.0.0.1 -p 9123 -d books -U books -v PROMPT1=books=%#  -c select 1"
    # Before a staging clone exists: the address connects with the
    # profile's coordinates, the bare name dies naming staging update.
    expect_ok env FORCE=1 NO_TTY=1 run_cli psql stg:books -c 'select 1'
    assert_not_contains "$LAST_OK_OUTPUT" "Routing to the staging checkout"
    assert_eq "$(tail -1 "$STUB/psql.log")" "$line"
    expect_die "run 'scripts/data-ui staging update' first" env FORCE=1 NO_TTY=1 run_cli psql books -c 'select 1'
    assert_not_contains "$LAST_DIE_OUTPUT" "to confirm" "the bare name dies at the routing, before any question"
    # With one: the address still stays, the bare name still routes,
    # and psql receives -c select 1 there.
    make_staging_clone
    expect_ok env FORCE=1 NO_TTY=1 run_cli psql stg:books -c 'select 1'
    assert_not_contains "$LAST_OK_OUTPUT" "Routing to the staging checkout"
    assert_eq "$(tail -1 "$STUB/psql.log")" "$line"
    expect_ok env FORCE=1 NO_TTY=1 run_cli psql books -c 'select 1'
    assert_contains "$LAST_OK_OUTPUT" "Routing to the staging checkout" "a bare profile name still routes"
    assert_eq "$(tail -1 "$STUB/psql.log")" "$routed" "and psql receives the options after the name there"
    # The same two from an item's clone.
    expect_ok env FORCE=1 NO_TTY=1 run_item_cli "$ITEM_NAME" psql stg:books -c 'select 1'
    assert_not_contains "$LAST_OK_OUTPUT" "Routing to the staging checkout" "the address runs on the clone's own script"
    assert_eq "$(tail -1 "$STUB/psql.log")" "$line"
    expect_ok env FORCE=1 NO_TTY=1 run_item_cli "$ITEM_NAME" psql books -c 'select 1'
    assert_contains "$LAST_OK_OUTPUT" "Routing to the staging checkout" "the profile name is routed"
    assert_eq "$(tail -1 "$STUB/psql.log")" "$routed"
}

test_psql_prd_session_runs_in_the_pod() {
    # A prd: target runs psql inside the instance's postgres pod: one
    # kubectl exec, no Secret read, no password anywhere in the
    # command, host psql never called, standard output psql's alone.
    # The resolver tells not-deployed-here from kubectl-could-not-ask.
    exec </dev/null
    make_ns_fixture todos
    local out st err="$H/work/psql-stderr" log
    : > "$STUB/kubectl.log"; : > "$STUB/psql.log"
    out=$(FORCE=1 NO_TTY=1 run_cli psql prd:todos -c 'select 1' 2>"$err"); st=$?
    (( st == 0 )) || fail "prd:todos under FORCE=1 connects (exit ${st}): $(cat "$err")"
    assert_eq "$out" "" "standard output is psql's alone"
    assert_contains "$(cat "$err")" \
        "Opening a read/write psql session on prd:todos — site $REAL_HOST, namespace dataui-todos, deployment dataui-todos-postgres." \
        "the session's line, on standard error"
    log=$(cat "$STUB/kubectl.log")
    assert_contains "$log" "get ns dataui-todos" "the namespace is the cluster's answer"
    assert_eq "$(grep -c '^kubectl exec ' "$STUB/kubectl.log")" "1" "exactly one exec"
    assert_contains "$log" "kubectl exec -i -n dataui-todos deploy/dataui-todos-postgres -- sh -c " \
        "no -t: standard input is not a terminal"
    assert_not_contains "$log" "get secret" "the host reads no Secret"
    assert_not_contains "$log" "dbpw" "and the Secret's password appears nowhere"
    assert_eq "$(cat "$STUB/psql.log")" "" "no host psql"
    assert_contains "$log" 'PGPASSWORD="$POSTGRES_PASSWORD"' "the password comes from inside the pod"
    assert_contains "$log" "exec psql"
    assert_contains "$log" "-h 127.0.0.1 -U dataui -d dataui"
    assert_contains "$log" "-v PROMPT1=prd:todos=%#  -P pager=off -h 127.0.0.1 -U dataui -d dataui -c select 1" \
        "the prompt option precedes the operator's"
    # A feed on standard input reaches the pod whole.
    touch "$STUB/kubectl-records-stdin"; rm -f "$STUB/kubectl.stdin"
    out=$(FORCE=1 NO_TTY=1 run_cli psql prd:todos <<< 'select 1
select 2' 2>"$err"); st=$?
    (( st == 0 )) || fail "a feed under FORCE=1 connects (exit ${st}): $(cat "$err")"
    assert_eq "$(cat "$STUB/kubectl.stdin")" "$(printf 'select 1\nselect 2\n')" "the feed reaches the pod whole"
    rm "$STUB/kubectl-records-stdin"
    # The status is psql's, handed back through exec.
    local n
    for n in 3 1; do
        echo "$n" > "$STUB/kubectl-exec-exit"
        FORCE=1 NO_TTY=1 run_cli psql prd:todos -c 'select 1' >/dev/null 2>&1; st=$?
        assert_eq "$st" "$n" "kubectl-exec-exit $n comes back as the verb's status"
    done
    rm "$STUB/kubectl-exec-exit"
    # Under a terminal on standard input, the exec carries -t.
    require_pty || return 0
    : > "$STUB/kubectl.log"
    pty_run "" "" env FORCE=1 "$H/devclone/scripts/data-ui" psql prd:todos -c 'select 1'; st=$?
    (( st == 0 )) || fail "prd:todos under FORCE=1 on a terminal connects (exit ${st}): ${PTY_OUTPUT:0:300}"
    assert_contains "$(cat "$STUB/kubectl.log")" "kubectl exec -i -t -n dataui-todos deploy/dataui-todos-postgres" \
        "standard input is a terminal: the exec carries -t"
    # --- the resolver's three answers
    expect_die "No deployed instance 'nope' on this site (namespace dataui-nope not found in the cluster). An app on another site is named with it: prod-2:prd:nope." \
        env FORCE=1 NO_TTY=1 run_cli psql prd:nope -c 'select 1'
    touch "$STUB/kubectl-unreachable"
    expect_die "kubectl could not ask the cluster about namespace dataui-todos: The connection to the server 127.0.0.1:6443 was refused - did you specify the right host or port?" \
        env FORCE=1 NO_TTY=1 run_cli psql prd:todos -c 'select 1'
    assert_not_contains "$LAST_DIE_OUTPUT" "No deployed instance" "a cluster that cannot be asked is not an instance that is not deployed"
    rm "$STUB/kubectl-unreachable"
    # The deploy-host guard, before the cluster is asked.
    write_site_marker evo-x2
    : > "$STUB/kubectl.log"
    expect_die "psql with a prd: target must run on prod-2 (this is evo-x2)" \
        env FORCE=1 NO_TTY=1 CLI_DEPLOY_HOST=prod-2 run_cli psql prd:todos -c 'select 1'
    assert_eq "$(cat "$STUB/kubectl.log")" "" "the host guard refuses before kubectl is asked"
}

test_psql_prd_relay_two_sites() {
    # <site>:prd:<instance> naming this site is the local arm with no
    # ssh. Naming another site, it is confirmed here and relayed to
    # that site's production clone: the identity check first, one
    # relay, FORCE=1 forwarded, no -t unless standard input is a
    # terminal, the site's status and answer passed back.
    exec </dev/null
    site_copy_fixture
    make_ns_fixture todos
    make_ns_fixture backlog
    local cli="$H/devclone/scripts/data-ui" out st log
    # --- the site naming this host: local, no ssh
    : > "$STUB/ssh.log"; : > "$STUB/kubectl.log"
    expect_ok env FORCE=1 NO_TTY=1 run_cli psql evo-x2:prd:todos -c 'select 1'
    assert_eq "$(cat "$STUB/ssh.log")" "" "a prefix naming this site makes no ssh call"
    assert_contains "$LAST_OK_OUTPUT" \
        "Opening a read/write psql session on evo-x2:prd:todos — site evo-x2, namespace dataui-todos, deployment dataui-todos-postgres."
    assert_contains "$(cat "$STUB/kubectl.log")" "kubectl exec -i -n dataui-todos deploy/dataui-todos-postgres" \
        "and execs on dataui-todos"
    # --- another site
    : > "$STUB/ssh.log"; : > "$STUB/kubectl.log"
    expect_ok env FORCE=1 NO_TTY=1 run_cli psql prod-2:prd:backlog -c 'select 1'
    assert_contains "$LAST_OK_OUTPUT" \
        "Opening a read/write psql session on prod-2:prd:backlog — site prod-2, relayed over ssh; namespace dataui-backlog, deployment dataui-backlog-postgres."
    log=$(cat "$STUB/ssh.log")
    assert_eq "$(wc -l <<< "$log")" "2" "one identity check and one relay"
    assert_contains "$log" 'snapshot\ site\ id' "the site is checked first"
    assert_contains "$log" 'psql\ prod-2:prd:backlog\ -c\ select' "then the verb runs there"
    local id_at relay_at
    id_at=$(grep -n 'snapshot\\ site\\ id' "$STUB/ssh.log" | head -1 | cut -d: -f1)
    relay_at=$(grep -n 'psql\\ prod-2:prd:backlog' "$STUB/ssh.log" | head -1 | cut -d: -f1)
    if [[ -z "$id_at" || -z "$relay_at" ]] || (( id_at >= relay_at )); then
        fail "the identity check must precede the relay (ssh.log lines ${id_at:-?} and ${relay_at:-?})"
    fi
    assert_contains "$log" 'export\ FORCE=1' "the relayed export carries FORCE=1"
    # The identity check's ssh carries -n — it is site_ssh, whose argv is
    # the whole request: standard input is the session's to carry. Without
    # it the check read the feed itself and the relay started on EOF (a
    # fed script ran nothing and exited 0, evo-x2 to prod-2, 2026-12-21).
    # The relay's ssh carries none: a feed must cross.
    assert_contains "$(sed -n "${id_at}p" "$STUB/ssh.log")" 'ssh -n\ -o\ BatchMode=yes' \
        "the identity check's ssh never reads standard input"
    assert_not_contains "$(sed -n "${relay_at}p" "$STUB/ssh.log")" 'ssh -n\ ' \
        "the relay's ssh carries the session's standard input: no -n"
    assert_not_contains "$log" "DEPLOY_HOST=" "the invoking host's DEPLOY_HOST stays home"
    assert_not_contains "$log" "STAGING_HOST=" "and so does its STAGING_HOST"
    assert_not_contains "$(sed -n "${relay_at}p" "$STUB/ssh.log")" '-t\ prod-2' \
        "no -t: standard input is not a terminal"
    assert_contains "$(cat "$STUB/kubectl.log")" "kubectl exec -i -n dataui-backlog deploy/dataui-backlog-postgres" \
        "the exec is the site's own, on dataui-backlog"
    assert_not_contains "$(cat "$STUB/kubectl.log")" "dataui-todos" "and none on a local namespace"
    # A feed lands in the pod through the relay. The ssh stub carries
    # standard input as the real client does — an ssh without -n throws
    # away what stands unread when its remote exits — so this is what
    # refuses an identity check that reads the feed: the relay then finds
    # EOF, the session runs nothing, and the verb exits 0.
    touch "$STUB/kubectl-records-stdin"; rm -f "$STUB/kubectl.stdin"
    FORCE=1 NO_TTY=1 run_cli psql prod-2:prd:backlog <<< 'select 1' >/dev/null 2>&1; st=$?
    (( st == 0 )) || fail "a feed through the relay connects (exit ${st})"
    assert_eq "$(cat "$STUB/kubectl.stdin")" "select 1" "the feed reaches the pod through the relay"
    local feed="$H/work/relay-feed.sql" i
    for (( i = 1; i <= 20000; i++ )); do echo "select ${i};"; done > "$feed"
    FORCE=1 NO_TTY=1 run_cli psql prod-2:prd:backlog < "$feed" >/dev/null 2>&1; st=$?
    (( st == 0 )) || fail "a long feed through the relay connects (exit ${st})"
    cmp -s "$STUB/kubectl.stdin" "$feed" || fail "a feed past a pipe's size must reach the pod whole: $(wc -c < "$STUB/kubectl.stdin" 2>/dev/null) bytes of $(wc -c < "$feed")"
    # A fed script that errors is the site's status, under the option the
    # docs tell scripts and agents to pass — the shape that used to come
    # back 0 with nothing run.
    echo 3 > "$STUB/kubectl-exec-exit"
    FORCE=1 NO_TTY=1 run_cli psql prod-2:prd:backlog -v ON_ERROR_STOP=1 <<< 'select 1/0' >/dev/null 2>&1; st=$?
    assert_eq "$st" "3" "a fed script's error comes back as the site's psql status"
    assert_eq "$(cat "$STUB/kubectl.stdin")" "select 1/0" "and the feed reached the session that failed"
    rm "$STUB/kubectl-exec-exit"
    rm "$STUB/kubectl-records-stdin"
    # The site's status comes back, with one line after its own answer.
    echo 3 > "$STUB/kubectl-exec-exit"
    out=$(FORCE=1 NO_TTY=1 run_cli psql prod-2:prd:backlog -c 'select 1' 2>"$H/relay.err"); st=$?
    assert_eq "$st" "3" "the site's psql status is the verb's"
    assert_eq "$out" "" "and standard output stays empty"
    assert_contains "$(cat "$H/relay.err")" \
        "psql on 'prod-2' exited 3 — the site's own answer is above. A site whose production clone predates the psql targets refuses them until its next deploy updates that clone." \
        "the hint line, on standard error"
    rm "$STUB/kubectl-exec-exit"
    # --- without FORCE and without a terminal: the one identity call,
    # then the refusal — no relay
    : > "$STUB/ssh.log"
    expect_die "set FORCE=1 to skip the confirmation" env NO_TTY=1 run_cli psql prod-2:prd:backlog -c 'select 1'
    assert_eq "$(wc -l < "$STUB/ssh.log")" "1" "the identity check, and no relay"
    assert_contains "$(cat "$STUB/ssh.log")" 'snapshot\ site\ id'
    # --- a terminal: the right reply relays exactly once, with FORCE=1
    # in the export (the operator did not type it); a wrong reply, not
    # at all; FORCE=1 typed on a terminal makes the relay's ssh carry -t
    require_pty || return 0
    : > "$STUB/ssh.log"; rm -f "$STUB/kubectl.stdin"; touch "$STUB/kubectl-records-stdin"
    pty_run "prod-2:prd:backlog" "select 1" "$cli" psql prod-2:prd:backlog -c 'select 1'; st=$?
    (( st == 0 )) || fail "with the right reply typed, the relay runs (exit ${st}): ${PTY_OUTPUT:0:300}"
    assert_contains "$PTY_OUTPUT" "Type the target ('prod-2:prd:backlog') to confirm: " "the question is asked here"
    assert_eq "$(wc -l < "$STUB/ssh.log")" "2" "one identity check and exactly one relay"
    assert_contains "$(cat "$STUB/ssh.log")" 'psql\ prod-2:prd:backlog\ -c\ select'
    assert_contains "$(sed -n '2p' "$STUB/ssh.log")" 'export\ FORCE=1' "the operator answered here: the relay sends FORCE=1"
    assert_eq "$(cat "$STUB/kubectl.stdin" 2>/dev/null)" "select 1" \
        "and the feed on standard input crossed with it: the identity check read none of it"
    rm -f "$STUB/kubectl-records-stdin"
    : > "$STUB/ssh.log"
    pty_run "nope" "select 1" "$cli" psql prod-2:prd:backlog -c 'select 1'; st=$?
    (( st != 0 )) || fail "a wrong reply must abort before the relay"
    assert_contains "$PTY_OUTPUT" "Confirmation did not match; aborting."
    assert_eq "$(wc -l < "$STUB/ssh.log")" "1" "the identity check only: nothing relayed"
    : > "$STUB/ssh.log"
    pty_run "" "" env FORCE=1 "$cli" psql prod-2:prd:backlog -c 'select 1'; st=$?
    (( st == 0 )) || fail "FORCE=1 on a terminal relays (exit ${st}): ${PTY_OUTPUT:0:300}"
    assert_eq "$(wc -l < "$STUB/ssh.log")" "2"
    assert_contains "$(sed -n '2p' "$STUB/ssh.log")" '-t\ prod-2' "standard input is a terminal: the relay's ssh carries -t"
    # --- what this side can see: an unreachable site, a stale alias
    touch "$STUB/ssh-unreachable"
    expect_die "Cannot reach 'prod-2' via ssh" env FORCE=1 NO_TTY=1 run_cli psql prod-2:prd:backlog -c 'select 1'
    rm "$STUB/ssh-unreachable"
    printf 'prod-9\n' > "$H/sites/prod-2/site"
    expect_die "Site 'prod-2' is 'prod-9' (its own marker)" env FORCE=1 NO_TTY=1 run_cli psql prod-2:prd:backlog -c 'select 1'
    printf 'prod-2\n' > "$H/sites/prod-2/site"
    # --- what it cannot: an instance the site does not hold is the far
    # side's answer — relayed once, refused there with nothing opened,
    # the plain refusal (the target already names its site), and the
    # hint line after it
    : > "$STUB/ssh.log"; : > "$STUB/kubectl.log"
    out=$(FORCE=1 NO_TTY=1 run_cli psql prod-2:prd:nope -c 'select 1' 2>"$H/residual.err"); st=$?
    (( st != 0 )) || fail "an instance the site does not hold must fail"
    assert_eq "$out" "" "and standard output stays empty"
    out=$(cat "$H/residual.err")
    assert_eq "$(wc -l < "$STUB/ssh.log")" "2" "the identity check, then relayed once"
    assert_contains "$out" "No deployed instance 'nope' on this site (namespace dataui-nope not found in the cluster)." \
        "the far side's refusal comes back, on standard error"
    assert_not_contains "$out" "An app on another site is named with it" "a prefixed target gets the plain refusal"
    assert_eq "$(stub_count 'kubectl exec' "$STUB/kubectl.log")" "0" "nothing opened there"
    assert_contains "$out" "psql on 'prod-2' exited" "and the hint line follows"
    local at_answer at_hint
    at_answer=$(grep -n "No deployed instance 'nope'" <<< "$out" | head -1 | cut -d: -f1)
    at_hint=$(grep -n "psql on 'prod-2' exited" <<< "$out" | head -1 | cut -d: -f1)
    if [[ -z "$at_answer" || -z "$at_hint" ]] || (( at_answer >= at_hint )); then
        fail "the site's answer must precede the hint line (output lines ${at_answer:-?} and ${at_hint:-?})"
    fi
    # --- on prod-2 itself: the boundary passes, nothing goes through
    # ssh, and the exec is local
    write_site_marker prod-2
    : > "$STUB/ssh.log"; : > "$STUB/kubectl.log"
    expect_ok env FORCE=1 NO_TTY=1 run_prod2 psql prod-2:prd:backlog -c 'select 1'
    assert_not_contains "$LAST_OK_OUTPUT" "production-only" "the boundary passes a prd: target"
    assert_eq "$(cat "$STUB/ssh.log")" "" "nothing goes through ssh"
    assert_contains "$(cat "$STUB/kubectl.log")" "kubectl exec -i -n dataui-backlog deploy/dataui-backlog-postgres" \
        "and the exec is local"
}

# ---------------------------------------------------------------------------
# The logs verb: an app's log, read where it is written, under psql's
# target grammar. No logs path asks anything, so these tests need
# neither NO_TTY nor pty_run: NO_TTY is opt-in per invocation
# (subject_exec), not a suite mode, and it guards the one thing a
# confirmation needs — a controlling terminal to refuse on — which
# this verb never asks for. The reader's argv is read from the stubs'
# logs (journalctl.log, kubectl.log, ssh.log), and its entries come
# through the journalctl stub's print path ($STUB/journal/<unit>,
# seeded with sd_journal_append) and the kubectl stub's logs mode
# ($STUB/kubectl-logs, $STUB/kubectl-logs-exit).
# ---------------------------------------------------------------------------

test_logs_target_grammar() {
    # The target is required; dev: is refused in the verb's own words,
    # before the parser; every other malformed shape is the parser's
    # refusal, word for word; and every refusal is local.
    : > "$STUB/journalctl.log"; : > "$STUB/kubectl.log"; : > "$STUB/ssh.log"
    local out st
    out=$(run_cli logs 2>&1); st=$?
    (( st != 0 )) || fail "bare logs is a usage error"
    assert_contains "$out" "Usage: data-ui logs <target> [reader flags...]"
    expect_die "Unknown target qualifier 'a' in 'a:b'. Known qualifiers: stg, itm, prd." \
        run_cli logs a:b -n 5
    expect_die "a site qualifies a prd: address only" run_cli logs prod-2:stg:books
    expect_die "the site comes first" run_cli logs prd:prod-2:backlog
    expect_die "empty instance name after 'prod-2:prd:'" run_cli logs prod-2:prd:
    expect_die "empty instance name after 'prd:'" run_cli logs prd:
    expect_die "empty site before the colon" run_cli logs :x
    expect_die "empty address after the site 'x:'" run_cli logs x:
    expect_die "Invalid site 'Prod-2' in 'Prod-2:prd:x'" run_cli logs Prod-2:prd:x
    expect_die "Invalid instance name '-x' in psql target 'prd:-x'" run_cli logs prd:-x
    expect_die "Invalid instance name '-x' in psql target 'prod-2:prd:-x'" run_cli logs prod-2:prd:-x
    # dev: — the verb's refusal, never the parser's
    expect_die "'logs' serves no dev: target" run_cli logs dev:todos
    assert_not_contains "$LAST_DIE_OUTPUT" "A psql target never names development" "not the parser's words"
    # ... in an item's clone too, where the parser's dev arm has a refusal of its own
    item_fixture
    expect_die "'logs' serves no dev: target" run_item_cli "$ITEM_NAME" logs dev:todos
    assert_not_contains "$LAST_DIE_OUTPUT" "A psql target never names development" "not the parser's words, in a clone"
    assert_not_contains "$LAST_DIE_OUTPUT" "dev: address names the development database" "and not the item clone's dev refusal"
    assert_eq "$(cat "$STUB/journalctl.log" "$STUB/kubectl.log" "$STUB/ssh.log")" "" \
        "every refusal is local: no journalctl, no kubectl, no ssh"
}

test_logs_bare_name_chain() {
    # A bare name resolves on this host: a host profile, then a
    # production app on this site, then an item. The arm that answers
    # says so on standard error; standard output is the reader's alone.
    exec </dev/null
    local out st err="$H/work/logs-stderr"
    : > "$STUB/journalctl.log"; : > "$STUB/kubectl.log"; : > "$STUB/ssh.log"
    # (1) a host profile
    make_profile modelbank
    sd_journal_append dataui@modelbank.service "modelbank line one" "modelbank line two"
    out=$(run_cli logs modelbank -n 5 2>"$err"); st=$?
    (( st == 0 )) || fail "logs modelbank reads the profile's log (exit ${st}): $(cat "$err")"
    assert_eq "$out" "$(printf 'modelbank line one\nmodelbank line two')" "standard output is the journal's alone"
    assert_contains "$(cat "$err")" \
        "Reading the log of modelbank — a host profile on this host: journalctl -u dataui@modelbank" \
        "the announcement names the arm, on standard error"
    assert_eq "$(tail -1 "$STUB/journalctl.log")" "journalctl -u dataui@modelbank -n 5" "the system unit, with the flags"
    assert_eq "$(cat "$STUB/kubectl.log")" "" "a profile answers before the cluster is asked"
    # (2) a production app on this site
    make_ns_fixture todos
    printf 'todos line one\ntodos line two\n' > "$STUB/kubectl-logs"
    out=$(run_cli logs todos --tail=5 2>"$err"); st=$?
    (( st == 0 )) || fail "logs todos reads the app's log (exit ${st}): $(cat "$err")"
    assert_eq "$out" "$(printf 'todos line one\ntodos line two')" "standard output is the container log's alone"
    assert_contains "$(cat "$err")" \
        "Reading the log of todos — production app on this site ($REAL_HOST): kubectl -n dataui-todos logs --container data-ui deploy/dataui-todos" \
        "the announcement names the arm"
    assert_contains "$(cat "$STUB/kubectl.log")" "get ns dataui-todos" "the cluster is asked"
    assert_contains "$(cat "$STUB/kubectl.log")" \
        "kubectl -n dataui-todos logs --container data-ui deploy/dataui-todos --tail=5" \
        "the app's deployment, its app container, the flags"
    # The order holds when two could answer: a profile of the name wins
    # and the cluster is not asked.
    : > "$STUB/kubectl.log"; : > "$STUB/journalctl.log"
    make_profile todos 8150
    expect_ok run_cli logs todos
    assert_eq "$(tail -1 "$STUB/journalctl.log")" "journalctl -u dataui@todos" "a profile of the name answers before a production app"
    assert_eq "$(cat "$STUB/kubectl.log")" "" "and the cluster is not asked"
    # (3) an item: its name is profile-shaped and no profile, and the
    # cluster answers NotFound for it
    : > "$STUB/kubectl.log"; : > "$STUB/journalctl.log"
    item_fixture
    sd_journal_append "${ITEM_UNIT}.service" "item line one" "item line two"
    out=$(run_cli logs "$ITEM_NAME" -n 20 2>"$err"); st=$?
    (( st == 0 )) || fail "logs $ITEM_NAME reads the item's log (exit ${st}): $(cat "$err")"
    assert_eq "$out" "$(printf 'item line one\nitem line two')" "standard output is the journal's alone"
    assert_contains "$(cat "$err")" \
        "Reading the log of ${ITEM_NAME} — item '${ITEM_NAME}': journalctl --user -u ${ITEM_UNIT}" \
        "the announcement names the arm"
    assert_contains "$(cat "$STUB/kubectl.log")" "get ns dataui-${ITEM_NAME}" "the cluster was asked first"
    assert_eq "$(tail -1 "$STUB/journalctl.log")" "journalctl --user -u ${ITEM_UNIT} -n 20" "the item's unit, in the owner's user journal"
    # Nothing matches — the stub's NotFound shape: the site-qualified
    # hint, in resolve_prd_namespace's own two sentences
    expect_die "No deployed instance 'nope' on this site (namespace dataui-nope not found in the cluster)." \
        run_cli logs nope
    assert_contains "$LAST_DIE_OUTPUT" "An app on another site is named with it: prod-2:prd:nope." "the hint"
    # A bare name that is no profile, no local app and no item — one
    # without the underscore — dies the same death, not the item
    # resolver's.
    expect_die "No deployed instance 'scenebook' on this site" run_cli logs scenebook
    assert_contains "$LAST_DIE_OUTPUT" "An app on another site is named with it: prod-2:prd:scenebook."
    assert_not_contains "$LAST_DIE_OUTPUT" "Invalid item" "the chain reaches \"nothing matches\", never resolve_item_folder's death"
    # kubectl cannot ask: the production step is inconclusive. The death
    # names the reason and still gives the hint, tempered — a cluster
    # that cannot be asked is not an instance that is not deployed ...
    touch "$STUB/kubectl-unreachable"
    expect_die "kubectl could not ask the cluster about namespace dataui-nope (The connection to the server 127.0.0.1:6443 was refused" \
        run_cli logs nope
    assert_contains "$LAST_DIE_OUTPUT" "prod-2:prd:nope" "the hint stands"
    assert_not_contains "$LAST_DIE_OUTPUT" "No deployed instance" "and is not read as not deployed"
    # ... and an item still answers behind it
    : > "$STUB/journalctl.log"
    expect_ok run_cli logs "$ITEM_NAME"
    assert_eq "$(tail -1 "$STUB/journalctl.log")" "journalctl --user -u ${ITEM_UNIT}" "the item arm answers behind an inconclusive production step"
    rm "$STUB/kubectl-unreachable"
    # The local-site skip: the marker and the deploy host at odds, and
    # the namespace there to be found — the cluster is not asked, and
    # the chain goes on to the item.
    make_ns_fixture "$ITEM_NAME"
    write_site_marker evo-x2
    : > "$STUB/kubectl.log"; : > "$STUB/journalctl.log"
    expect_ok env CLI_DEPLOY_HOST=prod-2 run_cli logs "$ITEM_NAME"
    assert_eq "$(cat "$STUB/kubectl.log")" "" "off the deploy host the cluster is never asked, whatever its kubeconfig would answer"
    assert_eq "$(tail -1 "$STUB/journalctl.log")" "journalctl --user -u ${ITEM_UNIT}" "the chain still answers through the item arm"
    # With nothing else to answer, the skip is a could-not-ask, its reason named
    expect_die "this host is evo-x2 and its deploy host is prod-2, so the cluster was not asked" \
        env CLI_DEPLOY_HOST=prod-2 run_cli logs scenebook
    assert_contains "$LAST_DIE_OUTPUT" "prod-2:prd:scenebook" "the hint stands, tempered"
    assert_eq "$(cat "$STUB/kubectl.log")" "" "and still the cluster was not asked"
}

test_logs_prd_local_argv() {
    # A prd: target is one kubectl logs call on the app's deployment and
    # its app container, the caller's flags after it; the announcement
    # is on standard error alone; the status is kubectl's. The
    # resolver's three answers, and the deploy-host guard.
    exec </dev/null
    make_ns_fixture todos
    local out st err="$H/work/logs-stderr" log
    : > "$STUB/kubectl.log"; : > "$STUB/ssh.log"
    printf 'todos line one\ntodos line two\n' > "$STUB/kubectl-logs"
    out=$(run_cli logs prd:todos --tail=5 --previous 2>"$err"); st=$?
    (( st == 0 )) || fail "logs prd:todos reads the app's log (exit ${st}): $(cat "$err")"
    assert_eq "$out" "$(printf 'todos line one\ntodos line two')" "standard output is the container log's alone"
    assert_contains "$(cat "$err")" \
        "Reading the log of prd:todos — production app on this site ($REAL_HOST): kubectl -n dataui-todos logs --container data-ui deploy/dataui-todos" \
        "the announcement, on standard error"
    log=$(cat "$STUB/kubectl.log")
    assert_contains "$log" "kubectl -n dataui-todos logs --container data-ui deploy/dataui-todos --tail=5 --previous" \
        "the app's deployment, its app container named, the caller's flags"
    assert_not_contains "$log" "dataui-todos-postgres" "the app's deployment, never the postgres one"
    assert_eq "$(grep -c ' logs ' "$STUB/kubectl.log")" "1" "exactly one logs call"
    assert_eq "$(cat "$STUB/ssh.log")" "" "no ssh"
    # The status is kubectl's
    echo 3 > "$STUB/kubectl-logs-exit"
    run_cli logs prd:todos >/dev/null 2>&1; st=$?
    assert_eq "$st" "3" "kubectl-logs-exit 3 comes back as the verb's status"
    rm "$STUB/kubectl-logs-exit"
    # --- the resolver's three answers
    expect_die "No deployed instance 'nope' on this site (namespace dataui-nope not found in the cluster). An app on another site is named with it: prod-2:prd:nope." \
        run_cli logs prd:nope
    touch "$STUB/kubectl-unreachable"
    expect_die "kubectl could not ask the cluster about namespace dataui-todos: The connection to the server 127.0.0.1:6443 was refused - did you specify the right host or port?" \
        run_cli logs prd:todos
    assert_not_contains "$LAST_DIE_OUTPUT" "No deployed instance" "a cluster that cannot be asked is not an instance that is not deployed"
    rm "$STUB/kubectl-unreachable"
    # The deploy-host guard, before the cluster is asked — in the verb's
    # own words
    write_site_marker evo-x2
    : > "$STUB/kubectl.log"
    expect_die "logs with a prd: target must run on prod-2 (this is evo-x2)" \
        env CLI_DEPLOY_HOST=prod-2 run_cli logs prd:todos
    assert_eq "$(cat "$STUB/kubectl.log")" "" "the host guard refuses before kubectl is asked"
    # A prefix naming this site is the local arm, with no ssh
    : > "$STUB/ssh.log"
    expect_ok env CLI_DEPLOY_HOST=evo-x2 run_cli logs evo-x2:prd:todos --tail=5
    assert_contains "$LAST_OK_OUTPUT" "Reading the log of evo-x2:prd:todos — production app on this site (evo-x2)"
    assert_eq "$(cat "$STUB/ssh.log")" "" "a prefix naming this site makes no ssh call"
}

test_logs_reader_argv() {
    # The journalctl arms: a host profile by address, and an item — one
    # reader call each, the caller's flags appended and no -f of the
    # verb's; the profile arm never runs load_profile; and the entries
    # come through.
    exec </dev/null
    make_staging_clone
    local out st err="$H/work/logs-stderr"
    : > "$STUB/journalctl.log"; : > "$STUB/kubectl.log"; : > "$STUB/systemctl.log"
    make_profile modelbank
    sd_journal_append dataui@modelbank.service "modelbank line one" "modelbank line two"
    out=$(run_cli logs stg:modelbank -n 50 2>"$err"); st=$?
    (( st == 0 )) || fail "logs stg:modelbank reads the profile's log (exit ${st}): $(cat "$err")"
    assert_eq "$out" "$(printf 'modelbank line one\nmodelbank line two')" "the entries come through"
    assert_eq "$(tail -1 "$STUB/journalctl.log")" "journalctl -u dataui@modelbank -n 50" "the system unit, with the flags"
    assert_contains "$(cat "$err")" \
        "Reading the log of stg:modelbank — host profile 'modelbank': journalctl -u dataui@modelbank"
    assert_not_contains "$(cat "$err")" "Routing to the staging checkout" "logs never routes, with a staging clone there to route to"
    # The arm's read-only property, pinned: load_profile never ran in
    # the invoking checkout. It bites because the arm runs from the
    # canonical root — DB_INIT_SQL is the relative tests/init.sql, and
    # the seed leaves that file out — where load_profile's last line
    # would have written it.
    assert_no_file "$H/devclone/tests/init.sql" "load_profile never ran in the invoking checkout"
    # The item arm: the owner's form and the member's
    item_fixture
    : > "$STUB/journalctl.log"
    sd_journal_append "${ITEM_UNIT}.service" "item line one" "item line two"
    out=$(run_item_cli "$ITEM_NAME" logs "itm:$ITEM_NAME" -n 20 2>"$err"); st=$?
    (( st == 0 )) || fail "logs itm:$ITEM_NAME reads the item's log (exit ${st}): $(cat "$err")"
    assert_eq "$out" "$(printf 'item line one\nitem line two')" "the entries come through"
    assert_eq "$(tail -1 "$STUB/journalctl.log")" "journalctl --user -u ${ITEM_UNIT} -n 20" "the owner's own manager, the flags appended"
    echo "997 997 loopuser" > "$STUB/item-owner"
    expect_ok run_cli logs "itm:$ITEM_NAME" -n 20
    assert_eq "$(tail -1 "$STUB/journalctl.log")" "journalctl --user -M loopuser@ -u ${ITEM_UNIT} -n 20" "a member reads the owner's manager, by name"
    echo "4242 4242 UNKNOWN" > "$STUB/item-owner"
    expect_ok run_cli logs "itm:$ITEM_NAME"
    assert_eq "$(tail -1 "$STUB/journalctl.log")" "journalctl --user -M 4242@ -u ${ITEM_UNIT}" "an owner without a name is called by its uid"
    rm "$STUB/item-owner"
    assert_not_contains "$(cat "$STUB/journalctl.log")" " -f" "no follow unless one was typed: a headless read returns"
    expect_ok run_cli logs "itm:$ITEM_NAME" -f -n 50
    assert_eq "$(tail -1 "$STUB/journalctl.log")" "journalctl --user -u ${ITEM_UNIT} -f -n 50" "a typed -f is the caller's"
    # The arms' deaths keep psql's shapes
    expect_die "Unknown profile 'nosuch'. Available: " run_cli logs stg:nosuch
    expect_die "Invalid profile name '-x'" run_cli logs stg:-x
    expect_die "Unknown item 'nope_x' for a logs target itm:nope_x" run_cli logs itm:nope_x
    expect_die "Invalid item 'scenebook': an item's short name is <agent-config>_<item-slug>." run_cli logs itm:scenebook
    assert_eq "$(cat "$STUB/systemctl.log")" "" "no unit is asked of anyone's manager"
    assert_eq "$(cat "$STUB/kubectl.log")" "" "and no cluster"
}

test_logs_prd_relay_two_sites() {
    # <site>:prd:<instance> naming this site is the local arm with no
    # ssh. Naming another site, it is relayed to that site's production
    # clone — the identity check first, then one relay — and nothing is
    # asked on the way: no FORCE, no terminal, no confirmation. The
    # site's answer and its status come back.
    exec </dev/null
    site_copy_fixture
    make_ns_fixture todos
    make_ns_fixture backlog
    printf 'backlog line one\nbacklog line two\n' > "$STUB/kubectl-logs"
    local out st log err="$H/work/logs-stderr"
    # --- the site naming this host: local, no ssh
    : > "$STUB/ssh.log"; : > "$STUB/kubectl.log"
    expect_ok env CLI_DEPLOY_HOST=evo-x2 run_cli logs evo-x2:prd:todos --tail=5
    assert_eq "$(cat "$STUB/ssh.log")" "" "a prefix naming this site makes no ssh call"
    assert_contains "$(cat "$STUB/kubectl.log")" "kubectl -n dataui-todos logs --container data-ui deploy/dataui-todos --tail=5" \
        "and reads dataui-todos here"
    # --- another site
    : > "$STUB/ssh.log"; : > "$STUB/kubectl.log"
    out=$(run_cli logs prod-2:prd:backlog --tail=5 2>"$err"); st=$?
    (( st == 0 )) || fail "the relay reads the site's log (exit ${st}): $(cat "$err")"
    assert_eq "$out" "$(printf 'backlog line one\nbacklog line two')" "through a pipe, standard output is the reader's alone"
    assert_contains "$(cat "$err")" \
        "Reading the log of prod-2:prd:backlog — production app on site prod-2, relayed over ssh (namespace dataui-backlog, deployment dataui-backlog)" \
        "the announcement, on standard error"
    log=$(cat "$STUB/ssh.log")
    assert_eq "$(wc -l <<< "$log")" "2" "one identity check and one relay"
    assert_contains "$log" 'snapshot\ site\ id' "the site is checked first"
    assert_contains "$log" 'logs\ prod-2:prd:backlog\ --tail=5' "then the verb runs there: the site-qualified target, the flags"
    local id_at relay_at
    id_at=$(grep -n 'snapshot\\ site\\ id' "$STUB/ssh.log" | head -1 | cut -d: -f1)
    relay_at=$(grep -n 'logs\\ prod-2:prd:backlog' "$STUB/ssh.log" | head -1 | cut -d: -f1)
    if [[ -z "$id_at" || -z "$relay_at" ]] || (( id_at >= relay_at )); then
        fail "the identity check must precede the relay (ssh.log lines ${id_at:-?} and ${relay_at:-?})"
    fi
    assert_not_contains "$(sed -n "${relay_at}p" "$STUB/ssh.log")" '-t\ prod-2' \
        "no -t: standard input is not a terminal"
    assert_contains "$(cat "$STUB/kubectl.log")" "kubectl -n dataui-backlog logs --container data-ui deploy/dataui-backlog --tail=5" \
        "the reader is the site's own, on dataui-backlog"
    assert_not_contains "$(cat "$STUB/kubectl.log")" "dataui-todos" "and none on a local namespace"
    # A non-zero remote exit: the caveat line, and the site's status
    echo 3 > "$STUB/kubectl-logs-exit"
    out=$(run_cli logs prod-2:prd:backlog --tail=5 2>"$err"); st=$?
    assert_eq "$st" "3" "the site's reader status is the verb's"
    assert_contains "$(cat "$err")" \
        "logs on 'prod-2' exited 3 — the site's own answer is above. A site whose production clone predates the logs verb refuses it until its next deploy updates that clone." \
        "the caveat, on standard error"
    rm "$STUB/kubectl-logs-exit"
    # --- what this side can see: an unreachable site, a stale alias
    touch "$STUB/ssh-unreachable"
    expect_die "Cannot reach 'prod-2' via ssh" run_cli logs prod-2:prd:backlog
    rm "$STUB/ssh-unreachable"
    printf 'prod-9\n' > "$H/sites/prod-2/site"
    expect_die "Site 'prod-2' is 'prod-9' (its own marker)" run_cli logs prod-2:prd:backlog
    printf 'prod-2\n' > "$H/sites/prod-2/site"
    # --- what it cannot: an instance the site does not hold is the far
    # side's answer — relayed once, refused there with the plain
    # refusal (the target already names its site), the hint line after
    : > "$STUB/ssh.log"
    out=$(run_cli logs prod-2:prd:nope 2>"$H/residual.err"); st=$?
    (( st != 0 )) || fail "an instance the site does not hold must fail"
    assert_eq "$out" "" "and standard output stays empty"
    out=$(cat "$H/residual.err")
    assert_eq "$(wc -l < "$STUB/ssh.log")" "2" "the identity check, then relayed once"
    assert_contains "$out" "No deployed instance 'nope' on this site (namespace dataui-nope not found in the cluster)." \
        "the far side's refusal comes back, on standard error"
    assert_not_contains "$out" "An app on another site is named with it" "a prefixed target gets the plain refusal"
    assert_contains "$out" "logs on 'prod-2' exited" "and the hint line follows"
    # --- on prod-2 itself: the boundary passes, nothing goes through
    # ssh, and the reader is local
    write_site_marker prod-2
    : > "$STUB/ssh.log"; : > "$STUB/kubectl.log"
    expect_ok run_prod2 logs prod-2:prd:backlog --tail=5
    assert_not_contains "$LAST_OK_OUTPUT" "production-only" "the boundary passes a prd: target"
    assert_eq "$(cat "$STUB/ssh.log")" "" "nothing goes through ssh"
    assert_contains "$(cat "$STUB/kubectl.log")" "kubectl -n dataui-backlog logs --container data-ui deploy/dataui-backlog --tail=5" \
        "and the reader is local"
}

test_logs_boundary_prod2() {
    # On a production-only site the boundary takes logs as it takes
    # psql: production work is the site's own, everything else is an
    # evo-x2 verb. A bare profile name, stg:, itm: and dev: die at the
    # boundary; evo-x2:prd:<instance> dies with the site rule, in the
    # verb's own words; prd:* and another production site's *:prd:*
    # pass. A bare `logs` is not among them: the empty operand passes
    # to the usage error, as psql's does.
    make_staging_clone
    write_site_marker prod-2
    make_ns_fixture todos
    printf 'todos line one\n' > "$STUB/kubectl-logs"
    local out st shape
    for shape in "logs books" "logs stg:books" "logs itm:x" "logs dev:books"; do
        : > "$STUB/kubectl.log"; : > "$STUB/ssh.log"; : > "$STUB/journalctl.log"
        out=$(run_prod2 $shape 2>&1); st=$?
        (( st != 0 )) || fail "production-only must refuse: ${shape}"
        assert_contains "$out" "is an evo-x2 verb" "refusal message for: ${shape}"
        assert_eq "$(cat "$STUB/kubectl.log" "$STUB/ssh.log" "$STUB/journalctl.log" | wc -l)" "0" \
            "no reader and no ssh for: ${shape}"
    done
    : > "$STUB/ssh.log"
    out=$(run_prod2 logs evo-x2:prd:scenebook 2>&1); st=$?
    (( st != 0 )) || fail "a logs target naming evo-x2 must be refused here"
    assert_contains "$out" "never with evo-x2" "the site rule's message"
    assert_contains "$out" "logs on 'evo-x2:prd:<instance>' is refused here" "in the verb's own words"
    assert_eq "$(cat "$STUB/ssh.log" | wc -l)" "0" "no ssh"
    out=$(run_prod2 logs 2>&1); st=$?
    (( st != 0 )) || fail "bare logs is a usage error here too"
    assert_not_contains "$out" "production-only" "the boundary lets an empty operand through"
    assert_contains "$out" "Usage: data-ui logs <target> [reader flags...]" "to the usage error"
    # prd:* passes — the site's own work — and reads locally
    : > "$STUB/ssh.log"; : > "$STUB/kubectl.log"
    for shape in "prd:todos" "prod-2:prd:todos"; do
        out=$(run_prod2 logs "$shape" --tail=5 2>"$H/work/prod2-stderr"); st=$?
        (( st == 0 )) || fail "logs $shape runs on prod-2 (exit ${st}): $(cat "$H/work/prod2-stderr")"
        assert_not_contains "$(cat "$H/work/prod2-stderr")" "production-only" "a logs $shape target passes the boundary"
        assert_eq "$out" "todos line one" "and reads the site's own app"
        assert_contains "$(cat "$H/work/prod2-stderr")" "production app on this site (prod-2)"
    done
    assert_eq "$(cat "$STUB/ssh.log")" "" "a prefix naming this site makes no ssh call"
    assert_contains "$(cat "$STUB/kubectl.log")" "kubectl -n dataui-todos logs --container data-ui deploy/dataui-todos --tail=5"
    # Another production site passes too, and dies inside the verb (no
    # such site here) — never on the boundary.
    export STUB_NO_SSH_EXEC=1
    out=$(run_prod2 logs prod-3:prd:todos 2>&1); st=$?
    (( st != 0 )) || fail "a site that does not answer must fail"
    assert_not_contains "$out" "production-only" "another production site is not refused at the boundary"
    assert_contains "$out" "did not answer the site protocol" "it dies inside the verb (no such site here)"
    unset STUB_NO_SSH_EXEC
}

# ---------------------------------------------------------------------------
# Cross-site snapshot verbs: a <site>: prefix on a snapshot name. The
# second site is the ssh stub's (STUB_REMOTE_SITES): a root with a pool
# and a marker of its own, played for every ssh to that site. Needles
# against ssh.log are %q-escaped, as the swank tests' are.
# ---------------------------------------------------------------------------

site_copy_fixture() { # the two-site world the snapshot site tests run in
    # The local sandbox is evo-x2 by its marker (never the host's
    # name), a production clone stands for the launcher rule, and
    # prod-2 is a simulated second site with a pool of its own.
    write_site_marker evo-x2
    git -C "$H" clone -q -o public "$H/public.git" repos/production
    make_remote_site "$H/sites/prod-2" prod-2
    export STUB_REMOTE_SITES="$H/sites"
}

pool_temps() { # pool_temps DIR... — how many .tmp-* temps the pools hold
    local d n=0
    for d in "$@"; do
        n=$(( n + $(ls -A "$d" 2>/dev/null | grep -c '^\.tmp-') ))
    done
    echo "$n"
}

site_triple() { # site_triple DIR NAME — a hand-made triple in a pool
    printf 'dump-%s\n' "$2" > "$1/$2.dump"
    printf 'files-%s\n' "$2" > "$1/$2.files.tar.gz"
    printf 'model=todos\nsource-address=prd:todos\ntimestamp=2026-12-01T00:00:00Z\n' > "$1/$2.meta"
}

test_snapshot_site_grammar_and_local_prefix() {
    # The site-prefix grammar: every malformed shape dies with its own
    # message before any ssh or scp, and a prefix naming this site (or
    # none) is this site's pool — no ssh at all.
    local P="$H/state/snapshots"
    mkdir -p "$P"
    write_site_marker evo-x2
    : > "$STUB/ssh.log"; : > "$STUB/scp.log"
    expect_die "snapshot list lists a whole pool: 'snapshot list [<site>:]' takes no snapshot name" \
        run_cli snapshot list prod-2
    expect_die "Invalid snapshot 'a:b:c': extra colon" run_cli snapshot copy a:b:c x
    expect_die "Invalid snapshot ':x': empty site before the colon" run_cli snapshot copy :x y
    expect_die "Invalid site 'Prod-2' in 'Prod-2:x'" run_cli snapshot copy Prod-2:x y
    expect_die "Invalid snapshot 'prod-2:': empty snapshot name" run_cli snapshot copy prod-2: y
    expect_die "Invalid snapshot name '-bad'" run_cli snapshot copy prod-2:-bad y
    expect_die "takes no snapshot name" run_cli snapshot list prod-2:x
    expect_die "snapshot restore takes a local snapshot name: 'prod-2:x' carries a site prefix" \
        run_cli snapshot restore prod-2:x dev:todos
    expect_die "snapshot drop is site-local and takes no site prefix" run_cli snapshot drop prod-2:x
    assert_eq "$(cat "$STUB/ssh.log" "$STUB/scp.log" | wc -l)" "0" \
        "every grammar refusal is local: no ssh, no scp"
    assert_no_file "$P/x.dump" "nothing written under a malformed name"
    assert_no_file "$P/y.dump" "nothing written over a malformed name"
    # A prefix naming this site is no prefix: the in-pool copy, its
    # .meta without copied-from-site, and the plain listing.
    echo dump-a > "$P/a.dump"
    printf 'model=todos\n' > "$P/a.meta"
    expect_ok run_cli snapshot copy evo-x2:a b
    cmp -s "$P/a.dump" "$P/b.dump" || fail "a local-prefixed copy must land the same bytes"
    assert_eq "$(cat "$P/b.meta")" "$(printf 'model=todos\ncopied-from=a')" \
        "one site's pool: no copied-from-site"
    expect_ok run_cli snapshot list evo-x2:
    local prefixed="$LAST_OK_OUTPUT"
    expect_ok run_cli snapshot list
    assert_eq "$prefixed" "$LAST_OK_OUTPUT" "a local site prefix lists what no prefix lists"
    assert_contains "$LAST_OK_OUTPUT" "Snapshots in $P:" "today's header"
    assert_eq "$(grep -cE '^  [ab]  ' <<< "$LAST_OK_OUTPUT")" "2" "today's rows: both names"
    assert_eq "$(cat "$STUB/ssh.log" "$STUB/scp.log" | wc -l)" "0" \
        "a local site prefix makes zero ssh calls"
}

test_snapshot_site_list_and_save_relay() {
    # list <site>: relays a site's whole pool; save <site>:<name>
    # <address> saves on the site that owns the pool, so a prd:
    # address resolves where its namespace lives. The relay is the
    # forwarder's, minus the two host pins: the harness exports both,
    # and neither may cross. (On the kubectl stub the dump lands
    # empty: the assertion is the files and the .meta keys.)
    site_copy_fixture
    local R="$H/sites/prod-2/snapshots" P="$H/state/snapshots"
    echo dump-remote-only > "$R/remote-only.dump"
    local out
    out=$(run_cli snapshot list prod-2: 2>&1) || fail "list prod-2: failed: $out"
    assert_contains "$out" "Snapshots on 'prod-2':" "the header names the site"
    assert_contains "$out" "remote-only" "a name only the remote pool holds"
    assert_no_file "$P/remote-only.dump" "listing copies nothing"
    make_ns_fixture todos
    : > "$STUB/ssh.log"
    expect_ok run_cli snapshot save prod-2:keep-x prd:todos
    assert_file "$R/keep-x.dump" "the dump lands in the remote pool"
    assert_file "$R/keep-x.meta" "and its .meta"
    assert_contains "$(cat "$R/keep-x.meta")" "model=todos" "the .meta carries the model"
    assert_contains "$(cat "$R/keep-x.meta")" "source-address=prd:todos" "and the address"
    assert_no_file "$P/keep-x.dump" "nothing lands in the local pool"
    local log id_at save_at
    log=$(cat "$STUB/ssh.log")
    assert_contains "$log" 'snapshot\ site\ id' "the site is checked before the relay"
    assert_contains "$log" 'snapshot\ save\ keep-x\ prd:todos' "and the save runs there"
    id_at=$(grep -n 'snapshot\\ site\\ id' "$STUB/ssh.log" | head -1 | cut -d: -f1)
    save_at=$(grep -n 'snapshot\\ save\\ keep-x' "$STUB/ssh.log" | head -1 | cut -d: -f1)
    if [[ -z "$id_at" || -z "$save_at" ]] || (( id_at >= save_at )); then
        fail "the identity check must precede the relay (ssh.log lines ${id_at:-?} and ${save_at:-?})"
    fi
    assert_not_contains "$log" "DEPLOY_HOST=" "the invoking host's DEPLOY_HOST stays home"
    assert_not_contains "$log" "STAGING_HOST=" "and so does its STAGING_HOST"
    # Every ssh here is site_ssh's, and none of them reads standard input:
    # the argv is the whole request. (The psql relay is the one cross-site
    # call that carries a feed, on its own ssh.) A feed on this side's
    # standard input is whole after the verb.
    assert_eq "$(grep -c '^ssh -n\\ -o\\ BatchMode=yes' "$STUB/ssh.log")" "$(wc -l < "$STUB/ssh.log")" \
        "every site protocol ssh carries -n"
    out=$({ run_cli snapshot list prod-2: >/dev/null 2>&1 && cat; } <<< 'still here')
    assert_eq "$out" "still here" "a site verb leaves the invoking side's standard input whole"
}

test_snapshot_site_copy_pull() {
    # copy prod-2:<name> <name> — a pull: the triple verified file by
    # file against the source site's own digests, identical bytes here,
    # provenance added, the source untouched, the restore line printed,
    # no temp left in either pool.
    site_copy_fixture
    local R="$H/sites/prod-2/snapshots" P="$H/state/snapshots"
    mkdir -p "$P"
    site_triple "$R" keep-1
    local before; before=$(cd "$R" && sha256sum keep-1.*)
    : > "$STUB/scp.log"
    expect_ok run_cli snapshot copy prod-2:keep-1 keep-1
    assert_contains "$LAST_OK_OUTPUT" "Copied snapshot 'prod-2:keep-1' → 'keep-1':" "the operands as typed"
    cmp -s "$R/keep-1.dump" "$P/keep-1.dump" || fail "the pulled dump must be identical"
    cmp -s "$R/keep-1.files.tar.gz" "$P/keep-1.files.tar.gz" || fail "the pulled tar must be identical"
    assert_eq "$(cat "$P/keep-1.meta")" \
        "$(printf 'model=todos\nsource-address=prd:todos\ntimestamp=2026-12-01T00:00:00Z\ncopied-from=keep-1\ncopied-from-site=prod-2')" \
        "the source .meta plus the hop and the site it came from"
    assert_eq "$(cd "$R" && sha256sum keep-1.*)" "$before" "the source is untouched"
    local scp_log kind
    scp_log=$(cat "$STUB/scp.log")
    assert_eq "$(wc -l <<< "$scp_log")" "3" "one scp per file of the triple"
    for kind in dump files.tar.gz meta; do
        assert_contains "$scp_log" "scp prod-2:$R/keep-1.$kind $P/.tmp-" \
            "the $kind came from prod-2's pool into a temp here"
    done
    assert_contains "$LAST_OK_OUTPUT" "restore it with: data-ui snapshot restore keep-1 <dst-address>" \
        "the restore line"
    assert_eq "$(pool_temps "$P" "$R")" "0" "no temp in either pool"
    # A DB-only source lands DB-only.
    echo dump-db-only > "$R/db-only.dump"
    expect_ok run_cli snapshot copy prod-2:db-only db-only
    cmp -s "$R/db-only.dump" "$P/db-only.dump" || fail "the DB-only dump must be identical"
    assert_no_file "$P/db-only.meta"
    assert_no_file "$P/db-only.files.tar.gz"
    # A retarget: the model replaced, the old one recorded.
    expect_ok run_cli snapshot copy prod-2:keep-1 seed todos-hannah
    assert_contains "$(cat "$P/seed.meta")" "model=todos-hannah"
    assert_contains "$(cat "$P/seed.meta")" "copied-model-from=todos"
    assert_contains "$(cat "$P/seed.meta")" "copied-from-site=prod-2"
    # An existing local destination is refused with nothing transferred;
    # FORCE=1 overwrites it.
    echo old > "$P/taken.dump"
    local n; n=$(wc -l < "$STUB/scp.log")
    expect_die "already exists; FORCE=1" run_cli snapshot copy prod-2:keep-1 taken
    assert_eq "$(cat "$P/taken.dump")" "old" "the refusal wrote nothing"
    assert_eq "$(wc -l < "$STUB/scp.log")" "$n" "the refusal came before any scp"
    expect_ok env FORCE=1 run_cli snapshot copy prod-2:keep-1 taken
    cmp -s "$R/keep-1.dump" "$P/taken.dump" || fail "FORCE=1 must land the pulled dump"
    assert_file "$P/taken.meta"
    assert_eq "$(pool_temps "$P" "$R")" "0" "still no temp in either pool"
}

test_snapshot_site_copy_push() {
    # copy <name> prod-2:<name> — a push: the site stages temps, scp
    # fills them, and the site verifies every file before anything
    # moves; the .meta built here records copied-from-site=evo-x2.
    site_copy_fixture
    local R="$H/sites/prod-2/snapshots" P="$H/state/snapshots"
    mkdir -p "$P"
    site_triple "$P" keep-1
    local before; before=$(cd "$P" && sha256sum keep-1.*)
    : > "$STUB/ssh.log"; : > "$STUB/scp.log"
    expect_ok run_cli snapshot copy keep-1 prod-2:keep-1
    cmp -s "$P/keep-1.dump" "$R/keep-1.dump" || fail "the pushed dump must be identical"
    cmp -s "$P/keep-1.files.tar.gz" "$R/keep-1.files.tar.gz" || fail "the pushed tar must be identical"
    assert_eq "$(cat "$R/keep-1.meta")" \
        "$(printf 'model=todos\nsource-address=prd:todos\ntimestamp=2026-12-01T00:00:00Z\ncopied-from=keep-1\ncopied-from-site=evo-x2')" \
        "the source .meta plus the hop and this site's name"
    local log stage_at commit_at
    log=$(cat "$STUB/ssh.log")
    assert_contains "$log" 'snapshot\ site\ stage\ keep-1\ dump\ files.tar.gz\ meta' "the three files staged"
    assert_contains "$log" 'snapshot\ site\ commit\ keep-1' "then committed"
    stage_at=$(grep -n 'snapshot\\ site\\ stage' "$STUB/ssh.log" | head -1 | cut -d: -f1)
    commit_at=$(grep -n 'snapshot\\ site\\ commit' "$STUB/ssh.log" | head -1 | cut -d: -f1)
    if [[ -z "$stage_at" || -z "$commit_at" ]] || (( stage_at >= commit_at )); then
        fail "stage must precede commit (ssh.log lines ${stage_at:-?} and ${commit_at:-?})"
    fi
    assert_contains "$LAST_OK_OUTPUT" "Copied snapshot 'keep-1' → 'prod-2:keep-1':" "the operands as typed"
    assert_contains "$LAST_OK_OUTPUT" "  prod-2:$R/keep-1.dump" "the landed paths name the site"
    assert_contains "$LAST_OK_OUTPUT" "restore it with: data-ui snapshot restore keep-1 <dst-address>" \
        "the restore line"
    assert_eq "$(cd "$P" && sha256sum keep-1.*)" "$before" "the local source is untouched"
    assert_eq "$(pool_temps "$P" "$R")" "0" "no temp in either pool"
    # An existing remote destination is refused by stage, before any
    # scp; FORCE=1 overwrites it.
    : > "$STUB/ssh.log"
    local n; n=$(wc -l < "$STUB/scp.log")
    expect_die "already exists; FORCE=1" run_cli snapshot copy keep-1 prod-2:keep-1
    assert_eq "$(wc -l < "$STUB/scp.log")" "$n" "stage refuses before any scp"
    assert_not_contains "$(cat "$STUB/ssh.log")" 'snapshot\ site\ commit' "and nothing is asked to commit"
    echo changed > "$P/keep-1.dump"
    expect_ok env FORCE=1 run_cli snapshot copy keep-1 prod-2:keep-1
    cmp -s "$P/keep-1.dump" "$R/keep-1.dump" || fail "FORCE=1 must land the new dump"
    # A forced push of a DB-only source drops the remote stale tar and .meta.
    echo dump-db-only > "$P/db-only.dump"
    expect_ok env FORCE=1 run_cli snapshot copy db-only prod-2:keep-1
    assert_eq "$(cat "$R/keep-1.dump")" "dump-db-only"
    assert_no_file "$R/keep-1.files.tar.gz" "the stale tar is dropped"
    assert_no_file "$R/keep-1.meta" "and the stale .meta"
    assert_contains "$LAST_OK_OUTPUT" "(no .meta: source 'db-only' has none)"
    assert_eq "$(pool_temps "$P" "$R")" "0" "still no temp in either pool"
}

test_snapshot_site_copy_verification_and_cleanup() {
    # The transport's checks and its cleanup: a byte flipped in flight
    # fails the hash check on a pull and on a push, with nothing landed
    # and no temp anywhere; a failed scp aborts the remote stage; a
    # site that is not the one named, cannot be reached, or predates
    # the verbs is refused by name before any transfer.
    site_copy_fixture
    local R="$H/sites/prod-2/snapshots" P="$H/state/snapshots"
    mkdir -p "$P"
    site_triple "$R" keep-1
    site_triple "$P" local-1
    # A flipped byte on a pull: the size holds, the sha256 does not.
    touch "$STUB/scp-flip"
    expect_die "failed verification after transfer" run_cli snapshot copy prod-2:keep-1 flipped-local
    assert_no_file "$P/flipped-local.dump" "nothing landed locally"
    assert_eq "$(pool_temps "$P" "$R")" "0" "no temp in either pool"
    # A flipped byte on a push: the site's commit refuses it.
    expect_die "failed verification after transfer" run_cli snapshot copy local-1 prod-2:flipped-remote
    assert_no_file "$R/flipped-remote.dump" "nothing landed on the site"
    assert_eq "$(pool_temps "$P" "$R")" "0" "no temp in either pool"
    assert_file "$P/local-1.dump" "the local source stands"
    rm -f "$STUB/scp-flip"
    # A failed scp on a push: the staged temps go back by abort.
    touch "$STUB/scp-fails"
    : > "$STUB/ssh.log"
    expect_die "transfer of 'failed-push.dump' to 'prod-2' failed; nothing written" \
        run_cli snapshot copy local-1 prod-2:failed-push
    assert_contains "$(cat "$STUB/ssh.log")" 'snapshot\ site\ abort' "the stage was aborted"
    assert_no_file "$R/failed-push.dump" "nothing landed on the site"
    assert_eq "$(pool_temps "$P" "$R")" "0" "no remote temp left"
    rm -f "$STUB/scp-fails"
    # The remote marker names another site: a stale alias, refused.
    printf 'prod-3\n' > "$H/sites/prod-2/site"
    : > "$STUB/scp.log"
    expect_die "Site 'prod-2' is 'prod-3' (its own marker)" run_cli snapshot copy prod-2:keep-1 x
    assert_eq "$(cat "$STUB/scp.log" | wc -l)" "0" "nothing transferred"
    printf 'prod-2\n' > "$H/sites/prod-2/site"
    # Unreachable: ssh's own message (255), the prod-2 hint only for prod-2.
    touch "$STUB/ssh-unreachable"
    expect_die "Cannot reach 'prod-2' via ssh" run_cli snapshot copy prod-2:keep-1 x
    assert_contains "$LAST_DIE_OUTPUT" "run 'ops/prod-2-aws.sh ssh-allow'" "the prod-2 hint"
    expect_die "Cannot reach 'site-b' via ssh" run_cli snapshot copy site-b:keep-1 x
    assert_not_contains "$LAST_DIE_OUTPUT" "ssh-allow" "no hint for any other site"
    assert_eq "$(cat "$STUB/scp.log" | wc -l)" "0" "nothing transferred"
    rm -f "$STUB/ssh-unreachable"
    # No answer at all, and a production clone predating the verbs.
    export STUB_NO_SSH_EXEC=1
    expect_die "did not answer the site protocol" run_cli snapshot copy prod-2:keep-1 x
    unset STUB_NO_SSH_EXEC
    cat > "$H/repos/production/scripts/data-ui" <<'EOF'
#!/bin/bash
echo "Usage: data-ui {command}" >&2
exit 1
EOF
    expect_die "did not answer the site protocol" run_cli snapshot copy prod-2:keep-1 x
    assert_eq "$(cat "$STUB/scp.log" | wc -l)" "0" "nothing transferred"
    assert_eq "$(pool_temps "$P" "$R")" "0" "no temp in either pool"
}

test_snapshot_site_copy_relay_two_remotes() {
    # Both names on one other site: the in-pool copy, run there (one
    # identity check, one relayed verb, nothing through this host). Two
    # other sites: a relay through this host — fetch, verify, deliver,
    # remove — with the provenance of the source's site.
    site_copy_fixture
    make_remote_site "$H/sites/site-b" site-b
    local R="$H/sites/prod-2/snapshots" B="$H/sites/site-b/snapshots" P="$H/state/snapshots"
    mkdir -p "$P"
    echo dump-a > "$R/a.dump"
    printf 'model=todos\n' > "$R/a.meta"
    : > "$STUB/ssh.log"; : > "$STUB/scp.log"
    expect_ok run_cli snapshot copy prod-2:a prod-2:b
    assert_contains "$LAST_OK_OUTPUT" "Not on 'prod-2'; copying there."
    cmp -s "$R/a.dump" "$R/b.dump" || fail "the copy there must land the same bytes"
    assert_eq "$(cat "$R/b.meta")" "$(printf 'model=todos\ncopied-from=a')" "an in-pool copy there: no site key"
    assert_eq "$(wc -l < "$STUB/ssh.log")" "2" "one identity check and one relayed copy"
    assert_contains "$(cat "$STUB/ssh.log")" 'snapshot\ copy\ a\ b' "the relayed in-pool copy"
    assert_eq "$(cat "$STUB/scp.log" | wc -l)" "0" "nothing travels through this host"
    # Two other sites.
    : > "$STUB/ssh.log"; : > "$STUB/scp.log"
    expect_ok run_cli snapshot copy prod-2:a site-b:b
    cmp -s "$R/a.dump" "$B/b.dump" || fail "the relayed dump must be identical"
    assert_eq "$(cat "$B/b.meta")" "$(printf 'model=todos\ncopied-from=a\ncopied-from-site=prod-2')" \
        "the provenance names the site the data came from"
    assert_no_file "$P/b.dump" "nothing in the local pool"
    assert_contains "$LAST_OK_OUTPUT" "Copied snapshot 'prod-2:a' → 'site-b:b':"
    local log
    log=$(cat "$STUB/ssh.log")
    assert_contains "$log" 'prod-2\ bash\ -c' "prod-2 is reached"
    assert_contains "$log" 'site-b\ bash\ -c' "and so is site-b"
    assert_eq "$(grep -c 'snapshot\\ site\\ id' "$STUB/ssh.log")" "2" "each site's identity is checked"
    assert_eq "$(grep -c 'snapshot\\ site\\ stat' "$STUB/ssh.log")" "1" "the source is read once"
    assert_eq "$(grep -c 'snapshot\\ site\\ stage' "$STUB/ssh.log")" "1" "the destination is staged once"
    # Two files, each fetched from prod-2 and delivered to site-b.
    assert_eq "$(cat "$STUB/scp.log" | wc -l)" "4" "the dump and the .meta travel through this host, both ways"
    local scp_log kind
    scp_log=$(cat "$STUB/scp.log")
    for kind in dump meta; do
        assert_contains "$scp_log" "scp prod-2:$R/a.$kind $P/.tmp-" "the $kind is fetched from prod-2 into a temp here"
    done
    assert_eq "$(grep -c "^scp $P/\.tmp-.* site-b:" "$STUB/scp.log")" "2" "and each is delivered to site-b from a temp here"
    assert_eq "$(pool_temps "$P" "$R" "$B")" "0" "no temp anywhere"
}

# ---------------------------------------------------------------------------
# Item environments: an app of its own for each backlog item's clone under
# DATA_UI_DRIVER_ROOT (the planning driver's folders). The clone's own
# script is the launcher; run/item_cli runs it from inside the clone.
# ---------------------------------------------------------------------------

item_fixture() { # the standard item for a test: an item with its settings file
    make_item simple-plan-sg_fix-eq
    ITEM_NAME="simple-plan-sg_fix-eq"
    ITEM_UNIT="dataui-item@${ITEM_NAME}"
    ITEM_FOLDER="$(item_folder simple-plan-sg fix-eq)"
    ITEM_REPO="$ITEM_FOLDER/repo"
    ITEM_ENV="$ITEM_FOLDER/run/profile.env"
}

test_item_ports_profile_create_skips_item_ports() {
    make_staging_clone
    # An item's settings file holding the six ports the profile
    # allocator would otherwise take first, and a profile holding the
    # next three: a new profile must land past both. The item's app is
    # down (nothing listens), so only its file speaks for it.
    make_item simple-plan-sg_fix-eq 8083 4012 5447
    local env="$H/driver/simple-plan-sg/fix-eq/run/profile.env"
    assert_eq "$(item_env_value "$env" TEST_HTTP_PORT)" "8084"
    assert_eq "$(item_env_value "$env" TEST_SWANK_PORT)" "4013"
    assert_eq "$(item_env_value "$env" TEST_DB_PORT)" "5448"
    mkdir -p "$H/state/profiles/books"
    printf 'HTTP_PORT=8085\nSWANK_PORT=4014\nDB_PORT=5449\nMODEL_NAME=todos\n' \
        > "$H/state/profiles/books/profile.env"
    expect_ok run_cli profile create todos proof-probe
    assert_contains "$LAST_OK_OUTPUT" "Routing to the staging checkout" \
        "the allocator that must see the item's claim is staging's script"
    local probe="$H/state/profiles/proof-probe/profile.env"
    assert_eq "$(item_env_value "$probe" HTTP_PORT)" "8086" "past the item's two HTTP ports and the profile's"
    assert_eq "$(item_env_value "$probe" SWANK_PORT)" "4015" "past the item's two Swank ports and the profile's"
    assert_eq "$(item_env_value "$probe" DB_PORT)" "5450" "past the item's two DB ports and the profile's"
}

test_item_create_allocates_and_writes_once() {
    # (One local a statement: bash expands every word of a `local`
    # before any of its assignments, so a later word cannot read an
    # earlier one.)
    local config="simple-plan-sg" slug="fix-eq"
    local name="${config}_${slug}"
    local folder env out st key v before
    make_item_folder "$config" "$slug"
    folder="$(item_folder "$config" "$slug")"
    env="${folder}/run/profile.env"
    # a listener on the first item HTTP base, and a profile's claim on
    # the first Swank base
    touch "$STUB/ss/8183"
    mkdir -p "$H/state/profiles/hog"
    printf 'HTTP_PORT=8083\nSWANK_PORT=4112\nDB_PORT=8100\nMODEL_NAME=todos\n' \
        > "$H/state/profiles/hog/profile.env"
    : > "$STUB/systemctl.log"; : > "$STUB/docker.log"
    out=$(run_cli item create "$folder" 2>&1); st=$?
    (( st == 0 )) || fail "item create failed: $out"
    assert_file "$env"
    assert_eq "$(stat -c %a "$env")" "640" \
        "the settings file is mode 640: the owner's group reads it (the member who reviews, and the port allocator), nobody else"
    assert_eq "$(stat -c %a "$folder/pgdata")" "700"
    assert_eq "$(stat -c %a "$folder/pgdata-test")" "700"
    assert_dir "$folder/run/files"; assert_dir "$folder/run/temp"
    # the item bases, past the listener and the profile's claim; the
    # test identity's port the next free one after the app's
    assert_eq "$(item_env_value "$env" HTTP_PORT)" "8184"
    assert_eq "$(item_env_value "$env" TEST_HTTP_PORT)" "8185"
    assert_eq "$(item_env_value "$env" SWANK_PORT)" "4113"
    assert_eq "$(item_env_value "$env" TEST_SWANK_PORT)" "4114"
    assert_eq "$(item_env_value "$env" DB_PORT)" "5547"
    assert_eq "$(item_env_value "$env" TEST_DB_PORT)" "5548"
    for v in 8184 8185 4113 4114 5547 5548; do
        assert_contains "$out" "$v" "the six ports are printed"
    done
    # every key written, and no other
    local keys="HTTP_PORT SWANK_PORT SWANK_INTERFACE DB_PORT DB_NAME DB_USER DB_PASSWORD DB_HOST HTTP_HOST DB_CONTAINER DB_SERVICE DB_DOCKER_COMPOSE PGDATA_DIR PG_UID PG_GID TEST_HTTP_PORT TEST_SWANK_PORT TEST_DB_PORT TEST_DB_CONTAINER TEST_PGDATA_DIR ADMIN_PASSWORD JWT_SECRET DOCUMENT_ROOT FS_TEMP_DIRECTORY MODEL_NAME WEB_DIRECTORY LOG_SEVERITY RUN_TESTS PUBLIC_ORIGIN ITEM_NAME ITEM_DIR"
    for key in $keys; do
        [[ -n "$(item_env_value "$env" "$key")" ]] || fail "item create left key ${key} unwritten"
    done
    assert_eq "$(grep -c '=' "$env")" "31" "no key beyond the item's"
    assert_eq "$(item_env_value "$env" DB_NAME)" "dataui"
    assert_eq "$(item_env_value "$env" DB_USER)" "dataui"
    assert_eq "$(item_env_value "$env" DB_CONTAINER)" "pg-data-ui-item-$name"
    assert_eq "$(item_env_value "$env" TEST_DB_CONTAINER)" "pg-data-ui-item-test-$name"
    assert_eq "$(item_env_value "$env" DB_DOCKER_COMPOSE)" "$folder/repo/ops/pg-profile.yaml" \
        "absolute: any checkout's script can act on it"
    assert_eq "$(item_env_value "$env" DB_SERVICE)" "pg-data-ui"
    assert_eq "$(item_env_value "$env" PGDATA_DIR)" "$folder/pgdata"
    assert_eq "$(item_env_value "$env" TEST_PGDATA_DIR)" "$folder/pgdata-test"
    # the folder owner's ids, as stat answers them (item_owner) — never
    # a literal user, and never the caller's when they differ
    assert_eq "$(item_env_value "$env" PG_UID)" "$(stat -c %u "$folder")" "the item folder owner's uid, never the caller's"
    assert_eq "$(item_env_value "$env" PG_GID)" "$(stat -c %g "$folder")" "the item folder owner's gid"
    assert_eq "$(item_env_value "$env" ADMIN_PASSWORD)" "admin-password-1" "development's, for every item"
    assert_eq "$(item_env_value "$env" DOCUMENT_ROOT)" "$folder/run/files"
    assert_eq "$(item_env_value "$env" FS_TEMP_DIRECTORY)" "$folder/run/temp"
    assert_eq "$(item_env_value "$env" MODEL_NAME)" "todos"
    assert_eq "$(item_env_value "$env" WEB_DIRECTORY)" "web/dist"
    assert_eq "$(item_env_value "$env" LOG_SEVERITY)" "INFO"
    assert_eq "$(item_env_value "$env" RUN_TESTS)" "false"
    assert_eq "$(item_env_value "$env" PUBLIC_ORIGIN)" "http://127.0.0.1:8184"
    assert_eq "$(item_env_value "$env" ITEM_NAME)" "$name"
    assert_eq "$(item_env_value "$env" ITEM_DIR)" "$folder"
    assert_eq "$(item_env_value "$env" SWANK_INTERFACE)" "127.0.0.1"
    assert_eq "$(item_env_value "$env" DB_HOST)" "127.0.0.1"
    assert_eq "$(item_env_value "$env" HTTP_HOST)" "127.0.0.1"
    [[ "$(item_env_value "$env" DB_PASSWORD)" =~ ^[0-9a-f]{32}$ ]] \
        || fail "DB_PASSWORD is not generated: $(item_env_value "$env" DB_PASSWORD)"
    [[ "$(item_env_value "$env" JWT_SECRET)" =~ ^[0-9a-f]{32}$ ]] \
        || fail "JWT_SECRET is not generated"
    # a stale unit and stale containers of this name are cleared first;
    # nothing is started
    local slog; slog="$(cat "$STUB/systemctl.log")"
    assert_contains "$slog" "systemctl --user disable --now dataui-item@$name"
    assert_not_contains "$slog" "enable" "item create starts nothing"
    assert_contains "$(cat "$STUB/docker.log")" \
        "docker rm -f pg-data-ui-item-$name pg-data-ui-item-test-$name"
    # refuses a second time, the file untouched
    before=$(sha256sum "$env")
    expect_die "has its settings file already" run_item_cli "$name" item create
    assert_eq "$(sha256sum "$env")" "$before"
    # inside the clone the item is not named
    rm "$env"
    expect_ok run_item_cli "$name" item create
    assert_file "$env"
    # what is not an item folder, or not a legal name, is refused before
    # anything is made
    expect_die "Not an item folder under" run_cli item create "$H/work/not-an-item"
    expect_die "Invalid item 'nounderscore'" run_cli item create "nounderscore"
    expect_die "'Bad' is not a legal agent-config name" run_cli item create "Bad_Name"
    expect_die "'Bad' is not a legal item slug" run_cli item create "cfg_Bad"
    expect_die "No item folder at" run_cli item create "simple-plan-sg_never-made"
    assert_no_file "$H/driver/nounderscore/run/profile.env"
    assert_no_dir "$H/driver/cfg"
    # a symlink where the item folder should be
    ln -s "$folder" "$H/driver/simple-plan-sg/linked"
    expect_die "is a symlink; refused" run_cli item create "simple-plan-sg_linked"
}

test_item_start_creates_then_enables_once() {
    make_item_folder simple-plan-sg fix-eq
    local name="simple-plan-sg_fix-eq"
    local unit="dataui-item@${name}"
    local folder out st
    folder="$(item_folder simple-plan-sg fix-eq)"
    : > "$STUB/systemctl.log"
    out=$(run_item_cli "$name" item start 2>&1); st=$?
    (( st == 0 )) || fail "item start failed: $out"
    # the environment is made first when the folder has none
    assert_file "$folder/run/profile.env"
    assert_contains "$out" "Created the environment of item '${name}'"
    assert_contains "$(cat "$STUB/systemctl.log")" "systemctl --user enable --now $unit"
    assert_eq "$(tail -1 <<<"$out")" "ITEM-APP started" "the marker a driver wake reads is the last line"
    # the stub's enable --now started the unit: again, there is nothing to do
    : > "$STUB/systemctl.log"
    expect_ok run_item_cli "$name" item start
    assert_eq "$(tail -1 <<<"$LAST_OK_OUTPUT")" "ITEM-APP running"
    assert_not_contains "$LAST_OK_OUTPUT" "Created the environment"
    assert_not_contains "$(cat "$STUB/systemctl.log")" "enable" "an active unit is left alone"
    # a failed unit is cleared before it is started
    sd_set_unit "$unit" disabled failed
    : > "$STUB/systemctl.log"
    expect_ok run_item_cli "$name" item start
    assert_contains "$(cat "$STUB/systemctl.log")" "systemctl --user reset-failed $unit"
    assert_contains "$(cat "$STUB/systemctl.log")" "systemctl --user enable --now $unit"
    assert_eq "$(tail -1 <<<"$LAST_OK_OUTPUT")" "ITEM-APP started"
    # no reset-failed on a unit that is merely inactive
    sd_set_unit "$unit" disabled inactive
    : > "$STUB/systemctl.log"
    expect_ok run_item_cli "$name" item start
    assert_not_contains "$(cat "$STUB/systemctl.log")" "reset-failed"
    # the item by short name and by folder path, from another checkout
    out=$(run_cli item status "$name" 2>&1)
    assert_contains "$out" "UNIT=$unit"
    out=$(run_cli item status "$folder" 2>&1)
    assert_contains "$out" "UNIT=$unit"
    # the runtime directory a user manager needs, set when nothing set
    # it (a driver run, a unit), kept when something did
    rm -f "$STUB/systemctl-xdg.log"
    out=$(run_cmdline env XDG_RUNTIME_DIR= run_item_cli "$name" item status 2>&1) || true
    assert_contains "$(tail -1 "$STUB/systemctl-xdg.log")" "XDG_RUNTIME_DIR=/run/user/$(id -u)"
    rm -f "$STUB/systemctl-xdg.log"
    out=$(run_cmdline env XDG_RUNTIME_DIR=/run/user/999 run_item_cli "$name" item status 2>&1) || true
    assert_contains "$(tail -1 "$STUB/systemctl-xdg.log")" "XDG_RUNTIME_DIR=/run/user/999" "what is set is kept"
    # usage on a miss
    out=$(run_item_cli "$name" item frobnicate 2>&1); st=$?
    (( st != 0 )) || fail "an unknown item verb must fail"
    assert_contains "$out" "item create"
    out=$(run_item_cli "$name" item start --from 2>&1); st=$?
    (( st != 0 )) || fail "--from without a value must fail"
    assert_contains "$out" "--from requires a value"
}

test_item_stop_disables_and_downs_both_projects() {
    item_fixture
    local out st
    sd_set_unit "$ITEM_UNIT" enabled active
    : > "$STUB/systemctl.log"; : > "$STUB/docker.log"
    expect_ok run_item_cli "$ITEM_NAME" item stop
    assert_eq "$(tail -1 <<<"$LAST_OK_OUTPUT")" "ITEM-APP stopped"
    assert_contains "$(cat "$STUB/systemctl.log")" "systemctl --user disable --now $ITEM_UNIT"
    assert_eq "$(sd_unit_state "$ITEM_UNIT")" "disabled inactive dead0000beef" \
        "disabled: nothing restarts it, and a deleted folder leaves no enablement"
    local dlog; dlog="$(cat "$STUB/docker.log")"
    assert_contains "$dlog" "docker compose -p pg-data-ui-item-$ITEM_NAME -f $ITEM_REPO/ops/pg-profile.yaml down --remove-orphans" \
        "the app project"
    assert_contains "$dlog" "docker compose -p pg-data-ui-item-test-$ITEM_NAME -f $ITEM_REPO/ops/pg-profile.yaml down --remove-orphans --volumes" \
        "the test project, with its volume"
    assert_not_contains "$dlog" "docker compose -p pg-data-ui-item-$ITEM_NAME -f $ITEM_REPO/ops/pg-profile.yaml down --remove-orphans --volumes" \
        "the app's data stays in pgdata/"
    assert_dir "$ITEM_FOLDER/pgdata"
    # idempotent
    expect_ok run_item_cli "$ITEM_NAME" item stop
    assert_eq "$(tail -1 <<<"$LAST_OK_OUTPUT")" "ITEM-APP stopped"
    # non-zero when the unit stays active
    sd_set_unit "$ITEM_UNIT" enabled active
    touch "$STUB/systemctl-fails"
    expect_die "is still active" run_item_cli "$ITEM_NAME" item stop
    rm -f "$STUB/systemctl-fails"
    # non-zero when a container outlives the wait (one second here)
    sd_set_unit "$ITEM_UNIT" disabled inactive
    echo "pg-data-ui-item-$ITEM_NAME" > "$STUB/docker-ps"
    expect_die "a database container is still up" run_item_cli "$ITEM_NAME" item stop
    rm -f "$STUB/docker-ps"
    # a folder that never got its environment: the unit is stopped and
    # the two names cleared, and no compose project is touched
    rm "$ITEM_ENV"
    : > "$STUB/docker.log"; : > "$STUB/systemctl.log"
    expect_ok run_item_cli "$ITEM_NAME" item stop
    assert_contains "$(cat "$STUB/systemctl.log")" "systemctl --user disable --now $ITEM_UNIT"
    assert_contains "$(cat "$STUB/docker.log")" "docker rm -f pg-data-ui-item-$ITEM_NAME pg-data-ui-item-test-$ITEM_NAME"
    assert_not_contains "$(cat "$STUB/docker.log")" "compose"
}

test_item_serve_hands_ros_the_contract() {
    item_fixture
    local call out envfile
    : > "$STUB/ros.log"; : > "$STUB/npm.log"; : > "$STUB/docker.log"; : > "$STUB/psql.log"
    rm -f "$STUB"/ros-env-* "$STUB/psql.env" "$STUB/psql-last-file"
    # An inherited LOG_FILE never reaches the image (journald owns the
    # log), and Swank stays on loopback whatever was inherited.
    expect_ok env LOG_FILE=/elsewhere/repl.log SWANK_INTERFACE=0.0.0.0 \
        run_item_cli "$ITEM_NAME" item serve
    assert_eq "$(grep -c 'ros-call:' "$STUB/ros.log")" "1" "the unit's process becomes the image"
    # (the call spans physical lines: the contract's evals are formatted
    # across them)
    call="$(cat "$STUB/ros.log")"
    assert_contains "$call" "DATA-UI-ASDF-SOURCE=" "the load contract's evals"
    assert_contains "$call" "(require :data-ui)"
    assert_contains "$call" "--disable-debugger"
    assert_contains "$call" "(in-package :data-ui)"
    assert_contains "$(tail -1 "$STUB/ros.log")" "--eval (in-package :data-ui) --eval (main)" \
        "(main) is the last eval"
    assert_not_contains "$(tail -1 "$STUB/ros.log")" "(init)"
    assert_file "$STUB/ros-env-0"
    envfile="$(cat "$STUB/ros-env-0")"
    # (whole lines, as in the suite's environment below)
    for pair in "DATA_UI_EXPECTED_CHECKOUT=$ITEM_REPO" "SWANK_INTERFACE=127.0.0.1" \
        "MODEL_NAME=todos" "HTTP_PORT=8183" "SWANK_PORT=4112" "DB_PORT=5547" \
        "PGPASSWORD=pw-$ITEM_NAME" "LOG_SEVERITY=INFO"; do
        grep -qxF "$pair" "$STUB/ros-env-0" || fail "the image's environment lacks the line [$pair]"
    done
    assert_contains "$envfile" "DATA_UI_EXPECTED_CHECKOUT=$ITEM_REPO" "the contract pins the image to the clone"
    assert_not_contains "$envfile" "LOG_FILE="
    # the app database: up, then the readiness wait in the profile shape
    local dlog; dlog="$(cat "$STUB/docker.log")"
    assert_contains "$dlog" "docker compose -p pg-data-ui-item-$ITEM_NAME -f $ITEM_REPO/ops/pg-profile.yaml up -d"
    assert_contains "$dlog" "docker compose -p pg-data-ui-item-$ITEM_NAME -f $ITEM_REPO/ops/pg-profile.yaml exec -T pg-data-ui pg_isready -U dataui"
    assert_not_contains "$dlog" "exec -it" "never the dev shape"
    assert_dir "$ITEM_FOLDER/pgdata"
    assert_dir "$ITEM_FOLDER/run/files"; assert_dir "$ITEM_FOLDER/run/temp"
    # init SQL: the clone's template, rendered to a temp file and applied
    # with the file's password — never tests/init.sql in the clone
    assert_contains "$(cat "$STUB/psql.log")" "psql -h 127.0.0.1 -p 5547 -d dataui -U dataui -f $H/work/tmp."
    assert_not_contains "$(cat "$STUB/psql.log")" "tests/init.sql"
    assert_no_file "$ITEM_REPO/tests/init.sql"
    assert_eq "$(cat "$STUB/psql.env")" "PGPASSWORD=pw-$ITEM_NAME" "host psql authenticates with the file's password"
    assert_file "$STUB/psql-last-file"
    assert_eq "$(cat "$STUB/psql-last-file")" "$(sed "s/:database_name:/dataui/" "$REPO_ROOT/tests/init-template.sql")"
    # the frontend: built once, with npm ci, while web/dist is missing
    assert_eq "$(grep -c '^npm ci (cwd=' "$STUB/npm.log")" "1"
    assert_eq "$(grep -c '^npm run build (cwd=' "$STUB/npm.log")" "1"
    assert_contains "$(cat "$STUB/npm.log")" "cwd=$ITEM_REPO/web)"
    assert_not_contains "$(cat "$STUB/npm.log")" "npm install"
    assert_eq "$(git -C "$ITEM_REPO" status --porcelain --untracked-files=all)" "" "nothing is left in the clone"
    # never when web/dist is present
    mkdir -p "$ITEM_REPO/web/dist"; : > "$ITEM_REPO/web/dist/index.html"
    rm -f "$STUB"/ros-env-*
    expect_ok run_item_cli "$ITEM_NAME" item serve
    assert_eq "$(grep -c '^npm ' "$STUB/npm.log")" "2" "no build"
    # a failed build is a warning: the image still starts
    rm -rf "$ITEM_REPO/web/dist"
    touch "$STUB/npm-fails"
    rm -f "$STUB"/ros-env-*
    expect_ok run_item_cli "$ITEM_NAME" item serve
    assert_contains "$LAST_OK_OUTPUT" "frontend build failed"
    assert_eq "$(grep -c 'ros-call:' "$STUB/ros.log")" "3"
    assert_eq "$(grep -c '^npm ci ' "$STUB/npm.log")" "2" "tried again on the next start"
    rm -f "$STUB/npm-fails"
    # without a settings file the unit's process dies naming item start
    rm "$ITEM_ENV"
    expect_die "item start" run_item_cli "$ITEM_NAME" item serve
}

test_item_status_model_and_restart() {
    item_fixture
    local out st before
    # not yet answering: non-zero, and the state says so
    sd_set_unit "$ITEM_UNIT" enabled active
    out=$(run_item_cli "$ITEM_NAME" item status 2>&1); st=$?
    (( st != 0 )) || fail "item status must fail while the app is not listening"
    assert_contains "$out" "UNIT=$ITEM_UNIT"
    assert_contains "$out" "STATE=starting"
    assert_contains "$out" "HTTP_PORT=8183"
    assert_contains "$out" "SWANK_PORT=4112"
    assert_contains "$out" "DB_PORT=5547"
    assert_contains "$out" "TEST_DB_PORT=5548"
    assert_contains "$out" "URL=http://127.0.0.1:8183"
    assert_contains "$out" "MODEL=todos"
    assert_contains "$out" "LOG=journalctl --user -u $ITEM_UNIT -f"
    assert_not_contains "$out" "PASSWORD" "no secret"
    assert_not_contains "$out" "pw-$ITEM_NAME"
    assert_not_contains "$out" "jwt-"
    # once the HTTP port listens: exit 0, running
    touch "$STUB/ss/8183"
    expect_ok run_item_cli "$ITEM_NAME" item status
    assert_contains "$LAST_OK_OUTPUT" "STATE=running"
    rm "$STUB/ss/8183"
    sd_set_unit "$ITEM_UNIT" disabled inactive
    out=$(run_item_cli "$ITEM_NAME" item status 2>&1); st=$?
    (( st != 0 )) || fail "not listening: non-zero"
    assert_contains "$out" "STATE=inactive"
    sd_set_unit "$ITEM_UNIT" disabled failed
    out=$(run_item_cli "$ITEM_NAME" item status 2>&1)
    assert_contains "$out" "STATE=failed"
    # item model
    sd_set_unit "$ITEM_UNIT" disabled inactive
    before=$(sha256sum "$ITEM_ENV")
    expect_die "No model 'nosuchmodel'" run_item_cli "$ITEM_NAME" item model nosuchmodel
    assert_eq "$(sha256sum "$ITEM_ENV")" "$before" "refused before the file is touched"
    expect_die "item model <model> [item]" run_item_cli "$ITEM_NAME" item model
    : > "$STUB/systemctl.log"
    expect_ok run_item_cli "$ITEM_NAME" item model books
    assert_eq "$(grep -c '^MODEL_NAME=' "$ITEM_ENV")" "1" "the line is rewritten, not added"
    assert_eq "$(item_env_value "$ITEM_ENV" MODEL_NAME)" "books"
    assert_eq "$(stat -c %a "$ITEM_ENV")" "640" "the mode stays"
    assert_eq "$(grep -c '=' "$ITEM_ENV")" "31" "no other line is touched"
    assert_not_contains "$(cat "$STUB/systemctl.log")" "restart" "an idle app is not started"
    # the same model again: nothing to do
    before=$(sha256sum "$ITEM_ENV")
    expect_ok run_item_cli "$ITEM_NAME" item model books
    assert_contains "$LAST_OK_OUTPUT" "already loads 'books'"
    assert_eq "$(sha256sum "$ITEM_ENV")" "$before"
    # a running app is restarted, onto the new model
    sd_set_unit "$ITEM_UNIT" enabled active
    : > "$STUB/systemctl.log"
    expect_ok run_item_cli "$ITEM_NAME" item model todos
    assert_contains "$(cat "$STUB/systemctl.log")" "systemctl --user restart $ITEM_UNIT"
    assert_eq "$(tail -1 <<<"$LAST_OK_OUTPUT")" "ITEM-APP restarted"
    # from another checkout, the item named
    expect_ok run_cli item model books "$ITEM_NAME"
    assert_eq "$(item_env_value "$ITEM_ENV" MODEL_NAME)" "books"
    # item restart
    : > "$STUB/systemctl.log"
    expect_ok run_item_cli "$ITEM_NAME" item restart
    assert_contains "$(cat "$STUB/systemctl.log")" "systemctl --user restart $ITEM_UNIT"
    assert_not_contains "$(cat "$STUB/systemctl.log")" "enable"
    assert_not_contains "$(cat "$STUB/systemctl.log")" "disable"
    # a settings file missing a key is refused, never made up
    sed -i '/^TEST_DB_PORT=/d' "$ITEM_ENV"
    expect_die "missing required key: TEST_DB_PORT" run_item_cli "$ITEM_NAME" item status
}

test_item_which_names_the_item() {
    local name="simple-plan-sg_fix-eq" folder clone marker three out st
    local title='Fix "the" \ é'
    local id="5225e069-f532-4383-ad96-ee5b791590eb"
    folder="$(item_folder simple-plan-sg fix-eq)"
    clone="${folder}/repo"
    marker="${folder}/run/item.json"
    three="ITEM_NAME=${name}
ITEM_DIR=${folder}
CHECKOUT=${clone}"
    : > "$STUB/systemctl.log"; : > "$STUB/docker.log"
    # --- outside an item's clone: the development clone's script, run
    # from the harness directory and from inside that clone
    expect_die "Not inside an item's clone" run_cli item which
    expect_die "Not inside an item's clone" run_clone_cli "$H/devclone" item which
    # --- the path signal alone: no settings file and no marker. The
    # folder's three lines, and neither of the marker's: it answers
    # before the app exists.
    make_item_folder simple-plan-sg fix-eq
    assert_no_file "${folder}/run/profile.env"
    expect_ok run_item_cli "$name" item which
    assert_eq "$LAST_OK_OUTPUT" "$three" "the folder's three lines, and no TITLE or ITEM_ID"
    # --- a marker as the driver writes it (compact JSON, UTF-8), its
    # title holding a double quote, a backslash and a character outside
    # ASCII: the title on one line and the uuid — compared as whole lines
    python3 - "$marker" "$id" "$title" <<'PYEOF'
import json, sys
with open(sys.argv[1], "w", encoding="utf-8") as f:
    f.write(json.dumps({"item-id": sys.argv[2], "title": sys.argv[3],
                        "agent-config": "simple-plan-sg",
                        "created": "2026-12-10T06:37:13"},
                       separators=(",", ":"), ensure_ascii=False))
PYEOF
    assert_file "$marker"
    expect_ok run_item_cli "$name" item which
    assert_eq "$LAST_OK_OUTPUT" "${three}
TITLE=${title}
ITEM_ID=${id}" "the three lines, then the marker's title and id, on one line each"
    # --- a marker without the two keys, and one that does not parse:
    # exit 0, the folder's three lines, and neither of the marker's
    echo '{}' > "$marker"
    expect_ok run_item_cli "$name" item which
    assert_eq "$LAST_OK_OUTPUT" "$three" "a marker without the keys adds no line"
    echo '{' > "$marker"
    out=$(run_item_cli "$name" item which 2>"$H/which.err"); st=$?
    (( st == 0 )) || fail "a marker that does not parse must not fail item which (exit ${st}): $out"
    assert_eq "$out" "$three" "a marker that does not parse adds no line"
    assert_eq "$(wc -l < "$H/which.err")" "1" "and says so in one line on stderr"
    assert_contains "$(cat "$H/which.err")" "does not parse"
    # --- nothing is consulted: no marker, the unit failed, and no
    # settings file there at all — still exit 0
    rm "$marker"
    sd_set_unit "dataui-item@${name}" disabled failed
    expect_ok run_item_cli "$name" item which
    assert_eq "$LAST_OK_OUTPUT" "$three" "the unit's state and the missing settings file change nothing"
    # --- it takes no argument: the session's item is the clone it is
    # run in
    expect_die "takes no argument" run_item_cli "$name" item which extra
    # --- nothing was started, asked or probed throughout
    assert_eq "$(cat "$STUB/systemctl.log")" "" "no unit was asked"
    assert_eq "$(cat "$STUB/docker.log")" "" "no container was touched"
    # --- a clone outside the root with a settings file beside it:
    # refused as every item verb is
    local outside="$H/work/simple-plan-sg/fix-eq/repo"
    git -C "$H" clone -q "$H/public.git" "$outside"
    mkdir -p "$H/work/simple-plan-sg/fix-eq/run"
    : > "$H/work/simple-plan-sg/fix-eq/run/profile.env"
    expect_die "Not an item folder under" run_clone_cli "$outside" item which
}

test_item_clone_is_detected_by_three_signals() {
    local clone="$H/work/simple-plan-sg/fix-eq/repo" beside="$H/work/simple-plan-sg/fix-eq/run"
    # 1. the path: <DATA_UI_DRIVER_ROOT>/<config>/<slug>/repo, with
    # neither file beside it
    make_item_folder simple-plan-sg fix-eq
    expect_die "item's clone" run_item_cli simple-plan-sg_fix-eq repl
    assert_no_file "$H/driver/simple-plan-sg/fix-eq/run/profile.env"
    assert_no_file "$H/driver/simple-plan-sg/fix-eq/run/item.json"
    # a clone outside the root with neither file is not an item's: the
    # dev path runs
    git -C "$H" clone -q "$H/public.git" "$clone"
    expect_ok run_clone_cli "$clone" repl
    assert_contains "$LAST_OK_OUTPUT" "Building frontend"
    # 2. the settings file beside it, alone
    mkdir -p "$beside"; : > "$beside/profile.env"
    expect_die "Not an item folder under" run_clone_cli "$clone" repl
    rm "$beside/profile.env"
    # 3. the driver's marker beside it, alone
    echo '{}' > "$beside/item.json"
    expect_die "Not an item folder under" run_clone_cli "$clone" repl
    rm "$beside/item.json"
    # neither again: the dev path
    : > "$STUB/npm.log"
    expect_ok run_clone_cli "$clone" repl
    assert_contains "$LAST_OK_OUTPUT" "Building frontend"
    # a name outside an item's clone names no item
    expect_die "Invalid item" run_cli item status nounderscore
}

test_item_clone_dev_verbs_use_the_item() {
    make_staging_clone
    item_fixture
    local out st envfile dlog pair
    # --- tests: the item's test identity, a fresh database, left up
    mkdir -p "$ITEM_FOLDER/pgdata-test/stale"; : > "$ITEM_FOLDER/pgdata-test/stale/old"
    echo "an earlier run's log" > "$ITEM_FOLDER/run/test.log"
    : > "$STUB/docker.log"; : > "$STUB/psql.log"; : > "$STUB/psql.env"
    rm -f "$STUB"/ros-env-*
    # a stray inherited identity must not aim the suite elsewhere
    out=$(run_cmdline env DB_PORT=5445 HTTP_PORT=8082 SWANK_PORT=4011 DB_CONTAINER=pg-data-ui-test \
        DOCUMENT_ROOT=/elsewhere FS_TEMP_DIRECTORY=/elsewhere LOG_SEVERITY=INFO \
        run_item_cli "$ITEM_NAME" tests 2>&1); st=$?
    (( st == 1 )) || fail "a stubbed suite reports FAIL, exit 1 (got ${st}): $out"
    assert_eq "$(tail -1 <<<"$out")" "FAIL"
    dlog="$(cat "$STUB/docker.log")"
    assert_contains "$dlog" "docker compose -p pg-data-ui-item-test-$ITEM_NAME -f $ITEM_REPO/ops/pg-profile.yaml down --remove-orphans --volumes" \
        "the wipe comes first"
    assert_contains "$dlog" "docker compose -p pg-data-ui-item-test-$ITEM_NAME -f $ITEM_REPO/ops/pg-profile.yaml up -d"
    assert_eq "$(grep -c ' down ' <<<"$dlog")" "1" "the database is left up: no teardown"
    assert_not_contains "$dlog" "pg-data-ui-test " "never the shared database on 5445"
    assert_no_dir "$ITEM_FOLDER/pgdata-test/stale" "a fresh database each run"
    assert_eq "$(stat -c %a "$ITEM_FOLDER/pgdata-test")" "700"
    assert_file "$STUB/ros-env-0"
    envfile="$(cat "$STUB/ros-env-0")"
    # (whole lines: HTTP_PORT=8184 is also inside TEST_HTTP_PORT=8184)
    for pair in "DB_PORT=5548" "SWANK_PORT=4113" "HTTP_PORT=8184" \
        "DB_CONTAINER=pg-data-ui-item-test-$ITEM_NAME" "DB_SERVICE=pg-data-ui" \
        "DB_DOCKER_COMPOSE=$ITEM_REPO/ops/pg-profile.yaml" \
        "PGDATA_DIR=$ITEM_FOLDER/pgdata-test" "DB_INIT_SQL=$ITEM_FOLDER/run/init.sql" \
        "LOG_FILE=$ITEM_FOLDER/run/test.log" "DOCUMENT_ROOT=$ITEM_FOLDER/run/files" \
        "FS_TEMP_DIRECTORY=$ITEM_FOLDER/run/temp" "DB_NAME=dataui" "DB_USER=dataui" \
        "DB_PASSWORD=pw-$ITEM_NAME" "PGPASSWORD=pw-$ITEM_NAME" "ADMIN_PASSWORD=admin-password-1" \
        "DB_HOST=127.0.0.1" "LOG_SEVERITY=DEBUG"; do
        grep -qxF "$pair" "$STUB/ros-env-0" || fail "the suite's environment lacks the line [$pair]"
    done
    assert_not_contains "$envfile" "tests/shared-files" "the load directories are the app's own"
    assert_not_contains "$envfile" "tests/temp-uploads"
    # the suite's image logs at DEBUG whatever was inherited or the item
    # file says: the test identity assigns LOG_SEVERITY unconditionally, or
    # the item's INFO would silence the suite's own debug log
    assert_eq "$(grep -c "^LOG_SEVERITY=" "$STUB/ros-env-0")" "1" "one LOG_SEVERITY line"
    assert_eq "$(stat -c %s "$ITEM_FOLDER/run/test.log")" "0" "the log is emptied before the run"
    assert_file "$ITEM_FOLDER/run/init.sql"
    assert_no_file "$ITEM_REPO/tests/init.sql"
    assert_no_dir "$ITEM_REPO/tests/shared-files"
    assert_no_dir "$ITEM_REPO/tests/temp-uploads"
    assert_eq "$(git -C "$ITEM_REPO" status --porcelain --untracked-files=all)" "" "the clone stays clean"
    assert_contains "$(cat "$STUB/psql.log")" "psql -h 127.0.0.1 -p 5548 -d dataui -U dataui -f $ITEM_FOLDER/run/init.sql"
    assert_eq "$(cat "$STUB/psql.env")" "PGPASSWORD=pw-$ITEM_NAME"
    # --- without a settings file the suite refuses, even with 5445 inherited
    rm "$ITEM_ENV"
    : > "$STUB/docker.log"
    out=$(run_cmdline env DB_PORT=5445 DB_CONTAINER=pg-data-ui-test run_item_cli "$ITEM_NAME" tests 2>&1); st=$?
    (( st != 0 )) || fail "the suite must refuse without a settings file"
    assert_contains "$out" "item start"
    assert_eq "$(cat "$STUB/docker.log")" "" "no database is started: never a fallback to 5445"
    make_item simple-plan-sg_fix-eq
    # --- stop: the item's test project, whatever was inherited
    : > "$STUB/docker.log"
    expect_ok env DB_CONTAINER=pg-data-ui-test DB_PORT=5445 run_item_cli "$ITEM_NAME" stop
    assert_contains "$(cat "$STUB/docker.log")" "docker compose -p pg-data-ui-item-test-$ITEM_NAME -f $ITEM_REPO/ops/pg-profile.yaml down --remove-orphans --volumes"
    assert_not_contains "$(cat "$STUB/docker.log")" "pg-data-ui-test "
    # --- psql: both databases, psql's options passed through, never routed
    touch "$STUB/ss/5547" "$STUB/ss/5548"
    : > "$STUB/psql.log"; : > "$STUB/psql.env"
    out=$(run_item_cli "$ITEM_NAME" psql 2>&1); st=$?
    (( st == 0 )) || fail "psql failed: $out"
    assert_not_contains "$out" "Routing to the staging checkout"
    assert_eq "$(tail -1 "$STUB/psql.log")" "psql -P pager=off -h 127.0.0.1 -p 5547 -d dataui -U dataui"
    out=$(run_item_cli "$ITEM_NAME" psql --test 2>&1); st=$?
    (( st == 0 )) || fail "psql --test failed: $out"
    assert_not_contains "$out" "Routing to the staging checkout"
    assert_eq "$(tail -1 "$STUB/psql.log")" "psql -P pager=off -h 127.0.0.1 -p 5548 -d dataui -U dataui"
    out=$(run_item_cli "$ITEM_NAME" psql -c 'select 1' 2>&1); st=$?
    (( st == 0 )) || fail "psql -c failed: $out"
    assert_not_contains "$out" "Routing to the staging checkout" "psql's options are not a profile name here"
    assert_not_contains "$out" "Invalid profile"
    assert_eq "$(tail -1 "$STUB/psql.log")" "psql -P pager=off -h 127.0.0.1 -p 5547 -d dataui -U dataui -c select 1"
    out=$(run_item_cli "$ITEM_NAME" psql --test -f "$H/work/x.sql" 2>&1); st=$?
    (( st == 0 )) || fail "psql --test -f failed: $out"
    assert_eq "$(tail -1 "$STUB/psql.log")" "psql -P pager=off -h 127.0.0.1 -p 5548 -d dataui -U dataui -f $H/work/x.sql"
    assert_eq "$(grep -c "^PGPASSWORD=pw-$ITEM_NAME\$" "$STUB/psql.env")" "4" "each with the file's DB_PASSWORD"
    # SQL on stdin
    out=$(run_item_cli "$ITEM_NAME" psql <<< 'select 1' 2>&1); st=$?
    (( st == 0 )) || fail "psql on stdin failed: $out"
    # --test with nothing listening names tests, and does not route
    rm "$STUB/ss/5548"
    expect_die "data-ui tests" run_item_cli "$ITEM_NAME" psql --test
    assert_not_contains "$LAST_DIE_OUTPUT" "Routing to the staging checkout"
    # everywhere else psql's options are still what they were: routed
    out=$(run_cli psql -c 'select 1' 2>&1); st=$?
    assert_contains "$out" "Routing to the staging checkout" "outside an item's clone, routing is unchanged"
    # a profile name still routes, from an item's clone too (a named
    # profile asks now: NO_TTY keeps the routed run from waiting at a
    # terminal when the suite is run from one)
    : > "$STUB/docker.log"
    out=$(NO_TTY=1 run_item_cli "$ITEM_NAME" psql books 2>&1); st=$?
    assert_contains "$out" "Routing to the staging checkout"
    out=$(run_item_cli "$ITEM_NAME" repl books 2>&1); st=$?
    assert_contains "$out" "Routing to the staging checkout"
    assert_eq "$(cat "$STUB/docker.log")" ""
    # --- repl, db, stop-repl-db and dev: addresses refuse; nothing starts
    expect_die "its image is the unit's, $ITEM_UNIT" run_item_cli "$ITEM_NAME" repl
    assert_contains "$LAST_DIE_OUTPUT" "http://127.0.0.1:8183"
    assert_contains "$LAST_DIE_OUTPUT" "Swank: 127.0.0.1:4112"
    assert_contains "$LAST_DIE_OUTPUT" "SQL: 'data-ui psql'"
    expect_die "its image is the unit's, $ITEM_UNIT" run_item_cli "$ITEM_NAME" db
    expect_die "stop-repl-db names the development database" run_item_cli "$ITEM_NAME" stop-repl-db
    expect_die "dev: address names the development database" run_item_cli "$ITEM_NAME" snapshot save x dev:todos
    expect_die "dev: address names the development database" run_item_cli "$ITEM_NAME" psql dev:todos
    assert_eq "$(cat "$STUB/docker.log")" "" "no database is started for any of them"
    assert_eq "$(git -C "$ITEM_REPO" status --porcelain --untracked-files=all)" "" "the clone stays clean"
}

test_item_verbs_refuse_a_non_owner() {
    # The item folder belongs to the user the planning driver runs as,
    # and its app, its databases and its suite are that user's alone: a
    # caller who is not the owner — root included — is refused before
    # anything is read or started, since `systemctl --user` reaches the
    # caller's own manager and the suite wipes a directory and drives
    # the owner's Podman socket. The harness cannot switch users, so the
    # stub's stat answers another owner for the folder
    # ($STUB/item-owner) while the caller stays who they are.
    item_fixture
    local refused="belongs to loopuser: its app, its databases and its suite run as that user. By hand, in the item's clone: sudo loop scripts/data-ui"
    local out st before verb
    echo "997 997 loopuser" > "$STUB/item-owner"
    sd_set_unit "$ITEM_UNIT" enabled active
    : > "$STUB/systemctl.log"; : > "$STUB/docker.log"; : > "$STUB/ros.log"
    : > "$STUB/npm.log"; : > "$STUB/psql.log"
    before=$(sha256sum "$ITEM_ENV")
    mkdir -p "$ITEM_FOLDER/pgdata-test/stale"
    for verb in create stop restart serve; do
        expect_die "${refused} item $verb $ITEM_NAME." run_item_cli "$ITEM_NAME" item "$verb"
    done
    expect_die "${refused} item start $ITEM_NAME." run_item_cli "$ITEM_NAME" item start
    expect_die "${refused} item start --from stg-x $ITEM_NAME." run_item_cli "$ITEM_NAME" item start --from stg-x
    expect_die "${refused} item model books $ITEM_NAME." run_item_cli "$ITEM_NAME" item model books
    # the dev verbs inside the clone: the suite, and the suite's database
    expect_die "${refused} tests." run_item_cli "$ITEM_NAME" tests
    expect_die "${refused} debug." run_item_cli "$ITEM_NAME" debug
    expect_die "${refused} stop." run_item_cli "$ITEM_NAME" stop
    # exit 1, one message, and nothing else
    out=$(run_item_cli "$ITEM_NAME" item start 2>&1); st=$?
    assert_eq "$st" "1" "the refusal is exit 1"
    assert_eq "$out" "ERROR: Item '$ITEM_NAME' ${refused} item start $ITEM_NAME."
    # nothing was asked of a unit, a container, an image or a build, and
    # nothing was read that a wipe or a rewrite would show
    assert_eq "$(cat "$STUB/systemctl.log")" "" "no unit is asked"
    assert_eq "$(cat "$STUB/docker.log")" "" "no container is touched"
    assert_eq "$(cat "$STUB/ros.log")" "" "no image, no suite"
    assert_eq "$(cat "$STUB/npm.log")" "" "no build"
    assert_dir "$ITEM_FOLDER/pgdata-test/stale" "the suite never ran: nothing was wiped"
    assert_eq "$(sha256sum "$ITEM_ENV")" "$before" "the settings file is untouched"
    # named from another checkout: the same refusal
    expect_die "${refused} item start $ITEM_NAME." run_cli item start "$ITEM_NAME"
    # a folder that is not there is left to the verb's own refusal
    expect_die "No item folder at" run_cli item create "simple-plan-sg_never-made"
    # the owner is refused by none of it: the folder answers the caller
    # again, and the verbs go on to the unit
    rm "$STUB/item-owner"
    : > "$STUB/systemctl.log"
    expect_ok run_item_cli "$ITEM_NAME" item restart
    assert_contains "$(cat "$STUB/systemctl.log")" "systemctl --user restart $ITEM_UNIT"
}

test_item_status_answers_a_member() {
    # A member of the owner's group reads the 640 settings file and
    # connects by TCP, so item status and psql answer them where they
    # stand. They ask no unit — `systemctl --user` would reach the
    # caller's own manager — so STATE comes from the port alone and LOG
    # names the owner's manager.
    item_fixture
    local out st
    echo "997 997 loopuser" > "$STUB/item-owner"
    sd_set_unit "$ITEM_UNIT" enabled active
    : > "$STUB/systemctl.log"; : > "$STUB/docker.log"; : > "$STUB/psql.log"; : > "$STUB/psql.env"
    touch "$STUB/ss/8183" "$STUB/ss/5547"
    expect_ok run_item_cli "$ITEM_NAME" item status
    assert_contains "$LAST_OK_OUTPUT" "UNIT=$ITEM_UNIT"
    assert_contains "$LAST_OK_OUTPUT" "STATE=running" "the port listens: running, whatever the caller's manager holds"
    assert_contains "$LAST_OK_OUTPUT" "HTTP_PORT=8183"
    assert_contains "$LAST_OK_OUTPUT" "URL=http://127.0.0.1:8183"
    assert_contains "$LAST_OK_OUTPUT" "LOG=journalctl --user -M loopuser@ -u $ITEM_UNIT -f" "the owner's manager"
    assert_not_contains "$LAST_OK_OUTPUT" "PASSWORD" "no secret"
    assert_not_contains "$LAST_OK_OUTPUT" "pw-$ITEM_NAME"
    # the port down: down, and a non-zero exit — the exit rule is the owner's
    rm "$STUB/ss/8183"
    out=$(run_item_cli "$ITEM_NAME" item status 2>&1); st=$?
    (( st != 0 )) || fail "item status must fail while the app is not listening"
    assert_contains "$out" "STATE=down" "not starting and not inactive: the unit was not asked"
    # an owner without a name is called by its uid
    echo "4242 4242 UNKNOWN" > "$STUB/item-owner"
    out=$(run_item_cli "$ITEM_NAME" item status 2>&1)
    assert_contains "$out" "LOG=journalctl --user -M 4242@ -u $ITEM_UNIT -f"
    # psql answers too: a TCP connection with the file's password
    expect_ok run_item_cli "$ITEM_NAME" psql -c 'select 1'
    assert_eq "$(tail -1 "$STUB/psql.log")" "psql -P pager=off -h 127.0.0.1 -p 5547 -d dataui -U dataui -c select 1"
    # and in none of it was a unit or a container asked of the caller's manager
    assert_eq "$(cat "$STUB/systemctl.log")" "" "no unit is asked"
    assert_eq "$(cat "$STUB/docker.log")" "" "no container is touched"
}

test_item_snapshot_itm_address() {
    item_fixture
    local P="$H/state/snapshots" out st
    mkdir -p "$P"
    # the arm loads the item's settings file: the .meta carries the
    # item's MODEL_NAME and its address, and the dump runs in the item's
    # own database project
    : > "$STUB/docker.log"
    expect_ok run_item_cli "$ITEM_NAME" snapshot save probe-1 "itm:$ITEM_NAME"
    assert_eq "$(sed -n 's/^model=//p' "$P/probe-1.meta")" "todos"
    assert_eq "$(sed -n 's/^source-address=//p' "$P/probe-1.meta")" "itm:$ITEM_NAME"
    assert_contains "$(cat "$STUB/docker.log")" \
        "docker compose -p pg-data-ui-item-$ITEM_NAME -f $ITEM_REPO/ops/pg-profile.yaml exec -T pg-data-ui pg_dump"
    # an unknown item, and a name that is no short name, die
    expect_die "Unknown item 'no-such_item'" run_item_cli "$ITEM_NAME" snapshot save probe-2 itm:no-such_item
    expect_die "Invalid item 'nounderscore'" run_item_cli "$ITEM_NAME" snapshot save probe-2 itm:nounderscore
    expect_die "Known qualifiers: dev, stg, itm, prd" run_item_cli "$ITEM_NAME" snapshot save probe-2 foo:bar
    assert_no_file "$P/probe-2.dump"
    # item start --from: refused while the unit is active, nothing restored
    sd_set_unit "$ITEM_UNIT" enabled active
    : > "$STUB/docker.log"; : > "$STUB/systemctl.log"
    expect_die "item stop" run_item_cli "$ITEM_NAME" item start --from probe-1
    assert_eq "$(cat "$STUB/docker.log")" "" "nothing was restored over a running app"
    assert_not_contains "$(cat "$STUB/systemctl.log")" "enable"
    # a missing snapshot fails hard, before the unit starts
    sd_set_unit "$ITEM_UNIT" disabled inactive
    expect_die "Snapshot 'nope' not found" run_item_cli "$ITEM_NAME" item start --from nope
    assert_not_contains "$(cat "$STUB/systemctl.log")" "enable"
    assert_eq "$(cat "$STUB/docker.log")" "" "a snapshot that is not there brings nothing up"
    # a snapshot of another model is refused, and the app is not started:
    # the database the attempt brought up goes back down, and the item is
    # left as it was
    echo dump > "$P/probe-books.dump"
    printf 'model=books\nsource-address=stg:books\n' > "$P/probe-books.meta"
    : > "$STUB/systemctl.log"; : > "$STUB/docker.log"
    expect_die "Refusing restore: snapshot 'probe-books' holds model 'books'" \
        run_item_cli "$ITEM_NAME" item start --from probe-books
    assert_not_contains "$(cat "$STUB/systemctl.log")" "enable" "the start waits on the restore"
    assert_eq "$(grep -c ' down ' "$STUB/docker.log")" "1" "the refused attempt takes its database back down"
    assert_contains "$(cat "$STUB/docker.log")" \
        "docker compose -p pg-data-ui-item-$ITEM_NAME -f $ITEM_REPO/ops/pg-profile.yaml down --remove-orphans" \
        "the app project, without --volumes"
    assert_no_file "$P/itm-$ITEM_NAME-prerestore.dump"
    # the restore comes first, then the unit starts
    echo dump > "$P/probe-1.dump"
    : > "$STUB/docker.log"; : > "$STUB/systemctl.log"
    out=$(run_item_cli "$ITEM_NAME" item start --from probe-1 2>&1); st=$?
    (( st == 0 )) || fail "item start --from failed: $out"
    assert_contains "$out" "restoring probe-1 into itm:$ITEM_NAME"
    assert_contains "$out" "Restored snapshot 'probe-1'"
    assert_contains "$(cat "$STUB/docker.log")" \
        "docker compose -p pg-data-ui-item-$ITEM_NAME -f $ITEM_REPO/ops/pg-profile.yaml up -d"
    assert_contains "$(cat "$STUB/docker.log")" "pg_restore --no-owner"
    assert_contains "$(cat "$STUB/systemctl.log")" "systemctl --user enable --now $ITEM_UNIT"
    assert_eq "$(tail -1 <<<"$out")" "ITEM-APP started"
    assert_file "$P/itm-$ITEM_NAME-prerestore.dump"
    assert_file "$P/itm-$ITEM_NAME-prerestore.meta"
    assert_eq "$(sed -n 's/^source-address=//p' "$P/itm-$ITEM_NAME-prerestore.meta")" "itm:$ITEM_NAME"
    # the slot's name is a legal snapshot name
    expect_ok run_item_cli "$ITEM_NAME" snapshot drop "itm-$ITEM_NAME-prerestore"
    assert_no_file "$P/itm-$ITEM_NAME-prerestore.dump"
}

# ---------------------------------------------------------------------------
# Quiescence (via staging update's barrier)
# ---------------------------------------------------------------------------

quiesce_fixture() {
    make_profile modelbank 8300 demo
    make_staging_clone
    # The quiesce pre-check requires an active or inactive unit; the
    # systemctl stub answers 'unknown' for units with no state file.
    sd_set_unit dataui@modelbank enabled active
    : > "$STUB/psql.log"
}

test_quiesce_failed_reload_aborts() {
    quiesce_fixture
    # modelbank must be EXPOSED for the unexpose reload (and its
    # validation) to run at all
    echo "modelbank-stg.demo.data-ui.com dataui-profile-modelbank" >> "$H/haproxy/data-ui.map"
    local before
    before=$(git -C "$H/repos/staging" rev-parse HEAD)
    echo ok > "$STUB/haproxy-validate-fails"
    local out st
    out=$(run_cli staging update 2>&1); st=$?
    rm -f "$STUB/haproxy-validate-fails"
    (( st != 0 )) || fail "failed HAProxy validation must abort the update"
    assert_eq "$(git -C "$H/repos/staging" rev-parse HEAD)" "$before" \
        "no checkout mutation"
}

test_quiesce_absent_profile_and_stopped_unit() {
    make_staging_clone
    # absent profile: update proceeds past quiescence
    local out
    out=$(run_cli staging update 2>&1) || fail "update failed: $out"
    assert_contains "$out" "No modelbank profile"
    # stopped unit proceeds too
    rm -rf "$H/repos/staging"
    make_profile modelbank 8301 demo
    sd_set_unit dataui@modelbank disabled inactive
    out=$(run_cli staging update 2>&1) || fail "update with stopped modelbank failed: $out"
    assert_contains "$out" "dataui@modelbank is inactive"
}

test_quiesce_unexposed_profile_skips_reload() {
    quiesce_fixture
    local out
    out=$(run_cli staging update 2>&1) || fail "update failed: $out"
    assert_contains "$out" "Profile 'modelbank' is not exposed" "early not-exposed path"
    assert_not_contains "$(cat "$STUB/haproxy.log" 2>/dev/null)" "-c" "no validation/reload needed"
}

test_quiesce_state_ordering() {
    quiesce_fixture
    # make the fetch fail: quiesced + cleared SHAs must ALREADY be on disk
    git -C "$H/private.git" update-ref -d refs/heads/master
    expect_die "failed" run_cli staging update
    local st="$H/state/profiles/modelbank/activation.state"
    assert_file "$st"
    assert_contains "$(cat "$st")" "phase=quiesced"
    assert_contains "$(cat "$st")" "target-staging-sha=-"
    assert_contains "$(cat "$st")" "activated-staging-sha=-"
}

test_quiesce_target_sha_written_after_fetch() {
    quiesce_fixture
    local out
    out=$(run_cli staging update 2>&1) || fail "update failed: $out"
    local st="$H/state/profiles/modelbank/activation.state"
    assert_file "$st" "state file exists after a successful update"
    assert_contains "$(cat "$st")" "target-staging-sha=$(private_master_sha)"
}

test_quiesce_drain_blocked_worker_completes() {
    quiesce_fixture
    # A queued worker holds the PRODUCTION lock; the drain (which must
    # not take it) waits until the row clears, then the update proceeds.
    bash -c "exec {f}<>$H/repos/production.lock; flock -x \$f; sleep 3; rm -f '$STUB/psql-rows'; sleep 1" &
    local holder=$!
    sleep 0.2
    printf 'modelA\n' > "$STUB/psql-rows"
    local out st
    out=$(CLI_DRAIN_TIMEOUT=25 run_cli staging update 2>&1); st=$?
    kill "$holder" 2>/dev/null || true; wait "$holder" 2>/dev/null || true
    (( st == 0 )) || fail "update blocked on a lock-holding worker must proceed after it finishes: $out"
    assert_contains "$out" "waiting on running rows"
}

test_quiesce_drain_timeout_stranded_row() {
    quiesce_fixture
    local before
    before=$(git -C "$H/repos/staging" rev-parse HEAD)
    printf 'stranded-model\n' > "$STUB/psql-rows"   # never clears
    local out st
    out=$(CLI_DRAIN_TIMEOUT=2 run_cli staging update 2>&1); st=$?
    rm -f "$STUB/psql-rows"
    (( st != 0 )) || fail "stranded row must abort the update"
    assert_contains "$out" "stranded-model" "every model_name reported"
    assert_eq "$(git -C "$H/repos/staging" rev-parse HEAD)" "$before" \
        "no checkout mutation"
}

test_quiesce_generate_in_flight() {
    quiesce_fixture
    printf 'gen-model\n' > "$STUB/psql-rows"
    local out st
    out=$(CLI_DRAIN_TIMEOUT=2 run_cli staging update 2>&1); st=$?
    rm -f "$STUB/psql-rows"
    (( st != 0 )) || fail "a Generate in flight must abort the update"
    assert_contains "$out" "timed out"
}

# ---------------------------------------------------------------------------
# Activation
# ---------------------------------------------------------------------------

activation_state() { echo "$H/state/profiles/modelbank/activation.state"; }

test_activation_edemo_refusal() {
    make_profile modelbank 8400 e-demo
    make_staging_clone
    expect_die "DEMO_CLASS=e-demo" run_cli staging activate-modelbank
}

test_activation_extra_options_fail() {
    make_profile modelbank 8400 demo
    make_staging_clone
    expect_die "at most one option" run_cli staging activate-modelbank --expose --leave-unexposed
    expect_die "Unknown option" run_cli staging activate-modelbank --bogus
}

test_activation_originally_unexposed_never_exposed() {
    make_profile modelbank 8401 demo
    make_staging_clone
    echo "original-exposed=0
phase=quiesced
target-staging-sha=-
activated-staging-sha=-" > "$(activation_state)"
    start_swank_fake 11401 "$H/repos/staging/"
    sd_set_unit dataui@modelbank enabled active
    local out
    out=$(run_cli staging activate-modelbank --expose 2>&1) || fail "activation failed: $out"
    assert_contains "$out" "originally unexposed; a successful no-expose outcome"
    assert_eq "$(cat "$STUB/modelbank-origin")" "http://127.0.0.1:8401"
    assert_not_contains "$(cat "$H/haproxy/data-ui.map" 2>/dev/null)" "modelbank"
    assert_no_file "$(activation_state)" "record removed after a verified no-expose activation"
    cleanup_swank_fakes
}

test_activation_no_exposure_after_failed_health() {
    make_profile modelbank 8402 demo
    make_staging_clone
    set_fields modelbank domain=modelbank.demo.data-ui.com
    sd_set_unit dataui@modelbank enabled active
    echo "original-exposed=1
phase=quiesced
target-staging-sha=-
activated-staging-sha=-" > "$(activation_state)"
    # health fails: no swank fake, and /health fails
    printf '%s\n' "127.0.0.1:8402/health 503" > "$STUB/curl-responses"
    local out st
    out=$(CLI_HEALTH_TIMEOUT=3 run_cli staging activate-modelbank --expose 2>&1); st=$?
    rm -f "$STUB/curl-responses"
    (( st != 0 )) || fail "failed health must fail the activation closed"
    assert_not_contains "$(cat "$H/haproxy/data-ui.map" 2>/dev/null)" "modelbank" \
        "no exposure after a failed health check"
    assert_contains "$out" "did not verify"
}

test_activation_protocol_mismatch_blocks_expose() {
    make_profile modelbank 8403 demo
    make_staging_clone
    set_fields modelbank domain=modelbank.demo.data-ui.com
    # Bootstrap production FIRST from a clean public/master, then plant
    # an old protocol line ON public/master: the readiness check does a
    # refs-only fetch of public/master and must see the mismatch. (The
    # plant must come after the deploy — deploying from the poisoned
    # source would fail at the production script's own marker check.)
    default_fields
    CLI_DEPLOY_HOST="$REAL_HOST" expect_ok run_cli deploy todos
    git -C "$H/seed" checkout -q -b proto
    mkdir -p "$H/seed/scripts/lib"
    printf 'DATA_UI_REEXEC_PROTOCOL=99\n' > "$H/seed/scripts/lib/checkout.sh"
    git -C "$H/seed" add -A
    git -C "$H/seed" -c user.email=t@t -c user.name=t commit -qm "old protocol"
    git -C "$H/seed" push -q "$H/public.git" +HEAD:refs/heads/master
    git -C "$H/seed" checkout -q master
    echo "original-exposed=1
phase=quiesced
target-staging-sha=-
activated-staging-sha=-" > "$(activation_state)"
    start_swank_fake 11403 "$H/repos/staging/"
    sd_set_unit dataui@modelbank enabled active
    local out st
    out=$(run_cli staging activate-modelbank --expose 2>&1); st=$?
    cleanup_swank_fakes
    (( st != 0 )) || fail "protocol mismatch must block --expose"
    assert_contains "$out" "protocol mismatch"
    assert_not_contains "$(cat "$H/haproxy/data-ui.map" 2>/dev/null)" "modelbank"
}

test_activation_full_cycle_and_fast_path() {
    make_profile modelbank 8404 demo
    make_staging_clone
    # production must exist: the --expose readiness check fetches
    # public/master through it
    default_fields
    CLI_DEPLOY_HOST="$REAL_HOST" expect_ok run_cli deploy todos
    # a model in staging so expose can read its domain: the field read
    # goes through the ros stub (set_fields below) — planting a real
    # models/modelbank.lisp would leave an UNTRACKED file in the
    # staging clone and abort every later update's clean check
    set_fields modelbank domain=modelbank-p.demo.data-ui.com \
        domain-stg=gallery.demo.data-ui.com
    echo "original-exposed=1
phase=quiesced
target-staging-sha=-
activated-staging-sha=-" > "$(activation_state)"
    start_swank_fake 11404 "$H/repos/staging/"
    sd_set_unit dataui@modelbank enabled active
    local out
    out=$(run_cli staging activate-modelbank --leave-unexposed 2>&1) \
        || fail "activation failed: $out"
    assert_contains "$out" "phase=activated"
    assert_contains "$(cat "$(activation_state)")" "original-exposed=1"
    assert_eq "$(cat "$STUB/modelbank-origin")" "https://gallery.demo.data-ui.com" \
        "the hidden restart must already use the public staging domain"
    assert_not_contains "$(cat "$H/haproxy/data-ui.map" 2>/dev/null)" "modelbank"
    # --expose uses the fast path (no second restart)
    local restarts_before
    restarts_before=$(grep_systemctl "restart dataui@modelbank" | wc -l)
    out=$(run_cli staging activate-modelbank --expose 2>&1) \
        || fail "expose fast path failed: $out"
    assert_contains "$out" "fast path"
    assert_eq "$(grep_systemctl "restart dataui@modelbank" | wc -l)" "$restarts_before" \
        "never restarts a healthy current Model Bank just to expose"
    assert_contains "$(cat "$H/haproxy/data-ui.map")" \
        "gallery.demo.data-ui.com dataui-profile-modelbank"
    assert_no_file "$(activation_state)" "record removed after verified final exposure"
    # a later update invalidates the fast path: state reappears quiesced
    out=$(run_cli staging update 2>&1) || fail "later update failed: $out"
    assert_file "$(activation_state)" "update re-quiesces the record"
    assert_contains "$(cat "$(activation_state)")" "phase=quiesced"
    # Single-step activation after an update, this time with a changed
    # domain and no explicit :domain-stg.
    set_fields modelbank domain=bank.demo.data-ui.com domain-stg=NIL
    expect_ok run_cli staging activate-modelbank --expose
    assert_eq "$(cat "$STUB/modelbank-origin")" "https://bank-stg.demo.data-ui.com"
    assert_contains "$(cat "$H/haproxy/data-ui.map")" \
        "bank-stg.demo.data-ui.com dataui-profile-modelbank"
    cleanup_swank_fakes
}

test_activation_stale_origin_blocks_expose() {
    make_profile modelbank 8406 demo
    make_staging_clone
    default_fields
    CLI_DEPLOY_HOST="$REAL_HOST" expect_ok run_cli deploy todos
    set_fields modelbank domain=modelbank.demo.data-ui.com
    sd_set_unit dataui@modelbank enabled active
    start_swank_fake 11406 "$H/repos/staging/"
    expect_ok run_cli profile expose modelbank
    expect_ok run_cli staging activate-modelbank --leave-unexposed
    # A healthy process with the wrong origin, despite a good profile
    # on disk. The fast path must check what the server actually serves.
    echo "http://127.0.0.1:8406" > "$STUB/modelbank-origin"
    expect_die "robots.txt" run_cli staging activate-modelbank --expose
    assert_not_contains "$(cat "$H/haproxy/data-ui.map")" "modelbank"
    assert_no_file "$H/haproxy/conf.d/dataui-profile-modelbank.cfg"
    assert_file "$(activation_state)"
    cleanup_swank_fakes
}

test_activation_modelbank_own_row() {
    # The setup of test_activation_full_cycle_and_fast_path, with the
    # credentials and the fake Model Bank: once the restarted unit is
    # verified, Model Bank's own row is brought to the code at the
    # staging HEAD; the --expose fast path that follows restarts
    # nothing, and reaches no /api/.
    make_profile modelbank 8404 demo
    make_staging_clone
    # production must exist: the --expose readiness check fetches
    # public/master through it
    default_fields
    CLI_DEPLOY_HOST="$REAL_HOST" expect_ok run_cli deploy todos
    set_fields modelbank domain=modelbank-p.demo.data-ui.com \
        domain-stg=gallery.demo.data-ui.com
    echo "original-exposed=1
phase=quiesced
target-staging-sha=-
activated-staging-sha=-" > "$(activation_state)"
    # The Swank fake listens on 4199 rather than the profile's own
    # 11404 (HTTP_PORT + 3000): in an item's clone the suite runs as the
    # loop user, whose loopback guard refuses every local port outside
    # the item bands (Swank 4112-4199), so the Swank fakes of the other
    # activation tests, all on 114xx, cannot be reached there. The
    # profile's SWANK_PORT line is what verify_modelbank_identity reads.
    sed -i 's/^SWANK_PORT=.*/SWANK_PORT=4199/' "$H/state/profiles/modelbank/profile.env"
    start_swank_fake 4199 "$H/repos/staging/"
    sd_set_unit dataui@modelbank enabled active
    # The row of models/modelbank.lisp, behind the staging HEAD.
    modelbank_creds
    start_modelbank_fake "http://127.0.0.1:8404"
    local old version head
    old=$(modelbank_older_code modelbank)
    version=$(modelbank_model_field "$H/repos/staging/models/modelbank.lisp" version)
    head=$(git -C "$H/repos/staging" rev-parse HEAD)
    modelbank_fake_row "Model Bank" "$old"
    local out
    out=$(run_cli staging activate-modelbank --leave-unexposed 2>&1) \
        || fail "activation failed: $out"
    assert_contains "$out" "modelbank activated at"
    assert_line_before 'modelbank activated at' 'Model Bank: modelbank' "$out" \
        "the row is written after the restart verified"
    assert_contains "$out" "Model Bank: modelbank — row \"Model Bank\" updated to the deployed code (v0.0 → v${version}); old-code note \"Model code before v${version}: v0.0\"." \
        "Model Bank's own row, by the code's declared :name"
    cmp -s <(jq -j '.[0].model' "$STUB/modelbank/models.json") \
        <(git -C "$H/repos/staging" show "${head}:models/modelbank.lisp") \
        || fail "the row holds the model file at the staging HEAD, byte for byte"
    assert_contains "$out" "left unexposed" "... and the activation went on to its own outcome"
    # --expose takes the fast path: no restart, no /api/ call.
    local calls
    calls=$(modelbank_fake_calls | wc -l)
    out=$(run_cli staging activate-modelbank --expose 2>&1) \
        || fail "expose fast path failed: $out"
    assert_contains "$out" "fast path"
    assert_not_contains "$out" "Model Bank: modelbank" "no second outcome line"
    assert_eq "$(modelbank_fake_calls | wc -l)" "$calls" "the fast path makes no /api/ call"
    assert_no_file "$(activation_state)" "record removed after verified final exposure"
    assert_eq "$(modelbank_sync_temp_leftovers)" 0 "no temp directory left behind"
    cleanup_swank_fakes
}

test_activation_staging_then_production_order() {
    make_profile modelbank 8405 demo
    make_staging_clone
    echo "original-exposed=0
phase=quiesced
target-staging-sha=-
activated-staging-sha=-" > "$(activation_state)"
    # someone else holds PRODUCTION: activation must WAIT for it (staging
    # lock acquired first, production second — never deadlock).
    bash -c "exec {f}<>$H/repos/production.lock; flock -x \$f; sleep 2" &
    local holder=$!
    sleep 0.2
    start_swank_fake 11405 "$H/repos/staging/"
    sd_set_unit dataui@modelbank enabled active
    local out
    out=$(run_cli staging activate-modelbank 2>&1) || fail "activation failed: $out"
    kill "$holder" 2>/dev/null || true; wait "$holder" 2>/dev/null || true
    cleanup_swank_fakes
}

# ---------------------------------------------------------------------------
# Staging update: build, ops, restarts, timer
# ---------------------------------------------------------------------------

test_update_full_flow_default_private() {
    make_profile books 8500 demo
    sd_set_unit dataui@books enabled active
    local out
    out=$(run_cli staging update 2>&1) || fail "update failed: $out"
    assert_contains "$out" "remote/branch: private/master"
    assert_contains "$out" "Installed ops/profile-run.sh"
    assert_contains "$out" "daemon reloaded"
    assert_contains "$out" "journal identity + loopback /health OK"
    assert_contains "$out" "Model Bank:       pending activation"
    assert_file "$H/ops/profile-run.sh"
    assert_file "$H/systemd/dataui@.service"
    assert_contains "$(cat "$STUB/npm.log")" "npm ci (cwd=$H/repos/staging/web)"
    assert_contains "$(cat "$STUB/npm.log")" "npm run build"
    # timer restored to its captured state
    assert_contains "$out" "Timer restored: enabled=enabled active=active"
    # ops install precedes daemon-reload
    local first_install first_reload
    first_install=$(grep -n "install .*dataui@.service" "$STUB/sudo.log" | head -1 | cut -d: -f1)
    first_reload=$(grep -n "systemctl daemon-reload" "$STUB/sudo.log" | head -1 | cut -d: -f1)
    [[ -n "$first_install" && -n "$first_reload" && "$first_install" -lt "$first_reload" ]] \
        || fail "ops files must all be installed before daemon-reload"
}

test_update_explicit_source_and_generated_files_ignored() {
    make_staging_clone
    mkdir -p "$H/repos/staging/web/dist" "$H/repos/staging/web/node_modules/p"
    echo x > "$H/repos/staging/web/dist/app.js"
    echo x > "$H/repos/staging/web/node_modules/p/index.js"
    local out
    out=$(run_cli staging update --from private/master 2>&1) || fail "update failed: $out"
    assert_file "$H/repos/staging/web/dist/app.js" "ignored outputs survive"
}

test_update_lockfile_required() {
    make_staging_clone
    # the lockfile must be missing from the SOURCE revision — deleting
    # it from the working tree would only dirty the clone and die at
    # the clean check before the child's npm ci guard ever runs
    git -C "$H/repos/staging" rm -q web/package-lock.json
    git -C "$H/repos/staging" -c user.email=t@t -c user.name=t commit -qm "no lockfile"
    git -C "$H/repos/staging" push -q "$H/private.git" HEAD:refs/heads/master
    local out st
    out=$(run_cli staging update 2>&1); st=$?
    (( st != 0 )) || fail "missing lockfile must fail the update"
    assert_contains "$out" "package-lock.json"
    assert_eq "$(stub_count 'systemctl restart dataui@' "$STUB/systemctl.log")" 0 \
        "nothing restarted after a build failure"
}

test_update_two_consecutive_builds() {
    make_staging_clone
    run_cli staging update >/dev/null 2>&1 || fail "first update failed"
    local out
    out=$(run_cli staging update 2>&1) || fail "second update failed: $out"
    assert_contains "$out" "Staging update complete"
}

test_update_gate_stops_at_first_failure() {
    make_profile books 8501 demo
    make_profile chores 8502 demo
    sd_set_unit dataui@books enabled active
    sd_set_unit dataui@chores enabled active
    # books never logs its startup identity
    mkdir -p "$STUB/journal-silent"
    touch "$STUB/journal-silent/dataui@books.service"
    local out st
    out=$(CLI_HEALTH_TIMEOUT=4 run_cli staging update 2>&1); st=$?
    rm -rf "$STUB/journal-silent"
    (( st != 0 )) || fail "a failed gate must fail the update"
    assert_contains "$out" "dataui@books"
    assert_not_contains "$(grep_systemctl "restart dataui@chores" | head -1 || true)" "restart" \
        "no later profile restarted after a health failure"
    assert_contains "$out" "no second pass"
}

test_update_no_lifecycle_verbs() {
    make_profile books 8503 demo
    sd_set_unit dataui@books enabled active
    run_cli staging update >/dev/null 2>&1 || fail "update failed"
    local log; log=$(cat "$STUB/systemctl.log")
    assert_not_contains "$log" "enable --now dataui@"
    assert_not_contains "$log" "stop dataui@books"
    assert_not_contains "$log" "start dataui-reset.service"
    assert_not_contains "$log" "disable dataui@"
    assert_contains "$log" "restart dataui@books"
}

test_update_untouched_disabled_profiles() {
    make_profile books 8504 demo
    make_profile asleep 8505 demo
    sd_set_unit dataui@books enabled active
    sd_set_unit dataui@asleep disabled inactive
    run_cli staging update >/dev/null 2>&1 || fail "update failed"
    assert_not_contains "$(cat "$STUB/systemctl.log")" "restart dataui@asleep"
    assert_eq "$(sd_unit_state dataui@asleep)" "disabled inactive dead0000beef" "left as-is"
}

test_update_modelbank_rows_after_the_gates() {
    # The setup of test_update_full_flow_default_private — books
    # active, gated and restarted — with a modelbank profile (its
    # loopback port is where the step speaks while Model Bank is
    # quiesced). Without the credentials file the flow is today's plus
    # one skipped line; with them, each restarted profile's model row
    # is written once, after the last gate, before the summary — which
    # keeps its Model Bank line: Model Bank's own row waits for the
    # activation.
    make_profile books 8500 demo
    make_profile modelbank 8400 demo
    sd_set_unit dataui@books enabled active
    sd_set_unit dataui@modelbank disabled inactive
    start_modelbank_fake "http://127.0.0.1:8400"
    local out sha
    out=$(run_cli staging update 2>&1) || fail "update failed: $out"
    assert_contains "$out" "journal identity + loopback /health OK"
    assert_contains "$out" "Restarted (all gates passed): books"
    assert_contains "$out" "Model Bank:       pending activation"
    local skipped="Model Bank: skipped — no credentials file at $H/state/modelbank-sync.env; rows not updated."
    assert_contains "$out" "$skipped" "without the file: the skipped line"
    assert_line_after '^Restarted \(all gates passed\)' "$skipped" "$out" "... after the last gate"
    assert_line_before "$skipped" '^Staging update complete' "$out" "... and before the summary"
    assert_not_contains "$out" "WARNING: Model Bank:" "and nothing warns"
    assert_eq "$(modelbank_fake_calls | wc -l)" 0 "no /api/ call without the file"
    # With the file: the books row holds older code.
    modelbank_creds
    local old version
    old=$(modelbank_older_code books)
    version=$(modelbank_model_field "$H/repos/staging/models/books.lisp" version)
    modelbank_fake_row "Books" "$old"
    sha=$(private_master_sha)
    out=$(run_cli staging update 2>&1) || fail "update with the file failed: $out"
    local updated="Model Bank: dataui@books — row \"Books\" updated to the deployed code (v0.0 → v${version}); old-code note \"Model code before v${version}: v0.0\"."
    assert_contains "$out" "$updated" "the restarted profile's row, by its profile's label"
    assert_line_after '^Restarted \(all gates passed\)' "$updated" "$out" "the row is written after the last gate"
    assert_line_before "$updated" '^Staging update complete' "$out" "... and before the summary"
    assert_contains "$out" "Model Bank:       pending activation" "the summary keeps its Model Bank line"
    assert_not_contains "$out" "Model Bank: skipped" "... and the skipped line is gone"
    assert_not_contains "$out" "WARNING: Model Bank:" "and nothing warns"
    cmp -s <(jq -j '.[0].model' "$STUB/modelbank/models.json") \
        <(git -C "$H/repos/staging" show "${sha}:models/books.lisp") \
        || fail "the row holds the model file at the staging SHA, byte for byte"
    assert_contains "$(jq -r '.[0].summary' "$STUB/modelbank/notes.json")" \
        "staging update private/master @ ${sha:0:12}: v0.0 → v${version}." "the note's summary names the update and its SHA"
    assert_eq "$(modelbank_fake_writes)" 2 "one note and one update, once"
    assert_eq "$(modelbank_sync_temp_leftovers)" 0 "no temp directory left behind"
}

test_update_activating_profile_aborts() {
    make_profile books 8506 demo
    sd_set_unit dataui@books enabled activating
    expect_die "activating" run_cli staging update
}

# ---------------------------------------------------------------------------
# Pre-warm and health gates
# ---------------------------------------------------------------------------

test_prewarm_failure_installs_nothing() {
    make_staging_clone
    echo ok > "$STUB/ros-prewarm-fails"
    local out st
    out=$(run_cli staging update 2>&1); st=$?
    rm -f "$STUB/ros-prewarm-fails"
    (( st != 0 )) || fail "pre-warm failure must fail the update"
    assert_contains "$out" "pre-warm load failed"
    assert_eq "$(ls "$H/systemd" 2>/dev/null | wc -l)" 0 "no ops installed"
    assert_eq "$(stub_count 'restart dataui@' "$STUB/systemctl.log")" 0
}

test_prewarm_elapsed_printed() {
    make_staging_clone
    local out
    out=$(run_cli staging update 2>&1) || fail "update failed: $out"
    assert_contains "$out" "Pre-warm complete in"
}

test_healthgate_slow_unit_passes_within_deadline() {
    make_profile books 8507 demo
    sd_set_unit dataui@books enabled active
    # /health answers 200 only from the 2nd poll on
    cat > "$STUB/hooks/curl-8507" <<'EOF'
f="$STUB/curl-count-8507"
n=$(cat "$f" 2>/dev/null || echo 0); n=$((n+1)); echo "$n" > "$f"
if (( n < 2 )); then printf '503\n' > "$STUB/curl-override-8507"; else rm -f "$STUB/curl-override-8507"; fi
exit 0
EOF
    local out
    out=$(CLI_HEALTH_TIMEOUT=20 run_cli staging update 2>&1) || fail "slow unit should pass: $out"
    assert_contains "$out" "loopback /health OK"
    rm -f "$STUB/hooks/curl-8507"
}

test_healthgate_invocation_change_mid_poll_fails() {
    make_profile books 8508 demo
    sd_set_unit dataui@books enabled active
    # the unit crash-restarts on its first health poll
    cat > "$STUB/hooks/curl-8508" <<'EOF'
if [[ ! -f "$STUB/did-restart-8508" ]]; then
    touch "$STUB/did-restart-8508"
    bash -c '
        sleep 1
        source "'"$H"'/repos/staging/scripts/lib/checkout.sh" >/dev/null 2>&1 || true
        exit 0' >/dev/null 2>&1
    # bump the invocation id directly in the state file
    f="$STUB/systemd-units/dataui@books.service"
    read -r e a i < "$f"; echo "$e $a ff00ff00ff00" > "$f"
fi
exit 0
EOF
    chmod +x "$STUB/hooks/curl-8508"
    local out st
    out=$(CLI_HEALTH_TIMEOUT=6 run_cli staging update 2>&1); st=$?
    rm -f "$STUB/hooks/curl-8508" "$STUB/did-restart-8508"
    (( st != 0 )) || fail "a crash-restart during the poll must fail the gate"
    assert_contains "$out" "InvocationID of dataui@books changed"
}

test_journal_identity_line_matches_gate_contract() {
    # The staging health gate greps the fixed string
    # "profile-run: checkout: <checkout>"; ops/profile-run.sh must emit
    # exactly that. Cross-checks the real producer against the gate's
    # contract: during the 2026-11-05 cutover the echo carried a
    # [$PROFILE] segment, the fixed-string grep could never match, and
    # the gate read 0/0/0 against a healthy unit for the full deadline.
    local line emitted
    line=$(grep -m1 '^echo "profile-run' "$REPO_ROOT/ops/profile-run.sh")
    [[ -n "$line" ]] || fail "ops/profile-run.sh lost its journal-identity echo"
    emitted=$(PROFILE=books DATA_UI_CHECKOUT=/data/data-ui/repos/staging \
                  bash -c "$line")
    assert_contains "$emitted" "profile-run: checkout: /data/data-ui/repos/staging" \
        "the identity echo must match the gate's fixed-string grep (scripts/data-ui)"
    grep -qF '"profile-run: checkout: ' "$REPO_ROOT/scripts/data-ui" \
        || fail "the gate's journal-identity grep changed; update ops/profile-run.sh to match"
}

test_healthgate_pre_restart_lines_cannot_satisfy() {
    make_profile books 8509 demo
    sd_set_unit dataui@books enabled active
    # OLD journal lines with the right markers exist before the restart…
    sd_journal_append dataui@books.service \
        "profile-run: checkout: $H/repos/staging" \
        "DATA-UI-ASDF-SOURCE=$H/repos/staging/"
    # …but the restarted unit never logs anything new (silent template),
    # and /health stays down: only the CURRENT invocation's lines count.
    mkdir -p "$STUB/journal-silent"
    touch "$STUB/journal-silent/dataui@books.service"
    printf '%s\n' "127.0.0.1:8509/health 503" > "$STUB/curl-responses"
    local out st
    out=$(CLI_HEALTH_TIMEOUT=3 run_cli staging update 2>&1); st=$?
    rm -rf "$STUB/journal-silent" "$STUB/curl-responses"
    (( st != 0 )) || fail "stale pre-restart lines must not satisfy the gate"
}

# ---------------------------------------------------------------------------
# systemd fake injections
# ---------------------------------------------------------------------------

test_sd_timer_combinations_restored_exactly() {
    local combo
    for combo in "enabled active" "enabled inactive" "disabled active" "disabled inactive"; do
        rm -rf "$H/repos/staging"; : > "$STUB/systemctl.log"
        sd_set_unit dataui-reset.timer $combo
        local out
        out=$(run_cli staging update 2>&1) || fail "update failed for [$combo]: $out"
        assert_eq "$(sd_unit_state dataui-reset.timer)" "$combo dead0000beef" "restored [$combo]"
    done
}

test_sd_unknown_timer_states_fail_untouched() {
    local st_val
    for st_val in masked runtime not-found unknown; do
        rm -rf "$H/repos/staging"
        echo "$st_val active inv" > "$STUB/systemd-units/dataui-reset.timer"
        local out stt
        out=$(run_cli staging update 2>&1); stt=$?
        (( stt != 0 )) || fail "[$st_val] is-enabled must fail untouched"
        assert_no_dir "$H/repos/staging" "[$st_val] no clone"
    done
}

test_sd_reset_service_states() {
    # active and activating both wait then proceed once the reset
    # finishes — the flipper marks the service inactive mid-wait (a
    # static state never finishes; the real poll sleeps 10s, the flip
    # lands at 3s: after the waiting message, before the first poll)
    local s
    for s in active activating; do
        rm -rf "$H/repos/staging"
        sd_set_unit "dataui-reset.service" "disabled" "$s"
        bash -c "sleep 3; printf 'disabled inactive flip0000done\n' > '$STUB/systemd-units/dataui-reset.service'" &
        local flipper=$!
        local out
        out=$(run_cli staging update 2>&1) || fail "[$s] should wait then proceed: $out"
        kill "$flipper" 2>/dev/null || true; wait "$flipper" 2>/dev/null || true
        assert_contains "$out" "waiting up to 15 minutes"
    done
    for s in failed deactivating unknown; do
        rm -rf "$H/repos/staging"
        sd_set_unit "dataui-reset.service" "disabled" "$s"
        expect_die "failing closed" run_cli staging update
    done
}

test_sd_reset_becoming_active_at_final_check_aborts() {
    # systemd catch-up: pausing the timer starts the reset service —
    # the pre-pause wait saw inactive, and the post-pause recheck must
    # abort (a reset that started during the pause). No staging clone:
    # the abort precedes any fetch.
    cat > "$STUB/hooks/dataui-reset.timer.on-stop" <<'EOF'
echo "enabled activating catchup00001" > "$STUB/systemd-units/dataui-reset.service"
EOF
    chmod +x "$STUB/hooks/dataui-reset.timer.on-stop"
    local out st
    out=$(run_cli staging update 2>&1); st=$?
    rm -f "$STUB/hooks/dataui-reset.timer.on-stop"
    (( st != 0 )) || fail "a reset becoming active at the final check must abort"
    assert_contains "$out" "A reset started around the timer pause"
    assert_no_dir "$H/repos/staging" "aborted before fetch/clone"
}

test_sd_reset_running_at_final_check_aborts() {
    # same window, but the catch-up reset is already running (active,
    # not just activating) when the final check looks
    cat > "$STUB/hooks/dataui-reset.timer.on-stop" <<'EOF'
echo "enabled active catchup00002" > "$STUB/systemd-units/dataui-reset.service"
EOF
    chmod +x "$STUB/hooks/dataui-reset.timer.on-stop"
    local out st
    out=$(run_cli staging update 2>&1); st=$?
    rm -f "$STUB/hooks/dataui-reset.timer.on-stop"
    (( st != 0 )) || fail "a reset running at the final check must abort"
    assert_contains "$out" "A reset started around the timer pause"
    assert_no_dir "$H/repos/staging" "aborted before fetch/clone"
}

test_sd_missing_lock_root_fails() {
    # CHECKOUT_LOCK_ROOT under a regular file: mkdir -p fails
    echo x > "$H/notadir"
    local out st
    out=$(run_cmdline env CHECKOUT_LOCK_ROOT="$H/notadir/sub" run_cli staging update 2>&1); st=$?
    (( st != 0 )) || fail "unwritable lock root must fail"
}

test_sd_npm_failure_no_ops() {
    make_staging_clone
    echo ok > "$STUB/npm-fails"
    local out st
    out=$(run_cli staging update 2>&1); st=$?
    rm -f "$STUB/npm-fails"
    (( st != 0 )) || fail "npm failure must fail the update"
    assert_eq "$(ls "$H/ops" 2>/dev/null | wc -l)" 0 "no ops installed"
}

test_sd_install_failure_reports_changed_destinations() {
    make_staging_clone
    # a read-only unit destination directory: the per-file install fails
    # PARTWAY (the three lib destinations already changed; note a
    # planted directory at a destination would NOT fail — mv -f nests
    # the file inside it), and the failure must report them and name
    # the recovery
    chmod a-w "$H/systemd"
    local out st
    out=$(run_cli staging update 2>&1); st=$?
    chmod u+w "$H/systemd"
    (( st != 0 )) || fail "install failure must fail the update"
    assert_contains "$out" "ops install"
    assert_contains "$out" "Destinations already changed"
    assert_contains "$out" "profile-run.sh"
    assert_contains "$out" "rerunning 'scripts/data-ui staging update'"
}

test_sd_daemon_reload_failure() {
    make_staging_clone
    echo ok > "$STUB/systemctl-fails"
    local out st
    out=$(run_cli staging update 2>&1); st=$?
    rm -f "$STUB/systemctl-fails"
    (( st != 0 )) || fail "daemon-reload failure must fail the update"
    assert_eq "$(stub_count 'restart dataui@' "$STUB/systemctl.log")" 0 \
        "no restarts after daemon-reload failure"
}

test_sd_restoration_failure_after_failed_stop() {
    # the timer stop FAILS and later restoration also fails: loud exit
    sd_set_unit dataui-reset.timer enabled active
    cat > "$STUB/hooks/timer-stop-fails" <<'EOF'
echo x
EOF
    # make systemctl stop fail for the timer only, then enable fail too
    sed -i 's/^    stop)$/    stop)\n        [[ -f "$STUB\/stop-fails" \&\& "$u" == "dataui-reset.timer" ]] \&\& exit 1;/' \
        "$H/bin/systemctl" 2>/dev/null || true
    echo ok > "$STUB/stop-fails"
    echo ok > "$STUB/systemctl-fails"
    local out st
    out=$(run_cli staging update 2>&1); st=$?
    rm -f "$STUB/stop-fails" "$STUB/systemctl-fails"
    (( st != 0 )) || fail "failed restoration must exit nonzero"
    assert_contains "$out" "WARNING: stopping dataui-reset.timer returned nonzero"
}

# ---------------------------------------------------------------------------
# e-demo reset guard
# ---------------------------------------------------------------------------

test_reset_noargs_under_held_lock_refuses() {
    make_staging_clone
    make_profile todos 8600 e-demo
    bash -c "exec {f}<>$H/repos/staging.lock; flock -x \$f; sleep 3" &
    local holder=$!
    sleep 0.2
    local out st
    out=$(run_cli e-demo reset 2>&1); st=$?
    kill "$holder" 2>/dev/null || true; wait "$holder" 2>/dev/null || true
    (( st != 0 )) || fail "no-args reset must refuse under the staging lock"
    assert_contains "$out" "staging update appears to be in progress"
    assert_not_contains "$(cat "$STUB/systemctl.log" 2>/dev/null)" "start dataui-reset.service" \
        "the service was never started"
}

test_reset_stale_installed_script_installs_nothing() {
    make_staging_clone
    make_profile todos 8601 e-demo
    echo "old" > "$H/ops/petting-zoo-reset.sh"
    chmod +x "$H/ops/petting-zoo-reset.sh"
    sd_set_unit "dataui-reset.service" disabled inactive
    # the verb must RUN the stale installed copy as-is — it never
    # reinstalls (ops installation belongs to 'staging update' alone);
    # the explicit-name path dies with "Reset failed" when it errors
    expect_die "Reset failed" run_cli demo reset modelbank
    # explicit-name e-demo reset runs the INSTALLED copy unchanged
    echo "#!/bin/bash
echo INSTALLED-RAN \"\$@\"" > "$H/ops/petting-zoo-reset.sh"
    chmod +x "$H/ops/petting-zoo-reset.sh"
    local out
    out=$(run_cli e-demo reset todos 2>&1) || fail "explicit reset failed: $out"
    assert_contains "$out" "INSTALLED-RAN todos"
    assert_contains "$(cat "$H/ops/petting-zoo-reset.sh")" "INSTALLED-RAN" "installed copy unchanged"
}

# ---------------------------------------------------------------------------
# Wrapper string/order checks + real two-checkout SBCL load test
# ---------------------------------------------------------------------------

test_wrapper_profile_run_string_order() {
    local pr="$H/seed/ops/profile-run.sh"
    local push_line require_line root_line
    # code-anchored patterns: the file's line-91 COMMENT mentions both
    # "asdf:*central-registry*" and "(require :data-ui)" and would
    # win every head -1 race
    push_line=$(grep -n "asdf:\*central-registry\*))'" "$pr" | head -1 | cut -d: -f1)
    require_line=$(grep -n -- "--eval '(require :data-ui)'" "$pr" | head -1 | cut -d: -f1)
    root_line=$(grep -n 'DATA-UI-PACKAGE-ROOT=' "$pr" | head -1 | cut -d: -f1)
    [[ -n "$push_line" && -n "$require_line" && "$push_line" -lt "$require_line" ]] \
        || fail "central-registry push must precede (require :data-ui)"
    [[ -n "$root_line" && "$root_line" -gt "$require_line" ]] \
        || fail "*package-root* must be read after (require :data-ui)"
    local reset="$H/seed/ops/petting-zoo-reset.sh"
    assert_contains "$(cat "$reset")" '"$DATA_UI_CHECKOUT/scripts/data-ui"' \
        "reset script calls the absolute staging script"
    assert_contains "$(cat "$H/seed/ops/dataui@.service")" "DATA_UI_CHECKOUT=/data/data-ui/repos/staging"
    assert_contains "$(cat "$H/seed/ops/dataui-reset.service")" "DATA_UI_CHECKOUT=/data/data-ui/repos/staging"
}

test_sbcl_two_checkout_load_contract() {
    if [[ "${RUN_SLOW_SBCL:-1}" != "1" ]]; then
        skip_test "RUN_SLOW_SBCL=0"
        return 0
    fi
    # A SECOND checkout with its own data-ui.asd AND lisp/ (a real clone,
    # not a copied .asd pointing at the first tree).
    git -C "$H" clone -q "$H/public.git" other
    assert_file "$H/other/data-ui.asd"
    assert_dir "$H/other/lisp"
    # The load contract's environment: every real entry point
    # (scripts/data-ui verbs, the profile-run wrapper via profile.env)
    # supplies DOCUMENT_ROOT and FS_TEMP_DIRECTORY — lisp/data-ui.lisp
    # probe-files both at load time and errors when missing. A bare
    # `ros run` must mirror that with state dirs outside the checkout
    # (the profile.env pattern; the script's dev-tree default
    # tests/shared-files/ is gitignored and never reaches a clone).
    mkdir -p "$H/work/load-files" "$H/work/load-temp"
    local out st
    # stdin is /dev/null on both loads: the last --eval quits only on a
    # mismatch, so a good load ends in `ros run`'s REPL. Headless that
    # is an immediate EOF (exit 0); with a terminal on stdin the run
    # sat at an invisible prompt, its `* ` captured with the rest
    # (2026-12-28, from vterm).
    out=$(cd "$H/other" && DATA_UI_EXPECTED_CHECKOUT="$H/other" \
        DOCUMENT_ROOT="$H/work/load-files" \
        FS_TEMP_DIRECTORY="$H/work/load-temp" \
        ros run -- --disable-debugger \
        --eval '(let ((c (uiop:getenv "DATA_UI_EXPECTED_CHECKOUT")))
                  (push (uiop:ensure-directory-pathname c) asdf:*central-registry*))' \
        --eval '(asdf:clear-system :data-ui)' \
        --eval '(require :data-ui)' \
        --eval '(let* ((expected (uiop:getenv "DATA_UI_EXPECTED_CHECKOUT"))
                       (want (concatenate (quote string) (string-right-trim "/" expected) "/"))
                       (src (namestring (truename (asdf:system-source-directory :data-ui))))
                       (root (namestring (truename data-ui::*package-root*))))
                  (format t "DATA-UI-ASDF-SOURCE=~a~%" src)
                  (format t "DATA-UI-PACKAGE-ROOT=~a~%" root)
                  (unless (and (equal src want) (equal root want))
                    (format *error-output* "FATAL: ~a vs ~a / ~a~%" src root want)
                    (uiop:quit 3)))' 2>&1 </dev/null); st=$?
    (( st == 0 )) || fail "two-checkout load contract failed: $out"
    assert_contains "$out" "DATA-UI-ASDF-SOURCE=$H/other/"
    assert_contains "$out" "DATA-UI-PACKAGE-ROOT=$H/other/"
    # NEGATIVE: expecting the FIRST checkout while loading the second
    # must abort (exit 3). The push reads its own variable: pushing the
    # CLAIMED checkout would make ASDF load it and the guard could
    # never fire — the induced mismatch (push other, claim devclone) is
    # exactly the accident the real guard exists to catch.
    out=$(cd "$H/other" && DATA_UI_EXPECTED_CHECKOUT="$H/devclone" \
        DATA_UI_LOAD_FROM="$H/other" \
        DOCUMENT_ROOT="$H/work/load-files" \
        FS_TEMP_DIRECTORY="$H/work/load-temp" \
        ros run -- --disable-debugger \
        --eval '(let ((c (uiop:getenv "DATA_UI_LOAD_FROM")))
                  (push (uiop:ensure-directory-pathname c) asdf:*central-registry*))' \
        --eval '(asdf:clear-system :data-ui)' \
        --eval '(require :data-ui)' \
        --eval '(let* ((expected (uiop:getenv "DATA_UI_EXPECTED_CHECKOUT"))
                       (want (concatenate (quote string) (string-right-trim "/" expected) "/"))
                       (src (namestring (truename (asdf:system-source-directory :data-ui))))
                       (root (namestring (truename data-ui::*package-root*))))
                  (unless (and (equal src want) (equal root want))
                    (format *error-output* "FATAL: isolation~%")
                    (uiop:quit 3)))' 2>&1 </dev/null); st=$?
    (( st == 3 )) || fail "wrong-checkout guard must exit 3 (got $st)"
    assert_contains "$out" "FATAL: isolation"
}

# ---------------------------------------------------------------------------
# Two production sites: site identity, production-only boundary,
# forwarder entry-env, the registry path, gates/guard, release records
# and the manifest, cutover, rebirth, the backup recover verbs, and
# the AWS operator script's fence.
# ---------------------------------------------------------------------------

SITE_MARKER() { echo "$H/state/site"; }

write_site_marker() { printf '%s\n' "${1:-prod-2}" > "$(SITE_MARKER)"; }

run_prod2() {
    # A prod-2-shaped CLI run: the marker arms apply_site_defaults
    # (IMAGE_REGISTRY, SITE_DNS_MODE/ZONE_ID, SITE_STATE_URI,
    # SITE_PRODUCTION_ONLY); DEPLOY_HOST/K3D_CLUSTER are pinned to the
    # site so the harness's evo-x2 pins do not win; SITE_PUBLIC_IP
    # stands in for IMDS.
    ( eval "$(cli_env_statements)"
      export DEPLOY_HOST=prod-2 K3D_CLUSTER=prod-2 AWS_REGION=us-east-1
      export SITE_PUBLIC_IP="${SITE_PUBLIC_IP:-203.0.113.10}"
      cd "${CLI_CWD:-$H/work}" || exit 1
      subject_exec "$H/devclone/scripts/data-ui" "$@" )
}

expected_ref() { # expected_ref MODEL — the content-addressed image ref
    # Needs the production clone present (the deploy's selection
    # fast-forwards it; tests that call this before any deploy create
    # it first — under the `public` remote name ensure_checkout
    # expects, never origin).
    [[ -d "$H/repos/production/.git" ]] || git -C "$H" clone -q -o public "$H/public.git" repos/production
    local arch
    case "$(uname -m)" in
        aarch64) arch=arm64 ;;
        *)       arch=amd64 ;;
    esac
    local sha msha
    sha=$(prod_sha)
    msha=$(git -C "$H/repos/production" show "${sha}:models/$1.lisp" | sha256sum | cut -d' ' -f1)
    echo "232168665831.dkr.ecr.us-east-1.amazonaws.com/data-ui/$1:deploy-${arch}-${sha}-${msha}"
}

seed_ecr_image() { # seed_ecr_image REF — the image exists in ECR
    mkdir -p "$STUB"
    [[ -f "$STUB/ecr-images" ]] || : > "$STUB/ecr-images"
    echo "$1" >> "$STUB/ecr-images"
}

prod2_deploy() { # prod2_deploy MODEL — a green prod-2 deploy
    default_fields >/dev/null
    run_prod2 deploy "$1"
}

r53_zone() { echo "$STUB/r53/Z0152779JVWMFEK6RAKU.json"; }

r53_put_record() { # r53_put_record NAME TYPE VALUE — add/replace in the zone fixture
    mkdir -p "$STUB/r53"
    local zone
    zone="$(r53_zone)"
    if [[ -s "$zone" ]]; then
        jq --arg n "$1." --arg t "$2" --arg v "$3" \
           'map(select(.Name != $n)) + [{"Name": $n, "Type": $t, "TTL": 300,
                                        "ResourceRecords": [{"Value": $v}]}]' \
           "$zone" > "${zone}.tmp" && mv "${zone}.tmp" "$zone"
    else
        jq -n --arg n "$1." --arg t "$2" --arg v "$3" \
           '[{"Name": $n, "Type": $t, "TTL": 300, "ResourceRecords": [{"Value": $v}]}]' \
           > "$zone"
    fi
}

eip_row() { # eip_row IP INSTANCE — one address row for cutover
    jq -n --arg ip "$1" --arg i "$2" \
       '{Addresses: [{PublicIp: $ip, InstanceId: $i, AllocationId: "eipalloc-1"}]}' \
       > "$STUB/ec2-addresses.json"
    echo i-stub > "$STUB/imds-instance-id"
    echo tok > "$STUB/imds-token"
}

imds_ip() { echo "${1:-203.0.113.10}" > "$STUB/imds-public-ip"; echo tok > "$STUB/imds-token"; }

manifest_row() { # manifest_row MODEL DOMAIN ADDRESS [SITE]
    mkdir -p "$H/state/ops"
    jq -nc --arg m "$1" --arg s "${4:-prod-2}" --arg d "$2" --arg a "$3" \
       '{model:$m, site:$s, domain:$d, address:$a}' >> "$H/state/ops/prod-manifest.jsonl"
}

s3_state() { echo "$STUB/s3/data-ui-backups-232168665831/prod-2/site"; }

s3_put_state() { # s3_put_state KEY FILE — copy into the site's S3 prefix
    mkdir -p "$(s3_state)/$(dirname "$1")"
    cp "$2" "$(s3_state)/$1"
}

s3_get_state() { cat "$(s3_state)/$1" 2>/dev/null; }

release_json() { echo "$H/state/deploy/$1/release.json"; }

seed_release_record() { # seed_release_record MODEL [SOURCE] — a valid record
    local model="$1" source="${2:-canonical}"
    local sha msha
    sha=$(prod_sha)
    if [[ "$source" == vip ]]; then
        msha=$(sha256sum "$H/repos/production/models/local/$model.lisp" 2>/dev/null | cut -d' ' -f1)
    else
        msha=$(git -C "$H/repos/production" show "${sha}:models/$model.lisp" | sha256sum | cut -d' ' -f1)
    fi
    mkdir -p "$(dirname "$(release_json "$model")")"
    jq -n --arg m "$model" --arg site prod-2 \
        --arg image "$(expected_ref "$model")" --arg full_sha "$sha" \
        --arg msha "$msha" --arg source "$source" --arg version 1.0 \
        --arg domain "$model.demo.data-ui.com" --arg repl NIL \
        --arg at "2026-11-19T12:00:00Z" \
        '{model:$m, site:$site, image:$image, full_sha:$full_sha,
          model_sha256:$msha, source:$source, version:$version,
          domain:$domain, repl:$repl, deployed_at:$at}' \
        > "$(release_json "$model")"
}

test_site_marker_wins_and_invalid_dies() {
    make_staging_clone
    export STUB_NO_SSH_EXEC=1
    default_fields >/dev/null
    # No marker: today's behavior — deploy_outer sees hostname ==
    # DEPLOY_HOST and runs locally (no ssh).
    : > "$STUB/ssh.log"
    run_cli deploy todos >/dev/null 2>&1 || true
    assert_eq "$(wc -l < "$STUB/ssh.log")" "0" "no marker: local deploy, no forwarding"
    rm -rf "$H/repos/production"
    # Marker: local_site (prod-2) != DEPLOY_HOST (the real host) → the
    # thin forwarder fires even though the hostname matches; pinned to
    # prod-2 it forwards THERE.
    write_site_marker prod-2
    : > "$STUB/ssh.log"
    run_cli deploy todos >/dev/null 2>&1 || true
    assert_eq "$(wc -l < "$STUB/ssh.log")" "1" "marker: deploy forwards despite matching hostname"
    # From an UNSTAMPED host (the evo-x2 side), the explicit
    # DEPLOY_HOST=prod-2 deploy forwards to prod-2 itself.
    rm -f "$(SITE_MARKER)"
    rm -rf "$H/repos/production"
    : > "$STUB/ssh.log"
    expect_ok env CLI_DEPLOY_HOST=prod-2 STUB_NO_SSH_EXEC=1 run_cli deploy todos
    assert_contains "$(cat "$STUB/ssh.log")" "prod-2" "forwarded to prod-2 itself"
    # Invalid marker: die naming the file, before anything else.
    write_site_marker "Prod 2!"
    expect_die "Invalid site marker" run_cli field todos name
}

test_site_defaults_armed_by_marker() {
    # The site-keyed guards follow the marker: with prod-2 stamped and
    # DEPLOY_HOST left at the real host, deploy-bootstrap refuses
    # naming prod-2 as THIS host; with DEPLOY_HOST=prod-2 it matches
    # and runs (bootstraps); without the marker the same prod-2 pin
    # refuses the other way around.
    write_site_marker prod-2
    expect_die "must run on $REAL_HOST (this is prod-2)" \
        env CLI_DEPLOY_HOST="$REAL_HOST" run_cli deploy-bootstrap
    rm -f "$(SITE_MARKER)"
    expect_die "must run on prod-2 (this is $REAL_HOST)" \
        env CLI_DEPLOY_HOST=prod-2 run_cli deploy-bootstrap
}

test_site_envelope_host_check_follows_marker() {
    # The production envelope's host check keys on the marker: a
    # forged envelope from the production clone on a marked host with
    # DEPLOY_HOST=prod-2 passes the host check (and dies later, on the
    # SHA recheck — the load-bearing proof it got PAST the host line);
    # without the marker the same invocation dies on the wrong host.
    git -C "$H" clone -q "$H/public.git" repos/production
    write_site_marker prod-2
    expect_die "Checkout moved under the envelope" \
        env CLI_DEPLOY_HOST=prod-2 CLI_DATA_UI_STATE="$H/state" \
        run_prod_cli "__DATA_UI_REEXEC_V1__" production public master \
        1111111111111111111111111111111111111111 63 - none - - deploy todos
    rm -f "$(SITE_MARKER)"
    expect_die "wrong host" \
        env CLI_DEPLOY_HOST=prod-2 CLI_DATA_UI_STATE="$H/state" \
        run_prod_cli "__DATA_UI_REEXEC_V1__" production public master \
        1111111111111111111111111111111111111111 63 - none - - deploy todos
}

test_site_production_only_boundary() {
    make_staging_clone
    write_site_marker prod-2
    local out
    # Every staging-routable shape dies AT THE BOUNDARY: nonzero, the
    # production-only message, no routing line, no stub mutation. A psql
    # naming a profile or an stg:/itm:/dev: address is one of them; a
    # prd: target is not (the routing-shapes test below).
    local shape
    for shape in "staging update" "snapshot save name1 stg:books" \
                 "snapshot restore name1 stg:books" \
                 "snapshot sweep-orphans stg:books" \
                 "repl books" \
                 "db books" "psql books" "psql stg:books" "psql itm:x" "psql dev:books" \
                 "demo start x" "e-demo start x" \
                 "item start x" "item which x" \
                 "deploy-from-modelbank vipmb" \
                 "profile list" "profile expose books"; do
        : > "$STUB/kubectl.log"; : > "$STUB/sudo.log"; : > "$STUB/npm.log"
        out=$(run_prod2 $shape 2>&1); st=$?
        (( st != 0 )) || fail "production-only must refuse: ${shape}"
        assert_contains "$out" "is an evo-x2 verb" "refusal message for: ${shape}"
        assert_not_contains "$out" "Routing to the staging checkout" "no routing for: ${shape}"
        assert_eq "$(cat "$STUB/kubectl.log" "$STUB/sudo.log" "$STUB/npm.log" 2>/dev/null | wc -l)" "0" \
            "no mutation or stub calls for: ${shape}"
    done
    # The site rule: a snapshot operand naming evo-x2 dies at the same
    # boundary with its own message — needled on a phrase only it
    # carries (the message above already holds both "production-only"
    # and "evo-x2", and expect_die-style needles are substrings). A psql
    # target naming evo-x2 dies the same way, with psql's own message.
    for shape in "snapshot copy evo-x2:a b" "snapshot copy b evo-x2:a" \
                 "snapshot list evo-x2:" "snapshot save evo-x2:x prd:backlog" \
                 "psql evo-x2:prd:scenebook"; do
        : > "$STUB/ssh.log"; : > "$STUB/scp.log"
        out=$(run_prod2 $shape 2>&1); st=$?
        (( st != 0 )) || fail "a snapshot operand naming evo-x2 must be refused here: ${shape}"
        assert_contains "$out" "never with evo-x2" "the site rule's message for: ${shape}"
        assert_eq "$(cat "$STUB/ssh.log" "$STUB/scp.log" | wc -l)" "0" "no ssh or scp for: ${shape}"
    done
    # profile install-model never routes: it proceeds past the boundary
    # (into its own missing-model error, not the boundary's).
    out=$(run_prod2 profile install-model nosuch 2>&1); st=$?
    assert_not_contains "$out" "production-only" "install-model is exempt"
    assert_contains "$out" "No local model" "install-model still runs"
    # Unnamed dev verbs and non-stg snapshot addresses stay local
    # (they may fail inside the verb — no postgres here — but never on
    # the boundary).
    out=$(run_prod2 psql 2>&1) || true
    assert_not_contains "$out" "production-only" "unnamed psql stays local"
    out=$(run_prod2 snapshot save keep-x dev:books 2>&1) || true
    assert_not_contains "$out" "production-only" "dev: addresses are not boundary shapes"
    # The marker-unset twin: routing works again (the routing line
    # appears for a staging-routable shape).
    rm -f "$(SITE_MARKER)"
    out=$(run_cli profile list 2>&1) || true
    assert_contains "$out" "Routing to the staging checkout" "unset twin still routes"
}

test_site_production_only_boundary_routing_shapes() {
    # The remaining promised shapes: run_cli db / snapshot restore stg:
    # die at the boundary (the routing twins of the existing tests,
    # proven at the boundary's true place), while install-model and
    # prd: restores pass through it.
    write_site_marker prod-2
    expect_die "production-only" run_prod2 db todos
    expect_die "production-only" run_prod2 snapshot restore name1 stg:books
    expect_die "production-only" run_prod2 snapshot save name2 stg:books
    # prd: restore is a site-local shape: it passes the boundary and
    # dies inside the verb (no such snapshot), never on the boundary.
    local out
    out=$(run_prod2 snapshot restore nope prd:todos 2>&1); st=$?
    assert_not_contains "$out" "production-only" "prd: restores pass the boundary"
    (( st != 0 )) || fail "prd: restore of a missing snapshot must fail inside the verb"
    # A prd: psql target is a site-local shape too: bare or naming this
    # site, it passes the boundary and dies inside the verb (here: the
    # instance is not deployed) — before any question — and nothing
    # goes through ssh.
    : > "$STUB/ssh.log"
    for shape in "prd:todos" "prod-2:prd:todos"; do
        out=$(NO_TTY=1 run_prod2 psql "$shape" -c 'select 1' 2>&1); st=$?
        assert_not_contains "$out" "production-only" "a psql $shape target passes the boundary"
        assert_contains "$out" "No deployed instance 'todos' on this site" "and dies inside the verb"
        assert_not_contains "$out" "to confirm" "before any question"
        (( st != 0 )) || fail "psql $shape for an instance that is not deployed must fail"
    done
    assert_not_contains "$out" "An app on another site is named with it" \
        "a prefixed target gets the plain refusal"
    assert_eq "$(cat "$STUB/ssh.log")" "" "a prefix naming this site makes no ssh call"
    # The site rule keeps other production sites open and the site's
    # own pool local: neither is the boundary's to refuse — each dies
    # inside the verb instead — and the remote half answers here.
    export STUB_NO_SSH_EXEC=1
    out=$(run_prod2 snapshot copy keep-1 prod-3:keep-1 2>&1); st=$?
    assert_not_contains "$out" "production-only" "another production site is not refused at the boundary"
    assert_contains "$out" "did not answer the site protocol" "it dies inside the verb (no such site here)"
    unset STUB_NO_SSH_EXEC
    out=$(run_prod2 snapshot copy prod-2:a b 2>&1); st=$?
    assert_not_contains "$out" "production-only" "the site's own pool passes the boundary"
    assert_contains "$out" "not found" "and the copy dies inside the verb"
    (( st != 0 )) || fail "a missing source on the site's own pool must fail"
    out=$(run_prod2 snapshot site id 2>&1)
    assert_eq "$out" "$(printf 'data-ui-site: protocol=1\ndata-ui-site: site=prod-2')" \
        "the remote half answers two tagged lines"
}

test_forwarder_entry_env_membership() {
    # Only names present at ENTRY cross: the harness exports
    # DATA_UI_PUBLIC_URL (forwarded), but a launcher mode that builds
    # the environment WITHOUT exporting K3D_CLUSTER proves the
    # script-defaulted value stays local. REBUILD and MOVE cross.
    make_staging_clone
    default_fields >/dev/null
    export STUB_NO_SSH_EXEC=1
    : > "$STUB/ssh.log"
    # A minimal launcher: PATH + the stub plumbing + DATA_UI_STATE
    # only (no K3D_CLUSTER, no DATA_UI_PUBLIC_URL exports).
    ( export PATH="$H/bin:$ORIG_PATH" STUB="$STUB" TMPDIR="$H/work"
      export DEPLOY_CHECKOUT="$H/repos/production" STAGING_CHECKOUT="$H/repos/staging"
      export CHECKOUT_LOCK_ROOT="$H/repos" DATA_UI_STATE="$H/state"
      export DEPLOY_STATE_DIR="$H/state/deploy"
      export DEPLOY_HOST=prod-2 STAGING_HOST="$REAL_HOST"
      export DEPLOY_HEALTH_TIMEOUT=8
      cd "$H/work" || exit 1
      REBUILD=1 MOVE=1 "$H/devclone/scripts/data-ui" deploy todos ) >/dev/null 2>&1 || true
    local cmd
    cmd=$(cat "$STUB/ssh.log")
    assert_contains "$cmd" "DEPLOY_HOST=prod-2" "entry-set DEPLOY_HOST forwards"
    assert_contains "$cmd" "REBUILD=1" "REBUILD forwards"
    assert_contains "$cmd" "MOVE=1" "MOVE forwards"
    assert_not_contains "$cmd" "K3D_CLUSTER=" "script-defaulted K3D_CLUSTER stays local"
    assert_not_contains "$cmd" "DATA_UI_PUBLIC_URL=" "script-defaulted PUBLIC_URL stays local"
    # No recursive forward: on the site itself (marker == DEPLOY_HOST)
    # a deploy runs locally and never touches ssh.
    write_site_marker prod-2
    : > "$STUB/ssh.log"
    unset STUB_NO_SSH_EXEC
    prod2_deploy todos >/dev/null 2>&1 || true
    assert_eq "$(wc -l < "$STUB/ssh.log")" "0" "marker == DEPLOY_HOST: no recursive forward"
}

test_registry_hit_skips_compile_and_build() {
    write_site_marker prod-2
    default_fields >/dev/null
    local ref
    ref=$(expected_ref todos)
    seed_ecr_image "$ref"
    : > "$STUB/ros.log"; : > "$STUB/docker.log"
    local out
    out=$(run_prod2 deploy todos 2>&1) || fail "registry-hit deploy failed: $out"
    assert_contains "$out" "Registry hit"
    assert_eq "$(stub_count 'init-database' "$STUB/ros.log")" "0" "no compile on a hit"
    assert_eq "$(stub_count 'docker build' "$STUB/docker.log")" "0" "no build on a hit"
    assert_eq "$(stub_count 'k3d image import' "$STUB/k3d.log")" "1" "hit still imports into k3d"
    assert_contains "$out" "Deployed" "both gates passed"
    assert_file "$(release_json todos)" "release record written"
}

test_registry_miss_builds_imports_pushes() {
    write_site_marker prod-2
    default_fields >/dev/null
    : > "$STUB/docker.log"; : > "$STUB/ecr-images" 2>/dev/null || : > "$STUB/ecr-images"
    local out
    out=$(run_prod2 deploy todos 2>&1) || fail "registry-miss deploy failed: $out"
    assert_contains "$out" "registry miss"
    assert_eq "$(stub_count 'docker build' "$STUB/docker.log")" "1" "miss builds"
    assert_eq "$(stub_count 'k3d image import' "$STUB/k3d.log")" "1" "miss imports"
    local ref
    ref=$(expected_ref todos)
    grep -qxF "$ref" "$STUB/ecr-images" || fail "miss pushed the content tag"
    assert_contains "$out" "Pushed" "push reported"
}

test_registry_push_failure_warns_and_succeeds() {
    write_site_marker prod-2
    default_fields >/dev/null
    : > "$STUB/ecr-images"
    touch "$STUB/docker-push-fails"
    local out
    out=$(run_prod2 deploy todos 2>&1) || fail "push failure must not fail the deploy: $out"
    assert_contains "$out" "next rebirth of todos may have to build"
}

test_registry_pull_failure_falls_back_to_build() {
    write_site_marker prod-2
    default_fields >/dev/null
    seed_ecr_image "$(expected_ref todos)"
    touch "$STUB/docker-pull-fails"
    : > "$STUB/docker.log"
    local out
    out=$(run_prod2 deploy todos 2>&1) || fail "pull-failure fallback deploy failed: $out"
    assert_contains "$out" "WARNING" "pull failure warns"
    assert_eq "$(stub_count 'docker build' "$STUB/docker.log")" "1" "pull failure falls back to a build"
}

test_registry_rebuild_logs_in_builds_and_pushes() {
    write_site_marker prod-2
    default_fields >/dev/null
    seed_ecr_image "$(expected_ref todos)"
    : > "$STUB/ros.log"; : > "$STUB/docker.log"; : > "$STUB/ecr-images"
    local out
    out=$(REBUILD=1 run_prod2 deploy todos 2>&1) \
        || fail "REBUILD deploy failed: $out"
    assert_eq "$(stub_count 'init-database' "$STUB/ros.log")" "1" "REBUILD compiles (probe skipped)"
    assert_eq "$(stub_count 'docker build' "$STUB/docker.log")" "1" "REBUILD builds"
    assert_contains "$out" "Pushed" "REBUILD pushes over the same content tag"
    # Fresh-host push: no cached docker login, the push still
    # authenticates (the login call precedes the push in the log).
    local log
    log=$(cat "$STUB/docker.log")
    local login_at push_at
    login_at=$(grep -n "docker login" <<<"$log" | head -1 | cut -d: -f1)
    push_at=$(grep -n "docker push" <<<"$log" | head -1 | cut -d: -f1)
    [[ -n "$login_at" && -n "$push_at" && "$login_at" -lt "$push_at" ]] \
        || fail "login must precede the push (fresh-host authentication)"
}

test_registry_import_failure_aborts() {
    write_site_marker prod-2
    default_fields >/dev/null
    seed_ecr_image "$(expected_ref todos)"
    touch "$STUB/k3d-import-fails"
    : > "$STUB/docker.log"
    expect_die "k3d image import failed" run_prod2 deploy todos
    assert_eq "$(stub_count 'docker build' "$STUB/docker.log")" "0" "never a registry fallback after import failure"
}

test_registry_vip_bytes_change_the_tag() {
    write_site_marker prod-2
    # A VIP model (no canonical file for it — the handoff rules refuse
    # a canonical collision).
    set_fields vipspec name=vipspec "title=VIP Spec" version=1.0 \
        domain=vipspec.demo.data-ui.com repl=NIL
    local vip1 vip2
    vip1=$(make_vip_model_file vipspec)
    vip2="$H/work/vip-vipspec-2.lisp"
    { cat "$vip1"; printf ';; truly different bytes\n'; } > "$vip2"
    : > "$STUB/ecr-images"
    MODEL_FILE="$vip1" run_prod2 deploy vipspec >/dev/null 2>&1 \
        || fail "first VIP deploy failed"
    local tag1
    tag1=$(grep 'data-ui/vipspec' "$STUB/ecr-images" | head -1)
    MODEL_FILE="$vip2" run_prod2 deploy vipspec >/dev/null 2>&1 \
        || fail "second VIP deploy failed"
    local tag2
    tag2=$(grep 'data-ui/vipspec' "$STUB/ecr-images" | tail -1)
    [[ -n "$tag1" && -n "$tag2" && "$tag1" != "$tag2" ]] \
        || fail "changed VIP bytes at the same SHA must produce a different tag (${tag1:-none} vs ${tag2:-none})"
}

test_deploy_template_sets_log_severity() {
    # The app container's environment carries LOG_SEVERITY=INFO — the
    # value production logs at — outside the #@repl lines (kept only for
    # a REPL-enabled model) and in the app container alone, never in the
    # postgres init container's env. A text assertion on the template: no
    # deploy, no cluster.
    local tpl="$REPO_ROOT/deploy/templates/40-data-ui.yaml.tpl" app init
    assert_file "$tpl"
    # the app container's env block, from its name to its ports, with the
    # #@repl lines dropped as a deploy drops them
    app="$(awk '/^        - name: data-ui$/ { on=1 } /^          ports:$/ { on=0 } on' "$tpl" | grep -v '#@repl')"
    assert_contains "$app" $'- name: LOG_SEVERITY\n              value: "INFO"'
    assert_eq "$(grep -c -- '- name: LOG_SEVERITY' <<<"$app")" "1"
    # the init container's env, before the app container: nothing named so
    init="$(awk '/^      initContainers:$/ { on=1 } /^      containers:$/ { on=0 } on' "$tpl")"
    assert_not_contains "$init" "LOG_SEVERITY"
    # the template names it once in all, and never on a #@repl line
    assert_eq "$(grep -c -- 'name: LOG_SEVERITY' "$tpl")" "1"
    assert_not_contains "$(grep -- '#@repl' "$tpl")" "LOG_SEVERITY"
}

test_init_sql_failure_is_loud() {
    # The compile gate loads tests/init.sql into its throwaway database
    # with HOST psql. A host with no psql (the first prod-2 AMI) once
    # sailed past this step printing "Initializing database... Done."
    # and died much later inside init-database's admin-user-present
    # query. The initializer must fail loudly with the captured output
    # and stop the deploy before the compile runs.
    default_fields >/dev/null
    : > "$STUB/ros.log"
    touch "$STUB/psql-fails"
    local out
    out=$(run_cli deploy todos 2>&1) \
        && fail "deploy succeeded despite the init SQL load failure"
    assert_contains "$out" "Initializing database... FAILED" \
        "the init failure is reported, not swallowed"
    assert_contains "$out" "psql: stub failure (psql-fails)" \
        "the captured psql output is surfaced"
    assert_eq "$(compile_calls)" "0" \
        "the deploy stops before the compile"
    rm -f "$STUB/psql-fails"
}

test_registry_dry_run_purity() {
    write_site_marker prod-2
    default_fields >/dev/null
    seed_ecr_image "$(expected_ref todos)"
    : > "$STUB/aws.log"; : > "$STUB/docker.log"
    local out
    out=$(DRY_RUN=1 run_prod2 deploy todos 2>&1) || fail "dry run failed: $out"
    assert_eq "$(wc -l < "$STUB/aws.log")" "0" "dry run makes zero aws calls (no login/pull/push/record)"
    assert_eq "$(stub_count 'login' "$STUB/docker.log")" "0" "dry run never logs into ECR"
    assert_eq "$(stub_count 'pull' "$STUB/docker.log")" "0" "dry run never pulls"
    assert_no_file "$(release_json todos)" "dry run writes no release record"
}

test_registry_absent_legacy_image_name() {
    # No marker, no IMAGE_REGISTRY: the legacy image name and zero aws
    # calls (evo-x2 byte-identical behavior).
    default_fields >/dev/null
    : > "$STUB/aws.log"
    local out
    out=$(run_cli deploy todos 2>&1) || fail "legacy deploy failed: $out"
    assert_eq "$(wc -l < "$STUB/aws.log")" "0" "legacy path makes zero aws calls"
    local tag
    tag=$(tail -1 "$STUB/built-tags")
    assert_contains "$tag" "macnod/data-ui:todos-1.0-" "legacy image name kept"
    assert_no_file "$(release_json todos)" "no release record without SITE_STATE_URI"
}

# ---------------------------------------------------------------------------
# update_local_projects (the library stratum refresh before the compile)
# ---------------------------------------------------------------------------

make_local_projects_fixture() {
    # make_local_projects_fixture REPO SHAPE [LATER]
    # A real git fixture pair — a seeded bare origin under
    # $H/origins/<repo>.git plus a clone at
    # $H/local-projects/macnod/<repo> (the harness
    # UPDATE_LOCAL_PROJECTS_ROOT) — in one of the shapes
    # update_local_projects must handle:
    #   detached   cloned at tag v1.0 — the Roswell versioned-install
    #              signature: detached HEAD, no local branches
    #   master     cloned attached on master at the origin tip
    #   feature    cloned, then switched to a feature branch
    #   dirty      cloned attached on master, plus an untracked file
    # LATER (any word) advances the origin's master one commit AFTER
    # the clone, leaving the clone behind. The clone is named for the
    # BARE repo name — the double-prefix guard: a parse keeping the
    # macnod/ prefix would look for macnod/macnod/<repo> fixtures that
    # do not exist and never touch these.
    local repo="$1" shape="$2" later="${3:-}"
    local seed="$H/lp-seed/$repo" origin="$H/origins/$repo.git"
    local dir="$H/local-projects/macnod/$repo"
    mkdir -p "$seed" "$H/origins" "$(dirname "$dir")"
    git -C "$seed" init -q -b master
    git -C "$seed" -c user.email=t@t -c user.name=t commit -q --allow-empty -m "${repo}-one"
    git -C "$seed" tag v1.0
    git -C "$seed" -c user.email=t@t -c user.name=t commit -q --allow-empty -m "${repo}-two"
    git -C "$seed" clone -q --bare . "$origin"
    case "$shape" in
        detached) git clone -q -b v1.0 "$origin" "$dir" ;;
        *)        git clone -q "$origin" "$dir" ;;
    esac
    [[ "$shape" != feature ]] || git -C "$dir" switch -q -c feature
    [[ "$shape" != dirty ]] || touch "$dir/untracked-file"
    if [[ -n "$later" ]]; then
        git -C "$seed" -c user.email=t@t -c user.name=t commit -q --allow-empty -m "${repo}-three"
        git -C "$seed" push -q "$origin" HEAD:master
    fi
}

add_dockerfile_lines() {
    # add_dockerfile_lines LINE... — append ros-install fixture lines to
    # the harness production clone's Dockerfile and publish them
    # (commit + push to public), so the deploy's selection can
    # fast-forward onto them: selection refuses a dirty production
    # clone, so the lines must ride a commit.
    [[ -d "$H/repos/production/.git" ]] \
        || git -C "$H" clone -q -o public "$H/public.git" repos/production
    printf '%s\n' "$@" >> "$H/repos/production/Dockerfile"
    git -C "$H/repos/production" add Dockerfile
    git -C "$H/repos/production" -c user.email=t@t -c user.name=t commit -qm "test: local-projects fixture lines"
    git -C "$H/repos/production" push -q public HEAD:master
}

lp_fixture_head() { git -C "$H/local-projects/macnod/$1" rev-parse HEAD; }

lp_origin_head() { git -C "$H/origins/$1.git" rev-parse "${2:-master}"; }

test_update_local_refreshes_all_shapes() {
    default_fields
    # The three clone shapes plus a behind-on-master one and a missing
    # one; the Dockerfile lines that name them include an &&-tail
    # (the trim reduction) — the harness production clone's REAL
    # Dockerfile already contributes the six production macnod repos,
    # all missing under the harness root, so the self-heal argv is
    # asserted against real names too.
    make_local_projects_fixture uldetached detached
    make_local_projects_fixture ulcurrent master
    make_local_projects_fixture ulbehind master later
    make_local_projects_fixture ulwrong feature later
    add_dockerfile_lines \
        'RUN ulimit -n 1048576 && ros install macnod/uldetached' \
        'RUN ulimit -n 1048576 && ros install macnod/ulcurrent' \
        'RUN ulimit -n 1048576 && ros install macnod/ulbehind && ros use "sbcl-bin/2.5.10"' \
        'RUN ulimit -n 1048576 && ros install macnod/ulwrong' \
        'RUN ulimit -n 1048576 && ros install macnod/ulmissing && ros use "sbcl-bin/2.5.10"'
    : > "$STUB/ros.log"
    local out
    out=$(DRY_RUN=1 run_cli deploy todos 2>&1) || fail "fixture deploy failed: ${out:0:400}"
    assert_eq "$(compile_calls)" "1" "the refresh preceded a green compile"
    # Missing clones: exactly the six real Dockerfile repos plus the
    # fixture one, each an org-qualified argv with the BARE name — the
    # exact-line match is the trim and double-prefix guard (a parse
    # keeping the prefix or a trailing space produces a different line
    # and fails the membership).
    local -a installs=()
    mapfile -t installs < <(grep '^ros-call:install ' "$STUB/ros.log" || true)
    assert_eq "${#installs[@]}" "7" "six real repos + the fixture missing one self-heal (got: ${installs[*]})"
    local want
    for want in dc-dlist dc-ds dc-time p-log dc-eclectic rbac ulmissing; do
        printf '%s\n' "${installs[@]}" | grep -qx "ros-call:install macnod/$want" \
            || fail "missing ros install argv 'ros-call:install macnod/$want'"
    done
    printf '%s\n' "${installs[@]}" | grep -q 'macnod/macnod/' \
        && fail "a double macnod/ prefix reached a ros argv"
    printf '%s\n' "${installs[@]}" | grep -qE ' $' \
        && fail "a trailing space reached a ros argv (the &&-tail trim is broken)"
    # The detached clone: attached and moved onto origin's master.
    assert_contains "$out" "macnod/uldetached: attaching to master ($(git -C "$H/origins/uldetached.git" rev-parse --short=8 v1.0))"
    assert_contains "$out" "macnod/uldetached: $(git -C "$H/origins/uldetached.git" rev-parse --short=8 v1.0) -> $(git -C "$H/origins/uldetached.git" rev-parse --short=8 master)"
    assert_eq "$(git -C "$H/local-projects/macnod/uldetached" symbolic-ref -q HEAD)" "refs/heads/master" \
        "the detached clone is attached"
    assert_eq "$(lp_fixture_head uldetached)" "$(lp_origin_head uldetached)" \
        "the detached clone sits at origin's master"
    # The current clone: silence — no line names it, nothing moved.
    assert_not_contains "$out" "macnod/ulcurrent" "the current clone printed nothing"
    assert_eq "$(lp_fixture_head ulcurrent)" "$(lp_origin_head ulcurrent)" "the current clone stayed at origin's tip"
    # The behind clone: fast-forwarded (movement line, no attach), and
    # the fetch + ff-only merge leave their names in the reflogs — the
    # real-git evidence behind the movement line.
    assert_contains "$out" "macnod/ulbehind: $(git -C "$H/origins/ulbehind.git" rev-parse --short=8 master~1) -> $(git -C "$H/origins/ulbehind.git" rev-parse --short=8 master)"
    assert_eq "$(lp_fixture_head ulbehind)" "$(lp_origin_head ulbehind)" "the behind clone fast-forwarded"
    git -C "$H/local-projects/macnod/ulbehind" reflog show refs/heads/master \
        | grep -q 'merge refs/remotes/origin/master: Fast-forward' \
        || fail "the ff-only merge never ran on ulbehind"
    git -C "$H/local-projects/macnod/ulbehind" reflog show refs/remotes/origin/master \
        | grep -q 'fetch -q origin +refs/heads/master:refs/remotes/origin/master' \
        || fail "the explicit-refspec fetch never ran on ulbehind"
    # The wrong-branch clone: attached, fast-forwarded, and its feature
    # branch survives untouched.
    assert_contains "$out" "macnod/ulwrong: attaching to master ($(git -C "$H/origins/ulwrong.git" rev-parse --short=8 master~1))"
    assert_contains "$out" "macnod/ulwrong: $(git -C "$H/origins/ulwrong.git" rev-parse --short=8 master~1) -> $(git -C "$H/origins/ulwrong.git" rev-parse --short=8 master)"
    assert_eq "$(git -C "$H/local-projects/macnod/ulwrong" symbolic-ref -q HEAD)" "refs/heads/master" \
        "the wrong-branch clone is on master"
    assert_eq "$(lp_fixture_head ulwrong)" "$(lp_origin_head ulwrong)" "the wrong-branch clone fast-forwarded"
    assert_eq "$(git -C "$H/local-projects/macnod/ulwrong" rev-parse refs/heads/feature)" \
              "$(git -C "$H/origins/ulwrong.git" rev-parse master~1)" \
        "the feature branch and its commits survived the attach"
    # Second run: the git fixtures are current — no attach and no
    # movement line (the six real repos still "install" through the
    # stub, which cannot actually clone — the silence contract covers
    # the git-shaped clones).
    out=$(DRY_RUN=1 run_cli deploy todos 2>&1) || fail "second fixture deploy failed: ${out:0:400}"
    local re
    for re in uldetached ulcurrent ulbehind ulwrong; do
        assert_not_contains "$out" "macnod/${re}: " "idempotent: no second-run line for ${re}"
    done
}

test_update_local_dirty_clone_dies_before_compile() {
    default_fields
    make_local_projects_fixture uldirty dirty
    add_dockerfile_lines 'RUN ulimit -n 1048576 && ros install macnod/uldirty'
    : > "$STUB/ros.log"
    expect_die "uldirty clone is not clean" env DRY_RUN=1 run_cli deploy todos
    assert_eq "$(compile_calls)" "0" "the deploy stops before the compile"
    assert_eq "$(grep -c '^ros-call:install macnod/uldirty$' "$STUB/ros.log" 2>/dev/null || true)" "0" \
        "no self-heal install for a dirty clone (the status check fires first)"
}

test_update_local_registry_hit_skips_refresh() {
    # The ecr-stub hit path already asserts no compile; this adds the
    # no-refresh attribution on top: a behind clone's remote-tracking
    # ref does not move (a fetch would have advanced it) and none of
    # the six real missing repos self-heal.
    write_site_marker prod-2
    default_fields >/dev/null
    make_local_projects_fixture ulskip master later
    add_dockerfile_lines 'RUN ulimit -n 1048576 && ros install macnod/ulskip'
    seed_ecr_image "$(expected_ref todos)"
    : > "$STUB/ros.log"
    local old_ref old_head
    old_ref=$(git -C "$H/local-projects/macnod/ulskip" rev-parse refs/remotes/origin/master)
    old_head=$(lp_fixture_head ulskip)
    local out
    out=$(run_prod2 deploy todos 2>&1) || fail "registry-hit deploy failed: $out"
    assert_contains "$out" "Registry hit"
    assert_eq "$(stub_count 'init-database' "$STUB/ros.log")" "0" "no compile on a hit"
    assert_eq "$(grep -c '^ros-call:install ' "$STUB/ros.log" 2>/dev/null || true)" "0" \
        "no ros install — the refresh never ran"
    assert_eq "$(git -C "$H/local-projects/macnod/ulskip" rev-parse refs/remotes/origin/master)" "$old_ref" \
        "no fetch on a registry hit"
    assert_eq "$(lp_fixture_head ulskip)" "$old_head" "no merge on a registry hit"
}

test_update_local_recorded_release_skips_refresh() {
    # Reuses the recorded-release probe shape: the record drives the
    # render and the pull-or-die path never consults the library
    # stratum.
    write_site_marker prod-2
    default_fields >/dev/null
    make_local_projects_fixture ulskip master later
    add_dockerfile_lines 'RUN ulimit -n 1048576 && ros install macnod/ulskip'
    seed_ecr_image "$(expected_ref todos)"
    run_prod2 deploy todos >/dev/null 2>&1 || fail "seed deploy failed"
    : > "$STUB/ros.log"
    local old_ref old_head
    old_ref=$(git -C "$H/local-projects/macnod/ulskip" rev-parse refs/remotes/origin/master)
    old_head=$(lp_fixture_head ulskip)
    local out
    out=$(DEPLOY_RECORDED_RELEASE=1 run_prod2 deploy todos 2>&1) \
        || fail "recorded-release deploy failed: $out"
    assert_contains "$out" "Recorded release"
    assert_eq "$(stub_count 'init-database' "$STUB/ros.log")" "0" "no compile"
    assert_eq "$(grep -c '^ros-call:install ' "$STUB/ros.log" 2>/dev/null || true)" "0" \
        "no ros install — the refresh never ran"
    assert_eq "$(git -C "$H/local-projects/macnod/ulskip" rev-parse refs/remotes/origin/master)" "$old_ref" \
        "no fetch under a recorded release"
    assert_eq "$(lp_fixture_head ulskip)" "$old_head" "no merge under a recorded release"
}

test_update_local_git_env_poison() {
    # A caller's exported GIT_* environment cannot redirect the
    # refresh: every git call goes through checkout_git's scrub, so
    # the poisoned variables never reach the clone (same shape as
    # test_selection_git_env_contamination, against the library
    # stratum).
    default_fields
    make_local_projects_fixture ulpoison detached
    add_dockerfile_lines 'RUN ulimit -n 1048576 && ros install macnod/ulpoison'
    expect_ok env GIT_DIR=/nonexistent GIT_WORK_TREE=/nonexistent \
        GIT_INDEX_FILE=/nonexistent DRY_RUN=1 run_cli deploy todos
    assert_eq "$(git -C "$H/local-projects/macnod/ulpoison" symbolic-ref -q HEAD)" "refs/heads/master" \
        "the poisoned environment did not stop the attach"
    assert_eq "$(lp_fixture_head ulpoison)" "$(lp_origin_head ulpoison)" \
        "the poisoned environment did not stop the fast-forward"
}

# ---------------------------------------------------------------------------
# Gates, the wrong-site guard, publication verdicts
# ---------------------------------------------------------------------------

test_gate_explicit_pins_and_never_routes_dns() {
    write_site_marker prod-2
    default_fields >/dev/null
    : > "$STUB/curl.log"; : > "$STUB/aws.log"
    local out
    out=$(run_prod2 deploy todos 2>&1) || fail "explicit-DNS deploy failed: $out"
    grep -q -- "--resolve todos.demo.data-ui.com:443:203.0.113.10" "$STUB/curl.log" \
        || fail "gate 2 must pin to the site's own address (203.0.113.10)"
    # A deploy never CHANGES DNS on an explicit-DNS site (the closing
    # summary's read-only exact lookup is the one allowed call).
    assert_eq "$(stub_count 'route53 change-resource-record-sets' "$STUB/aws.log")" "0" \
        "a deploy never changes Route 53 records on an explicit-DNS site"
}

test_guard_wildcard_shadowed_name_and_overrides() {
    default_fields >/dev/null
    export SITE_WILDCARD_ZONE=demo.data-ui.com
    # The guard consults a PUBLIC resolver: the domain answers
    # elsewhere, the wildcard probe answers here → refuse with the
    # corrected command.
    mkdir -p "$STUB/dig"
    echo 192.0.2.9 > "$STUB/dig/todos.demo.data-ui.com"
    echo 192.0.2.1 > "$STUB/dig/site-guard-probe.demo.data-ui.com"
    expect_die "served by another site" run_cli deploy todos
    expect_die "MOVE=1 overrides" run_cli deploy todos
    # MOVE=1 overrides and pins gate 2 to loopback.
    : > "$STUB/curl.log"
    expect_ok env MOVE=1 SITE_WILDCARD_ZONE=demo.data-ui.com run_cli deploy todos
    grep -q -- "--resolve todos.demo.data-ui.com:443:127.0.0.1" "$STUB/curl.log" \
        || fail "MOVE=1 must pin gate 2 to 127.0.0.1"
    # Same answer → the guard passes.
    echo 192.0.2.1 > "$STUB/dig/todos.demo.data-ui.com"
    local out
    out=$(run_cli deploy todos 2>&1) || fail "guard passes when the domain answers here: $out"
    assert_contains "$out" "Wrong-site guard passed"
    # Resolver failure → note line, continue.
    rm -f "$STUB/dig/todos.demo.data-ui.com"
    touch "$STUB/dig-fails"
    out=$(run_cli deploy todos 2>&1) || fail "resolver failure must proceed: $out"
    assert_contains "$out" "could not resolve"
    # A custom domain outside the zone is skipped (no dig at all).
    rm -f "$STUB/dig-fails"
    rm -rf "$STUB/dig"
    set_fields todos name=todos "title=Todos" version=1.0 \
        domain=custom.example.com repl=NIL
    out=$(run_cli deploy todos 2>&1) || fail "custom domain deploy: $out"
    assert_not_contains "$out" "Wrong-site guard" "out-of-zone domains skip the guard"
}

test_summary_publication_verdicts() {
    write_site_marker prod-2
    default_fields >/dev/null
    seed_ecr_image "$(expected_ref todos)"
    local out
    # No exact record → unpublished.
    out=$(run_prod2 deploy todos 2>&1) || fail "deploy for verdicts failed: $out"
    assert_contains "$out" "Unpublished — run 'scripts/data-ui cutover todos'"
    # A same-name non-A record is not a match (still unpublished).
    r53_put_record todos.demo.data-ui.com TXT "some-token"
    out=$(run_prod2 deploy todos 2>&1) || true
    assert_contains "$out" "Unpublished — run 'scripts/data-ui cutover todos'" "non-A record is no exact record"
    # A following-name hit is not a match either.
    r53_put_record zzz.demo.data-ui.com A 203.0.113.10
    out=$(run_prod2 deploy todos 2>&1) || true
    assert_contains "$out" "Unpublished" "following-name hit is no exact record"
    # The record points here, no manifest row → published but
    # unrecorded (the half-finished cutover).
    r53_put_record todos.demo.data-ui.com A 203.0.113.10
    out=$(run_prod2 deploy todos 2>&1) || true
    assert_contains "$out" "Published but unrecorded" "the pending state is named"
    assert_contains "$out" "cutover todos" "the pending line names the fix"
    # Row and record agree → published.
    manifest_row todos todos.demo.data-ui.com 203.0.113.10
    out=$(run_prod2 deploy todos 2>&1) || true
    assert_contains "$out" "Published: todos.demo.data-ui.com -> 203.0.113.10"
    # The record points elsewhere → unpublished.
    r53_put_record todos.demo.data-ui.com A 192.0.2.7
    out=$(run_prod2 deploy todos 2>&1) || true
    assert_contains "$out" "Unpublished" "a record elsewhere is unpublished"
    # A failed lookup → publication unknown, never "unpublished".
    touch "$STUB/aws-fails-route53"
    out=$(run_prod2 deploy todos 2>&1) || true
    assert_contains "$out" "Publication unknown" "query failure is its own verdict"
}

# ---------------------------------------------------------------------------
# The release record and DEPLOY_RECORDED_RELEASE
# ---------------------------------------------------------------------------

test_release_record_gates_and_shape() {
    write_site_marker prod-2
    default_fields >/dev/null
    seed_ecr_image "$(expected_ref todos)"
    # A failed gate 2 writes no record.
    printf 'todos.demo.data-ui.com 503\n' > "$STUB/curl-responses"
    local out
    out=$(run_prod2 deploy todos 2>&1) || true
    assert_no_file "$(release_json todos)" "no record when gate 2 fails"
    rm -f "$STUB/curl-responses"
    # A dry run writes no record.
    DRY_RUN=1 run_prod2 deploy todos >/dev/null 2>&1 || true
    assert_no_file "$(release_json todos)" "no record on a dry run"
    # Success writes it — with the content-ref image and the facts.
    out=$(run_prod2 deploy todos 2>&1) || fail "deploy for the record failed: $out"
    assert_file "$(release_json todos)"
    jq -e --arg ref "$(expected_ref todos)" \
       '.image == $ref and .model == "todos" and .site == "prod-2"
        and .source == "canonical" and .version == "1.0"
        and .domain == "todos.demo.data-ui.com"' \
       "$(release_json todos)" >/dev/null \
        || fail "release record shape wrong: $(cat "$(release_json todos)")"
    # The S3 copy exists for a fresh-data rebirth.
    assert_file "$(s3_state)/releases/todos.json" "record copied to S3"
}

test_recorded_release_pull_or_die() {
    write_site_marker prod-2
    default_fields >/dev/null
    seed_ecr_image "$(expected_ref todos)"
    run_prod2 deploy todos >/dev/null 2>&1 || fail "seed deploy failed"
    local before
    before=$(cat "$(release_json todos)")
    : > "$STUB/ros.log"; : > "$STUB/docker.log"
    # Pull-or-die: no compile, no build, no tag rewrite, record
    # untouched.
    local out
    out=$(DEPLOY_RECORDED_RELEASE=1 run_prod2 deploy todos 2>&1) \
        || fail "recorded-release deploy failed: $out"
    assert_contains "$out" "Recorded release"
    assert_eq "$(stub_count 'init-database' "$STUB/ros.log")" "0" "no compile"
    assert_eq "$(stub_count 'build' "$STUB/docker.log")" "0" "no build"
    assert_eq "$(cat "$(release_json todos)")" "$before" "record left as it is"
    # A pull failure dies with no build fallback.
    : > "$STUB/docker.log"
    touch "$STUB/docker-pull-fails"
    expect_die "pulling the recorded image" env DEPLOY_RECORDED_RELEASE=1 \
        run_prod2 deploy todos
    rm -f "$STUB/docker-pull-fails"
    assert_eq "$(stub_count 'build' "$STUB/docker.log")" "0" "no build fallback under a recorded release"
    # A malformed recorded image is refused.
    jq '.image = "not-a-ref"' "$(release_json todos)" > "$H/rr.json"
    mv "$H/rr.json" "$(release_json todos)"
    expect_die "malformed" env DEPLOY_RECORDED_RELEASE=1 run_prod2 deploy todos
}

test_recorded_release_drives_the_render() {
    write_site_marker prod-2
    default_fields >/dev/null
    seed_ecr_image "$(expected_ref todos)"
    run_prod2 deploy todos >/dev/null 2>&1 || fail "seed deploy failed"
    # A model-hash mismatch (the checkout's model moved under the
    # record) dies BEFORE any mutation.
    echo ';; drifted' >> "$H/repos/production/models/todos.lisp"
    git -C "$H/repos/production" add models/todos.lisp
    git -C "$H/repos/production" -c user.email=t@t -c user.name=t commit -qm drift
    git -C "$H/repos/production" push -q public HEAD:master
    : > "$STUB/aws.log"
    expect_die "model hash" env DEPLOY_RECORDED_RELEASE=1 run_prod2 deploy todos
    assert_eq "$(stub_count 's3 cp' "$STUB/aws.log")" "0" "model-hash mismatch dies before mutation"
    # A full_sha mismatch proceeds with a warning; the facts come from
    # the record (its domain drives the render's pin, not the model
    # file's).
    run_prod2 deploy todos >/dev/null 2>&1 || true   # re-record at the new HEAD
    jq '.full_sha = "1111111111111111111111111111111111111111"
         | .domain = "recorded.demo.data-ui.com"' "$(release_json todos)" \
        > "$H/rr2.json"
    mv "$H/rr2.json" "$(release_json todos)"
    seed_ecr_image "$(jq -r .image "$(release_json todos)")"
    : > "$STUB/curl.log"
    local out
    out=$(DEPLOY_RECORDED_RELEASE=1 run_prod2 deploy todos 2>&1) \
        || fail "full_sha mismatch must proceed: $out"
    assert_contains "$out" "WARNING: the release record was made at"
    grep -q -- "--resolve recorded.demo.data-ui.com:443:203.0.113.10" "$STUB/curl.log" \
        || fail "the record's domain drives the render, never the moved model file"
}

# ---------------------------------------------------------------------------
# cutover and delete's DNS/manifest cleanup
# ---------------------------------------------------------------------------

cutover_green() { # fixtures for a happy cutover of MODEL
    default_fields >/dev/null
    # cutover_outer requires the production checkout to exist.
    [[ -d "$H/repos/production/.git" ]] || git -C "$H" clone -q -o public "$H/public.git" repos/production
    make_ns_fixture todos 30310
    eip_row 203.0.113.10 i-stub
}

test_cutover_refusals() {
    # Wildcard site.
    default_fields >/dev/null
    expect_die "explicit-DNS sites only" run_cli cutover todos
    # Explicit site, missing instance (the production checkout exists;
    # the namespace does not).
    write_site_marker prod-2
    default_fields >/dev/null
    [[ -d "$H/repos/production/.git" ]] || git -C "$H" clone -q -o public "$H/public.git" repos/production
    expect_die "No deployed instance" run_prod2 cutover todos
    make_ns_fixture todos
    eip_row 203.0.113.10 i-stub
    # No address row.
    echo '{"Addresses": []}' > "$STUB/ec2-addresses.json"
    expect_die "wanted exactly one Elastic IP row" run_prod2 cutover todos
    # More than one row.
    jq -n '{Addresses: [{PublicIp: "203.0.113.10", InstanceId: "i-a"},
                        {PublicIp: "203.0.113.10", InstanceId: "i-b"}]}' \
        > "$STUB/ec2-addresses.json"
    expect_die "wanted exactly one Elastic IP row" run_prod2 cutover todos
    # PublicIp mismatch.
    eip_row 192.0.2.99 i-stub
    expect_die "PublicIp is 192.0.2.99" run_prod2 cutover todos
    # The scratch-host refusal: the EIP is bound to ANOTHER instance.
    eip_row 203.0.113.10 i-scratch
    expect_die "A scratch host must never publish" run_prod2 cutover todos
    # Failed pinned health: nothing touches DNS.
    eip_row 203.0.113.10 i-stub
    printf 'todos.demo.data-ui.com 503\n' > "$STUB/curl-responses"
    : > "$STUB/r53-changes.log"
    expect_die "pre-DNS pinned /health failed" run_prod2 cutover todos
    assert_eq "$(wc -l < "$STUB/r53-changes.log" 2>/dev/null || echo 0)" "0" \
        "a failed health gate never touches DNS"
}

test_cutover_happy_path_and_rerun() {
    write_site_marker prod-2
    cutover_green
    : > "$STUB/r53-changes.log"; : > "$STUB/curl.log"
    local out
    out=$(run_prod2 cutover todos 2>&1) || fail "cutover failed: $out"
    assert_contains "$out" "Cutover complete: todos.demo.data-ui.com -> 203.0.113.10"
    # The happy-path order: health, UPSERT (INSYNC inside the dns
    # helper), health again, then the manifest row.
    assert_contains "$(cat "$STUB/r53-changes.log")" "UPSERT"
    assert_file "$H/state/ops/prod-manifest.jsonl" "the manifest row landed"
    jq -e '.model == "todos" and .site == "prod-2"
           and .domain == "todos.demo.data-ui.com"
           and .address == "203.0.113.10"' \
       "$H/state/ops/prod-manifest.jsonl" >/dev/null || fail "row shape wrong"
    assert_file "$(s3_state)/prod-manifest.jsonl" "the row's S3 copy exists"
    # Idempotent re-run: still one row, still green.
    out=$(run_prod2 cutover todos 2>&1) || fail "idempotent re-run failed: $out"
    assert_eq "$(wc -l < "$H/state/ops/prod-manifest.jsonl")" "1" "re-run keeps exactly one row"
    assert_contains "$out" "Cutover complete"
}

test_cutover_apex_publishes_and_deletes() {
    # The Data UI website lives at the zone apex (decided 2026-12-15).
    # cutover publishes it like any app — the exact A record in the
    # data-ui.com zone SITE_DNS_ZONE_ID names — and delete removes
    # that record when it holds this site's address. An inherited AAAA
    # record set (GitHub Pages') is not an A record: the pre-cutover
    # verdict says unpublished, and no script of ours removes it.
    write_site_marker prod-2
    cutover_green
    set_fields todos name=todos "title=Todos Demo" version=1.0 \
        domain=data-ui.com repl=NIL
    r53_put_record data-ui.com AAAA 2606:50c0:8000::153
    : > "$STUB/r53-changes.log"
    local out log
    out=$(run_prod2 cutover todos 2>&1) || fail "the apex cutover failed: $out"
    assert_contains "$out" "Current publication state: unpublished" \
        "an AAAA record set is not an exact A record"
    assert_contains "$out" "Cutover complete: data-ui.com -> 203.0.113.10"
    log=$(cat "$STUB/r53-changes.log")
    assert_eq "$(grep -c '^route53 change ' "$STUB/r53-changes.log")" "1" \
        "one Route 53 change for the cutover"
    assert_contains "$log" '"Action": "UPSERT"' "the apex A record is upserted"
    assert_contains "$log" '"Name": "data-ui.com."' "under the apex name"
    jq -e '.model == "todos" and .site == "prod-2"
           and .domain == "data-ui.com"
           and .address == "203.0.113.10"' \
        "$H/state/ops/prod-manifest.jsonl" >/dev/null || fail "the manifest row names the apex"
    # The delete half: the record this site wrote goes — exactly one
    # change — and the model's manifest row with it.
    r53_put_record data-ui.com A 203.0.113.10
    : > "$STUB/r53-changes.log"
    FORCE=1 run_prod2 delete todos >/dev/null 2>&1 || fail "the apex delete failed"
    log=$(cat "$STUB/r53-changes.log")
    assert_eq "$(grep -c '^route53 change ' "$STUB/r53-changes.log")" "1" \
        "one Route 53 change for the delete"
    assert_contains "$log" '"Action": "DELETE"' "the apex A record is deleted"
    assert_contains "$log" '"Name": "data-ui.com."' "the DELETE names data-ui.com."
    assert_contains "$log" '"Value": "203.0.113.10"' \
        "the DELETE batch repeats the record's value"
    assert_eq "$(stub_count '"model":"todos"' "$H/state/ops/prod-manifest.jsonl")" "0" \
        "the model's manifest row is gone"
}

test_cutover_half_finished_converges() {
    write_site_marker prod-2
    cutover_green
    # The half-finished state: the A record exists, the manifest row
    # does not (a cutover that died after INSYNC).
    r53_put_record todos.demo.data-ui.com A 203.0.113.10
    seed_ecr_image "$(expected_ref todos)"
    local out
    out=$(run_prod2 deploy todos 2>&1) || true
    assert_contains "$out" "Published but unrecorded" "deploy reports the pending state"
    # A cutover re-run converges: health, row.
    out=$(run_prod2 cutover todos 2>&1) || fail "converging re-run failed: $out"
    assert_file "$H/state/ops/prod-manifest.jsonl"
    out=$(run_prod2 deploy todos 2>&1) || true
    assert_contains "$out" "Published: todos.demo.data-ui.com" "converged to published"
    # A deliberate delete in the half-finished state still removed the
    # record and skipped the row-removal harmlessly; the record is
    # removed only when it holds this site's value.
    : > "$STUB/r53-changes.log"
    FORCE=1 run_prod2 delete todos >/dev/null 2>&1 || fail "delete failed"
    assert_contains "$(cat "$STUB/r53-changes.log")" '"Action": "DELETE"' "record removed by delete"
    assert_contains "$(cat "$STUB/r53-changes.log")" '"Value": "203.0.113.10"' \
        "the DELETE batch repeats the record's value — a value-less DELETE is InvalidInput at the real API"
    assert_eq "$(grep -c '"model":"todos"' "$H/state/ops/prod-manifest.jsonl" 2>/dev/null)" "0" \
        "manifest rows for the model removed"
}

test_cutover_route53_failure_leaves_no_row() {
    write_site_marker prod-2
    cutover_green
    touch "$STUB/r53-change-fails"
    : > "$STUB/r53-changes.log"
    local out
    out=$(run_prod2 cutover todos 2>&1) || true
    assert_contains "$out" "the DNS upsert for todos.demo.data-ui.com failed"
    assert_no_file "$H/state/ops/prod-manifest.jsonl" "a failed upsert leaves no manifest row"
    # A re-run converges once Route 53 answers.
    rm -f "$STUB/r53-change-fails"
    out=$(run_prod2 cutover todos 2>&1) || fail "converging re-run failed: $out"
    assert_contains "$out" "Cutover complete"
    assert_file "$H/state/ops/prod-manifest.jsonl"
}

test_delete_midsequence_failure_rerun_converges() {
    # Failure between the DNS deletion and the manifest removal's S3
    # copy: the record is deleted, the local row is filtered, and the
    # die leaves the S3 manifest stale — a re-run converges (the S3
    # copy is rewritten from the filtered local file).
    write_site_marker prod-2
    cutover_green
    r53_put_record todos.demo.data-ui.com A 203.0.113.10
    mkdir -p "$H/state/ops"
    manifest_row todos todos.demo.data-ui.com 203.0.113.10
    touch "$STUB/aws-fails-s3cp"
    : > "$STUB/r53-changes.log"
    local out
    out=$(FORCE=1 run_prod2 delete todos 2>&1) || true
    assert_contains "$out" "copying the manifest to S3 failed" "the mid-sequence failure is named"
    assert_contains "$(cat "$STUB/r53-changes.log")" "DELETE" "the record was removed first"
    assert_eq "$(grep -c '"model":"todos"' "$H/state/ops/prod-manifest.jsonl" 2>/dev/null)" "0" \
        "the local row was filtered before the failed copy"
    rm -f "$STUB/aws-fails-s3cp"
    out=$(FORCE=1 run_prod2 delete todos 2>&1) || fail "the re-run must converge"
    assert_eq "$(grep -c "DELETE" "$STUB/r53-changes.log")" "1" \
        "the re-run deleted no record twice (idempotent)"
    if [[ -f "$(s3_state)/prod-manifest.jsonl" ]]; then
        assert_eq "$(grep -c '"model":"todos"' "$(s3_state)/prod-manifest.jsonl")" "0" \
            "the S3 manifest converged on the re-run"
    fi
}

test_delete_dns_only_when_its_ours() {
    write_site_marker prod-2
    cutover_green
    # The evidence: a manifest row naming the domain.
    mkdir -p "$H/state/ops"
    manifest_row todos todos.demo.data-ui.com 203.0.113.10
    r53_put_record todos.demo.data-ui.com A 192.0.2.7   # another site's record
    : > "$STUB/r53-changes.log"
    FORCE=1 run_prod2 delete todos >/dev/null 2>&1 || fail "delete failed"
    assert_eq "$(wc -l < "$STUB/r53-changes.log" 2>/dev/null || echo 0)" "0" \
        "another site's record is never deleted"
    # ... and removed when it holds this site's address.
    r53_put_record todos.demo.data-ui.com A 203.0.113.10
    manifest_row todos todos.demo.data-ui.com 203.0.113.10
    : > "$STUB/r53-changes.log"
    FORCE=1 run_prod2 delete todos >/dev/null 2>&1 || fail "second delete failed"
    assert_contains "$(cat "$STUB/r53-changes.log")" "DELETE"
}

test_delete_domain_evidence_union() {
    # A D1 manifest row plus a D2 release.json (the failed
    # domain-change cutover): both candidates are cleaned, each with
    # its own exact-record read.
    write_site_marker prod-2
    cutover_green
    r53_put_record todos.demo.data-ui.com A 203.0.113.10
    r53_put_record newname.demo.data-ui.com A 203.0.113.10
    mkdir -p "$H/state/ops" "$STUB/r53"
    manifest_row todos todos.demo.data-ui.com 203.0.113.10
    mkdir -p "$H/state/deploy/todos"
    jq -n '{model: "todos", domain: "newname.demo.data-ui.com"}' \
        > "$H/state/deploy/todos/release.json"
    : > "$STUB/r53-changes.log"
    FORCE=1 run_prod2 delete todos >/dev/null 2>&1 || fail "delete failed"
    local log
    log=$(cat "$STUB/r53-changes.log")
    assert_contains "$log" "todos.demo.data-ui.com" "the manifest row's domain is cleaned"
    assert_contains "$log" "newname.demo.data-ui.com" "the release record's domain is cleaned"
    # A manifest row that exists ONLY in S3 still counts.
    r53_put_record todos.demo.data-ui.com A 203.0.113.10
    rm -f "$H/state/ops/prod-manifest.jsonl"
    jq -nc '{model:"todos", site:"prod-2", domain:"todos.demo.data-ui.com", address:"203.0.113.10"}' \
        > "$H/work/s3-manifest.jsonl"
    s3_put_state prod-manifest.jsonl "$H/work/s3-manifest.jsonl"
    : > "$STUB/r53-changes.log"
    FORCE=1 run_prod2 delete todos >/dev/null 2>&1 || fail "S3-only delete failed"
    assert_contains "$(cat "$STUB/r53-changes.log")" "todos.demo.data-ui.com" \
        "S3-only rows are evidence too"
}

# ---------------------------------------------------------------------------
# rebirth
# ---------------------------------------------------------------------------

make_backup_stub() { # a recording ~/bin/<app>-backup
    mkdir -p "$H/bin"
    cat > "$H/bin/$1-backup" <<EOF
#!/bin/bash
echo "$1-backup \$*" >> "$STUB/backup.log"
POOL="\${POOL:-$H/state/snapshots}"
case "\$1" in
    location) echo "s3://data-ui-backups-232168665831/prod-2/$1" ;;
    recover)
        [[ -f "$STUB/backup-recover-fails" ]] && exit 1
        # materialize the pool triple the way the real recover does
        # (a REAL gzip tar with a files/ entry — the restore untars it)
        for n in prd-$1-daily-20261119-0320; do
            mkdir -p "\$POOL"
            echo dump > "\$POOL/\$n.dump"
            tmpd=\$(mktemp -d)
            mkdir -p "\$tmpd/files"
            echo photo > "\$tmpd/files/p.txt"
            tar -czf "\$POOL/\$n.files.tar.gz" -C "\$tmpd" files
            rm -rf "\$tmpd"
            printf 'model=$1\nsource-address=prd:$1\n' > "\$POOL/\$n.meta"
            echo "staged \$n"
        done
        echo "restore: prd-$1-daily-20261119-0320"
        [[ -f "$STUB/backup-second-snapshot" ]] && echo "restore: prd-$1-20261119-1140"
        exit 0
        ;;
esac
exit 0
EOF
    chmod +x "$H/bin/$1-backup"
}

seed_manifest_s3() { # seed_manifest_s3 MODEL...
    local m
    : > "$H/work/manifest.tmp"
    for m in "$@"; do
        jq -nc --arg m "$m" --arg s prod-2 --arg d "$m.demo.data-ui.com" \
              --arg a 203.0.113.10 \
              '{model:$m, site:$s, domain:$d, address:$a}' >> "$H/work/manifest.tmp"
    done
    s3_put_state prod-manifest.jsonl "$H/work/manifest.tmp"
}

rebirth_ready() { # rebirth_ready MODEL... — marker, records, images, ns
    write_site_marker prod-2
    default_fields >/dev/null
    local m
    for m in "$@"; do
        make_ns_fixture "$m"
        # The restore's files destination (the PV path's parent).
        mkdir -p "$H/state/k8s/$m"
        seed_ecr_image "$(expected_ref "$m")"
        seed_release_record "$m"
        make_backup_stub "$m"
    done
}

test_rebirth_inventory_and_missing_manifest() {
    write_site_marker prod-2
    rebirth_ready todos
    # Inventory comes from manifest rows ONLY: an S3 app prefix
    # without a row never resurrects an app.
    mkdir -p "$STUB/s3/data-ui-backups-232168665831/prod-2/scenebook/hourly"
    echo x > "$STUB/s3/data-ui-backups-232168665831/prod-2/scenebook/hourly/prd-scenebook-20261119-1200.dump"
    manifest_row todos todos.demo.data-ui.com 203.0.113.10
    local out
    out=$(REBIRTH_BACKUP_BIN_DIR="$H/bin" run_prod2 rebirth --adopt-data 2>&1) \
        || fail "adopt rebirth failed: $out"
    assert_contains "$out" "App list from the manifest (1): todos"
    assert_not_contains "$out" "scenebook" "S3 prefixes never add apps"
    # A missing manifest stops with the prefix-derived candidates.
    rm -f "$H/state/ops/prod-manifest.jsonl"
    expect_die "no manifest rows" env REBIRTH_BACKUP_BIN_DIR="$H/bin" run_prod2 rebirth --adopt-data
    assert_contains "$LAST_DIE_OUTPUT" "scenebook" "candidates listed for Donnie"
    # REBIRTH_APPS is the explicit override.
    out=$(REBIRTH_APPS=todos REBIRTH_BACKUP_BIN_DIR="$H/bin" \
              run_prod2 rebirth --adopt-data 2>&1) \
        || fail "REBIRTH_APPS override failed: $out"
    assert_contains "$out" "REBIRTH_APPS"
}

test_rebirth_adopt_never_restores() {
    write_site_marker prod-2
    rebirth_ready todos
    manifest_row todos todos.demo.data-ui.com 203.0.113.10
    : > "$STUB/backup.log"; : > "$STUB/r53-changes.log"
    local out
    out=$(REBIRTH_BACKUP_BIN_DIR="$H/bin" run_prod2 rebirth --adopt-data 2>&1) \
        || fail "adopt rebirth failed: $out"
    assert_eq "$(stub_count 'recover' "$STUB/backup.log")" "0" "adopt never restores"
    assert_contains "$out" "Recorded release" "the deploy is recorded-release"
    assert_contains "$out" "rebirth child: todos healthy"
    assert_eq "$(wc -l < "$STUB/r53-changes.log" 2>/dev/null || echo 0)" "0" \
        "a rebirth never touches DNS"
    assert_eq "$(wc -l < "$H/state/ops/prod-manifest.jsonl")" "1" "the manifest row is untouched"
}

test_rebirth_fresh_materializes_and_restores() {
    write_site_marker prod-2
    rebirth_ready todos
    seed_manifest_s3 todos
    rm -f "$H/state/ops/prod-manifest.jsonl"   # a fresh volume has none
    : > "$STUB/backup.log"; : > "$STUB/aws.log"
    local out
    out=$(REBIRTH_BACKUP_BIN_DIR="$H/bin" run_prod2 rebirth --fresh-data 2>&1) \
        || fail "fresh rebirth failed: $out"
    assert_file "$H/state/ops/prod-manifest.jsonl" "the S3 manifest was materialized locally"
    assert_contains "$(cat "$STUB/backup.log")" "recover --check" "preflight checked the backup set"
    assert_contains "$(cat "$STUB/backup.log")" "recover" "the restore ran recover"
    # No S3 manifest rewrite: every prod-manifest s3 cp in the log
    # reads FROM s3 (the local file is never pushed back).
    local line bad=0
    while IFS= read -r line; do
        case "$line" in
            *"cp $H/state/ops/prod-manifest.jsonl s3://"*) bad=1 ;;
        esac
    done < "$STUB/aws.log"
    (( bad == 0 )) || fail "a rebirth never rewrites the S3 manifest (only reads it)"
    # The restore ran in the printed order (kubectl saw the namespace
    # resolution of the restore's prd: address).
    assert_contains "$(cat "$STUB/kubectl.log")" "dataui-todos" "the restore resolved prd:todos"
    # The post-restore sweep ran through the same stubbed execs (the
    # empty-stdout success arm) and the rebirth stayed green.
    assert_contains "$out" "rebirth child: todos healthy" "the sweep never failed the rebirth"
}

test_rebirth_sweep_verdict_switch() {
    # SWEEP_VERDICT_FATAL wiring: a two-snapshot recovery set with a
    # stubbed NONZERO sweep verdict — the first (non-final) restore
    # warns and the sequence continues; the last one's verdict is
    # fatal and the rebirth dies there. The exec stub's
    # SWEEP_FAIL_FIRST knob makes the FIRST psql exec of each restore
    # fail (the sweep's derivation; everything after — the pg_dump
    # safety, reset_public_schema, container_pg_restore — happens
    # before it and stays exit-0 empty, so the restore itself
    # completes into the sweep refusal).
    write_site_marker prod-2
    rebirth_ready todos
    seed_manifest_s3 todos
    rm -f "$H/state/ops/prod-manifest.jsonl"
    touch "$STUB/backup-second-snapshot"   # two printed restore names
    mkdir -p "$STUB/hooks"
    cat > "$STUB/hooks/kubectl-fail-first" <<'HOOK'
#!/bin/bash
# Fail the sweep's DERIVATION only: a kubectl exec whose psql command
# carries pg_constraint (the derivation statement names it; nothing
# else in the restore path does — stamp_admin_password's psql -c and
# the dump/restore calls never mention it). A failed derivation is a
# failed sweep (rc 1) — the verdict the switch test wants, without
# breaking the restore itself.
echo "kubectl $*" >> "$STUB/kubectl.log"
for a in "$@"; do
    if [[ "$a" == *pg_constraint* ]]; then
        exit 1
    fi
done
exit 0
HOOK
    chmod +x "$STUB/hooks/kubectl-fail-first"
    # Wrap the kubectl stub so the hook runs before it (restore it
    # after; the dispatcher needs the ABSOLUTE real-stub path baked
    # in — $H is not exported into run_prod2's subshell).
    mv "$H/bin/kubectl" "$H/bin/kubectl.real"
    {
        echo '#!/bin/bash'
        echo "STUB=\"$STUB\""
        echo "export STUB"
        cat <<'DISP'
bash "$STUB/hooks/kubectl-fail-first" "$@" || exit $?
REAL="${0}.real"
exec "$REAL" "$@"
DISP
    } > "$H/bin/kubectl"
    chmod +x "$H/bin/kubectl"
    local out
    out=$(REBIRTH_BACKUP_BIN_DIR="$H/bin" run_prod2 rebirth --fresh-data 2>&1) || true
    assert_contains "$out" "Restoring prd-todos-daily-20261119-0320 into prd:todos" \
        "the first restore ran"
    assert_contains "$out" "WARNING: the post-restore orphan sweep refused" \
        "the non-final verdict warned"
    assert_contains "$out" "Restoring prd-todos-20261119-1140 into prd:todos" \
        "the sequence continued to the last name"
    assert_contains "$out" "the todos step failed" "the final verdict was fatal"
    rm -f "$H/bin/kubectl"; mv "$H/bin/kubectl.real" "$H/bin/kubectl"
    rm -f "$STUB/hooks/kubectl-fail-first" "$STUB/backup-second-snapshot" \
          "$STUB/sweep-fail-countdown"
}

test_rebirth_files_tree_precondition() {
    write_site_marker prod-2
    rebirth_ready todos
    seed_manifest_s3 todos
    rm -f "$H/state/ops/prod-manifest.jsonl"
    # A populated destination files tree dies demanding the explicit
    # override; empty proceeds; the override warns.
    mkdir -p "$H/state/k8s/todos/files"
    echo stale > "$H/state/k8s/todos/files/leftover.txt"
    local out
    out=$(REBIRTH_BACKUP_BIN_DIR="$H/bin" run_prod2 rebirth --fresh-data 2>&1) || true
    assert_contains "$out" "already populated" "the precondition fires"
    assert_contains "$out" "REBIRTH_ALLOW_POPULATED_FILES=1"
    rm -rf "$H/state/k8s/todos/files"
    out=$(REBIRTH_BACKUP_BIN_DIR="$H/bin" run_prod2 rebirth --fresh-data 2>&1) \
        || fail "empty tree proceeds: $out"
    assert_contains "$out" "rebirth child: todos healthy"
}

test_rebirth_first_failure_stops_the_run() {
    write_site_marker prod-2
    rebirth_ready todos books
    # books first in the manifest; its pinned health fails (503) → its
    # child dies mid-sequence; todos (second) must never run.
    manifest_row books books.demo.data-ui.com 203.0.113.10
    manifest_row todos todos.demo.data-ui.com 203.0.113.10
    printf 'books.demo.data-ui.com 503\n' > "$STUB/curl-responses"
    local out
    out=$(REBIRTH_BACKUP_BIN_DIR="$H/bin" run_prod2 rebirth --adopt-data 2>&1) || true
    assert_contains "$out" "the books step failed" "the supervisor reports the failure"
    assert_not_contains "$out" "rebirth child: todos healthy" "the run stops at the first failure"
    assert_contains "$out" "Retry, idempotently" "the retry command is printed"
}

test_rebirth_preflight_dies() {
    write_site_marker prod-2
    default_fields >/dev/null
    expected_ref todos >/dev/null   # creates the production clone
    make_ns_fixture todos
    make_backup_stub todos
    manifest_row todos todos.demo.data-ui.com 203.0.113.10
    : > "$STUB/ecr-images"
    # No record anywhere → the record read dies first.
    expect_die "no release record" env REBIRTH_BACKUP_BIN_DIR="$H/bin" run_prod2 rebirth --adopt-data
    # Record present, image missing → pullability dies (never a build).
    seed_release_record todos
    expect_die "not pullable" env REBIRTH_BACKUP_BIN_DIR="$H/bin" run_prod2 rebirth --adopt-data
    # An incomplete backup set fails --fresh-data preflight.
    seed_ecr_image "$(expected_ref todos)"
    touch "$STUB/backup-recover-fails"
    expect_die "no complete backup set" env REBIRTH_BACKUP_BIN_DIR="$H/bin" \
        run_prod2 rebirth --fresh-data
}

test_rebirth_vip_record_and_missing_bytes() {
    write_site_marker prod-2
    default_fields >/dev/null
    # The production clone + the stable VIP copy (the record's model
    # hash source).
    git -C "$H" clone -q -o public "$H/public.git" repos/production
    mkdir -p "$H/repos/production/models/local" "$H/state/ops"
    printf '(:name vipspec :title "VIP" :version 1.0 :domain vipspec.demo.data-ui.com)\n' \
        > "$H/repos/production/models/local/vipspec.lisp"
    make_ns_fixture vipspec
    make_backup_stub vipspec
    set_fields vipspec name=vipspec "title=VIP" version=1.0 \
        domain=vipspec.demo.data-ui.com repl=NIL
    manifest_row vipspec vipspec.demo.data-ui.com 203.0.113.10
    seed_release_record vipspec vip
    seed_ecr_image "$(jq -r .image "$(release_json vipspec)")"
    # The VIP model bytes are missing at the backup prefix → preflight
    # dies (aws s3 cp fails — the object does not exist).
    expect_die "cannot fetch the VIP model" env REBIRTH_BACKUP_BIN_DIR="$H/bin" \
        run_prod2 rebirth --adopt-data
    # With the model present, the VIP deploy runs through the handoff.
    mkdir -p "$STUB/s3/data-ui-backups-232168665831/prod-2/vipspec/model"
    cp "$H/repos/production/models/local/vipspec.lisp" \
       "$STUB/s3/data-ui-backups-232168665831/prod-2/vipspec/model/vipspec.lisp"
    local out
    out=$(REBIRTH_BACKUP_BIN_DIR="$H/bin" run_prod2 rebirth --adopt-data 2>&1) \
        || fail "VIP rebirth failed: $out"
    assert_contains "$out" "VIP model bytes verified"
    assert_contains "$out" "rebirth child: vipspec healthy"
}

test_rebirth_child_lock_duplication_is_load_bearing() {
    # A rebirth-child envelope carrying a SECOND-OPENED descriptor on
    # the production lock must be rejected by the ownership probe (an
    # independent flock is not ours); the duplicated-descriptor shape
    # the supervisor uses passes. This is the load-bearing proof for
    # exec {fd2}>&"$lockfd".
    git -C "$H" clone -q -o public "$H/public.git" repos/production
    local lock="$H/repos/production.lock"
    local sha
    sha=$(prod_sha)
    # The holder: fd 9, locked. A second open: fd 10.
    exec 9<>"$lock"
    flock -x 9
    exec 10<>"$lock"
    write_site_marker prod-2
    # Second-open in the PROD_LOCK_FD slot → verify rejects it.
    ( eval "$(cli_env_statements)"
      export DEPLOY_HOST=prod-2 K3D_CLUSTER=prod-2 DATA_UI_STATE="$H/state"
      cd "$H/work" || exit 1
      exec "$H/repos/production/scripts/data-ui" \
          "__DATA_UI_REEXEC_V1__" production public master "$sha" \
          9 10 none - - rebirth-child ) > "$H/reb2.out" 2>&1
    local st=$?
    (( st != 0 )) || fail "a second-open PROD_LOCK_FD must be rejected"
    grep -q "held by another process, not by us" "$H/reb2.out" \
        || fail "second-open rejection message missing: $(cat "$H/reb2.out")"
    # A duplicated descriptor (the supervisor's shape) passes the
    # probes (and dies later on the missing REBIRTH_APP, which is the
    # child's own contract, after verify).
    exec 11>&9
    ( eval "$(cli_env_statements)"
      export DEPLOY_HOST=prod-2 K3D_CLUSTER=prod-2 DATA_UI_STATE="$H/state"
      cd "$H/work" || exit 1
      exec "$H/repos/production/scripts/data-ui" \
          "__DATA_UI_REEXEC_V1__" production public master "$sha" \
          9 11 none - - rebirth-child ) > "$H/reb1.out" 2>&1
    st=$?
    (( st != 0 )) || fail "rebirth-child without REBIRTH_APP must die on its own contract"
    grep -q "REBIRTH_APP" "$H/reb1.out" \
        || fail "the dup'd fd pair passed verify (died on REBIRTH_APP instead): $(cat "$H/reb1.out")"
    exec 9>&- 10>&- 11>&-
}

# ---------------------------------------------------------------------------
# The backup scripts' recover verbs (standalone, stubbed aws)
# ---------------------------------------------------------------------------

backup_env() { # backup_env — exports for running ops/*-backup
    export HOME="$H"
    export PATH="$H/bin:$ORIG_PATH"
    export STUB="$STUB" AWS_REGION=us-east-1
    mkdir -p "$H/.config"
    printf 'AWS_REGION=us-east-1\nAWS_BUCKET=data-ui-backups-232168665831\n' \
        > "$H/.config/data-ui-backup.env"
    export POOL="$H/state/snapshots"
    mkdir -p "$POOL"
}

s3_seed_object() { # s3_seed_object KEY CONTENT
    local key="$1"
    mkdir -p "$STUB/s3/data-ui-backups-232168665831/$(dirname "$key")"
    printf '%s' "$2" > "$STUB/s3/data-ui-backups-232168665831/$key"
}

run_backlog_backup() { ( backup_env; cd "$H" && exec "$REPO_ROOT/ops/backlog-backup" "$@" 2>&1 ); }
run_scenebook_backup() { ( backup_env; cd "$H" && exec "$REPO_ROOT/ops/scenebook-backup" "$@" 2>&1 ); }
run_blog_backup() { ( backup_env; cd "$H" && exec "$REPO_ROOT/ops/blog-backup" "$@" 2>&1 ); }
run_business_backup() { ( backup_env; cd "$H" && exec "$REPO_ROOT/ops/business-backup" "$@" 2>&1 ); }

test_recover_backlog_hourly_expiry_and_fallback() {
    # Hourly newest is INCOMPLETE (no files tar) → the older complete
    # hourly wins; with every hourly object expired, the newest
    # complete daily is chosen; with neither tier complete, die.
    s3_seed_object evo-x2/backlog/hourly/prd-backlog-20261119-1100.dump d1
    s3_seed_object evo-x2/backlog/hourly/prd-backlog-20261119-1100.files.tar.gz t1
    s3_seed_object evo-x2/backlog/hourly/prd-backlog-20261119-1100.meta m1
    s3_seed_object evo-x2/backlog/hourly/prd-backlog-20261119-1200.dump d2
    s3_seed_object evo-x2/backlog/hourly/prd-backlog-20261119-1200.meta m2   # no tar
    s3_seed_object evo-x2/backlog/daily/prd-backlog-20261119-0300.dump d3
    s3_seed_object evo-x2/backlog/daily/prd-backlog-20261119-0300.files.tar.gz t3
    s3_seed_object evo-x2/backlog/daily/prd-backlog-20261119-0300.meta m3
    local POOL="$H/state/snapshots"
    local out
    out=$(run_backlog_backup recover --check) || fail "recover --check failed: $out"
    assert_contains "$out" "prd-backlog-20261119-1100" "newest-incomplete falls back to the older complete triple"
    assert_contains "$out" "tier hourly"
    # --check does not download.
    assert_no_file "$POOL/prd-backlog-20261119-1100.dump" "--check downloads nothing"
    # Hourly expired entirely → the newest complete daily.
    rm -rf "$STUB/s3/data-ui-backups-232168665831/evo-x2/backlog/hourly"
    out=$(run_backlog_backup recover) || fail "daily fallback failed: $out"
    assert_contains "$out" "prd-backlog-20261119-0300 (tier daily"
    assert_contains "$out" "restore: prd-backlog-20261119-0300"
    assert_file "$POOL/prd-backlog-20261119-0300.dump" "recover downloads into the pool"
    # Neither tier complete → die.
    rm -rf "$STUB/s3/data-ui-backups-232168665831/evo-x2/backlog"
    expect_die "no complete recovery set" run_backlog_backup recover
    # RESTORE_SITE retargets reads (the move runbook's shape).
    s3_seed_object evo-x2/backlog/daily/prd-backlog-20261119-0300.dump d3
    s3_seed_object evo-x2/backlog/daily/prd-backlog-20261119-0300.files.tar.gz t3
    s3_seed_object evo-x2/backlog/daily/prd-backlog-20261119-0300.meta m3
    s3_seed_object prod-2/backlog/daily/prd-backlog-20261120-0300.dump d4
    s3_seed_object prod-2/backlog/daily/prd-backlog-20261120-0300.files.tar.gz t4
    s3_seed_object prod-2/backlog/daily/prd-backlog-20261120-0300.meta m4
    out=$(RESTORE_SITE=evo-x2 run_backlog_backup recover --check) || fail "RESTORE_SITE read failed: $out"
    assert_contains "$out" "prd-backlog-20261119-0300" "RESTORE_SITE selects the source site's set"
}

test_recover_scenebook_tiers_and_age_gap() {
    # Daily complete; rpo pair newer → applied on top, with the
    # timestamp-comparison line stating the gap.
    s3_seed_object evo-x2/scenebook/daily/prd-scenebook-daily-20261119-0320.dump d1
    s3_seed_object evo-x2/scenebook/daily/prd-scenebook-daily-20261119-0320.files.tar.gz t1
    s3_seed_object evo-x2/scenebook/daily/prd-scenebook-daily-20261119-0320.meta m1
    s3_seed_object evo-x2/scenebook/rpo/prd-scenebook-20261119-1130.dump d2
    s3_seed_object evo-x2/scenebook/rpo/prd-scenebook-20261119-1130.meta m2
    local out
    out=$(run_scenebook_backup recover) || fail "scenebook recover failed: $out"
    assert_contains "$out" "age gap: daily files 20261119-0320 + rpo database 20261119-1130" \
        "the age gap is stated with both timestamps"
    assert_contains "$out" "older than the database"
    assert_contains "$out" "restore: prd-scenebook-daily-20261119-0320" "daily first"
    assert_contains "$out" "restore: prd-scenebook-20261119-1130" "rpo applied on top"
    # The rpo pair is incomplete (no meta) → the daily alone.
    rm "$STUB/s3/data-ui-backups-232168665831/evo-x2/scenebook/rpo/prd-scenebook-20261119-1130.meta"
    out=$(run_scenebook_backup recover) || fail "incomplete-rpo recover failed: $out"
    assert_not_contains "$out" "restore: prd-scenebook-20261119-1130" "incomplete rpo is skipped"
    # A same-timestamp daily/rpo pair is never merged: the rpo is not
    # "newer", so the daily alone is restored.
    s3_seed_object evo-x2/scenebook/rpo/prd-scenebook-20261119-0320.dump d5
    s3_seed_object evo-x2/scenebook/rpo/prd-scenebook-20261119-0320.meta m5
    out=$(run_scenebook_backup recover) || fail "same-ts recover failed: $out"
    assert_contains "$out" "not newer" "same-timestamp pairs are stated, not merged"
    assert_not_contains "$out" "restore: prd-scenebook-20261119-0320$" || true
    # grep-precision: exactly one restore line (the daily).
    assert_eq "$(grep -c '^restore: ' <<<"$out")" "1" "one restore line: the daily triple alone"
    # No complete daily → die.
    rm -rf "$STUB/s3/data-ui-backups-232168665831/evo-x2/scenebook"
    expect_die "no complete daily" run_scenebook_backup recover
}

test_recover_blog_prod2_hourly_then_daily() {
    # The website is prod-2's alone, in Backlog's shape: hourly full
    # triples and a daily promotion under prod-2/blog/, named
    # prd-blog-<ts>. The location verb prints that prefix; the newest
    # complete hourly wins while the tier lives; with the hourly
    # expired, the newest complete daily is downloaded into the pool;
    # a complete set under another app's prefix does not satisfy it.
    s3_seed_object prod-2/blog/hourly/prd-blog-20261216-1100.dump d1
    s3_seed_object prod-2/blog/hourly/prd-blog-20261216-1100.files.tar.gz t1
    s3_seed_object prod-2/blog/hourly/prd-blog-20261216-1100.meta m1
    s3_seed_object prod-2/blog/daily/prd-blog-20261216-0300.dump d3
    s3_seed_object prod-2/blog/daily/prd-blog-20261216-0300.files.tar.gz t3
    s3_seed_object prod-2/blog/daily/prd-blog-20261216-0300.meta m3
    local POOL="$H/state/snapshots"
    local out
    out=$(BACKUP_SITE=prod-2 run_blog_backup location) || fail "location failed: $out"
    assert_eq "$out" "s3://data-ui-backups-232168665831/prod-2/blog" \
        "location prints the website's own prefix"
    out=$(BACKUP_SITE=prod-2 run_blog_backup recover --check) || fail "recover --check failed: $out"
    assert_contains "$out" "recovery set: prd-blog-20261216-1100 (tier hourly" \
        "the newest complete hourly triple wins"
    assert_contains "$out" "s3://data-ui-backups-232168665831/prod-2/blog" \
        "the set is read from prod-2/blog"
    assert_no_file "$POOL/prd-blog-20261216-1100.dump" "--check downloads nothing"
    # Hourly expired → the newest complete daily, staged in the pool.
    rm -rf "$STUB/s3/data-ui-backups-232168665831/prod-2/blog/hourly"
    out=$(BACKUP_SITE=prod-2 run_blog_backup recover) || fail "daily fallback failed: $out"
    assert_contains "$out" "prd-blog-20261216-0300 (tier daily"
    assert_contains "$out" "restore: prd-blog-20261216-0300"
    assert_contains "$out" "snapshot restore prd-blog-20261216-0300 prd:blog" \
        "the printed follow-up targets the website's instance"
    assert_file "$POOL/prd-blog-20261216-0300.dump" "recover downloads into the pool"
    assert_file "$POOL/prd-blog-20261216-0300.files.tar.gz"
    assert_file "$POOL/prd-blog-20261216-0300.meta"
    # No website set, but a complete Backlog one beside it → die: the
    # script reads its own prefix only.
    rm -rf "$STUB/s3/data-ui-backups-232168665831/prod-2/blog"
    s3_seed_object prod-2/backlog/daily/prd-backlog-20261216-0300.dump b1
    s3_seed_object prod-2/backlog/daily/prd-backlog-20261216-0300.files.tar.gz b2
    s3_seed_object prod-2/backlog/daily/prd-backlog-20261216-0300.meta b3
    expect_die "no complete recovery set" env BACKUP_SITE=prod-2 run_blog_backup recover
    assert_no_file "$POOL/prd-backlog-20261216-0300.dump" "another app's set is never staged"
}

test_recover_business_prod2_hourly_then_daily() {
    # The Business app is prod-2's alone, in Blog's shape: hourly full
    # triples and a daily promotion under prod-2/business/, named
    # prd-business-<ts>. Its script is a copy of the blog one, so every
    # assertion pins Business's own prefix, names and instance. The
    # location verb prints that prefix; the newest complete hourly wins
    # while the tier lives (a newer incomplete triple is skipped); with
    # the hourly expired, the newest complete daily is downloaded into
    # the pool; a complete set under another app's prefix does not
    # satisfy it.
    s3_seed_object prod-2/business/hourly/prd-business-20261216-1100.dump d1
    s3_seed_object \
        prod-2/business/hourly/prd-business-20261216-1100.files.tar.gz t1
    s3_seed_object prod-2/business/hourly/prd-business-20261216-1100.meta m1
    # The 12:00 triple is newer but incomplete: no files tar.
    s3_seed_object prod-2/business/hourly/prd-business-20261216-1200.dump d2
    s3_seed_object prod-2/business/hourly/prd-business-20261216-1200.meta m2
    s3_seed_object prod-2/business/daily/prd-business-20261216-0300.dump d3
    s3_seed_object \
        prod-2/business/daily/prd-business-20261216-0300.files.tar.gz t3
    s3_seed_object prod-2/business/daily/prd-business-20261216-0300.meta m3
    local POOL="$H/state/snapshots"
    local out
    out=$(BACKUP_SITE=prod-2 run_business_backup location) \
        || fail "location failed: $out"
    assert_eq "$out" "s3://data-ui-backups-232168665831/prod-2/business" \
        "location prints the Business app's own prefix"
    out=$(BACKUP_SITE=prod-2 run_business_backup recover --check) \
        || fail "recover --check failed: $out"
    assert_contains "$out" \
        "recovery set: prd-business-20261216-1100 (tier hourly" \
        "newest COMPLETE hourly wins; the newer incomplete triple is skipped"
    assert_contains "$out" "s3://data-ui-backups-232168665831/prod-2/business" \
        "the set is read from prod-2/business"
    assert_no_file "$POOL/prd-business-20261216-1100.dump" \
        "--check downloads nothing"
    # Hourly expired → the newest complete daily, staged in the pool.
    rm -rf "$STUB/s3/data-ui-backups-232168665831/prod-2/business/hourly"
    out=$(BACKUP_SITE=prod-2 run_business_backup recover) \
        || fail "daily fallback failed: $out"
    assert_contains "$out" "prd-business-20261216-0300 (tier daily"
    assert_contains "$out" "restore: prd-business-20261216-0300"
    assert_contains "$out" \
        "snapshot restore prd-business-20261216-0300 prd:business" \
        "the printed follow-up targets the Business app's instance"
    assert_file "$POOL/prd-business-20261216-0300.dump" \
        "recover downloads into the pool"
    assert_file "$POOL/prd-business-20261216-0300.files.tar.gz"
    assert_file "$POOL/prd-business-20261216-0300.meta"
    # No Business set, but a complete Blog one beside it → die: the
    # script reads its own prefix only.
    rm -rf "$STUB/s3/data-ui-backups-232168665831/prod-2/business"
    s3_seed_object prod-2/blog/daily/prd-blog-20261216-0300.dump b1
    s3_seed_object prod-2/blog/daily/prd-blog-20261216-0300.files.tar.gz b2
    s3_seed_object prod-2/blog/daily/prd-blog-20261216-0300.meta b3
    expect_die "no complete recovery set" \
        env BACKUP_SITE=prod-2 run_business_backup recover
    assert_no_file "$POOL/prd-blog-20261216-0300.dump" \
        "another app's set is never staged"
}

# ---------------------------------------------------------------------------
# The AWS operator script's fence (Appendix A11)
# ---------------------------------------------------------------------------

source_aws_fns() { # extract testable functions from ops/prod-2-aws.sh
    # Only the named functions; die and the A0 constants are defined
    # locally. The policy heredoc itself contains a ^} line, so take
    # the policy functions up to the next function instead.
    # The functions call `aws` directly, so the stub bin leads PATH.
    export PATH="$H/bin:$PATH"
    eval "$(sed -n '/^aws_scalar()/,/^}/p; /^fn_scalar()/,/^}/p;
                    /^golden_ami()/,/^}/p; /^resolve_golden_ami()/,/^}/p;
                    /^lane_data_volume()/,/^}/p; /^fence_old_instances()/,/^}/p;
                    /^clone_repo()/,/^}/p; /^model_domain_of()/,/^}/p;
                    /^app_record_names_json()/,/^}/p;
                    /^cmd_site_policy()/,/^}/p;
                    /^ssh_config_drop_alias()/,/^}/p;
                    /^ssh_config_trim_trailing_blanks()/,/^}/p;
                    /^ssh_config_set_alias()/,/^}/p;
                    /^app_address_statement()/,/^ecr_lifecycle_file()/ {
                        /^ecr_lifecycle_file()/!p
                    }' \
                   "$REPO_ROOT/ops/prod-2-aws.sh")"
    die() { echo "prod-2-aws.sh: $*" >&2; exit 1; }
    NAME=data-ui-prod-2
    ARCH="${ARCH:-arm64}"
    T="{Key=Site,Value=prod-2},{Key=Project,Value=data-ui-prod-2}"
}

test_aws_fence_stops_every_match() {
    # OLD_ID present plus a second active instance: both are stopped
    # (and retired), and the run fails explicitly on the unexpected
    # multiplicity — never silently proceeds.
    source_aws_fns
    cat > "$STUB/aws-describe-instances" <<'EOF'
i-old	running
i-second	running
EOF
    local out
    out=$(fence_old_instances 2>&1); st=$?
    (( st != 0 )) || fail "two running matches must fail the fence"
    assert_contains "$out" "2 non-terminated instances" "the multiplicity is named"
    assert_contains "$(cat "$STUB/aws.log")" "stop-instances --instance-ids i-old"
    assert_contains "$(cat "$STUB/aws.log")" "stop-instances --instance-ids i-second"
    assert_contains "$(cat "$STUB/aws.log")" "create-tags"
}

test_aws_fence_mixed_shutting_down_waits() {
    source_aws_fns
    cat > "$STUB/aws-describe-instances" <<'EOF'
i-old	stopped
i-straggler	shutting-down
EOF
    fence_old_instances >/dev/null 2>&1
    assert_contains "$(cat "$STUB/aws.log")" "wait instance-terminated --instance-ids i-straggler" \
        "a shutting-down straggler is waited out, not stopped"
    assert_contains "$(cat "$STUB/aws.log")" "stop-instances --instance-ids i-old" \
        "the stopped instance is still stopped and retired"
}

test_aws_fence_waiter_failure_dies() {
    source_aws_fns
    printf 'i-x\tshutting-down\n' > "$STUB/aws-describe-instances"
    touch "$STUB/aws-wait-fails"
    local out
    out=$(fence_old_instances 2>&1); st=$?
    (( st != 0 )) || fail "a waiter failure must die"
    assert_contains "$out" "i-x failed to terminate; resolve by hand" \
        "the dying message names the instance"
}

test_aws_no_validated_ami_or_snapshot_dies() {
    # GOLDEN_AMI and SNAP are checked like every scalar: empty/None
    # dies, never reaching run-instances / create-volume.
    source_aws_fns
    # No validated AMI in the stub's describe-images answer (the aws
    # stub logs and exits 0 with no output → empty).
    local out
    out=$(golden_ami); assert_eq "$out" "" "stub returns no AMI"
    # The snapshot lane with no snapshot dies rather than creating
    # from None (lane_data_volume consults describe-snapshots, which
    # the stub answers with nothing).
    out=$(lane_data_volume snapshot data-ui-prod-2-data us-east-1a 2>&1); st=$?
    (( st != 0 )) || fail "the snapshot lane must die without a snapshot"
    assert_contains "$out" "no completed snapshot" "never create-volume from None"
    # The fresh lane never creates over an existing volume.
    : > "$STUB/aws-describe-volumes" 2>/dev/null || true
    out=$(lane_data_volume fresh data-ui-prod-2-data us-east-1a 2>&1) || true
    : # (the stub has no describe-volumes fixture; the fresh lane's
      # refuse-existing check reads nothing → creates — not asserted
      # here; the die-on-None cases above are the scalar gates)
}

test_aws_launch_names_its_ami() {
    # The first launch (Validated comes only after Phase C) and the
    # scratch drill (which EARNS Validated=true) must be able to name
    # the just-baked AMI: the validated-only lookup would die — or, on
    # a re-bake, silently return the older validated image instead of
    # the one under test.
    source_aws_fns
    # An explicit AMI that describes as available+arm64: used verbatim.
    printf 'ami-new\n' > "$STUB/aws-describe-images"
    resolve_golden_ami ami-new
    assert_eq "$GOLDEN_AMI" "ami-new" "the explicit AMI is used, validated or not"
    assert_contains "$(cat "$STUB/aws.log")" "Name=architecture,Values=arm64" \
        "the explicit AMI is availability/arch checked, not trusted"
    # An explicit AMI the filters reject (nothing described): dies.
    local out
    : > "$STUB/aws-describe-images"
    out=$(resolve_golden_ami ami-bogus 2>&1); st=$?
    (( st != 0 )) || fail "an undescribable explicit AMI must die"
    assert_contains "$out" "explicit AMI ami-bogus" "the die names the AMI"
    # Neither explicit nor validated: dies with the --ami hint.
    out=$(resolve_golden_ami 2>&1); st=$?
    (( st != 0 )) || fail "no explicit AMI and no validated AMI must die"
    assert_contains "$out" "no validated golden AMI" "with the bake/validate hint"
    assert_contains "$out" "--ami" "and the escape hatch"
}

test_aws_record_names_come_from_models() {
    # app_record_names_json must read each app's :domain from the
    # cloned models. The old glued form (${APP}.demo.data-ui.com) put
    # todos.demo.data-ui.com into the role policy while the app lives
    # at todo.demo.data-ui.com — the first cutover died at AccessDenied.
    source_aws_fns
    local REPO="$H/fake-repo" APPS="backlog scenebook todos"
    export REPO
    mkdir -p "$REPO/.git" "$REPO/models"   # .git so clone_repo no-ops
    printf '(:name "backlog" :domain "backlog.demo.data-ui.com" :domain-stg "backlog-stg.demo.data-ui.com")\n' > "$REPO/models/backlog.lisp"
    printf '(:domain-stg "scenebook-stg.demo.data-ui.com" :domain "scenebook.demo.data-ui.com")\n' > "$REPO/models/scenebook.lisp"
    printf '(:name "todos" :domain "todo.demo.data-ui.com")\n' > "$REPO/models/todos.lisp"
    local WORK="$H/work" ACCOUNT_ID=123 BUCKET=backup ZONE_ID=demo
    write_role_policy
    assert_eq "$(jq -r '
        .Statement[] | select(.Sid == "AppAddressRecordsOnly")
        | .Condition["ForAllValues:StringEquals"]
          ["route53:ChangeResourceRecordSetsNormalizedRecordNames"] | join(",")
    ' "$WORK/role-policy.json")" \
        "backlog.demo.data-ui.com,scenebook.demo.data-ui.com,todo.demo.data-ui.com" \
        "record names come from each model's :domain (todos -> todo)"
    # A :domain-stg line is never taken for the :domain (scenebook's
    # sits first in its file); a model with no :domain dies instead of
    # gluing the app name on.
    printf '(:name "broken")\n' > "$REPO/models/todos.lisp"
    local out
    out=$(app_record_names_json 2>&1) && fail "a model without :domain must die"
    assert_contains "$out" "models/todos.lisp has no :domain" \
        "the dying message names the model"
}

test_aws_site_policy_covers_each_lineage() {
    # A lineage in TLS_LINEAGES whose _acme-challenge.<name> TXT record
    # the role may not write renews nowhere: post-image dies at its
    # certbot renew --dry-run, and certbot.timer at the renewal. The
    # list and the grant live in two scripts; this holds them together,
    # the way test_host_quicklisp_pin_mirrors_dockerfile holds the two
    # copies of the Quicklisp pin.
    source_aws_fns
    local REPO="$H/fake-repo" APPS="backlog scenebook todos"
    export REPO
    mkdir -p "$REPO/.git" "$REPO/models"   # .git so clone_repo no-ops
    printf '(:name "backlog" :domain "backlog.demo.data-ui.com")\n' > "$REPO/models/backlog.lisp"
    printf '(:name "scenebook" :domain "scenebook.demo.data-ui.com")\n' > "$REPO/models/scenebook.lisp"
    printf '(:name "todos" :domain "todo.demo.data-ui.com")\n' > "$REPO/models/todos.lisp"
    local WORK="$H/work" ACCOUNT_ID=123 BUCKET=backup ZONE_ID=demo
    write_role_policy
    # The list's default, read out of the script text.
    local lineages
    lineages=$(sed -n 's/^TLS_LINEAGES="${TLS_LINEAGES:-\(.*\)}"$/\1/p' \
                   "$REPO_ROOT/ops/prod-2-host.sh")
    [[ -n "$lineages" ]] || fail "no TLS_LINEAGES default in ops/prod-2-host.sh"
    local name
    for name in demo.data-ui.com data-ui.com; do
        [[ " $lineages " == *" $name "* ]] \
            || fail "the TLS_LINEAGES default lacks $name: [$lineages]"
    done
    local want have
    want=$(printf '%s\n' $lineages | sed 's/^/_acme-challenge./' | sort \
              | jq -R . | jq -sc .)
    have=$(jq -c '
        .Statement[] | select(.Sid == "WildcardDns01Only")
        | .Condition["ForAllValues:StringEquals"]' "$WORK/role-policy.json")
    assert_eq "$(jq -c '.["route53:ChangeResourceRecordSetsNormalizedRecordNames"] | sort' <<<"$have")" \
              "$want" \
        "one DNS-01 TXT grant per lineage of TLS_LINEAGES"
    assert_eq "$(jq -c '.["route53:ChangeResourceRecordSetsRecordTypes"]' <<<"$have")" '["TXT"]' \
        "the DNS-01 grants change TXT records only"
    assert_eq "$(jq -c '.["route53:ChangeResourceRecordSetsActions"]' <<<"$have")" '["UPSERT","DELETE"]' \
        "the DNS-01 grants upsert and delete only"
}

run_aws() (
    # Run the actual operator script, any verb, from outside its
    # checkout. Only the harness's bare repo can answer the fresh
    # public clone.
    export PATH="$H/bin:$ORIG_PATH" AWS_PROFILE=stub KEY_PUB="$H/test.pub"
    export TMPDIR="$H/work" CHECKOUT_LOCK_ROOT="$H/repos"
    export DATA_UI_STATE="$H/state"
    export GIT_ALLOW_PROTOCOL=file GIT_CONFIG_COUNT=1
    export GIT_CONFIG_KEY_0="url.file://$H/public.git.insteadOf"
    export GIT_CONFIG_VALUE_0=https://github.com/macnod/data-ui.git
    touch "$KEY_PUB"
    cd "$H/work" || exit 1
    exec "$H/devclone/ops/prod-2-aws.sh" "$@"
)

run_add_app() ( run_aws add-app "$@" )

test_aws_add_app_private_and_public() {
    local role="$STUB/iam/data-ui-prod-2" host=accounts.demo.data-ui.com
    local grant="$role/cutover-ledger.json"
    mkdir -p "$role" "$H/devclone/models/local"
    echo seed > "$role/site.json"
    touch "$H/devclone/models/local/ledger.lisp"
    set_fields ledger name=ledger domain="$host"

    expect_ok run_add_app ledger "$host"
    expect_ok run_add_app ledger "$host"
    assert_eq "$(stub_count 'ecr create-repository' "$STUB/aws.log")" "1"
    assert_file "$STUB/ecr/data-ui/ledger/lifecycle.json"

    # A later public addition must leave the private grant and site intact.
    expect_ok run_add_app todos todo.demo.data-ui.com
    assert_eq "$(cat "$role/site.json")" seed
    assert_file "$role/cutover-todos.json"
    jq -e --arg host "$host" '
        (.Statement | length == 1) and
        (.Statement[0] |
            .Effect == "Allow" and
            .Action == "route53:ChangeResourceRecordSets" and
            .Resource == "arn:aws:route53:::hostedzone/Z0152779JVWMFEK6RAKU" and
            (.Condition["ForAllValues:StringEquals"] |
                .["route53:ChangeResourceRecordSetsNormalizedRecordNames"]
                    == [$host] and
                .["route53:ChangeResourceRecordSetsRecordTypes"] == ["A"] and
                (.["route53:ChangeResourceRecordSetsActions"] | sort)
                    == ["DELETE", "UPSERT"]))
    ' "$grant" >/dev/null || fail "missing or overbroad private DNS grant"
}

test_aws_add_app_refuses_bad_identity() {
    local dir="$H/devclone/models/local" host=accounts.demo.data-ui.com
    mkdir -p "$dir"
    touch "$dir/ledger.lisp" "$dir/todos.lisp"
    set_fields ledger name=other domain="$host"
    expect_die "says :name other" run_add_app ledger "$host"
    set_fields ledger name=ledger
    expect_die "says :domain $host" run_add_app ledger wrong.demo.data-ui.com
    set_fields ledger 'domain=*.demo.data-ui.com'
    expect_die "Expected one host" run_add_app ledger '*.demo.data-ui.com'
    set_fields todos name=todos domain="$host"
    expect_die "says :domain todo.demo.data-ui.com" run_add_app todos "$host"
    assert_eq "$(stub_count 'iam put-role-policy' "$STUB/aws.log")" "0"
    assert_eq "$(stub_count 'aws ecr ' "$STUB/aws.log")" "0"
}

test_aws_add_app_accepts_the_apex() {
    # The Data UI website lives at the zone apex (decided 2026-12-15),
    # so add-app grants data-ui.com like any app host: the exact
    # cutover-<name> policy and the ECR repository, idempotent, the
    # site policy untouched. Nothing else in the zone passes — a grant
    # is exact.
    local role="$STUB/iam/data-ui-prod-2" apex=data-ui.com
    local grant="$role/cutover-website.json"
    mkdir -p "$role" "$H/devclone/models/local"
    echo seed > "$role/site.json"
    touch "$H/devclone/models/local/website.lisp"
    set_fields website name=website domain="$apex"

    expect_ok run_add_app website "$apex"
    expect_ok run_add_app website "$apex"
    assert_eq "$(stub_count 'ecr create-repository' "$STUB/aws.log")" "1" \
        "the second add-app keeps the repository"
    assert_file "$STUB/ecr/data-ui/website/lifecycle.json"
    jq -e --arg apex "$apex" '
        (.Statement | length == 1) and
        (.Statement[0] |
            .Effect == "Allow" and
            .Action == "route53:ChangeResourceRecordSets" and
            .Resource == "arn:aws:route53:::hostedzone/Z0152779JVWMFEK6RAKU" and
            (.Condition["ForAllValues:StringEquals"] |
                .["route53:ChangeResourceRecordSetsNormalizedRecordNames"]
                    == [$apex] and
                .["route53:ChangeResourceRecordSetsRecordTypes"] == ["A"] and
                (.["route53:ChangeResourceRecordSetsActions"] | sort)
                    == ["DELETE", "UPSERT"]))
    ' "$grant" >/dev/null || fail "missing or overbroad apex DNS grant"
    echo seed | cmp -s - "$role/site.json" \
        || fail "the apex grant must leave the site policy byte-identical"

    # cmd_add_app cross-checks its argument against the model's :domain
    # before the host gate, so the model is moved to each bad name first
    # (test_aws_add_app_refuses_bad_identity's order). The two counts
    # are a delta: the calls above already logged both.
    local puts repos
    puts=$(stub_count 'iam put-role-policy' "$STUB/aws.log")
    repos=$(stub_count 'aws ecr ' "$STUB/aws.log")
    set_fields website domain=www.data-ui.com
    expect_die "Expected one host" run_add_app website www.data-ui.com
    set_fields website 'domain=*.data-ui.com'
    expect_die "Expected one host" run_add_app website '*.data-ui.com'
    assert_eq "$(stub_count 'iam put-role-policy' "$STUB/aws.log")" "$puts" \
        "a refused name grants no policy"
    assert_eq "$(stub_count 'aws ecr ' "$STUB/aws.log")" "$repos" \
        "a refused name touches no repository"
}

test_aws_site_policy_verb_reapplies() {
    # Through the real script: site-policy rebuilds the role's 'site'
    # policy from APPS and re-puts it — foundation cannot write it
    # again, since it refuses a standing VPC — and leaves each app's
    # own cutover-<app> policy alone.
    local role="$STUB/iam/data-ui-prod-2"
    mkdir -p "$role"
    echo stale > "$role/site.json"
    echo own > "$role/cutover-ledger.json"
    expect_ok run_aws site-policy
    assert_eq "$(stub_count 'iam put-role-policy --role-name data-ui-prod-2 --policy-name site --policy-document' "$STUB/aws.log")" "1" \
        "exactly one put of the site policy"
    jq -e '
        (.Statement[] | select(.Sid == "AppAddressRecordsOnly")
            | .Condition["ForAllValues:StringEquals"]
              ["route53:ChangeResourceRecordSetsNormalizedRecordNames"] | sort)
        == ["backlog.demo.data-ui.com", "scenebook.demo.data-ui.com", "todo.demo.data-ui.com"]
        and
        (.Statement[] | select(.Sid == "WildcardDns01Only")
            | .Condition["ForAllValues:StringEquals"]
              ["route53:ChangeResourceRecordSetsNormalizedRecordNames"] | sort)
        == ["_acme-challenge.data-ui.com", "_acme-challenge.demo.data-ui.com"]
    ' "$role/site.json" >/dev/null || fail "the re-applied site policy is wrong"
    echo own | cmp -s - "$role/cutover-ledger.json" \
        || fail "site-policy must not touch a cutover-<app> policy"
    # The stub has no iam get-role-policy arm (it answers exit 0 with no
    # output), so under it the verb runs its diff on an empty file and
    # never reads the stale site.json: the seed shows the overwrite, not
    # the diff. A real CLI's missing-policy arm, which skips the diff,
    # is not exercised here.

    # A missing role dies before anything is cloned: aws is shadowed for
    # this one call by a function that fails iam get-role (the stub
    # would answer exit 0), in a subshell — die is exit.
    (
        source_aws_fns
        aws() {
            [[ "$1 $2" != "iam get-role" ]] || return 1
            command aws "$@"
        }
        local out
        out=$(cmd_site_policy 2>&1); st=$?
        (( st != 0 )) || fail "a missing role must die"
        assert_contains "$out" "no role data-ui-prod-2; run foundation first" \
            "and name the verb to run"
    )
}

test_aws_fn_scalar_runs_script_functions() {
    # cmd_launch/replace wrap SCRIPT FUNCTIONS (lane_data_volume,
    # launch_instance, instance_ip). Wrapped in aws_scalar those ran
    # `aws lane_data_volume ...` — ParamValidation on a real CLI (the
    # first live launch died on it); the stub hides it by exiting 0
    # empty, which is why the suite stayed green. fn_scalar runs the
    # function and checks the output like every scalar.
    source_aws_fns
    probe_fn() { echo "$1"; }
    assert_eq "$(fn_scalar probe probe_fn ok)" "ok" "a succeeding function's output passes through"
    probe_fn() { return 1; }
    local out; out=$(fn_scalar probe probe_fn 2>&1); st=$?
    (( st != 0 )) || fail "a failing function must die"
    assert_contains "$out" "probe: call failed" "labeled die"
    probe_fn() { :; }
    out=$(fn_scalar probe probe_fn 2>&1); st=$?
    (( st != 0 )) || fail "empty output must die"
    assert_contains "$out" "empty/None" "empty dies"
}

test_publish_eip_replaces_ssh_stanza() {
    # publish-eip replaces the ~/.ssh/config stanza instead of
    # appending one (ssh honors the first stanza that matches, so an
    # older appended one would leave a new address silently ignored).
    # Through the three functions, on a fixture file: the stanza
    # collapses, survives its neighbours, lands once, and a second run
    # changes nothing.
    source_aws_fns
    local cfg="$H/ssh-config" ino after keep
    local -a lines=("HostName 9.9.9.9" "User macnod" "IdentityFile /keys/prod-2")
    local stanza
    stanza=$(printf 'Host prod-2\n    HostName 9.9.9.9\n    User macnod\n    IdentityFile /keys/prod-2')
    # Three identical stanzas (what appending left behind) collapse
    # into one carrying the new address; mode 600 and the inode
    # survive, and a second run is byte-identical.
    cat > "$cfg" <<'EOF'
Host github-work
    HostName work.example.com

Host prod-2
    HostName 1.1.1.1
    User macnod
    IdentityFile /keys/prod-2

Host prod-2
    HostName 1.1.1.1
    User macnod
    IdentityFile /keys/prod-2

Host prod-2
    HostName 1.1.1.1
    User macnod
    IdentityFile /keys/prod-2
EOF
    chmod 600 "$cfg"
    ino=$(stat -c %i "$cfg")
    ssh_config_set_alias "$cfg" prod-2 "${lines[@]}"
    assert_eq "$(cat "$cfg")" \
        "$(printf 'Host github-work\n    HostName work.example.com\n\n%s' "$stanza")" \
        "three stanzas collapse into one carrying the new address"
    assert_eq "$(stat -c %a "$cfg")" "600" "mode 600 survives"
    assert_eq "$(stat -c %i "$cfg")" "$ino" "the inode survives (the same-inode rewrite)"
    cp "$cfg" "$H/ssh-config.first"
    ssh_config_set_alias "$cfg" prod-2 "${lines[@]}"
    cmp -s "$cfg" "$H/ssh-config.first" || fail "a second run must be byte-identical"
    # Only the alias's own stanza goes: patterns that merely contain
    # it, a Match block, and every other stanza survive byte-identical.
    cat > "$cfg" <<'EOF'
Host *.prod-2
    HostName wildcard-before

Match host backup
    HostName match-block

host prod-2 backup
    HostName old
    User olduser

Host prod-2*
    ForwardAgent yes
EOF
    ssh_config_set_alias "$cfg" prod-2 "${lines[@]}"
    after=$(cat "$cfg")
    for keep in "Host *.prod-2
    HostName wildcard-before" "Match host backup
    HostName match-block" "Host prod-2*
    ForwardAgent yes"; do
        assert_contains "$after" "$keep" "a neighbouring stanza survives byte-identically"
    done
    assert_not_contains "$after" "olduser" "the lowercase two-pattern alias stanza is dropped"
    assert_eq "$(grep -c '^Host prod-2$' "$cfg")" "1" "exactly one alias stanza stands"
    # A missing file is created, mode 600, holding just the stanza.
    rm -f "$H/missing-config"
    ssh_config_set_alias "$H/missing-config" prod-2 "${lines[@]}"
    assert_eq "$(cat "$H/missing-config")" "$stanza" "a new file holds just the stanza"
    assert_eq "$(stat -c %a "$H/missing-config")" "600" "created mode 600"
    # A stanza at the top ends up after the others with one blank
    # separator, and several trailing blank lines become one.
    printf 'Host prod-2\n    HostName OLD\n\nHost other\n    HostName o\n\n\n\n' > "$cfg"
    ssh_config_set_alias "$cfg" prod-2 "${lines[@]}"
    assert_eq "$(cat "$cfg")" "$(printf 'Host other\n    HostName o\n\n%s' "$stanza")" \
        "the fresh stanza follows the others, one blank line between"
}

source_host_fns() { # extract testable functions from ops/prod-2-host.sh
    # Same extraction idiom as source_aws_fns: only the named
    # top-level functions, never the bottom-case dispatch.
    eval "$(sed -n '/^dockerfile_ros_targets()/,/^}/p; /^dockerfile_quicklisp_distinfo_url()/,/^}/p; /^nvme_by_id()/,/^}/p' \
                    "$REPO_ROOT/ops/prod-2-host.sh")"
    die() { echo "prod-2-host.sh: $*" >&2; exit 1; }
}

source_dns_fns() { # extract testable functions from ops/prod-2-dns.sh
    # Same extraction idiom as source_aws_fns: only the named
    # top-level functions, never the bottom dispatch (which dies
    # without SITE_DNS_ZONE_ID).
    eval "$(sed -n '/^normalize()/,/^}/p; /^check_name()/,/^}/p' \
                    "$REPO_ROOT/ops/prod-2-dns.sh")"
    die() { echo "prod-2-dns.sh: $*" >&2; exit 1; }
}

test_dns_check_name_contract() {
    # SITE_DNS_ZONE_ID names the data-ui.com zone itself, so its apex —
    # where the Data UI website lives — is an ordinary name here;
    # demo.data-ui.com stays refused (the wildcard certificate covers
    # it; no record is managed there), and the wildcard refusal
    # matches every wildcard name, not the bare "*." alone.
    source_dns_fns
    assert_eq "$(check_name data-ui.com)" "data-ui.com." "the zone apex passes"
    assert_eq "$(check_name Data-UI.com)" "data-ui.com." "lowercased, one trailing dot"
    assert_eq "$(check_name www.data-ui.com)" "www.data-ui.com." \
        "any other name passes: the grant is the policy's job"
    local out
    out=$(check_name demo.data-ui.com 2>&1); st=$?
    (( st != 0 )) || fail "demo.data-ui.com must stay refused"
    assert_contains "$out" "refusing 'demo.data-ui.com'" \
        "the refusal no longer calls it the zone apex"
    out=$(check_name '*.demo.data-ui.com' 2>&1); st=$?
    (( st != 0 )) || fail "a wildcard name must be refused"
    assert_contains "$out" "refusing the wildcard name" "every wildcard, not the bare '*.' alone"
}

test_host_ros_replay_is_clean() {
    # Two bake regressions, one replay: Dockerfile lines
    # "RUN ulimit -n N && ros install <rest>" must play back as ONE
    # clean host-side target, in FILE ORDER. Bake #1 died on shape —
    # the && chain, Docker quoting, and the unexpanded ${SBCL_VERSION}
    # reached roswell as literal argv (UNDEFINED-FUNCTION). Bake #2
    # died on order — sort -u alphabetized macnod/dc-eclectic ahead of
    # macnod/dc-time, but the github local-projects systems resolve
    # each other, not the quicklisp dist ("specific order important
    # here" in the Dockerfile), so eclectic's load died
    # SYSTEM-NOT-FOUND.
    source_host_fns
    local d="$H/Dockerfile.fixture"
    cat > "$d" <<'EOF'
ARG SBCL_VERSION="2.5.10"
RUN mkdir -p /root/.roswell && printf 'quicklisp.dist\t0\t%s\n' "${QUICKLISP_DISTINFO_URL}" > /root/.roswell/config
RUN ulimit -n 1048576 && ros install "sbcl-bin/${SBCL_VERSION}" && ros use "sbcl-bin/${SBCL_VERSION}"
RUN ulimit -n 1048576 && ros run -- --disable-debugger \
    --eval '(format t "~&Quicklisp dist after bootstrap: ~a~%" (ql-dist:version (ql-dist:find-dist "quicklisp")))' \
    --eval '(ql-dist:install-dist (uiop:getenv "QUICKLISP_DISTINFO_URL") :prompt nil :replace t)' \
    --eval '(unless (string= (ql-dist:canonical-distinfo-url (ql-dist:find-dist "quicklisp")) (uiop:getenv "QUICKLISP_DISTINFO_URL")) (uiop:quit 1))' \
    --quit
RUN ulimit -n 1048576 && ros install 3bmd
RUN ulimit -n 1048576 && ros install macnod/dc-time
RUN ulimit -n 1048576 && ros install macnod/dc-eclectic
RUN ulimit -n 1048576 && ros install hunchentoot && ros use hunchentoot
RUN ulimit -n 1048576 && ros install macnod/dc-time
RUN ulimit -n 1048576 && ros run -- --eval "(ql:register-local-projects)" --quit
RUN ulimit -n 1048576 && mkdir -p /app/shared-files
EOF
    local out
    out=$(dockerfile_ros_targets "$d")
    assert_eq "$out" "3bmd
macnod/dc-time
macnod/dc-eclectic
hunchentoot" "the plain targets in FILE order — dc-eclectic stays after dc-time (alphabetical flips them), the duplicate dc-time keeps one, sbcl-bin is skipped (installed from the parsed ARG), the && tail is cut, ros run / mkdir never harvested"
    # Belt and braces on the exact argv shapes that crashed bake #1.
    assert_not_contains "$out" '${' "no unexpanded Docker ARG text"
    assert_not_contains "$out" '"' "no Docker quoting carried into host argv"
    assert_not_contains "$out" '&&' "no shell chain carried into host argv"
}

test_host_nvme_by_id_keeps_the_vol_prefix() {
    # The first live launch's post-image died looking for
    # nvme-Amazon_Elastic_Block_Store_0df2... — the volume-id strip
    # removed the vol prefix too, but udev KEEPS it (verified on a
    # graviton instance: nvme-Amazon_Elastic_Block_Store_vol0df2...).
    # The constructed path never existed, so the settle hint in the
    # old die message was a red herring.
    source_host_fns
    assert_eq "$(nvme_by_id vol-0df23047dcf024830)" \
              "/dev/disk/by-id/nvme-Amazon_Elastic_Block_Store_vol0df23047dcf024830" \
              "vol- id maps to the udev name (vol kept, dash stripped)"
    assert_eq "$(nvme_by_id 0df23047dcf024830)" \
              "/dev/disk/by-id/nvme-Amazon_Elastic_Block_Store_vol0df23047dcf024830" \
              "an id already lacking the prefix maps to the same path"
    # no dash survives inside the udev serial (the part after the last _)
    local serial; serial=$(nvme_by_id vol-0d-f2 | xargs basename); serial="${serial##*_}"
    [[ "$serial" == vol* && "$serial" != *-* ]] \
        || fail "udev serial malformed: $serial (wanted vol-prefixed, dash-free)"
}

# The three --eval strings of the Quicklisp dist pin's part 2, one per
# line, from the block running from its marker to the next --quit line:
# only lines that START with --eval (the block's comment mentions
# --eval too), leading whitespace and a trailing " \" stripped.
pin_part2_evals() { # pin_part2_evals <file>
    sed -n '/Quicklisp dist pin, part 2/,/--quit/p' "$1" \
        | sed 's/^[[:space:]]*//' | grep '^--eval' | sed 's/ \\$//'
}

test_host_quicklisp_pin_mirrors_dockerfile() {
    # The AMI bake (host_base in ops/prod-2-host.sh) carries its own
    # copy of the Quicklisp dist pin; with the pin read from the
    # Dockerfile's ARG it can silently diverge from the image build in
    # three ways, one per group below.
    source_host_fns
    local real="$REPO_ROOT/Dockerfile"
    local bake="$REPO_ROOT/ops/prod-2-host.sh"

    # 1. The parser.
    local d="$H/Dockerfile.fixture"
    cat > "$d" <<'EOF'
ARG ROSWELL_VERSION="v23.10.14.114"
ARG QUICKLISP_DISTINFO_URL="http://beta.quicklisp.org/dist/quicklisp/2026-01-01/distinfo.txt"
ARG SBCL_VERSION="2.5.10"
EOF
    assert_eq "$(dockerfile_quicklisp_distinfo_url "$d")" \
              "http://beta.quicklisp.org/dist/quicklisp/2026-01-01/distinfo.txt" \
              "the parser returns the ARG's URL verbatim"
    cat > "$d" <<'EOF'
ARG ROSWELL_VERSION="v23.10.14.114"
ARG SBCL_VERSION="2.5.10"
EOF
    assert_eq "$(dockerfile_quicklisp_distinfo_url "$d")" "" \
              "no ARG, no output — host_base dies on that instead"
    cat > "$d" <<'EOF'
ARG QUICKLISP_DISTINFO_URL="http://beta.quicklisp.org/dist/quicklisp/2026-01-01/distinfo.txt"
ARG SBCL_VERSION="2.5.10"
ARG QUICKLISP_DISTINFO_URL="http://beta.quicklisp.org/dist/quicklisp/2099-01-01/distinfo.txt"
EOF
    assert_eq "$(dockerfile_quicklisp_distinfo_url "$d")" \
              "http://beta.quicklisp.org/dist/quicklisp/2026-01-01/distinfo.txt" \
              "a second ARG line is ignored — the first match wins"

    # 2. The real Dockerfile's shape.
    local url
    url=$(dockerfile_quicklisp_distinfo_url "$real")
    [[ "$url" =~ ^https?://.*/dist/quicklisp/[0-9]{4}-[0-9]{2}-[0-9]{2}/distinfo\.txt$ ]] \
        || fail "the real Dockerfile's pin is not an archived distinfo URL: [$url]"
    assert_eq "$(grep -c '^# Quicklisp dist pin, part [12]\.' "$real")" "2" \
              "exactly two pin markers"
    local regex='^RUN ulimit -n [0-9]* && ros install '
    local sbcl_line part1_line part2_line first_lib_line part2_run
    sbcl_line=$(grep -n -E "^${regex}\"sbcl-bin/" "$real" | cut -d: -f1)
    part1_line=$(grep -n '^# Quicklisp dist pin, part 1\.' "$real" | cut -d: -f1)
    part2_line=$(grep -n '^# Quicklisp dist pin, part 2\.' "$real" | cut -d: -f1)
    first_lib_line=$(grep -n -E "^${regex}" "$real" | grep -v "sbcl-bin" | head -1 | cut -d: -f1)
    assert_eq "$((part1_line < sbcl_line))$((part2_line > sbcl_line))$((part2_line < first_lib_line))" "111" \
              "the pin surrounds the sbcl-bin install and precedes the first library install"
    part2_run=$(sed -n "${part2_line},${first_lib_line}p" "$real" | grep -m1 '^RUN ')
    assert_contains "$part2_run" '--disable-debugger' "part 2's RUN carries --disable-debugger"
    assert_not_contains "$part2_run" 'quicklisp.txt' \
              "the pin never names the rolling pointer"

    # 3. The mirror.
    local evals_dockerfile evals_bake
    evals_dockerfile=$(pin_part2_evals "$real")
    evals_bake=$(pin_part2_evals "$bake")
    assert_eq "$evals_dockerfile" "$evals_bake" \
              "the bake's part 2 carries the Dockerfile's three --eval strings, byte for byte"
    assert_eq "$(printf '%s\n' "$evals_dockerfile" | wc -l)" "3" \
              "three --evals extracted from the Dockerfile"
    assert_eq "$(printf '%s\n' "$evals_bake" | wc -l)" "3" \
              "three --evals extracted from the bake"
    assert_eq "$(grep -o "printf 'quicklisp\.dist[^']*'" "$real")" \
              "$(grep -o "printf 'quicklisp\.dist[^']*'" "$bake")" \
              "the part 1 printf format is identical in both files"
}

test_ci_quicklisp_pin_mirrors_dockerfile() {
    # CI (.github/workflows/ci.yaml) carries the third copy of the
    # Quicklisp dist pin, both parts, and each part fails in its own
    # silent way. A part 1 after the Roswell action comes too late —
    # the action's sbcl-bin install is the first `ros` command there,
    # i.e. the bootstrap — and a part 2 after `make install-dependencies`
    # enforces nothing; either leaves CI on the rolling dist, red or
    # green by luck. A parser of the workflow's own could pin a wrong
    # dist consistently, since part 2 checks the installed dist against
    # the same parse.
    local real="$REPO_ROOT/Dockerfile"
    local ci="$REPO_ROOT/.github/workflows/ci.yaml"
    assert_file "$ci"

    # 1. The parser, by behavior: the workflow's own url="$(...)" line,
    #    run by bash in a scratch directory where Dockerfile is the
    #    fixture, must return what the bake's parser returns for it.
    source_host_fns
    local parse_line d f wf_url
    parse_line=$(grep -m1 "^ *url=" "$ci")
    assert_contains "$parse_line" 'ARG QUICKLISP_DISTINFO_URL=' \
              "the workflow carries a QUICKLISP_DISTINFO_URL parse line"
    d="$H/ci-parse"
    mkdir -p "$d"
    cat > "$d/two-args" <<'EOF'
ARG ROSWELL_VERSION="v23.10.14.114"
ARG QUICKLISP_DISTINFO_URL="http://beta.quicklisp.org/dist/quicklisp/2026-01-01/distinfo.txt"
ARG SBCL_VERSION="2.5.10"
ARG QUICKLISP_DISTINFO_URL="http://beta.quicklisp.org/dist/quicklisp/2099-01-01/distinfo.txt"
EOF
    printf 'ARG SBCL_VERSION="2.5.10"\n' > "$d/no-arg"
    for f in "$real" "$d/two-args" "$d/no-arg"; do
        cp "$f" "$d/Dockerfile"
        wf_url=$(cd "$d" && eval "$parse_line" && printf '%s' "${url:-}")
        assert_eq "$wf_url" "$(dockerfile_quicklisp_distinfo_url "$f")" \
                  "the workflow's parser agrees with the bake's on $(basename "$f")"
    done
    assert_contains "$(dockerfile_quicklisp_distinfo_url "$real")" '/dist/quicklisp/' \
              "the real Dockerfile has a pin for the parsers to agree on — the loop above is not vacuous"

    # 2. Part 1: the opt, in the Dockerfile's printf format, written once.
    assert_eq "$(grep -o "printf 'quicklisp\.dist[^']*'" "$real")" \
              "$(grep -o "printf 'quicklisp\.dist[^']*'" "$ci")" \
              "the part 1 printf format is identical in Dockerfile and workflow"
    assert_eq "$(grep -c "printf 'quicklisp\.dist" "$ci")" "1" \
              "the workflow writes the opt once"

    # 3. Part 2: the Dockerfile's three --eval strings, fail-closed.
    local evals_dockerfile evals_ci part2_run
    evals_dockerfile=$(pin_part2_evals "$real")
    evals_ci=$(pin_part2_evals "$ci")
    assert_eq "$evals_dockerfile" "$evals_ci" \
              "the workflow's part 2 carries the Dockerfile's three --eval strings, byte for byte"
    assert_eq "$(printf '%s\n' "$evals_ci" | wc -l)" "3" \
              "three --evals extracted from the workflow"
    part2_run=$(sed -n '/Quicklisp dist pin, part 2/,/--quit/p' "$ci" \
                    | grep -m1 'ros run')
    assert_contains "$part2_run" '--disable-debugger' \
              "the workflow's part 2 carries --disable-debugger"
    assert_not_contains "$(cat "$ci")" 'quicklisp.txt' \
              "the workflow never names the rolling pointer"

    # 4. Placement: part 1 before the Roswell action; part 2 after it
    #    and before the dependency install.
    local action_line part1_line part2_line install_line
    action_line=$(grep -n 'uses: macnod/roswell-action' "$ci" | cut -d: -f1)
    part1_line=$(grep -n "printf 'quicklisp\.dist" "$ci" | cut -d: -f1)
    part2_line=$(grep -n 'ros run -- --disable-debugger' "$ci" | cut -d: -f1)
    install_line=$(grep -n 'run: make install-dependencies' "$ci" | cut -d: -f1)
    assert_eq "$((part1_line < action_line))$((part2_line > action_line))$((part2_line < install_line))" "111" \
              "in the workflow, part 1 precedes the Roswell action; part 2 follows it and precedes make install-dependencies"
}

# ---------------------------------------------------------------------------
# Harness self-test
# ---------------------------------------------------------------------------

test_harness_counts_dying_body_as_failed() {
    # Exercise the real t() runner in a nested subshell (overriding
    # setup_harness to a bare temp dir so probes do not re-seed git
    # fixtures). Redirect 2>&1 inside $( ... ) so probe-induced
    # unbound-variable lines stay captured in $out and never appear
    # in the outer suite's output.
    local out fail_die_sec probe_root="$H/harness-probe"
    mkdir -p "$probe_root"
    out=$( (
        TEST_FILTERS=()
        TOTAL=0; PASSED=0; FAILED=0; SKIPPED=0
        unset _HARNESS_PROBE_UNBOUND
        setup_harness() { H=$(mktemp -d "$probe_root/case.XXXXXX"); }
        test_probe_pass() { assert_eq 1 1; }
        test_probe_unbound() { echo "$_HARNESS_PROBE_UNBOUND"; }
        test_probe_signal() { kill -TERM "$BASHPID"; }
        test_probe_exit_zero() { exit 0; }
        test_probe_exit_one() { exit 1; }
        test_probe_set_e() { set -e; false; }
        test_probe_nonzero_return() { return 7; }
        test_probe_skip() { skip_test "expected skip"; return 0; }
        test_probe_skip_then_die() {
            skip_test "would skip"
            echo "$_HARNESS_PROBE_UNBOUND"
        }
        test_probe_fail_then_die() {
            fail "first failure"
            echo "$_HARNESS_PROBE_UNBOUND"
        }
        test_probe_fail_then_return() {
            fail "only failure"
            return 1
        }
        t probe_pass
        t probe_unbound
        t probe_signal
        t probe_exit_zero
        t probe_exit_one
        t probe_set_e
        t probe_nonzero_return
        t probe_skip
        t probe_skip_then_die
        t probe_fail_then_die
        t probe_fail_then_return
        echo "SUMMARY: passed=$PASSED failed=$FAILED" \
             "skipped=$SKIPPED total=$TOTAL"
    ) 2>&1 )
    assert_contains "$out" \
        "SUMMARY: passed=1 failed=9 skipped=1 total=10" \
        "1 pass, 9 failures, 1 skip"
    assert_contains "$out" \
        "test body died before completing (exit 1)" \
        "unbound / exit 1 / set -e deaths record exit 1"
    assert_contains "$out" \
        "test body died before completing (exit 143)" \
        "SIGTERM death records exit 143"
    assert_contains "$out" \
        "test body died before completing (exit 0)" \
        "explicit exit 0 mid-body is caught as incomplete"
    assert_contains "$out" \
        "test body exited nonzero (7) without recording a failure" \
        "clean return with nonzero status and no fail() is caught"
    fail_die_sec=$(sed -n \
        '/^== probe_fail_then_die$/,/^== probe_fail_then_return$/p' \
        <<<"$out")
    assert_contains "$fail_die_sec" "first failure" \
        "earlier failure survives when a test later dies"
    assert_contains "$fail_die_sec" \
        "test body died before completing (exit 1)" \
        "premature death is also reported after an earlier failure"
    assert_contains "$out" "only failure" \
        "fail followed by return 1 keeps its real message"
    assert_not_contains "$out" \
        "exited nonzero (1) without recording a failure" \
        "fail followed by nonzero return gets no duplicate line"
    assert_not_contains "$out" "skipped (SKIP: would skip)" \
        "skip_test followed by death fails instead of skipping"
}

test_harness_ssh_stub_carries_stdin() {
    # The ssh stub carries standard input as the real client does. It
    # used to hand every remote this side's standard input and read none
    # of it itself, so the psql relay test passed while the real ssh of
    # the identity check before its relay ate the feed
    # (`psql <site>:prd:<name> < fix.sql` ran nothing and exited 0).
    # Without -n the remote reads standard input and what stands unread
    # at its exit is thrown away; with -n the remote reads /dev/null and
    # this side's standard input is never touched.
    local ssh="$H/bin/ssh" out st
    assert_file "$ssh"
    # No -n: a remote that reads nothing still costs this side its feed.
    out=$(printf 'select 1\n' | { "$ssh" -o BatchMode=yes prod-2 true; cat; } 2>/dev/null)
    assert_eq "$out" "" "without -n the feed is gone once the remote exits"
    # A remote that reads gets it whole, and its status is the stub's.
    out=$(printf 'select 1\n' | "$ssh" -o BatchMode=yes prod-2 'cat; exit 3' 2>/dev/null); st=$?
    assert_eq "$out" "select 1" "a remote that reads standard input gets the feed"
    assert_eq "$st" "3" "and its status is the stub's"
    # -n: the feed stays where it was.
    out=$(printf 'select 1\n' | { "$ssh" -n -o BatchMode=yes prod-2 true; cat; } 2>/dev/null)
    assert_eq "$out" "select 1" "with -n standard input is left whole"
    out=$(printf 'select 1\n' | "$ssh" -n -o BatchMode=yes prod-2 'cat; exit 3' 2>/dev/null); st=$?
    assert_eq "$out" "" "with -n the remote reads /dev/null instead"
    assert_eq "$st" "3" "and its status is still the stub's"
    # A standard input with nothing to read does not hold the stub open
    # once the remote has exited: the stub returns at once with the
    # remote's status. The writer (sleep 30) outlives the timeout (2s) on
    # purpose: a stub that waits for the writer to close — a drain with
    # no read -t 0 before it — is killed by timeout, status 124 and no
    # output. A writer that ends first (sleep 5 under timeout 20) let
    # that stub pass as well.
    out=$(timeout 2 bash -c '{ sleep 30 & } | { "$0" -o BatchMode=yes prod-2 "exit 7"; echo " rc=$?"; }' "$ssh" 2>/dev/null); st=$?
    assert_eq "$st" "0" \
        "the stub does not wait for a silent standard input's writer to close"
    assert_eq "$out" " rc=7" "and returns with the remote's status"
}

# ---------------------------------------------------------------------------
# Main
# ---------------------------------------------------------------------------

# Filters: CLI args (name substrings) when given; an inherited
# TEST_FILTERS environment variable (space-separated) otherwise; neither
# means run everything. TEST_FILTERS is always a real array afterward —
# an unset/scalar value here crashed t() under set -u, and the previous
# form ("${@:-}") collapsed "no args" into a one-empty-string array
# whose empty substring matched EVERY test — silently disabling
# filtering.
test_swank_production_only_refusal() {
    export HOME="$H"
    write_site_marker prod-2
    local shape
    for shape in "swank start prod-2 todos" "swank stop prod-2 todos" "swank list"; do
        : > "$STUB/ssh.log"; : > "$STUB/kubectl.log"; : > "$STUB/systemctl.log"
        expect_die "swank is a workstation verb" run_prod2 $shape
        assert_eq "$(cat "$STUB/ssh.log" "$STUB/kubectl.log" "$STUB/systemctl.log" 2>/dev/null | wc -l)" "0" \
            "no stub calls on production-only refusal: ${shape}"
    done
}

test_swank_one_hop_start_happy_path() {
    export HOME="$H"
    write_site_marker evo-x2
    mkdir -p "$STUB/k8s/deploy/dataui-todos"
    echo "4005" > "$STUB/k8s/deploy/dataui-todos/dataui-todos"
    : > "$STUB/ssh.log"; : > "$STUB/systemctl.log"

    local out
    out=$(CLI_DATA_UI_STATE="$H/state" run_cli swank start evo-x2 todos 2>&1) || fail "one-hop swank start failed: $out"
    assert_contains "$out" "M-x slime-connect RET 127.0.0.1 RET 4005" "slime-connect hint printed"

    local unit_file="$H/.config/systemd/user/dataui-swank-forward-todos-4005.service"
    [[ -f "$unit_file" ]] || fail "expected local forward unit file at ${unit_file}"
    assert_contains "$(cat "$unit_file")" "port-forward deploy/dataui-todos 4005:4005 --address 127.0.0.1" \
        "unit ExecStart has kubectl port-forward"
    assert_contains "$(cat "$STUB/systemctl.log")" "--user start dataui-swank-forward-todos-4005.service" \
        "systemctl --user start logged"
    assert_eq "$(wc -l < "$STUB/ssh.log")" "0" "one-hop start makes zero ssh calls"
}

test_swank_duplicate_start_and_hyphenated_model() {
    export HOME="$H"
    write_site_marker evo-x2
    mkdir -p "$H/.config/systemd/user" "$STUB/k8s/deploy/dataui-todos" "$STUB/k8s/deploy/dataui-scene"
    echo "4005" > "$STUB/k8s/deploy/dataui-todos/dataui-todos"
    echo "4005" > "$STUB/k8s/deploy/dataui-scene/dataui-scene"

    # Pre-seed existing one-hop forward for todos
    echo "[Service]" > "$H/.config/systemd/user/dataui-swank-forward-todos-4005.service"
    : > "$STUB/systemctl.log"
    expect_die "Swank tunnel already exists for evo-x2/todos" \
        env CLI_DATA_UI_STATE="$H/state" run_cli swank start evo-x2 todos 4006
    [[ ! -f "$H/.config/systemd/user/dataui-swank-forward-todos-4006.service" ]] \
        || fail "duplicate one-hop start must not write second unit"
    assert_eq "$(wc -l < "$STUB/systemctl.log")" "0" "duplicate one-hop start calls no systemctl"

    # Pre-seed existing two-hop tunnel for prod-2/todos
    cat > "$H/.config/systemd/user/dataui-swank-tunnel-prod-2-todos.service" <<'EOF'
[Service]
ExecStart=/usr/bin/ssh -N -L 4005:127.0.0.1:4005 -o ServerAliveInterval=30 -o ExitOnForwardFailure=yes prod-2
EOF
    : > "$STUB/systemctl.log"
    expect_die "Swank tunnel already exists for prod-2/todos" \
        env CLI_DATA_UI_STATE="$H/state" run_cli swank start prod-2 todos 4006
    assert_eq "$(wc -l < "$STUB/systemctl.log")" "0" "duplicate two-hop start calls no systemctl"

    # Hyphenated model non-collision: scene-book exists, starting scene on 4006 must succeed
    echo "[Service]" > "$H/.config/systemd/user/dataui-swank-forward-scene-book-4005.service"
    local out
    out=$(CLI_DATA_UI_STATE="$H/state" run_cli swank start evo-x2 scene 4006 2>&1) \
        || fail "hyphenated-model one-hop start failed: $out"
    [[ -f "$H/.config/systemd/user/dataui-swank-forward-scene-4006.service" ]] \
        || fail "expected scene forward unit"
    [[ -f "$H/.config/systemd/user/dataui-swank-forward-scene-book-4005.service" ]] \
        || fail "scene-book forward unit must remain untouched"
}

test_swank_two_hop_start_happy_path() {
    export HOME="$H"
    export STUB_REMOTE_HOME="$H/remote-home"
    write_site_marker evo-x2
    mkdir -p "$STUB/systemd-units-remote" "$STUB/k8s/deploy/dataui-todos"
    echo "4005" > "$STUB/k8s/deploy/dataui-todos/dataui-todos"
    : > "$STUB/ssh.log"; : > "$STUB/systemctl.log"

    local out
    out=$(CLI_DATA_UI_STATE="$H/state" run_cli swank start prod-2 todos 4006 2>&1) \
        || fail "two-hop swank start failed: $out"
    assert_contains "$out" "M-x slime-connect RET 127.0.0.1 RET 4006" "two-hop slime-connect hint printed"

    local rem_unit="$H/remote-home/.config/systemd/user/dataui-swank-forward-todos-4006.service"
    local loc_unit="$H/.config/systemd/user/dataui-swank-tunnel-prod-2-todos.service"
    [[ -f "$rem_unit" ]] || fail "expected remote forward unit at ${rem_unit}"
    [[ -f "$loc_unit" ]] || fail "expected local tunnel unit at ${loc_unit}"
    assert_contains "$(cat "$rem_unit")" "port-forward deploy/dataui-todos 4006:4005 --address 127.0.0.1" \
        "remote forward unit ExecStart"
    assert_contains "$(cat "$loc_unit")" "-N -L 4006:127.0.0.1:4006 -o ServerAliveInterval=30 -o ExitOnForwardFailure=yes prod-2" \
        "local tunnel unit ExecStart"
    assert_contains "$(cat "$STUB/systemd-units-remote/dataui-swank-forward-todos-4006.service")" "active" \
        "remote unit active in systemd-units-remote"
    assert_contains "$(cat "$STUB/systemd-units/dataui-swank-tunnel-prod-2-todos.service")" "active" \
        "local tunnel unit active in systemd-units"
    assert_contains "$(cat "$STUB/ssh.log")" 'kubectl\ -n\ dataui-todos\ get\ deploy\ dataui-todos' \
        "remote kubectl preflight logged in ssh.log"
    assert_contains "$(cat "$STUB/ssh.log")" 'systemctl\ --user\ start\ dataui-swank-forward-todos-4006.service' \
        "remote systemctl start logged in ssh.log"
}

test_swank_port_collisions() {
    export HOME="$H"
    export STUB_REMOTE_HOME="$H/remote-home"
    write_site_marker evo-x2
    mkdir -p "$STUB/ss" "$STUB/ss-remote" "$STUB/systemd-units-remote" "$STUB/k8s/deploy/dataui-todos"
    echo "4005" > "$STUB/k8s/deploy/dataui-todos/dataui-todos"

    # Local port collision
    touch "$STUB/ss/4005"
    : > "$STUB/systemctl.log"
    expect_die "Local port 4005 is already in use" \
        env CLI_DATA_UI_STATE="$H/state" run_cli swank start evo-x2 todos 4005
    assert_eq "$(wc -l < "$STUB/systemctl.log")" "0" "local collision writes no units"
    rm -f "$STUB/ss/4005"

    # Remote port collision (local clean)
    touch "$STUB/ss-remote/4006"
    : > "$STUB/systemctl.log"
    expect_die "Remote port 4006 is already in use on prod-2" \
        env CLI_DATA_UI_STATE="$H/state" run_cli swank start prod-2 todos 4006
    [[ ! -f "$H/remote-home/.config/systemd/user/dataui-swank-forward-todos-4006.service" ]] \
        || fail "remote collision must not write remote unit"
    [[ ! -f "$H/.config/systemd/user/dataui-swank-tunnel-prod-2-todos.service" ]] \
        || fail "remote collision must not write local unit"
}

test_swank_preflight_repl_nil_and_missing_deploy() {
    export HOME="$H"
    write_site_marker evo-x2
    mkdir -p "$STUB/k8s/deploy/dataui-todos"
    : > "$STUB/k8s/deploy/dataui-todos/dataui-todos"

    # :repl nil (empty SWANK_PORT)
    expect_die "model todos has :repl nil" \
        env CLI_DATA_UI_STATE="$H/state" run_cli swank start evo-x2 todos

    # Missing deployment
    expect_die "Deployment dataui-nosuch not found" \
        env CLI_DATA_UI_STATE="$H/state" run_cli swank start evo-x2 nosuch
}

test_swank_stop_one_hop_and_two_hop() {
    export HOME="$H"
    export STUB_REMOTE_HOME="$H/remote-home"
    write_site_marker evo-x2
    mkdir -p "$H/.config/systemd/user" "$H/remote-home/.config/systemd/user" "$STUB/systemd-units-remote"

    # One-hop hyphenated non-collision: only scene-book exists; stopping scene must die and leave scene-book
    echo "[Service]" > "$H/.config/systemd/user/dataui-swank-forward-scene-book-4005.service"
    echo "disabled active inv1" > "$STUB/systemd-units/dataui-swank-forward-scene-book-4005.service"
    expect_die "no tunnel for evo-x2/scene" \
        env CLI_DATA_UI_STATE="$H/state" run_cli swank stop evo-x2 scene
    [[ -f "$H/.config/systemd/user/dataui-swank-forward-scene-book-4005.service" ]] \
        || fail "scene-book unit must remain after failed scene stop"

    # Seed scene too; stopping scene removes only scene
    echo "[Service]" > "$H/.config/systemd/user/dataui-swank-forward-scene-4006.service"
    echo "disabled active inv2" > "$STUB/systemd-units/dataui-swank-forward-scene-4006.service"
    : > "$STUB/systemctl.log"
    CLI_DATA_UI_STATE="$H/state" run_cli swank stop evo-x2 scene >/dev/null \
        || fail "one-hop stop scene failed"
    [[ ! -f "$H/.config/systemd/user/dataui-swank-forward-scene-4006.service" ]] \
        || fail "scene unit should be removed"
    [[ -f "$H/.config/systemd/user/dataui-swank-forward-scene-book-4005.service" ]] \
        || fail "scene-book unit should remain"
    assert_contains "$(cat "$STUB/systemctl.log")" "--user stop dataui-swank-forward-scene-4006.service" \
        "one-hop stop logged systemctl stop"

    # Two-hop stop with local tunnel unit stops/removes exact remote forward, leaving another port untouched
    cat > "$H/.config/systemd/user/dataui-swank-tunnel-prod-2-todos.service" <<'EOF'
[Service]
ExecStart=/usr/bin/ssh -N -L 4006:127.0.0.1:4006 -o ServerAliveInterval=30 -o ExitOnForwardFailure=yes prod-2
EOF
    echo "disabled active inv3" > "$STUB/systemd-units/dataui-swank-tunnel-prod-2-todos.service"
    echo "[Service]" > "$H/remote-home/.config/systemd/user/dataui-swank-forward-todos-4006.service"
    echo "disabled active inv4" > "$STUB/systemd-units-remote/dataui-swank-forward-todos-4006.service"
    echo "[Service]" > "$H/remote-home/.config/systemd/user/dataui-swank-forward-todos-4009.service"
    echo "disabled active inv5" > "$STUB/systemd-units-remote/dataui-swank-forward-todos-4009.service"

    CLI_DATA_UI_STATE="$H/state" run_cli swank stop prod-2 todos >/dev/null \
        || fail "two-hop stop prod-2 todos failed"
    [[ ! -f "$H/.config/systemd/user/dataui-swank-tunnel-prod-2-todos.service" ]] \
        || fail "local tunnel unit should be removed"
    [[ ! -f "$H/remote-home/.config/systemd/user/dataui-swank-forward-todos-4006.service" ]] \
        || fail "matched remote forward unit should be removed"
    assert_contains "$(cat "$STUB/systemd-units-remote/dataui-swank-forward-todos-4006.service")" "inactive" \
        "matched remote forward unit stopped"
    [[ -f "$H/remote-home/.config/systemd/user/dataui-swank-forward-todos-4009.service" ]] \
        || fail "other-port remote forward unit must remain untouched"
    assert_contains "$(cat "$STUB/systemd-units-remote/dataui-swank-forward-todos-4009.service")" "active" \
        "other-port remote forward unit must stay active"

    # Two-hop stop with NO local tunnel unit when remote forward exists: refuse & leave untouched
    expect_die "dataui-swank-forward-todos-4009.service" \
        env CLI_DATA_UI_STATE="$H/state" run_cli swank stop prod-2 todos
    [[ -f "$H/remote-home/.config/systemd/user/dataui-swank-forward-todos-4009.service" ]] \
        || fail "remote forward unit must not be removed without local tunnel unit"
    assert_contains "$(cat "$STUB/systemd-units-remote/dataui-swank-forward-todos-4009.service")" "active" \
        "remote forward unit must stay active without local tunnel unit"

    # Nothing found on two-hop
    expect_die "no tunnel for prod-2/nosuch" \
        env CLI_DATA_UI_STATE="$H/state" run_cli swank stop prod-2 nosuch
}

test_swank_list_one_hop_two_hop_and_unpaired() {
    export HOME="$H"
    export STUB_REMOTE_HOME="$H/remote-home"
    write_site_marker evo-x2
    mkdir -p "$H/.config/systemd/user" "$STUB/systemd-units-remote"

    # Local one-hop forward (todos on 4005)
    echo "[Service]" > "$H/.config/systemd/user/dataui-swank-forward-todos-4005.service"
    echo "disabled active inv1" > "$STUB/systemd-units/dataui-swank-forward-todos-4005.service"

    # Local two-hop tunnel + paired remote forward (hyphenated site prod-2, hyphenated model scene-book)
    cat > "$H/.config/systemd/user/dataui-swank-tunnel-prod-2-scene-book.service" <<'EOF'
[Service]
ExecStart=/usr/bin/ssh -N -L 4006:127.0.0.1:4006 -o ServerAliveInterval=30 -o ExitOnForwardFailure=yes prod-2
EOF
    echo "disabled active inv2" > "$STUB/systemd-units/dataui-swank-tunnel-prod-2-scene-book.service"
    echo "disabled active inv3" > "$STUB/systemd-units-remote/dataui-swank-forward-scene-book-4006.service"

    # Unpaired remote forward (backlog on 4007)
    echo "disabled active inv4" > "$STUB/systemd-units-remote/dataui-swank-forward-backlog-4007.service"

    local out
    out=$(CLI_DATA_UI_STATE="$H/state" run_cli swank list 2>&1) || fail "swank list failed: $out"
    assert_contains "$out" "evo-x2" "one-hop site from local_site"
    assert_contains "$out" "todos" "one-hop model present"
    assert_contains "$out" "4005" "one-hop port present"
    assert_contains "$out" "prod-2" "two-hop hyphenated site present"
    assert_contains "$out" "scene-book" "two-hop hyphenated model present"
    assert_contains "$out" "4006" "two-hop port present"
    assert_contains "$out" "backlog" "unpaired remote forward model present"
    assert_contains "$out" "absent" "unpaired remote forward shows local absent"
}

_filters="${TEST_FILTERS:-}"
TEST_FILTERS=()
if (( $# > 0 )); then
    TEST_FILTERS=("$@")
elif [[ -n "$_filters" ]]; then
    read -ra TEST_FILTERS <<< "$_filters"
fi
main() {
    mkdir -p /tmp/data-ui-checkout-tests 2>/dev/null || true
    echo "checkout-tests.sh — $(date -u +%FT%TZ)"
    echo "repo under test: $REPO_ROOT"

    t sources_default_public_master
    t sources_explicit_private
    t sources_slash_branch
    t sources_switch_keeps_independent_branches
    t sources_tags_stay_local

    t parsing_deploy_flags
    t parsing_model_operand_grammar
    t parsing_name_mismatch_before_mutation

    t invocation_from_root_and_tmp_and_dirty_dev

    t bootstrap_missing_checkout_clones
    t bootstrap_nonrepo_nonempty_fails_untouched
    t bootstrap_wrong_url_and_origin_only
    t bootstrap_only_mode

    t selection_noop_and_ff
    t selection_dirty_aborts_without_destruction
    t selection_ahead_diverged_rewound_nonff
    t selection_dirty_aborts_under_dryrun_and_modelfile
    t selection_ignored_files_pass
    t selection_git_env_contamination
    t selection_missing_remote_branch

    t envelope_body_runs_once_and_status_propagates
    t envelope_wrong_root_host_sha_lock
    t envelope_cwd_of_selected_checkout_rejected

    t lockprobe_free_lock_and_wrong_file
    t lockprobe_held_by_another_process

    t contention_serializes_and_lock_survives_exec
    t contention_independent_roles_and_root
    t contention_holder_death_with_surviving_child

    t remote_production_launcher_arm
    t remote_bootstrap_launcher_arm
    t remote_neither_launcher_fails
    t remote_metacharacter_safety_and_allowlist
    t remote_no_local_selection_under_dryrun
    t remote_delete_forwards_confirmation_over_ssh_t

    t handoff_relative_and_absolute_resolution
    t handoff_invalid_inputs_die_before_mutation
    t handoff_stable_copy_changes_only_after_both_gates
    t handoff_failure_at_stage_leaves_stable_identical
    t handoff_tags_come_from_envelope_sha
    t handoff_dry_run_leaves_incoming_identical

    t buildcontext_canonical_is_curated
    t buildcontext_tracked_models_local_refuses
    t buildcontext_vip_context_contains_exactly_its_handoff
    t buildcontext_vip_collision_refused_before_compile
    t buildcontext_adoption_sequence
    t buildcontext_reexec_preserves_worker_env
    t datachannel_no_interpolated_evals

    t recovery_post_rollout_failure_writes_record
    t recovery_record_drives_delete_and_route_removal
    t hop_probe_polls_past_transient_refusal
    t hop_probe_unreachable_band_fails_closed
    t leftovers_move_to_orphaned_candidates
    t remote_transfer_never_writes_production_before_clean_check

    t delete_no_fetch_no_clean_required
    t delete_cds_before_identity_from_any_cwd
    t delete_explicit_model_file_via_its_own_envelope
    t delete_validates_identity_before_snapshot_or_confirmation
    t delete_legacy_identity_migration_then_delete

    t drain_query_real_postgres

    t deploy_from_modelbank_arg_parsing
    t deploy_from_modelbank_row_errors
    t deploy_from_modelbank_local_evo_x2
    t deploy_from_modelbank_canonical_collision_refused
    t deploy_from_modelbank_site_prod2
    t deploy_from_modelbank_real_postgres

    t deploy_modelbank_step_off_without_credentials
    t deploy_modelbank_row_updated_then_current
    t deploy_modelbank_row_created_ambiguous_down
    t deploy_modelbank_prod2_uses_the_url

    t routing_preserved_and_local_defaults
    t routing_inner_arms_enter_staging_first
    t snapshot_copy_triple_and_retarget
    t snapshot_site_grammar_and_local_prefix
    t snapshot_site_list_and_save_relay
    t snapshot_site_copy_pull
    t snapshot_site_copy_push
    t snapshot_site_copy_verification_and_cleanup
    t snapshot_site_copy_relay_two_remotes
    t routing_named_repl_db_psql_run_no_npm
    t routing_active_profile_repl_refusal_mutates_nothing
    t routing_wrong_hosts_fail_before_mutation
    t psql_target_grammar
    t psql_named_targets_confirm_on_the_terminal
    t psql_addresses_never_route
    t psql_prd_session_runs_in_the_pod
    t psql_prd_relay_two_sites
    t logs_target_grammar
    t logs_bare_name_chain
    t logs_prd_local_argv
    t logs_reader_argv
    t logs_prd_relay_two_sites
    t logs_boundary_prod2

    t item_ports_profile_create_skips_item_ports
    t item_create_allocates_and_writes_once
    t item_start_creates_then_enables_once
    t item_stop_disables_and_downs_both_projects
    t item_serve_hands_ros_the_contract
    t item_status_model_and_restart
    t item_which_names_the_item
    t item_verbs_refuse_a_non_owner
    t item_status_answers_a_member
    t item_clone_is_detected_by_three_signals
    t item_clone_dev_verbs_use_the_item
    t item_snapshot_itm_address

    t quiesce_failed_reload_aborts
    t quiesce_absent_profile_and_stopped_unit
    t quiesce_unexposed_profile_skips_reload
    t quiesce_state_ordering
    t quiesce_target_sha_written_after_fetch
    t quiesce_drain_blocked_worker_completes
    t quiesce_drain_timeout_stranded_row
    t quiesce_generate_in_flight

    t activation_edemo_refusal
    t activation_extra_options_fail
    t activation_originally_unexposed_never_exposed
    t activation_no_exposure_after_failed_health
    t activation_protocol_mismatch_blocks_expose
    t activation_full_cycle_and_fast_path
    t activation_stale_origin_blocks_expose
    t activation_modelbank_own_row
    t activation_staging_then_production_order

    t update_full_flow_default_private
    t update_explicit_source_and_generated_files_ignored
    t update_lockfile_required
    t update_two_consecutive_builds
    t update_gate_stops_at_first_failure
    t update_no_lifecycle_verbs
    t update_untouched_disabled_profiles
    t update_modelbank_rows_after_the_gates
    t update_activating_profile_aborts

    t prewarm_failure_installs_nothing
    t prewarm_elapsed_printed
    t healthgate_slow_unit_passes_within_deadline
    t healthgate_invocation_change_mid_poll_fails
    t healthgate_pre_restart_lines_cannot_satisfy
    t journal_identity_line_matches_gate_contract

    t sd_timer_combinations_restored_exactly
    t sd_unknown_timer_states_fail_untouched
    t sd_reset_service_states
    t sd_reset_running_at_final_check_aborts
    t sd_missing_lock_root_fails
    t sd_npm_failure_no_ops
    t sd_install_failure_reports_changed_destinations
    t sd_daemon_reload_failure
    t sd_restoration_failure_after_failed_stop

    t reset_noargs_under_held_lock_refuses
    t reset_stale_installed_script_installs_nothing

    t wrapper_profile_run_string_order
    t sbcl_two_checkout_load_contract

    t site_marker_wins_and_invalid_dies
    t site_defaults_armed_by_marker
    t site_envelope_host_check_follows_marker
    t site_production_only_boundary
    t site_production_only_boundary_routing_shapes
    t forwarder_entry_env_membership
    t init_sql_failure_is_loud
    t deploy_template_sets_log_severity
    t registry_hit_skips_compile_and_build
    t registry_miss_builds_imports_pushes
    t registry_push_failure_warns_and_succeeds
    t registry_pull_failure_falls_back_to_build
    t registry_rebuild_logs_in_builds_and_pushes
    t registry_import_failure_aborts
    t registry_vip_bytes_change_the_tag
    t registry_dry_run_purity
    t registry_absent_legacy_image_name

    t update_local_refreshes_all_shapes
    t update_local_dirty_clone_dies_before_compile
    t update_local_registry_hit_skips_refresh
    t update_local_recorded_release_skips_refresh
    t update_local_git_env_poison

    t gate_explicit_pins_and_never_routes_dns
    t guard_wildcard_shadowed_name_and_overrides
    t summary_publication_verdicts

    t release_record_gates_and_shape
    t recorded_release_pull_or_die
    t recorded_release_drives_the_render

    t cutover_refusals
    t cutover_happy_path_and_rerun
    t cutover_apex_publishes_and_deletes
    t cutover_half_finished_converges
    t cutover_route53_failure_leaves_no_row
    t dns_check_name_contract
    t delete_midsequence_failure_rerun_converges
    t delete_dns_only_when_its_ours
    t delete_domain_evidence_union

    t rebirth_inventory_and_missing_manifest
    t rebirth_adopt_never_restores
    t rebirth_fresh_materializes_and_restores
    t rebirth_sweep_verdict_switch
    t rebirth_files_tree_precondition
    t rebirth_first_failure_stops_the_run
    t rebirth_preflight_dies
    t rebirth_vip_record_and_missing_bytes
    t rebirth_child_lock_duplication_is_load_bearing

    t recover_backlog_hourly_expiry_and_fallback
    t recover_scenebook_tiers_and_age_gap
    t recover_blog_prod2_hourly_then_daily
    t recover_business_prod2_hourly_then_daily

    t aws_fence_stops_every_match
    t aws_fence_mixed_shutting_down_waits
    t aws_fence_waiter_failure_dies
    t aws_no_validated_ami_or_snapshot_dies
    t aws_launch_names_its_ami
    t aws_record_names_come_from_models
    t aws_add_app_private_and_public
    t aws_add_app_refuses_bad_identity
    t aws_add_app_accepts_the_apex
    t aws_site_policy_covers_each_lineage
    t aws_site_policy_verb_reapplies
    t aws_fn_scalar_runs_script_functions
    t publish_eip_replaces_ssh_stanza
    t host_ros_replay_is_clean
    t host_quicklisp_pin_mirrors_dockerfile
    t ci_quicklisp_pin_mirrors_dockerfile
    t host_nvme_by_id_keeps_the_vol_prefix
    t harness_counts_dying_body_as_failed
    t harness_ssh_stub_carries_stdin

    t swank_production_only_refusal
    t swank_one_hop_start_happy_path
    t swank_duplicate_start_and_hyphenated_model
    t swank_two_hop_start_happy_path
    t swank_port_collisions
    t swank_preflight_repl_nil_and_missing_deploy
    t swank_stop_one_hop_and_two_hop
    t swank_list_one_hop_two_hop_and_unpaired

    echo
    echo "=========================================="
    echo "checkout-tests: ${PASSED} passed, ${FAILED} failed, ${SKIPPED} skipped (of ${TOTAL})"
    echo "=========================================="
    [[ -n "${H_OLD:-}" ]] && rm -rf "$H_OLD" 2>/dev/null || true
    (( FAILED == 0 ))
}

main
