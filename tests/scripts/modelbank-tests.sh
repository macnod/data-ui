#!/bin/bash
# tests/scripts/modelbank-tests.sh — the light unit suite of
# scripts/lib/modelbank.sh, the deployment's Model Bank client and row
# sync (a canonical model's row brought to the deployed code after the
# health gates).
#
# Plain Bash; the tiny framework of checkout-tests.sh (assert_eq,
# assert_contains, t <name>, a filter argument that selects tests by
# substring); no sandbox — each test makes one temp directory under
# $TMPDIR and removes it. The library is sourced once, standalone: the
# file defines what scripts/data-ui provides by the time it sources the
# library (die, local_site, STAGING_HOST, DATA_UI_STATE,
# SBCL_HEAP_ARGS, profile_env_path, resolve_model_file), and
# checkout_git is defined after it to answer `show` from a fixture
# file, so no git and no SBCL run. One bin directory goes first on
# PATH: curl is a link to fake-modelbank.sh, and ros is a stub that
# records its argv and honors the reader's three-lines-per-path contract
# from fields/<stem>/<name|title|version> files.
#
# Usage: tests/scripts/modelbank-tests.sh [test-name-substring...]

set -u

REPO_ROOT="$(cd "$(dirname "$(dirname "$(dirname "$(readlink -f "$0")")")")" && pwd)"
LIB="$REPO_ROOT/scripts/lib/modelbank.sh"
FAKE="$REPO_ROOT/tests/scripts/fake-modelbank.sh"
ORIG_PATH="$PATH"

TOTAL=0; PASSED=0; FAILED=0; SKIPPED=0
CURRENT=""
T=""
# One password per run, so test 15 can look for exactly it.
MB_PASSWORD="pw-$(head -c 12 /proc/sys/kernel/random/uuid 2>/dev/null)-1"
MB_SHA=082c7cc123456789012345678901234567890abcd

# ---------------------------------------------------------------------------
# Tiny framework
# ---------------------------------------------------------------------------

fail() {
    # Recorded for t() to print under the test's name.
    echo "$*" >> "$FAILS_FILE"
}

note() { echo "    note: $*" >&2; }

assert_eq() {
    [[ "$1" == "$2" ]] || fail "assert_eq: got [$1] wanted [$2]${3:+ — $3}"
}

assert_contains() {
    [[ "$1" == *"$2"* ]] || fail "assert_contains: [${2}] not found in: ${1:0:400}${3:+ — $3}"
}

assert_not_contains() {
    [[ "$1" != *"$2"* ]] || fail "assert_not_contains: [${2}] unexpectedly found in: ${1:0:400}${3:+ — $3}"
}

t() {
    local name="$1"
    local filter_ok=0 f sub_st=0
    if (( ${#TEST_FILTERS[@]} > 0 )); then
        for f in "${TEST_FILTERS[@]}"; do
            [[ "$name" == *"$f"* ]] && filter_ok=1
        done
        (( filter_ok )) || return 0
    fi
    # The last test's world, when its body died before it was removed.
    rm -rf "${TMPDIR:-/tmp}"/data-ui-modelbank-tests.* 2>/dev/null || true
    CURRENT="$name"; TOTAL=$((TOTAL+1))
    : > "$FAILS_FILE"
    echo "== $name"
    (
        "test_$name"
    )
    sub_st=$?
    if (( sub_st != 0 )) && [[ ! -s "$FAILS_FILE" ]]; then
        echo "test body exited nonzero (${sub_st}) without recording a failure" >> "$FAILS_FILE"
    fi
    if [[ -s "$FAILS_FILE" ]]; then
        FAILED=$((FAILED+1))
        sed 's/^/    FAIL: /' "$FAILS_FILE"
    else
        PASSED=$((PASSED+1))
    fi
    rm -rf "${TMPDIR:-/tmp}"/data-ui-modelbank-tests.* 2>/dev/null || true
    CURRENT=""
}

# ---------------------------------------------------------------------------
# What scripts/data-ui provides by the time it sources the library
# ---------------------------------------------------------------------------

STAGING_HOST="evo-x2"
SBCL_HEAP_ARGS=()
STAGING_CHECKOUT=""

die() { echo "ERROR: $*" >&2; exit 1; }

local_site() {
    # The marker of the test's state directory; else the hostname, as
    # the real one reads ${DATA_UI_STATE}/site.
    local marker="${T:?}/state/site"
    if [[ -e "$marker" ]]; then head -n1 "$marker" 2>/dev/null; else hostname; fi
}

profile_env_path() { echo "${T:?}/profiles/$1/profile.env"; }

resolve_model_file() {
    # The real one's order, against the test's tree: models/<name>.lisp,
    # then models/local/<name>.lisp; empty when neither exists.
    local name="$1"
    if [[ -f "${T:?}/tree/models/${name}.lisp" ]]; then
        echo "models/${name}.lisp"
    elif [[ -f "$T/tree/models/local/${name}.lisp" ]]; then
        echo "models/local/${name}.lisp"
    fi
}

source "$LIB"

checkout_git() {
    # checkout_git CHECKOUT show SHA:PATH — the fixture blob at
    # blobs/<sha>/<path>; any other call, or a missing blob, fails.
    [[ "${2:-}" == show ]] || return 1
    local f="${T:?}/blobs/${3%%:*}/${3#*:}"
    [[ -f "$f" ]] || return 1
    cat "$f"
}

# ---------------------------------------------------------------------------
# The world of one test
# ---------------------------------------------------------------------------

mb_mk() {
    # mb_mk — a fresh world: T and its parts. state/ holds the site
    # marker and the credentials file; profiles/ the Model Bank host
    # profile; fake/ the fake Model Bank's state; fields/ what the ros
    # stub answers; blobs/ the deployed code; tree/ the staging
    # checkout's model files; tmp/ the run's TMPDIR.
    T=$(mktemp -d "${TMPDIR:-/tmp}/data-ui-modelbank-tests.XXXXXX")
    mkdir -p "$T/bin" "$T/fake" "$T/state" "$T/fields" "$T/blobs" "$T/profiles" "$T/tree" "$T/tmp"
    printf '%s\n' "$STAGING_HOST" > "$T/state/site"
    STAGING_CHECKOUT="$T/tree"
    export STAGING_CHECKOUT
    mb_profile modelbank 8400
    printf '%s\n%s\n' deploy "$MB_PASSWORD" > "$T/fake/creds"
    echo '[]' > "$T/fake/models.json"
    echo '[]' > "$T/fake/notes.json"
    ln -s "$FAKE" "$T/bin/curl"
    cat > "$T/bin/ros" <<'EOF'
#!/bin/bash
# ros stub (tests/scripts/modelbank-tests.sh): records its arguments
# and answers modelbank_sync_read_model_fields' three-lines-per-path
# contract from $MB_FIELDS/<stem>/<name|title|version> — NIL for a
# missing field file, UNREADABLE on all three while
# $MB_FIELDS/unreadable/<stem> stands and for a path that is not
# absolute (the real reader seeks a relative path under the checkout,
# where no file of the run stands). It copies the paths file it was
# given to paths-seen. $MB_FIELDS/short-reply drops the last line;
# $MB_FIELDS/ros-fails exits non-zero.
{ printf '%q ' "$@"; echo; } >> "$FAKE_MODELBANK_DIR/argv.log"
cp "${DATA_UI_MODEL_PATHS:?}" "$FAKE_MODELBANK_DIR/paths-seen"
[[ -f "$MB_FIELDS/ros-fails" ]] && exit 1
out=""
while IFS= read -r p; do
    [[ -n "$p" ]] || continue
    stem=$(basename "$p" .lisp)
    if [[ "$p" != /* || -e "$MB_FIELDS/unreadable/$stem" ]]; then
        out+="UNREADABLE"$'\n'"UNREADABLE"$'\n'"UNREADABLE"$'\n'
        continue
    fi
    for key in name title version; do
        if [[ -f "$MB_FIELDS/$stem/$key" ]]; then
            out+="$(cat "$MB_FIELDS/$stem/$key")"$'\n'
        else
            out+="NIL"$'\n'
        fi
    done
done < "$DATA_UI_MODEL_PATHS"
if [[ -f "$MB_FIELDS/short-reply" ]]; then
    out=$(printf '%s' "$out" | sed '$d')
fi
printf '%s' "$out"
exit 0
EOF
    chmod +x "$T/bin/ros"
    export PATH="$T/bin:$ORIG_PATH"
    export FAKE_MODELBANK_DIR="$T/fake" MB_FIELDS="$T/fields"
    export DATA_UI_STATE="$T/state"
    # The run's temp directories land in the test's own tmp/, which
    # goes with the test.
    export TMPDIR="$T/tmp"
}

mb_profile() { # mb_profile NAME PORT
    mkdir -p "$T/profiles/$1"
    printf 'HTTP_PORT=%s\nMODEL_NAME=%s\n' "$2" "$1" > "$T/profiles/$1/profile.env"
}

mb_creds() { # mb_creds [URL] — $T/state/modelbank-sync.env in mode 600
    local f="$T/state/modelbank-sync.env"
    printf 'MODELBANK_SYNC_USER=deploy\nMODELBANK_SYNC_PASSWORD=%s\n' "$MB_PASSWORD" > "$f"
    if [[ -n "${1:-}" ]]; then
        printf 'MODELBANK_SYNC_URL=%s\n' "$1" >> "$f"
    fi
    chmod 600 "$f"
}

mb_model() { # mb_model NAME TITLE VERSION — a small model text
    printf ";; a model\n'(:name \"%s\"\n  :title \"%s\"\n  :version \"%s\"\n  :types ())\n" "$1" "$2" "$3"
}

mb_blob() { # mb_blob TEXT [PATH] — the deployed code at the spec's sha:path
    local path="${2:-models/todos.lisp}"
    mkdir -p "$T/blobs/$MB_SHA/$(dirname "$path")"
    printf '%s' "$1" > "$T/blobs/$MB_SHA/$path"
}

mb_fields() { # mb_fields STEM NAME TITLE VERSION — the reader's answer for <stem>.lisp
    mkdir -p "$T/fields/$1"
    printf '%s\n' "$2" > "$T/fields/$1/name"
    printf '%s\n' "$3" > "$T/fields/$1/title"
    printf '%s\n' "$4" > "$T/fields/$1/version"
}

mb_row() { # mb_row NAME MODEL [CANONICAL] [UPDATE] — append a models row; prints its index (1-based)
    local idx
    idx=$(jq 'length' "$T/fake/models.json")
    idx=$(( idx + 1 ))
    jq -c --arg name "$1" --arg model "$2" --arg id "row-$idx" \
          --argjson canonical "${3:-true}" --argjson update "${4:-true}" '
        . + [{id:$id, name:$name, user:"donnie", description:"A model",
              "app-url":"https://app.example", model:$model, canonical:$canonical,
              roles:["models-user", "public", "donnie:exclusive"], tags:["demo"],
              update:$update}]' "$T/fake/models.json" > "$T/fake/models.json.tmp"
    mv "$T/fake/models.json.tmp" "$T/fake/models.json"
    echo "$idx"
}

mb_spec() { # mb_spec [LABEL] [PATH] [ORIGIN] [APP-URL] — one spec, six tab-separated fields
    printf '%s\t%s\t%s\t%s\t%s\t%s' \
        "${1:-todos}" "$T/checkout" "$MB_SHA" "${2:-models/todos.lisp}" \
        "${3:-the deployment of todos from public/master @ ${MB_SHA:0:12}}" "${4:-}"
}

mb_calls() { # mb_calls — one line per call the fake saw: method, path without its query, the body's type
    [[ -s "$T/fake/calls.log" ]] || return 0
    jq -r '.m + " " + (.path | split("?")[0]) + " " + (.type // "-")' "$T/fake/calls.log"
}

mb_writes() { # mb_writes — how many inserts and updates the fake saw
    jq -s '[.[] | select(.m == "POST" and (.path == "/api/insert" or .path == "/api/update"))] | length' \
        "$T/fake/calls.log" 2>/dev/null || echo 0
}

mb_bodies() { # mb_bodies PATTERN — the write calls whose path matches PATTERN, one line each: sorted data keys, roles
    jq -r --arg p "$1" 'select(.m == "POST" and .path == $p)
                         | (.keys | sort | join(",")) + " " + (.roles // [] | join(","))' \
        "$T/fake/calls.log" 2>/dev/null || true
}

mb_lines_with_prefix() { # mb_lines_with_prefix FILE PREFIX — how many lines do not start with PREFIX
    awk -v p="$2" 'index($0, p) != 1 { n++ } END { print n + 0 }' "$1"
}

# ---------------------------------------------------------------------------
# The tests
# ---------------------------------------------------------------------------

test_credentials_absent_skips_quietly() {
    # No credentials file: one skipped line, status 0, and nothing
    # else — no login, no list, no SBCL, not even a temp directory.
    mb_mk
    local out st=0
    out=$(modelbank_sync_rows "$(mb_spec)" 2>&1) || st=$?
    assert_eq "$st" 0 "status 0"
    assert_eq "$out" "Model Bank: skipped — no credentials file at $T/state/modelbank-sync.env; rows not updated."
    assert_eq "$(mb_calls)" "" "no call was made"
    [[ ! -e "$T/fake/argv.log" ]] || fail "curl or ros was invoked without credentials"
    assert_eq "$(ls -A "$T/tmp")" "" "no temp directory was made"
}

test_credentials_unusable_warns() {
    # A file that is present but unusable is a WARNING — someone meant
    # to provision it — and it ends the run before any call.
    mb_mk
    mb_blob "code"
    local f="$T/state/modelbank-sync.env" out variant needle
    for variant in missing-key empty-value two-lines mode-644; do
        rm -f "$f"
        needle=""
        case "$variant" in
            missing-key)
                printf 'MODELBANK_SYNC_USER=deploy\n' > "$f"
                needle="lacks MODELBANK_SYNC_USER or MODELBANK_SYNC_PASSWORD" ;;
            empty-value)
                printf 'MODELBANK_SYNC_USER=deploy\nMODELBANK_SYNC_PASSWORD=\n' > "$f"
                needle="or one is empty" ;;
            two-lines)
                printf 'MODELBANK_SYNC_USER=deploy\nMODELBANK_SYNC_PASSWORD=%s\nMODELBANK_SYNC_URL=http://a\nMODELBANK_SYNC_URL=http://b\n' \
                    "$MB_PASSWORD" > "$f"
                needle="assigns MODELBANK_SYNC_URL on 2 lines" ;;
            mode-644)
                mb_creds
                needle="has mode 644" ;;
        esac
        chmod 644 "$f"
        [[ "$variant" != mode-644 ]] && chmod 600 "$f"
        out=$(modelbank_sync_rows "$(mb_spec)" 2>&1)
        assert_contains "$out" "WARNING: Model Bank: " "[$variant] a WARNING"
        assert_contains "$out" "$needle" "[$variant] the reason"
        assert_contains "$out" "; no row was written; the deployment is unaffected." "[$variant] the run's warning"
        assert_not_contains "$out" "Model Bank: skipped" "[$variant] not the quiet skip"
    done
    assert_eq "$(mb_calls)" "" "no call was made"
    [[ ! -e "$T/fake/argv.log" ]] || fail "curl or ros was invoked with unusable credentials"
}

test_base_url_loopback_then_url() {
    # On the staging host the calls go to the modelbank profile's
    # loopback port; off it, with no MODELBANK_SYNC_URL, a WARNING
    # names the key; with the key, on either host, the calls go there.
    mb_mk
    mb_blob "code"
    mb_creds
    local out bases
    modelbank_sync_rows "$(mb_spec)" >/dev/null 2>&1
    bases=$(jq -r '.url' "$T/fake/calls.log" | sed -E 's#^(https?://[^/]*).*#\1#' | sort -u)
    assert_eq "$bases" "http://127.0.0.1:8400" "on the staging host: the profile's loopback port"
    # The staging host without the profile, then without its port.
    mv "$T/profiles/modelbank" "$T/profiles/aside"
    out=$(modelbank_sync_rows "$(mb_spec)" 2>&1)
    assert_contains "$out" "no Model Bank host profile at $T/profiles/modelbank/profile.env"
    assert_contains "$out" "MODELBANK_SYNC_URL is not set"
    mv "$T/profiles/aside" "$T/profiles/modelbank"
    printf 'MODEL_NAME=modelbank\n' > "$T/profiles/modelbank/profile.env"
    out=$(modelbank_sync_rows "$(mb_spec)" 2>&1)
    assert_contains "$out" "the Model Bank profile $T/profiles/modelbank/profile.env has no HTTP_PORT"
    mb_profile modelbank 8400
    # Another host, with no URL.
    echo otherhost > "$T/state/site"
    out=$(modelbank_sync_rows "$(mb_spec)" 2>&1)
    assert_contains "$out" "WARNING: Model Bank: MODELBANK_SYNC_URL is not set, and this host (otherhost) is not evo-x2"
    # With the URL, on either host, and a trailing slash stripped.
    local host
    for host in otherhost evo-x2; do
        echo "$host" > "$T/state/site"
        mb_creds "https://modelbank.example/"
        : > "$T/fake/calls.log"
        modelbank_sync_rows "$(mb_spec)" >/dev/null 2>&1
        bases=$(jq -r '.url' "$T/fake/calls.log" | sed -E 's#^(https?://[^/]*).*#\1#' | sort -u)
        assert_eq "$bases" "https://modelbank.example" "[$host] MODELBANK_SYNC_URL wins"
    done
}

test_row_current_writes_nothing() {
    # The ticked row already holds the deployed code: the line says so,
    # and calls.log holds login, list and item reads only.
    mb_mk
    touch "$T/fake/has-canonical"
    mb_creds
    local code idx out
    code=$(mb_model todos "To Do List" 0.1)
    mb_blob "$code"
    mb_fields new-1 todos "To Do List" 0.1
    idx=$(mb_row "To Do List" "$code" true)
    mb_fields "row-$idx" todos "To Do List" 0.1
    out=$(modelbank_sync_rows "$(mb_spec)" 2>&1)
    assert_eq "$out" 'Model Bank: todos — row "To Do List" already holds the deployed code.'
    assert_eq "$(mb_calls)" 'POST /api/login -
GET /api/list models
GET /api/item models' "login, list and item reads only"
    assert_eq "$(mb_writes)" 0 "nothing was written"
    assert_eq "$(jq length "$T/fake/notes.json")" 0 "no note was filed"
}

test_row_changed_note_then_update() {
    # The heart of the skill's procedure: the call order, the login's
    # header file, absolute paths for the reader, the note as step 1
    # specifies it, and the row with its code replaced and nothing
    # else touched.
    mb_mk
    touch "$T/fake/has-canonical"
    mb_creds
    local old new idx out today
    old=$(mb_model todos "To Do List" 0.1)
    new=$(mb_model todos "To Do List" 0.2)
    mb_blob "$new"
    mb_fields new-1 todos "To Do List" 0.2
    idx=$(mb_row "Data UI Backlog" "$old" true)
    mb_fields "row-$idx" todos "To Do List" 0.1
    jq '.[0] | del(.model)' "$T/fake/models.json" > "$T/row-without-code.json"
    today=$(date -u +%Y-%m-%d)
    out=$(modelbank_sync_rows "$(mb_spec)" 2>&1)
    assert_eq "$out" 'Model Bank: todos — row "Data UI Backlog" updated to the deployed code (v0.1 → v0.2); old-code note "Model code before v0.2: v0.1".'
    assert_eq "$(mb_calls)" 'POST /api/login -
GET /api/list models
GET /api/item models
POST /api/insert notes
GET /api/item notes
POST /api/update models
GET /api/item models' "the call order: login, list, item, note, note read, update, item read"
    assert_eq "$(jq -r 'select(.url | contains("/api/item?type=models")) | .url' "$T/fake/calls.log" | sort -u)" \
        "http://127.0.0.1:8400/api/item?type=models&id=row-$idx" "the row was read by its id, on the loopback base"
    # The login's header file: present, or the fake would have
    # answered curl's exit 26, and Content-Type alone.
    assert_file "$T/fake/login-headers"
    assert_eq "$(cat "$T/fake/login-headers")" "Content-Type: application/json" "the header file at the login"
    # Every line of the paths file is absolute.
    assert_file "$T/fake/paths-seen"
    assert_eq "$(wc -l < "$T/fake/paths-seen")" 2 "the deployed file and the row's code"
    assert_eq "$(mb_lines_with_prefix "$T/fake/paths-seen" "$T/tmp/")" 0 "every path is absolute, under the run's TMPDIR"
    # The note: on the model, by the row's Model Name — never the
    # code's :name — titled and summed up as the step specifies,
    # shared as the row is shared, its body the fence, the old text
    # and the fence.
    assert_eq "$(jq length "$T/fake/notes.json")" 1 "one note"
    assert_eq "$(jq -r '.[0].model' "$T/fake/notes.json")" "Data UI Backlog" "the note's model is the Model Name"
    assert_eq "$(jq -r '.[0].title' "$T/fake/notes.json")" "Model code before v0.2: v0.1" "the note's title"
    assert_eq "$(jq -r '.[0].user' "$T/fake/notes.json")" "deploy" "the account authored it"
    assert_eq "$(jq -c '.[0].roles' "$T/fake/notes.json")" '["models-user","public"]' "the row's roles without the exclusive one"
    assert_eq "$(jq -r '.[0].summary' "$T/fake/notes.json")" \
        "Superseded $today by the deployment of todos from public/master @ ${MB_SHA:0:12}: v0.1 → v0.2. The code below is what the row held before the deployment replaced it." \
        "the note's summary"
    assert_eq "$(jq -j '.[0].body' "$T/fake/notes.json")" "$(printf '```lisp\n%s\n```\n' "$old")" "the note's body"
    assert_eq "$(mb_bodies /api/insert)" "body,model,summary,title models-user,public" "the note insert's keys and roles"
    # The row: the deployed code, byte for byte, and every other key
    # what it was; the update carried model alone and no roles.
    jq -j '.[0].model' "$T/fake/models.json" > "$T/got.lisp"
    printf '%s' "$new" > "$T/want.lisp"
    cmp -s "$T/got.lisp" "$T/want.lisp" || fail "the row's model is not the deployed code byte for byte"
    jq '.[0] | del(.model)' "$T/fake/models.json" > "$T/row-without-code.after.json"
    cmp -s "$T/row-without-code.json" "$T/row-without-code.after.json" \
        || fail "the update changed more than the row's code: $(cat "$T/row-without-code.after.json")"
    assert_eq "$(mb_bodies /api/update)" "model " "the update's data keys, and no roles"
    # A relative TMPDIR cannot make the run's paths relative.
    (
        cd "$T" || exit 1
        : > "$T/fake/paths-seen"
        export TMPDIR=tmp
        modelbank_sync_rows "$(mb_spec)" > "$T/second.out" 2>&1
    )
    assert_contains "$(cat "$T/second.out")" 'already holds the deployed code.' "the second run finds the row current"
    assert_eq "$(mb_lines_with_prefix "$T/fake/paths-seen" "$T/tmp/")" 0 "absolute paths from a relative TMPDIR too"
    assert_eq "$(ls -A "$T/tmp")" "" "the run's temp directory went with it"
}

assert_file() { [[ -f "$1" ]] || fail "missing file: $1${2:+ — $2}"; }

test_fence_one_longer() {
    # The note's fence is one backtick longer than any run of backticks
    # that opens a line of the old code: five over a four-backtick line
    # (after up to three spaces), three when the old code has none.
    mb_mk
    touch "$T/fake/has-canonical"
    mb_creds
    local new plain fenced idx variant old fence fence_str
    new=$(mb_model todos "To Do List" 0.2)
    mb_blob "$new"
    mb_fields new-1 todos "To Do List" 0.2
    plain=$(mb_model todos "To Do List" 0.1)
    # A four-backtick fence line after three spaces, around the old
    # code, closed by three.
    fenced=$(printf '   ````lisp\n%s\n```\n' "$plain")
    for variant in fenced plain; do
        echo '[]' > "$T/fake/notes.json"
        echo '[]' > "$T/fake/models.json"
        old="${!variant}"
        fence=3
        [[ "$variant" == fenced ]] && fence=5
        fence_str=$(printf '%*s' "$fence" '' | tr ' ' '`')
        idx=$(mb_row "To Do List" "$old" true)
        mb_fields "row-$idx" todos "To Do List" 0.1
        modelbank_sync_rows "$(mb_spec)" >/dev/null 2>&1
        assert_eq "$(jq -j '.[0].body' "$T/fake/notes.json")" \
            "$(printf '%s' "${fence_str}lisp
${old}
${fence_str}
")" "[$variant] the body is the fence, the old text and the fence"
    done
}

test_note_readback_mismatch_leaves_row() {
    # Under garble-note-readback the note comes back changed: a
    # WARNING, no update, and the row still what it was. The note
    # stands, as it does for an agent: still true to its title.
    mb_mk
    touch "$T/fake/has-canonical" "$T/fake/garble-note-readback"
    mb_creds
    local old new idx out
    old=$(mb_model todos "To Do List" 0.1)
    new=$(mb_model todos "To Do List" 0.2)
    mb_blob "$new"
    mb_fields new-1 todos "To Do List" 0.2
    idx=$(mb_row "Data UI Backlog" "$old" true)
    mb_fields "row-$idx" todos "To Do List" 0.1
    out=$(modelbank_sync_rows "$(mb_spec)" 2>&1)
    assert_contains "$out" 'WARNING: Model Bank: todos — the old-code note could not be filed and verified (the old-code note read back different from the one filed'
    assert_not_contains "$(mb_calls)" "/api/update" "no update"
    assert_eq "$(jq -j '.[0].model' "$T/fake/models.json")" "$old" "the row is unchanged"
    assert_eq "$(jq length "$T/fake/notes.json")" 1 "the note was filed, and not verified"
}

test_unticked_rows_are_left_alone() {
    # With the field live and the one candidate unticked: a WARNING
    # naming its Model Name, and no write.
    mb_mk
    touch "$T/fake/has-canonical"
    mb_creds
    local old new idx out
    old=$(mb_model todos "To Do List" 0.1)
    new=$(mb_model todos "To Do List" 0.2)
    mb_blob "$new"
    mb_fields new-1 todos "To Do List" 0.2
    idx=$(mb_row "The Mirror" "$old" false)
    mb_fields "row-$idx" todos "To Do List" 0.1
    out=$(modelbank_sync_rows "$(mb_spec)" 2>&1)
    assert_eq "$out" 'WARNING: Model Bank: todos — no row declaring "todos" is ticked Canonical (the candidates: "The Mirror"); nothing was written; the deployment is unaffected. Tick the Canonical checkbox on the mirror'"'"'s row.'
    assert_eq "$(mb_writes)" 0 "no write"
    assert_eq "$(jq -j '.[0].model' "$T/fake/models.json")" "$old" "the row is unchanged"
    assert_eq "$(jq length "$T/fake/notes.json")" 0 "no note"
}

test_ticked_row_wins_over_a_same_name_row() {
    # Two rows declare the :name and one is ticked: the ticked one is
    # written and the other is byte-for-byte what it was. With both
    # ticked, a WARNING names them and nothing is written.
    mb_mk
    touch "$T/fake/has-canonical"
    mb_creds
    local old new variant idx out
    old=$(mb_model todos "To Do List" 0.1)
    new=$(mb_model todos "To Do List" 0.2)
    variant=$(mb_model todos "My Own To Do List" 3.0)
    mb_blob "$new"
    mb_fields new-1 todos "To Do List" 0.2
    idx=$(mb_row "A Saved Variant" "$variant" false)
    mb_fields "row-$idx" todos "My Own To Do List" 3.0
    idx=$(mb_row "The Mirror" "$old" true)
    mb_fields "row-$idx" todos "To Do List" 0.1
    jq -c '.[0]' "$T/fake/models.json" > "$T/variant.before.json"
    out=$(modelbank_sync_rows "$(mb_spec)" 2>&1)
    assert_eq "$out" 'Model Bank: todos — row "The Mirror" updated to the deployed code (v0.1 → v0.2); old-code note "Model code before v0.2: v0.1".'
    jq -c '.[0]' "$T/fake/models.json" > "$T/variant.after.json"
    cmp -s "$T/variant.before.json" "$T/variant.after.json" \
        || fail "the unticked row was touched: $(cat "$T/variant.after.json")"
    # Both ticked.
    jq -c '.[0].canonical = true | .[1].model = $old' --arg old "$old" "$T/fake/models.json" > "$T/fake/models.json.tmp"
    mv "$T/fake/models.json.tmp" "$T/fake/models.json"
    jq -c '.' "$T/fake/models.json" > "$T/both.before.json"
    out=$(modelbank_sync_rows "$(mb_spec)" 2>&1)
    assert_eq "$out" 'WARNING: Model Bank: todos — 2 rows declaring "todos" are ticked Canonical ("A Saved Variant", "The Mirror"); nothing was written; the deployment is unaffected. Untick all but the mirror.'
    jq -c '.' "$T/fake/models.json" > "$T/both.after.json"
    cmp -s "$T/both.before.json" "$T/both.after.json" || fail "a write happened with two rows ticked"
}

test_missing_row_created_private() {
    # No row declares the :name: one insert, roles ["models-user"],
    # name the deployed :title, the spec's app-url, canonical true.
    # Without the create permission: a WARNING naming it.
    mb_mk
    touch "$T/fake/has-canonical"
    mb_creds
    local code out
    code=$(mb_model todos "To Do List" 0.1)
    mb_blob "$code"
    mb_fields new-1 todos "To Do List" 0.1
    out=$(modelbank_sync_rows "$(mb_spec todos models/todos.lisp 'the deployment of todos' https://todo.demo.data-ui.com)" 2>&1)
    assert_eq "$out" 'Model Bank: todos — row "To Do List" created (v0.1), private: shared with models-user, no public role; Canonical ticked.'
    assert_eq "$(mb_calls)" 'POST /api/login -
GET /api/list models
POST /api/insert models
GET /api/item models' "login, list, the insert, the read-back"
    assert_eq "$(mb_bodies /api/insert)" "app-url,canonical,model,name models-user" "the insert's keys and roles"
    assert_eq "$(jq -c '.[0] | {name, user, "app-url": .["app-url"], canonical, roles}' "$T/fake/models.json")" \
        '{"name":"To Do List","user":"deploy","app-url":"https://todo.demo.data-ui.com","canonical":true,"roles":["models-user"]}' "the created row"
    assert_eq "$(jq -j '.[0].model' "$T/fake/models.json")" "$code" "the deployed code"
    # The account cannot create.
    echo '[]' > "$T/fake/models.json"
    touch "$T/fake/no-create"
    out=$(modelbank_sync_rows "$(mb_spec)" 2>&1)
    assert_contains "$out" 'WARNING: Model Bank: todos — no row declares "todos" and the account deploy cannot create a models row (create false); no row was created; the deployment is unaffected. Bring the row to the deployed code by hand.'
    assert_eq "$(jq length "$T/fake/models.json")" 0 "no row was made"
    assert_eq "$(jq -s '[.[] | select(.path == "/api/insert")] | length' "$T/fake/calls.log")" 1 "only the first run's insert reached the fake"
}

test_standing_model_name_is_not_created() {
    # A row already holds the Model Name the new row would take and
    # declares another :name: inserted:false, a WARNING naming the
    # standing id, and no update.
    mb_mk
    touch "$T/fake/has-canonical"
    mb_creds
    local code other out
    code=$(mb_model scenebook "SceneBook" 0.6)
    other=$(mb_model mel "SceneBook" 0.1)
    mb_blob "$code" models/scenebook.lisp
    mb_fields new-1 scenebook "SceneBook" 0.6
    idx=$(mb_row "SceneBook" "$other" true)
    mb_fields "row-$idx" mel "SceneBook" 0.1
    jq -c '.' "$T/fake/models.json" > "$T/before.json"
    out=$(modelbank_sync_rows "$(mb_spec scenebook models/scenebook.lisp)" 2>&1)
    assert_eq "$out" 'WARNING: Model Bank: scenebook — a row named "SceneBook" already stands (id row-1) and declares another :name; no row was created; the deployment is unaffected. Bring the row to the deployed code by hand.'
    assert_eq "$(mb_writes)" 1 "the insert that answered inserted:false, and no update"
    jq -c '.' "$T/fake/models.json" > "$T/after.json"
    cmp -s "$T/before.json" "$T/after.json" || fail "the standing row was changed"
}

test_no_update_permission_warns() {
    # The target's update flag is false: a WARNING, and no note and no
    # write.
    mb_mk
    touch "$T/fake/has-canonical"
    mb_creds
    local old new idx out
    old=$(mb_model todos "To Do List" 0.1)
    new=$(mb_model todos "To Do List" 0.2)
    mb_blob "$new"
    mb_fields new-1 todos "To Do List" 0.2
    idx=$(mb_row "Data UI Backlog" "$old" true false)
    mb_fields "row-$idx" todos "To Do List" 0.1
    out=$(modelbank_sync_rows "$(mb_spec)" 2>&1)
    assert_eq "$out" 'WARNING: Model Bank: todos — row "Data UI Backlog" cannot be updated by this account (the row is not shared with it, or it did not read back); nothing was written; the deployment is unaffected. Bring the row to the deployed code by hand.'
    assert_eq "$(mb_writes)" 0 "no write"
    assert_eq "$(jq length "$T/fake/notes.json")" 0 "no note"
    assert_eq "$(jq -j '.[0].model' "$T/fake/models.json")" "$old" "the row is unchanged"
}

test_without_the_field_no_tick_no_create() {
    # Model Bank 0.8: an update carries model alone and its line says
    # the tick was not set; a missing row is not created, and the
    # decision-3 line is exactly the agreed one.
    mb_mk
    mb_creds
    local old new idx out
    old=$(mb_model todos "To Do List" 0.1)
    new=$(mb_model todos "To Do List" 0.2)
    mb_blob "$new"
    mb_fields new-1 todos "To Do List" 0.2
    idx=$(mb_row "Data UI Backlog" "$old" true)
    mb_fields "row-$idx" todos "To Do List" 0.1
    out=$(modelbank_sync_rows "$(mb_spec)" 2>&1)
    assert_eq "$out" 'Model Bank: todos — row "Data UI Backlog" updated to the deployed code (v0.1 → v0.2); old-code note "Model code before v0.2: v0.1"; Canonical not set — this Model Bank does not carry the field yet.'
    assert_eq "$(mb_bodies /api/update)" "model " "the update's data holds model alone"
    assert_eq "$(jq -c '.[0].canonical' "$T/fake/models.json")" true "the tick it already had is untouched"
    # No row, and no field: nothing is created.
    echo '[]' > "$T/fake/models.json"
    : > "$T/fake/calls.log"
    out=$(modelbank_sync_rows "$(mb_spec)" 2>&1)
    assert_eq "$out" 'WARNING: Model Bank: todos — no row declares "todos" and this Model Bank does not carry the Canonical field yet, so no row was created; the next deployment after the field is live creates it. The deployment is unaffected.'
    assert_eq "$(mb_writes)" 0 "no insert"
    assert_not_contains "$(mb_calls)" "/api/insert" "no insert reached the fake"
    assert_eq "$(jq length "$T/fake/models.json")" 0 "no row was made"
}

test_api_down_warns_and_returns_zero() {
    # Under down and under reject-login: a WARNING carrying the status
    # — curl's own exit, or the HTTP status and never the reply body —
    # and status 0 from the entry point.
    mb_mk
    mb_blob "code"
    mb_creds
    local out st=0
    touch "$T/fake/down"
    # curl's own message goes to stderr, as the real one's does; the
    # step's line is on stdout.
    out=$(modelbank_sync_rows "$(mb_spec)" 2>/dev/null) || st=$?
    assert_eq "$out" 'WARNING: Model Bank: Model Bank at http://127.0.0.1:8400 cannot be reached (curl exit 52); no row was written; the deployment is unaffected.'
    assert_eq "$st" 0 "status 0 with Model Bank down"
    rm "$T/fake/down"
    touch "$T/fake/reject-login"
    out=$(modelbank_sync_rows "$(mb_spec)" 2>&1) || st=$?
    assert_eq "$out" 'WARNING: Model Bank: login to Model Bank as deploy failed (HTTP 401); no row was written; the deployment is unaffected.'
    assert_not_contains "$out" "Invalid username or password" "the login's reply body is not shown"
    assert_eq "$st" 0 "status 0 with the login refused"
}

test_secrets_off_command_lines_and_left_behind() {
    # Both stubs write their raw arguments to argv.log: the password
    # and the token are in none of those lines, in no call the fake
    # logged, and in no file left under $TMPDIR once the call returns,
    # outside the fake's own directory.
    mb_mk
    touch "$T/fake/has-canonical"
    mb_creds
    local old new idx token
    old=$(mb_model todos "To Do List" 0.1)
    new=$(mb_model todos "To Do List" 0.2)
    mb_blob "$new"
    mb_fields new-1 todos "To Do List" 0.2
    idx=$(mb_row "Data UI Backlog" "$old" true)
    mb_fields "row-$idx" todos "To Do List" 0.1
    modelbank_sync_rows "$(mb_spec)" >/dev/null 2>&1
    token=$(cat "$T/fake/token" 2>/dev/null)
    [[ -n "$token" && -f "$T/fake/argv.log" ]] || fail "the run never logged in"
    assert_eq "$(wc -l < "$T/fake/argv.log")" 8 "seven curl calls and one ros call"
    assert_eq "$(grep -cF -e "$MB_PASSWORD" -e "$token" "$T/fake/argv.log")" 0 "neither secret on a command line"
    assert_eq "$(grep -cF -e "$MB_PASSWORD" -e "$token" "$T/fake/calls.log")" 0 "neither secret in the calls the fake logged"
    assert_eq "$(ls -A "$T/tmp")" "" "nothing left under TMPDIR"
    assert_eq "$(grep -rlF -e "$MB_PASSWORD" -e "$token" "$T" --exclude-dir=fake --exclude-dir=state 2>/dev/null)" "" \
        "no file outside the fake's directory holds either"
    # The control: the scan does find the credentials file.
    assert_eq "$(grep -rlF "$MB_PASSWORD" "$T" --exclude-dir=fake 2>/dev/null)" "$T/state/modelbank-sync.env" "the scan works"
}

test_staging_profiles_build_specs() {
    # Through modelbank_sync_staging_profiles: a committed profile
    # becomes one spec and is synced; a models/local/ profile prints
    # the exempt line and makes no call of its own; a profile whose
    # model file is missing prints a WARNING; no profiles, no line.
    mb_mk
    touch "$T/fake/has-canonical"
    mb_creds
    local new old idx out
    mkdir -p "$T/tree/models/local"
    printf 'x\n' > "$T/tree/models/books.lisp"
    printf 'x\n' > "$T/tree/models/local/quotes.lisp"
    mb_profile books 8500
    mb_profile quotes 8501
    mb_profile ghost 8502
    new=$(mb_model books "Books & Authors" 0.2)
    old=$(mb_model books "Books & Authors" 0.1)
    mb_blob "$new" models/books.lisp
    mb_fields new-1 books "Books & Authors" 0.2
    idx=$(mb_row "Books" "$old" true)
    mb_fields "row-$idx" books "Books & Authors" 0.1
    out=$(modelbank_sync_staging_profiles private/master "$MB_SHA" books quotes ghost 2>&1)
    assert_eq "$(wc -l <<< "$out")" 3 "three lines: the exempt profile, the missing file, the row"
    assert_eq "$(sed -n 1p <<< "$out")" 'Model Bank: dataui@quotes — a local model (models/local/quotes.lisp); regular rows are exempt.'
    assert_eq "$(sed -n 2p <<< "$out")" "WARNING: Model Bank: dataui@ghost — no file models/ghost.lisp or models/local/ghost.lisp in $T/tree; the deployment is unaffected."
    assert_eq "$(sed -n 3p <<< "$out")" 'Model Bank: dataui@books — row "Books" updated to the deployed code (v0.1 → v0.2); old-code note "Model code before v0.2: v0.1".'
    assert_eq "$(jq -r '.[0].summary' "$T/fake/notes.json")" \
        "Superseded $(date -u +%Y-%m-%d) by staging update private/master @ ${MB_SHA:0:12}: v0.1 → v0.2. The code below is what the row held before the deployment replaced it." \
        "the origin of a staging update"
    assert_eq "$(jq -j '.[0].model' "$T/fake/models.json")" "$new" "the blob came from the spec's checkout and sha"
    assert_eq "$(jq -s '[.[] | select(.path == "/api/login")] | length' "$T/fake/calls.log")" 1 "one run for every profile"
    # No profiles: nothing printed, nothing called.
    : > "$T/fake/calls.log"
    out=$(modelbank_sync_staging_profiles private/master "$MB_SHA" 2>&1)
    assert_eq "$out" "" "no profile, no line"
    assert_eq "$(mb_calls)" "" "no call"
    # A profile whose env carries no MODEL_NAME.
    printf 'HTTP_PORT=8502\n' > "$T/profiles/ghost/profile.env"
    out=$(modelbank_sync_staging_profiles private/master "$MB_SHA" ghost 2>&1)
    assert_eq "$out" "WARNING: Model Bank: dataui@ghost — the profile's env declares no MODEL_NAME, so its model's row cannot be found; the deployment is unaffected."
}

test_reader_groups_three_lines_and_marks_unreadable() {
    # modelbank_sync_read_model_fields alone: one ros call for any
    # number of paths, one line per path, UNREADABLE on all three
    # fields when the reader says so or the path is relative, and
    # status 1 when the reader answers the wrong number of lines.
    mb_mk
    local out st=0 args
    printf '%s\n' "$T/a.lisp" "$T/b.lisp" > "$T/paths"
    mb_fields a alpha "Alpha" 1.0
    mb_fields b beta "Beta" 0.9
    out=$(modelbank_sync_read_model_fields "$T/paths") || st=$?
    assert_eq "$st" 0
    assert_eq "$out" "$T/a.lisp$(printf '\talpha\tAlpha\t1.0')
$T/b.lisp$(printf '\tbeta\tBeta\t0.9')" "one line per path, tab-separated"
    assert_eq "$(wc -l < "$T/fake/argv.log")" 1 "one ros call for two paths"
    args=$(head -n1 "$T/fake/argv.log")
    assert_contains "$args" "lisp/deployment.lisp" "the reader the script has always called"
    assert_contains "$args" "--disable-debugger" "the debugger is off"
    assert_contains "$args" "--eval" "constant eval text"
    # One field unreadable: all three are.
    printf 'UNREADABLE\n' > "$T/fields/b/title"
    out=$(modelbank_sync_read_model_fields "$T/paths") || st=$?
    assert_eq "$out" "$T/a.lisp$(printf '\talpha\tAlpha\t1.0')
$T/b.lisp$(printf '\tUNREADABLE\tUNREADABLE\tUNREADABLE')" "any one UNREADABLE marks all three"
    # A relative path.
    printf '%s\n' "$T/a.lisp" "new-1.lisp" > "$T/paths"
    out=$(modelbank_sync_read_model_fields "$T/paths") || st=$?
    assert_eq "$out" "$T/a.lisp$(printf '\talpha\tAlpha\t1.0')
new-1.lisp$(printf '\tUNREADABLE\tUNREADABLE\tUNREADABLE')" "a relative path reads UNREADABLE"
    # The wrong number of lines, and a non-zero exit.
    printf '%s\n' "$T/a.lisp" "$T/b.lisp" > "$T/paths"
    touch "$T/fields/short-reply"
    out=$(modelbank_sync_read_model_fields "$T/paths") || st=$?
    assert_eq "$st" 1 "a line count that is not three per path"
    assert_eq "$out" "" "and nothing printed"
    rm "$T/fields/short-reply"
    touch "$T/fields/ros-fails"
    out=$(modelbank_sync_read_model_fields "$T/paths") || st=$?
    assert_eq "$st" 1 "a non-zero exit from ros"
    # The rule test_datachannel_no_interpolated_evals holds for this
    # file too: nothing is spliced into the eval text.
    assert_not_contains "$(grep -n 'top-level-model-field' "$LIB")" '"${' "no spliced field name"
}

# ---------------------------------------------------------------------------
# Main
# ---------------------------------------------------------------------------

main() {
    TEST_FILTERS=()
    if (( $# > 0 )); then
        read -ra TEST_FILTERS <<< "$*"
    fi
    FAILS_FILE=$(mktemp "${TMPDIR:-/tmp}/data-ui-modelbank-fails.XXXXXX")
    echo "modelbank-tests.sh — $(date -u +%FT%TZ)"
    echo "library under test: $LIB"

    t credentials_absent_skips_quietly
    t credentials_unusable_warns
    t base_url_loopback_then_url
    t row_current_writes_nothing
    t row_changed_note_then_update
    t fence_one_longer
    t note_readback_mismatch_leaves_row
    t unticked_rows_are_left_alone
    t ticked_row_wins_over_a_same_name_row
    t missing_row_created_private
    t standing_model_name_is_not_created
    t no_update_permission_warns
    t without_the_field_no_tick_no_create
    t api_down_warns_and_returns_zero
    t secrets_off_command_lines_and_left_behind
    t staging_profiles_build_specs
    t reader_groups_three_lines_and_marks_unreadable

    echo
    echo "=========================================="
    echo "modelbank-tests: ${PASSED} passed, ${FAILED} failed (of ${TOTAL})"
    echo "=========================================="
    rm -f "$FAILS_FILE"
    rm -rf "${TMPDIR:-/tmp}"/data-ui-modelbank-tests.* 2>/dev/null || true
    (( FAILED == 0 ))
}

main "$@"
