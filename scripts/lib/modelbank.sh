# modelbank.sh — the deployment's Model Bank client and row sync.
#
# Sourced (never executed) by scripts/data-ui, right after
# scripts/lib/checkout.sh and through the invoking script's canonical
# root, so every clone runs its own copy. This file owns one rule,
# Donnie's of 2026-12-27: after any deployment of a canonical model —
# one committed in the repository as models/<name>.lisp — the model's
# row in Model Bank holds the code that deployment used, unless it
# already did. When nothing changes, nothing is written and no note is
# filed.
#
# It provides: the credentials file reader, a small REST client, the
# batch reader of a model file's top-level fields, the old-code note,
# the row update and the row create, the entry point every call site
# uses (modelbank_sync_rows), and the spec builder of a staging update.
# Three call sites in scripts/data-ui, each after its health gates:
# deploy_selected, staging_update_child (the restarted profiles) and
# staging_activate_modelbank (Model Bank's own row).
#
# How it writes (the item's decisions):
#
#   - Over Model Bank's REST API, never SQL. An API write is be-insert
#     or be-update — permissions, validation, the row's RBAC resource
#     and its role links, write-through and hooks — and its read-back
#     is the old-code rule's verification. modelbank_fetch_row_model,
#     deploy-from-modelbank's SELECT, stays the only other touch on a
#     row's text, and it reads.
#
#   - As the service account named in ${DATA_UI_STATE}/modelbank-sync
#     .env: mode 600, three keys, parsed with grep and never sourced,
#     because it holds a password. Without the file the step is one
#     skipped line.
#
#   - The old-code note first, exactly as the modelbank-api skill does
#     it by hand: filed, read back and compared by SHA-256, and only
#     then the row. No transactions: a failure between the two leaves a
#     note that is still true to its title.
#
#   - The row found by the code's declared :name — read by the Lisp
#     reader the script already calls, never a regex over Lisp, and
#     never by Model Name, which is free text — and, where Model Bank
#     carries the Canonical checkbox, by its tick. A regular row that
#     happens to declare the same :name is never touched.
#
#   - On the staging host at Model Bank's loopback port (it is
#     unexposed while a staging update runs); anywhere else at the
#     public HTTPS address in MODELBANK_SYNC_URL.
#
#   - A created row private to models-user: the deployment never
#     publishes, and creates no row until Model Bank can take the tick.
#
# Nothing here can fail a deployment. Every failure prints a line
# beginning "WARNING: Model Bank:" and returns; the entry point returns
# 0 always. No password, token or login body is ever an argument or an
# output: they live in files of a mode-700 temp directory that the run
# removes on every exit.

# die is defined by scripts/data-ui further down its own file; until
# then checkout.sh's fallback stands. The same fallback keeps this
# library usable standalone (the unit suite). Nothing here calls it:
# every failure prints a line and returns.
if ! declare -F die >/dev/null 2>&1; then
    die() { echo "ERROR: $*" >&2; exit 1; }
fi

# The remedy a per-model WARNING names when the step stopped short:
# the modelbank-api skill's hand procedure finishes what it could not.
MB_SYNC_BY_HAND="Bring the row to the deployed code by hand."

#
# The outcome lines. One per model, printed by the step and read in the
# deployment's closing summary; the tests assert these spellings.
#

modelbank_sync_warn() {
    # modelbank_sync_warn REASON — what ends the whole run before any
    # model is decided: an unusable credentials file, no base URL, a
    # failed login, a failed list, a failed reader.
    printf 'WARNING: Model Bank: %s; no row was written; the deployment is unaffected.\n' "$1"
}

modelbank_sync_warn_spec() {
    # modelbank_sync_warn_spec LABEL REASON [REMEDY] — one model
    # failed; the others are still attempted. A reason names what the
    # step saw — the HTTP status, the Model Names that share a :name,
    # the row it had no permission to update — never a password, a
    # token or a login body.
    printf 'WARNING: Model Bank: %s — %s; the deployment is unaffected.%s\n' \
        "$1" "$2" "${3:+ $3}"
}

#
# The credentials file: ${DATA_UI_STATE}/modelbank-sync.env, mode 600,
# three keys, parsed and never sourced
#

modelbank_sync_env_path() {
    echo "${DATA_UI_STATE:-/data/data-ui}/modelbank-sync.env"
}

modelbank_sync_env_value() {
    # modelbank_sync_env_value FILE KEY — every line that assigns KEY
    # in FILE, the value alone. The one-line grep profile_domain reads
    # MODEL_NAME with: a file that holds a password is parsed, never
    # sourced.
    grep -oP "^$2=\K.*" "$1" 2>/dev/null
}

modelbank_sync_load_credentials() {
    # → MB_SYNC_USER, MB_SYNC_PASSWORD and MB_SYNC_URL (empty when the
    # key is absent). A missing file sets MB_SYNC_ABSENT=1 and returns
    # 1 — the quiet skip. A file that is present but unusable sets
    # MB_SYNC_REASON and returns 1 — a WARNING, because someone meant
    # to provision it: a required key absent or empty, a key on two
    # lines, or any group or other bit on the file (600 and 400 pass).
    local path mode key n value
    path=$(modelbank_sync_env_path)
    MB_SYNC_ABSENT=0
    MB_SYNC_USER=""
    MB_SYNC_PASSWORD=""
    MB_SYNC_URL=""
    MB_SYNC_REASON=""
    if [[ ! -e "$path" ]]; then
        MB_SYNC_ABSENT=1
        return 1
    fi
    if [[ ! -f "$path" ]]; then
        MB_SYNC_REASON="the credentials file ${path} is not a regular file"
        return 1
    fi
    if [[ ! -r "$path" ]]; then
        MB_SYNC_REASON="the credentials file ${path} cannot be read by $(id -un)"
        return 1
    fi
    mode=$(stat -c %a "$path" 2>/dev/null) \
        || { MB_SYNC_REASON="cannot read the mode of the credentials file ${path}"; return 1; }
    if (( 8#$mode & 63 )); then
        MB_SYNC_REASON="the credentials file ${path} has mode ${mode}: no group or other bit may be set (600)"
        return 1
    fi
    for key in MODELBANK_SYNC_USER MODELBANK_SYNC_PASSWORD MODELBANK_SYNC_URL; do
        n=$(grep -c "^${key}=" "$path" 2>/dev/null)
        [[ "$n" =~ ^[0-9]+$ ]] || n=0
        if (( n > 1 )); then
            MB_SYNC_REASON="the credentials file ${path} assigns ${key} on ${n} lines"
            return 1
        fi
        value=""
        if (( n == 1 )); then
            value=$(modelbank_sync_env_value "$path" "$key")
        fi
        case "$key" in
            MODELBANK_SYNC_USER) MB_SYNC_USER="$value" ;;
            MODELBANK_SYNC_PASSWORD) MB_SYNC_PASSWORD="$value" ;;
            MODELBANK_SYNC_URL) MB_SYNC_URL="$value" ;;
        esac
    done
    if [[ -z "$MB_SYNC_USER" || -z "$MB_SYNC_PASSWORD" ]]; then
        MB_SYNC_REASON="the credentials file ${path} lacks MODELBANK_SYNC_USER or MODELBANK_SYNC_PASSWORD, or one is empty"
        return 1
    fi
    return 0
}

#
# Where Model Bank is: the loopback port of its host profile on the
# staging host, the public HTTPS address anywhere else
#

modelbank_sync_base_url() {
    # → MB_SYNC_BASE. MODELBANK_SYNC_URL wins on any host when set (a
    # trailing slash stripped). Else, when this is STAGING_HOST, the
    # loopback HTTP_PORT of the modelbank profile — Model Bank is
    # unexposed from HAProxy while a staging update runs, the same
    # read verify_modelbank_identity makes. Anywhere else there is no
    # way to reach it: MB_SYNC_REASON says so, and nothing is written.
    local port env_path
    MB_SYNC_BASE=""
    MB_SYNC_REASON=""
    if [[ -n "$MB_SYNC_URL" ]]; then
        MB_SYNC_BASE="${MB_SYNC_URL%/}"
        return 0
    fi
    if [[ "$(local_site)" == "$STAGING_HOST" ]]; then
        env_path=$(profile_env_path modelbank)
        if [[ ! -f "$env_path" ]]; then
            MB_SYNC_REASON="no Model Bank host profile at ${env_path} for its loopback port, and MODELBANK_SYNC_URL is not set"
            return 1
        fi
        port=$(grep -oP '^HTTP_PORT=\K\d+' "$env_path" 2>/dev/null | tail -1)
        if [[ -z "$port" ]]; then
            MB_SYNC_REASON="the Model Bank profile ${env_path} has no HTTP_PORT, and MODELBANK_SYNC_URL is not set"
            return 1
        fi
        MB_SYNC_BASE="http://127.0.0.1:${port}"
        return 0
    fi
    MB_SYNC_REASON="MODELBANK_SYNC_URL is not set, and this host ($(local_site)) is not ${STAGING_HOST}, where Model Bank lives"
    return 1
}

modelbank_sync_base_display() {
    # MB_SYNC_BASE without any userinfo, for a reason line.
    sed -E 's#^(https?://)[^/@]*@#\1#' <<< "$MB_SYNC_BASE"
}

#
# The client
#

modelbank_sync_call() {
    # modelbank_sync_call METHOD PATH [BODY-FILE] — one request. Sets
    # MB_SYNC_HTTP (the status), MB_SYNC_BODY (the reply above its
    # status line) and MB_SYNC_REPLY (the same text as a file, for jq).
    # Returns 1 only when curl itself fails — refused, timed out, TLS,
    # a missing header file — and MB_SYNC_CURL_EXIT then names it. An
    # HTTP error status is a body to be read. The shape is fixed: the
    # harness's curl stub takes the URL as its last argument and prints
    # the code as its last line, and -H @file (curl 7.55+) is why the
    # header file stands before the first request, the login.
    local method="$1" path="$2" body="${3:-}" out
    local -a data=()
    [[ -n "$body" ]] && data=(--data-binary "@${body}")
    MB_SYNC_CURL_EXIT=""
    out=$(curl -sS --connect-timeout 10 --max-time "${MODELBANK_SYNC_TIMEOUT:-30}" \
              -X "$method" -H @"$MB_SYNC_HDR" ${data[@]+"${data[@]}"} \
              -w '\n%{http_code}' "${MB_SYNC_BASE}${path}") || {
        MB_SYNC_CURL_EXIT=$?
        return 1
    }
    MB_SYNC_HTTP="${out##*$'\n'}"
    MB_SYNC_BODY="${out%$'\n'*}"
    if [[ ! "$MB_SYNC_HTTP" =~ ^[0-9]{3}$ ]]; then
        MB_SYNC_CURL_EXIT="reply without a status line"
        return 1
    fi
    printf '%s\n' "$MB_SYNC_BODY" > "$MB_SYNC_REPLY"
    return 0
}

modelbank_sync_curl_reason() {
    # What a failed curl call is called in a reason line.
    if [[ "$MB_SYNC_CURL_EXIT" =~ ^[0-9]+$ ]]; then
        echo "curl exit ${MB_SYNC_CURL_EXIT}"
    else
        echo "${MB_SYNC_CURL_EXIT:-curl failed}"
    fi
}

modelbank_sync_reply_ok() {
    # modelbank_sync_reply_ok [WANTED-HTTP] — the last reply is a
    # success envelope under the wanted status (200 unless said).
    local want="${1:-200}"
    [[ "$MB_SYNC_HTTP" == "$want" ]] || return 1
    [[ "$(jq -r '.status // ""' "$MB_SYNC_REPLY" 2>/dev/null)" == "success" ]]
}

modelbank_sync_api_error() {
    # The last reply's own error text, cut to a line's worth. Only the
    # top-level error: a fail envelope's details echo the request's
    # data, and for the login that is the password.
    jq -r '(.error // "no error text") | tostring | .[0:200]' "$MB_SYNC_REPLY" 2>/dev/null
}

modelbank_sync_login() {
    # POST /api/login as the credentials file's account. The user and
    # the password go into files of the run's directory with printf,
    # the body is built from them with jq, and curl reads it as
    # --data-binary @file: neither is ever an argument. The header file
    # stands already, Content-Type alone — modelbank_sync_call passes
    # -H @file on every request, and curl exits 26 without a request
    # when that file is missing, and the login is the first request.
    # A success rewrites the header file with the Bearer token, read
    # from the reply by jq and written straight to the file. Requires
    # HTTP 200, status success and a token; a failure is reported with
    # its status alone, never with the reply body.
    local f_user="$MB_SYNC_DIR/login-user" f_pass="$MB_SYNC_DIR/login-pass"
    local f_body="$MB_SYNC_DIR/login-body.json"
    printf '%s' "$MB_SYNC_USER" > "$f_user"
    printf '%s' "$MB_SYNC_PASSWORD" > "$f_pass"
    if ! jq -n --rawfile u "$f_user" --rawfile p "$f_pass" \
              '{username:$u, password:$p}' > "$f_body" 2>/dev/null; then
        rm -f "$f_user" "$f_pass" "$f_body"
        MB_SYNC_REASON="cannot build the login body"
        return 1
    fi
    if ! modelbank_sync_call POST /api/login "$f_body"; then
        rm -f "$f_user" "$f_pass" "$f_body"
        MB_SYNC_REASON="Model Bank at $(modelbank_sync_base_display) cannot be reached ($(modelbank_sync_curl_reason))"
        return 1
    fi
    rm -f "$f_user" "$f_pass" "$f_body"
    if ! modelbank_sync_reply_ok; then
        MB_SYNC_REASON="login to Model Bank as ${MB_SYNC_USER} failed (HTTP ${MB_SYNC_HTTP})"
        return 1
    fi
    if ! jq -e '.result["access-token"] | type == "string" and test("^[A-Za-z0-9._~+/=-]+$")' \
              "$MB_SYNC_REPLY" >/dev/null 2>&1; then
        MB_SYNC_REASON="Model Bank's login reply carried no access token"
        return 1
    fi
    jq -rj '"Content-Type: application/json\nAuthorization: Bearer " + .result["access-token"] + "\n"' \
        "$MB_SYNC_REPLY" > "$MB_SYNC_HDR.next" 2>/dev/null \
        || { rm -f "$MB_SYNC_HDR.next"
             MB_SYNC_REASON="cannot write the Authorization header file"
             return 1; }
    mv "$MB_SYNC_HDR.next" "$MB_SYNC_HDR"
    return 0
}

modelbank_sync_list_rows() {
    # GET /api/list?type=models, paged by 200 until a short page: the
    # cap is 200 and truncation is silent, and a mirror row past the
    # cap would read as a missing row and be created twice. →
    # MB_SYNC_ROWS, one JSON array of every models row this account can
    # read, code included (the list form carries :model); and what the
    # live forms say — MB_SYNC_UPDATE_HAS_CANONICAL and
    # MB_SYNC_ADD_HAS_CANONICAL from the two form objects, and the
    # type-level create flag in MB_SYNC_CREATE — each 1 or 0.
    local offset=0 n pages=0
    local page="$MB_SYNC_DIR/list-page.json"
    echo "[]" > "$MB_SYNC_ROWS"
    while :; do
        if ! modelbank_sync_call GET "/api/list?type=models&limit=200&offset=${offset}"; then
            MB_SYNC_REASON="listing Model Bank's models failed ($(modelbank_sync_curl_reason))"
            return 1
        fi
        if ! modelbank_sync_reply_ok; then
            MB_SYNC_REASON="listing Model Bank's models failed (HTTP ${MB_SYNC_HTTP}: $(modelbank_sync_api_error))"
            return 1
        fi
        if ! jq -e '(.result.records | type) == "array"' "$MB_SYNC_REPLY" >/dev/null 2>&1; then
            MB_SYNC_REASON="Model Bank's model list did not answer an array of records"
            return 1
        fi
        n=$(jq '.result.records | length' "$MB_SYNC_REPLY" 2>/dev/null)
        [[ "$n" =~ ^[0-9]+$ ]] || n=0
        MB_SYNC_UPDATE_HAS_CANONICAL=$(jq -r '.result["update-form"]? | if type == "object" then (if has("canonical") then 1 else 0 end) else 0 end' "$MB_SYNC_REPLY" 2>/dev/null)
        MB_SYNC_ADD_HAS_CANONICAL=$(jq -r '.result["add-form"]? | if type == "object" then (if has("canonical") then 1 else 0 end) else 0 end' "$MB_SYNC_REPLY" 2>/dev/null)
        MB_SYNC_CREATE=$(jq -r '.result.create? | if . == true then 1 else 0 end' "$MB_SYNC_REPLY" 2>/dev/null)
        [[ "${MB_SYNC_UPDATE_HAS_CANONICAL:-}" =~ ^[01]$ ]] || MB_SYNC_UPDATE_HAS_CANONICAL=0
        [[ "${MB_SYNC_ADD_HAS_CANONICAL:-}" =~ ^[01]$ ]] || MB_SYNC_ADD_HAS_CANONICAL=0
        [[ "${MB_SYNC_CREATE:-}" =~ ^[01]$ ]] || MB_SYNC_CREATE=0
        jq '.result.records' "$MB_SYNC_REPLY" > "${page}.${offset}" 2>/dev/null
        pages=$(( pages + 1 ))
        if (( n < 200 )) || (( pages >= 50 )); then
            break
        fi
        offset=$(( offset + 200 ))
    done
    # 50 full pages is 10,000 model rows: past that the step stops
    # rather than page forever against a server that ignores offset.
    if (( pages >= 50 )) && (( n >= 200 )); then
        MB_SYNC_REASON="Model Bank's model list did not end within 10000 rows"
        return 1
    fi
    jq -s 'add // []' "$MB_SYNC_DIR"/list-page.json.* > "$MB_SYNC_ROWS.next" 2>/dev/null \
        || { rm -f "$MB_SYNC_ROWS.next"
             MB_SYNC_REASON="cannot assemble Model Bank's model list"
             return 1; }
    mv "$MB_SYNC_ROWS.next" "$MB_SYNC_ROWS"
    return 0
}

#
# Reading a model file: the batch reader, and how a version is spelled
#

modelbank_sync_read_model_fields() {
    # modelbank_sync_read_model_fields PATHS-FILE — the :name, :title
    # and :version of every model file the paths file names, one line
    # per path (path, then the three fields, tab-separated), in one
    # SBCL start: reading one field costs one ros run, several seconds.
    # The same shape as get_model_field — data through an environment
    # variable, constant --eval text, nothing spliced into Lisp — over
    # the reader the script has called for every deploy. It prints one
    # value per call, so the reader answers three lines per path; a
    # field the model lacks reads NIL, and all three read UNREADABLE
    # when the code does not read — or when the path is not absolute:
    # top-level-model-field (lisp/deployment.lisp) opens a :model-path
    # as given only when it is absolute, and seeks any other under its
    # own *root*, the checkout, where no file of the run stands. So
    # every line of the paths file is an absolute path. A line count
    # that is not three per path, or a non-zero exit from ros, returns
    # 1. Runs from the script's working directory, where every call
    # site has lisp/deployment.lisp beside it.
    local paths_file="$1" out v
    [[ -s "$paths_file" ]] || return 1
    out=$(DATA_UI_MODEL_PATHS="$paths_file" \
        ros run -- ${SBCL_HEAP_ARGS[@]+"${SBCL_HEAP_ARGS[@]}"} --disable-debugger \
            --load "lisp/deployment.lisp" \
            --eval '(in-package :deployment)' \
            --eval '(with-open-file (in (uiop:getenv "DATA_UI_MODEL_PATHS"))
                      (loop for path = (read-line in nil)
                            while path
                            do (loop for key in (list "name" "title" "version")
                                     do (handler-case
                                          (top-level-model-field key nil
                                            :model-path path)
                                        (error (e)
                                          (declare (ignore e))
                                          (format t "UNREADABLE~%"))))))' \
            --quit) || return 1
    local -a lines=()
    mapfile -t lines <<< "$out"
    local n=${#lines[@]} k any
    (( n > 0 && n % 3 == 0 )) || return 1
    local -a triple=()
    for ((k = 0; k < n / 3; k++)); do
        triple=("${lines[k*3]}" "${lines[k*3+1]}" "${lines[k*3+2]}")
        any=0
        for v in "${triple[@]}"; do
            [[ "$v" == "UNREADABLE" ]] && any=1
        done
        (( any )) && triple=(UNREADABLE UNREADABLE UNREADABLE)
        printf '%s\t%s\t%s\t%s\n' "$(sed -n "$((k+1))p" "$paths_file")" \
            "${triple[0]}" "${triple[1]}" "${triple[2]}"
    done
    return 0
}

modelbank_sync_version_label() {
    # modelbank_sync_version_label VERSION — the version as a note
    # title spells it: itself when it read, "unknown" when the field
    # was absent (NIL) or the code did not read.
    case "$1" in
        ""|NIL|UNREADABLE) echo unknown ;;
        *) echo "$1" ;;
    esac
}

modelbank_sync_versions_moved() {
    # modelbank_sync_versions_moved OLD-VERSION NEW-VERSION (as
    # modelbank_sync_version_label spells them) — true when both read
    # and differ: the one case a title names both versions for.
    [[ "$1" != unknown && "$2" != unknown && "$1" != "$2" ]]
}

modelbank_sync_version_clause() {
    # modelbank_sync_version_clause OLD-VERSION NEW-VERSION — " (v0.1
    # → v0.2)" when both read and differ, nothing otherwise.
    local old_version new_version
    old_version=$(modelbank_sync_version_label "$1")
    new_version=$(modelbank_sync_version_label "$2")
    modelbank_sync_versions_moved "$old_version" "$new_version" \
        && echo " (v${old_version} → v${new_version})"
    return 0
}

#
# The old-code note, the row update, the row create
#

modelbank_sync_file_note() {
    # modelbank_sync_file_note ROW-NAME ROLES-JSON OLD-FILE NEW-FILE
    #                         OLD-VERSION NEW-VERSION ORIGIN
    # Files the old-code note for one row and verifies it, as the
    # modelbank-api skill does by hand (Update a model's code, steps 2
    # and 3). A notes row on the model: data.model is the row's Model
    # Name, the value the skill sends — never the code's :name, which
    # resolve-reference-id would answer with a 400, and never the id,
    # which would read back as the Model Name and fail the check below.
    # The title names the versions it preserves and replaces when both
    # read and differ; otherwise the old version and the date, and a
    # title past 120 characters falls to the date form. The body is
    # the old code verbatim in a fence one backtick longer than any run
    # of backticks that opens a line of it (after up to three spaces,
    # three at the least), built with --rawfile so the code rides
    # untouched. The note's roles are the row's without any
    # …:exclusive role: shared as its model is shared. The note is
    # then read back, and its model, title, roles and body must be as
    # sent (the body by SHA-256).
    # Sets MB_SYNC_NOTE_TITLE and returns 0. On any failure sets
    # MB_SYNC_REASON and returns 1 — the row is still unchanged.
    local row_name="$1" roles="$2" old_file="$3" origin="$7"
    local old_version new_version today fence title="" summary note_id
    local req="$MB_SYNC_DIR/note-request.json" body_file="$MB_SYNC_DIR/note-body.md"
    local back="$MB_SYNC_DIR/note-readback.md"
    today=$(date -u +%Y-%m-%d)
    old_version=$(modelbank_sync_version_label "$5")
    new_version=$(modelbank_sync_version_label "$6")
    if modelbank_sync_versions_moved "$old_version" "$new_version"; then
        title="Model code before v${new_version}: v${old_version}"
        summary="Superseded ${today} by ${origin}: v${old_version} → v${new_version}."
    else
        summary="Superseded ${today} by ${origin}."
    fi
    if [[ -z "$title" || ${#title} -gt 120 ]]; then
        title="Model code v${old_version}, before the ${today} deployment"
    fi
    if (( ${#title} > 120 )); then
        title="Model code before the ${today} deployment"
    fi
    summary+=" The code below is what the row held before the deployment replaced it."
    # The fence expression reads the old code from --rawfile alone:
    # -n, or jq waits on its standard input and answers nothing.
    fence=$(jq -rn 'def runs($s): [$s | scan("(?m)^ {0,3}(`{3,})") | .[0] | length];
                   def fence($s): (runs($s) | max // 2) as $n | ([3, $n + 1] | max);
                   fence($s)' --rawfile s "$old_file" 2>/dev/null)
    [[ "$fence" =~ ^[0-9]+$ ]] \
        || { MB_SYNC_REASON="cannot size the old-code note's fence"; return 1; }
    if ! jq -n --rawfile old "$old_file" --argjson n "$fence" --arg title "$title" \
              --arg model "$row_name" --arg summary "$summary" --argjson roles "$roles" '
            ("`" * $n) as $f
            | {type: "notes",
               data: {title: $title, model: $model, summary: $summary,
                      body: ($f + "lisp\n" + $old + "\n" + $f + "\n")},
               roles: $roles}' > "$req" 2>/dev/null; then
        rm -f "$req"
        MB_SYNC_REASON="cannot build the old-code note"
        return 1
    fi
    jq -j '.data.body' "$req" > "$body_file" 2>/dev/null
    if ! modelbank_sync_call POST /api/insert "$req"; then
        MB_SYNC_REASON="filing the old-code note failed ($(modelbank_sync_curl_reason))"
        return 1
    fi
    if ! modelbank_sync_reply_ok; then
        MB_SYNC_REASON="filing the old-code note failed (HTTP ${MB_SYNC_HTTP}: $(modelbank_sync_api_error))"
        return 1
    fi
    note_id=$(jq -r '.result.id // ""' "$MB_SYNC_REPLY" 2>/dev/null)
    if [[ "$(jq -r '.result.inserted // false' "$MB_SYNC_REPLY" 2>/dev/null)" != "true" \
          || -z "$note_id" ]]; then
        MB_SYNC_REASON="Model Bank did not insert the old-code note (inserted false, id ${note_id:-none})"
        return 1
    fi
    if ! modelbank_sync_call GET "/api/item?type=notes&id=${note_id}"; then
        MB_SYNC_REASON="reading the old-code note back failed ($(modelbank_sync_curl_reason)); the note was filed"
        return 1
    fi
    if ! modelbank_sync_reply_ok; then
        MB_SYNC_REASON="reading the old-code note back failed (HTTP ${MB_SYNC_HTTP}: $(modelbank_sync_api_error)); the note was filed"
        return 1
    fi
    jq -j '.result.record.body // ""' "$MB_SYNC_REPLY" > "$back" 2>/dev/null
    if [[ "$(jq -r '.result.record.model // ""' "$MB_SYNC_REPLY" 2>/dev/null)" != "$row_name" \
          || "$(jq -r '.result.record.title // ""' "$MB_SYNC_REPLY" 2>/dev/null)" != "$title" \
          || "$(jq -c '(.result.record.roles // []) | sort' "$MB_SYNC_REPLY" 2>/dev/null)" \
             != "$(jq -c 'sort' <<< "$roles" 2>/dev/null)" \
          || "$(sha256sum < "$body_file")" != "$(sha256sum < "$back")" ]]; then
        MB_SYNC_REASON="the old-code note read back different from the one filed (its model, title, roles or body); the note was filed"
        return 1
    fi
    MB_SYNC_NOTE_TITLE="$title"
    return 0
}

modelbank_sync_update_row() {
    # modelbank_sync_update_row LABEL ROW-ID ROW-NAME NEW-FILE ROW-FILE
    #                         OLD-VERSION NEW-VERSION ORIGIN [SUFFIX]
    # Brings one row to the deployed code (Update a model's code, steps
    # 1, 4 and 5 of the skill) and prints the outcome line. Reads the
    # row first: a record this account cannot update is a WARNING and
    # nothing else, and the old code for the note is what this read
    # returned — the text the update replaces — which must also be what
    # the model list returned, or the row moved under the run. When the
    # row already holds the deployed code (SHA-256) nothing is written
    # and no note is filed. Otherwise the old-code note is filed and
    # verified first, the update carries {model} alone — the row keeps
    # its roles, and canonical is never sent: under a live field the
    # row is ticked already, and without one Model Bank would refuse
    # the key — and the row is read back: the deployed code, with its
    # name, description, app-url, tags and roles what they were. A
    # SUFFIX (decision 6's "Canonical not set ….") ends the updated
    # line in place of the full stop. Returns 1 after a WARNING.
    local label="$1" id="$2" row_name="$3" new_file="$4" row_file="$5"
    local old_version="$6" new_version="$7" origin="$8" suffix="${9:-.}"
    local rec="$MB_SYNC_DIR/row-before.json" rec_after="$MB_SYNC_DIR/row-after.json"
    local old_file="$MB_SYNC_DIR/row-old.lisp" after_file="$MB_SYNC_DIR/row-readback.lisp"
    local req="$MB_SYNC_DIR/row-update.json"
    local new_sha old_sha roles note_title="" rest rest_after versions
    local shape='[.name, .description, .["app-url"], ((.tags // []) | sort), ((.roles // []) | sort)]'
    new_sha=$(sha256sum "$new_file" | cut -d' ' -f1)
    if ! modelbank_sync_call GET "/api/item?type=models&id=${id}"; then
        modelbank_sync_warn_spec "$label" \
            "reading row \"${row_name}\" failed ($(modelbank_sync_curl_reason)); nothing was written" \
            "$MB_SYNC_BY_HAND"
        return 1
    fi
    if ! modelbank_sync_reply_ok; then
        modelbank_sync_warn_spec "$label" \
            "reading row \"${row_name}\" failed (HTTP ${MB_SYNC_HTTP}: $(modelbank_sync_api_error)); nothing was written" \
            "$MB_SYNC_BY_HAND"
        return 1
    fi
    jq '.result.record' "$MB_SYNC_REPLY" > "$rec" 2>/dev/null
    if [[ "$(jq -r 'if type == "object" then (.update | tostring) else "none" end' \
              "$rec" 2>/dev/null)" != "true" ]]; then
        modelbank_sync_warn_spec "$label" \
            "row \"${row_name}\" cannot be updated by this account (the row is not shared with it, or it did not read back); nothing was written" \
            "$MB_SYNC_BY_HAND"
        return 1
    fi
    jq -j '.model // ""' "$rec" > "$old_file" 2>/dev/null
    if [[ ! -s "$old_file" ]]; then
        modelbank_sync_warn_spec "$label" \
            "row \"${row_name}\" holds no model code; nothing was written" \
            "$MB_SYNC_BY_HAND"
        return 1
    fi
    old_sha=$(sha256sum "$old_file" | cut -d' ' -f1)
    if [[ "$old_sha" != "$(sha256sum "$row_file" | cut -d' ' -f1)" ]]; then
        modelbank_sync_warn_spec "$label" \
            "row \"${row_name}\" changed while the deployment ran (it no longer holds the code the model list returned); nothing was written" \
            "$MB_SYNC_BY_HAND"
        return 1
    fi
    if [[ "$old_sha" == "$new_sha" ]]; then
        echo "Model Bank: ${label} — row \"${row_name}\" already holds the deployed code."
        return 0
    fi
    roles=$(jq -c '(.roles // []) | [.[] | select(endswith(":exclusive") | not)]' "$rec" 2>/dev/null)
    [[ -n "$roles" ]] || roles="[]"
    if ! modelbank_sync_file_note "$row_name" "$roles" "$old_file" "$new_file" \
                                 "$old_version" "$new_version" "$origin"; then
        modelbank_sync_warn_spec "$label" \
            "the old-code note could not be filed and verified (${MB_SYNC_REASON}); nothing was written" \
            "$MB_SYNC_BY_HAND"
        return 1
    fi
    note_title="$MB_SYNC_NOTE_TITLE"
    if ! jq -n --arg type models --arg id "$id" --rawfile new "$new_file" \
              '{type:$type, filters:$id, data:{model:$new}}' > "$req" 2>/dev/null; then
        modelbank_sync_warn_spec "$label" \
            "cannot build the row update; the old-code note \"${note_title}\" stands" \
            "$MB_SYNC_BY_HAND"
        return 1
    fi
    if ! modelbank_sync_call POST /api/update "$req"; then
        modelbank_sync_warn_spec "$label" \
            "updating row \"${row_name}\" failed ($(modelbank_sync_curl_reason)); the old-code note \"${note_title}\" stands" \
            "$MB_SYNC_BY_HAND"
        return 1
    fi
    if ! modelbank_sync_reply_ok \
       || [[ "$(jq -r '.result // ""' "$MB_SYNC_REPLY" 2>/dev/null)" != "$id" ]]; then
        modelbank_sync_warn_spec "$label" \
            "updating row \"${row_name}\" failed (HTTP ${MB_SYNC_HTTP}: $(modelbank_sync_api_error)); the old-code note \"${note_title}\" stands" \
            "$MB_SYNC_BY_HAND"
        return 1
    fi
    if ! modelbank_sync_call GET "/api/item?type=models&id=${id}" || ! modelbank_sync_reply_ok; then
        modelbank_sync_warn_spec "$label" \
            "reading row \"${row_name}\" back after the update failed (HTTP ${MB_SYNC_HTTP:-none}); the old-code note \"${note_title}\" stands" \
            "$MB_SYNC_BY_HAND"
        return 1
    fi
    jq '.result.record' "$MB_SYNC_REPLY" > "$rec_after" 2>/dev/null
    jq -j '.model // ""' "$rec_after" > "$after_file" 2>/dev/null
    rest=$(jq -c "$shape" "$rec" 2>/dev/null)
    rest_after=$(jq -c "$shape" "$rec_after" 2>/dev/null)
    if [[ "$(sha256sum "$after_file" | cut -d' ' -f1)" != "$new_sha" ]]; then
        modelbank_sync_warn_spec "$label" \
            "row \"${row_name}\" did not read back with the deployed code after the update; the old-code note \"${note_title}\" stands" \
            "$MB_SYNC_BY_HAND"
        return 1
    fi
    if [[ -z "$rest" || "$rest" != "$rest_after" ]]; then
        modelbank_sync_warn_spec "$label" \
            "row \"${row_name}\" read back with its name, description, app-url, tags or roles changed by the update; its code is the deployed code and the old-code note \"${note_title}\" stands" \
            "$MB_SYNC_BY_HAND"
        return 1
    fi
    versions=$(modelbank_sync_version_clause "$old_version" "$new_version")
    echo "Model Bank: ${label} — row \"${row_name}\" updated to the deployed code${versions}; old-code note \"${note_title}\"${suffix}"
    return 0
}

modelbank_sync_create_row() {
    # modelbank_sync_create_row LABEL NAME TITLE VERSION NEW-FILE
    #                         APP-URL — no row declares the deployed
    # :name: create the mirror, private to models-user. It requires a
    # live add-form that carries canonical (a row is never created
    # unticked: decision 4 would refuse it until someone ticked it, and
    # before the field is live Model Bank would refuse the key), the
    # type-level create flag, and a deployed model whose :title read —
    # the row's Model Name, as the canonical rows are named. The body
    # is type models, roles ["models-user"], and data {name, model,
    # canonical: true}, plus app-url when the spec carries one.
    # inserted must be true: false means a row already holds that Model
    # Name and declares another :name. The read-back requires the
    # deployed code, canonical true and roles ["models-user"]. Prints
    # the outcome line; returns 1 after a WARNING.
    local label="$1" name="$2" title="$3" version="$4" new_file="$5" app_url="${6:-}"
    local req="$MB_SYNC_DIR/row-create.json" after_file="$MB_SYNC_DIR/row-created.lisp"
    local id new_sha version_label
    if [[ "${MB_SYNC_ADD_HAS_CANONICAL:-0}" != 1 ]]; then
        # Decision 3 before the field is live. There is nothing to
        # bring by hand: a row created by hand now would be unticked,
        # and decision 4 would refuse it until it is ticked.
        echo "WARNING: Model Bank: ${label} — no row declares \"${name}\" and this Model Bank does not carry the Canonical field yet, so no row was created; the next deployment after the field is live creates it. The deployment is unaffected."
        return 1
    fi
    if [[ "${MB_SYNC_CREATE:-0}" != 1 ]]; then
        modelbank_sync_warn_spec "$label" \
            "no row declares \"${name}\" and the account ${MB_SYNC_USER} cannot create a models row (create false); no row was created" \
            "$MB_SYNC_BY_HAND"
        return 1
    fi
    case "$title" in
        ""|NIL|UNREADABLE)
            modelbank_sync_warn_spec "$label" \
                "no row declares \"${name}\" and the deployed code declares no :title to name a new row by; no row was created" \
                "$MB_SYNC_BY_HAND"
            return 1 ;;
    esac
    new_sha=$(sha256sum "$new_file" | cut -d' ' -f1)
    if ! jq -n --rawfile new "$new_file" --arg name "$title" --arg url "$app_url" '
            {type: "models", roles: ["models-user"],
             data: ({name: $name, model: $new, canonical: true}
                    + (if $url == "" then {} else {"app-url": $url} end))}' \
            > "$req" 2>/dev/null; then
        modelbank_sync_warn_spec "$label" "cannot build the new row; no row was created" "$MB_SYNC_BY_HAND"
        return 1
    fi
    if ! modelbank_sync_call POST /api/insert "$req"; then
        modelbank_sync_warn_spec "$label" \
            "creating a row for \"${name}\" failed ($(modelbank_sync_curl_reason)); no row was created" \
            "$MB_SYNC_BY_HAND"
        return 1
    fi
    if ! modelbank_sync_reply_ok; then
        modelbank_sync_warn_spec "$label" \
            "creating a row for \"${name}\" failed (HTTP ${MB_SYNC_HTTP}: $(modelbank_sync_api_error)); no row was created" \
            "$MB_SYNC_BY_HAND"
        return 1
    fi
    id=$(jq -r '.result.id // ""' "$MB_SYNC_REPLY" 2>/dev/null)
    if [[ "$(jq -r '.result.inserted // false' "$MB_SYNC_REPLY" 2>/dev/null)" != "true" \
          || -z "$id" ]]; then
        modelbank_sync_warn_spec "$label" \
            "a row named \"${title}\" already stands (id ${id:-none}) and declares another :name; no row was created" \
            "$MB_SYNC_BY_HAND"
        return 1
    fi
    if ! modelbank_sync_call GET "/api/item?type=models&id=${id}" || ! modelbank_sync_reply_ok; then
        modelbank_sync_warn_spec "$label" \
            "reading the new row \"${title}\" back failed (HTTP ${MB_SYNC_HTTP:-none}); it was created" \
            "$MB_SYNC_BY_HAND"
        return 1
    fi
    jq -j '.result.record.model // ""' "$MB_SYNC_REPLY" > "$after_file" 2>/dev/null
    if [[ "$(sha256sum "$after_file" | cut -d' ' -f1)" != "$new_sha" ]] \
       || [[ "$(jq -r '.result.record.canonical // false | tostring' "$MB_SYNC_REPLY" 2>/dev/null)" != "true" ]] \
       || [[ "$(jq -c '(.result.record.roles // []) | sort' "$MB_SYNC_REPLY" 2>/dev/null)" != '["models-user"]' ]]; then
        modelbank_sync_warn_spec "$label" \
            "the new row \"${title}\" read back different from the one asked for (its code, Canonical tick or roles); it was created" \
            "$MB_SYNC_BY_HAND"
        return 1
    fi
    version_label=$(modelbank_sync_version_label "$version")
    if [[ "$version_label" == unknown ]]; then
        echo "Model Bank: ${label} — row \"${title}\" created, private: shared with models-user, no public role; Canonical ticked."
    else
        echo "Model Bank: ${label} — row \"${title}\" created (v${version_label}), private: shared with models-user, no public role; Canonical ticked."
    fi
    return 0
}

#
# The decision for one spec, the run, and the entry points
#

modelbank_sync_row_names() {
    # modelbank_sync_row_names ROW-INDEX... — the rows' Model Names,
    # quoted and comma-separated, for a reason line.
    local i out=""
    for i in "$@"; do
        out+=", \"${ROW_NAME[$i]}\""
    done
    echo "${out#, }"
}

modelbank_sync_write_spec() {
    # modelbank_sync_write_spec SPEC-INDEX ROW-INDEX SUFFIX — one
    # candidate row brought to the spec's deployed code; the old
    # version is read from the row's own code, the new from the
    # spec's. Never fails the run: its line is its own report.
    local n="$1" i="$2" suffix="$3" line old_version new_version
    line="${FIELDS[${ROW_LINE[$i]}-1]}"
    old_version="${line##*$'\t'}"
    line="${FIELDS[${SPEC_LINE[$n]}-1]}"
    new_version="${line##*$'\t'}"
    modelbank_sync_update_row "${SPEC_LABEL[$n]}" "${ROW_ID[$i]}" "${ROW_NAME[$i]}" \
        "${SPEC_FILE[$n]}" "${ROW_FILE[$i]}" "$old_version" "$new_version" \
        "${SPEC_ORIGIN[$n]}" "$suffix" || true
}

modelbank_sync_decide() {
    # modelbank_sync_decide SPEC-INDEX — one spec's outcome line. N is
    # the deployed code's :name; the candidates are the rows whose code
    # declares N; live means the live update-form carries canonical.
    #   1. The code does not read, or has no :name: a WARNING.
    #   2. Live, one candidate ticked: that row is the mirror — the
    #      other candidates are regular rows and are not touched. Its
    #      code is written when it differs; when it already holds the
    #      deployed code nothing is written and no note is filed.
    #   3. No candidates: a row is created, when the create flag
    #      allows and the live add-form carries canonical.
    #   4. Live, no candidate ticked: a WARNING naming each candidate.
    #      The fix is a tick on the mirror.
    #   5. Live, two or more candidates ticked: a WARNING naming them.
    #   6. Not live, one candidate: written with no tick, which this
    #      Model Bank cannot take; the line says so.
    #   7. Not live, two or more candidates: a WARNING naming them.
    local n="$1" label="${SPEC_LABEL[$n]}" live="${MB_SYNC_UPDATE_HAS_CANONICAL}"
    local line name title version i
    local -a cand=() ticked=()
    if (( SPEC_LINE[$n] == 0 )); then
        modelbank_sync_warn_spec "$label" \
            "cannot read ${SPEC_PATH[$n]} at ${SPEC_SHA[$n]:0:12} in ${SPEC_CHECKOUT[$n]}; nothing was written" \
            "$MB_SYNC_BY_HAND"
        return 0
    fi
    line="${FIELDS[${SPEC_LINE[$n]}-1]}"
    name="${line#*$'\t'}"
    name="${name%%$'\t'*}"
    title="${line#*$'\t'*$'\t'}"
    title="${title%%$'\t'*}"
    version="${line##*$'\t'}"
    if [[ "$name" == "UNREADABLE" ]]; then
        modelbank_sync_warn_spec "$label" "the deployed code does not read as a model; nothing was written" "$MB_SYNC_BY_HAND"
        return 0
    fi
    if [[ -z "$name" || "$name" == "NIL" ]]; then
        modelbank_sync_warn_spec "$label" "the deployed code declares no :name, so no row can be found for it; nothing was written" "$MB_SYNC_BY_HAND"
        return 0
    fi
    for ((i = 0; i < MB_SYNC_ROW_COUNT; i++)); do
        [[ "${ROW_DECLARED[$i]}" == "$name" ]] || continue
        cand+=("$i")
        [[ "${ROW_CANONICAL[$i]}" == 1 ]] && ticked+=("$i")
    done
    if (( live )); then
        if (( ${#ticked[@]} == 1 )); then
            modelbank_sync_write_spec "$n" "${ticked[0]}" ""
        elif (( ${#cand[@]} == 0 )); then
            modelbank_sync_create_row "$label" "$name" "$title" "$version" \
                "${SPEC_FILE[$n]}" "${SPEC_APP_URL[$n]}" || true
        elif (( ${#ticked[@]} == 0 )); then
            modelbank_sync_warn_spec "$label" \
                "no row declaring \"${name}\" is ticked Canonical (the candidates: $(modelbank_sync_row_names "${cand[@]}")); nothing was written" \
                "Tick the Canonical checkbox on the mirror's row."
        else
            modelbank_sync_warn_spec "$label" \
                "${#ticked[@]} rows declaring \"${name}\" are ticked Canonical ($(modelbank_sync_row_names "${ticked[@]}")); nothing was written" \
                "Untick all but the mirror."
        fi
        return 0
    fi
    if (( ${#cand[@]} == 1 )); then
        modelbank_sync_write_spec "$n" "${cand[0]}" \
            "; Canonical not set — this Model Bank does not carry the field yet."
    elif (( ${#cand[@]} == 0 )); then
        modelbank_sync_create_row "$label" "$name" "$title" "$version" \
            "${SPEC_FILE[$n]}" "${SPEC_APP_URL[$n]}" || true
    else
        modelbank_sync_warn_spec "$label" \
            "${#cand[@]} rows declare \"${name}\" ($(modelbank_sync_row_names "${cand[@]}")) and this Model Bank does not carry the Canonical field, so none can be told for the mirror; nothing was written" \
            "$MB_SYNC_BY_HAND"
    fi
    return 0
}

modelbank_sync_run() {
    # modelbank_sync_run SPEC... — the body of modelbank_sync_rows, in
    # the subshell that owns the run's temp directory. In order: the
    # credentials, the base URL, the header file, every spec's code
    # (the blob at the deployed SHA, written to a file — a command
    # substitution would strip the trailing newline and hash and store
    # a different string), one login, one list, every row's code to a
    # file, one batch reader over all of them, then each spec decided.
    # What ends the whole run prints modelbank_sync_warn and returns 0.
    local -a SPEC_LABEL=() SPEC_CHECKOUT=() SPEC_SHA=() SPEC_PATH=() SPEC_ORIGIN=()
    local -a SPEC_APP_URL=() SPEC_FILE=() SPEC_LINE=() f=() paths=() FIELDS=()
    local -a ROW_ID=() ROW_NAME=() ROW_CANONICAL=() ROW_DECLARED=() ROW_FILE=() ROW_LINE=()
    local spec rest field count n i meta rec id row_name row_file reader_out
    for spec in "$@"; do
        rest="$spec"
        f=()
        for field in 1 2 3 4 5; do
            [[ "$rest" == *$'\t'* ]] || break
            f+=("${rest%%$'\t'*}")
            rest="${rest#*$'\t'}"
        done
        f+=("$rest")
        if (( ${#f[@]} != 6 )); then
            modelbank_sync_warn "a spec reached the step with ${#f[@]} fields instead of six and was not attempted"
            continue
        fi
        SPEC_LABEL+=("${f[0]}")
        SPEC_CHECKOUT+=("${f[1]}")
        SPEC_SHA+=("${f[2]}")
        SPEC_PATH+=("${f[3]}")
        SPEC_ORIGIN+=("${f[4]}")
        SPEC_APP_URL+=("${f[5]}")
    done
    count=${#SPEC_LABEL[@]}
    (( count > 0 )) || return 0
    if ! modelbank_sync_load_credentials; then
        if (( MB_SYNC_ABSENT )); then
            echo "Model Bank: skipped — no credentials file at $(modelbank_sync_env_path); rows not updated."
        else
            modelbank_sync_warn "$MB_SYNC_REASON"
        fi
        return 0
    fi
    if ! modelbank_sync_base_url; then
        modelbank_sync_warn "$MB_SYNC_REASON"
        return 0
    fi
    # The header file stands before the first request: Content-Type
    # alone until the login adds the Bearer token.
    printf 'Content-Type: application/json\n' > "$MB_SYNC_HDR"
    for ((n = 0; n < count; n++)); do
        SPEC_FILE+=("$MB_SYNC_DIR/new-$((n+1)).lisp")
        if checkout_git "${SPEC_CHECKOUT[$n]}" show "${SPEC_SHA[$n]}:${SPEC_PATH[$n]}" \
                > "${SPEC_FILE[$n]}" 2>/dev/null; then
            SPEC_LINE+=("$(( ${#paths[@]} + 1 ))")
            paths+=("${SPEC_FILE[$n]}")
        else
            rm -f "${SPEC_FILE[$n]}"
            SPEC_FILE[$n]=""
            SPEC_LINE+=(0)
        fi
    done
    if ! modelbank_sync_login; then
        modelbank_sync_warn "$MB_SYNC_REASON"
        return 0
    fi
    if ! modelbank_sync_list_rows; then
        modelbank_sync_warn "$MB_SYNC_REASON"
        return 0
    fi
    MB_SYNC_ROW_COUNT=$(jq 'length' "$MB_SYNC_ROWS" 2>/dev/null)
    [[ "$MB_SYNC_ROW_COUNT" =~ ^[0-9]+$ ]] || MB_SYNC_ROW_COUNT=0
    meta=$(jq -j '.[] | (.id // ""), "\u001f", (.name // ""), "\u001f",
                        (if .canonical == true then "1" else "0" end), "\u001e"' \
           "$MB_SYNC_ROWS" 2>/dev/null)
    for ((i = 0; i < MB_SYNC_ROW_COUNT; i++)); do
        rec="${meta%%$'\x1e'*}"
        meta="${meta#*$'\x1e'}"
        id="${rec%%$'\x1f'*}"
        rec="${rec#*$'\x1f'}"
        row_name="${rec%%$'\x1f'*}"
        ROW_ID+=("$id")
        ROW_NAME+=("$row_name")
        ROW_CANONICAL+=("${rec#*$'\x1f'}")
        ROW_DECLARED+=("")
        # Every row's code to a file, exactly as stored (-j: the
        # decoded string and nothing added): what the reader is asked
        # about, and what an update compares its old code against.
        row_file="$MB_SYNC_DIR/row-$((i+1)).lisp"
        jq -j ".[$i].model // empty" "$MB_SYNC_ROWS" > "$row_file" 2>/dev/null
        if [[ -s "$row_file" ]]; then
            ROW_FILE+=("$row_file")
            ROW_LINE+=("$(( ${#paths[@]} + 1 ))")
            paths+=("$row_file")
        else
            rm -f "$row_file"
            ROW_FILE+=("")
            ROW_LINE+=(0)
        fi
    done
    if (( ${#paths[@]} == 0 )); then
        # Nothing to read: every spec's code failed to come out of
        # git, and Model Bank holds no code. Each spec still gets its
        # own WARNING below.
        true
    else
        # The paths file names every file by its absolute path: the
        # reader seeks a relative one under the checkout, where no
        # file of the run stands.
        printf '%s\n' "${paths[@]}" > "$MB_SYNC_DIR/paths"
        if ! reader_out=$(modelbank_sync_read_model_fields "$MB_SYNC_DIR/paths"); then
            modelbank_sync_warn "the model reader failed (one SBCL run over the run's model files)"
            return 0
        fi
        mapfile -t FIELDS <<< "$reader_out"
    fi
    # The row's declared :name, title and version, from the reader's
    # line for the row's code file (path, name, title, version).
    for ((i = 0; i < MB_SYNC_ROW_COUNT; i++)); do
        (( ROW_LINE[$i] )) || continue
        rec="${FIELDS[${ROW_LINE[$i]}-1]}"
        ROW_DECLARED[$i]="${rec#*$'\t'}"
        ROW_DECLARED[$i]="${ROW_DECLARED[$i]%%$'\t'*}"
    done
    for ((n = 0; n < count; n++)); do
        modelbank_sync_decide "$n"
    done
    return 0
}

modelbank_sync_rows() {
    # modelbank_sync_rows SPEC... — the entry point every call site
    # uses. A SPEC is six fields separated by tab characters: label,
    # checkout, sha, models/<name>.lisp, origin, app-url (empty
    # allowed). The whole body runs in one subshell — umask 077, a
    # temp directory from mktemp under TMPDIR, made mode 700 and
    # absolute (so a relative TMPDIR cannot make the run's paths
    # relative), removed by the subshell's EXIT trap on every exit —
    # so the modelbank profile's values and this run's variables die
    # with it. Prints one outcome line per spec and returns 0 always; a
    # non-zero exit of the body, which only a bug produces, becomes one
    # generic WARNING here.
    local status=0
    (
        umask 077
        MB_SYNC_DIR=$(mktemp -d "${TMPDIR:-/tmp}/data-ui-modelbank-sync.XXXXXX") || {
            echo "WARNING: Model Bank: cannot create a temp directory under ${TMPDIR:-/tmp}; no row was written; the deployment is unaffected."
            exit 1
        }
        trap 'rm -rf "$MB_SYNC_DIR"' EXIT
        trap 'rm -rf "$MB_SYNC_DIR"; trap - EXIT; exit 130' INT
        trap 'rm -rf "$MB_SYNC_DIR"; trap - EXIT; exit 143' TERM
        MB_SYNC_DIR=$(cd "$MB_SYNC_DIR" && pwd -P)
        chmod 700 "$MB_SYNC_DIR"
        MB_SYNC_HDR="$MB_SYNC_DIR/header"
        MB_SYNC_REPLY="$MB_SYNC_DIR/reply.json"
        MB_SYNC_ROWS="$MB_SYNC_DIR/rows.json"
        : > "$MB_SYNC_REPLY"
        modelbank_sync_run "$@"
    ) || status=$?
    if (( status != 0 )); then
        echo "WARNING: Model Bank: the row sync ended early (exit ${status}); every model without an outcome line above was left alone; the deployment is unaffected."
    fi
    return 0
}

modelbank_sync_staging_profiles() {
    # modelbank_sync_staging_profiles SOURCE SHA PROFILES... — the
    # specs of a staging update, one per restarted profile: MODEL_NAME
    # read from the profile env (not sourced), resolved with
    # resolve_model_file from the staging checkout. A committed
    # models/<model>.lisp is a spec — label dataui@<profile>, origin
    # "staging update <SOURCE> @ <first 12 of SHA>", no application
    # URL. A models/local/<model>.lisp is a local model: regular rows
    # are exempt, and the line says so. A profile with no model file
    # prints a WARNING. With at least one spec, one modelbank_sync_rows.
    local source="$1" sha="$2" profile model resolved
    local -a specs=()
    shift 2
    for profile in "$@"; do
        model=$(grep -oP '^MODEL_NAME=\K.*' "$(profile_env_path "$profile")" 2>/dev/null)
        if [[ -z "$model" ]]; then
            modelbank_sync_warn_spec "dataui@${profile}" \
                "the profile's env declares no MODEL_NAME, so its model's row cannot be found"
            continue
        fi
        resolved=$(resolve_model_file "$model")
        if [[ -z "$resolved" ]]; then
            modelbank_sync_warn_spec "dataui@${profile}" \
                "no file models/${model}.lisp or models/local/${model}.lisp in ${STAGING_CHECKOUT}"
            continue
        fi
        if [[ "$resolved" == models/local/* ]]; then
            echo "Model Bank: dataui@${profile} — a local model (${resolved}); regular rows are exempt."
            continue
        fi
        specs+=("$(printf 'dataui@%s\t%s\t%s\t%s\t%s\t' \
            "$profile" "$STAGING_CHECKOUT" "$sha" "$resolved" \
            "staging update ${source} @ ${sha:0:12}")")
    done
    (( ${#specs[@]} > 0 )) || return 0
    modelbank_sync_rows "${specs[@]}"
}
