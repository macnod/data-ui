#!/bin/bash
# fake-modelbank.sh — a stateful stand-in for Model Bank's REST API,
# shared by two shell suites: tests/scripts/modelbank-tests.sh puts it
# on PATH as curl, and tests/scripts/checkout-tests.sh's curl stub
# hands it every /api/ call under a base URL a test declares.
#
# fake-modelbank.sh <curl arguments> — the client's fixed shape
# (scripts/lib/modelbank.sh, modelbank_sync_call): the method from -X,
# the headers from -H @file, the body from --data-binary @file, and the
# URL as the last argument. Every answer is the JSON envelope with the
# HTTP status on the last line, which is what curl -w '\n%{http_code}'
# prints. FAKE_MODELBANK_DIR names its state:
#
#   creds          two lines, the user and the password that log in
#   models.json    an array of rows: id, name, user, description,
#                  app-url, model, canonical, roles, update
#   notes.json     an array of notes, [] to start
#   token          written at login; any other call without it as a
#                  Bearer is 401
#   calls.log      one JSON object per call — m, path, url, token
#                  (whether one came), the body's type and, for a
#                  write, the sorted data keys and the roles — never a
#                  password, a token or a login body
#   argv.log       the raw arguments of every call, %q-quoted
#   login-headers  the header file's lines at the login
#
# Knobs (files in the same directory):
#   has-canonical         the forms carry canonical (Model Bank 0.9);
#                         without it they are 0.8's and a data key
#                         canonical is a 400
#   no-create             the list answers create:false
#   down                  exit 52, curl's empty reply, no output
#   reject-login          401
#   garble-note-readback  a note's body comes back one byte changed
#   fail-update           500 on /api/update
#
# What it mirrors of the real API (lisp/rest.lisp, lisp/backend.lisp):
# an unknown data key is a 400; an insert whose identity already stands
# answers inserted:false with the standing id and writes nothing; a
# note whose model is neither a row's Model Name nor a row's id is a
# 400, as resolve-reference-id answers an unknown value; an update of a
# row whose update flag is false is a 400. And curl 8.18.0's own exit
# 26, no request made, for an -H @file that names no file.

set -u

dir="${FAKE_MODELBANK_DIR:?FAKE_MODELBANK_DIR is not set}"
(( $# > 0 )) || { echo "fake-modelbank: no arguments" >&2; exit 2; }

{ printf '%q ' "$@"; echo; } >> "$dir/argv.log" 2>/dev/null || true

method="" hdr="" body="" url="" prev=""
for a in "$@"; do
    case "$prev" in
        -X) method="$a" ;;
        -H) [[ "$a" == @* ]] && hdr="${a#@}" ;;
        --data-binary) [[ "$a" == @* ]] && body="${a#@}" ;;
    esac
    prev="$a"
done
url="${!#}"

# curl reads the header file before it looks at anything else, and
# makes no request when the file is missing.
if [[ -z "$hdr" || ! -f "$hdr" ]]; then
    echo "curl: Failed to open ${hdr:-(no header file)}" >&2
    echo "curl: option -H: error encountered when reading a file" >&2
    exit 26
fi
headers=$(cat "$hdr")
if [[ -f "$dir/down" ]]; then
    echo "curl: (52) Empty reply from server" >&2
    exit 52
fi

has_canon=false
[[ -f "$dir/has-canonical" ]] && has_canon=true

# path and query, split off the URL
path="${url#*://}"
path="/${path#*/}"
query=""
if [[ "$path" == *\?* ]]; then
    query="${path#*\?}"
    path="${path%%\?*}"
fi
q_type="" q_id="" q_offset=0 q_limit=20 q_form=""
for pair in ${query//&/ }; do
    case "$pair" in
        type=*) q_type="${pair#type=}" ;;
        id=*) q_id="${pair#id=}" ;;
        offset=*) q_offset="${pair#offset=}" ;;
        limit=*) q_limit="${pair#limit=}" ;;
        form=*) q_form="${pair#form=}" ;;
    esac
done
[[ "$q_offset" =~ ^[0-9]+$ ]] || q_offset=0
[[ "$q_limit" =~ ^[0-9]+$ ]] || q_limit=20

models=$(cat "$dir/models.json" 2>/dev/null || echo '[]')
jq -e 'type == "array"' <<< "$models" >/dev/null 2>&1 || models='[]'
notes=$(cat "$dir/notes.json" 2>/dev/null || echo '[]')
jq -e 'type == "array"' <<< "$notes" >/dev/null 2>&1 || notes='[]'

save_models() { printf '%s\n' "$models" > "$dir/models.json.tmp" && mv "$dir/models.json.tmp" "$dir/models.json"; }
save_notes() { printf '%s\n' "$notes" > "$dir/notes.json.tmp" && mv "$dir/notes.json.tmp" "$dir/notes.json"; }

reply() { # reply HTTP JSON
    printf '%s\n%s\n' "$2" "$1"
}

send_fail() { # send_fail HTTP MESSAGE
    reply "$1" "$(jq -cn --argjson code "$1" --arg error "$2" '{status:"fail", "status-code":$code, error:$error}')"
}

# The Bearer token the request carried, if any.
sent=$(grep -oP '^Authorization: Bearer \K\S+' <<< "$headers" 2>/dev/null | head -1)

log_get() { # log_get TYPE-OR-EMPTY
    jq -cn --arg m "$method" --arg path "$path" --arg url "$url" \
          --argjson tok "$( [[ -n "$sent" ]] && echo true || echo false )" \
          --arg type "$1" \
          '{m:$m, path:$path, url:$url, token:$tok,
            type:(if $type == "" then null else $type end), keys:null, roles:null}' \
        >> "$dir/calls.log"
}

log_write() { # log_write — a write's body: its type, the sorted data keys, the roles
    local type keys roles
    type=$(jq -r '.type // ""' "$body" 2>/dev/null)
    keys=$(jq -c 'if (.data | type) == "object" then (.data | keys) else null end' "$body" 2>/dev/null)
    roles=$(jq -c 'if .roles == null then null else .roles end' "$body" 2>/dev/null)
    jq -cn --arg m "$method" --arg path "$path" --arg url "$url" \
          --argjson tok "$( [[ -n "$sent" ]] && echo true || echo false )" \
          --arg type "$type" --argjson keys "${keys:-null}" --argjson roles "${roles:-null}" \
          '{m:$m, path:$path, url:$url, token:$tok,
            type:(if $type == "" then null else $type end), keys:$keys, roles:$roles}' \
        >> "$dir/calls.log"
}

# Every call but the login needs the login's token as a Bearer.
if [[ "$path" != /api/login ]]; then
    want=$(cat "$dir/token" 2>/dev/null || true)
    if [[ -z "$sent" || -z "$want" || "$sent" != "$want" ]]; then
        log_get "$q_type"
        send_fail 401 "Missing or invalid token"
        exit 0
    fi
fi

case "$method $path" in

    "POST /api/login")
        want_user=$(sed -n 1p "$dir/creds" 2>/dev/null)
        want_pass=$(sed -n 2p "$dir/creds" 2>/dev/null)
        got_user=$(jq -r '.username // ""' "$body" 2>/dev/null)
        got_pass=$(jq -r '.password // ""' "$body" 2>/dev/null)
        # The header file's lines at the login — from a correct client
        # Content-Type alone, since no token exists yet. Never kept
        # when it carries an Authorization line.
        if ! grep -qi '^authorization:' <<< "$headers"; then
            printf '%s\n' "$headers" > "$dir/login-headers"
        fi
        jq -cn --arg m "$method" --arg path "$path" --arg url "$url" \
              '{m:$m, path:$path, url:$url, token:false, type:null, keys:null, roles:null}' \
            >> "$dir/calls.log"
        if [[ -f "$dir/reject-login" || -z "$want_user" \
              || "$got_user" != "$want_user" || "$got_pass" != "$want_pass" ]]; then
            send_fail 401 "Invalid username or password"
            exit 0
        fi
        printf 'fake-%s%s.%s%s.%s%s' "$RANDOM" "$RANDOM" "$RANDOM" "$RANDOM" "$RANDOM" "$RANDOM" > "$dir/token"
        reply 200 "$(jq -cn --arg t "$(cat "$dir/token")" \
            '{status:"success", result:{"access-token":$t, "refresh-token":"fake-refresh-token"}}')"
        exit 0 ;;

    "GET /api/list")
        # The rows of models.json under the asked page, and what the
        # live forms say — canonical only while has-canonical stands.
        log_get "$q_type"
        if [[ "$q_type" != models ]]; then
            send_fail 404 "no such type"
            exit 0
        fi
        create=true
        [[ -f "$dir/no-create" ]] && create=false
        reply 200 "$(jq -cn --argjson recs "$models" --argjson off "$q_offset" \
                          --argjson lim "$q_limit" --argjson create "$create" \
                          --argjson canon "$has_canon" '
            def field($label): {label:$label, default:null, path:false, "not-null":false};
            ($recs[$off:($off + $lim)]) as $page
            | {"type-key":"models", total:($recs | length), sort:[],
               create:$create, update:true, delete:true, records:$page,
               "list-form": {name:field("Model Name"), user:field("Owner"),
                             description:field("Model Description"),
                             model:field("Model Code"), images:field("Images"),
                             tags:field("Tags"), "average-rating":field("Rating")},
               "update-form": {name:field("Model Name"), user:field("Owner"),
                               description:field("Model Description"),
                               "app-url":field("Application"),
                               model:field("Model Code"),
                               images:field("Images"), tags:field("Tags"),
                               rating:field("My Rating"), check:field("Check"),
                               deploy:field("Deploy Model"),
                               generate:field("Generate Model"),
                               roles:field("Roles")},
               "add-form": {name:field("Model Name"),
                            description:field("Model Description"),
                            "app-url":field("Application"),
                            model:field("Model Code"),
                            images:field("Images"), tags:field("Tags"),
                            rating:field("My Rating"), roles:field("Roles")},
               "view-form": {name:field("Model Name")},
               "allowed-values":{}, "type-roles":["models-user", "public"]} as $base
            | {status:"success",
               result: ($base
                        + (if $canon
                           then {"update-form": ($base["update-form"]
                                                 + {canonical:field("Canonical")}),
                                 "add-form": ($base["add-form"]
                                              + {canonical:field("Canonical")})}
                           else {} end))}')"
        exit 0 ;;

    "GET /api/item")
        # One row or note by id. Under garble-note-readback a note's
        # body comes back with its first byte changed.
        log_get "$q_type"
        case "$q_type" in
            models) recs="$models"; garble=false ;;
            notes) recs="$notes"; garble=true ;;
            *) send_fail 404 "no such type"; exit 0 ;;
        esac
        rec=$(jq -c --arg id "$q_id" '.[] | select(.id == $id)' <<< "$recs" 2>/dev/null)
        if [[ -z "$rec" ]]; then
            send_fail 404 "no such row"
            exit 0
        fi
        if [[ "$garble" == true && -f "$dir/garble-note-readback" ]]; then
            rec=$(jq -c '.body |= (if (type == "string" and length > 0) then ("X" + .[1:]) else . end)' \
                <<< "$rec")
        fi
        reply 200 "$(jq -cn --arg type "$q_type" --argjson rec "$rec" \
            '{status:"success", result:{type:$type, record:$rec}}')"
        exit 0 ;;

    "POST /api/insert")
        # An unknown data key is a 400 before anything is written. For
        # a models row an existing Model Name answers inserted:false
        # with the standing id; for a note, a model that is neither a
        # row's Model Name nor a row's id is a 400. Otherwise the row
        # or the note is appended, its user the account that logged in.
        log_write
        type=$(jq -r '.type // ""' "$body" 2>/dev/null)
        case "$type" in
            models) known=" name description app-url model images tags rating roles "
                    [[ "$has_canon" == true ]] && known+=" canonical " ;;
            notes) known=" title model noted-at tags summary body roles " ;;
            *) send_fail 404 "no such type"; exit 0 ;;
        esac
        if [[ "$(jq -r 'if .data == null then "" else (.data | type) end' "$body" 2>/dev/null)" != object ]]; then
            send_fail 400 "no data object"
            exit 0
        fi
        for k in $(jq -r '.data | keys[]' "$body" 2>/dev/null); do
            if [[ "$known" != *" $k "* ]]; then
                send_fail 400 "Unknown field key ${k} for type ${type}"
                exit 0
            fi
        done
        user=$(sed -n 1p "$dir/creds" 2>/dev/null)
        resolved=""
        if [[ "$type" == models ]]; then
            standing=$(jq -r --arg n "$(jq -r '.data.name // ""' "$body")" \
                '.[] | select(.name == $n) | .id' <<< "$models" | head -1)
            if [[ -n "$standing" ]]; then
                reply 200 "$(jq -cn --arg id "$standing" \
                    '{status:"success", result:{id:$id, inserted:false}}')"
                exit 0
            fi
        fi
        if [[ "$type" == notes ]]; then
            m=$(jq -r '.data.model // ""' "$body" 2>/dev/null)
            resolved=$(jq -r --arg m "$m" '.[] | select(.name == $m or .id == $m) | .name' \
                <<< "$models" | head -1)
            if [[ -z "$resolved" ]]; then
                send_fail 400 "Unknown value for reference field :notes :model: ${m}"
                exit 0
            fi
        fi
        n=$(cat "$dir/seq" 2>/dev/null || echo 0)
        [[ "$n" =~ ^[0-9]+$ ]] || n=0
        n=$((n + 1))
        echo "$n" > "$dir/seq"
        id=$(printf '00000000-0000-4000-8000-%012d' "$n")
        if [[ "$type" == models ]]; then
            models=$(jq -c --arg id "$id" --arg user "$user" \
                              --argjson data "$(jq -c '.data' "$body")" \
                              --argjson roles "$(jq -c '.roles // []' "$body")" '
                . + [{id:$id, name:$data.name, user:$user,
                      description:($data.description // null),
                      "app-url":($data["app-url"] // null), model:$data.model,
                      canonical:($data.canonical // false), roles:$roles, update:true}]' \
                <<< "$models")
            save_models
        else
            notes=$(jq -c --arg id "$id" --arg user "$user" --arg model "$resolved" \
                             --argjson data "$(jq -c '.data' "$body")" \
                             --argjson roles "$(jq -c '.roles // []' "$body")" '
                . + [{id:$id, title:$data.title, model:$model, user:$user,
                      "noted-at":"2026-12-28T00:00:00Z", tags:($data.tags // []),
                      summary:($data.summary // null), body:($data.body // null),
                      roles:$roles, update:true}]' \
                <<< "$notes")
            save_notes
        fi
        reply 200 "$(jq -cn --arg id "$id" '{status:"success", result:{id:$id, inserted:true}}')"
        exit 0 ;;

    "POST /api/update")
        # An unknown key is a 400, and so is a row whose update flag is
        # false; fail-update answers 500. Otherwise the row's keys are
        # replaced and the id is returned.
        log_write
        if [[ -f "$dir/fail-update" ]]; then
            send_fail 500 "simulated failure on /api/update"
            exit 0
        fi
        type=$(jq -r '.type // ""' "$body" 2>/dev/null)
        if [[ "$type" != models ]]; then
            send_fail 404 "no such type"
            exit 0
        fi
        known=" name description app-url model images tags rating roles "
        [[ "$has_canon" == true ]] && known+=" canonical "
        if [[ "$(jq -r 'if .data == null then "" else (.data | type) end' "$body" 2>/dev/null)" != object ]]; then
            send_fail 400 "no data object"
            exit 0
        fi
        for k in $(jq -r '.data | keys[]' "$body" 2>/dev/null); do
            if [[ "$known" != *" $k "* ]]; then
                send_fail 400 "Unknown field key ${k} for type ${type}"
                exit 0
            fi
        done
        id=$(jq -r '.filters // ""' "$body" 2>/dev/null)
        idx=$(jq -c --arg id "$id" 'to_entries[] | select(.value.id == $id) | .key' \
            <<< "$models" | head -1)
        if [[ -z "$idx" ]]; then
            send_fail 400 "no such row"
            exit 0
        fi
        if [[ "$(jq -r --argjson i "$idx" '.[$i].update // false' <<< "$models")" != true ]]; then
            send_fail 400 "User does not have update permission for this row"
            exit 0
        fi
        models=$(jq -c --argjson i "$idx" --argjson data "$(jq -c '.data' "$body")" \
            '.[$i] += $data' <<< "$models")
        save_models
        reply 200 "$(jq -cn --arg id "$id" '{status:"success", result:$id}')"
        exit 0 ;;

    *)
        log_get "$q_type"
        send_fail 404 "no such endpoint"
        exit 0 ;;
esac
