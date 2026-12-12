---
description: "Use the eval-in-data-ui function to evaluate Common Lisp forms against a running Data UI SBCL REPL via Slime. Only available when working in the data-ui project. From a shell harness, first find the Emacs instance that holds the Slime connection (~/r/elisp/ai/agents/emacs-instances --slime) and address it with emacsclient -s: a bare emacsclient lands in a different Emacs instance and reports Not connected while Slime is fine. Not the route in an item's clone (a backlog item's checkout under /data/driver, where scripts/data-ui item which exits 0): there run ~/r/backlog-driver/data-ui-eval from the clone — the same three strings, as one JSON object, in the item's own image."
name: eval-in-data-ui
---

You have access to an Elisp function called `eval-in-data-ui` that evaluates Common Lisp forms in the context of a running Data UI instance.

**Where the session is decides the route.** Run `scripts/data-ui item which` in the working directory first. Exit 0: the session is in an item's clone — a backlog item's checkout under `/data/driver/`, with an image of its own — and this function is not the route there. It takes no image as an argument: it evaluates in the connection Slime uses for the buffer it is called from — that buffer's own where Slime tied it to one, and otherwise the Emacs's default connection, which is the development image's unless a person attached that Emacs to the item's. Evaluate with `~/r/backlog-driver/data-ui-eval '<form>'` instead, run from the clone: the same three strings as one JSON object (`{"output":"…","values":"…","error":null}`), in the item's own image, and refused in any other (data-ui's `AGENT.md` → *Working in an item's clone*). Exit 1: the development checkout or another; read on.

**Function signature:** `(eval-in-data-ui FORM &optional TIMEOUT)` where FORM is a string containing a Common Lisp expression and TIMEOUT is an optional maximum wait in seconds (default 60 — the code's `(or timeout 60)`; this line said 10 until 2026-12-02).

**Return format:** Returns a list of three strings: `(OUTPUT VALUES-STRING ERROR-STRING)`.

- On success: `("printed-output" "values" nil)` — OUTPUT captures anything written to `*standard-output*`, VALUES is the `prin1`-ed return value(s), ERROR is `nil`.
- On error: `("" "" "TYPE: message")` — the error is returned as a string, never propagated to the Swank debugger.
- On timeout: `("" "" "TIMEOUT after N seconds")`.
- On connection failure: `("" "" "CONNECTION ERROR: ...")`.

**Requirements:**
- A `*slime-repl sbcl*` buffer must exist and be connected to the Data UI instance — in the Emacs instance you actually address (see the shell fallback below: several Emacs instances run on this machine, and only one of them holds that buffer).
- The function evaluates in the `:data-ui` package, so package-local nicknames (e.g., `a:` for the rbac library) are available.
- On first call after connecting, `eval-safely` is auto-installed on the Lisp side (lazy initialization with fallback).

**Example usage:**
```elisp
(eval-in-data-ui "(+ 1 2)")
;; => ("" "3" nil)

(eval-in-data-ui "(format t \"hello\")")
;; => ("hello" "NIL" nil)

(eval-in-data-ui "(a:list-role-names *rbac*)")
;; => ("" "(\"admin\" \"admin:exclusive\" ...)" nil)

(eval-in-data-ui "(error \"test\")")
;; => ("" "" "SIMPLE-ERROR: test")

(eval-in-data-ui "(sleep 100)" 2)
;; => ("" "" "TIMEOUT after 2 seconds")
```

**Limitations:**
- This function only works when a Slime REPL to the Data UI SBCL instance is active.
- Prefer read-only inspection; use caution with state-mutating forms.
- Lisp source outside `web/` must not be modified without explicit human permission.
- Catastrophic conditions (heap exhaustion, memory faults, segfaults) cannot be caught and will break the connection.

When the user asks you to inspect Data UI runtime state, model contents, RBAC configuration, or backend behavior, use this function. How you invoke it depends on your harness — check which tools you actually have:

- **If your harness provides an `Eval` tool** (Emacs/gptel sessions): call `(eval-in-data-ui "...")` with it directly.
- **If you have a shell but no `Eval` tool** (OpenCode and other CLI harnesses): the user's Emacs runs on this same machine with the live Slime connection, so call the same function through the shell — same return format, same three-string list. **Find that Emacs instance first.** Several Emacs instances run on this machine, and a bare `emacsclient` lands in whichever owns the default socket — often an instance with no Slime connection, whose answer `("" "" "CONNECTION ERROR: (error \"Not connected.\")")` describes that instance, not the image. Resolve the instance, then address it by socket:

```
SOCK=$(~/r/elisp/ai/agents/emacs-instances --slime) && emacsclient -s "$SOCK" -e '(eval-in-data-ui "(+ 2 2)")'
;; => ("" "4" nil)
```

When using the shell fallback: single-quote the Elisp form for the shell and backslash-escape any double quotes inside it; if the form itself contains a single quote, use a heredoc (`emacsclient -s "$SOCK" -e "$(cat <<'EOF' ... EOF)"`) rather than fighting shell quoting. Never pass `-a` / `--alternate-editor`, and never leave `ALTERNATE_EDITOR` set to the empty string — either would start a fresh daemon lacking the Slime connection and `dc-ai.el`. If no instance holds a Slime connection, or emacsclient reports no socket or no server, tell the user; do not try to start Emacs or Slime yourself.

`--slime` exits 1 when no instance holds a live Slime connection (the image is down, or Slime is not connected) and 2 when several do — narrow with `--port <Swank port>` (`4010` for the unnamed dev `repl`). Each shell command is a fresh shell, so resolve once, note the socket path, and pass it explicitly afterwards (`emacsclient -s <socket> -e ...`); the socket's name is not stable across Emacs restarts, so resolve again next session.

**Which image a call reaches.** The function calls `slime-eval`, and SLIME v2.32 dispatches the request on `slime-connection`: the connection of the buffer the call is made from where SLIME tied that buffer to one — its REPL, a debugger, an inspector buffer — and otherwise the Emacs's default connection, which is the one made or attached last. One Emacs with one connection needs no care. Where several may be connected — an item's app has a Swank of its own, on the `SWANK_PORT` of `scripts/data-ui item status`, and `M-x slime-connect 127.0.0.1 <port>` attaches to it as a passenger — the first form through that Emacs is the identity form, `(namestring (truename data-ui::*package-root*))`, evaluated where the session's calls are made: its value names the checkout the image loaded, and it must be the one the session works in. `--slime --port N` finds the Emacs that holds a connection to port N; it does not say that connection is the default. When the default connection closes, SLIME asks in that Emacs which one to use next while another stands, so a call made then from a buffer SLIME tied to no connection waits on a person.
