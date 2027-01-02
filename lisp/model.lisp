(in-package :data-ui)

(defparameter *top-level-settings* nil)

(defparameter *fqdn-regex*
  (format nil "~a~a"
    "^(?:[a-zA-Z0-9](?:[a-zA-Z0-9-]{0,61}[a-zA-Z0-9])?\\.)+"
    "[a-zA-Z]{2,}$"))

(defparameter *user-name-regex*
  "^[a-z][a-z0-9-]*[a-z0-9]$")

(defun domain-stg-from-domain (domain)
  ":private: Derive the staging FQDN from DOMAIN by suffixing -stg onto the first
DNS label (todo.x.com -> todo-stg.x.com). Assumes DOMAIN already passed the
:domain validation; no re-check here."
  (let ((first (subseq domain 0 (position #\. domain)))
        (rest (subseq domain (position #\. domain))))
    (concatenate 'string first "-stg" rest)))

(defparameter *top-level-keys*
  '(:title :publisher :name :version :domain :domain-stg :repl
    :guest-allowed :guest-auto :api-roles :landing-page :new-roles
    :usage))

(defun parse-number (s)
  ":private: Parses S into a number. Returns the number upon success, or NIL if
the string is not a valid number. If S is is already a number, this function
returns S. If S is not a string or a number, this function returns NIL."
  (cond
    ((numberp s) s)
    ((stringp s)
      (let ((s (re:regex-replace "^\\+" (u:trim s) "")))
        (when (and
                (string s)
                (> (length s) 0)
                (re:scan "^-?\\d*(\\.\\d+)?$" s))
          (let ((num (handler-case
                       (read-from-string s)
                       (error () nil))))
            (when (numberp num) num)))))
    (t nil)))

(defun is-integer (s)
  (integerp (parse-number s)))

(defun general-type (type-key field-key)
  (let ((field-type-key (u:tree-get *compiled-model*
                          type-key :fields field-key :type)))
    (u:tree-get *field-types* field-type-key :general)))

(defun valid-value-string (value)
  (or (null value) (stringp value)))

(defun sql-type (type-key field-key field-type-key)
  (or (u:tree-get *field-types* field-type-key :sql)
    (error "Unsupported field type key ~s for field ~s ~s."
      field-type-key type-key field-key)))

(defun validation-error-string (type-key field-key value message)
  (let ((type (u:singular (format nil "~(~a~)" type-key)))
         (field (format nil "~(~a~)" field-key))
         ;; A credential field's value is never echoed, not even the
         ;; twenty characters: the message is the client's 400 and the
         ;; validation error's text, and both reach the log — the report
         ;; funnel redacts the plist, not a value inside a message.
         (short-value (and (not (credential-field-p type-key field-key))
                          (stringp value)
                          (if (> (length value) 20)
                            (format nil "~a..." (subseq value 0 20))
                            value))))
    (format nil "~a ~a~a~a"
      type
      field
      (if (not (zerop (length short-value)))
        (format nil " ~s " short-value)
        " ")
      message)))

(defun v-required (type-key field-key value user)
  (declare (ignore user))
  (let ((valid (case (general-type type-key field-key)
                 (:text (and (not (null value)) (not (equal value ""))))
                 (:number (not (null value)))
                 (:list (not (zerop (length value)))))))
    (unless valid
      (validation-error-string type-key field-key value "is required."))))

(defun v-options (type-key field-key value user)
  (declare (ignore user))
  (let ((options (u:tree-get *compiled-model*
                   type-key :fields field-key :ui :options)))
    (when (and options value (not (equal value :null)))
      (unless (member value options :test #'equal)
        (validation-error-string
          type-key field-key value
          (format nil "must be one of: ~{~a~^, ~}." options))))))

(defun v-type (type-key field-key value user)
  (declare (ignore user))
  (let* ((field-def (u:tree-get *compiled-model* type-key :fields field-key))
          (not-null (getf field-def :not-null)))
    (cond
      ((and (or (null value) (equal value :null)) (not not-null))
        nil)
      ;; :generate-uuid is a reserved default on :uuid fields (same shape as the
      ;; base-model :id default); runtime values are always real UUID strings,
      ;; but full-data fills the reserved keyword before validation runs, so
      ;; exempt it here.
      ((and (equal value :generate-uuid)
         (equal (u:tree-get *compiled-model* type-key :fields
                  field-key :type) :uuid))
        nil)
      ;; :now is the same kind of reserved default, on :timestamp fields;
      ;; runtime values are always timestamp strings, but full-data fills
      ;; the reserved keyword before validation runs, so exempt it here.
      ((and (equal value :now)
         (equal (getf field-def :type) :timestamp))
        nil)
      (t
        (let* ((field-type-key (u:tree-get *compiled-model*
                                 type-key :fields field-key :type))
                (valid (case field-type-key
                         (:text (valid-value-string value))
                         (:password (valid-value-string value))
                         (:real (parse-number value))
                         (:integer (is-integer value))
                         (:boolean (member (u:make-keyword value) '(:true :false)))
                         (:uuid (re:scan *uuid-regex* value))
                         (:timestamp (re:scan *timestamp-regex* value))
                         (:list (and (listp value)
                                  (every #'valid-value-string value)))
                         (otherwise nil))))
          (unless valid
            (validation-error-string
              type-key field-key value
              (format nil "must be a valid ~s." field-type-key))))))))
(defun v-user-name (type-key field-key value user)
  ":public: Validation hook behind the :user-name validation. Stricter than the
rbac library's a:valid-user-name-p (which still gates login): lowercase letters,
digits, and dashes; must start with a letter, end with a letter or digit, and
respect the rbac length cap."
  (declare (ignore user))
  (unless (and (stringp value)
            (<= (length value) (a:user-name-length-max *rbac*))
            (re:scan *user-name-regex* value))
    (validation-error-string
      type-key field-key value
      (concatenate 'string
        "must start with a letter, end with a letter or digit, "
        "and contain only lowercase letters, digits, and dashes."))))

(defun v-password (type-key field-key value user)
  (declare (ignore user))
  (unless (a:valid-password-p *rbac* value)
    (validation-error-string
      type-key field-key value "is not a valid password.")))

(defun v-email (type-key field-key value user)
  (declare (ignore user))
  (unless (a:valid-email-p *rbac* value)
    (validation-error-string
      type-key field-key value "is not a valid email address.")))

(defun v-time-zone (type-key field-key value user)
  ":public: Validation hook behind the :time-zone validation (the
  :settings :time-zone field). nil, :null and a blank string are UTC and
  pass; anything else must name a zone the core resolver answers
  (time-zone, lisp/time-zone.lisp) — an IANA name such as
  \"America/Los_Angeles\". An abbreviation (\"PST\"), an offset
  (\"-08:00\") and an unknown name fail. The resolver answers NIL rather
  than signaling while no zone repository is loaded, so such a name
  fails validation here instead of turning the settings write into a
  500; \"UTC\" and blank still pass without a repository."
  (declare (ignore user))
  (unless (or (blank-time-zone-p value) (time-zone-name-p value))
    (validation-error-string
      type-key field-key value
      "is not a known IANA time zone name (such as America/Los_Angeles).")))

(defun v-exists (type-key field-key value user)
  (let ((table (u:tree-get *compiled-model* type-key :fields field-key
                 :source :table))
         (field (u:tree-get *compiled-model* type-key :fields field-key
                  :source :column)))
    (unless (resource-exists-p table field value user)
      (validation-error-string
        table field value "not found."))))

(defun v-join-items-exist (type-key field-key value user)
  (loop for v in value
    when (v-exists type-key field-key v user)
    collect v into missing
    finally
    (return
      (when missing
        (validation-error-string
          type-key field-key nil
          (format nil "not found: ~{~a~^, ~}" missing))))))

(defun rbac-add-user (type-key data user &key roles)
  (declare (ignore type-key))
  (let ((all-roles (add-to-list roles "settings")))
    ;; FR-11 belt: guards non-REST callers (be-insert-internal, e.g.
    ;; the add-user-setting-rows hook) that reach rbac-add-user
    ;; directly; the REST create path is closed upstream by
    ;; be-insert's holder check (valid-user-roles, admin exempt).
    ;; Existing roles are the *new* user's memberships — nil for a
    ;; user that doesn't exist yet — so every submitted role counts
    ;; as an add.
    (valid-admin-only-user-roles user all-roles
      (a:list-user-role-names *rbac* (getf data :name)))
    (pl:pdebug :in "rbac-add-user" :user user
      :roles roles :all-roles all-roles)
    (a:add-user *rbac*
      (getf data :name)
      (getf data :email "no-email")
      (getf data :password)
      :roles all-roles)))

(defun rbac-remove-user (type-key data user)
  (declare (ignore type-key user))
  (a:remove-user *rbac* (getf data :name)))

(defun rbac-add-role (type-key data user &key roles)
  (declare (ignore type-key user roles))
  (let ((name (getf data :name))
         (permissions (getf data :permissions)))
    (if permissions
      (a:add-role *rbac* name :permissions permissions)
      (a:add-role *rbac* name))))

(defun rbac-remove-role (type-key data user)
  (declare (ignore type-key user))
  (a:remove-role *rbac* (getf data :name)))

(defun rbac-add-permission (type-key data user &key roles)
  (declare (ignore type-key user roles))
  (a:add-permission *rbac* (getf data :name)))

(defun rbac-remove-permission (type-key data user)
  (declare (ignore type-key user))
  (a:remove-permission *rbac* (getf data :name)))

(defun build-default-setting-plist (type-key username type-def)
  "Build an insert plist for a user-setting row. Populates :user and any field
with :default-from :user."
  (declare (ignore type-key))
  (let ((fields (getf type-def :fields))
         (plist (list :user username)))
    (loop for fk in fields by #'cddr
      for fd = (getf fields fk)
      when (eq (getf fd :default-from) :user)
      do (setf (getf plist fk) username))
    plist))

(defun add-user-setting-rows (type-key data user &key id roles record)
  "Generic post-create hook: insert a default row for every :user-setting t type
in the compiled model."
  (declare (ignore type-key id roles record))
  (let ((username (getf data :name)))
    (pl:pdebug :in "add-user-setting-rows"
      :username username)
    (loop for type-key in *compiled-model* by #'cddr
      for type-def = (getf *compiled-model* type-key)
      when (getf type-def :user-setting)
      do (be-insert-internal type-key
           (build-default-setting-plist type-key username type-def)
           user))))

(defun remove-user-setting-rows (type-key data user &key id roles record)
  "Generic pre-delete hook: remove the user's row from every :user-setting t
type."
  (declare (ignore type-key data user id roles))
  (let ((username (getf record :name)))
    (pl:pdebug :in "remove-user-setting-rows"
      :username username)
    (loop for type-key in *compiled-model* by #'cddr
      for type-def = (getf *compiled-model* type-key)
      when (getf type-def :user-setting)
      do (let ((row-id (be-value-id type-key :user username "admin")))
           (when row-id
             (delete-by-id type-key row-id))))))

(defparameter *styling-slots*
  '("banner" "footer" "heading" "stylesheet")
  ":private: The frozen :styling slot vocabulary. The compiled
:ui (:options ...) of the :styling :name field (v-options
rejects any :name not among these); every reader (styling-slot
call sites) asks for one of these names. The first three hold
restricted HTML (sanitize-styling-html); `stylesheet` holds CSS in
the restricted grammar of lisp/stylesheet.lisp. Adding a slot is
one entry here, one reader call site, one doc line.")

(defparameter *styling-page-description*
  (format nil "~{~a~^~%~}"
    (list
      "## Overview"
      (format nil
        "Appearance slots for the whole app: each row picks a slot ~
         and holds its HTML: `banner` replaces the header title on ~
         every page, `footer` renders at the bottom, `heading` is a ~
         single styled span whose style rides every heading: the ~
         page body and the record View form in the app, and the ~
         `<h1>` of the public pages. Values are restricted HTML, ~
         sanitized on save and capped at 4096 characters; anything ~
         outside the grammar below is stripped automatically.")
      (format nil
        "- Tags: `a` `img` `span` `strong` `em` `code` `small` `sup` ~
         `sub` `br` `p` `div` `center` `hr` `ul` `ol` `li`, all ~
         take `style` and `class` except `br` (none); `a` adds ~
         `href` and `title`, `img` adds `src` `alt` `title` ~
         `width` `height`")
      (format nil
        "- Links: `href` must be an `https://…` URL, a clean ~
         `mailto:` address (one `@`), a clean `tel:` number (`+`, ~
         digits, and `- . ( )`), or start with `/p/`; `img ~
         src` must be an uploaded image's `/p/files/<type>/…` URL")
      (format nil
        "- Style: safe properties only: colors, font `size` / ~
         `weight` / `style` / `family` / `decoration`, ~
         `text-align`, `vertical-align`, margins, padding, ~
         `width` / `height` / `max-*`, `border`, `border-radius`, ~
         `display`, `gap`, `align-items`, `line-height`, ~
         `letter-spacing`. Values carrying `url(...)` are dropped")
      (format nil
        "- Everything else is removed on save: scripts and form ~
         elements with their content, other unknown tags down to ~
         their text (headings included)")
      ""
      (format nil
        "Each slot also has a **Notes** field: a Markdown note on the ~
         row's Edit form that the app never reads. Use it for whatever ~
         helps the person editing the slot.")
      ""
      "## Examples"
      ""
      "### banner"
      ""
      "```"
      "<a href=\"https://backlog.demo.data-ui.com\"><img src=\"/p/files/files/data-ui-backlog-logo.png\" style=\"max-height: 1.8em; height: 1.8em; width: auto\"></a>"
      "```"
      ""
      "### footer"
      ""
      "```"
      "<center>Donnie Cameron ･ <small><a href=\"https://data-ui.com\">Data UI</a></small> ･ <small><a href=\"https://modelbank.demo.data-ui.com\">Model Bank</a></small> ･ <small><a href=\"mailto:donnie@data-ui.com\">donnie@data-ui.com</a></small> ･ Manteca, CA</center>"
      "```"
      ""
      "## The `stylesheet` slot"
      ""
      (format nil
        "The fourth slot holds **CSS, not HTML**: one stylesheet for ~
         the whole signed-in app, delivered with `/api/info` and ~
         installed by the app itself — no redeploy. A value is saved ~
         exactly as typed, or rejected whole with a line and a ~
         column. The grammar, the stable selectors it can target ~
         (`body[data-dui-guest]`, `body[data-dui-type]`, ~
         `body[data-dui-view]`, `.dui-html .lp-*`), a worked example ~
         and the recovery steps are in `docs/styling.md`.")
      (format nil
        "- **Who may write it:** saving, changing, or renaming a row ~
         into or out of this slot needs the `styling` role's ~
         *create* permission on Styling (`:type-roles`), beside ~
         update on the row — a broad row grant alone cannot publish ~
         CSS. The other slots' writers need no Styling permission.")
      (format nil
        "- **What it may do:** rules (`selector { property: value; ~
         }`), `@media` blocks nested to three, `var(--lp-*)` custom ~
         properties, `calc()`, `min()`, `max()`, `clamp()`, the ~
         colour and gradient functions, `repeat()`, `minmax()` and ~
         `fit-content()`. No `position`, offsets, `z-index`, ~
         `transform`, `opacity`, `visibility`, `pointer-events`, ~
         `cursor`, `filter`, `animation`, `transition` or ~
         `content`; no `url()` or any other loading function, no ~
         `@import`, `@font-face` or other at-rule, no escapes, no ~
         `<`.")
      (format nil
        "- **If it hides the app:** open `/?nostyle=1` in the tab — ~
         the stylesheet is skipped and a notice shows — repair or ~
         clear the slot in Admin → Styling, then open `/?nostyle=0`.")
      ""
      "```css"
      "body[data-dui-landing=\"true\"][data-dui-view=\"page\"] .dui-html .lp-hero {"
      "  display: grid;"
      "  grid-template-columns: repeat(2, minmax(0, 1fr));"
      "  gap: 2rem;"
      "}"
      "```"))
  ":private: The :page-description the built-in :styling type
carries, rendered collapsed on the styling list page. Two
sections: `## Overview` — what the page does, the Notes field,
and the value grammar — and `## Examples`, a fenced HTML
example for `banner` and one for `footer`; `heading` has no
example yet. The overview is derived from *styling-policy*
in lisp/public-pages.lisp: tags, attributes, CSS properties,
and the URL / length rules (styling-href-ok / styling-src-ok /
+styling-max-length+). Manual sync: widen the policy and this
string together; the styling tests probe every policy tag into
this string (the styling-tag-action docstring carries the same
burden), and each example must come back unchanged from
sanitize-styling-html — the block shows an example as a save
stores it. A third section, `## The stylesheet slot`, ends the
string with a `css` fenced block — last, because the test helper
reads bare-fence blocks as HTML examples — that valid-stylesheet
accepts.")

(defparameter *styling-stylesheet-slot* "stylesheet"
  ":private: The one :styling slot that holds CSS rather than HTML
(the name sanitize-styling-value routes on).")

(defun styling-effective-name (data record)
  ":private: The slot a :styling write lands in: the request's :name,
else the stored row's (full-data fills an absent one from the
record, but a hand-built plist may leave it out)."
  (or (getf data :name) (getf record :name)))

(defun styling-write-touches-stylesheet-p (data record)
  ":private: T when a :styling write touches the stylesheet slot:
creating a row in it (no RECORD), renaming a row into or out of
it, or changing the value of a row already in it. An update whose
effective slot and value are those already stored touches nothing —
the UPDATE rewrites stored bytes."
  (let* ((name (styling-effective-name data record))
         (stored-name (getf record :name))
         (slot *styling-stylesheet-slot*))
    (cond
      ((null record) (string= name slot))
      ((not (string= (or stored-name "") (or name "")))
        (or (string= stored-name slot) (string= name slot)))
      ((string= name slot)
        (not (equal (getf data :value) (getf record :value))))
      (t nil))))

(defun sanitize-styling-value (type-key data user &key id roles record)
  ":private: :pre-create / :pre-update hook on the built-in :styling
type. The three HTML slots: rewrites :value through
sanitize-styling-html so the stored string is already clean, and
every reader emits it verbatim. The `stylesheet` slot: the value is
CSS and is kept exactly as typed — a non-blank one must pass
valid-stylesheet (a validation error naming line, column and
reason fails the write) — and any write that touches the slot (a
new row, a changed value, a rename into or out of it) also needs
create on the :styling type resource (valid-user-permissions): row
access alone does not publish CSS (docs/roles.md). The slot is the
effective one — the request's :name, else the stored row's. A nil
or :null value (the absent spelling full-data injects) passes
through untouched, and a blank stylesheet is a legal clear."
  (declare (ignore type-key id roles))
  (let* ((name (styling-effective-name data record))
         (value (getf data :value))
         (stylesheet-p (string= name *styling-stylesheet-slot*)))
    (when (styling-write-touches-stylesheet-p data record)
      (valid-user-permissions user :styling "create"))
    (cond
      ((not (stringp value)) nil)
      (stylesheet-p
        (unless (zerop (length (string-trim '(#\Space #\Tab #\Newline
                                              #\Return)
                                          value)))
          (valid-stylesheet value))
        nil)
      (t (list :value (sanitize-styling-html value))))))

(defun stamp-saved-view-owner (type-key data user &key id roles record)
  ":private: :pre-create / :pre-update hook on the built-in
:saved-views type. A saved view belongs to one user: on create
the owner is the acting user, on update it is the record's
existing owner, whoever acts (admin repairing a row does not
take it over). A client-supplied :user is overwritten either
way: full-data keeps a :user key present in DATA, and
:autofill :user fills only an absent one."
  (declare (ignore type-key data id roles))
  (list :user (if record (getf record :user) user)))

;; ---------------------------------------------------------------------------
;; Hook Registry
;;
;; A curated registry of named hooks (validations, lifecycle, and actions).
;; 
;; Each entry stores: name (keyword), kind (:validation | :lifecycle | :action),
;; a parameter schema (plist of keyword → type), and a factory function that
;; accepts the resolved parameters and returns a contract-conforming function.
;;
;; Validation contract: (lambda (type-key field-key value user)
;;                        → nil | error-string)
;; ---------------------------------------------------------------------------

(defparameter *hook-registry* (make-hash-table))

(defstruct hook-entry
  name kind parameters factory)

(defun register-hook (name kind parameters factory)
  "Register a hook named NAME (keyword) of KIND (:validation, :lifecycle, or
:action).  PARAMETERS is a plist specifying required keyword params and their
types, e.g. (:max integer), or NIL if the hook takes no parameters.  FACTORY is
a function that receives the resolved parameter values as keyword args and
returns a validation/lifecycle/action function."
  (check-type name keyword)
  (check-type kind (member :validation :lifecycle :action))
  (check-type parameters (or null list))
  (check-type factory (or function symbol))
  (setf (gethash name *hook-registry*)
    (make-hook-entry :name name
      :kind kind
      :parameters parameters
      :factory factory))
  name)

(defun get-hook (name)
  "Return the HOOK-ENTRY for NAME, or NIL if not registered."
  (check-type name keyword)
  (gethash name *hook-registry*))

(defun list-hook-names (&optional kind)
  "Return a list of registered hook names, optionally filtered by KIND."
  (loop for entry being the hash-value of *hook-registry*
    when (or (null kind) (eq (hook-entry-kind entry) kind))
    collect (hook-entry-name entry)))

(defun valid-hook-params (entry plist)
  "Validate PLIST against ENTRY's parameter schema.  Returns a plist of resolved
keyword/value pairs.  Signals an error on missing or wrong-type params."
  (let ((schema (hook-entry-parameters entry))
         (hook-name (hook-entry-name entry))
         (result nil))
    (loop for (key type) on schema by #'cddr
      for val = (getf plist key)
      unless val do
      (report-ve "valid-hook-params"
        "Hook ~a requires parameter ~a"
        ~hook-name ~key)
      do
      (case type
        (:integer
          (let ((n (cond
                     ((integerp val) val)
                     ((stringp val)
                       (ignore-errors
                         (parse-integer val :junk-allowed nil)))
                     (t nil))))
            (unless n
              (report-ve "valid-hook-params"
                "Hook ~a parameter ~a must be an integer, got ~a"
                ~hook-name ~key ~val))
            (setf (getf result key) n)))
        (:number
          (let ((n (parse-number val)))
            (unless n
              (report-ve "valid-hook-params"
                "Hook ~a parameter ~a must be a number, got ~a"
                ~hook-name ~key ~val))
            (setf (getf result key) n)))
        (:string
          (unless (stringp val)
            (report-ve "valid-hook-params"
              "Hook ~a parameter ~a must be a string, got ~a"
              ~hook-name ~key ~val))
          (setf (getf result key) val))
        (otherwise
          (setf (getf result key) val))))
    result))

(defun resolve-hook-form (form &key (kind :validation)
                           type-key field-key)
  "Resolve a single hook FORM into a contract-conforming function. FORM may be:

  - A keyword:  :required  → zero-arg registry lookup
  - A plist list: (:max-length :max 20) → parameterized registry lookup
  - A compiled function (internal base-model use only)

The registry is the sole hook surface form for model authors. TYPE-KEY and
FIELD-KEY are optional context used only for error messages.  Signals an error
for unknown hooks, wrong kind, or bad params."
  (flet ((ctx (fmt)
           (if (and type-key field-key)
             (format nil "~a for ~(~a/~a~): " fmt type-key field-key)
             (if type-key
               (format nil "~a for ~(~a~): " fmt type-key)
               (format nil "~a" fmt)))))
    (cond
      ;; Compiled function — internal base-model pass-through only
      ((functionp form)
        form)
      ;; Keyword alone: zero-arg registry entry
      ((keywordp form)
        (let ((entry (get-hook form)))
          (unless entry
            (report-e "resolve-hook-form"
              (ctx "Unknown hook: ~a")
              ~form))
          (let ((actual-kind (hook-entry-kind entry)))
            (unless (eq actual-kind kind)
              (report-e "resolve-hook-form"
                (ctx "Hook ~a is kind ~a, expected ~a")
                ~form ~actual-kind ~kind)))
          ;; Zero-arg: call factory with no params
          (funcall (hook-entry-factory entry))))
      ;; Plist list: (:hook-name :param value ...)
      ((and (consp form) (keywordp (car form)))
        (let* ((name (car form))
                (entry (get-hook name)))
          (unless entry
            (report-e "resolve-hook-form"
              (ctx "Unknown hook: ~a")
              ~name))
          (let ((actual-kind (hook-entry-kind entry)))
            (unless (eq actual-kind kind)
              (report-e "resolve-hook-form"
                (ctx "Hook ~a is kind ~a, expected ~a")
                ~name ~actual-kind ~kind)))
          (let ((params (valid-hook-params entry (cdr form))))
            (apply (hook-entry-factory entry) params))))
      (t
        (report-e "resolve-hook-form"
          (ctx "Invalid hook form: ~a")
          ~form)))))

(defun resolve-hook-list (forms &key (kind :validation)
                           type-key field-key)
  "Resolve a list of hook FORMS into a list of functions, preserving order.
TYPE-KEY and FIELD-KEY are optional context passed through to
resolve-hook-form for error messages."
  (loop for form in forms
    collect (resolve-hook-form form :kind kind
              :type-key type-key
              :field-key field-key)))

;; ---------------------------------------------------------------------------
;; Registry builtins — migrated from *validation-map*
;; ---------------------------------------------------------------------------

(register-hook :required :validation
  nil (lambda () #'v-required))
(register-hook :user-name :validation
  nil (lambda () #'v-user-name))
(register-hook :password :validation
  nil (lambda () #'v-password))
(register-hook :email :validation
  nil (lambda () #'v-email))
(register-hook :time-zone :validation
  nil (lambda () #'v-time-zone))
(register-hook :join-items-exist :validation
  nil (lambda () #'v-join-items-exist))
(register-hook :exists :validation
  nil (lambda () #'v-exists))

;;; :max-length — inclusive string length ≤ :max
(register-hook :max-length :validation
  '(:max :integer)
  (lambda (&key max)
    (lambda (type-key field-key value user)
      (declare (ignore user))
      ;; No-op on empty/nil (use :required for that)
      (when (and value (stringp value) (not (equal value "")))
        (when (> (length value) max)
          (validation-error-string type-key field-key value
            (format nil "must be at most ~d characters." max)))))))

;;; :in-range — inclusive numeric range, min ≤ value ≤ max
(register-hook :in-range :validation
  '(:min :integer :max :integer)
  (lambda (&key min max)
    (lambda (type-key field-key value user)
      (declare (ignore user))
      ;; No-op on empty/nil (use :required for that)
      (when (and value (not (equal value "")))
        (let ((num (parse-number value)))
          (cond
            ((null num)
              (validation-error-string type-key field-key value
                "must be a valid number."))
            ((or (< num min) (> num max))
              (validation-error-string type-key field-key value
                (format nil "must be between ~d and ~d." min max)))))))))

;; ---------------------------------------------------------------------------
;; :compose-string — lifecycle hook for server-side field composition
;; ---------------------------------------------------------------------------

(defun compose-string-placeholders (format)
  "Return a list of keyword placeholders found in FORMAT string. Placeholders
match :[a-z][-a-z0-9]* (colon followed by lowercase word)."
  (let ((matches nil))
    (cl-ppcre:do-scans (match-start match-end
                         reg-starts reg-ends
                         ":[a-z][-a-z0-9]*"
                         format)
      (declare (ignore reg-starts reg-ends))
      (push (u:make-keyword
              (subseq format (1+ match-start) match-end))
        matches))
    (nreverse matches)))

(defun compose-string-apply (format data)
  "Apply FORMAT template against DATA plist, returning the composed string.
Each :field-key placeholder is replaced with the stringified value
(or empty string if missing/nil). Whitespace runs are collapsed and
the result is trimmed."
  (let ((result format))
    ;; Replace each placeholder with its value
    (dolist (key (compose-string-placeholders format))
      (let ((val (getf data key)))
        (setf result
          (cl-ppcre:regex-replace-all
            (format nil ":~(~a~)" key)
            result
            (if (and val (not (eq val :null)))
              (string val)
              "")))))
    ;; Collapse whitespace runs and trim
    (u:trim
      (cl-ppcre:regex-replace-all "[ \\t]+" result " "))))

(defun valid-compose-placeholders (type-key format into model)
  "Validate that all placeholders in FORMAT name existing fields on TYPE-KEY,
and that INTO names an existing field. Signals report-e on failure."
  (let ((fields (u:plist-keys
                  (u:tree-get model type-key :fields))))
    (dolist (ph (compose-string-placeholders format))
      (unless (u:has fields ph)
        (report-e "valid-compose-placeholders"
          "Unknown placeholder ~s in :compose-string format for type ~s."
          ~ph ~type-key)))
    (unless (u:has fields into)
      (report-e "valid-compose-placeholders"
        ":compose-string :into ~s is not a field on type ~s."
        ~into ~type-key))))

(register-hook :compose-string :lifecycle
  '(:format :string :into :keyword)
  (lambda (&key format into)
    (lambda (type-key data user &key id roles record)
      (declare (ignore type-key user id roles record))
      (list into (compose-string-apply format data)))))

(defun strip-leading-lisp-comments (text)
  ":private: Removes any comment lines that may exist at the beginning of
TEXT. Returns a new string that is like TEXT, but without the comments at the
top. Note: this function retains comments in TEXT at are inside the lisp
code (or model code), removing only those that precede any Lisp."
  (loop with lines = (re:split "\\n" text)
    for line in lines
    for found = nil then (when clean-lines t)
    for clean-line = (u:trim line)
    when (or
           found
           (and
             (not (u:starts-with clean-line ";"))
             (not (zerop (length clean-line)))))
    collect line into clean-lines
    finally (return (format nil "~{~a~%~}" clean-lines))))

(defun validate-deploy-model-text (model-text)
  ":private: Validate model text for the deploy-model hook.
Returns (:ok model-plist) on success or (:error message) on failure. Skips
leading ;; comment lines and blank lines before checking for the quoted plist."
  (flet ((ok (model-plist) (list :ok model-plist))
          (err (msg) (list :error msg)))
    (unless (and model-text (stringp model-text)
              (> (length (string-trim " " model-text)) 0))
      (return-from validate-deploy-model-text (err "model text is empty")))
    ;; read-model-text validates the ORIGINAL text (length cap and line
    ;; numbers stay honest under a leading comment header), under a
    ;; closed lexical vocabulary — no reader macros, no deep nesting.
    ;; Its length cap fires before any content-based message below.
    (let ((result (handler-case
                    (list :ok (read-model-text model-text))
                    (validation-error (e)
                      (list :error (format nil "~a" e))))))
      (when (getf result :error)
        (return-from validate-deploy-model-text result))
      (let* ((model-plist (cadr (getf result :ok)))
             (stripped (u:trim (strip-leading-lisp-comments model-text))))
        (unless (plusp (length stripped))
          (return-from validate-deploy-model-text
            (err "model text contains only comments")))
        (unless (char= (char stripped 0) #\')
          (return-from validate-deploy-model-text
            (err "model text must be a quoted plist (leading ')")))
        (unless (and model-plist (u:plistp model-plist))
          (return-from validate-deploy-model-text
            (err "parse error in model text")))
        (let ((types (getf model-plist :types)))
          (unless types
            (return-from validate-deploy-model-text
              (err "model has no :types key")))
          (handler-case
            (progn (validate-model types)
              (ok model-plist))
            (error (e) (err (format nil "~a" e)))))))))

(defvar *deploy-model-token-generator* nil
  ":private: When non-nil, deploy-model-generate-token calls this function
instead of generating a random token. Used by tests to force collisions and
prove the exclusive-create retry.")

(defun deploy-model-generate-token ()
  ":private: A fresh incoming-file token matching [A-Za-z0-9_-]+ (16 chars from
a 64-symbol alphabet)."
  (if *deploy-model-token-generator*
    (funcall *deploy-model-token-generator*)
    (let ((*random-state* (make-random-state t))
          (alphabet "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_-"))
      (coerce (loop repeat 16 collect (char alphabet (random 64)))
              'string))))

(defun deploy-model-token-p (token)
  ":private: True when TOKEN matches [A-Za-z0-9_-]+ — the handoff path grammar
shared with scripts/data-ui's envelope."
  (and (stringp token)
       (plusp (length token))
       (every (lambda (c)
                (or (alphanumericp c)
                    (char= c #\-)
                    (char= c #\_)))
              token)))

(defun deploy-model-token-from-path (model-file)
  ":private: The token encoded in a models/local/deploy-incoming/<token>.lisp
relative path."
  (pathname-name (parse-namestring model-file)))

(defun deploy-model-incoming-dir (package-root)
  ":private: The per-checkout incoming directory for deploy handoffs."
  (merge-pathnames "models/local/deploy-incoming/" package-root))

(defun deploy-model-self-pid ()
  ":private: This process's PID from /proc/self/stat — Linux-only by design (the
registry's liveness rule reads /proc too) and free of any sb-posix dependency."
  (let ((line (with-open-file (in "/proc/self/stat")
                (read-line in))))
    (parse-integer (subseq line 0 (position #\Space line)))))

(defun deploy-model-write-file (model-text model-plist package-root)
  ":private: Write MODEL-TEXT verbatim (the exact text that passed
read-model-text — comments preserved, float spelling preserved; never a prin1 of
the plist) to a UNIQUE models/local/deploy-incoming/<token>.lisp by exclusive
create: a same-directory temp file opens with :if-exists nil so a collision
returns NIL instead of truncating, and the rename onto the final path happens
only when the final path is absent. On any collision, temp or final, a fresh
token is tried (about ten times), then the write signals.  No worker ever
mutates another's input. Returns the relative path (for the deploy script), the
model name, and the absolute path."
  (let* ((model-name (or (getf model-plist :name) "model"))
         (incoming-dir (deploy-model-incoming-dir package-root)))
    (ensure-directories-exist incoming-dir)
    (loop for attempt below 10
          for token = (deploy-model-generate-token)
          for rel = (format nil "models/local/deploy-incoming/~a.lisp" token)
          for tmp = (merge-pathnames (format nil ".~a.lisp.tmp" token)
                                     incoming-dir)
          for final = (merge-pathnames (format nil "~a.lisp" token)
                                       incoming-dir)
          for stream = (and (deploy-model-token-p token)
                            (not (probe-file final))
                            (open tmp :direction :output
                                  :if-exists nil
                                  :if-does-not-exist :create))
          when stream
            do (let ((stream stream))
                 (unwind-protect
                      (write-string model-text stream)
                   (close stream))
                 ;; A final path appearing between the probe and the
                 ;; rename means a concurrent writer won the token; the
                 ;; rename would clobber it, so retreat to a fresh token.
                 (cond ((probe-file final)
                        (delete-file tmp))
                       (t (rename-file tmp final)
                          (return-from deploy-model-write-file
                            (values rel model-name final))))))
    (error "deploy-model-write-file: could not claim a unique incoming file ~
after 10 attempts in ~a" incoming-dir)))

;;
;; The per-worker registry: <token>.registry beside <token>.lisp, holding
;; key=value lines with no quoting, comments, or blank lines, every key present,
;; in this order:
;;
;;   state token worker-pid child-pid path
;; 
;; state is pending (file written, not spawned), ready (child PID recorded), or
;; done (script exited). child-pid is '-' only when pending. Every write is a
;; same-directory temp file (.<token>.registry.tmp) plus rename. The record is
;; never in a Docker context (the context is a fresh git archive).
;;

(defun deploy-model-registry-contents (state token worker-pid child-pid path)
  (format nil "state=~a~%token=~a~%worker-pid=~a~%child-pid=~a~%path=~a~%"
          state token worker-pid child-pid path))

(defun deploy-model-registry-write (state token worker-pid child-pid path
                                 package-root)
  ":private: Atomically (temp + rename) write the complete registry record."
  (let* ((dir (deploy-model-incoming-dir package-root))
         (final (merge-pathnames (format nil "~a.registry" token) dir))
         (tmp (merge-pathnames (format nil ".~a.registry.tmp" token) dir)))
    (ensure-directories-exist dir)
    (with-open-file (out tmp :direction :output :if-exists :supersede)
      (write-string (deploy-model-registry-contents state token worker-pid
                                                     child-pid path)
                    out))
    (rename-file tmp final)))

(defun deploy-model-registry-create (token worker-pid path package-root)
  ":private: Create the record in state pending."
  (deploy-model-registry-write "pending" token worker-pid "-" path
                               package-root))

(defun deploy-model-registry-set-child (token child-pid package-root)
  ":private: Record the spawned script's PID; the state becomes ready."
  (multiple-value-bind (state worker _child _path ok reason)
      (parse-deploy-registry-record
       (merge-pathnames (format nil "~a.registry" token)
                        (deploy-model-incoming-dir package-root)))
    (declare (ignore _child _path))
    (unless (and ok (equal state "pending"))
      (error "deploy-model-registry-set-child: record for ~a is ~a (~a)"
             token (if ok state "unreadable") reason))
    (deploy-model-registry-write "ready" token worker child-pid
                                 (format nil
                                         "models/local/deploy-incoming/~a.lisp"
                                         token)
                                 package-root)))

(defun deploy-model-registry-done (token package-root)
  ":private: Ack completion: state done, keeping the recorded PIDs."
  (multiple-value-bind (state worker child _path ok reason)
      (parse-deploy-registry-record
       (merge-pathnames (format nil "~a.registry" token)
                        (deploy-model-incoming-dir package-root)))
    (declare (ignore _path))
    (unless (and ok (member state '("pending" "ready") :test #'equal))
      (error "deploy-model-registry-done: record for ~a is ~a (~a)"
             token (if ok state "unreadable") reason))
    (let ((child-pid (if (equal state "ready") child "-")))
      (deploy-model-registry-write "done" token worker child-pid
                                   (format nil
                                           "models/local/deploy-incoming/~a.lisp"
                                           token)
                                   package-root))))

(defun deploy-model-registry-remove (token package-root)
  ":private: Remove this worker's own record. ENOENT from a concurrent
reaper is tolerated (the record is provably done)."
  (handler-case
      (delete-file (merge-pathnames (format nil "~a.registry" token)
                                    (deploy-model-incoming-dir package-root)))
    (file-error ())))

(defun parse-deploy-registry-record (path)
  ":private: Strict parse of a <token>.registry record — the contract shared
with the shell scanner (staging modelbank-orphans) and tested for parity. Any
deviation makes the record UNRECOGNIZABLE: unknown, missing, or duplicate keys;
a bad state; a non-numeric worker-pid; child-pid '-' outside pending; a numeric
child-pid in pending; or a token/path mismatch.  Returns (values state
worker-pid child-pid path t) on success and (values nil nil nil nil reason) on
failure, where worker-pid is an integer, child-pid is an integer or NIL (pending
only), and path is the string from the record."
  (let ((token (pathname-name path)))
    (flet ((bail (reason)
             (return-from parse-deploy-registry-record
               (values nil nil nil nil nil reason))))
      (let ((lines nil)
            (reason nil))
        (handler-case
            (setf lines (uiop:read-file-lines path))
          (file-error (e) (setf reason (format nil "unreadable: ~a" e))))
        (when reason (bail reason))
        (unless (= (length lines) 5)
          (bail (format nil "expected 5 lines, got ~a" (length lines))))
        (let ((pairs
                (mapcar
                 (lambda (line)
                   (let ((pos (position #\= line)))
                     (if pos
                       (cons (subseq line 0 pos) (subseq line (1+ pos)))
                       nil)))
                 lines)))
          (unless (every #'identity pairs)
            (bail "a line has no '='"))
          (destructuring-bind (p1 p2 p3 p4 p5) pairs
            (unless (equal (car p1) "state")
              (bail "first key is not state"))
            (unless (equal (car p2) "token")
              (bail "second key is not token"))
            (unless (equal (car p3) "worker-pid")
              (bail "third key is not worker-pid"))
            (unless (equal (car p4) "child-pid")
              (bail "fourth key is not child-pid"))
            (unless (equal (car p5) "path")
              (bail "fifth key is not path"))
            (let ((state (cdr p1))
                  (token* (cdr p2))
                  (worker (cdr p3))
                  (child (cdr p4))
                  (path (cdr p5)))
              (unless (member state '("pending" "ready" "done")
                              :test #'equal)
                (bail (format nil "bad state '~a'" state)))
              (unless (and (deploy-model-token-p token*)
                           (equal token* token))
                (bail (format nil "bad token '~a'" token*)))
              (let ((worker-pid
                      (ignore-errors (parse-integer worker))))
                (unless (and worker-pid (plusp worker-pid))
                  (bail (format nil "bad worker-pid '~a'" worker)))
                (let ((child-pid
                        (if (equal child "-")
                          nil
                          (ignore-errors (parse-integer child)))))
                  (cond
                    ((equal state "pending")
                     (when child-pid
                       (bail (format nil
                                     "numeric child-pid '~a' in pending"
                                     child))))
                    ((null child-pid)
                     (bail (format nil
                                   "child-pid '~a' must be numeric outside ~
pending"
                                   child))))
                  (unless (equal path
                                 (format nil
                                         "models/local/deploy-incoming/~a.lisp"
                                         token*))
                    (bail (format nil
                                  "path '~a' does not match the token" path)))
                  (values state worker-pid child-pid path t))))))))))

(defun deploy-model-git-commit (model-path model-name repo-root)
  ":private: Stage and commit the model file so the tree is clean for deploy."
  (uiop:run-program (list "git" "add"
                      (namestring model-path))
    :input nil :directory repo-root)
  (uiop:run-program (list "git" "commit" "-m"
                      (format nil "Deploy ~a" model-name))
    :input nil :directory repo-root))

(defun deploy-model-run-script (package-root model-name model-file token)
  ":private: Run scripts/data-ui deploy <model-name> with MODEL_FILE pointing
at the UNIQUE incoming file (accepted as given; never reconstructed). Spawns
without waiting, records the child PID (registry: ready), then waits, and
returns (values stdout stderr exit-code). Never :output :stream pipes read after
exit: the script writes far more than the 64 KiB pipe buffer (--no-cache docker
build, compiler warnings, rollout output) and would block forever with the
status stuck at 'running' and the production lock held. stdout/stderr go to two
private temp files under (uiop:temporary-directory), created exclusively, then
slurped and deleted.  The environment contract is verbatim: :environment
replaces the whole environment with

(cons \"MODEL_FILE=...\" (sb-unix::posix-environ))

The private symbol is deliberate (it carries the Docker credentials); do not
'clean it up'. Does not signal on non-zero exit; the caller inspects exit-code
and stderr."
  (let* ((script-path (namestring
                        (merge-pathnames "scripts/data-ui" package-root)))
         (repo-root (namestring package-root))
         (tmp-dir (ensure-directories-exist
                    (merge-pathnames "data-ui/"
                                     (uiop:temporary-directory))))
         (out-stream nil) (err-stream nil)
         (out-path nil) (err-path nil))
    ;; Exclusive create: an open returns NIL on collision instead of
    ;; truncating another run's output.
    (loop for attempt below 10
          for suffix = (deploy-model-generate-token)
          for o = (open (merge-pathnames
                         (format nil "deploy-~a-out.txt" suffix) tmp-dir)
                        :direction :output
                        :if-exists nil :if-does-not-exist :create)
          do (let ((e (and o
                           (open (merge-pathnames
                                  (format nil "deploy-~a-err.txt" suffix)
                                  tmp-dir)
                                 :direction :output
                                 :if-exists nil :if-does-not-exist :create))))
               (cond
                 ((and o e)
                  (setf out-stream o err-stream e
                        out-path (pathname o) err-path (pathname e))
                  (return))
                 (o (close o)
                    (delete-file (pathname o)))
                 (e (close e)
                    (delete-file (pathname e)))))
          finally
             (unless out-stream
               (error "deploy-model-run-script: could not create private ~
temp output files in ~a" tmp-dir)))
    (unwind-protect
         (let ((proc
                 (uiop:launch-program
                   (list script-path "deploy" model-name)
                   :input nil
                   :output out-stream
                   :error-output err-stream
                   :directory repo-root
                   :environment (cons (format nil "MODEL_FILE=~a" model-file)
                                      (sb-unix::posix-environ)))))
           (deploy-model-registry-set-child token
             (uiop:process-info-pid proc) package-root)
           (let ((exit-code (uiop:wait-process proc)))
             (close out-stream)
             (close err-stream)
             (let ((stdout (handler-case
                             (uiop:read-file-string out-path)
                             (file-error () "")))
                   (stderr (handler-case
                             (uiop:read-file-string err-path)
                             (file-error () ""))))
               (values stdout stderr exit-code))))
      (handler-case (and out-stream (open-stream-p out-stream)
                         (close out-stream))
        (error ()))
      (handler-case (and err-stream (open-stream-p err-stream)
                         (close err-stream))
        (error ()))
      (handler-case (and out-path (delete-file out-path)) (error ()))
      (handler-case (and err-path (delete-file err-path)) (error ())))))

(defun deploy-model-find-secret-id (name)
  ":private: The :id of admin's :secrets row named NAME, or NIL when no such
row. All rows (:limit nil — the default 20 would page the lookup and hide a
match on page 2, re-creating the duplicate-row bug deploy-model-record-secret
upserts away). Same loop shape as admin-secret-value, returning the id instead
of the value."
  (loop
    with admin-secrets = (be-list :secrets "admin"
                          :form :update-form :limit nil)
    with records = (getf admin-secrets :records)
    for record in records
    when (equal (getf record :name) name)
    do (return (getf record :id))))

(defun deploy-model-record-secret (model-name model-domain user)
  ":private: After a successful deploy, read the generated admin password from
the deploy state directory and record it in the :secrets table so the user can
see it in the UI. Upsert by name: update the existing row in place when found
(preserving its resource uuid, role grants, and created-at), insert only when
absent."
  (handler-case
    (let ((admin-password (get-deployed-admin-password model-name)))
      (when admin-password
        (let* ((name (format nil "~a admin password" model-name))
                (data (list :value admin-password
                        :description (format nil "Admin password for ~a"
                                       (or model-domain model-name))))
                (id (deploy-model-find-secret-id name)))
          (if id
            (be-update :secrets id data user
              :roles (list "settings"))
            (be-insert :secrets (list* :name name data)
              user
              :roles (list "settings")))
          (pl:pinfo :in "deploy-model-record-secret"
            :model-name model-name
            :action (if id "updated" "inserted")
            :status "recorded"))))
    (error (e)
      (pl:perror :in "deploy-model-record-secret"
        :model-name model-name :error e
        :status "failed to record secret"))))

(defun deploy-model-tail (msg)
  ":private: Last 180 characters of MSG for the status column. The deploy script
dies at the END of its output — after compiler warnings and per-field noise — so
the head routinely hides the actual error."
  (subseq msg (max 0 (- (length msg) 180))))

(defun deploy-model-async (model-text model-plist set-status package-root
                           user)
  ":private: Worker body for the deploy-model hook. Writes the UNIQUE
incoming file (exclusive create; the text is the validated text verbatim),
creates its registry record (pending), runs the deploy script with
MODEL_FILE (recording the child PID as ready, then waiting), writes done,
removes its own incoming file, then its record — in that order, so a
reaper that observes done may finish the cleanup concurrently (ENOENT is
tolerated on both removals). Records the admin password in the :secrets
table and updates status. Wraps everything in a handler-case so errors
become 'failed: <message>' rather than silent thread death."
  (handler-case
    (multiple-value-bind (model-file model-name model-path)
        (deploy-model-write-file model-text model-plist package-root)
      (let ((token (deploy-model-token-from-path model-file)))
        (deploy-model-registry-create token (deploy-model-self-pid)
                                      model-file package-root)
        (multiple-value-bind (stdout stderr exit-code)
            (deploy-model-run-script package-root model-name model-file
                                     token)
          (declare (ignore stdout))
          (deploy-model-registry-done token package-root)
          (handler-case (delete-file model-path) (file-error ()))
          (deploy-model-registry-remove token package-root)
          (if (zerop exit-code)
            (progn
              (deploy-model-record-secret model-name
                (getf model-plist :domain) user)
              (funcall set-status "complete"))
            (let ((msg (format nil "deploy exited ~a: ~a"
                         exit-code
                         (string-trim '(#\Newline #\Space) stderr))))
              (pl:pinfo :in "deploy-model-async"
                :status "failed" :reason msg)
              (funcall set-status
                (format nil "failed: ~a" (deploy-model-tail msg))))))))
    (error (e)
      (let ((msg (format nil "~a" e)))
        (pl:pinfo :in "deploy-model-async"
          :status "failed" :reason msg)
        (funcall set-status
          (format nil "failed: ~a" (deploy-model-tail msg)))))))

;; :deploy-model — async deploy hook for Model Bank.
;;
;; Reads model text from a field (param :field), validates it in-process via
;; validate-model, then spawns a worker thread that writes the model to a
;; UNIQUE models/local/deploy-incoming/<token>.lisp (exclusive create) with
;; a <token>.registry record beside it, and shells out to scripts/data-ui
;; deploy with MODEL_FILE set (no git commit — VIP models stay out of
;; history). The outer deploy arm snapshots and validates the handoff,
;; installs its own candidate in the PRODUCTION checkout under the
;; production lock, and promotes it to models/local/<name>.lisp only after
;; both health gates; workers never write the stable copy.
;; Requires the "deployer" role (FR-7); the check precedes validation and
;; produces an immediate "failed: deployer role required" without spawning a
;; subprocess.
(register-hook :deploy-model :action
  '(:field :keyword)
  (lambda (&key field)
    (lambda (type-key field-key record user
              &key roles status-field set-status &allow-other-keys)
      (declare (ignore type-key field-key status-field))
      (block hook
        ;; Role check: must have deployer role (FR-7). Checked first, before
        ;; validate-deploy-model-text, mirroring :generate-model so a role
        ;; failure is a blanket deny regardless of the text.
        (unless (member "deployer" roles :test #'equal)
          (pl:pinfo :in "deploy-model"
            :status "failed" :reason "deployer role required")
          (return-from hook
            (list :status "failed"
              :message "deployer role required")))
        (let ((result (validate-deploy-model-text (getf record field))))
          (if (getf result :error)
            (progn
              (pl:pinfo :in "deploy-model"
                :status "failed" :reason (getf result :error))
              (list :status "failed" :message (getf result :error)))
            (let ((model-plist (getf result :ok)))
              (sb-thread:make-thread
                (lambda ()
                  (deploy-model-async
                    (getf record field) model-plist
                    set-status *package-root* user))
                :name "data-ui-deploy-model")
              (list :async t :message "Deploy started"))))))))

(defun valid-check-model-params (model type-key field-key action-form)
  ":private: Compile-time validation for :check-model :action forms, called
from compile-field's button branch beside valid-spawn-params, where TYPE-KEY
and the raw form are in hand (the registry factory never receives the type).
Checks that :field is a keyword naming an existing field on TYPE-KEY whose
:type is :text — a text column, or a text field with no column: the hook
reads the model text from it, as a string. Returns ACTION-FORM."
  (let* ((params (cdr action-form))
         (target (getf params :field))
         (fields (u:tree-get model type-key :fields))
         (field-def (getf fields target))
         ;; An omitted :type reads as :text here, as compile-field reads
         ;; it (the field validators reject such a field first).
         (field-type (or (getf field-def :type) :text)))
    (unless (keywordp target)
      (report-ve "valid-check-model-params"
        ":check-model requires :field to be a keyword naming the text ~
         field that holds the model text (button ~s of type ~s)."
        ~field-key ~type-key))
    (unless field-def
      (report-ve "valid-check-model-params"
        ":check-model :field ~s does not exist on type ~s (button ~s)."
        ~target ~type-key ~field-key))
    (unless (equal field-type :text)
      (report-ve "valid-check-model-params"
        ":check-model :field ~s on type ~s must be a :text field; it is ~s ~
         (button ~s)."
        ~target ~type-key ~field-type ~field-key))
    action-form))

;; :check-model — sync, roleless syntax check for Model Bank.
;;
;; The front half of :deploy-model with none of its consequences: the
;; text of FIELD (the model code) runs through validate-deploy-model-text
;; — the same validator Deploy and Generate call — in-process, and the
;; verdict is the whole result. No thread, no role, no write to the model
;; field, no deploy; be-action owns the companion status as for every
;; sync hook. Typed :data wins over the saved record: the browser posts
;; the textarea's unsaved text, so Check judges what the user is looking
;; at, and a caller that omits :data (or the field inside it) checks the
;; saved value instead. An explicit blank ("" or JSON null) is "model text
;; is empty" — never a silent check of the stale saved copy. The result
;; carries :keep-open t so the frontend keeps the edit form open with its
;; unsaved edits (be-action forwards it on a sync result).
;;
;; Validation boundary, shared with Deploy's pre-flight and Generate: the
;; closed-vocabulary read plus validate-model. Top-level settings and the
;; later compile stages (compile-model) are not run — a model that passes
;; Check can still fail a full deploy.
(register-hook :check-model :action
  '(:field :keyword)
  (lambda (&key field)
    ;; A bare-keyword action form (:action :check-model) skips
    ;; valid-hook-params, and the :keyword tag is pass-through (any
    ;; other type tag is, docs/hook-registry.md): the factory is the
    ;; last check that :field is a keyword. It cannot check the type's
    ;; fields — no type-key reaches the factory; valid-check-model-params
    ;; does, from compile-field.
    (unless (keywordp field)
      (report-ve "check-model-hook-factory"
        ":check-model requires :field to be a keyword naming the text ~
         field that holds the model text."))
    (lambda (type-key field-key record user
              &key data &allow-other-keys)
      (declare (ignore type-key field-key user))
      ;; The :missing sentinel tells an absent key from a present nil
      ;; (JSON null decodes to nil): only the absent key falls back to
      ;; the record.
      (let* ((supplied (if (and data (u:plistp data))
                           (getf data field :missing)
                           :missing))
             (model-text (if (eq supplied :missing)
                             (getf record field)
                             supplied))
             (result (validate-deploy-model-text model-text)))
        (if (getf result :error)
          (progn
            (pl:pinfo :in "check-model"
              :status "failed" :reason (getf result :error))
            (list :status "failed"
              :message (getf result :error)
              :keep-open t))
          (list :status "complete" :keep-open t))))))

(defvar *generate-model-llm-override* nil
  ":private: When non-nil, generate-model-llm-call calls this function instead
of making an HTTP request.  Used by tests.  Should be a lambda accepting a
description string and a prior-model string (possibly nil), returning
(:ok text) or (:error msg).")

(defun admin-secret-value (name)
  ":private: Return the :value string for admin's secret named NAME. Returns NIL
if not found."
  (loop 
    with admin-secrets = (be-list :secrets "admin" :form :update-form)
    with records = (getf admin-secrets :records)
    for record in records
    when (equal (getf record :name) name)
    do (return (getf record :value))))

(defun read-llm-config ()
  ":private: Load and parse the admin llm-config secret. Returns
(:ok config-plist) or (:error message). Requires keys :url, :model, :api-key.
Optional :temperature (default 0.3) and :max-tokens (default 16384)."
  (let* ((raw (u:trim (admin-secret-value "llm-config")))
          (wrapped (when (and raw (not (zerop (length raw))))
                     (if (u:starts-with raw "(")
                       raw
                       (format nil "(~a)" raw))))
          (parsed (when wrapped
                    (ignore-errors
                      (let ((*read-eval* nil))
                        (read-from-string wrapped)))))
          (is-plist (when parsed (u:plistp parsed)))
          (url (when is-plist (getf parsed :url)))
          (model (when is-plist (getf parsed :model)))
          (api-key (when is-plist (getf parsed :api-key)))
          (temperature (when is-plist (getf parsed :temperature 0.3)))
          (max-tokens (when is-plist (getf parsed :max-tokens 16384))))
    (cond
      ((not raw) '(:error "llm-config is not present"))
      ((not parsed) '(:error "llm-config is not a valid plist"))
      ((not url) '(:error "llm-config missing :url"))
      ((not model) '(:error "llm-config missing :model"))
      ((not api-key) '(:error "llm-config missing :api-key"))
      ((or (not (numberp temperature))
         (< temperature 0.0)
         (> temperature 1.9))
        `(:error ,(format nil "llm-config :temperature must be a floating ~
                               number between 0.0 and 1.9")))
      ((or (not (numberp max-tokens))
         (< max-tokens 1024)
         (> max-tokens 1000000))
        `(:error ,(format nil "llm-config :max-tokens must be number between ~
                               1024 and 1000000")))
      (t (list :ok (list :url url :model model :api-key api-key
                     :temperature temperature :max-tokens max-tokens))))))

(defun generate-model-user-message (description prior-model)
  ":private: Build the user message. Order matters — the description rides last, as the final signal:

1. The fixed instruction (return ONLY a quoted plist starting with ', no fences,
   no explanation).
2. When PRIOR-MODEL is non-blank, the previous model, framed as advisory: the
   description stays authoritative; reuse structure from the previous model where
   it still fits. Blank or absent PRIOR-MODEL omits the block (erase = fresh
   start).
3. The description, verbatim."
  (let ((prior
          (when (and prior-model
                  (plusp (length (u:trim prior-model))))
            (format nil "~
The previous version of this model appears below. Produce a new ~
complete model best satisfying the current description; reuse ~
structure from it where it still fits.~%~%~a~%~%"
              prior-model))))
    (format nil "~
Generate a Data UI model for this application description. Return ~
ONLY a quoted Common Lisp plist starting with ', no markdown fences, ~
no explanation.~%~a~a"
      (or prior "") description)))

(defun generate-model-build-request-json
  (model temperature max-tokens system-prompt user-message)
  ":private: Build the OpenAI-compatible chat completions JSON body."
  (plist-to-json
    `(:model ,model
       :temperature ,temperature
       :max_tokens ,max-tokens
       :messages ((:role "system" :content ,system-prompt)
                   (:role "user" :content ,user-message)))
    :nil-value "false"))

(defun generate-model-example-files ()
  ":private: Paths of the top-level example models in models/, sorted. A direct
directory walk filtered to depth one — not list-models (which returns bare names
and excludes models/test/ by a fuzzy search over the path string). The depth-one
rule excludes models/test/ (regression fixtures, not exemplars) and
models/local/(private VIP models) by construction. New demos ride every prompt;
the generator tests pin the set so a new file forces a conscious token-budget
re-check."
  (u:directory-listing
    (u:join-paths *package-root* "models")
    :files-only t
    :abs-filter (format nil "^~a/[^/]+\\.lisp$"
                  (u:join-paths *package-root* "models"))))

(defun generate-model-example-block (path)
  ":private: One example-model block: a ;; --- path --- banner followed by the
file verbatim. NIL when the file is unreadable or empty — one stray file never
fails a generation."
  (let ((text (ignore-errors (u:slurp path))))
    (when (and text (plusp (length text)))
      (format nil ";; --- ~a ---~%~a~%" path text))))

(defun generate-model-examples-prose ()
  ":private: The framing sentence preceding the example blocks (part 2's opening
prose, under the # Examples heading).  Kept as a format form so the ~ line
continuations fold the source lines into the same single-line sentence the old
inline text produced."
  (format nil "These are complete example models from this ~
repository's models/ directory. Mirror their shape, field idiom, ~
and scale. Do not copy their subject matter."))

(defun generate-model-example-blocks ()
  ":private: One block per example model (see generate-model-example-files),
blank-line separated. Unreadable or empty files are skipped."
  (format nil "~{~a~^~%~}"
    (remove nil
      (mapcar #'generate-model-example-block
        (generate-model-example-files)))))

(defun generate-model-examples-text ()
  ":private: System-prompt part 2 — the # Examples heading, the framing prose
(generate-model-examples-prose), then every example block
(generate-model-example-blocks)."
  (format nil "# Examples~%~%~a~%~%~a"
    (generate-model-examples-prose)
    (generate-model-example-blocks)))

(defun generate-model-system-prompt-parts ()
  ":private: The system prompt's two logical parts as a plist: :reference
(docs/model-reference.md verbatim — part 1, opening with # Model Syntax
Reference) and :examples (part 2, opening with # Examples; see
generate-model-examples-text). Rebuilt per call — files are small; no cache."
  (list :reference
    (u:slurp (u:join-paths *package-root* "docs/model-reference.md"))
    :examples (generate-model-examples-text)))

(defun generate-model-system-prompt ()
  ":private: System prompt for the LLM: the two parts from
generate-model-system-prompt-parts joined — reference, blank line, examples.
Callers needing the parts separately (the org prompt log) use
generate-model-system-prompt-parts instead."
  (let ((parts (generate-model-system-prompt-parts)))
    (format nil "~a~%~a"
      (getf parts :reference)
      (getf parts :examples))))

(defvar *generate-model-prompt-log-dir* "/data/k8s/data-ui/generate-log"
  ":private: Directory every real :generate-model LLM call writes its full prompt
to (one JSON file per call; see generate-model-log-prompt).  Constant by design
— a knob only on demonstrated need.")

(defun sanitize-name-component (s)
  ":private: S downcased, non-[a-z0-9-] collapsed to dashes, edges trimmed,
capped at 60.  Record :name is author/LLM data, never path data.  \"\" when
nothing survives."
  (let ((clean
          (string-trim "-"
            (re:regex-replace-all "[^a-z0-9-]"
              (string-downcase (format nil "~a" (or s "")))
              "-"))))
    (subseq clean 0 (min (length clean) 60))))

(defun generate-model-prompt-log-filename (app-name record-name)
  ":private: <app>-<record>-<timestamp>.org for a prompt-log entry — compact,
sortable, same-second collisions across environments theoretically possible and
accepted (log, not data; one file survives)."
  (format nil "~a-~a-~a.org"
    (sanitize-name-component app-name)
    (sanitize-name-component record-name)
    (re:regex-replace-all "[-:]" (dt:timestamp-string) "")))

(defun org-escape-src-lines (text)
  ":private: Prefix lines starting with *, #+, or , with a comma — org strips one
leading comma on export / C-c ' edit, keeping those lines literal instead of
parsing as headings or keywords.  The system prompt carries model-reference.md
verbatim, whose markdown bold runs (**) would otherwise read as org headings."
  (re:regex-replace-all "(?m)^(\\*|#\\+|,)" text ",\\1"))

(defun generate-model-log-org
  (config record-name prompt-parts user-message)
  ":private: Render the prompt-log entry as an org-mode document: one level-1
heading per field (the former JSON keys, same order), the system prompt's two
parts as level-2 children under * system-prompt — Model Syntax Reference
(markdown src block) and Examples (prose + one lisp src block)."
  (format nil "* timestamp~%~a~%~%~
* model~%~a~%~%~
* temperature~%~a~%~%~
* record-name~%~a~%~%~
* system-prompt~%~
** Model Syntax Reference~%#+begin_src markdown~%~a~%#+end_src~%~%~
** Examples~%~a~%#+begin_src lisp~%~a~%#+end_src~%~%~
* user-message~%~a~%"
    (dt:timestamp-string)
    (getf config :model)
    (getf config :temperature)
    record-name
    (org-escape-src-lines (getf prompt-parts :reference))
    (getf prompt-parts :examples-prose)
    (org-escape-src-lines (getf prompt-parts :example-blocks))
    user-message))

(defun generate-model-log-prompt
  (config record-name prompt-parts user-message)
  ":private: Write one org-mode file describing this real LLM call — timestamp,
model, temperature, record name, full system prompt (structured; see
generate-model-log-org) and user message — to *generate-model-prompt-log-dir*.
PROMPT-PARTS is the plist from generate-model-system-prompt-parts, plus
:examples-prose / :example-blocks for the log's Examples section (the logger
splits part 2 so the prose stays outside the lisp block).  The prompt body is
user-data-class (the API key is a header and never rides it).  Best-effort: any
failure (missing dir, read-only mount, full disk) logs a pdebug and returns NIL
— a logging failure never fails Generate.  Returns the path written, or NIL."
  (let ((path
          (u:join-paths *generate-model-prompt-log-dir*
            (generate-model-prompt-log-filename (model-name)
              record-name))))
    (handler-case
      (progn
        (ensure-directories-exist path)
        (u:spew
          (generate-model-log-org config record-name
            (append prompt-parts
              (list :examples-prose (generate-model-examples-prose)
                :example-blocks (generate-model-example-blocks)))
            user-message)
          path)
        path)
      (error (e)
        (pl:pdebug :in "generate-model-log-prompt"
          :path path :reason (format nil "~a" e))
        nil))))

(defun generate-model-llm-call (description prior-model record-name)
  ":private: Call the LLM to generate a model from DESCRIPTION (with PRIOR-MODEL
as advisory context; see generate-model-user-message).  RECORD-NAME (the Model
Bank record's :name) rides only the prompt log.  Returns (:ok model-text)
or (:error message)."
  (when *generate-model-llm-override*
    (return-from generate-model-llm-call
      (funcall *generate-model-llm-override* description prior-model)))
  (let ((config-result (read-llm-config)))
    (if (getf config-result :error)
      (list :error (getf config-result :error))
      (let* ((config (getf config-result :ok))
              (url (getf config :url))
              (api-key (getf config :api-key))
              (model (getf config :model))
              (temperature (getf config :temperature))
              (max-tokens (getf config :max-tokens))
              (prompt-parts (generate-model-system-prompt-parts))
              (system-prompt
                (format nil "~a~%~a"
                  (getf prompt-parts :reference)
                  (getf prompt-parts :examples)))
              (user-message
                (generate-model-user-message description prior-model)))
        ;; Prompt log: real-call path only (the override returned above),
        ;; best-effort — a logging failure never fails Generate.
        (generate-model-log-prompt config record-name
          prompt-parts user-message)
        (handler-case
          (let* ((body (generate-model-build-request-json
                         model temperature max-tokens
                         system-prompt user-message))
                  (raw-response (dr:http-request url
                                  :method :post
                                  :content-type "application/json"
                                  :accept "application/json"
                                  :force-binary t
                                  :external-format-out :utf-8
                                  :additional-headers
                                  `(("Authorization" . ,(format nil "Bearer ~a"
                                                          api-key)))
                                  :content body
                                  :connection-timeout 120))
                  (response (flex:octets-to-string raw-response
                              :external-format :utf-8)))
            (generate-model-parse-llm-response response))
          (error (e)
            (list :error (format nil "LLM request failed: ~a" e))))))))

(defun gethash-openai-content (parsed)
  ":private: Extract content from OpenAI-format response.
Returns string or nil."
  (let* ((choices (gethash "choices" parsed)))
    (when (and choices (listp choices) choices)
      (let* ((first-choice (first choices))
              (message (when (hash-table-p first-choice)
                         (gethash "message" first-choice))))
        (when (and message (hash-table-p message))
          (let ((content (gethash "content" message)))
            (when (stringp content)
              content)))))))

(defun gethash-anthropic-content (parsed)
  ":private: Extract text from Anthropic/GLM-format response. content is a list
of {type:text, text:...} blocks.  Returns the concatenated text or nil."
  (let ((content (gethash "content" parsed)))
    (when (and content (listp content) content)
      (let ((first-block (first content)))
        (when (and (hash-table-p first-block)
                (string= (gethash "type" first-block) "text"))
          (gethash "text" first-block))))))

(defun generate-model-parse-llm-response (response)
  ":private: Extract the assistant message content from the LLM JSON response.
Handles both OpenAI format (choices[].message.content) and Anthropic/GLM format
(content[].text).  Returns (:ok text) or (:error message)."
  (handler-case
    (let* ((parsed (yason:parse response))
            ;; OpenAI format: choices[0].message.content (string)
            (content (or (gethash-openai-content parsed)
                       ;; GLM/Anthropic format: content[0].text
                       (gethash-anthropic-content parsed))))
      (if content
        (list :ok content)
        (list :error (format nil "LLM response missing message content. Raw: ~a"
                       (subseq response 0 (min (length response) 500))))))
    (error (e)
      (list :error (format nil "Failed to parse LLM response: ~a" e)))))

(defun clean-llm-response (raw-text)
  ":private: Strip markdown code fences and surrounding noise from RAW-TEXT.
Returns the cleaned string."
  (let ((trimmed (u:trim raw-text)))
    ;; If there are code fences, extract content between first and last
    (if (re:scan "```" trimmed)
      (let* ((no-leading
               (re:regex-replace "(?s)^.*?```[a-zA-Z-]*\\s*"
                 trimmed ""))
              (no-trailing
                (re:regex-replace "(?s)```.*$" no-leading "")))
        (u:trim no-trailing))
      trimmed)))

(defun generate-model-header (description)
  ":private: Build the ;; comment header for a generated model."
  (let ((date (dt:timestamp-string))
         (prompt (string-trim '(#\Newline #\Return #\Tab) description)))
    (when (> (length prompt) 60)
      (setf prompt (concatenate 'string (subseq prompt 0 57) "...")))
    (format nil ";; Generated by Data UI Model Generator~%~
                 ;; Created: ~a~%~
                 ;; Prompt: ~a"
      date prompt)))

(defun generate-model-error-line (error)
  ":private: One-line form of ERROR for the ;; failed: marker line: newlines
collapse to spaces so the marker stays a single first line (the prefix check on
the next Generate depends on that)."
  (string-trim " "
    (re:regex-replace-all "[\\n\\r]+" (format nil "~a" error) " ")))

(defun failed-model-p (model-text)
  ":private: T when MODEL-TEXT is nil, empty/blank, or its first line is a
failed-attempt marker (starts with \";; failed: \").  The states in which a
failed LLM attempt may replace the field: fresh start, or the field already
holds a failed attempt.  A working model (any other first line) is never
clobbered by a failure."
  (or (null model-text)
    (and (stringp model-text)
      (or (zerop (length (u:trim model-text)))
        (u:starts-with (first-line model-text) ";; failed: ")))))

(defun first-line (text)
  ":private: TEXT up to the first newline (or all of it), trimmed."
  (subseq text 0 (min (length text)
                  (or (position #\Newline text) (length text)))))

(defun apply-generated-model-text
  (type-key record user model-field description model-text prior-model)
  ":private: Clean + header + validate + write model text. Returns (:ok) or
(:error message).  Does not touch status. On validation failure:

- when PRIOR-MODEL is empty or already a failed attempt (failed-model-p), the
  failed model is written with a \";; failed: <error>\" first line (then the
  normal header and the cleaned body) — the error lives next to the artifact
  that caused it;

- when PRIOR-MODEL is a working model, the field is left untouched (erase it to
  opt into failure capture).

Writes go through be-set-field-value (raw column write): the failed text is
invalid by definition, so the canonical be-update path would fail the very
validation that just failed."
  (let* ((cleaned (clean-llm-response model-text))
          (header (generate-model-header description))
          (full-text (format nil "~a~%~a" header cleaned))
          (result (validate-deploy-model-text full-text)))
    (if (getf result :error)
      (progn
        (when (and (failed-model-p prior-model)
                 (plusp (length (u:trim cleaned))))
          (be-set-field-value type-key (getf record :id)
            model-field
            (format nil ";; failed: ~a~%~a"
              (generate-model-error-line (getf result :error))
              full-text)
            user))
        (list :error (getf result :error)))
      (progn
        (be-set-field-value type-key (getf record :id)
          model-field full-text user)
        (list :ok t)))))

(defun generate-model-async
  (type-key record user description-field model-field
    description model-text set-status)
  ":private: Worker body for the generate-model hook.  Calls the LLM, cleans the
response, validates the model, writes it to :model, and updates status.  Wraps
everything in a handler-case so errors become 'failed: <message>' rather than
silent thread death.  DESCRIPTION and MODEL-TEXT are the resolved (post-Step-3)
values; RECORD is the pre-update snapshot be-action loaded — apply-generated-
model-text needs only its :id, which the update cannot change.  Do not re-read
the record here: that would race the status column (set-status writes it
concurrently)."
  (handler-case
    (multiple-value-bind (llm-result)
      (generate-model-llm-call description model-text
        (getf record :name))
      (if (getf llm-result :error)
        (funcall set-status
          (format nil "failed: ~a"
            (subseq (getf llm-result :error)
              0 (min (length (getf llm-result :error)) 180))))
        (let ((apply-result
                (apply-generated-model-text
                  type-key record user model-field
                  description (getf llm-result :ok) model-text)))
          (if (getf apply-result :error)
            (funcall set-status
              (format nil "failed: ~a"
                (subseq (getf apply-result :error)
                  0 (min (length (getf apply-result :error)) 180))))
            (funcall set-status "complete")))))
    (condition (c)
      (let ((msg (format nil "~a" c)))
        (pl:pinfo :in "generate-model-async"
          :status "failed" :reason msg)
        (funcall set-status
          (format nil "failed: ~a"
            (subseq msg 0 (min (length msg) 180))))))))

;; :generate-model — async LLM-powered model generation hook.
;;
;; Reads a natural-language description from a field, sends it to an LLM
;; (configured via admin secrets), validates the returned model plist, and
;; writes it to the :model field.  Async like deploy.
;;
;; Prompt context flows from state the user can see and edit: the system
;; prompt carries every top-level example model from models/ verbatim
;; (house idiom), and a non-empty :model field rides the user message as
;; advisory prior art (erase = fresh start; see generate-model-user-
;; message).  Before spawning the worker, the hook persists the
;; description / model fields from the action :data payload (what the
;; browser form holds, saved or not) via be-update, so the record always
;; agrees with the prompt that produced its model.
(register-hook :generate-model :action
  '(:description-field :keyword :model-field :keyword)
  (lambda (&key description-field model-field)
    (lambda (type-key field-key record user
              &key roles data set-status &allow-other-keys)
      (declare (ignore field-key))
      (block hook
        ;; Role check: must have ai-user role
        (unless (member "ai-user" roles :test #'equal)
          (return-from hook
            (list :status "failed"
              :message "ai-user role required")))
        ;; Resolve the description and model values from the action :data
        ;; payload when present, else from the record.  The browser always posts
        ;; both keys (handleAction sends every string widget); the record-only
        ;; path is a programmatic be-action with no :data.
        (let ((description
                (or (getf data description-field)
                  (getf record description-field)))
              (model-text
                (or (getf data model-field)
                  (getf record model-field))))
          ;; Description must be non-empty (the resolved value — an empty
          ;; browser description fails fast even unsaved)
          (unless (and description (stringp description)
                    (> (length (string-trim " " description)) 0))
            (return-from hook
              (list :status "failed"
                :message "description is empty")))
          ;; LLM config must exist (fail fast on misconfiguration)
          (let ((config-result (read-llm-config)))
            (when (getf config-result :error)
              (return-from hook
                (list :status "failed"
                  :message (getf config-result :error)))))
          ;; Persist form state before generating: when :data carries either
          ;; field, save exactly those two fields as the acting user — the
          ;; canonical path (validations, write-through, updated-at) runs as if
          ;; the user had saved them.  Scoped deliberately: a whole-form save
          ;; could fail generation on an unrelated blank required field and
          ;; commit edits Generate was never asked to save.  Skipped entirely
          ;; when :data is nil (programmatic callers keep today's behavior).
          ;; The stale RECORD snapshot below is correct by construction — only
          ;; :id is read from it downstream.
          (when (and data
                  (or (getf data description-field)
                    (getf data model-field)))
            (be-update type-key (getf record :id)
              (loop for key in (list description-field model-field)
                    when (getf data key)
                      appending (list key (getf data key)))
              user))
          ;; Spawn async worker
          (let ((override *generate-model-llm-override*))
            (sb-thread:make-thread
              (lambda ()
                (let ((*generate-model-llm-override* override))
                  (generate-model-async
                    type-key record user description-field model-field
                    description model-text set-status)))
              :name "data-ui-generate-model"))
          (list :async t :message "Generation started"))))))

;;
;; END Register hook :generate-model
;;

;;
;; BEGIN Register hook :spawn (template→instance completion)
;;
;; :spawn closes the record the button sits on and inserts a fresh successor:
;; the recurring-instance pattern (chores, tickets, inspection rounds).  The
;; instance is its own template — the hook copies the record it sits on.  Close
;; fields are written to the old row (durable history); clear fields reset to
;; their declared defaults on the new row; everything else (column and M2M
;; fields) is copied.  Sync by design: one be-update, one be-insert, no worker
;; thread.  Not transactional (standing MVP caveat): if the insert fails, the
;; old row stays closed with no successor and the button is re-runnable.

(defun spawn-close-value (type-key field-key value user)
  ":private: Resolve one :spawn :close VALUE for FIELD-KEY of TYPE-KEY. Reserved
values: :now (hook-run timestamp string, :timestamp fields only — enforced at
compile time) and :user (the acting user's name; wrapped in a one-element list
when the field is a :list join field, because the write replaces the join list,
it does not append).  Any other value passes through as a literal."
  (let ((field-type (u:tree-get *compiled-model* type-key :fields
                      field-key :type)))
    (case value
      (:now (dt:timestamp-string))
      (:user (if (equal field-type :list)
               (list user)
               user))
      (otherwise value))))

(defun spawn-close-data (type-key close user)
  ":private: Build the be-update data plist for :spawn's :close param, resolving
reserved values against USER.  Walks the raw plist with GETF rather than
u:plist-keys (which errors when CLOSE is not a plist; valid-spawn-params and the
factory guards already cover that)."
  (loop for (field-key value) on close by #'cddr
    appending (list field-key
                (spawn-close-value type-key field-key value user))))

(defun spawn-status-keys (type-key)
  ":private: Field keys of the companion status columns for every
:button field on TYPE-KEY (compiled model)."
  (loop with fields = (u:tree-get *compiled-model* type-key :fields)
    for field-def in (cdr fields) by #'cddr
    for status-key = (getf field-def :status-field)
    when status-key collect status-key))

(defun spawn-data (type-key record close-keys clear-keys)
  ":private: Build the be-insert data plist for :spawn: copy the record's column
and M2M field values, minus base fields, buttons, status companions, passwords,
close fields, and clear fields.  Fields left out fall back to their declared
defaults via full-data inside be-insert.  The walk is over the compiled field
list, never the raw record plist — :id, :roles, and timestamps cannot leak in."
  (let ((status-keys (spawn-status-keys type-key)))
    (loop with fields = (u:tree-get *compiled-model* type-key :fields)
      for field-key in fields by #'cddr
      for field-def in (cdr fields) by #'cddr
      for field-type = (getf field-def :type)
      for copyable = (or (getf field-def :column)
                       (getf field-def :join-table))
      unless (or (getf field-def :base-field)
               (equal field-type :button)
               (equal field-type :password)
               (member field-key status-keys)
               (member field-key close-keys)
               (member field-key clear-keys)
               (not copyable))
      append (list field-key (getf record field-key)))))

(defun spawn-inherit-roles (old-id new-id)
  ":private: Copy the old row's resource roles onto the spawned row so the
successor is exactly as visible as the record it replaces (same move as
write-through's execute-write-to).  No-op when either row has no resource name."
  (let* ((old-resource (id-to-resource-name old-id))
          (new-resource (id-to-resource-name new-id)))
    (when (and old-resource new-resource)
      (let ((existing (a:list-resource-role-names *rbac* new-resource)))
        (loop for role in (a:list-resource-role-names *rbac* old-resource)
          unless (member role existing :test 'equal)
          do (a:add-resource-role *rbac* new-resource role))))))

(defun spawn-button-status-keys (model type-key)
  ":private: Field keys of the status companions for every :button field on
TYPE-KEY in the raw (pre-compile) model."
  (loop with fields = (u:tree-get model type-key :fields)
    for field-key in fields by #'cddr
    for field-def in (cdr fields) by #'cddr
    when (equal (getf field-def :type) :button)
    collect (u:make-keyword (format nil "~a-status" field-key))))

(defun valid-spawn-params (model type-key field-key action-form)
  ":private: Compile-time validation for :spawn :action forms, called from
compile-field's button branch, where TYPE-KEY and the raw form are in hand (the
registry factory never receives the type).  Checks that :close / :clear name
real column or M2M fields (not buttons, status companions, or base fields), that
literal close values pass their field's type predicate, that :now is only used
on :timestamp fields and :user on :text or M2M list fields, that no field
appears in both lists, and that every :unique t / :identity t field on the type
is in :clear (a copied unique value can only collide; :identity t emits a unique
index even without :unique t).  Returns ACTION-FORM."
  (let* ((params (cdr action-form))
          (close (getf params :close))
          (clear (getf params :clear))
          (close-keys (u:plist-keys close))
          (clear-keys clear)
          (fields (u:tree-get model type-key :fields))
          (status-keys (spawn-button-status-keys model type-key)))
    ;; Field membership: exists, not base/button/status, column or M2M
    (dolist (field-key (append close-keys clear-keys))
      (let ((field-def (getf fields field-key)))
        (cond
          ((null field-def)
            (report-ve "valid-spawn-params"
              ":spawn field ~s does not exist on type ~s."
              ~field-key ~type-key))
          ((or (getf field-def :base-field)
             (equal (getf field-def :type) :button)
             (member field-key status-keys))
            (report-ve "valid-spawn-params"
              ":spawn field ~s on type ~s is not a close/clear target ~
               (base, button, or status field)."
              ~field-key ~type-key))
          ((not (or (getf field-def :column)
                  (getf field-def :join-table)))
            (report-ve "valid-spawn-params"
              ":spawn field ~s on type ~s is not a column or M2M field."
              ~field-key ~type-key)))))
    ;; Close values: reserved or literal passing the field predicate
    (loop for field-key in close-keys
      for value = (getf close field-key)
      for field-def = (getf fields field-key)
      for field-type = (or (getf field-def :type) :text)
      do
      (case value
        (:now
          (unless (equal field-type :timestamp)
            (report-ve "valid-spawn-params"
              ":spawn :now is only valid on :timestamp fields; field ~s ~
               on type ~s is ~s."
              ~field-key ~type-key ~field-type)))
        (:user
          (unless (or (equal field-type :text)
                    (and (equal field-type :list)
                      (getf field-def :join-table)))
            (report-ve "valid-spawn-params"
              ":spawn :user is only valid on :text or M2M list fields; ~
               field ~s on type ~s is ~s."
              ~field-key ~type-key ~field-type)))
        (otherwise
          (let ((test (u:tree-get *field-types* field-type :test)))
            (unless (and test (funcall test value))
              (report-ve "valid-spawn-params"
                ":spawn close value ~s does not match type ~s of field ~
                 ~s on type ~s."
                ~value ~field-type ~field-key ~type-key))))))
    ;; No field in both :close and :clear
    (dolist (field-key close-keys)
      (when (member field-key clear-keys)
        (report-ve "valid-spawn-params"
          ":spawn field ~s on type ~s appears in both :close and :clear."
          ~field-key ~type-key)))
    ;; Unique / identity fields must reset to defaults, never copy
    (loop for field-key in fields by #'cddr
      for field-def in (cdr fields) by #'cddr
      when (or (getf field-def :unique) (getf field-def :identity))
      unless (member field-key clear-keys)
      do (report-ve "valid-spawn-params"
           ":spawn field ~s on type ~s is :unique t / :identity t (a copied ~
         value can only collide); add it to :clear."
           ~field-key ~type-key))
    action-form))

(register-hook :spawn :action
  '(:close :list :clear :list)
  (lambda (&key close clear)
    ;; Param-shape guards: a bare-keyword action form skips valid-hook-params,
    ;; so the factory re-checks presence and shape here (it cannot check fields;
    ;; no type-key reaches the factory).
    (unless (and (u:plistp close) close)
      (report-ve "spawn-hook-factory"
        ":spawn requires a non-empty :close plist (field → value)."))
    (unless (and (listp clear) clear (every #'keywordp clear))
      (report-ve "spawn-hook-factory"
        ":spawn requires :clear as a non-empty list of field keys."))
    (lambda (type-key field-key record user
              &key roles status-field set-status &allow-other-keys)
      (declare (ignore field-key roles status-field set-status))
      ;; Close first: the old row becomes history.  A later insert failure
      ;; leaves it closed with no successor; the button is re-runnable (no
      ;; transactions — standing MVP caveat).
      (be-update type-key (getf record :id)
        (spawn-close-data type-key close user) user)
      ;; Then spawn: copy + defaults through the ordinary insert path, as the
      ;; acting user (create permission required).
      (multiple-value-bind (new-id inserted)
        (be-insert type-key
          (spawn-data type-key record
            (loop for k in close by #'cddr collect k)
            clear)
          user)
        (declare (ignore inserted))
        (spawn-inherit-roles (getf record :id) new-id))
      ;; Sync success: be-action sets the status column to "complete".
      nil)))

;;
;; END Register hook :spawn
;;

;;
;; BEGIN Register hook :change-password (self-service password change)
;;
;; Hosted on the built-in :settings type (every app user holds the "settings"
;; role; guest deliberately does not — the D1 theme-leak decision).  The
;; :current-password / :new-password fields on :settings are no-column form
;; fields: they render on the update form, ride the action payload as :data, and
;; are skipped by valid-data / validate-fields / local-values-for-update, so a
;; plain Save can never persist them.  Only the button changes a password.
;;

(defun change-password-blank-p (value)
  ":private: T when VALUE is not a non-empty string.  The frontend
normalizes untouched password boxes to \"\" (not absent) — an empty
string is a distinct JSON value from an absent key — so the hook
treats blank, nil, and absent alike.  Without this, a missing field
would surface as a misleading \"Current password is incorrect\"
from a:login on \"\"."
  (not (and (stringp value) (plusp (length value)))))

(register-hook :change-password :action
  nil
  (lambda ()
    (lambda (type-key field-key record user
             &key data &allow-other-keys)
      (declare (ignore type-key field-key))
      (block hook
        ;; Own-row guard.  settings.user stores a UUID, but the record re-read
        ;; in be-action returns the display value: :source (:view :users :table
        ;; :users :column :name :agg :first), and view-result-values emits the
        ;; source alias — so (getf record :user) is the USERNAME STRING, never
        ;; the UUID.  Compare against USER (the username be-action already
        ;; passes), not a:get-id.  The row gate refuses another user's press
        ;; before be-action reaches this hook (user-setting-row-allowed-p,
        ;; the ownership arm of user-allowed-resource for base :user-setting
        ;; rows); this comparison stays as the belt behind it.
        (unless (equal (getf record :user) user)
          (return-from hook
            (list :status "failed"
              :message "You may only change your own password")))
        (let ((current (getf data :current-password))
              (new (getf data :new-password)))
          (cond
            ((or (change-password-blank-p current)
                 (change-password-blank-p new))
              (list :status "failed"
                :message "Current and new password are required"))
            ;; Old-password gate: a:login returns nil on any mismatch — the same
            ;; primitive /api/login uses.  A stolen JWT is not enough to take
            ;; the account over.
            ((not (a:login *rbac* user current))
              (list :status "failed"
                :message "Current password is incorrect"))
            ((not (a:valid-password-p *rbac* new))
              (list :status "failed"
                :message "New password is not a valid password"))
            (t
              ;; Admin-elevated write through be-update — the canonical password
              ;; path (hash, salt, blank-keep), the :tokens carve-out precedent
              ;; for internal admin writes.  The hook does NOT hash itself: salt
              ;; derivation lives in local-values-for-update / db-value, keyed
              ;; on the target user's name; hashing here would become a second
              ;; salt-derivation site and silently break an admin-reset variant
              ;; later.  Partial data keeps record values; update-roles only
              ;; runs when :roles is passed, which this call never does — the
              ;; user's roles survive.
              (be-update :users
                (a:get-id *rbac* "users" user)
                (list :password new)
                "admin")
              ;; nil → be-action sets the status column to "complete".
              nil)))))))

;;
;; END Register hook :change-password
;;

(defparameter *forms* '(:list-form :add-form :update-form :view-form))

(defparameter *form-keys* '(:fields :hide-list :children)
  "Closed set of legal keys on a form plist (:list-form, :add-form, :update-form,
:view-form). An author key outside this set is a compile error (valid-hide-list).
:hide-list is t or nil, legal on :view-form / :update-form / :add-form only —
never :list-form. :children is a list of exactly one region spec and is legal on
:view-form only (valid-hide-list rejects it on the other three forms; shape and
cross-type wiring belong to valid-children). :default-sort is a type-level key,
not a form key — declare it beside :list-form.")

(defparameter *form-macro-keys* '(:default-sort)
  "Form-plist keys owned by other validators (valid-default-sort on the
compiled type-def). valid-hide-list's closed-set loop skips these instead of
rejecting them; their value shape and placement rules are enforced where the
compiled type-def is in hand.")

(defparameter *widgets*
  '(:textbox :link :textarea :code :markdown :html :stars :checkbox
     :checkbox-list :select :search-select :file :file-path
     :password-new :password-read :button :hidden :image :image-list
     :heading :date-time)
  "Allowed values for the :widget key on a field :ui plist. The
master gate is membership only — :heading's rules (a :type :text
field with no :target and no :join-table, never on a rollup, at
most one per ordinary type), :date-time's (timestamp-only) and
:html's (a stored text column reading its own column) live in
compile-field and valid-heading-fields, and a page field's are
valid-page-fields' (page fields never reach compile-field; see
*page-widgets*).")

(defparameter *ui-keys*
  '(:label :open-label :widget :read-only :hide-label :help :precision
     :options :table :filter-with :enabled-when :directory-type :caption
     :hidden-by-default)
  "Closed set of legal keys on a field :ui plist. An author key not in this list
is a compile error.")

(defparameter *hide-label-scopes* '(:add :update :view :everywhere)
  "Closed set of scoped values for the :ui :hide-label key. :add, :update
and :view hide the field label on that one form — the :add-form, :update-form
and :view-form of *forms* (:view also covers a page body, a child region's
expanded row and the public record / page documents); :everywhere hides on
all of them. Absent and nil show the label. t is accepted verbatim, as a
separate deprecated alias for :everywhere: never normalized, never rewritten
in a compiled plist, no compile warning. valid-hide-label-value rejects
everything else; label-hidden-on-form-p is the one reader.")

(defparameter *default-field-override-keys* '(:ui :sortable)
  ":private: Closed set of keys an author may redeclare on an injected default
field (:created-at / :updated-at). A redeclaration is a presentation override,
never a redefinition: :ui and :sortable only; anything structural (:type,
:default, :not-null, :update, :source, …)  reshapes the injection's contract and
is a compile error (valid-default-field-override).")

(defparameter *filter-with-kinds* '(:boolean :reference :date)
  "Closed set of :filter-with kinds. Per-kind tail keys and values are validated
in valid-filter-with-value; adding a kind means adding a keyword here, a tail
validator there, and a frontend renderer.")

(setq *base-model*
  `(:users
     (:table t :base t :built-in t
       :create ,#'rbac-add-user
       ;; RBAC API doesn't include an update function, so just use :auto here
       :update :auto
       :delete ,#'rbac-remove-user
       :display t
       ;; Role logged-in already exists, with only read permission.  Role
       ;; user-creator does not exist, and is created with default permissions
       ;; create, read, update, and delete. If you want more specific
       ;; permissions, just pass a list instead of a role string. The first
       ;; element of the role string must be the role. The remaining elements,
       ;; of which there must be at least one, must be existing permissions.
       :type-roles ("logged-in" "user-creator")
       ;; TODO: Add processing for the :post-create key.
       :post-create ,#'add-user-setting-rows
       :pre-delete ,#'remove-user-setting-rows
       :views (:main (:tables (:users :role-users :roles))
                :roles (:tables (:roles)))
       :fields (:name (:type :text :identity t :sortable t
                        :source (:view :main :column :name :agg :first)
                        :ui (:label "Username" :widget :textbox)
                        :validations (:required :user-name)
                        :column t :searchable t :not-null t :unique t)
                 :password (:type :password
                             :source (:view :main :column :password :agg :first)
                             :force-sql-name "password_hash"
                             :ui (:label "Password" :widget :password-new)
                             :validations (:required :password)
                             :column t :not-null t)
                 :email (:type :text :sortable t
                          :default "no-email"
                          :force-sql-name "email"
                          :source (:view :main :column :email :agg :first)
                          :ui (:label "Email" :widget :textbox)
                          :validations (:email)
                          :column t :searchable t :not-null t)
                 :roles (:type :list
                          :ui (:label "Roles" :widget :checkbox-list)
                          :validations (:join-items-exist)
                          :source (:view :main :table :roles :column :name :agg :distinct)
                          :source-all (:view :roles :table :roles :column :name :agg :list)
                          :join-table :role-users))
       :list-form (:fields (:name :created-at :updated-at :email :roles))
       :update-form (:fields t)
       :view-form (:fields t)
       :add-form (:fields t))

     :resources
     (:table t :base t :built-in t :internal t
       :create nil :update nil :delete nil :display nil
       :views (:main (:tables (:resources :resource-roles :roles))
                :roles (:tables (:roles)))
       :fields (:name (:type :text :identity t
                        :ui (:label "Resource" :widget :textbox)
                        :source (:view :main :column :name :agg :first)
                        :validations (:required)
                        :column t :not-null t :unique t)
                 :roles (:type :list
                          :ui (:label "Roles" :widget :checkbox-list)
                          :source (:view :main :table :roles :column :name :agg :distinct)
                          :source-all (:view :roles :table :roles :column :name :agg :list)
                          :validations (:required)
                          :ids-table :roles
                          :join-table :resource-roles)))

     ;; TODO: Currently, a default list such as ("create" "read" ...) doesn't
     ;; work because of some kind of validation issue. Fix.
     :permissions
     (:table t :base t :built-in t
       :create ,#'rbac-add-permission
       :update :auto
       :delete ,#'rbac-remove-permission
       :display t
       :type-roles ("logged-in" "permission-creator")
       :fields (:name (:type :text :identity t :sortable t :searchable t
                        :ui (:label "Permission" :widget :textbox)
                        :source (:view :main :column :name :agg :first)
                        :column t :not-null t :unique t))
       :list-form (:fields t)
       :update-form (:fields t)
       :view-form (:fields t)
       :add-form (:fields t))

     :roles
     (:table t :base t :built-in t
       :create ,#'rbac-add-role
       :update :auto
       :delete ,#'rbac-remove-role
       :display t
       :type-roles ("logged-in" "role-creator")
       :views (:main (:tables (:roles :role-permissions :permissions))
                :permissions (:tables (:permissions)))
       :fields (:name (:type :text :identity t :sortable t
                        :ui (:label "Role" :widget :textbox)
                        :source (:view :main :column :name :agg :first)
                        :column t :not-null t :searchable t :unique t)
                 :permissions (:type :list
                                :ui (:label "Permissions" :widget :checkbox-list)
                                :source (:view :main
                                          :table :permissions
                                          :column :name
                                          :agg :distinct)
                                :source-all (:view :permissions
                                              :table :permissions
                                              :column :name
                                              :agg :list)
                                :join-table :role-permissions))
       :list-form (:fields t)
       :update-form (:fields t)
       :view-form (:fields t)
       :add-form (:fields t))

     :role-permissions
     (:table t :base t :built-in t :is-joiner t :internal t
       :fields (:reference (:target :roles)
                 :reference (:target :permissions)))

     :resource-roles
     (:table t :base t :built-in t :is-joiner t :internal t
       :fields (:reference (:target :resources)
                 :reference (:target :roles)))

     :role-users
     (:table t :base t :built-in t :is-joiner t :internal t
       :fields (:reference (:target :roles)
                 :reference (:target :users)))

     :settings
     (:table t :built-in t
       :base t
       :create nil :update :auto :delete nil :display t
       :type-roles ("settings")
       :user-setting t
       :views (:main (:tables (:settings :users) :scope :user)
                :users (:tables (:users)))
       :fields (:user (:type :text :identity t
                        ;; TODO: This should not be needed. Fix compiler.
                        :force-sql-name "setting_user"
                        :ui (:label "Login" :widget :textbox :read-only t)
                        :target :users
                        :source (:view :users :table :users :column :name :agg :first)
                        :column t :not-null t :unique t)
                 :dark-mode (:type :boolean :default :false
                              :css-value t
                              :ui (:label "Dark Mode" :widget :checkbox)
                              :source (:view :main :column :dark-mode :agg :first)
                              :column t :not-null t)
                 ;; The caller's named zone (backlog item "Time zone").
                 ;; Nullable with a default, so the reload path adds the
                 ;; column to existing settings tables and every row —
                 ;; new, old and system — reads UTC. A validated text
                 ;; field, not a select: blank means UTC, and the
                 ;; automatically attached v-options would reject it.
                 :time-zone (:type :text :default "UTC"
                              :ui (:label "Time Zone" :widget :textbox
                                    :help "IANA name, such as America/Los_Angeles. Blank is UTC.")
                              :source (:view :main :column :time-zone :agg :first)
                              :validations (:time-zone)
                              :column t)
                 ;; How a timestamp reads where it is only read (backlog
                 ;; item "Timestamp display format"): list cells and
                 ;; tooltips, the view form, the picker's trigger. A
                 ;; static select — the stored value is the option string
                 ;; itself (v-options rejects any other) — nullable with
                 ;; a default, the :time-zone shape, so the reload path
                 ;; adds the column to existing settings tables and every
                 ;; row reads the default. Blank, NULL and an unknown
                 ;; value all read as the default. Rides
                 ;; /api/css-variables; the wire never changes shape.
                 :timestamp-format (:type :text
                                     :default "YYYY-MM-DD h:mm AM/PM"
                                     :css-value t
                                     :ui (:label "Timestamp Format"
                                           :widget :select
                                           :help "How timestamps read in lists and view forms. Typing keeps YYYY-MM-DDTHH:MM:SS."
                                           :options ("YYYY-MM-DD h:mm AM/PM"
                                                     "YYYY-MM-DDThh:mm:ss"))
                                     :source (:view :main
                                               :column :timestamp-format
                                               :agg :first)
                                     :column t)
                 :display-name (:type :text :default "(non specified)"
                                 :default-from :user
                                 :ui (:label "Real Name" :widget :textbox)
                                 :source (:view :main :column :display-name :agg :first)
                                 :column t :not-null t)
                 :bio (:type :text :default "(non specified)"
                        :ui (:label "Bio" :widget :textarea)
                        :source (:view :main :column :bio :agg :first)
                        :column t :not-null t)
                 :current-password (:type :password
                                    :ui (:label "Current Password"
                                      :widget :password-read))
                 :new-password (:type :password
                                :ui (:label "New Password"
                                  :widget :password-new))
                 :change-password (:type :button
                                   :ui (:label "Change Password"
                                     :widget :button)
                                   :action (:change-password)))
       :list-form (:fields (:user :dark-mode :time-zone :timestamp-format
                           :display-name :bio))
       :update-form (:fields t :hide-list t)
       :view-form (:fields t :hide-list t)
       :add-form (:fields (:user :dark-mode :time-zone :timestamp-format
                           :display-name :bio)))

     :secrets
     (:table t :built-in t 
       :base nil
       :create :auto :update :auto :delete :auto :display t
       :type-roles ("settings")
       :suppress-roles t
       :category :settings
       :views (:main (:tables (:secrets :users) :scope :user)
                :users (:tables (:users)))
       :fields (:user (:type :text :identity t
                        :force-sql-name "secret_user"
                        :ui (:label "Login" :widget :textbox :read-only t)
                        :target :users
                        :autofill :user
                        :source (:view :users :table :users
                                  :column :name :agg :first)
                        :column t :not-null t)
                 :name (:type :text :identity t
                         :ui (:label "Name" :widget :textbox)
                         :source (:view :main :column :name :agg :first)
                         :column t :not-null t :searchable t)
                 :value (:type :text
                          :ui (:label "Value" :widget :textarea)
                          :source (:view :main :column :value :agg :first)
                          :column t :not-null t)
                 :description (:type :text
                                :ui (:label "Description" :widget :textarea)
                                :source (:view :main
                                          :column :description :agg :first)
                                :column t))
       :list-form (:fields (:user :name :description))
       :update-form (:fields t)
       :view-form (:fields t)
       :add-form (:fields t))

     :saved-views
     (:table t :built-in t
       :base nil
       :create :auto :update :auto :delete :auto :display nil
       :type-roles ("settings")
       :suppress-roles t
       :pre-create ,#'stamp-saved-view-owner
       :pre-update ,#'stamp-saved-view-owner
       :views (:main (:tables (:saved-views :users) :scope :user)
                :users (:tables (:users)))
       :fields (:user (:type :text :identity t
                        :ui (:label "Login" :widget :textbox
                              :read-only t)
                        :target :users
                        :autofill :user
                        :source (:view :users :table :users
                                  :column :name :agg :first)
                        :column t :not-null t)
                 :list-type (:type :text :identity t
                              :ui (:label "List" :widget :textbox
                                    :read-only t)
                              :validations (:required
                                             (:max-length :max 80))
                              :source (:view :main :column :list-type
                                        :agg :first)
                              :column t :not-null t)
                 :name (:type :text :identity t
                         :ui (:label "Name" :widget :textbox)
                         :validations (:required
                                        (:max-length :max 80))
                         :source (:view :main :column :name
                                   :agg :first)
                         :column t :not-null t)
                 :query (:type :text
                          :ui (:label "Query" :widget :textarea)
                          :validations (:required
                                         (:max-length :max 8000))
                          :source (:view :main :column :query
                                    :agg :first)
                          :column t :not-null t))
       :list-form (:fields (:list-type :name :query))
       :update-form (:fields t)
       :view-form (:fields t)
       :add-form (:fields t))

     :tokens
     (:table t :base nil :built-in t
       :create nil :update nil :delete nil :display nil
       :views (:main (:tables (:tokens)))
       :fields (:user (:type :text
                        ;; TODO: We shouldn't need to have :ui hints for this
                        ;;       type, yet there are failures if we don't
                        ;;       include :ui here.
                        :ui (:label "User" :widget :textbox)
                        ;; TODO: A bad :view, :table, :column, or :agg should
                        ;;       raise a compile-time error.
                        :source (:view :main :column :user :agg :first)
                        :column t :not-null t :unique t)
                 :value (:type :text
                          :ui (:label "Value" :widget :textbox)
                          :source (:view :main :column :value :agg :first)
                          :column t :not-null t :unique t)))

     :usage
     (:table t :base nil :built-in t
       :create nil :update nil :delete nil :display t
       :type-roles ("usage")
       :default-sort (:created-at :desc)
       :views (:main (:tables (:usage :users))
                :users (:tables (:users)))
       :fields (:user (:type :text
                        :ui (:label "User" :widget :textbox :read-only t
                              :filter-with :reference)
                        :target :users
                        :on-delete :set-null
                        :source (:view :main :table :users
                                  :column :name :agg :first)
                        :column t)
                 :user-name (:type :text
                              :ui (:label "Name" :widget :textbox :read-only t)
                              :source (:view :main :column :user-name :agg :first)
                              :column t :not-null t :sortable t :searchable t)
                 :event (:type :text
                          :ui (:label "Event" :widget :textbox :read-only t)
                          :source (:view :main :column :event :agg :first)
                          :column t :not-null t :searchable t :sortable t)
                 :on (:type :text
                      :force-sql-name "on_type"
                      :ui (:label "On" :widget :textbox :read-only t)
                      :source (:view :main :column :on :agg :first)
                      :column t :searchable t :sortable t)
                 :detail (:type :text
                           :ui (:label "Detail" :widget :textbox :read-only t)
                           :source (:view :main :column :detail :agg :first)
                           :column t :searchable t :sortable t)
                 :ip (:type :text
                      :ui (:label "IP" :widget :textbox :read-only t)
                      :source (:view :main :column :ip :agg :first)
                      :column t :searchable t :sortable t)
                 ;; A real timestamp (backlog item "Time zone"): stored
                 ;; as the UTC wall clock record-usage writes, and read
                 ;; through view-result like any :timestamp. No longer
                 ;; :searchable — a compile error on a timestamp — so
                 ;; the Usage tab's hour-prefix text search is gone; a
                 ;; :when range filter (half-open gte / lt) replaces it.
                 :when (:type :timestamp
                         :ui (:label "When" :widget :textbox :read-only t
                               :filter-with :date)
                         :source (:view :main :column :when :agg :first)
                         :column t :not-null t :sortable t))
       :list-form (:fields (:when :user :user-name :ip :event :on :detail))
       :view-form (:fields t))

     :styling
     (:table t :base nil :built-in t
       :create :auto :update :auto :delete :auto :display t
       :type-roles ("styling")
       :page-description ,*styling-page-description*
       :pre-create ,#'sanitize-styling-value
       :pre-update ,#'sanitize-styling-value
       :views (:main (:tables (:styling)))
       :fields (:name (:type :text :identity t
                        :ui (:label "Slot" :widget :select
                             :options ,*styling-slots*)
                        :validations (:required)
                        :source (:view :main :column :name :agg :first)
                        :column t :not-null t :unique t :searchable t)
                :value (:type :text
                         :ui (:label "Value" :widget :code)
                         :source (:view :main :column :value :agg :first)
                         :column t)
                ;; The row's Markdown note (backlog item "Notes field
                ;; on the styling type"): for whoever edits the slot.
                ;; Never read by the engine - sanitize-styling-value
                ;; and styling-slot read :value alone - and nullable,
                ;; so the reload adds the column to a standing table.
                :note (:type :text
                        :ui (:label "Notes" :widget :markdown)
                        :source (:view :main :column :note :agg :first)
                        :column t))
       :list-form (:fields (:name :value))
       :update-form (:fields t)
       :view-form (:fields t)
       :add-form (:fields t))))

(defun to-sql-identifier (keyword &key (format-string "~a") (form :as-is))
  (let ((s (format nil "~(~a~)" keyword)))
    (format nil format-string
      (re:regex-replace-all
        "-"
        (case form
          (:as-is s)
          (:singular (u:singular s))
          (:plural (u:plural s))
          (otherwise (error "Unsupported value for FORM: ~a" form)))
        "_"))))

(defun table-name (type-key &optional
                    (built-in (built-in-p type-key)))
  (let ((format-string (if built-in "~a" "rt_~a")))
    (to-sql-identifier type-key :format-string format-string)))

(defun table-reference (keyword)
  (when keyword
    (u:make-keyword
      (format nil "~a-id" (u:singular (format nil "~a" keyword))))))

(defun column-name (model type-key field-key field-def)
  (when (or (getf field-def :column) (getf field-def :target))
    (let* ((table-name (table-name type-key (built-in-p type-key model)))
            (singular-table-name (re:regex-replace "^rt_" (u:singular table-name) ""))
            (force-sql-name (getf field-def :force-sql-name))
            (simple (and (u:tree-get model type-key :is-joiner)
                      (getf field-def :target)))
            (field-name (to-sql-identifier field-key)))
      (cond
        (simple (to-sql-identifier field-key))
        (force-sql-name force-sql-name)
        ((member field-key (default-fields :keys-only t))
          (to-sql-identifier field-key))
        (t (format nil "~a_~a" singular-table-name field-name))))))

(defun updated-at-trigger-sql (table)
  (format nil
    "
do $$
begin
    if not exists (
        select 1 from pg_trigger
        where tgname = 'set_~a_updated_at'
        and tgrelid = '~a'::regclass::oid
    ) then
        create trigger set_~a_updated_at
            before update on ~a
            for each row
            execute function set_updated_at_column();
    end if;
end $$;
"
    table table table table))

(defun delete-row-resource-function-sql ()
  ":private: The CREATE OR REPLACE FUNCTION statement for the one
trigger function that removes a deleted row's resources row (backlog
item \"Fix cascade deletes leaving orphan resources\"). A row of a
row-resourced table owns a resources row through its id, REFERENCES
resources(id) ON DELETE CASCADE; a DELETE that takes such a row by
cascade — an item whose notes reference it — used to take only the
row and leave that resource behind, one orphan per cascaded row. The
function deletes the row's resource, and the resource's own cascade
then takes the row's role links. Default invoker rights, and no
trigger-depth guard: nested cascades are the point. Schema-qualified,
and CREATE OR REPLACE so every pass leaves the canonical body
standing. It runs once before create-tables' table loop, because a
trigger can be created only on a function that exists — and a dump
older than this function, restored onto a live image, has neither."
  "
create or replace function public.dui_delete_row_resource()
returns trigger language plpgsql as $$
begin
    delete from public.resources where id = old.id;
    return old;
end;
$$;
")

(defun delete-row-resource-trigger-sql (table)
  ":private: The DO block that installs the dui_delete_row_resource
trigger on TABLE — a row-resourced table's name from the compiled
model — when pg_trigger lacks it on that exact relation, and does
nothing when it stands (the updated-at-trigger-sql precedent, which
leaves a present trigger as it is). AFTER DELETE, FOR EACH ROW:
PostgreSQL has already decided the exact rows a statement removes, by
cascade at any depth and along any number of paths, so the trigger
sees each deleted row once and no Lisp walks foreign keys. The name
is one short literal scoped by relation, never derived from the table
name, which the 63-character identifier limit would truncate."
  (format nil
    "
do $$
begin
    if not exists (
        select 1 from pg_trigger
        where tgname = 'dui_delete_row_resource'
        and tgrelid = 'public.~a'::regclass::oid
    ) then
        create trigger dui_delete_row_resource
            after delete on public.~a
            for each row
            execute function public.dui_delete_row_resource();
    end if;
end $$;
"
    table table))

(defun row-resource-owner-p (model type-key)
  ":private: T when TYPE-KEY's rows each own a resources row: the
compiled :id field targets :resources. This is the id ownership test of
delete-row-resources (lisp/database.lisp) without the drop predicate
wrapped around it — the difference is one of meaning, not coverage, and
that helper is left intact. True of the resourced built-ins (:secrets,
:saved-views, :tokens, :usage, :styling) and of every ordinary rt_
table; false of a base table, :settings, an internal joiner, a rollup
and a page shape, none of which carries such an :id. Read from the
compiled fields as they stand, so a live heal-model needs no
recompile."
  (eq (u:tree-get model type-key :fields :id :target) :resources))

(defun ensure-delete-row-resource-function ()
  ":private: Create or replace the dui_delete_row_resource trigger
function on this database (delete-row-resource-function-sql). Under
a:with-rbac with db:query, like the table DDL. An error propagates:
the function is required by every trigger below, not an optional index
to log and skip."
  (a:with-rbac (*rbac*)
    (db:query (delete-row-resource-function-sql))))

(defun ensure-delete-row-resource-trigger (table)
  ":private: Install the dui_delete_row_resource trigger on TABLE when
that relation lacks it (delete-row-resource-trigger-sql); a trigger
that stands is left exactly as it is — disabled or hand-shaped alike,
for the catalog audit to find, never rewritten here. Under a:with-rbac
with db:query, like the table's updated-at trigger. An error
propagates: installation is never degraded to a logged skip."
  (a:with-rbac (*rbac*)
    (db:query (delete-row-resource-trigger-sql table))))

(defun sort-index-ddl (table fields)
  ":private: Returns a list of CREATE INDEX DDL strings for sortable fields that
lack an existing single-column index. Skips fields that already have :unique t
or are the sole :identity field (those already have a covering index), and
skips :target (FK) fields — a target sort orders by the joined table's
display column, which an index on the local FK column cannot serve. Returns
nil when no new indexes are needed."
  (loop 
    with id-fields = (remove-if-not
                       (lambda (f) (getf f :identity))
                       (u:plist-values fields))
    with sole-identity-col = (when (= (length id-fields) 1)
                               (getf (car id-fields) :name-sql))
    for field in (u:plist-values fields)
    for sortable = (getf field :sortable)
    for col = (getf field :name-sql)
    for unique-p = (getf field :unique)
    when (and sortable col
           (not (getf field :target))
           (not unique-p)
           (not (equal col sole-identity-col)))
    collect (format nil
              "create index if not exists ix_~a_~a ~
                           on ~a (~a)"
              table col table col)))

(defun create-table-sql (table fields)
  (let ((identity-fields (remove-if-not
                           (lambda (f) (getf f :identity))
                           (u:plist-values fields))))
    (list
      :table (format
               nil
               "~%create table if not exists ~a (~%    ~{~a~^,~%    ~}~%)~%"
               table
               (mapcar
                 (lambda (field) (getf field :create-sql))
                 (remove-if-not
                   (lambda (field) (getf field :column))
                   (u:plist-values fields))))
      :trigger (updated-at-trigger-sql table)
      :index (when identity-fields
               (format nil
                 "create unique index if not exists ix_~a_identity ~
                on ~a (~{~a~^, ~})"
                 table table
                 (mapcar (lambda (f) (getf f :name-sql)) identity-fields)))
      :sort-index (sort-index-ddl table fields))))

(defun filtered-fields (fields keys)
  "Returns field key and definition for fields that have non-NIL values for all
KEYS."
  (loop
    for field-key in fields by #'cddr
    for field-def in (cdr fields) by #'cddr
    when (every (lambda (k) (getf field-def k)) keys)
    append (list field-key field-def)))

(defun fields-attribute (fields have-keys &optional attribute)
  "Returns a list of cons pairs of field key and the value of ATTRIBUTE for
fields that have non-NIL values for all HAVE-KEYS."
  (loop with some-fields = (filtered-fields fields have-keys)
    for field-key in some-fields by #'cddr
    for field-def in (cdr some-fields) by #'cddr
    collect
    (cons
      field-key
      (if attribute
        (getf field-def attribute)
        field-def))))

(defun dml-fields (fields)
  ":private: Fields eligible for main DML column lists: every field except the
injected timestamps :created-at / :updated-at. A presentation override adds :ui
to either timestamp, which the (:column :ui) selection in insert-sql /
update-sql would enroll in the statements — the timestamps are written by
:default :now (INSERT) and the set_updated_at_column() trigger (UPDATE), never
by client DML. Filtering by explicit key, not :base-field (nothing rejects an
author-spelled :base-field t, so the flag test is not provably scoped to the
injection); the key filter cannot change any other field's DML. :id's DML
presence (base-dropped on INSERT, retained on INSERT for rt_ types, appended on
every UPDATE) does not route through this helper."
  (loop
    for field-key in fields by #'cddr
    for field-def in (cdr fields) by #'cddr
    unless (member field-key '(:created-at :updated-at))
    append (list field-key field-def)))

(defun joiner-fk-columns (model joiner-type-key)
  "Return (field-key . name-sql) pairs for JOINER-TYPE-KEY's :target columns
only."
  (fields-attribute
    (u:tree-get model joiner-type-key :fields)
    '(:target)
    :name-sql))

(defun insert-keys (model type-key)
  (loop
    with fields = (u:tree-get model type-key :fields)
    and base = (u:tree-get model type-key :base)
    for field-key in fields by #'cddr
    for field-def in (cdr fields) by #'cddr
    for source-table = (u:tree-get field-def :source :table)
    when (getf field-def :join-table)
    collect field-key into keys
    finally (return
              (if base
                (cons :main keys)
                (append '(:resource :main) keys)))))

(defun insert-sql (model type-key)
  (loop
    with fields = (u:tree-get model type-key :fields)
    with insert-keys = (insert-keys model type-key)
    with res-columns = (list
                         (cons
                           :name
                           (u:tree-get model
                             :resources :fields :name :name-sql)))
    with main-columns = (cons '(:id . "id")
                          (fields-attribute
                            (dml-fields fields) '(:column :ui)
                            :name-sql))
    with sql = "insert into ~a (~{~a~^, ~}) values (~{~a~^, ~}) returning id"
    for key in insert-keys
    for table-key = (case key
                      (:resource :resources)
                      (:main type-key)
                      (otherwise (u:tree-get fields key :join-table)))
    for table-name = (table-name table-key (built-in-p table-key model))
    for table-cols = (case key
                       (:resource res-columns)
                       (:main (if (u:tree-get model table-key :base)
                                (cdr main-columns)
                                main-columns))
                       (otherwise (joiner-fk-columns model table-key)))
    append (list key (cons
                       (format nil sql
                         table-name
                         (mapcar #'cdr table-cols)
                         (placeholders table-cols))
                       (mapcar #'car table-cols)))))

(defun update-keys (model type-key)
  (loop
    with fields = (u:tree-get model type-key :fields)
    and base = (u:tree-get model type-key :base)
    for field-key in fields by #'cddr
    for field-def in (cdr fields) by #'cddr
    for join-table = (getf field-def :join-table)
    when join-table
    append (list field-key join-table)
    into keys
    finally (return (append (list :main type-key) keys))))

(defun update-sql (model type-key)
  (loop
    with fields = (u:tree-get model type-key :fields)
    with update-keys = (update-keys model type-key)
    with columns = (fields-attribute
                     (dml-fields fields) '(:column :ui) :name-sql)
    with main-sql = "update ~a set ~{~a = ~a~^, ~} where id = $~d"
    with delete-sql = "delete from ~a where ~{~a = ~a~^ and ~}"
    with insert-sql = "insert into ~a (~{~a~^, ~}) values (~{~a~^, ~})"
    for key in update-keys by #'cddr
    for table in (cdr update-keys) by #'cddr
    for table-name = (table-name table (built-in-p table model))
    for table-cols = (case key
                       (:main columns)
                       (otherwise (joiner-fk-columns model table)))
    for sql = (case key
                (:main main-sql)
                (otherwise (list
                             :insert insert-sql
                             :delete delete-sql)))
    append
    (list key (case key
                (:main
                  (cons
                    (format nil sql
                      table-name
                      (u:zip
                        (mapcar #'cdr table-cols)
                        (placeholders table-cols))
                      (1+ (length table-cols)))
                    (append (mapcar #'car table-cols) '(:id))))
                (t
                  (list
                    :delete (cons
                              (format nil (getf sql :delete)
                                table-name
                                (u:zip
                                  (mapcar #'cdr table-cols)
                                  (placeholders table-cols))
                                (mapcar #'car table-cols))
                              (mapcar #'car table-cols))
                    :insert (cons
                              (format nil (getf sql :insert)
                                table-name
                                (mapcar #'cdr table-cols)
                                (placeholders table-cols))
                              (mapcar #'car table-cols))))))))

(defun table-column (model type-key field-key)
  (let* ((type-def (u:tree-get model type-key))
          (built-in (u:tree-get type-def :built-in))
          (field-def (u:tree-get type-def :fields field-key))
          (table-name (table-name type-key built-in))
          (column-name (column-name model type-key field-key field-def))
          (column-list (list table-name column-name))
          (column-string (format nil "~{~a~^.~}" column-list))
          (alias-list (list table-name column-name))
          (alias-string (format nil "~{~a~^_~}" alias-list)))
    (values column-string alias-string)))

(defun table-columns (model type-key)
  (loop
    with fields = (u:tree-get model type-key :fields)
    for field-key in fields by #'cddr
    for field-def in (cdr fields) by #'cddr
    for (column alias) = (multiple-value-bind (c a)
                           (table-column model type-key field-key)
                           (list c a))
    when (getf field-def :column)
    collect (list
              :table type-key
              :field-key field-key
              :alias alias
              :alias-key (u:make-keyword alias)
              :column column
              :column-key (u:make-keyword column))))

(defun max-string-width (strings)
  (loop for s in strings
    for l = (length s)
    for max = l then (if (> l max) l max)
    finally (return max)))

(defun formatted-table-columns (model type-keys)
  (loop for type-key in type-keys
    for table-columns = (table-columns model type-key)
    for cc = (mapcar (lambda (c) (getf c :column)) table-columns)
    for aa = (mapcar (lambda (c) (getf c :alias)) table-columns)
    append cc into columns
    append aa into aliases
    finally (let* ((width (max-string-width columns))
                    (format-string (format nil "~~~da" width))
                    (fcolumns (mapcar
                                (lambda (s) (format nil format-string s))
                                columns)))
              (return
                (mapcar
                  (lambda (a b) (format nil "~a ~b" a b))
                  fcolumns aliases)))))

(defun find-table-xrefs (model view-tables table)
  ":private: Returns a list of xrefs that connect TABLE to any table in
VIEW_TABLES. An xref describes a connection between two tables and looks like
this:
    (:source source-table-key
     :source-field source-field-key
     :target target-table-key)"
  (loop with fields = (u:tree-get model table :fields)
    for field-key in fields by #'cddr
    for field-def in (cdr fields) by #'cddr
    for target = (getf field-def :target)
    when (and target (member target view-tables))
    collect (list
              :source table
              :source-field field-key
              :target target)))

(defun xref-joinable-p (source target joined-tables)
  ":private: T when exactly one of SOURCE / TARGET is in JOINED-TABLES. An edge
with both endpoints joined is a redundant second path to a table that is already
reachable; an edge with neither endpoint joined cannot become a join clause yet."
  (and (or (member source joined-tables)
         (member target joined-tables))
    (not (and (member source joined-tables)
           (member target joined-tables)))))

(defun find-joinable-xref-connecting (table xrefs joined-tables base-table)
  ":private: Returns the first xref where TABLE is either :source or :target and
exactly one of the xref's endpoints is already joined. When several edges
qualify, an edge whose already-joined endpoint is BASE-TABLE (the view's first
table) wins, so a satellite with FKs into several joined tables joins through
the view subject rather than a sibling satellite. Edges whose endpoints are both
joined (a redundant second path to an already-reachable table) are skipped, not
consumed."
  (labels ((touching-p (xref)
             (or (equal (getf xref :source) table)
               (equal (getf xref :target) table)))
            (joinable-p (xref)
              (xref-joinable-p (getf xref :source)
                (getf xref :target) joined-tables))
            (base-anchor-p (xref)
              (and (or (equal (getf xref :source) base-table)
                     (equal (getf xref :target) base-table))
                (joinable-p xref))))
    (or (find-if
          (lambda (x) (and (touching-p x) (base-anchor-p x)))
          xrefs)
      (find-if
        (lambda (x) (and (touching-p x) (joinable-p x)))
        xrefs))))

(defun ordered-xrefs (model view-tables)
  ":private: Returns a list of xrefs in the context of VIEW-TABLES. The xrefs
are returned in the proper order, such that when they're used serially to create
join clauses, any external references point to tables that have already been
joined.

The walk processes VIEW-TABLES in order and, for each table NOT yet joined,
consumes the first remaining edge that touches it and has exactly one endpoint
already joined, preferring an edge anchored at the view's first table. A table
that an earlier turn already joined (as an edge's far endpoint) gets no turn:
consuming another edge for it would re-join it through a second path and steal
the edge a later table needs (the modelbank :ratings shape: :models joined via
ratings.rating_model, then :models' own model_user edge would wrongly claim
:users). Redundant edges (both endpoints joined, a second path to an
already-reachable table) are skipped naturally: no unjoined table claims them.

Because a table's turn only sees edges with exactly one endpoint joined, the
join column chosen for a satellite depends on which edges remain, not on field
declaration order within a type: :ratings (:model ... :user ...) and
:ratings (:user ... :model ...) compile to the same view SQL.

MVP limitation: this ordering works for linear chains (A->B->C), star
patterns (A<-B, A<-C), and fan-in shapes with redundant edges. It can
still starve a table in diamond patterns (A->B, A->C, B->D, C->D) where a
table is reachable only via two paths and the :tables order never yields
a joinable edge for it. This is acceptable for the MVP."
  (loop for table in view-tables
    append (find-table-xrefs model view-tables table) into xrefs
    finally
    (return
      (loop
        with remaining-xrefs = (u:deep-copy xrefs)
        with joined-tables = (list (car view-tables))
        with base-table = (car view-tables)
        for j-table in view-tables
        for j-xref = (unless (member j-table joined-tables)
                       (find-joinable-xref-connecting j-table
                         remaining-xrefs joined-tables base-table))
        when j-xref
        do (setf remaining-xrefs (remove j-xref remaining-xrefs :test #'equal))
        and do (pushnew (if (member (getf j-xref :source) joined-tables)
                          (getf j-xref :target)
                          (getf j-xref :source))
                 joined-tables)
        and collect j-xref))))

(defun xref-reversed (source target joined-tables)
  ":private: Sometimes, when creating a join clause from xrefs, the source table
is joined. Other times, the source table has already been joined and instead the
target table must be joined. This function returns a boolean value that
indicates if the xref's source and target tables should be reversed. SOURCE is
the source table from the xref. TARGET is the target table from the xref.
JOINED-TABLES is a list of tables that have already been joined."
  (cond
    ((and
       (member source joined-tables)
       (not (member target joined-tables)))
      t)
    ((and
       (not (member source joined-tables))
       (member target joined-tables))
      nil)
    (t (error "Cannot determine join direction: neither or both of source ~
(~s) and target (~s) are in the already-joined tables ~s"
         source target joined-tables))))

(defun view-join-edges (model view-def)
  "The flat view's join tree, in SQL order. Following a held FK is to-one."
  (loop
    with view-tables = (u:deep-copy (getf view-def :tables))
    with joined-tables = (list (car view-tables))
    for xref in (ordered-xrefs model view-tables)
    for source = (getf xref :source)
    for target = (getf xref :target)
    for source-field = (getf xref :source-field)
    for reversed = (xref-reversed source target joined-tables)
    for join-table = (if reversed
                       (u:tree-get model target :table-name)
                       (u:tree-get model source :table-name))
    for join-field = (if reversed
                       "id"
                       (u:tree-get model source :fields source-field :name-sql))
    for target-table = (if reversed
                         (u:tree-get model source :table-name)
                         (u:tree-get model target :table-name))
    for target-field = (if reversed
                         (u:tree-get model source :fields source-field :name-sql)
                         "id")
    for join = (format nil "left join ~a on ~a.~a = ~a.~a"
                 join-table join-table join-field target-table target-field)
    for child = (if reversed target source)
    collect (list :child child :parent (if reversed source target)
              :child-column join-field :parent-column target-field
              :many (not reversed) :join join)
    do (push child joined-tables)))

(defun view-sql (model view-def)
  "Select all aliased columns of the flat left join."
  (let ((tables (getf view-def :tables)))
    (format nil "~%select~%~{  ~a~^,~%~}~%from ~{~a~^~%  ~}"
      (formatted-table-columns model tables)
      (cons (u:tree-get model (car tables) :table-name)
        (loop for edge in (view-join-edges model view-def)
          collect (getf edge :join))))))

(defun hydrate-plan (model view-def)
  "Index columns by alias. A segment is named by its nearest many child,
or the root for the trunk. Paths include ancestors across segment boundaries."
  (let* ((tables (getf view-def :tables))
         (root (car tables))
         (edges (view-join-edges model view-def))
         (paths (list root nil))
         (segments (list root root))
         (columns nil))
    (loop for edge in edges
      for child = (getf edge :child) for parent = (getf edge :parent)
      do (setf (getf paths child) (cons child (getf paths parent))
           (getf segments child)
           (if (getf edge :many) child (getf segments parent))))
    (dolist (table tables)
      (unless (getf segments table)
        (return-from hydrate-plan (list :reason :unresolved-path :table table)))
      (dolist (column (table-columns model table))
        (let ((alias (getf column :alias-key)))
          (when (getf columns alias)
            (return-from hydrate-plan (list :reason :ambiguous-alias)))
          (setf (getf columns alias)
            (list :segment (getf segments table) :path (getf paths table)
              :select (format nil "~a ~a" (getf column :column)
                        (getf column :alias)))))))
    (list :root root :from (u:tree-get model root :table-name)
      :edges edges :columns columns)))

(defun phase-a-join-sql (model view-def)
  ":private: Returns Phase A SQL for join-filter pushdown: SELECT DISTINCT
<base-table>.id with the same FROM/JOIN structure as VIEW-SQL but selecting
only the base table's id column. Used when request-time filters reference
joined tables or the sort field is a :target field (the joined-column sort)."
  (loop
    with view-tables = (u:deep-copy (getf view-def :tables))
    with joined-tables = (list (car view-tables))
    for xref in (ordered-xrefs model view-tables)
    for source = (getf xref :source)
    for target = (getf xref :target)
    for source-field = (getf xref :source-field)
    for reversed = (xref-reversed source target joined-tables)
    for join-table = (if reversed
                       (u:tree-get model target :table-name)
                       (u:tree-get model source :table-name))
    for join-field = (if reversed
                       "id"
                       (u:tree-get model source :fields source-field :name-sql))
    for target-table = (if reversed
                         (u:tree-get model source :table-name)
                         (u:tree-get model target :table-name))
    for target-field = (if reversed
                         (u:tree-get model source :fields source-field :name-sql)
                         "id")
    for join = (format nil "left join ~a on ~a.~a = ~a.~a"
                 join-table join-table join-field target-table target-field)
    collect join into joins
    do (push (if reversed target source) joined-tables)
    finally
    (let ((first-table (u:tree-get model (car view-tables) :table-name)))
      (return
        (format nil "select distinct ~a.id from ~{~a~^~%  ~}"
          first-table (cons first-table joins))))))

(defun delete-sql (model type-key)
  (let* ((base (u:tree-get model type-key :base))
          (table-name (table-name type-key (built-in-p type-key model))))
    (if base
      (list (format nil "delete from ~a where id = $1" table-name) :id)
      (list "delete from resources where id = $1" :id))))

(defun search-sql (model type-key)
  (loop with fields = (u:tree-get model type-key :fields)
    and table-name = (table-name type-key (built-in-p type-key model))
    for field-key in fields by #'cddr
    for field-def in (cdr fields) by #'cddr
    for column = (getf field-def :name-sql)
    when (getf field-def :identity)
    collect field-key into keys
    and collect column into cols
    finally
    (return
      (when keys
        (cons
          (format nil "select id from ~a where ~{~a = ~a~^ and ~}"
            table-name
            (u:zip cols (placeholders cols)))
          keys)))))

(defun value-sql (value field-type-key &key quote)
  (case field-type-key
    (:boolean (case value
                (:true (if quote "'true'" "true"))
                (:false (if quote "'false'" "false"))
                (otherwise (error "Unsupported boolean value '~a'" value))))
    (:integer (cond
                ((equal value :null) nil)
                ((integerp value) value)
                (t (error "Invalid integer value '~a'" value))))
    ;; :real and :password are the *field-types* spellings of the float
    ;; and text SQL types; compile-field hands the author's raw type here,
    ;; so a defaulted :real or :password field needs these arms.
    ((:float :real) (cond
                      ((equal value :null) nil)
                      ((numberp value) value)
                      (t (error "Invalid float value '~a'" value))))
    (:timestamp (cond
                  ((equal value :null) nil)
                  ((equal value :now) "now()")
                  ((and
                     (stringp value)
                     (re:scan *timestamp-regex* value))
                    (if quote (format nil "'~a'" value) value))
                  (t (error "Invalid timestamp string '~a'" value))))
    ((:text :password) (cond
                         ((equal value :null) nil)
                         ((stringp value)
                           (if quote (format nil "'~a'" value) value))
                         (t (error "Invalid text value '~a'" value))))
    (:uuid (cond
             ((equal value :null) nil)
             ((equal value :generate-uuid) "uuid_generate_v4()")
             ((and
                (stringp value)
                (re:scan *uuid-regex* value))
               value)
             (t (error "Invalid UUID value '~a'" value))))
    (otherwise (error "Unknown FIELD-TYPE-KEY '~a'" field-type-key))))

(defun field-source (model type-key field-key field-def name-key)
  (let* ((source (or
                   (getf field-def :source)
                   (when (getf field-def :column)
                     `(:view :main :column ,name-key :agg :first))))
          (source-table (getf source :table))
          (t-key (if source-table source-table type-key))
          (f-key (getf source :column))
          (internal (or (u:tree-get model type-key :internal)
                      (u:tree-get model type-key :join-table))))
    (if internal
      source
      (progn
        (when (and
                t-key
                f-key
                (not (or
                       (u:tree-get model t-key :fields f-key)
                       (member f-key (default-fields :keys-only t)))))
          (error "Unknown field at ~(~s~) :fields ~(~s~) :source ~(~s~)"
            type-key field-key f-key))
        (when (and source t-key (not f-key))
          (error ":column spec missing from field ~(~s~) ~(~s~) :source"
            type-key field-key))
        source))))

(defun compile-validations (model type-key field-key)
  (let ((vfs (resolve-hook-list
               (u:tree-get model type-key :fields
                 field-key :validations)
               :kind :validation
               :type-key type-key
               :field-key field-key)))
    (push #'v-type vfs)
    (when (u:tree-get model type-key :fields field-key :required)
      (push #'v-required vfs))
    (when (u:tree-get model type-key :fields field-key :ui :options)
      (push #'v-options vfs))
    vfs))

(defparameter *lifecycle-keys*
  '(:pre-create :post-create
     :pre-update :post-update
     :pre-delete :post-delete))

(defun html-bearing-type-p (model type-key)
  ":private: T when TYPE-KEY is an ordinary writable type whose own
field declares :ui (:widget :html) — the raw model's, never a page
overlay's (a page's writer is the content type's, and a plain text
source projected as HTML is cleaned on read, its column untouched)."
  (let ((type-def (getf model type-key)))
    (and (not (getf type-def :page))
      (not (getf type-def :rollup))
      (loop for field-def in (cdr (getf type-def :fields)) by #'cddr
        thereis (eq (u:tree-get field-def :ui :widget) :html)))))

(defun compile-lifecycle-hooks (model type-key)
  "Resolve all lifecycle slots for TYPE-KEY into lists of functions. Returns a
plist of :key → function-list for each lifecycle slot that has a value in the
model, plus the engine's HTML sanitizer (sanitize-html-fields-hook)
last on :pre-create and :pre-update of a type that declares :widget
:html."
  ;; Compile-time validation of :compose-string placeholders
  (loop for key in *lifecycle-keys*
    for raw = (getf (getf model type-key) key)
    when raw
    do (dolist (form (if (listp raw) raw (list raw)))
         (when (and (consp form) (eq (car form) :compose-string))
           (let ((fmt (getf (cdr form) :format))
                  (into (getf (cdr form) :into)))
             (valid-compose-placeholders type-key fmt into model)))))
  (let ((hooks
          (loop for key in *lifecycle-keys*
            for raw = (getf (getf model type-key) key)
            when raw
            append (list key
                     (if (listp raw)
                       ;; A list of hook forms — resolve each
                       (resolve-hook-list raw
                         :kind :lifecycle
                         :type-key type-key)
                       ;; Single form (function, keyword, or plist)
                       (resolve-hook-list (list raw)
                         :kind :lifecycle
                         :type-key type-key))))))
    (if (html-bearing-type-p model type-key)
      (append
        (loop for (key value) on hooks by #'cddr
          unless (member key '(:pre-create :pre-update))
          append (list key value))
        (list :pre-create
              (append (getf hooks :pre-create)
                (list #'sanitize-html-fields-hook))
              :pre-update
              (append (getf hooks :pre-update)
                (list #'sanitize-html-fields-hook))))
      hooks)))

(defun write-to (model type-key field-key field-def)
  (let ((wt (getf field-def :write-to)))
    (when wt
      (unless (u:plistp wt)
        (error "The ~s ~s :write-to value must be a proper plist"
          type-key field-key))
      (unless (u:has (u:plist-keys wt) :table)
        (error "The ~s ~s :write-to value must include a :table key"
          type-key field-key))
      (let ((to-table (getf wt :table)))
        (unless (and
                  (u:tree-get model to-table)
                  (not (u:tree-get model to-table :internal)))
          (error "The ~s ~s :write-to :table value must be an existing type ~
                  and not :internal" type-key field-key))
        (unless (u:has (u:plist-values wt) :value)
          (error "The ~s ~s :write-to value must include a field with with ~
                :value as its value tag." type-key field-key))
        (loop for k in wt by #'cddr
          unless (or (equal k :table) (u:tree-get model to-table :fields k))
          do (error "The ~s ~s :write-to key ~s doesn't exist in :write-to ~
                     :table ~s" type-key field-key k to-table))
        (loop
          for k in wt by #'cddr
          for v in (cdr wt) by #'cddr
          unless (or (equal k :table) (u:has '(:this :user :value) v))
          do (error "The ~s ~s :write-to key ~s must have a value of ~
                     :this, :user, or :value. Unknown value ~s"
               type-key field-key k v))
        (loop with fields = (u:tree-get model to-table :fields)
          and wt-keys = (u:plist-keys wt)
          for k in fields by #'cddr
          for v in (cdr fields) by #'cddr
          when (and (getf v :identity) (not (u:has wt-keys k)))
          do (error "The ~s ~s :write-to value is missing required ~s ~
                     identity field ~s"
               type-key field-key to-table k))
        wt))))

(defun valid-target (model type-key old-field-key field-def)
  "Validates the :target of FIELD-DEF and returns it. OLD-FIELD-KEY is the
pre-rename field key: compile-fields renames a joiner's :reference key to
:<singular-target>-id after this check, so the joiner spelling is visible here.
Targets must have exactly one identity field, with one narrow storage-edge
carve-out: a pre-rename :reference field declared on a type that is a joiner
(:is-joiner t) or internal may target a type with zero author-declared identity
fields — the joiner row stores bare UUIDs and no display resolution ever runs
on that edge (fe-fields never sees it; the write path never names its identity
column). A field merely named :reference on an ordinary type does not qualify,
and a joiner :reference to a multi-identity target still fails. Target
existence is required on every path. Signals plain error."
  (let ((target (getf field-def :target)))
    (when target
      (unless (u:has (u:plist-keys model) target)
        (error "Unknown target ~s in type ~s, field ~s"
          target type-key old-field-key))
      (let ((joiner-reference-p
              (and (equal old-field-key :reference)
                (or (getf (getf model type-key) :is-joiner)
                  (getf (getf model type-key) :internal)))))
        (loop with fields = (u:tree-get model target :fields)
          for f-key in fields by #'cddr
          for f-def in (cdr fields) by #'cddr
          when (getf f-def :identity) count f-key into id-field-count
          finally
          (unless (or (= id-field-count 1)
                  (and (zerop id-field-count) joiner-reference-p))
            (error "Field ~s of type ~s targets type ~s, which has ~d identity ~
                fields. However, targets must have exactly 1 identity field."
              old-field-key type-key target id-field-count))))
      target)))

(defun humanize-field-key (field-key)
  "Convert a field key like :average-rating into a human label like \"Average
Rating\". Splits on dashes and underscores, capitalizes each word, and joins
with spaces."
  (let ((name (string-downcase (string field-key))))
    (with-output-to-string (out)
      (loop
        with capitalize-next = t
        for ch across name
        do
        (cond
          ((or (char= ch #\-) (char= ch #\_))
            (write-char #\Space out)
            (setq capitalize-next t))
          (capitalize-next
            (write-char (char-upcase ch) out)
            (setq capitalize-next nil))
          (t
            (write-char ch out)))))))

(defun valid-ui-keys (ui)
  "Reject dead :ui key aliases (with their migration hint), then reject any key
not in *ui-keys* (the closed set). Signals via report-e."
  (loop for bad-key in '(:render-as :input-type :form-control)
    when (u:has (u:plist-keys ui) bad-key)
    do (report-e "valid-ui-keys"
         "Rejected key ~s found on :ui plist. ~
          Use :widget instead."
         ~bad-key))
  (loop for key in (u:plist-keys ui)
    unless (member key *ui-keys*)
    do (report-e "valid-ui-keys"
         "Unknown :ui key ~s. Legal keys: ~{~a~^, ~}."
         ~key ~*ui-keys*)))

(defun valid-widget-value (widget)
  "Check that WIDGET is a known widget keyword. Signals via report-e if not."
  (unless (member widget *widgets*)
    (report-e "valid-widget-value"
      "Unknown :widget ~s. Must be one of: ~{~a~^, ~}."
      ~widget ~*widgets*)))

(defun valid-read-only-value (ui)
  "Check that :read-only, if present, is t or nil. Signals via report-ve
otherwise."
  (let ((ro (getf ui :read-only :missing)))
    (unless (or (eq ro :missing) (eq ro t) (null ro))
      (report-ve "valid-read-only-value"
        ":read-only must be t or nil, got ~s."
        ~ro))))

(defun valid-hide-label-value (ui)
  "Check that :hide-label, if present, is nil, t, or a member of
*hide-label-scopes* (:add, :update, :view, :everywhere). Absent and nil mean
shown; t is the deprecated alias for :everywhere, accepted verbatim and never
normalized. Signals via report-ve otherwise."
  (let ((hl (getf ui :hide-label :missing)))
    (unless (or (eq hl :missing) (eq hl t) (null hl)
                (member hl *hide-label-scopes*))
      (report-ve "valid-hide-label-value"
        ":hide-label must be nil, t or one of ~{~s~^, ~}, got ~s."
        ~*hide-label-scopes* ~hl))))

(defun label-hidden-on-form-p (value form)
  "T when a field's :hide-label VALUE hides its label on FORM, else nil.
VALUE is the :hide-label value as compiled: absent (:missing), nil, t,
:everywhere, or one of the scopes :add / :update / :view. FORM is one of the
*forms* keys :add-form, :update-form, :view-form. t (the deprecated alias)
and :everywhere answer T on every form; each scope answers T on its own form
alone; nil, :missing and any unknown value answer nil — the label shows.
Never test :hide-label with bare truthiness: :add and :update are non-nil on
the forms that do not hide."
  (case value
    ((t :everywhere) t)
    (:add (eq form :add-form))
    (:update (eq form :update-form))
    (:view (eq form :view-form))
    (t nil)))

(defun valid-hidden-by-default-value (ui)
  "Check that :hidden-by-default, if present, is t or nil. Signals via
report-ve otherwise."
  (let ((hbd (getf ui :hidden-by-default :missing)))
    (unless (or (eq hbd :missing) (eq hbd t) (null hbd))
      (report-ve "valid-hidden-by-default-value"
        ":hidden-by-default must be t or nil, got ~s."
        ~hbd))))

(defun valid-help-value (ui)
  "Check that :help, if present, is a non-blank string (blank renders an empty
panel). Signals via report-ve otherwise. The :missing sentinel is load-bearing:
getf cannot tell absent from present-nil, and present-nil must fail as a
non-string."
  (let ((help (getf ui :help :missing)))
    (unless (eq help :missing)
      (unless (stringp help)
        (report-ve "valid-help-value"
          ":help must be a string, got ~s."
          ~help))
      (unless (> (length (string-trim
                           '(#\space #\tab #\newline #\return) help))
                 0)
        (report-ve "valid-help-value"
          ":help must not be blank."
          ~help)))))

(defun valid-options-value (ui)
  "Check :options on :ui: non-empty list of non-empty strings; only legal with
:widget :select."
  (let ((options (getf ui :options :missing)))
    (unless (eq options :missing)
      (unless (and (listp options)
                options
                (every (lambda (s)
                         (and (stringp s) (plusp (length s))))
                  options))
        (report-ve "valid-options-value"
          ":options must be a non-empty list of non-empty ~
           strings, got ~a"
          ~options))
      (let ((widget (getf ui :widget)))
        (unless (eq widget :select)
          (report-e "valid-options-value"
            ":options is only valid with :widget :select, got ~s"
            ~widget))))))

(defun valid-label-value (ui)
  "Check that :label, if present, is a string. Signals via report-ve otherwise."
  (let ((label (getf ui :label :missing)))
    (unless (or (eq label :missing) (stringp label))
      (report-ve "valid-label-value"
        ":label must be a string, got ~s."
        ~label))))

(defun valid-open-label-value (field-key ui)
  "Only :link takes an :open-label. A present nil is not an omission."
  (when (member :open-label (u:plist-keys ui))
    (let ((label (getf ui :open-label)))
      (unless (and (stringp label) (plusp (length (u:trim label))))
        (report-ve "valid-open-label-value"
          ":open-label on field ~s must be a non-blank string."
          ~field-key label)))
    (unless (eq (getf ui :widget) :link)
      (report-e "valid-open-label-value"
        ":open-label on field ~s is only valid with :widget :link."
        ~field-key))))

(defun valid-precision-value (ui)
  "Check that :precision, if present, is a number (no type gate; it is a display
hint consumed by toFixed). Signals via report-ve otherwise."
  (let ((precision (getf ui :precision :missing)))
    (unless (or (eq precision :missing) (numberp precision))
      (report-ve "valid-precision-value"
        ":precision must be a number, got ~s."
        ~precision))))

(defun valid-table-value (ui)
  "Check that :table, if present, is a keyword. The key stays authorable even
though fe-fields overwrites it on the wire. Signals via report-ve otherwise."
  (let ((table (getf ui :table :missing)))
    (unless (or (eq table :missing) (keywordp table))
      (report-ve "valid-table-value"
        ":table must be a keyword, got ~s."
        ~table))))

(defun valid-directory-type-value (ui &key image-upload-path-p)
  "Check :directory-type on :ui: a keyword, and only legal with :widget
:file-path or :widget :image on a :path t leaf field (the :options / :select
precedent). Existence of the named type is checked in compile-field, which sees
the model. Signals via report-ve / report-e otherwise."
  (let ((directory-type (getf ui :directory-type :missing)))
    (unless (eq directory-type :missing)
      (unless (keywordp directory-type)
        (report-ve "valid-directory-type-value"
          ":directory-type must be a keyword, got ~s."
          ~directory-type))
      (let ((widget (getf ui :widget)))
        (unless (or (eq widget :file-path)
                  (and (eq widget :image) image-upload-path-p))
          (report-e "valid-directory-type-value"
            ":directory-type is only valid with :widget :file-path or ~
             :widget :image on a :path t leaf field, got ~s"
            ~widget))))))

(defun valid-caption-value (field-key ui)
  "Check :caption on :ui: a keyword, and only legal with :widget :image
or :image-list (the :directory-type precedent). Existence and storage of the
named field are checked in compile-field (valid-caption-field), which sees the
model. The :missing sentinel is load-bearing: a present nil must fail as a
non-keyword, and getf cannot tell absent from present-nil. Signals via report-ve
for the value and report-e for the widget scope otherwise."
  (let ((caption (getf ui :caption :missing)))
    (unless (eq caption :missing)
      (unless (keywordp caption)
        (report-ve "valid-caption-value"
          ":caption on field ~s must be a keyword naming a field, ~
           got ~s."
          ~field-key ~caption))
      (let ((widget (getf ui :widget)))
        (unless (member widget '(:image :image-list))
          (report-e "valid-caption-value"
            ":caption is only valid with :widget :image or ~
             :image-list; field ~s has :widget ~s."
            ~field-key ~widget))))))

(defun filter-with-kind (filter-with)
  "Effective kind of a :filter-with value: the value itself for the bare-keyword
sugar, the :kind entry for the plist form, :invalid for anything else. Does not
signal; valid-filter-with-value is the check.  u:plistp (not bare listp) so this
gate and valid-filter-with-value agree on what a plist is — a dotted or odd list
falls to :invalid there instead of dying inside getf / plist-keys."
  (cond
    ((keywordp filter-with) filter-with)
    ((and (u:plistp filter-with) (keywordp (getf filter-with :kind)))
      (getf filter-with :kind))
    (t :invalid)))

(defun valid-filter-with-value (ui)
  "Check :filter-with, if present. Two author shapes per kind: the bare keyword
:filter-with :boolean / :filter-with :reference / :filter-with :date (sugar, no
default) and the plist (:kind <kind> [tail]) — the tail is per-kind
(:boolean: optional :default :true / :false, where Any is the omitted default
and is not spellable; :reference and :date: empty — a reference filter starts
unfiltered and a date range starts with no active range, so every tail key is
rejected).  The tail key set is closed (:kind, :default); :kind must be in
*filter-with-kinds*. Signals via report-ve otherwise."
  (let ((fw (getf ui :filter-with :missing)))
    (unless (eq fw :missing)
      (cond
        ((keywordp fw)
          (unless (member fw *filter-with-kinds*)
            (report-ve "valid-filter-with-value"
              ":filter-with ~s is not one of ~{~a~^, ~}."
              ~fw ~*filter-with-kinds*)))
        ((not (u:plistp fw))
          (report-ve "valid-filter-with-value"
            ":filter-with must be :boolean, :reference, :date, or a plist ~
             like (:kind :boolean :default :true), got ~s."
            ~fw))
        (t
          (let ((kind (getf fw :kind))
                (default (getf fw :default :missing))
                (legal '(:kind :default)))
            (unless kind
              (report-ve "valid-filter-with-value"
                ":filter-with plist requires :kind, got ~s." ~fw))
            (unless (member kind *filter-with-kinds*)
              (report-ve "valid-filter-with-value"
                ":filter-with kind ~s is not one of ~{~a~^, ~}."
                ~kind ~*filter-with-kinds*))
            (dolist (key (u:plist-keys fw))
              (unless (member key legal)
                (report-ve "valid-filter-with-value"
                  "Unknown :filter-with key ~s. Legal keys: ~{~a~^, ~}."
                  ~key ~legal)))
            (case kind
              (:boolean
                (unless (eq default :missing)
                  (unless (member default '(:true :false))
                    (report-ve "valid-filter-with-value"
                      ":filter-with :default must be :true or :false ~
                       (Any is the omitted default and not spellable); ~
                       got ~s."
                      ~default))))
              (:date
                ;; A date range has no v1 tail: no :default, and no
                ;; future kind's new legal tail may silently open one.
                (dolist (key (u:plist-keys fw))
                  (unless (eq key :kind)
                    (report-ve "valid-filter-with-value"
                      ":filter-with :date takes no tail key (~s); ~
                       a date range starts with no active range. Got ~s."
                      ~key ~fw))))
              (:reference
                ;; No tail key at all — not just :default; a future
                ;; kind's new legal tail must not silently open one
                ;; on :reference.
                (dolist (key (u:plist-keys fw))
                  (unless (eq key :kind)
                    (report-ve "valid-filter-with-value"
                      ":filter-with :reference takes no tail key (~s); ~
                       a reference filter starts unfiltered. Got ~s."
                      ~key ~fw)))))))))))

(defparameter *enabled-when-operators*
  '(:eq :ne :gt :lt :gte :lte :in :not-in)
  "Closed operator set for :ui :enabled-when rows. The request-filter
operator table minus the wire-only members (:like family, :has-all —
deferred out of v1 per plan review; widening later is additive).")

(defun enabled-when-row-p (row)
  ":private: T when ROW has the (:field :op :value) enabled-when shape:
a proper 3-list with a keyword field key and an operator in the closed
set. Value shape is enabled-when-value-ok-p's job."
  (and
    (listp row)
    (null (nthcdr 3 row))
    (keywordp (first row))
    (keywordp (second row))
    (member (second row) *enabled-when-operators*)))

(defun enabled-when-value-ok-p (op value)
  ":private: T when VALUE matches OP's compile-time shape, the
filter-value-type-p split minus the wire-only :null member allowances
(:enabled-when never crosses JSON as a filter). Scalars for :eq … :lte;
non-empty proper lists for :in / :not-in."
  (if (member op '(:in :not-in))
    (and (listp value) value (null (last value)))
    (not (or (listp value) (symbolp value)))))

(defun valid-enabled-when-value (field-key ui)
  ":private: Value-grammar gate for the :ui (:enabled-when …) subkey, the
valid-filter-with-value slot: rows are (<field> <op> <value>) triples
AND-composed; a non-empty proper list is required (empty () is vacuously
true under AND yet reads like a gate); operators are the closed v1 set
(the :like family and :has-all are deferred, not aliases); values are
scalars for :eq … :lte and non-empty proper lists for :in / :not-in.
Field existence is valid-enabled-when-fields's job (it sees the type's
field vocabulary). Signals report-e otherwise."
  (let ((rows (getf ui :enabled-when)))
    (when rows
      (unless (and (listp rows) rows (every #'listp rows))
        (report-e "valid-enabled-when-value"
          ":enabled-when on field ~s must be a non-empty list of ~
           (<field> <op> <value>) rows; nil, (), a single row, and ~
           non-lists are compile errors."
          ~field-key))
      (dolist (row rows)
        (unless (enabled-when-row-p row)
          (report-e "valid-enabled-when-value"
            ":enabled-when row ~s on field ~s is not a (<field> ~
             <op> <value>) triple with an operator in ~s."
            ~row ~field-key ~*enabled-when-operators*))
        (let ((op (second row))
              (value (third row)))
          (unless (enabled-when-value-ok-p op value)
            (report-e "valid-enabled-when-value"
              ":enabled-when row ~s on field ~s has a value that ~
               does not match operator ~s (scalar for :eq … :lte; ~
               non-empty list for :in / :not-in)."
              ~row ~field-key ~op)))))))

(defun valid-enabled-when-fields (field-key type-key rows model)
  ":private: Field-vocabulary gate for :enabled-when rows: each row names
a real field on TYPE-KEY — author fields, synthesized button status
companions (both in MODEL's augmented raw fields by compile time), or a
default field key. Runs from the compile-field finisher, where the
widget-scope (button-only) rule is enforced beside it. Signals
report-e on an unknown field."
  (dolist (row rows)
    (let ((row-field (first row)))
      (unless (or (u:tree-get model type-key :fields row-field)
                (member row-field (default-fields :keys-only t)))
        (report-e "valid-enabled-when-fields"
          ":enabled-when row on field ~s of type ~s names unknown ~
           field ~s."
          ~field-key ~type-key ~row-field)))))

(defun finalize-ui (field-key ui &key image-upload-path-p)
  "Compile-time gate for field :ui plists. Validates keys and widget values, then
injects safe defaults:
  - :widget defaults to :textbox when missing
  - :label defaults to humanized field-key when missing
  - :open-label defaults to \"Open\" on :link only
  - :read-only defaults to t on :image-list and non-path :image when missing

Rejects:
  - Dead keys (:render-as, :input-type, :form-control)
  - Unknown widget values
  - :read-only with non-boolean values
  - :read-only nil on :image-list or non-path :image (post-MVP)
  - :read-only t on :image with IMAGE-UPLOAD-PATH-P true (takes uploads)
  - :help that is not a string, is blank, or rides a :hide-label that hides
    the label on every form (t or :everywhere); a scoped :hide-label compiles
  - :hidden-by-default with non-boolean values"
  ;; Reject dead keys before anything else
  (valid-ui-keys ui)
  ;; Validate :read-only value if present
  (valid-read-only-value ui)
  ;; Validate :hide-label value if present
  (valid-hide-label-value ui)
  ;; Validate :hidden-by-default value if present
  (valid-hidden-by-default-value ui)
  ;; Validate :options shape/widget if present
  (valid-options-value ui)
  ;; Validate per-key values for the remaining checked keys
  (valid-label-value ui)
  (valid-open-label-value field-key ui)
  (valid-precision-value ui)
  (valid-table-value ui)
  (valid-directory-type-value ui :image-upload-path-p image-upload-path-p)
  ;; :caption grammar (keyword, image widget). Runs before the widget
  ;; default is injected, and an image widget is only ever declared, so
  ;; the author's :widget is the one checked.
  (valid-caption-value field-key ui)
  (valid-filter-with-value ui)
  ;; :enabled-when value grammar (operators, row shape, literal shape).
  ;; Runs before the widget default is injected so a button without an
  ;; explicit :widget still reports the author's rows, and from the
  ;; :ui plist itself (fe-fields passes :ui through verbatim).
  (valid-enabled-when-value field-key ui)
  ;; :help value check (author :ui, before any defaulting). A
  ;; present-nil never reaches the combination check below — this
  ;; value check runs first and reports "must be a string".
  (valid-help-value ui)
  ;; :help anchors to the label; a :hide-label that hides the label on
  ;; every form leaves the help icon nothing to anchor to — t (the
  ;; deprecated alias) or :everywhere, read through the one predicate
  ;; on each label-bearing form. A scoped value (:add / :update /
  ;; :view) compiles: the frontend simply omits the icon on the forms
  ;; where the label is hidden. No form-existence analysis — a
  ;; combination that is inert (a page field's :add, a rollup) is as
  ;; legal as any other scoped value. Strict: :hide-label is never
  ;; defaulted; an explicit nil plus :help is legal. Runs after
  ;; valid-help-value so :help nil + :hide-label :everywhere reports
  ;; the value error, not the anchor error. Both keys live on this same
  ;; :ui plist; a later reader must not be able to mask the clash by
  ;; defaulting :hide-label.
  (let ((hide-label-value (getf ui :hide-label :missing)))
    (when (and (getf ui :help)
               (label-hidden-on-form-p hide-label-value :add-form)
               (label-hidden-on-form-p hide-label-value :update-form)
               (label-hidden-on-form-p hide-label-value :view-form))
      (report-e "finalize-ui"
        ":help on field ~s needs a label to anchor to; ~
         :hide-label ~s hides it on every form. Use a scoped ~
         value (:add, :update or :view) or drop :help or ~
         :hide-label."
        ~field-key ~hide-label-value)))
  ;; Validate widget if explicitly present
  (let ((widget (getf ui :widget)))
    (when widget
      (valid-widget-value widget)))
  ;; Inject defaults
  (let* ((with-widget
           (if (getf ui :widget)
             ui
             (add-to-plist ui (list :widget :textbox))))
          (with-label
            (if (getf with-widget :label)
              with-widget
              (add-to-plist with-widget
                (list :label (humanize-field-key field-key)))))
          (final-widget (getf with-label :widget)))
    ;; Image read-only rules: a leaf :path t :image field takes uploads
    ;; and is editable (rejecting explicit :read-only t, permitting nil
    ;; or omitted); non-path :image and every :image-list stay
    ;; display-only (:read-only t injected, :read-only nil rejected).
    (cond
      ((and (eq final-widget :image) image-upload-path-p)
        (when (eq (getf with-label :read-only) t)
          (report-e "finalize-ui"
            ":widget :image on :path t field ~s takes uploads and ~
             cannot be :read-only t."
            ~field-key))
        with-label)
      ((member final-widget '(:image :image-list))
        (let ((ro (getf with-label :read-only :missing)))
          (cond
            ((eq ro :missing)
              (add-to-plist with-label (list :read-only t)))
            ((null ro)
              (report-e "finalize-ui"
                "Widget ~a is display-only for MVP; ~
                 :read-only nil is not allowed."
                ~final-widget))
            (t with-label))))
      ((and (eq final-widget :link) (null (getf with-label :open-label)))
        (add-to-plist with-label '(:open-label "Open")))
      (t with-label))))

(defun valid-join-table-agg (type-key field-key join-table source)
  ":private: M2M row-display :agg contract. On a field with :join-table set, the
row-display :source :agg must be :distinct: an omitted :agg is injected, any
other declared value signals report-e (set semantics; a flat-join view with
sibling chains duplicates :list values). :source-all is untouched (:list is
correct there). Returns the effective :source plist."
  (let ((agg (getf source :agg)))
    (cond
      ((and join-table source (null agg))
        (add-to-plist source (list :agg :distinct)))
      ((and join-table source (not (eq agg :distinct)))
        (report-e "valid-join-table-agg"
          "Join-table row-display :source :agg must be :distinct ~
           (or omitted); field ~s of type ~s has :agg ~s."
          ~field-key ~type-key ~agg))
      (t source))))

(defun valid-caption-field (model type-key field-key source caption-key)
  ":private: Reference check for :ui :caption: CAPTION-KEY must name a
stored text column of the type that supplies the image value — the
field's :source :table, or the owning type when there is none — so one
rule covers an own-row cover, a :target image field, a one-to-many
gallery and an M2M list. The column must be :column t, :type :text,
carry no :target, and not be the image field itself (a :column nil field
is virtual, a :target field stores a UUID FK, a :type :list field holds
many values; the pairing reads a view column, never a computed value).
The raw definition equals the compiled one for these facts: compile-field
copies :column and defaults :type to :text. The storage test mirrors
valid-page-column. Signals report-e naming the image field, the owning
type, the supplying type and the bad key."
  (let* ((supplying-type (or (u:tree-get source :table) type-key))
         (def (u:tree-get model supplying-type :fields caption-key)))
    (unless def
      (report-e "valid-caption-field"
        ":caption ~s on field ~s of type ~s does not name a field ~
         of ~s, the type that supplies the image."
        ~caption-key ~field-key ~type-key ~supplying-type))
    (unless (and (getf def :column)
              (not (getf def :target))
              (eq (or (getf def :type) :text) :text))
      (report-e "valid-caption-field"
        ":caption ~s on field ~s of type ~s must be a stored text ~
         column of ~s with no :target (a :column nil field is ~
         virtual, a :target field stores a UUID FK, a :type :list ~
         field holds many values)."
        ~caption-key ~field-key ~type-key ~supplying-type))
    (when (eq caption-key field-key)
      (report-e "valid-caption-field"
        ":caption ~s on field ~s of type ~s names the image field ~
         itself; it must name a text column of ~s."
        ~caption-key ~field-key ~type-key ~supplying-type))))

(defun link-column-p (field-def)
  ":private: A single stored URL, on the field itself or the content
column behind a page overlay. Rollups have no stored columns."
  (and (eq (getf field-def :type) :text)
    (eq (getf field-def :column) t)
    (not (getf field-def :target))
    (not (getf field-def :join-table))
    (not (getf field-def :path))))

(defun own-column-source-p (type-key field-key source)
  ":private: A stored field can still display a joined or aggregated
value. A link must read the URL stored in its own column."
  (and (getf source :view)
    (eq (or (getf source :table) type-key) type-key)
    (eq (getf source :column) field-key)
    (eq (getf source :agg) :first)))

(defun compile-field (model type-key old-field-key new-field-key field-def)
  (loop
    with force-sql-name = (getf field-def :force-sql-name)
    with name-sql = (or
                      force-sql-name
                      (column-name model type-key new-field-key field-def))
    with target = (valid-target model type-key old-field-key field-def)
    with type-sql = (sql-type
                      type-key
                      new-field-key
                      (if target :uuid (getf field-def :type)))
    and column = (if target t
                   (if (equal (getf field-def :type) :button)
                     nil
                     (getf field-def :column)))
    and primary-key = (when (getf field-def :primary-key) "primary key")
    and not-null = (when (getf field-def :not-null) "not null")
    with references = (when target
                        (format nil "references ~a(id) on delete ~a"
                          (table-name target (built-in-p target model))
                          (if (eq (getf field-def :on-delete) :set-null)
                            "set null"
                            "cascade")))
    and unique = (when (getf field-def :unique) "unique")
    and default = (when (getf field-def :default)
                    (format nil "default ~a"
                      (value-sql
                        (getf field-def :default)
                        (getf field-def :type)
                        :quote t)))
    and default-value = (getf field-def :default
                          (unless (equal (getf field-def :type) :list) :null))
    and validations = (compile-validations model type-key new-field-key)
    and field-type = (getf field-def :type)
    and action = (getf field-def :action)
    with is-button = (and (equal field-type :button) action)
    with status-key = (when is-button
                        (u:make-keyword
                          (format nil "~a-status" new-field-key)))
    and compiled-hook = (when is-button
                          (progn
                            ;; Param checks that need the type live here,
                            ;; where the raw model is in hand. The consp
                            ;; guards: a bare-keyword action form is not a
                            ;; list, and resolve-hook-form reports it (the
                            ;; factories re-check their own params).
                            (when (and (consp action)
                                       (eq (car action) :spawn))
                              (valid-spawn-params model type-key
                                new-field-key action))
                            (when (and (consp action)
                                       (eq (car action) :check-model))
                              (valid-check-model-params model type-key
                                new-field-key action))
                            (resolve-hook-form action
                              :kind :action
                              :type-key type-key
                              :field-key new-field-key)))
    with sql-parts = (remove-if-not #'identity
                       (list name-sql type-sql primary-key not-null
                         references unique default))
    with new-def = (let ((name-key (u:make-keyword name-sql)))
                     (list
                       :validations validations
                       :force-sql-name force-sql-name
                       :name-sql name-sql
                       :type-sql type-sql
                       :create-sql (format nil "~{~a~^ ~}" sql-parts)
                       :source (let ((source (field-source model type-key
                                          new-field-key field-def name-key)))
                                 ;; No-column fields without a :source
                                 ;; (e.g. the settings :current-password /
                                 ;; :new-password virtual form fields) get a
                                 ;; trivial :agg :first self-source so view
                                 ;; reads (rec / be-action) can collapse
                                 ;; them like any other field. The value is
                                 ;; always nil — these fields hold no data.
                                 (if (and (not column)
                                        (not (getf source :table))
                                        (not (getf source :view)))
                                   (list :view :main :table type-key
                                     :column new-field-key :agg :first)
                                   source))
                       :source-all (getf field-def :source-all)
                       :write-to (write-to model type-key
                                   new-field-key field-def)
                       :type (or (getf field-def :type) :text)
                       :column column
                       :not-null (getf field-def :not-null)
                       :reference (when (equal old-field-key :reference) t)
                       :default default-value))
    with attrs = '(:base-field :ui :unique :primary-key :target :join-table
                    :autofill :identity :default-from :css-value :action
                    :compose :sortable :searchable :on-delete)
    for attr in attrs
    append (list attr (getf field-def attr)) into def
    finally
    (return
      (let* ((ui-val (getf def :ui))
              (ui-options (getf ui-val :options :missing))
              (has-target (getf def :target))
              (has-join-table (getf def :join-table))
              (widget (getf ui-val :widget))
              (is-path (and (u:tree-get model type-key :fs-backed)
                         (getf field-def :path)))
              (image-upload-path-p (and is-path
                                     (u:tree-get model type-key :is-leaf)))
              (source (valid-join-table-agg type-key new-field-key
                        has-join-table (getf new-def :source)))
              (other-side (when has-join-table
                            (u:tree-get source :table))))
        ;; Zero-identity M2M other side (plan 02): the write path
        ;; resolves join-table list values through the other side's
        ;; identity field (insert-join-table-rows / unknown-values
        ;; call identity-field), so a zero-identity other side would
        ;; fail at runtime as "Invalid field key NIL". Reject at
        ;; compile time here — the per-field site that holds the
        ;; model, the raw field type, the join flag, and the
        ;; effective :source. Not in valid-target (it examines
        ;; :target, not the M2M other side) and not in
        ;; valid-join-table-agg (whose arguments carry neither the
        ;; model nor the field type).
        (when (and (equal field-type :list)
                other-side
                (zerop (loop for k in (u:tree-get model other-side :fields)
                         by #'cddr
                         for d in (cdr (u:tree-get model other-side
                                        :fields)) by #'cddr
                         count (getf d :identity))))
          (report-e "compile-field"
            "Join-table list field ~s on ~s requires an identity ~
             field on other side ~s; got zero identity fields"
            ~new-field-key ~type-key ~other-side))
        ;; :options exclusive with relation sources
        (when (and (not (eq ui-options :missing))
                (or has-target has-join-table))
          (report-e "compile-field"
            ":options is mutually exclusive with :target / ~
             :join-table on field ~s of type ~s."
            ~new-field-key ~type-key))
        ;; :select requires a value source
        (when (and (eq widget :select)
                (eq ui-options :missing)
                (not has-target))
          (report-e "compile-field"
            ":widget :select requires either :options or :target ~
             on field ~s of type ~s."
            ~new-field-key ~type-key))
        ;; :search-select requires :target (no static :options mode:
        ;; valid-options-value keeps :options gated to :select, so :options +
        ;; :search-select already signals there; this rule closes the bare
        ;; case).
        (when (and (eq widget :search-select) (not has-target))
          (report-e "compile-field"
            ":widget :search-select requires :target on field ~s ~
             of type ~s."
            ~new-field-key ~type-key))
        ;; :heading is a single text value of the record's own — the
        ;; headline the app's View form and the public record page
        ;; draw for the row — so never on a rollup (no record to
        ;; headline), and never on a :target (another record's name)
        ;; or a :join-table field (a list). The content rule is the
        ;; page arm's (valid-page-field-ui: :heading needs a :type
        ;; :text column); one heading per type is valid-heading-fields'
        ;; rule. Page fields never reach compile-field (the page path
        ;; builds presentation overlays in valid-page-field-ui), so
        ;; these checks cannot fire on a page.
        (when (eq widget :heading)
          (when (u:tree-get model type-key :rollup)
            (report-e "compile-field"
              ":widget :heading is not valid on rollup ~s field ~s ~
               (a rollup has no record to headline)."
              ~type-key ~new-field-key))
          (unless (eq (or field-type :text) :text)
            (report-e "compile-field"
              ":widget :heading is only valid on :type :text fields; ~
               field ~s of type ~s has :type ~s."
              ~new-field-key ~type-key ~field-type))
          (when has-target
            (report-e "compile-field"
              ":widget :heading is not valid on a :target (FK) ~
               field; field ~s of type ~s."
              ~new-field-key ~type-key))
          (when has-join-table
            (report-e "compile-field"
              ":widget :heading is not valid on a :join-table ~
               field; field ~s of type ~s."
              ~new-field-key ~type-key)))
        ;; :file-path and leaf :path t :image require :directory-type naming
        ;; an existing type (the frontend must not guess the folder source;
        ;; the same model-scope existence check pattern as :enabled-when).
        ;; Guard the model lookup with keywordp so non-keyword values fall
        ;; through to valid-directory-type-value with its keyword error.
        (let ((directory-type (getf ui-val :directory-type :missing)))
          (when (or (eq widget :file-path)
                  (and (eq widget :image) image-upload-path-p))
            (when (eq directory-type :missing)
              (report-e "compile-field"
                ":widget ~s requires :directory-type on ~
                 field ~s of type ~s."
                ~widget ~new-field-key ~type-key))
            (when (and (keywordp directory-type)
                    (not (getf model directory-type)))
              (report-e "compile-field"
                ":directory-type ~s on field ~s of type ~s is not ~
                 a type in this model."
                ~directory-type ~new-field-key ~type-key))))
        ;; :sortable requires a base column, except on a rollup (plan 09): there
        ;; the ORDER BY targets the SELECT alias, so grain pass-throughs and
        ;; :sum / :count / :avg measures may sort.  :list / :distinct stay
        ;; unsortable (array compare is not a leaderboard). Hybrids (base types
        ;; with Phase B measures) keep the strict rule: no aggregate alias in
        ;; base Phase A.  A :target (FK) field passes the base-column rule
        ;; (column is forced t on every :target field) and sorts by its joined
        ;; display column: base Phase A runs on the join SQL for it
        ;; (phase-a-join-required-p). Its legality is sibling-aware, so it is
        ;; checked post-fields in valid-sortable-target-fields, not here.
        (when (getf def :sortable)
          ;; u:tree-get, never (getf model type-key :rollup): getf
          ;; takes one indicator, so a third argument is its default.
          (if (u:tree-get model type-key :rollup)
            (when (member (u:tree-get field-def :source :agg)
                    '(:list :distinct))
              (report-e "compile-field"
                ":sortable t is not valid on :list / :distinct ~
                 measures; field ~s of rollup ~s."
                ~new-field-key ~type-key))
            (unless column
              (report-e "compile-field"
                ":sortable t is only valid on base-column fields; ~
                 field ~s of type ~s has no :column t."
                ~new-field-key ~type-key))))
        ;; :searchable requires a base text column that is not an FK
        (when (getf def :searchable)
          (unless column
            (report-e "compile-field"
              ":searchable t is only valid on base-column fields; ~
               field ~s of type ~s has no :column t."
              ~new-field-key ~type-key))
          (unless (eq (or field-type :text) :text)
            (report-e "compile-field"
              ":searchable t is only valid on :type :text fields; ~
               field ~s of type ~s has :type ~s."
              ~new-field-key ~type-key ~field-type))
          (when has-target
            (report-e "compile-field"
              ":searchable t is not valid on :target (FK) fields; ~
               field ~s of type ~s."
              ~new-field-key ~type-key)))
        ;; :widget :markdown requires :type :text + :column t and is never valid
        ;; on :target fields (an FK field declares :type :text, its display
        ;; type, while its storage type is forced to :uuid, so the explicit
        ;; clause is required; the same pattern as the :searchable rule).
        (when (eq widget :markdown)
          (unless (eq (or field-type :text) :text)
            (report-e "compile-field"
              ":widget :markdown is only valid on :type :text ~
               fields; field ~s of type ~s has :type ~s."
              ~new-field-key ~type-key ~field-type))
          (unless column
            (report-e "compile-field"
              ":widget :markdown requires :column t; field ~s of ~
               type ~s has no :column t."
              ~new-field-key ~type-key))
          (when has-target
            (report-e "compile-field"
              ":widget :markdown is not valid on :target (FK) ~
               fields; field ~s of type ~s."
              ~new-field-key ~type-key)))
        ;; :widget :html is source-edited sanitized HTML on a stored
        ;; text column (lisp/html-field.lisp): the :markdown rule's
        ;; shape — a :type :text (implicit text included) :column t
        ;; field, never a :target or a :join-table field — and, like
        ;; :link, it must read its own column from a :view with :agg
        ;; :first: the stored source is what the sanitizer cleans and
        ;; the editor reopens, never a joined or aggregated value. A
        ;; rollup has no stored column (the :column t rule fails it);
        ;; a :path field stores a file path, not markup. Page fields
        ;; never reach compile-field (valid-page-field-ui's :html arm
        ;; is the page's).
        (when (eq widget :html)
          ;; what the field is first — a path, an FK, a joiner's M2M
          ;; list — then its declared type, so the message names
          ;; the rule that matters
          (when (getf field-def :path)
            (report-e "compile-field"
              ":widget :html is not valid on a :path field (it ~
               stores a file path, not markup); field ~s of type ~s."
              ~new-field-key ~type-key))
          (when has-target
            (report-e "compile-field"
              ":widget :html is not valid on a :target (FK) field; ~
               field ~s of type ~s."
              ~new-field-key ~type-key))
          (when has-join-table
            (report-e "compile-field"
              ":widget :html is not valid on a :join-table field; ~
               field ~s of type ~s."
              ~new-field-key ~type-key))
          (unless (eq (or field-type :text) :text)
            (report-e "compile-field"
              ":widget :html is only valid on :type :text fields; ~
               field ~s of type ~s has :type ~s."
              ~new-field-key ~type-key ~field-type))
          (unless column
            (report-e "compile-field"
              ":widget :html requires :column t; field ~s of type ~s ~
               has no :column t."
              ~new-field-key ~type-key))
          (unless (own-column-source-p type-key new-field-key source)
            (report-e "compile-field"
              ":widget :html on field ~s of type ~s must read its own ~
               column from a :view with :agg :first."
              ~new-field-key ~type-key)))
        (when (eq widget :link)
          (unless (link-column-p field-def)
            (report-e "compile-field"
              ":widget :link on field ~s of type ~s requires :type :text, ~
               :column t and no :target, :join-table or :path."
              ~new-field-key ~type-key))
          (unless (own-column-source-p type-key new-field-key source)
            (report-e "compile-field"
              ":widget :link on field ~s of type ~s must read its own ~
               column from a :view with :agg :first."
              ~new-field-key ~type-key)))
        ;; :widget :date-time edits the shape a :type :timestamp column
        ;; stores, and nothing else has that shape (the :markdown rule's
        ;; form). Injected timestamps pass once their override declares
        ;; the widget (valid-default-field-override).
        (when (eq widget :date-time)
          (unless (eq field-type :timestamp)
            (report-e "compile-field"
              ":widget :date-time is only valid on :type :timestamp ~
               fields; field ~s of type ~s has :type ~s."
              ~new-field-key ~type-key ~field-type)))
        ;; :filter-with is kind-dispatched here. :boolean requires :type
        ;; :boolean and :column t; :reference requires :target and rejects
        ;; :join-table (M2M chip filtering is automatic); :date requires a
        ;; stored :timestamp column and rejects relation/join shapes. The value rule itself
        ;; is valid-filter-with-value's (it sees the plist); repeating the field
        ;; facts here names the field on a bad value. The otherwise arm is the
        ;; kind-set check. One case, one list, a kind added to
        ;; *filter-with-kinds* but forgotten here fails loudly.
        (let ((filter-with (getf ui-val :filter-with)))
          (when filter-with
            (case (filter-with-kind filter-with)
              (:boolean
                (unless (eq field-type :boolean)
                  (report-e "compile-field"
                    ":filter-with :boolean is only valid on :type ~
                     :boolean fields; field ~s of type ~s has :type ~s."
                    ~new-field-key ~type-key ~field-type))
                (unless column
                  (report-e "compile-field"
                    ":filter-with :boolean requires :column t; field ~
                     ~s of type ~s has no column."
                    ~new-field-key ~type-key)))
              (:reference
                (unless has-target
                  (report-e "compile-field"
                    ":filter-with :reference is only valid on :target ~
                     fields; field ~s of type ~s has no :target."
                    ~new-field-key ~type-key))
                (when has-join-table
                  (report-e "compile-field"
                    ":filter-with :reference is not valid on a ~
                     :join-table field; field ~s of type ~s. M2M ~
                     chip filtering is automatic."
                    ~new-field-key ~type-key)))
              (:date
                (unless (eq field-type :timestamp)
                  (report-e "compile-field"
                    ":filter-with :date is only valid on :type :timestamp ~
                     fields; field ~s of type ~s has :type ~s."
                    ~new-field-key ~type-key ~field-type))
                (unless column
                  (report-e "compile-field"
                    ":filter-with :date requires :column t; field ~s of ~
                     type ~s has no column."
                    ~new-field-key ~type-key))
                (when (or has-target has-join-table)
                  (report-e "compile-field"
                    ":filter-with :date requires a stored timestamp ~
                     column, not a :target or :join-table field; field ~s ~
                     of type ~s."
                    ~new-field-key ~type-key)))
              (otherwise
                (report-e "compile-field"
                  ":filter-with kind must be :boolean, :reference or :date; ~
                   field ~s of type ~s has ~s."
                  ~new-field-key ~type-key ~filter-with)))))
        ;; :enabled-when is a button-only subkey (the :filter-with boolean-only
        ;; rule is the precedent for widget-scoped :ui keys). Field existence is
        ;; checked against MODEL. The synthesized status companions are already
        ;; in it by this point (compile-base-type-def augmented the model before
        ;; compile-fields), so a fresh (:complete-status ...) gate compiles.
        ;; Buttons are also rejected on rollups wholesale, so no
        ;; button rule is needed there.
        (let ((ew-rows (getf ui-val :enabled-when)))
          (when ew-rows
            (unless (equal field-type :button)
              (report-e "compile-field"
                ":enabled-when is only valid on :button fields; ~
                 field ~s of type ~s has :type ~s."
                ~new-field-key ~type-key ~field-type))
            (valid-enabled-when-fields new-field-key type-key
              ew-rows model)))
        ;; :caption (authored image captions): the keyword names a
        ;; stored text column of the type that supplies the image —
        ;; own row, :target, one-to-many gallery and M2M alike — and
        ;; the compiled source gains :caption-alias-key in stage 3
        ;; (compile-field-stage-2). Grammar is finalize-ui's
        ;; (valid-caption-value, which runs below and reports every
        ;; non-keyword value); existence is checked here, where the
        ;; model and the effective :source are in view. Not on a
        ;; rollup: measure values come from SQL array_agg, where the
        ;; row-aligned pairing is not implemented.
        (let ((caption-key (u:tree-get ui-val :caption)))
          (when (keywordp caption-key)
            ;; u:tree-get, never (getf model type-key :rollup): getf
            ;; takes one indicator, so a third argument is its default.
            (when (u:tree-get model type-key :rollup)
              (report-e "compile-field"
                ":caption is not valid on a rollup measure; ~
                 field ~s of rollup ~s."
                ~new-field-key ~type-key))
            (valid-caption-field model type-key new-field-key source
              caption-key)))
        (let* ((final-ui (when ui-val
                           (finalize-ui new-field-key ui-val
                             :image-upload-path-p image-upload-path-p)))
                (final-def (if final-ui
                             (add-to-plist def (list :ui final-ui))
                             def)))
          (append final-def
            (add-to-plist new-def (list :source source))
            (when is-path
              (list :path t))
            (when is-button
              (list
                :compiled-hook compiled-hook
                :status-field status-key))))))))

(defun resolve-scope-alias (model type-key view-key table-key scope)
  "Resolve a :scope keyword on a field source to the alias key that the view
result uses for the scoped column. Currently only :scope :user is
supported. When :scope :user is specified, the function looks up the :user field
on TABLE-KEY in the view's aliases and returns its alias-key. Returns NIL when
SCOPE is NIL."
  (when scope
    (case scope
      (:user
        (let* ((user-alias (u:tree-get model type-key :views view-key
                             :aliases table-key :user)))
          (unless user-alias
            (error "Field-level :scope :user on ~s requires that ~
                    table ~s has a :user field in view ~s"
              type-key table-key view-key))
          (u:make-keyword user-alias)))
      (t (error "Unsupported field-level scope ~s on ~s" scope type-key)))))

(defun compile-field-stage-2 (model type-key field-def)
  (cond
    ((u:tree-get field-def :source :view)
      (let* ((table-key (or (u:tree-get field-def :source :table) type-key))
              (column-key (u:tree-get field-def :source :column))
              (view-key (u:tree-get field-def :source :view))
              (scope (u:tree-get field-def :source :scope))
              (alias (u:tree-get model type-key :views view-key :aliases table-key column-key))
              (column (u:tree-get model type-key :views view-key :columns table-key column-key))
              (scope-alias (resolve-scope-alias
                             model type-key view-key table-key scope))
              ;; Authored captions: the caption column's view alias.
              ;; TABLE-KEY is the supplying type (the :source :table,
              ;; else the owning type), and valid-caption-field has
              ;; already rejected a caption that is not one of its
              ;; stored text columns, so the lookup resolves for the
              ;; own-row shape and for every table-sourced list.
              (caption-key (u:tree-get field-def :ui :caption))
              (caption-alias (when caption-key
                               (u:tree-get model type-key :views view-key
                                 :aliases table-key caption-key))))
        (add-to-plist
          field-def
          (list
            :source (add-to-plist
                      (u:tree-get field-def :source)
                      (append
                        (list
                          :alias-key (u:make-keyword alias)
                          :column-name column
                          :scope-alias scope-alias
                          :scope-kind scope)
                        ;; Only a captioned field carries the key: an
                        ;; uncaptioned field's :source plist stays
                        ;; exactly as it was.
                        (when caption-key
                          (list :caption-alias-key
                            (u:make-keyword caption-alias)))))))))
    ((and
       (u:tree-get field-def :source-sel :view)
       (u:tree-get field-def :source-all :view))
      (let* ((sel-table-key (u:tree-get field-def :source-sel :table))
              (all-table-key (u:tree-get field-def :source-all :table))
              (sel-column-key (u:tree-get field-def :source-sel :column))
              (all-column-key (u:tree-get field-def :source-all :column))
              (sel-view-key (u:tree-get field-def :source-sel :view))
              (all-view-key (u:tree-get field-def :source-all :view))
              (sel-alias (u:tree-get model type-key :views sel-view-key
                           :aliases sel-table-key sel-column-key))
              (all-alias (u:tree-get model type-key :views all-view-key
                           :aliases all-table-key all-column-key)))
        (add-to-plist
          field-def
          (list
            :source-sel (add-to-plist
                          (u:tree-get field-def :source-sel)
                          (list :alias-key (u:make-keyword sel-alias)))
            :source-all (add-to-plist
                          (u:tree-get field-def :source-all)
                          (list :alias-key (u:make-keyword all-alias)))))))
    (t (copy-seq field-def))))

(defun compile-fields-stage-2 (model type-key)
  (loop with fields = (u:tree-get model type-key :fields)
    for field-key in fields by #'cddr
    for field-def in (cdr fields) by #'cddr
    appending
    (list
      field-key
      (compile-field-stage-2 model type-key field-def))))

(defun collect-searchable-fields (fields)
  ":private: Returns the list of table-qualified column names for fields marked
:searchable t. FIELDS is the post-stage-2 field plist

  (where :source :column-name is present)

Returns nil when the type has no searchable fields."
  (loop
    for field-def in (cdr fields) by #'cddr
    for column-name = (u:tree-get field-def :source :column-name)
    when (and (getf field-def :searchable) column-name)
    collect column-name))

(defun default-fields (&key model type-key keys-only)
  (let* ((internal (or (u:tree-get model type-key :internal)
                     (u:tree-get model type-key :is-joiner)))
          (base (u:tree-get model type-key :base))
          (target-resources (when
                              (or
                                (not model)
                                (not type-key)
                                keys-only
                                (and (not internal) (not base)))
                              t))
          (generate-uuid (or internal base))
          (fields `(:id
                     (:type :uuid
                       :source (:view :main :column :id :agg :first)
                       :column t
                       :primary-key t
                       :update nil
                       :target ,(when target-resources :resources)
                       :base-field t
                       :default ,(when generate-uuid :generate-uuid))
                     :created-at
                     (:type :timestamp
                       :source (:view :main :column :created-at :agg :first)
                       :column t
                       :update nil
                       :not-null t
                       :default :now
                       :sortable t
                       :base-field t)
                     :updated-at
                     (:type :timestamp
                       :source (:view :main :column :updated-at :agg :first)
                       :column t
                       :update nil
                       :not-null t
                       :default :now
                       :sortable t
                       :base-field t))))
    (if keys-only
      (u:plist-keys fields)
      fields)))

(defun add-default-fields (type-key model)
  ":private: Injected default fields first, then the author's fields.
An author redeclaration of an injected key is a presentation
override: the author plist merges over the injected def (author
keys win, add-to-plist) and the author copy is not appended
again. valid-default-field-override has already rejected every
non-presentation key and every :id redeclaration, so the merge
cannot reshape the injection."
  (let* ((injected (default-fields :model model :type-key type-key))
         (author (u:deep-copy (u:tree-get model type-key :fields)))
         (injected-keys (u:plist-keys injected)))
    (append
      (loop
        for field-key in injected by #'cddr
        for field-def in (cdr injected) by #'cddr
        for override = (getf author field-key)
        collect field-key
        collect (if override
                  (add-to-plist field-def override)
                  field-def))
      (loop
        for field-key in author by #'cddr
        for field-def in (cdr author) by #'cddr
        unless (member field-key injected-keys)
        collect field-key
        and collect field-def))))

(defun synthesize-status-fields (type-key fields)
  "For each :button field, inject a companion :<field>-status field if it does
not already exist.  Returns the augmented fields plist."
  (loop
    for field-key in fields by #'cddr
    for field-def in (cdr fields) by #'cddr
    for field-type = (getf field-def :type)
    when (equal field-type :button)
    collect field-key into button-keys
    finally
    (return
      (loop
        for button-key in button-keys
        for status-key = (u:make-keyword (format nil "~a-status" button-key))
        for button-label = (or (u:tree-get fields button-key :ui :label)
                             (format nil "~@(~a~)" button-key))
        for status-label = (format nil "~a Status" button-label)
        when (getf fields status-key)
        do (report-e "synthesize-status-fields"
             "Field ~s on type ~s conflicts with auto-generated status field ~
              for button ~s"
             ~status-key ~type-key ~button-key)
        appending
        `(,status-key
           (:type :text
             :column t
             :ui (:label ,status-label :widget :textbox :read-only t)
             :source (:view :main :column ,status-key :agg :first)
             :default "idle"
             :not-null t))
        into status-fields
        finally (return (append fields status-fields))))))

(defun ensure-action-on-buttons (type-key fields)
  "Ensure :action only appears on :button fields.  Signals an error if :action
is present on a non-button field."
  (loop for field-key in fields by #'cddr
    for field-def in (cdr fields) by #'cddr
    for field-type = (getf field-def :type)
    when (and (getf field-def :action)
           (not (equal field-type :button)))
    do (report-e "ensure-action-on-buttons"
         ":action is only valid on :button fields, but ~
                      field ~s on type ~s has type ~s"
         ~field-key ~type-key ~field-type)))

(defun compile-fields (type-key model)
  (loop with fields = (add-default-fields type-key model)
    for old-field-key in fields by #'cddr
    for field-def in (cdr fields) by #'cddr
    for new-field-key = (if (equal old-field-key :reference)
                          (u:make-keyword
                            (table-reference (getf field-def :target)))
                          old-field-key)
    appending
    (list
      new-field-key
      (compile-field model type-key old-field-key new-field-key field-def))))

(defun target-sibling-key (field-key)
  ":private: The derived record-permalink sibling key for a
singular-target FIELD-KEY: \"<field-key>-id\"."
  (u:make-keyword (format nil "~a-id" field-key)))

(defun singular-target-fields (compiled-fields)
  ":private: Effective compiled field keys of every singular
target field on a type (the one predicate's classification),
excluding the injected :id (base-field)."
  (loop for field-key in compiled-fields by #'cddr
    for field-def in (cdr compiled-fields) by #'cddr
    when (target-singular-p field-def)
    collect field-key))

(defun valid-target-sibling-keys (type-key compiled-fields)
  ":private: Record-permalink synthetic-key compile guard: every
singular target field derives \"<effective-field-key>-id\"
(target-sibling-key), which must not equal any effective compiled field key on
the type. A legal model can declare both :post and a :post-id target field, and
the derived sibling would collide with the real field (:reference renaming has
already happened at this stage, so a :reference to :post evaluates under its
effective key :post-id; injected defaults and synthesized button-status fields
are in the set; the injected :id is excluded from derivation). Signals report-e
naming the colliding sibling key (the valid-field-names reserved-key precedent)."
  (let ((effective-keys (u:plist-keys compiled-fields)))
    (loop for field-key in (singular-target-fields compiled-fields)
      for sibling = (target-sibling-key field-key)
      when (member sibling effective-keys)
      do (report-e "valid-target-sibling-keys"
           "Field ~s on type ~s derives the synthetic permalink ~
            key ~s, which collides with a declared field; ~
            rename one of them."
           ~field-key ~type-key ~sibling))))

(defun caption-sibling-key (field-key)
  ":private: The derived authored-caption sibling key for a captioned
FIELD-KEY: \"<field-key>-captions\"."
  (u:make-keyword (format nil "~a-captions" field-key)))

(defun captioned-fields (compiled-fields)
  ":private: Effective compiled field keys of every field whose :ui
carries :caption (an :image / :image-list widget; the grammar and
reference rules are valid-caption-value and valid-caption-field)."
  (loop for field-key in compiled-fields by #'cddr
    for field-def in (cdr compiled-fields) by #'cddr
    when (u:tree-get field-def :ui :caption)
    collect field-key))

(defun valid-caption-sibling-keys (type-key compiled-fields)
  ":private: Authored-caption synthetic-key compile guard (the
valid-target-sibling-keys precedent): every captioned field derives
\"<effective-field-key>-captions\" (caption-sibling-key), the record
sibling that carries its {name, caption} pairs, and that key must not
equal any effective compiled field key on the type — the sibling is
appended beside the declared fields on list and item records, so a
declared field of the same key would be shadowed. Signals report-e naming
the colliding sibling key."
  (let ((effective-keys (u:plist-keys compiled-fields)))
    (loop for field-key in (captioned-fields compiled-fields)
      for sibling = (caption-sibling-key field-key)
      when (member sibling effective-keys)
      do (report-e "valid-caption-sibling-keys"
           "Field ~s on type ~s derives the caption sibling key ~s, ~
            which collides with a declared field; rename one of them."
           ~field-key ~type-key ~sibling))))

(defun target-identity-column (model target)
  ":private: The raw-model identity field key of TARGET (nil when
TARGET has none. valid-target has already rejected that shape by the time
suppressed-target-sibling-p runs). A compile-side companion to backend's
identity-field: the suppression walk runs before *compiled-model*
exists. Retained: the identity column remains the canonical display choice even
under the column-set rule."
  (loop with fields = (u:tree-get model target :fields)
    for field-key in fields by #'cddr
    for field-def in (cdr fields) by #'cddr
    when (getf field-def :identity)
    do (return field-key)))

(defun suppressed-target-sibling-p (type-key field-key field-def
                                     compiled-fields model)
  ":private: T when FIELD-KEY's sibling emission is suppressed. The ambiguous
display shapes the view's join walker cannot represent honestly: (a) two or more
singular-target fields on the type sharing one :target type key (the join walker
joins each target table once; the second field would display the first's
value), (b) a :target equal to its owning type (no self-join alias, a degenerate
join), or (c) an effective display-source table (the :source :table when
present, the owning type otherwise) that differs from the :target (the display
string is unmoored from the FK's referent, the pre-existing display-join
gap). Deliberately not a compile error: the model is legal and must keep
rendering; the suppression is the fail-closed half of the gap.  The ambiguous
shapes are keyed on the display SOURCE, never on the storage alias: two fields
may legally read one target table through different display sources, and a field
whose display :source :table equals the :target but whose :source :column is not
that target's identity column is still unambiguous (the join edge is FK → target
row; a non-identity display column on the target names the same row the storage
UUID names)."
  (declare (ignore field-key))
  (let ((target (getf field-def :target))
        (source-table (u:tree-get field-def :source :table))
        (source-column (u:tree-get field-def :source :column)))
    (or
      ;; (a) shared target
      (> (count target
           (loop for k in compiled-fields by #'cddr
             for def in (cdr compiled-fields) by #'cddr
             when (target-singular-p def)
             collect (getf def :target)))
        1)
      ;; (b) self-referencing target
      (equal target type-key)
      ;; (c) cross-source display: the display source table differs
      ;; from the target. stage 1 compiles a target field's :source
      ;; :table to the target only when the author wrote it that way;
      ;; an omitted :source :table falls back to the owning type in
      ;; stage 2's alias lookup, so an omitted table with a
      ;; non-identity column must compare by column instead.
      (and source-table
        (not (equal source-table target)))
      (and (null source-table)
        source-column
        (not (u:has (view-display-column-keys model target)
                source-column))))))

(defun view-display-column-keys (model target)
  ":private: The display-viable field keys of TARGET. Every field the join-walker's
display tables actually expose for a view that reaches TARGET through an xref
edge: TARGET's own :column fields (the single join edge display alias reads one
of these) plus the default :id / timestamps (table-columns' projection). A
display :source :column outside this set cannot ride any join edge into the
owner's view. The field's display is unmoored from the FK's referent, the
suppression (c) shape. Cached nothing, computed per call on the raw model (the
compile walk runs once per type)."
  (append
    (loop with fields = (u:tree-get model target :fields)
      for field-key in fields by #'cddr
      for field-def in (cdr fields) by #'cddr
      when (getf field-def :column)
      collect field-key)
    (default-fields :keys-only t)))

(defun mark-suppressed-target-siblings (model type-key compiled-fields)
  ":private: Rewrite COMPILED-FIELDS with :suppress-sibling t on
every singular-target field whose display shape is ambiguous
(suppressed-target-sibling-p's shapes). The marker is the backend
emission gate; display strings and every other behavior are
unchanged. Relationship-specific display joins (the real fix)
are Post MVP."
  (loop for field-key in compiled-fields by #'cddr
    for field-def in (cdr compiled-fields) by #'cddr
    collect field-key into keys
    collect
    (if (and (target-singular-p field-def)
          (suppressed-target-sibling-p type-key field-key
            field-def compiled-fields model))
      (add-to-plist field-def (list :suppress-sibling t))
      field-def)
    into values
    finally (return (mapcan #'list keys values))))

(defun valid-sortable-target-fields (model type-key compiled-fields)
  ":private: Joined-column sort legality. The relaxed form of the
\":target is never sortable\" rule. A :sortable t :target field sorts the list
by its target's display column, reached through the field's own FK join in the
:main view (phase-a-join-sql). Signals report-e unless, for every such field:

  - the display :source :table is the :target (an omitted or different table
    resolves the sort column off the target: the row's own column, or no column
    at all);

  - the :target is in the :main view's :tables (base Phase A joins exactly those
    tables; no declared view means no join);

  - the field is not a suppressed-target sibling (shared target or self-target:
    the join walker joins each table once, so the sort would ride another
    field's FK or the base row itself; per-field join aliasing is the
    relaxation);

  - the display source resolves to a column of the target: the source :view must
    list the target in its :tables and the source :column must be one of the
    target's display-viable column keys (view-display-column-keys). Stage 2
    computes :source :column-name from exactly that lookup and leaves it nil
    otherwise: an ORDER BY NIL at click time (a :users :roles M2M display
    column, a source view missing the target, or a source with no :view at all);

  - the :target is not :resources: every ordinary type's injected :id field
    (default-fields) already targets :resources and its edge is first in field
    order, so the walker joins resources on the row's own id, never the field's
    FK.  Runs post-fields (compile-base-type-def) because the sibling shapes are
    visible only across the whole compiled field set."
  (loop with view-tables = (u:tree-get model type-key
                             :views :main :tables)
    for field-key in compiled-fields by #'cddr
    for field-def in (cdr compiled-fields) by #'cddr
    for target = (getf field-def :target)
    for source = (getf field-def :source)
    for source-view = (getf source :view)
    for source-column = (getf source :column)
    when (and target (getf field-def :sortable))
    do
    (unless (equal (getf source :table) target)
      (report-e "valid-sortable-target-fields"
        ":sortable t on :target field ~s of type ~s requires a ~
         display :source whose :table is the target ~s."
        ~field-key ~type-key ~target))
    (unless (member target view-tables)
      (report-e "valid-sortable-target-fields"
        ":sortable t on :target field ~s of type ~s requires ~
         target ~s in the :main view's :tables."
        ~field-key ~type-key ~target view-tables))
    (when (suppressed-target-sibling-p type-key field-key
            field-def compiled-fields model)
      (report-e "valid-sortable-target-fields"
        ":sortable t on :target field ~s of type ~s is not ~
         supported: the field shares its target with another ~
         field or targets its own type."
        ~field-key ~type-key))
    (unless (and source-view
               (member target (u:tree-get model type-key
                            :views source-view :tables))
               (member source-column
                 (view-display-column-keys model target)))
      (report-e "valid-sortable-target-fields"
        ":sortable t on :target field ~s of type ~s requires a ~
         display :source that resolves to a column of the target ~
         ~s (the source :view must list the target; the source ~
         :column must be one of its column fields, or :id / ~
         timestamps)."
        ~field-key ~type-key ~target))
    (when (eq target :resources)
      (report-e "valid-sortable-target-fields"
        ":sortable t on :target field ~s of type ~s cannot ~
         target :resources: the injected :id field already ~
         targets it and the join walk takes that edge first, so ~
         the sort would read the row's own resource, not the ~
         field's referent."
        ~field-key ~type-key))))

(defun target-singular-p (field-def)
  ":private: The model-side spelling of the one singular-target
predicate (target present, no :join-table, not the injected
:id): backend.lisp's singular-target-field-p is the single
runtime definition; this local copy exists only for the compile
walk, before backend functions are meaningful. Keep the two in
sync."
  (and (getf field-def :target)
    (not (getf field-def :join-table))
    (not (getf field-def :base-field))))

(defun view-aliases (model view-def)
  (loop for table-key in (u:tree-get view-def :tables)
    unless (u:tree-get model table-key :is-joiner)
    append
    (list table-key
      (loop for column in (table-columns model table-key)
        append (list (getf column :field-key) (getf column :alias-key))))))

(defun view-columns (model view-def)
  (loop for table-key in (u:tree-get view-def :tables)
    unless (u:tree-get model table-key :is-joiner)
    append
    (list table-key
      (loop for column in (table-columns model table-key)
        append (list (getf column :field-key) (getf column :column))))))

(defun valid-view-scope (type-key view-scope)
  (when view-scope
    (let ((scope-types '(:user))
           (scope-details '(:table :field)))
      (unless (or (keywordp view-scope) (u:plistp view-scope))
        (error "View :scope for ~s must be a plist, got ~s" type-key view-scope))
      (unless (or
                (keywordp view-scope)
                (u:has scope-types (u:plist-keys view-scope)))
        (error "View :scope for ~s has an invalid key: ~s"
          type-key (u:plist-keys view-scope)))
      (when (u:plistp view-scope)
        (loop for scope-type in scope-types
          for scope-def = (getf view-scope scope-type)
          unless (or
                   (keywordp scope-def)
                   (null scope-def)
                   (u:has (u:plist-keys scope-def) scope-details))
          do (error "View :scope for ~s ~s has an invalid key: ~a"
               type-key scope-type (u:plist-keys scope-def))))
      view-scope)))

(defun enrich-views (model type-key)
  (loop
    with type-def = (getf model type-key)
    with views = (let ((v (getf type-def :views))
                        (j (getf type-def :is-joiner)))
                   (if v
                     (u:deep-copy v)
                     (if j nil `(:main (:tables (,type-key))))))
    for view-key in views by #'cddr
    for view-def in (cdr views) by #'cddr
    for scope-def = (getf view-def :scope)
    ;; Rollup (measure shape): keep tables / scope / aliases / columns, but no
    ;; flat-generator SQL (the strings would name a table that does not exist).
    ;; Measure SQL parts are 08b.
    for measure = (eq (getf type-def :phase-a-shape) :measure)
    for table-name = (u:tree-get model type-key :table-name)
    for view-def-new = (append
                         (list
                           :tables (getf view-def :tables)
                           :scope (valid-view-scope type-key scope-def)
                           :sql (unless measure
                                  (view-sql model view-def))
                           :hydrate-plan
                           (when (and (not measure) (eq view-key :main)
                                   (eq type-key (car (getf view-def :tables))))
                             (hydrate-plan model view-def))
                           :phase-a-base-sql
                           (unless measure
                             (format nil "select ~a.id from ~a"
                               table-name table-name))
                           :phase-a-join-sql
                           (unless measure
                             (phase-a-join-sql model view-def))
                           :aliases (view-aliases model view-def)
                           :columns (view-columns model view-def))
                         ;; 08b: measure Phase A SQL parts, spliced flat
                         ;; onto the view (empty on non-measure shapes).
                         (when measure
                           (measure-phase-a-parts model type-key)))
    appending (list view-key view-def-new)))

;;
;; BEGIN Measure Phase A SQL (08b)
;;
;; The second Phase A shape: GROUP BY grain with SQL aggregates and FILTER
;; clauses, replacing flat SELECT + LEFT JOIN + Lisp collapse.  The compiler
;; emits parts, not one sealed string: a query that already ends in GROUP BY
;; cannot take a runtime WHERE. be-list splices runtime predicates (scope,
;; request-time grain filters, compiled grain WHERE) between the SELECT part and
;; the GROUP BY part.
;;

(defun measure-qualified-column (model type-key field-key)
  "Fully qualified <table>.<column> for FIELD-KEY on TYPE-KEY, using the type's
compiled :table-name and the field's :name-sql. ID on the grain is <grain>.id."
  (format nil "~a.~a"
    (u:tree-get model type-key :table-name)
    (u:tree-get model type-key :fields field-key :name-sql)))

(defun aggregate-sql-expression (agg qualified-column filter-sql)
  "Raw SQL aggregate expression for AGG over QUALIFIED-COLUMN, wrapped with
FILTER (WHERE ...) when FILTER-SQL is non-empty. No COALESCE, no GROUP BY
assumption. The rollup SELECT wraps display coalescing and the future hybrid
ORDER BY (Post MVP) uses the raw form. Never emits COUNT(DISTINCT ...)."
  (let ((expr (case agg
                (:sum (format nil "sum(~a)" qualified-column))
                (:count (format nil "count(~a)" qualified-column))
                (:avg (format nil "avg(~a)" qualified-column))
                (:list (format nil "array_agg(~a)" qualified-column))
                (:distinct (format nil "array_agg(distinct ~a)"
                             qualified-column))
                (t (report-e "aggregate-sql-expression"
                     "Unknown :agg ~s." ~agg)))))
    (if filter-sql
      (format nil "~a filter (where ~a)" expr filter-sql)
      expr)))

(defun measure-field-sql (model field-key field-def fact-filter-sql)
  "SELECT expression for one rollup field. Pass-throughs (:agg :first, including
the injected :id) select the grain column and alias it as the field key (SQL
identifiers are the field keys, so the row comes back as (:id ...) (:name ...),
never :grain-id). Real measures wrap the mapper expression in COALESCE for
:sum / :list / :distinct; :count is naturally 0 and :avg stays NULL (Issue 13)."
  (let* ((source (getf field-def :source))
          (table (getf source :table))
          (column (getf source :column))
          (agg (getf source :agg))
          (alias (to-sql-identifier field-key)))
    (if (eq agg :first)
      (format nil "~a as ~a"
        (measure-qualified-column model table column)
        alias)
      (let ((qualified (measure-qualified-column model table column)))
        (case agg
          (:count
            (format nil "~a as ~a"
              (aggregate-sql-expression agg qualified fact-filter-sql)
              alias))
          (:avg
            (format nil "~a as ~a"
              (aggregate-sql-expression agg qualified fact-filter-sql)
              alias))
          (:sum
            (format nil "coalesce(~a, 0) as ~a"
              (aggregate-sql-expression agg qualified fact-filter-sql)
              alias))
          ((:list :distinct)
            (let* ((field-type (getf field-def :type))
                    (pg-type (u:tree-get *field-types* field-type :sql))
                    (empty (format nil "array[]::~a[]" pg-type)))
              (format nil "coalesce(~a, ~a) as ~a"
                (aggregate-sql-expression agg qualified fact-filter-sql)
                empty
                alias)))
          (t (report-e "measure-field-sql"
               "Unknown :agg ~s on rollup field ~s." ~agg ~field-key)))))))

(defun measure-model-filter-sql (model type-key clause)
  "One compile-time-closed SQL predicate for a model-declared :filter clause
(07c). Discrete :eq / :ne embed the validated literal (booleans as bare column /
NOT for :eq t / :eq nil); :last-days and :calendar embed PostgreSQL clock
functions so a model compiled Monday still filters against 'now' on
Friday. Value is never user input, so embedding is safe."
  (destructuring-bind (table column op value) clause
    (declare (ignore type-key))
    (let ((qualified (measure-qualified-column model table column))
           (col-type (rollup-column-type model table column)))
      (case op
        (:eq
          (cond
            ((eq col-type :boolean)
              (if value
                (format nil "~a" qualified)
                (format nil "not ~a" qualified)))
            ((member col-type '(:text :password :uuid))
              (format nil "~a = '~a'" qualified value))
            (t (format nil "~a = ~a" qualified value))))
        (:ne
          (cond
            ((eq col-type :boolean)
              (if value
                (format nil "not ~a" qualified)
                (format nil "~a" qualified)))
            ((member col-type '(:text :password :uuid))
              (format nil "~a != '~a'" qualified value))
            (t (format nil "~a != ~a" qualified value))))
        (:last-days
          (format nil "~a >= now() - interval '~a days'"
            qualified value))
        (:calendar
          ;; :month is the sole MVP unit (07c).
          (format nil
            "~a >= date_trunc('month', now()) and ~a < date_trunc('month', now()) + interval '1 month'"
            qualified qualified))))))

(defun measure-filters-sql (model type-key filter)
  "SQL predicates for every model-declared :filter clause on TYPE-KEY. Returns
two values: grain-table fragments (runtime WHERE) and joined-table
fragments (FILTER conditions ANDed into every real measure)."
  (loop with grain = (u:tree-get model type-key :grain)
    for clause in filter
    for table = (first clause)
    if (eq table grain)
    collect (measure-model-filter-sql model type-key clause)
    into grain-frags
    else
    collect (measure-model-filter-sql model type-key clause)
    into joined-frags
    finally (return (values grain-frags joined-frags))))

(defun page-qualified-column (model of-type field-key)
  ":private: Fully qualified <table>.<column> for a page filter or
projection column: the content type's compiled :table-name and the content
field's compiled :name-sql. The WHERE resolves its columns from the content
type's compiled fields, never from :page-columns.  A clause may name any
storage-legal column, projected or not; the SELECT list and the WHERE list
answer different questions, as in any SQL select."
  (format nil "~a.~a"
    (u:tree-get model of-type :table-name)
    (u:tree-get model of-type :fields field-key :name-sql)))

(defun page-where-sql (model of-type clause index)
  ":private: One parameterized WHERE fragment for a page :filter
clause. Discrete :eq / :ne literals are bind parameters, never embedded in
quotes the way measure-model-filter-sql embeds them (a slug literal with an
apostrophe would produce broken SQL) — except booleans, which use the measure
truthiness forms in all four cases (:eq t → bare column, :eq nil → not column,
:ne t → not column, :ne nil → bare column; Lisp nil is never a bind, and no IS
NULL translation exists or is needed, a non-boolean nil literal is illegal in
the DSL, so SQL-NULL comparison semantics never arise).  :last-days / :calendar
reuse the measure clock shapes (their values are validated integers and :month,
never strings). INDEX is the 1-based bind number this clause's placeholder
uses. Returns (values fragment bind); BIND is nil for the truthiness and clock
forms, so a zero-bind page is a legal compiled shape."
  (destructuring-bind (table column op value) clause
    (declare (ignore table))
    (let ((qualified (page-qualified-column model of-type column))
          (col-type (rollup-column-type model of-type column)))
      (case op
        (:eq
          (if (eq col-type :boolean)
            (values (if value
                      qualified
                      (format nil "not ~a" qualified))
              nil)
            (values (format nil "~a = $~d" qualified index) value)))
        (:ne
          (if (eq col-type :boolean)
            (values (if value
                      (format nil "not ~a" qualified)
                      qualified)
              nil)
            (values (format nil "~a != $~d" qualified index) value)))
        (:last-days
          (values
            (format nil "~a >= now() - interval '~a days'"
              qualified value)
            nil))
        (:calendar
          ;; :month is the sole MVP unit (the measure shape).
          (values
            (format nil
              "~a >= date_trunc('month', now()) and ~a < date_trunc('month', now()) + interval '1 month'"
              qualified qualified)
            nil))))))

(defun page-where-parts (model type-key filter)
  ":private: Fragments and bind parameters for every page :filter clause, in
clause order: fragments and binds are built left to right, truthiness / clock
clauses contribute no placeholder, and the bind numbering runs across clauses (a
text bind, a boolean no-bind, a text bind is $1, bare column, $2). Returns
(values fragments params); PARAMS may be (), a boolean identity column pins with
a truthiness form and binds nothing, so the runtime builds its query as (cons
sql params) and never assumes a parameter exists."
  (loop
    with of-type = (u:tree-get model type-key :of)
    with fragments = nil
    with params = nil
    for clause in filter
    for index = (+ 1 (length params))
    do (multiple-value-bind (fragment bind)
           (page-where-sql model of-type clause index)
         (push fragment fragments)
         ;; A nil BIND is a truthiness / clock clause by
         ;; construction; a nil *value* never reaches the bind list
         ;; (non-boolean nil literals are illegal in the DSL).
         (when bind (push bind params)))
    finally (return (values (nreverse fragments)
                      (nreverse params)))))

(defun page-select-columns (model type-key)
  ":private: The SELECT list for the page query, capped at the
effective View-form projection plus :id — t expands to every
declared page field, an explicit list to exactly its members; never
the full declared :fields when the view form omits one (list-result
passes supplied records through unfiltered, so an over-broad SELECT
would leak values the author deliberately left off :view-form, and
fe-fields hiding the schema is not data hiding). Each entry is a
qualified content column aliased through to-sql-identifier (a
hyphenated key like :sub-title aliases as sub_title), exactly how
measure-field-sql builds its aliases, so each row comes back as a
field-key plist (the measure-row-to-plist shape)."
  (let* ((type-def (getf model type-key))
         (of-type (getf type-def :of))
         (form-fields (u:tree-get type-def :view-form :fields))
         (field-keys (if (eq form-fields t)
                       ;; Every declared page field — the injected
                       ;; :id is appended explicitly below.
                       (remove :id (u:plist-keys
                                     (getf type-def :fields)))
                       form-fields)))
    (append
      (loop for field-key in field-keys
        collect (format nil "~a as ~a"
                  (page-qualified-column model of-type field-key)
                  (to-sql-identifier field-key)))
      (list (format nil "~a.id as id"
              (u:tree-get model of-type :table-name))))))

(defun measure-pk-guard-sql (model fact-table)
  "The shared per-table predicate attached to every real measure from the fact
table F: <F>.id IS NOT NULL. This is what makes unfiltered array_agg empty (not
{NULL}) on a LEFT JOIN miss and keeps SUM / COUNT / AVG honest. Not per-measure:
all measures from F share one FILTER base."
  (format nil "~a.id is not null"
    (u:tree-get model fact-table :table-name)))

(defun measure-fact-filter-sql (model fact-table joined-frags)
  "The FILTER condition for every real measure: the PK guard ANDed with every
model-declared joined-table (path) clause — downstream binding (Issue 17). The
guard is always present; clauses AND onto it."
  (let ((base (measure-pk-guard-sql model fact-table)))
    (if joined-frags
      (format nil "~a~{ and ~a~}" base joined-frags)
      base)))

(defun measure-join-sql (model view-tables)
  "LEFT JOIN clauses for the rollup view, same walk as VIEW-SQL /
ordered-xrefs. The grain is first (validated in 08a) and is never re-joined."
  (loop
    with joined-tables = (list (car view-tables))
    for xref in (ordered-xrefs model view-tables)
    for source = (getf xref :source)
    for target = (getf xref :target)
    for source-field = (getf xref :source-field)
    for reversed = (xref-reversed source target joined-tables)
    for join-table = (if reversed
                       (u:tree-get model target :table-name)
                       (u:tree-get model source :table-name))
    for join-field = (if reversed
                       "id"
                       (u:tree-get model source :fields source-field
                         :name-sql))
    for target-table = (if reversed
                         (u:tree-get model source :table-name)
                         (u:tree-get model target :table-name))
    for target-field = (if reversed
                         (u:tree-get model source :fields source-field
                           :name-sql)
                         "id")
    collect (format nil "left join ~a on ~a.~a = ~a.~a"
              join-table join-table join-field target-table target-field)
    into joins
    do (push (if reversed target source) joined-tables)
    finally (return joins)))

(defun measure-phase-a-parts (model type-key)
  "Measure Phase A SQL parts for a rollup TYPE-KEY (08b Step 2). Returns a plist
of compile-time-closed fragments stored on :VIEWS :MAIN by ENRICH-VIEWS:

  :MEASURE-PHASE-A-SELECT
      SELECT ... FROM <grain> LEFT JOIN ...
      (no WHERE, no GROUP BY)

  :MEASURE-PHASE-A-GROUP-BY
      GROUP BY <grain>.id, <pass-through cols>

  :MEASURE-PHASE-A-COUNT-SELECT
      SELECT COUNT(*) FROM <grain_table>
      (no WHERE, no join)

  :MEASURE-PHASE-A-GRAIN-WHERE
      list of SQL fragments for
      model-declared grain filters

The generator assumes 08a guarantees: grain first in :tables with a real table,
single fact table F last, every real measure reads from F."
  (let* ((type-def (getf model type-key))
          (grain (getf type-def :grain))
          (view-tables (u:tree-get type-def :views :main :tables))
          (filter (getf type-def :filter))
          (fields (getf type-def :fields))
          (grain-table (u:tree-get model grain :table-name))
          (fact-table (car (last view-tables))))
    (multiple-value-bind (grain-frags joined-frags)
      (measure-filters-sql model type-key filter)
      (let* ((fact-filter (measure-fact-filter-sql model fact-table
                            joined-frags))
              (select-exprs
                (loop for field-key in fields by #'cddr
                  for field-def in (cdr fields) by #'cddr
                  collect (measure-field-sql model field-key field-def
                            fact-filter)))
              (group-cols
                (cons (format nil "~a.id" grain-table)
                  (loop for field-key in fields by #'cddr
                    for field-def in (cdr fields) by #'cddr
                    for table = (u:tree-get field-def :source :table)
                    for column = (u:tree-get field-def :source :column)
                    when (and (eq (u:tree-get field-def :source :agg) :first)
                           (not (eq column :id)))
                    collect (measure-qualified-column model table column))))
              (joins (measure-join-sql model view-tables))
              (select-sql
                (format nil "select~%  ~{~a~^,~%  ~}~%from ~{~a~^~%  ~}"
                  select-exprs (cons grain-table joins))))
        (list
          :measure-phase-a-select select-sql
          :measure-phase-a-group-by
          (format nil "group by ~{~a~^, ~}" group-cols)
          :measure-phase-a-count-select
          (format nil "select count(*) from ~a" grain-table)
          :measure-phase-a-grain-where grain-frags)))))

;;
;; END Measure Phase A SQL (08b)
;;

(defun type-has-roles (type-def)
  (unless (getf type-def :internal) t))

(defun compile-create (fn)
  (cond
    ((equal fn :auto) :auto)
    ((functionp fn) fn)
    ((null fn) nil)
    (t (error "Invalid :create function definition: ~a" fn))))

(defun validate-tree (model type-key tree is-leaf parent-type fs-backed)
  ;; Ensure that if :is-leaf or :fs-backed is true, then :tree is true and
  ;; :parent-type is set to a non-base type in the model.
  (when tree
    (unless parent-type
      (error "~(~s~) :parent-type must be set because :tree is T" type-key))
    (when (loop
            with types = (remove-if #'base-type-p (u:plist-keys model))
            for type-key in types
            never (equal parent-type type-key))
      (error "~(~s~) :parent-type ~(~s~) must be an existing model key"
        type-key parent-type)))
  (when (and (not tree) (or is-leaf parent-type fs-backed))
    (error "~(~s~) :is-leaf, :parent-type, and :fs-backed require :tree t"
      type-key)))

(defun mark-path-field (type-key fs-backed fields)
  ":private: Adds :path t to one of the fields if the type is fs-backed."
  (if fs-backed
    (let* (;; Determine if there's a field marked :path
            (pf-1 (loop for field-key in fields by #'cddr
                    for field-def in (cdr fields) by #'cddr
                    for path = (getf field-def :path)
                    when path collect field-key into path-fields
                    finally
                    (if (> (length path-fields) 1)
                      (error "Multiple :path fields in ~(~s~): ~s" type-key path-fields)
                      (return (car path-fields)))))
            ;; Otherwise, find the :name field with field type :text
            (pf-2 (if pf-1 pf-1
                    (loop for field-key in fields by #'cddr
                      for field-def in (cdr fields) by #'cddr
                      for field-type = (getf field-def :type)
                      when (and (equal field-key :name)
                             (eq (or field-type :text) :text))
                      do (return field-key))))
            ;; Otherwise, determine if the count of non-base fields
            ;; is exactly 1...
            (user-fields (loop for field-key in (u:plist-keys fields)
                           unless (member field-key
                                    (default-fields :keys-only t))
                           collect field-key))
            ;; and, if so, check that the single field is of type :text
            (pf-3 (if pf-2 pf-2
                    (when (and (= (length user-fields) 1)
                            (eq (or (u:tree-get fields (car user-fields) :type)
                                  :text)
                              :text))
                      (car user-fields)))))
      (unless pf-3
        (error "~(~s~) For :fs-backed types, at least one field must be :path t"
          type-key))
      (loop for field-key in fields by #'cddr
        for field-def in (cdr fields) by #'cddr
        append (list field-key
                 (if (equal field-key pf-3)
                   (add-to-plist field-def (list :path t))
                   field-def))))
    fields))

(defun valid-heading-fields (type-key type-def)
  ":private: At most one :widget :heading field on the compiled
TYPE-DEF (fields already compiled, so :widget is final): the heading
is the record's title — the app's View form and the public record
page each draw it once, outside the property-sheet rows — and a
second would print it twice. A second signals, naming the field.
Counted here, not per field — the rule is about the type, as
valid-page-fields' is about the page; the field-level rules (text
only, no :target, no :join-table, never on a rollup) are
compile-field's. Signals report-e."
  (let ((heading-seen nil))
    (loop for field-key in (getf type-def :fields) by #'cddr
      for field-def in (cdr (getf type-def :fields)) by #'cddr
      when (eq (u:tree-get field-def :ui :widget) :heading)
      do (if heading-seen
           (report-e "valid-heading-fields"
             "Type ~s declares a second :widget :heading field ~s; ~
              a type has one heading (a record's title)."
             ~type-key ~field-key)
           (setf heading-seen t)))))

(defun valid-path-field-widget (type-key type-def)
  ":private: The :path t field of TYPE-DEF (fields already compiled, so
:widget is final) must hold a single editable path suitable for its tree
role. :widget :image-list is always rejected because a :path t field
stores one file path, never a list; :widget :image is legal on an
fs-backed leaf type (where it renders the folder/filename controls beside
a thumbnail) and rejected on non-leaf (directory) types, which are not
uploaded image files. Signals report-e otherwise."
  (let* ((fields (getf type-def :fields))
         (is-leaf (getf type-def :is-leaf))
         (path-key (loop
                     for field-key in fields by #'cddr
                     for field-def in (cdr fields) by #'cddr
                     when (getf field-def :path)
                     do (return field-key))))
    (when path-key
      (let ((widget (u:tree-get fields path-key :ui :widget)))
        (cond
          ((eq widget :image-list)
            (report-e "valid-path-field-widget"
              "In type ~s, ~s is the :path t field and cannot use ~
               :widget :image-list (a path field holds a single file ~
               path, never a list). Use :widget :image (with ~
               :directory-type) for an image type or :widget :file-path ~
               for generic files."
              ~type-key ~path-key))
          ((and (eq widget :image) (not is-leaf))
            (report-e "valid-path-field-widget"
              "In directory type ~s, ~s is the :path t field and ~
               cannot use :widget :image (a directory is not an ~
               uploaded image file). Use :widget :textbox."
              ~type-key ~path-key)))))))

(defun augment-update-form (type-def fields)
  "Ensure :update-form :fields includes status keys for any button fields it
lists. When a model designer adds a button field with an :action attribute, the
compiler automatically adds a status field that's associated with that button
field. This status field is necessary to display the status of the actions taken
when the button is pressed. The model designer does not need to think about that
field. Similarly, this function adds the field to the list of fields the model
designer provided to display in the update form.  If :update-form :fields is
t (all fields) or absent, no augmentation is needed. Returns the type-def with
updated form."
  (let ((uf-fields (u:tree-get type-def :update-form :fields)))
    (if (or (null uf-fields) (eq uf-fields t))
      type-def
      ;; Explicit field list - append missing status keys
      (let ((button-keys (loop
                           for field-key in fields by #'cddr
                           for field-def in (cdr fields) by #'cddr
                           for field-type = (getf field-def :type)
                           when (equal field-type :button)
                           collect field-key))
             (current-keys (if (listp uf-fields) uf-fields (list uf-fields))))
        (if (null button-keys)
          type-def
          (let ((missing (loop
                           for button-key in button-keys
                           for status-key = (u:make-keyword
                                              (format nil "~a-status"
                                                button-key))
                           when (and (member button-key current-keys)
                                  (not (member status-key current-keys)))
                           collect status-key)))
            (if (null missing)
              type-def
              (let ((new-fields (append current-keys missing)))
                (add-to-plist type-def
                  (list :update-form
                    (add-to-plist
                      (getf type-def :update-form)
                      (list :fields new-fields))))))))))))

(defun valid-category (type-key category)
  ":private: Validates a declared :category value. Returns CATEGORY if valid;
signals via report-e if not."
  (unless (member category '(:settings :system :user))
    (report-e "valid-category"
      "Type ~s has invalid :category ~s. Must be one of: :settings, :system, :user."
      ~type-key ~category))
  category)

(defun compute-category (type-def)
  ":private: Derives :category from type flags when not explicitly declared.
Mirrors the previous runtime type-category logic."
  (let ((category (getf type-def :category)))
    (valid-category
      type-def
      (cond
        (category category)
        ((getf type-def :user-setting) :settings)
        ((getf type-def :built-in) :system)
        (t :user)))))

(defun valid-form-fields (type-key type-def)
  (loop
    for form-field in '(:list-form :add-form :update-form :view-form)
    for field-keys = (u:tree-get type-def form-field :fields)
    when (and field-keys (not (equal field-keys t)))
    do (loop for field-key in field-keys
         unless (u:tree-get type-def :fields field-key)
         do (report-e "valid-form-fields"
              "In type ~s, ~s contains an unknown field ~s"
              ~type-key ~form-field ~field-key))))

(defun valid-hide-list (type-key type-def)
  ":private: :hide-list is a form-level key, sibling of :fields,
legal on :view-form, :update-form, and :add-form only. t or nil;
present-nil is an explicit show and must survive the wire (key
membership on u:plist-keys, never raw member on the plist — raw
member scans values too — and never bare getf, which cannot tell
present-nil from absent without a sentinel). On :list-form the
key is a compile error even as nil — the list form is the list;
the key has no reading there. Any form key outside *form-keys*
is a compile error (closed set, the *ui-keys* precedent).
Signals report-e otherwise. Does not tighten the :fields
contract — valid-form-fields owns that, and it signals first on
shapes it walks (malformed-form values may die in earlier
validators or plist utilities before this one; only the plist
gate here is this validator's own message)."
  (dolist (form *forms*)
    (let ((form-def (getf type-def form)))
      (when form-def
        (unless (u:plistp form-def)
          (report-e "valid-hide-list"
            "~s on type ~s must be a plist (:fields …), got ~s."
            ~form ~type-key ~form-def))
        (dolist (key (u:plist-keys form-def))
          (unless (or (member key *form-keys*)
                    (member key *form-macro-keys*))
            (report-e "valid-hide-list"
              "Unknown key ~s on ~s of type ~s. Legal keys: ~{~a~^, ~}."
              ~key ~form ~type-key ~*form-keys*)))
        ;; :default-sort may ride a form plist only to be picked up by
        ;; valid-default-sort on the compiled type-def (the blog
        ;; fixture's comments tab spelling); every other macro key is
        ;; rejected here.
        (when (and (member :default-sort (u:plist-keys form-def))
                (not (eq form :list-form)))
          (report-e "valid-hide-list"
            ":default-sort on ~s of type ~s is not legal there; ~
             it orders the list and is legal on :list-form only."
            ~form ~type-key))
        (when (member :hide-list (u:plist-keys form-def))
          (let ((value (getf form-def :hide-list)))
            (unless (or (eq value t) (null value))
              (report-e "valid-hide-list"
                ":hide-list on ~s of type ~s must be t or nil, got ~s."
                ~form ~type-key ~value))
            (when (eq form :list-form)
              (report-e "valid-hide-list"
                ":hide-list is not legal on :list-form of type ~s; ~
                 it hides the list while another form is open, and ~
                 :list-form is the list."
                ~type-key))))
        ;; :children is :view-form-only (the :hide-list-on-:list-form
        ;; precedent): rejected on the other three forms even as nil.
        ;; Shape and cross-type wiring belong to valid-children; this
        ;; is the wrong-form arm only.
        (when (and (member :children (u:plist-keys form-def))
                (not (eq form :view-form)))
          (report-e "valid-hide-list"
            ":children is not legal on ~s of type ~s; it declares ~
             the embedded child region and is legal on :view-form ~
             only (even as nil)."
            ~form ~type-key))))))

(defun valid-filter-with-list-form (type-key type-def)
  ":private: :filter-with :reference and :date are legal only on a field
the list form includes — a picker that can never render is an authoring
error. :fields t qualifies; :fields nil, a dotted tail, an atom,
or an explicit list omitting the field does not (each bad shape
signals the shape error, not the per-field message — nil is not
a proper list of field keys). (An absent :list-form is not a
separate error a base type can reach — the compiled def carries
the author's :list-form verbatim and nothing injects one; a
rollup with no :list-form already dies in
valid-rollup-matrix. The :fields shape check (t or a proper
list) runs only when the type declares a :reference or :date
filter — a malformed :fields on a filter-free type is the value
valid-form-fields has always accepted, not this check's to tighten
(a corpus-wide contract change is not this item's). :boolean is not
checked here (a boolean select on a list-omitted field is the
pre-existing documented contract). Signals report-e otherwise."
  (let* ((list-fields (u:tree-get type-def :list-form :fields))
         (fields (getf type-def :fields))
         (has-list-filter
           (loop for f-def in (cdr fields) by #'cddr
             thereis (member (filter-with-kind
                               (u:tree-get f-def :ui :filter-with))
                             '(:reference :date)))))
    (when has-list-filter
      (unless (or (eq list-fields t)
                (and (consp list-fields)
                  (null (cdr (last list-fields)))))
        (let ((bad-fields (prin1-to-string list-fields)))
          (report-e "valid-filter-with-list-form"
            ":list-form :fields on type ~s must be t or a proper ~
             list of field keys; got ~a."
            ~type-key ~bad-fields)))
      (loop for field-key in fields by #'cddr
        for field-def in (cdr fields) by #'cddr
        for fw = (u:tree-get field-def :ui :filter-with)
        for kind = (filter-with-kind fw)
        when (member kind '(:reference :date))
        do (unless (or (eq list-fields t)
                     (and (listp list-fields)
                       (member field-key list-fields)))
             (report-e "valid-filter-with-list-form"
               ":filter-with ~s on field ~s of type ~s ~
                requires the field in :list-form; a filter that ~
                can never render is a compile error."
               ~kind ~field-key ~type-key))))))

(defun valid-default-sort (type-key type-def)
  "Validate a :default-sort declaration against the compiled TYPE-DEF
(fields are compiled by this point). The declaration may sit at type
level or inside :list-form (the blog tab spelling); both readings are
collected here. Skips when no declaration is present. Shape is
(:field-key) or (:field-key :asc|:desc), the request-sort
convention: the direction is optional (defaults :asc at SQL-build
time), so a direction-less declaration is stored verbatim, never
normalized. The field must exist and carry :sortable t, the same
rule the request path enforces (phase-a-order-by-column /
valid-measure-sort). Delegates the grammar to
valid-sort-declaration, the shared rule set the :children :sort
validator also uses."
  (let ((sort (or (getf type-def :default-sort)
                (u:tree-get type-def :list-form :default-sort))))
    (when sort
      (valid-sort-declaration type-key :default-sort
        (getf type-def :fields) sort))))

(defun valid-sort-declaration (type-key declaration-key fields sort)
  ":private: The shared sort-grammar validator (extracted from
valid-default-sort): SHAPE is a proper list of one or two elements,
first a keyword; a PRESENT direction (cdr sort non-nil) must be
:asc or :desc — an omitted direction is legal, a present nil is
not (the deliberate behavior change of the extraction: the old
(and direction …) arm accidentally accepted (:field nil));
the field must exist in FIELDS (the compiled type's fields) and
carry :sortable t. DECLARATION-KEY names the offending key in the
error messages. Signals report-e."
  ;; Shape: a proper list of one or two elements, first a keyword.
  ;; listp first: a keyword sort (:created-at) is not a list, and
  ;; (cdr keyword) would signal a type error instead of the shape
  ;; message. The consp walk also rejects dotted tails.
  (unless (listp sort)
    (report-e "valid-sort-declaration"
      "~s on type ~s must be (:field :asc|:desc), got ~s."
      ~declaration-key ~type-key ~sort))
  (let ((field-key (first sort))
         (direction (second sort)))
    (unless (and (consp sort)
              (keywordp field-key)
              (or (null (cdr sort))
                (and (consp (cdr sort))
                  (null (cddr sort)))))
      (report-e "valid-sort-declaration"
        "~s on type ~s must be (:field :asc|:desc), got ~s."
        ~declaration-key ~type-key ~sort))
    ;; Presence-aware direction check: (cdr sort) distinguishes an
    ;; omitted direction from a present one (including present nil).
    (when (cdr sort)
      (unless (member direction '(:asc :desc))
        (report-e "valid-sort-declaration"
          "~s direction on type ~s must be :asc or :desc, got ~s."
          ~declaration-key ~type-key ~sort)))
    (let ((field-def (u:tree-get fields field-key)))
      (cond
        ((null field-def)
          (report-e "valid-sort-declaration"
            "In type ~s, ~s names an unknown field ~s."
            ~type-key ~declaration-key ~field-key))
        ((not (getf field-def :sortable))
          (report-e "valid-sort-declaration"
            "In type ~s, ~s field ~s is not :sortable t."
            ~type-key ~declaration-key ~field-key))))))

(defun valid-title-field (type-key type-def)
  ":private: Validate a :title-field declaration against the
compiled TYPE-DEF (fields are compiled by this point). :title-field
names the row-titling column for the :usage detail (the
usage-identity-string lookup runs raw SQL, so the field must have a
real column); it must be a keyword naming an existing field with
:column t. Skips when no declaration is present. Signals report-e."
  (let ((field-key (getf type-def :title-field)))
    (when (member :title-field type-def)
      (unless (keywordp field-key)
        (report-e "valid-title-field"
          ":title-field on type ~s must be a field keyword, got ~s."
          ~type-key ~field-key))
      (let ((field-def (u:tree-get type-def :fields field-key)))
        (cond
          ((null field-def)
            (report-e "valid-title-field"
              ":title-field on type ~s names an unknown field ~s."
              ~type-key ~field-key))
          ((not (getf field-def :column))
            (report-e "valid-title-field"
              ":title-field ~s on type ~s must be a :column t ~
               field (the usage detail reads it with direct SQL ~
               against the table)."
              ~field-key ~type-key)))))))

(defun valid-view-form-includes-field (type-key type-def declaration-key field-key)
  ":private: Require FIELD-KEY to appear in TYPE-DEF's :view-form (:fields t
or named in the :fields list) so a public-metadata declaration can never
silently fail to project. Signals report-e otherwise."
  (let ((view-fields (u:tree-get type-def :view-form :fields)))
    (unless (or (eq view-fields t)
              (and (listp view-fields) (member field-key view-fields)))
      (report-e "valid-view-form-includes-field"
        "~s ~s on type ~s must be included in :view-form."
        ~declaration-key ~field-key ~type-key))))

(defun valid-public-metadata-type (type-key type-def declaration-key)
  ":private: Reject public-metadata declarations on :internal, :is-joiner,
:tree, or :user-setting types. Signals report-e."
  (dolist (flag '(:internal :is-joiner :tree :user-setting))
    (when (getf type-def flag)
      (report-e "valid-public-metadata-type"
        "~s is not allowed on ~s type ~s."
        ~declaration-key ~flag ~type-key))))

(defun valid-author-field (type-key type-def)
  ":private: Validate an :author-field declaration against the compiled
TYPE-DEF. Must name a projected singular-target field or plain :type :text
field (not a base field, not :roles, not a forbidden type or widget), on an
ordinary non-internal/non-tree/non-user-setting type, included in :view-form.
Signals report-e."
  (when (member :author-field (u:plist-keys type-def))
    (valid-public-metadata-type type-key type-def :author-field)
    (let ((field-key (getf type-def :author-field)))
      (unless (keywordp field-key)
        (report-e "valid-author-field"
          ":author-field on type ~s must be a field keyword, got ~s."
          ~type-key ~field-key))
      (when (eq field-key :roles)
        (report-e "valid-author-field"
          ":author-field on type ~s cannot name :roles."
          ~type-key ~field-key))
      (let ((field-def (u:tree-get type-def :fields field-key)))
        (unless field-def
          (report-e "valid-author-field"
            ":author-field on type ~s names an unknown field ~s."
            ~type-key ~field-key))
        (when (or (getf field-def :base-field)
                (member field-key '(:id :created-at :updated-at)))
          (report-e "valid-author-field"
            ":author-field on type ~s cannot name base field ~s."
            ~type-key ~field-key))
        (let ((field-type (getf field-def :type))
              (widget (u:tree-get field-def :ui :widget)))
          (when (member field-type '(:password :file :button :list))
            (report-e "valid-author-field"
              ":author-field ~s on type ~s cannot have type ~s."
              ~field-key ~type-key ~field-type))
          (when (member widget
                  '(:hidden :image :image-list :markdown :html :file
                    :button :password-new :password-read))
            (report-e "valid-author-field"
              ":author-field ~s on type ~s cannot use widget ~s."
              ~field-key ~type-key ~widget))
          (unless (or (target-singular-p field-def)
                    (and (eq field-type :text)
                      (not (getf field-def :join-table))))
            (report-e "valid-author-field"
              ":author-field ~s on type ~s must be a singular :target field ~
               or a plain :type :text field."
              ~field-key ~type-key))))
      (valid-view-form-includes-field type-key type-def :author-field
        field-key))))

(defun valid-keywords-field (type-key type-def)
  ":private: Validate a :keywords-field declaration against the compiled
TYPE-DEF. Must name a projected list field (:join-table or :type :list) or
:type :text field (not a base field, not :roles, not a forbidden type or
widget), on an ordinary non-internal/non-tree/non-user-setting type,
included in :view-form. Signals report-e."
  (when (member :keywords-field (u:plist-keys type-def))
    (valid-public-metadata-type type-key type-def :keywords-field)
    (let ((field-key (getf type-def :keywords-field)))
      (unless (keywordp field-key)
        (report-e "valid-keywords-field"
          ":keywords-field on type ~s must be a field keyword, got ~s."
          ~type-key ~field-key))
      (when (eq field-key :roles)
        (report-e "valid-keywords-field"
          ":keywords-field on type ~s cannot name :roles."
          ~type-key ~field-key))
      (let ((field-def (u:tree-get type-def :fields field-key)))
        (unless field-def
          (report-e "valid-keywords-field"
            ":keywords-field on type ~s names an unknown field ~s."
            ~type-key ~field-key))
        (when (or (getf field-def :base-field)
                (member field-key '(:id :created-at :updated-at)))
          (report-e "valid-keywords-field"
            ":keywords-field on type ~s cannot name base field ~s."
            ~type-key ~field-key))
        (let ((field-type (getf field-def :type))
              (widget (u:tree-get field-def :ui :widget)))
          (when (member field-type '(:password :file :button))
            (report-e "valid-keywords-field"
              ":keywords-field ~s on type ~s cannot have type ~s."
              ~field-key ~type-key ~field-type))
          (when (member widget
                  '(:hidden :image :image-list :markdown :html :file
                    :button :password-new :password-read))
            (report-e "valid-keywords-field"
              ":keywords-field ~s on type ~s cannot use widget ~s."
              ~field-key ~type-key ~widget))
          (unless (or (getf field-def :join-table)
                    (eq field-type :list)
                    (eq field-type :text))
            (report-e "valid-keywords-field"
              ":keywords-field ~s on type ~s must be a list field ~
               (:join-table or :type :list) or a :type :text field."
              ~field-key ~type-key))))
      (valid-view-form-includes-field type-key type-def :keywords-field
        field-key))))

(defun valid-featured-link-field (type-key type-def)
  ":private: A public record's featured link takes its URL from one stored
text column in :view-form and its link text from the field's :open-label
(:widget :link) or :label (:widget :textbox) — a non-blank one. The caption is
link text, not field chrome, so :hide-label never enters into it: the record
body skips this field (render-scalar-dl) and render-web-link reads no
:hide-label. Check the compiled :source too: a column can display another
field's value."
  (when (member :featured-link-field (u:plist-keys type-def))
    (valid-public-metadata-type type-key type-def :featured-link-field)
    (when (or (getf type-def :base) (getf type-def :built-in))
      (report-e "valid-featured-link-field"
        ":featured-link-field is not allowed on base or built-in type ~s."
        ~type-key))
    (let* ((field-key (getf type-def :featured-link-field))
           (field-def (and (keywordp field-key)
                        (u:tree-get type-def :fields field-key)))
           (source (getf field-def :source))
           (ui (getf field-def :ui))
           (label (getf ui :label)))
      (unless (and field-def (not (eq field-key :roles))
                (not (getf field-def :base-field))
                (link-column-p field-def))
        (report-e "valid-featured-link-field"
          ":featured-link-field on type ~s must name a stored :type :text ~
           field with :column t and no :target, :join-table or :path, got ~s."
          ~type-key ~field-key))
      (unless (own-column-source-p type-key field-key source)
        (report-e "valid-featured-link-field"
          ":featured-link-field ~s on type ~s must read its own column ~
           from a :view with :agg :first."
          ~field-key ~type-key))
      (unless (and (member (getf ui :widget) '(:textbox :link))
                (stringp label) (plusp (length (u:trim label))))
        (report-e "valid-featured-link-field"
          ":featured-link-field ~s on type ~s requires :widget :textbox ~
           or :link and a non-blank :label."
          ~field-key ~type-key))
      (valid-view-form-includes-field type-key type-def :featured-link-field
        field-key))))

(defun valid-page-description (type-key type-def)
  ":private: Validate :page-description / :page-description-open on
TYPE-DEF. :page-description, when present, must be a string that
is non-blank (whitespace-only renders an empty block, so blank
counts as empty); it is rejected on :user-setting types (the
settings view auto-opens the single-record form, so a description
there can never render) and on non-visible types (be-types
collects display, non-internal types only, so the key would never
reach the wire; :display nil and a base type omitting :display
are the same invisible state — no default is injected on the base
path — and :internal t is rejected with it, while a rollup
omitting :display defaults to t and passes).
:page-description-open is legal only
together with :page-description. Signals report-e otherwise.
Presence is detected with member on the plist (getf cannot tell
present-nil from absent; present-nil on :page-description is an
error, and on :page-description-open it is a legal explicit
false — the distinction is the check)."
  (let ((present (member :page-description type-def))
        (desc (getf type-def :page-description))
        (open-key (getf type-def :page-description-open)))
    (when present
      (when (getf type-def :user-setting)
        (report-e "valid-page-description"
          ":page-description on :user-setting type ~s never ~
           renders (settings types auto-open their single-record ~
           form); declare it on a list-bearing type instead."
          ~type-key))
      (when (and (member :display type-def)
              (not (getf type-def :display)))
        (report-e "valid-page-description"
          ":page-description on type ~s with :display nil ~
           never reaches the wire (be-types collects display ~
           types only); drop :display nil or the description."
          ~type-key))
      ;; omitted :display on a base type is the same invisible
      ;; state (no overlay injects a default on the base path;
      ;; the compiled def has no :display key, and be-types drops
      ;; it); a rollup alone defaults :display t
      (unless (or (getf type-def :display)
              (and (getf type-def :rollup)
                (not (member :display type-def))))
        (report-e "valid-page-description"
          ":page-description on base type ~s without :display t ~
           never reaches the wire (be-types collects display ~
           types only); declare :display t or drop the ~
           description."
          ~type-key))
      (when (getf type-def :internal)
        (report-e "valid-page-description"
          ":page-description on internal type ~s never reaches ~
           the wire (be-types collects non-internal types only); ~
           drop :internal t or the description."
          ~type-key))
      (unless (stringp desc)
        (report-e "valid-page-description"
          ":page-description on type ~s must be a string, got ~s."
          ~type-key ~desc))
      (unless (> (length (string-trim
                           '(#\space #\tab #\newline #\return) desc))
                 0)
        (report-e "valid-page-description"
          ":page-description on type ~s must not be blank."
          ~type-key)))
    (when (member :page-description-open type-def)
      (unless present
        (report-e "valid-page-description"
          ":page-description-open on type ~s requires ~
           :page-description."
          ~type-key))
      (unless (or (eq open-key t) (null open-key))
        (report-e "valid-page-description"
          ":page-description-open on type ~s must be t or nil, ~
           got ~s."
          ~type-key ~open-key)))))

(defun valid-hide-tab (type-key type-def)
  "Only a page projection may opt out of the Home tab strip."
  (when (u:has (u:plist-keys type-def) :hide-tab)
    (let ((value (getf type-def :hide-tab)))
      (unless (eq (getf type-def :page) t)
        (report-e "valid-hide-tab"
          ":hide-tab is page-only; type ~s is not a page."
          ~type-key))
      (unless (typep value 'boolean)
        (report-e "valid-hide-tab"
          ":hide-tab on page ~s must be t or nil, got ~s."
          ~type-key ~value)))))

(defun valid-visible-only-to (type-key type-def)
  ":private: Validate :visible-only-to on the raw author TYPE-DEF of
TYPE-KEY. The key is optional; present, its value is a non-empty list
of non-empty, unique role-name strings (the :api-roles shape), and
every role must be in the type's effective :type-roles — its role
names in both declaration shapes, plus admin, which every type
resource carries. That membership is the only compile-time catch for a
misspelled role, which would otherwise hide the tab from everyone but
admin: roles are created after validation, so existence cannot be
checked here. Rejected where there is no tab to narrow: :internal t,
:display nil, and a table type omitting :display (the
valid-page-description rule — a rollup omitting :display defaults to
t, and a page is always t). Signals report-e; returns nil."
  (when (member :visible-only-to type-def)
    (let ((only (getf type-def :visible-only-to))
          (declared
            (cons "admin"
              (mapcar #'declared-role-name
                (getf type-def :type-roles)))))
      (unless (and (listp only) only (every #'stringp only))
        (report-e "valid-visible-only-to"
          ":visible-only-to on type ~s must be a non-empty list of ~
           role-name strings; got ~a."
          ~type-key ~only))
      (when (find "" only :test #'equal)
        (report-e "valid-visible-only-to"
          ":visible-only-to role names on type ~s must be non-empty ~
           strings."
          ~type-key))
      (unless (= (length (u:distinct-values only)) (length only))
        (report-e "valid-visible-only-to"
          ":visible-only-to on type ~s has repeated role names."
          ~type-key))
      (dolist (role only)
        (unless (member role declared :test #'equal)
          (report-e "valid-visible-only-to"
            "Role ~a in :visible-only-to on type ~s is not in that ~
             type's :type-roles; declare it there or drop it here."
            ~role ~type-key)))
      (when (getf type-def :internal)
        (report-e "valid-visible-only-to"
          ":visible-only-to on internal type ~s never reaches a tab ~
           (be-types collects non-internal types only); drop :internal ~
           t or the key."
          ~type-key))
      (unless (or (getf type-def :display)
                (getf type-def :page)
                (and (getf type-def :rollup)
                     (not (member :display type-def))))
        (report-e "valid-visible-only-to"
          ":visible-only-to on type ~s without :display t never ~
           reaches a tab (be-types collects display types only); ~
           declare :display t or drop the key."
          ~type-key)))))

(defun expand-compose-hooks (type-key type-def)
  "Scan TYPE-DEF's fields for :compose and synthesize :compose-string lifecycle
hook forms. Returns a plist of :pre-create / :pre-update hook lists to append
after author-declared hooks.

Validates:
- Template is a non-empty string
- Placeholders name existing fields on this type
- No self-reference (placeholder matching the composed field)
- No duplicate :compose-string into the same field via manual hooks"
  (let ((fields (getf type-def :fields))
         (compose-forms nil))
    (loop for field-key in fields by #'cddr
      for field-def in (cdr fields) by #'cddr
      for template = (getf field-def :compose)
      when template
      do (let ((tpl (if (stringp template) template
                      (report-e "expand-compose-hooks"
                        ":compose on field ~s of type ~s must be a string."
                        ~field-key ~type-key))))
           (when (string= tpl "")
             (report-e "expand-compose-hooks"
               ":compose on field ~s of type ~s must be non-empty."
               ~field-key ~type-key))
           ;; Validate placeholders
           (let ((placeholders (compose-string-placeholders tpl)))
             (dolist (ph placeholders)
               (unless (u:has (u:plist-keys fields) ph)
                 (report-e "expand-compose-hooks"
                   "Unknown placeholder ~s in :compose on field ~s of type ~s."
                   ~ph ~field-key ~type-key)))
             ;; Reject self-reference
             (when (member field-key placeholders)
               (report-e "expand-compose-hooks"
                 "Self-reference in :compose on field ~s of type ~s."
                 ~field-key ~type-key)))
           ;; Check for duplicate manual :compose-string into same field
           (dolist (lk '(:pre-create :pre-update))
             (let ((raw (getf type-def lk)))
               (when raw
                 (dolist (form (if (listp raw) raw (list raw)))
                   (when (and (consp form)
                           (eq (car form) :compose-string)
                           (eq (getf (cdr form) :into) field-key))
                     (report-e "expand-compose-hooks"
                       "Duplicate :compose-string into ~s on type ~s: ~
                            field :compose and manual hook both target it."
                       ~field-key ~type-key))))))
           ;; Synthesize the hook form
           (push (list :compose-string
                   :format tpl :into field-key)
             compose-forms)))
    ;; Return plist of hook lists to append
    (when compose-forms
      (let ((forms (nreverse compose-forms)))
        (list :pre-create forms :pre-update forms)))))

;;
;; BEGIN Rollup types (08a compile surface)
;;
;; A :rollup t type is a read-only analytical type: no physical table,
;; no DDL/DML, one grain, one fact table. The compiler stores :phase-a-shape
;; :measure here. The measure SQL generator and the be-list measure branch are
;; 08b; until 08b lands a compiled rollup is fatal if anyone calls be-list. All
;; contract violations below signal report-e at compile time.
;;

(defparameter *model-filter-operators* '(:eq :ne :last-days :calendar)
  "Closed operator set for model-declared :filter clauses (07c). Separate from
the request-time operator table; :like / :in never enter this path.")

(defparameter *rollup-forbidden-field-keys*
  '(:action :validation :validations :compose :compose-string
     :autofill :source-all :write-to :join-table :target)
  "Field attributes that never appear on a rollup field (07b matrix). :button
arrives as a :type value and is checked separately, as are :identity t and
:column t.")

(defun rollup-column-type (model table-key column-key)
  "Effective :type of COLUMN-KEY on TABLE-KEY in the raw model, covering
injected default fields (:id :uuid, timestamps) and the omitted-:type default of
:text."
  (or
    (u:tree-get model table-key :fields column-key :type)
    (u:tree-get (default-fields) column-key :type)
    :text))

(defun valid-non-rollup-keys (model type-key)
  "Reject rollup-only keys on a non-rollup type (07b matrix)."
  (let ((type-def (getf model type-key)))
    (when (u:has (u:plist-keys type-def) :grain)
      (report-e "valid-non-rollup-keys"
        ":grain is rollup-only; type ~s is not a rollup."
        ~type-key))
    (when (u:has (u:plist-keys type-def) :filter)
      (report-e "valid-non-rollup-keys"
        "Model-declared :filter is rollup-only; type ~s is not a ~
         rollup."
        ~type-key))
    ;; :table nil is a rejected :rollup synonym, not an alias
    ;; (07e freeze checklist).
    (when (and (u:has (u:plist-keys type-def) :table)
            (null (getf type-def :table)))
      (report-e "valid-non-rollup-keys"
        ":table nil on type ~s is a compile error, not a rollup ~
         alias; :rollup t is the sole declaration."
        ~type-key))
    ;; :of is page-only vocabulary, unused anywhere in the Lisp
    ;; source before the page item — without this arm an :of on an
    ;; ordinary type rides compile-base-type-def's overlay
    ;; untouched, silently accepted junk.
    (when (u:has (u:plist-keys type-def) :of)
      (report-e "valid-non-rollup-keys"
        ":of is page-only; type ~s is not a page."
        ~type-key))))

(defun valid-rollup-matrix (model type-key type-def grain views)
  "Type-level incompatible-key matrix for :rollup t (07b), including the
grain / :tables contract and the :scope :user compile check. Signals report-e on
the first violation."
  (when (u:has (u:plist-keys type-def) :of)
    (report-e "valid-rollup-matrix"
      ":of is not allowed on rollup type ~s (page-only vocabulary)."
      ~type-key))
  (when (u:has (u:plist-keys type-def) :table)
    (report-e "valid-rollup-matrix"
      "Rollup type ~s must not declare :table; a rollup has no ~
       physical table."
      ~type-key))
  (when (u:has (u:plist-keys type-def) :type)
    (report-e "valid-rollup-matrix"
      "Type ~s has a type-level :type key. Types have no :type; ~
       :rollup t is the sole rollup declaration."
      ~type-key))
  (dolist (key '(:tree :fs-backed :is-leaf :parent-type
                  :user-setting :is-joiner :built-in))
    (when (getf type-def key)
      (report-e "valid-rollup-matrix"
        "Key ~s is not compatible with :rollup t on type ~s."
        ~key ~type-key)))
  (dolist (key '(:create :update :delete))
    (when (getf type-def key)
      (report-e "valid-rollup-matrix"
        "Rollup type ~s is read-only; ~s must be absent or nil."
        ~type-key ~key)))
  (dolist (key *lifecycle-keys*)
    (when (getf type-def key)
      (report-e "valid-rollup-matrix"
        "Lifecycle slot ~s is not allowed on rollup type ~s."
        ~key ~type-key)))
  (when (getf type-def :write-to)
    (report-e "valid-rollup-matrix"
      ":write-to is not allowed on rollup type ~s."
      ~type-key))
  (when (u:has (u:plist-keys type-def) :title-field)
    (report-e "valid-rollup-matrix"
      ":title-field is not allowed on rollup type ~s; usage ~
       events never target a rollup."
      ~type-key))
  (dolist (key '(:author-field :keywords-field :featured-link-field))
    (when (u:has (u:plist-keys type-def) key)
      (report-e "valid-rollup-matrix"
        "~s is not allowed on rollup type ~s; rollups have no ~
         public pages."
        ~key ~type-key)))
  (when (and (u:has (u:plist-keys type-def) :suppress-roles)
          (null (getf type-def :suppress-roles)))
    (report-e "valid-rollup-matrix"
      "Author :suppress-roles nil on rollup ~s; the compiler ~
       auto-sets :suppress-roles t."
      ~type-key))
  (dolist (key '(:add-form :update-form :view-form))
    (when (u:has (u:plist-keys type-def) key)
      (report-e "valid-rollup-matrix"
        "~s is not allowed on rollup type ~s (even nil); only ~
         :list-form is legal."
        ~key ~type-key)))
  (let ((list-form (getf type-def :list-form :missing)))
    (when (or (eq list-form :missing) (null list-form))
      (report-e "valid-rollup-matrix"
        "Rollup type ~s requires :list-form; missing or nil is a ~
         compile error."
        ~type-key))
    (when (equal (getf list-form :fields) nil)
      (report-e "valid-rollup-matrix"
        "Rollup type ~s :list-form (:fields nil) is a compile ~
         error; use (:fields t) or a non-empty field list."
        ~type-key)))
  (let ((view-keys (u:plist-keys views)))
    (unless (and (= (length view-keys) 1) (eq (first view-keys) :main))
      (report-e "valid-rollup-matrix"
        "Rollup type ~s must declare exactly one view (:main); ~
         extra views are not allowed."
        ~type-key)))
  (unless grain
    (report-e "valid-rollup-matrix"
      "Rollup type ~s is missing :grain."
      ~type-key))
  (let ((grain-def (getf model grain)))
    (unless grain-def
      (report-e "valid-rollup-matrix"
        "Rollup type ~s has unknown :grain ~s."
        ~type-key ~grain))
    (unless (getf grain-def :table)
      (report-e "valid-rollup-matrix"
        "Rollup grain ~s of ~s must be a type with a physical ~
         table; a rollup cannot be another rollup's grain."
        ~grain ~type-key)))
  (let ((view-tables (u:tree-get views :main :tables)))
    (cond
      ((null view-tables)
        (report-e "valid-rollup-matrix"
          "Rollup type ~s :views :main :tables is missing or ~
           empty."
          ~type-key))
      ((not (member grain view-tables))
        (report-e "valid-rollup-matrix"
          "Rollup grain ~s of ~s must appear in :views :main ~
           :tables."
          ~grain ~type-key))
      ((not (eq (first view-tables) grain))
        (report-e "valid-rollup-matrix"
          "Rollup grain ~s of ~s must be first in :views :main ~
           :tables; no silent reorder."
          ~grain ~type-key))))
  ;; :scope :user requires :users grain or a grain :user field (same requirement
  ;; as field-level :scope :user). Runtime binding is 08b Step 5; the compile
  ;; error lives here.
  (let ((scope (u:tree-get views :main :scope)))
    (when (or (eq scope :user)
            (and (u:plistp scope) (getf scope :user)))
      (unless (or (eq grain :users)
                (u:tree-get model grain :fields :user))
        (report-e "valid-rollup-matrix"
          ":scope :user on rollup ~s requires grain :users or a ~
           grain type with a :user field; grain ~s has neither."
          ~type-key ~grain)))))

(defun valid-rollup-fields (type-key raw-fields view-tables)
  "Field-level rollup matrix (07b): author :id, reserved record keys,
forbidden attributes, :button, missing :agg, and :source :table membership in
:tables."
  (when (u:has (u:plist-keys raw-fields) :id)
    (report-e "valid-rollup-fields"
      "Rollup type ~s must not declare :id; the compiler injects ~
       it from the grain PK."
      ~type-key))
  (valid-field-names type-key raw-fields)
  (loop
    for field-key in raw-fields by #'cddr
    for field-def in (cdr raw-fields) by #'cddr
    for source = (getf field-def :source)
    for source-table = (getf source :table)
    do
    (dolist (key *rollup-forbidden-field-keys*)
      (when (getf field-def key)
        (report-e "valid-rollup-fields"
          "Field attribute ~s is not allowed on rollup field ~s ~
               of ~s."
          ~key ~field-key ~type-key)))
    (when (equal (getf field-def :type) :button)
      (report-e "valid-rollup-fields"
        ":button fields are not allowed on rollup type ~s."
        ~type-key))
    (when (getf field-def :identity)
      (report-e "valid-rollup-fields"
        ":identity t is not allowed on rollup field ~s of ~s."
        ~field-key ~type-key))
    (when (getf field-def :column)
      (report-e "valid-rollup-fields"
        ":column t is a lie on rollup field ~s of ~s; a ~
             rollup has no table."
        ~field-key ~type-key))
    (unless (getf source :agg)
      (report-e "valid-rollup-fields"
        "Rollup field ~s of ~s must declare :agg in :source."
        ~field-key ~type-key))
    (unless (member source-table view-tables)
      (report-e "valid-rollup-fields"
        "Rollup field ~s of ~s reads from table ~s, which is ~
             not in :views :main :tables."
        ~field-key ~type-key ~source-table))))

(defun rollup-measure-facts (raw-fields)
  "Alist of (field-key . source-table) for real measures — fields whose :agg is
not :first."
  (loop for field-key in raw-fields by #'cddr
    for field-def in (cdr raw-fields) by #'cddr
    for source = (getf field-def :source)
    unless (eq (getf source :agg) :first)
    collect (cons field-key (getf source :table))))

(defun rollup-has-target-p (model source-type target-type)
  (loop with fields = (getf (getf model source-type) :fields)
    for field-def in (cdr fields) by #'cddr
    thereis (eq (getf field-def :target) target-type)))

(defun rollup-xref-neighbors (model view-tables table)
  "Tables in VIEW-TABLES connected to TABLE by a :target field in either
direction (xref edges are undirected for joins)."
  (remove table
    (remove-duplicates
      (loop for other in view-tables
        when (or (rollup-has-target-p model table other)
               (rollup-has-target-p model other table))
        collect other))))

(defun rollup-path-tables (model view-tables grain f-table)
  "Tables on some xref path GRAIN → F-TABLE within VIEW-TABLES. NIL when F-TABLE
is unreachable from GRAIN."
  (let ((on-path nil))
    (labels ((walk (node visited)
               (if (eq node f-table)
                 (progn (pushnew node on-path) t)
                 (let ((reached nil))
                   (dolist (next
                             (rollup-xref-neighbors model
                               view-tables node))
                     (unless (member next visited)
                       (when (walk next (cons next visited))
                         (setf reached t))))
                   (when reached (pushnew node on-path))
                   reached))))
      (walk grain (list grain)))
    on-path))

(defun valid-rollup-single-fact (model type-key grain raw-fields
                                  view-tables)
  "Single fact table (Issue 16) and grain-only (Issue 13) checks."
  (let ((facts (rollup-measure-facts raw-fields)))
    (unless facts
      (report-e "valid-rollup-single-fact"
        "Rollup type ~s is grain-only; at least one author field ~
         must have :agg other than :first."
        ~type-key))
    (loop for (field-key . table) in facts
      when (eq table grain)
      do (report-e "valid-rollup-single-fact"
           "Measure ~s on rollup ~s reads from the grain ~s; a ~
                real measure must read from the fact table."
           ~field-key ~type-key ~table))
    (loop for field-key in raw-fields by #'cddr
      for field-def in (cdr raw-fields) by #'cddr
      for source = (getf field-def :source)
      for table = (getf source :table)
      when (and (eq (getf source :agg) :first)
             (not (eq table grain)))
      do (report-e "valid-rollup-single-fact"
           ":agg :first is grain-only; field ~s on rollup ~s ~
                reads from non-grain table ~s."
           ~field-key ~type-key ~table))
    (let ((fact-tables (remove-duplicates (mapcar #'cdr facts))))
      (when (> (length fact-tables) 1)
        (report-e "valid-rollup-single-fact"
          "Rollup ~s mixes fact tables ~s; one fact table per ~
           rollup (mixed-depth is post-MVP)."
          ~type-key ~fact-tables))
      (let ((f-table (first fact-tables)))
        (unless (eq f-table (car (last view-tables)))
          (report-e "valid-rollup-single-fact"
            "Fact table ~s of rollup ~s must be last in :views ~
             :main :tables; a hop past F is a compile error."
            ~f-table ~type-key))
        (let ((on-path (rollup-path-tables model view-tables
                         grain f-table)))
          (unless on-path
            (report-e "valid-rollup-single-fact"
              "No xref path from grain ~s to fact table ~s for ~
               rollup ~s; name the intermediate hops in :tables."
              ~grain ~f-table ~type-key))
          (dolist (table view-tables)
            (unless (member table on-path)
              (report-e "valid-rollup-single-fact"
                "Table ~s on rollup ~s is an extra arm (not on the ~
                 path ~s → ~s); stars are post-MVP."
                ~table ~type-key ~grain ~f-table))))))))

(defun valid-model-filter-value (type-key clause col-type value)
  "Discrete-family literal check for :eq / :ne (07c). Boolean literals are Lisp
t / nil, not \"true\" or 1."
  (unless (case col-type
            (:boolean (typep value 'boolean))
            ((:text :password) (stringp value))
            (:integer (integerp value))
            (:real (numberp value))
            (:uuid (uuid-p value))
            (t nil))
    (report-e "valid-model-filter-value"
      "Filter clause ~s on ~s needs a literal matching column ~
       type ~s; got ~s."
      ~clause ~type-key ~col-type ~value)))

(defun valid-model-filter-clause (model type-key view-tables clause)
  "Validate one model-declared :filter 4-tuple (07c): table in :tables, column
exists, operator in the closed set, family rules."
  (unless (and (listp clause) (= (length clause) 4))
    (report-e "valid-model-filter"
      "Filter clause ~s on ~s must be a list of exactly four ~
       elements: (table column op value)."
      ~clause ~type-key))
  (destructuring-bind (table-key column-key op value) clause
    (unless (member table-key view-tables)
      (report-e "valid-model-filter"
        "Filter clause ~s on ~s names table ~s, which is not in ~
         :views :main :tables."
        ~clause ~type-key ~table-key))
    (unless (or (u:tree-get model table-key :fields column-key)
              (member column-key (default-fields :keys-only t)))
      (report-e "valid-model-filter"
        "Filter clause ~s on ~s names column ~s, which does not ~
         exist on ~s."
        ~clause ~type-key ~column-key ~table-key))
    (let ((ops *model-filter-operators*))
      (unless (member op ops)
        (report-e "valid-model-filter"
          "Filter operator ~s on ~s is not in the closed set ~s."
          ~op ~type-key ~ops)))
    (let ((col-type (rollup-column-type model table-key column-key)))
      (case op
        ((:eq :ne)
          (when (eq col-type :timestamp)
            (report-e "valid-model-filter"
              ":eq / :ne on date/timestamp column ~s of ~s is a ~
               compile error; use :last-days or :calendar."
              ~column-key ~type-key))
          (valid-model-filter-value type-key clause col-type value))
        (:last-days
          (unless (eq col-type :timestamp)
            (report-e "valid-model-filter"
              ":last-days on ~s requires a timestamp column; ~s ~
               is ~s."
              ~type-key ~column-key ~col-type))
          (unless (and (integerp value) (>= value 1) (<= value 1825))
            (report-e "valid-model-filter"
              ":last-days value ~s on ~s must be an integer in ~
               1..1825."
              ~value ~type-key)))
        (:calendar
          (unless (eq col-type :timestamp)
            (report-e "valid-model-filter"
              ":calendar on ~s requires a timestamp column; ~s is ~
               ~s."
              ~type-key ~column-key ~col-type))
          (unless (eq value :month)
            (report-e "valid-model-filter"
              ":calendar value ~s on ~s must be :month (the value ~
               slot is the extension point)."
              ~value ~type-key)))))))

(defun valid-model-filter (model type-key view-tables)
  "Validate a model-declared :filter (07c): always a list of 4-tuples, own
operator table, family rules, path-bound tables (a clause table in :tables is on
the path after Issue 16 checks). Absent :filter is legal; nil / () are not."
  (let ((type-def (getf model type-key)))
    (when (u:has (u:plist-keys type-def) :filter)
      (let ((filter (getf type-def :filter)))
        (unless (and (listp filter) filter (every #'listp filter))
          (report-e "valid-model-filter"
            ":filter on ~s must be a non-empty list of 4-tuple ~
             clauses; nil, (), a singular clause, and non-lists ~
             are compile errors."
            ~type-key))
        (dolist (clause filter)
          (valid-model-filter-clause model type-key view-tables
            clause))))))

;;
;; BEGIN Embedded child regions (plan 02 — :children vocabulary)
;;
;; A :children declaration on :view-form embeds one child region in the
;; parent's reading form. The vocabulary, shape, and cross-type wiring are
;; validated in a post-stage-1 pass (valid-children): stage-1 compiles each
;; type against the raw full-model, so a child's injected :sortable t on
;; :created-at is not visible while the parent compiles — the cross-type
;; checks must see the compiled child.
;;

(defun valid-children-region-surface (model parent-key child-key)
  ":private: The accepted v1 surface contract for a region parent or
child: a non-base type with a declared non-nil :list-form (the
frontend's no-data early return and the child's tab both need it),
a truthy compiled :display and a non-internal compiled def (the
model-side half of be-types' visibility gate; RBAC allowed stays
runtime). The category legs are asymmetric: a compiled :category
of :user or :system on the parent and of :user on the child
(compute-category: explicit :category wins, :user-setting →
:settings, :built-in → :system, everything else :user). An
Admin-strip content type may host a region (its :category :system
says where the tab lives, not what its rows can carry); the child's
:list-form is the tab the escape hatch opens, and that tab is a
Home-strip tab. A :built-in parent is rejected whatever its
category, and a settings type is neither side: both are app
plumbing. The child additionally needs declared non-nil :view-form
and :add-form (fe-fields emits only declared forms; the region
renderer has no update-form fallback). Signals report-e naming the
failing leg."
  (let ((parent-def (getf model parent-key))
        (child-def (getf model child-key)))
    (flet ((check (type-key type-def)
             (unless type-def
               (report-e "valid-children-region-surface"
                 "~s names no type in this model." ~type-key))
             (when (base-type-p type-key model)
(report-e "valid-children-region-surface"
                 "~s must be a non-base type (an author-defined ~
                  table type); base-model types are not region ~
                  surfaces."
                 ~type-key))
             (unless (getf type-def :list-form)
               (report-e "valid-children-region-surface"
                 "~s requires a declared, non-nil :list-form (the ~
                  region surface needs the list; the frontend ~
                  returns its no-data shell without one)."
                 ~type-key))
             (unless (getf type-def :display)
               (report-e "valid-children-region-surface"
                 "~s must be visible: :display t (be-types collects ~
                  display types only; a region on an invisible type ~
                  can never render)."
                 ~type-key))
             (when (getf type-def :internal)
               (report-e "valid-children-region-surface"
                 "~s must not be :internal (be-list / public rec ~
                  reject internal types; the region could never ~
                  read its rows)."
                 ~type-key))))
      (check parent-key parent-def)
      (check child-key child-def)
      ;; The category legs are asymmetric. A region parent is a
      ;; Home- or Admin-strip content type: :user, or :system --
      ;; which on a non-built-in type is the author's own
      ;; :category :system (the blog's :pages). :settings stays
      ;; out: the Settings view is plumbing. The belt is
      ;; load-bearing: base-type-p is the :base flag, and the
      ;; :usage / :styling built-ins are :base nil :built-in t.
      (let ((category (getf parent-def :category)))
        (unless (member category '(:user :system))
          (report-e "valid-children-region-surface"
            "~s must be a user-category or system-category type ~
             (compiled :category is ~s); settings types are app ~
             plumbing, not region surfaces."
            ~parent-key ~category))
        (when (getf parent-def :built-in)
          (report-e "valid-children-region-surface"
            "~s is a built-in type; built-ins are app plumbing, ~
             not region surfaces, whatever their category."
            ~parent-key)))
      ;; The child is not widened: its :list-form is the tab the
      ;; hop opens, and that tab is a Home-strip tab.
      (let ((category (getf child-def :category)))
        (unless (eq category :user)
          (report-e "valid-children-region-surface"
            "~s must be a user-category type (compiled :category ~
             is ~s); settings / system types are app plumbing, ~
             not region surfaces."
            ~child-key ~category)))
      (dolist (form '(:view-form :add-form))
        (unless (getf child-def form)
          (report-e "valid-children-region-surface"
            "Child ~s requires a declared, non-nil ~s (fe-fields ~
             emits only declared forms; the region renderer has no ~
             fallback)."
            ~child-key ~form))))))

(defun valid-children (compiled-model)
  ":private: Post-stage-1 cross-type :children validation. Walks
every compiled type; a stray TYPE-LEVEL :children is rejected
(the no-:view-form walker catch - :children is legal only inside
:view-form), and a view-form-level :children (key membership on
u:plist-keys - :children nil is rejected here too) is validated:
exactly one region spec as a proper list; the closed spec
alphabet (:type, :via, :sort); :type / :via required; the
parent/child v1 surface contract (valid-children-region-surface
- list-bearing, visible, non-internal, user- or system-category
on the parent and user-category on the child, child view/add
forms); :via naming a singular :target
field on the compiled child whose target is the declaring parent
(effective compiled key - the joiner :reference renaming has run
in stage 1); :sort, when present (key membership; a present-nil
sort value is a malformed sort, not omission), validated against
the COMPILED child by the shared valid-sort-declaration rule
set; and :hide-list t as the required companion on the same
:view-form (key membership, not truthiness). Tree / fs-backed
parents are rejected (the tree vocabulary must never grow a
:children key). Returns COMPILED-MODEL - validate-model's return
value must remain the compiled model, or compile-model's success
path returns nil. The omitted-:sort default (:created-at :asc)
is NOT validated in this pass: injected timestamps are :sortable
t on every legal type and an author override setting :sortable
to anything but t is already a compile error, so validating the
effective default would reject nothing; a present :sort naming
another field is what the shared validator checks. Deliberate -
do not fix."
  (loop for type-key in compiled-model by #'cddr
    for type-def = (getf compiled-model type-key)
    do
    ;; Stray type-level :children: the declaration lives inside
    ;; :view-form, so a type-level key is either the missing-
    ;; :view-form mistake or a stray - one catch either way.
    (when (member :children type-def)
      (report-e "valid-children"
        ":children on type ~s is legal only inside :view-form; ~
         a type-level :children with no :view-form never renders."
        ~type-key))
    ;; Stray type-level :via: compile-base-type-def builds final-def
    ;; with add-to-plist over the author def, so a type-level :via
    ;; survives into the compiled def. :via lives only inside a
    ;; region spec.
    (when (member :via type-def)
      (report-e "valid-children"
        "Type ~s carries a type-level :via key; :via names the ~
         child's FK field and is legal only inside a ~
         :children region spec."
        ~type-key))
    (let ((view-form (getf type-def :view-form)))
      (when (and view-form (member :children (u:plist-keys view-form)))
        (let ((children (getf view-form :children)))
          ;; Tree / fs-backed guard: values, not key presence -
          ;; compile-base-type-def emits both keys even when nil.
          (when (or (getf type-def :tree) (getf type-def :fs-backed))
            (report-e "valid-children"
              ":children is not legal on tree / fs-backed type ~s; ~
               the tree vocabulary uses :parent-type and must never ~
               grow a :children key."
              ~type-key))
          ;; Exactly one region spec, as a proper list. Proper-list
          ;; first: the hazard is getf / plist walks on a dotted
          ;; spec. (cdr (last x)) is the proper-list test: (last x)
          ;; returns the final cons, whose cdr is nil exactly when
          ;; the list is proper.
          (unless (and (listp children)
                    (null (cdr (last children))))
            (let ((bad-children (prin1-to-string children)))
              (report-e "valid-children"
                ":children on type ~s must be a proper list of ~
                 exactly one region spec ((:type ... :via ...)), ~
                 got ~a."
                ~type-key ~bad-children)))
(let ((count (length children)))
            (unless (= count 1)
              (report-e "valid-children"
                ":children on type ~s must declare exactly one ~
                 region spec; got ~d."
                ~type-key ~count)))
          (let ((spec (first children)))
            (unless (and (u:plistp spec) (evenp (length spec)))
              (report-e "valid-children"
                "Region spec on type ~s must be a plist; got ~s."
                ~type-key ~spec))
            (let ((spec-keys (u:plist-keys spec)))
              (dolist (key spec-keys)
                (unless (member key '(:type :via :sort))
                  (report-e "valid-children"
                    "Unknown key ~s in :children region spec on ~
                     type ~s. Legal keys: :type, :via, :sort."
                    ~key ~type-key)))
              (unless (member :type spec-keys)
                (report-e "valid-children"
                  ":children region spec on type ~s is missing the ~
                   required :type (the child type)."
                  ~type-key))
              (unless (member :via spec-keys)
                (report-e "valid-children"
                  ":children region spec on type ~s is missing the ~
                   required :via (the child's FK field back to the ~
                   declaring parent)."
                  ~type-key))
              (let ((child-key (getf spec :type))
                    (via-key (getf spec :via)))
                (valid-children-region-surface compiled-model type-key
                  child-key)
                ;; :via names a singular :target field on the
                ;; compiled child whose target is the declaring
                ;; parent.
                (let ((via-def (u:tree-get compiled-model child-key
                                 :fields via-key)))
                  (cond
                    ((null via-def)
                      (report-e "valid-children"
                        ":via ~s on type ~s names no field on ~s."
                        ~via-key ~type-key ~child-key))
                    ((or (getf via-def :join-table)
                       (not (getf via-def :target)))
                      (report-e "valid-children"
                        ":via ~s on type ~s must name a :target (FK) ~
                         field on ~s."
                        ~via-key ~type-key ~child-key))
((not (equal (getf via-def :target) type-key))
                      (let ((actual (getf via-def :target)))
                        (report-e "valid-children"
                          ":via ~s must target the declaring parent ~s; ~
                           it targets ~s."
                          ~via-key ~type-key ~actual)))))
                ;; :sort, when present, validates against the
                ;; compiled child (stage-1 runs against the raw
                ;; model, so the child's injected :sortable t is
                ;; visible only here).
                (when (member :sort spec-keys)
                  (valid-sort-declaration child-key :sort
                    (u:tree-get compiled-model child-key :fields)
                    (getf spec :sort)))
                ;; :hide-list t is the required companion (key
                ;; membership, not truthiness - an explicit nil is
                ;; the same error).
                (unless (and (member :hide-list (u:plist-keys view-form))
                          (eq (getf view-form :hide-list) t))
                  (report-e "valid-children"
                    ":children on type ~s requires :hide-list t on ~
                     the same :view-form; declare it to suppress the ~
                     parent table under the reading form."
                    ~type-key))))))))
      finally (return compiled-model)))

;;
;; END Embedded child regions (plan 02)
;;

(defun valid-rollup-field-types (model type-key raw-fields)
  "Field :type vs :agg checks (07a / Issue 13). The default-to-:text rule
stands; no inference from grain or agg."
  (loop for field-key in raw-fields by #'cddr
    for field-def in (cdr raw-fields) by #'cddr
    for source = (getf field-def :source)
    for agg = (getf source :agg)
    for column = (getf source :column)
    for declared = (or (getf field-def :type) :text)
    for source-type = (rollup-column-type model
                        (getf source :table) column)
    do (case agg
         (:first
           (unless (eq declared source-type)
             (report-e "valid-rollup-field-types"
               "Pass-through ~s on ~s declares :type ~s but ~
                    grain column is ~s."
               ~field-key ~type-key ~declared ~source-type)))
         (:count
           (unless (eq declared :integer)
             (report-e "valid-rollup-field-types"
               ":count measure ~s on ~s must be :type ~
                    :integer; got ~s."
               ~field-key ~type-key ~declared)))
         (:avg
           (unless (eq declared :real)
             (report-e "valid-rollup-field-types"
               ":avg measure ~s on ~s must be :type :real; ~
                    got ~s."
               ~field-key ~type-key ~declared)))
         (:sum
           (unless (member source-type '(:integer :real))
             (report-e "valid-rollup-field-types"
               ":sum measure ~s on ~s needs a numeric source ~
                    column; ~s is ~s."
               ~field-key ~type-key ~column ~source-type))
           (unless (eq declared source-type)
             (report-e "valid-rollup-field-types"
               ":sum measure ~s on ~s must declare :type ~s ~
                    (same as source); got ~s."
               ~field-key ~type-key ~source-type ~declared)))
         ((:list :distinct)
           (unless (eq declared source-type)
             (report-e "valid-rollup-field-types"
               ":list / :distinct measure ~s on ~s must ~
                    declare :type ~s (same as source); got ~s."
               ~field-key ~type-key ~source-type ~declared)))
         (otherwise
           (report-e "valid-rollup-field-types"
             "Unknown :agg ~s on field ~s of rollup ~s."
             ~agg ~field-key ~type-key)))))

(defun rollup-normalize-fields (type-key fields)
  "Rollup :fields are written as a list of (key def) pairs (the 07a–07e
authoring form). A plist is also accepted.  Returns the plist form; signals
report-e on any other shape."
  (cond
    ((null fields)
      (report-e "rollup-normalize-fields"
        "Rollup type ~s has no :fields."
        ~type-key))
    ((u:plistp fields) fields)
    ((and (listp fields)
       (every (lambda (p)
                (and (listp p) (= (length p) 2)
                  (keywordp (first p))))
         fields))
      (apply #'append fields))
    (t
      (report-e "rollup-normalize-fields"
        ":fields on rollup ~s must be a list of (field ~
         definition) pairs; got ~s."
        ~type-key ~fields))))

(defun rollup-injected-id (grain)
  "The single injected field on a rollup: :id from the grain PK. No :column t,
no :primary-key t, no :target, no default."
  `(:id (:type :uuid
          :source (:view :main :table ,grain :column :id
                    :agg :first))))

(defun rollup-compile-fields (type-key model grain raw-fields)
  "Compile a rollup's fields: the injected grain :id plus the author fields
(already normalized to a plist). Omitted :type defaults to :text (07a / Issue
13) — applied here, not in compile-field, so base-type behavior is unchanged. No
:created-at / :updated-at, no :reference renaming."
  (labels ((default-type (field-def)
             (if (getf field-def :type)
               field-def
               (add-to-plist field-def (list :type :text)))))
    (let ((fields (append (rollup-injected-id grain)
                    (mapcar
                      (lambda (f)
                        (if (and (listp f) (keywordp (first f)))
                          (default-type f)
                          f))
                      (u:deep-copy raw-fields)))))
      (loop
        for field-key in fields by #'cddr
        for field-def in (cdr fields) by #'cddr
        appending
        (list field-key
          (compile-field model type-key field-key field-key
            field-def))))))

;;
;; BEGIN Page types (:page t — editable content pages)
;;
;; Prose an app user is meant to edit — About page, house style
;; guide, landing blurb — is a row of an ordinary content type, not
;; model text. A :page t sibling type is a read-only projection of
;; one of those rows, selected by a type-level :filter that pins
;; every identity field of the content type with :eq (the composite
;; identity index makes the result 0 or 1 rows), rendered as a full
;; page in the type selector: no list chrome, always expanded, an
;; empty state when the row does not exist yet. The page is tableless
;; (:phase-a-shape :page beside :measure) with a direct parameterized
;; select at runtime — no view machinery, no compile-field, no
;; shared-validator edits. Authorization is the page's own
;; type-resource read (the be-list dispatch); content rows are never
;; consulted (the rollup precedent).
;;

(defparameter *page-column-types*
  '(:text :integer :real :boolean :timestamp :uuid)
  ":private: Stored scalar column types a page may filter on and
project. Declared type is not storage: a :target field declares
:type :text — the display type — while its column stores a UUID, a
:column nil virtual field has no column at all, and :join-table /
:file storage lives elsewhere. None of them is a page column.")

(defparameter *page-widgets*
  '(:textbox :link :textarea :code :markdown :html :stars :checkbox
    :select :heading)
  ":private: Positive allowlist of widgets a page field may declare.
Every entry has a read-only render in the frontend's
renderReadOnlyField; everything else in *widgets* requires machinery
a page field cannot declare (:search-select needs :target,
:file-path needs file fields, :image / :image-list are not
projectable scalars). A positive list also stays correct when
*widgets* grows a new entry.")

(defun page-content-field-def (model of-type field-key)
  ":private: Effective raw def of FIELD-KEY on the page content type
OF-TYPE: the author field def, or the injected default-fields def
(:id / :created-at / :updated-at — all stored scalars), or nil when
the key names neither."
  (or (u:tree-get model of-type :fields field-key)
    (getf (default-fields) field-key)))

(defun valid-page-column (model type-key of-type field-key)
  ":private: Storage check for one page column — a :filter clause or
a projected field: FIELD-KEY must be a real stored scalar column of
the content type OF-TYPE. The shared filter validator checks
*declared* type only (rollup-column-type is declared-type-only), and
declared type is not storage. Signals report-e naming the field;
returns the effective def otherwise."
  (let ((def (page-content-field-def model of-type field-key)))
    (unless def
      (report-e "valid-page-column"
        "Field ~s on page type ~s does not exist on content type ~s."
        ~field-key ~type-key ~of-type))
    (unless (member field-key (default-fields :keys-only t))
      (unless (and (getf def :column)
               (not (getf def :target))
               (not (getf def :join-table)))
        (report-e "valid-page-column"
          "Field ~s of ~s is not a stored column of the content ~
           type (a :target field stores a UUID FK, a :column nil ~
           field is virtual, a :join-table field stores on another ~
           table); a page column must be a stored scalar."
          ~field-key ~of-type)))
    (let ((col-type (or (getf def :type) :text)))
      (unless (member col-type *page-column-types*)
        (report-e "valid-page-column"
          "Field ~s of ~s has type ~s; page columns must be stored ~
           scalars (~{~a~^, ~})."
          ~field-key ~of-type ~col-type ~*page-column-types*)))
    def))

(defun page-identity-fields (model of-type)
  ":private: Author field keys carrying :identity t on the content
type OF-TYPE."
  (loop for field-key in (u:tree-get model of-type :fields) by #'cddr
    for field-def in (cdr (u:tree-get model of-type :fields)) by #'cddr
    when (getf field-def :identity)
    collect field-key))

(defun valid-page-filter-identity (model type-key of-type filter)
  ":private: The at-most-one-row rule, as an identity-set rule: the
content-type fields pinned by (of identity-field :eq literal) must
be exactly the whole :identity t set of OF-TYPE. :identity t
columns form one composite unique index (ix_<table>_identity), so
uniqueness holds on the tuple — one pinned column of two guarantees
nothing, and a composite containing a :target identity field (the
Model Bank :ratings shape) cannot be pinned by a scalar literal at
all. Clauses that are not identity :eq pins — :eq on a non-identity
column, :ne / :last-days / :calendar — are ride-alongs: legal on
storage-legal columns, never counting toward the pin (a filter
whose every :eq is a ride-along dies below as an unpinned identity
set). Signals report-e."
  (let* ((identity-fields (page-identity-fields model of-type))
         (pinned (loop for clause in filter
                   when (and (eq (third clause) :eq)
                          (member (second clause) identity-fields))
                   collect (second clause)))
         (missing (remove-if
                    (lambda (k) (member k pinned))
                    identity-fields)))
    (unless identity-fields
      (report-e "valid-page-filter-identity"
        "Content type ~s of page ~s declares no :identity t fields; ~
         a page selects one row by pinning every identity field."
        ~of-type ~type-key))
    (dolist (field-key missing)
      (let ((def (u:tree-get model of-type :fields field-key)))
        (if (or (getf def :target)
              (getf def :join-table)
              (not (getf def :column)))
          (report-e "valid-page-filter-identity"
            "Identity field ~s of ~s cannot be pinned by a scalar ~
             literal (it stores a UUID, lives on another table, or ~
             is virtual); page ~s cannot select one row."
            ~field-key ~of-type ~type-key)
          (report-e "valid-page-filter-identity"
            "Page ~s does not pin identity field ~s of ~s; :identity ~
             t columns form one composite unique index, so every ~
             identity field must be pinned with :eq (a non-identity ~
             :eq never counts — it is a ride-along)."
            ~type-key ~field-key ~of-type))))))

(defun valid-page-matrix (model type-key type-def)
  ":private: Type-level matrix for :page t (the valid-rollup-matrix
shape): incompatible keys by membership (an explicit nil is the same
mistake as t — the key names machinery a page does not have), the
required :of / :filter / :view-form / :fields keys, the content type
contract, and the filter's identity-pin rule. Returns the validated
:of type-key. Signals report-e on the first violation. Does not call
valid-page-description: both existing call sites run it on raw defs
where a page would die in the visibility rule with a message naming
neither pages nor descriptions, and on a compiled def it always
silently passes (the overlay's :display t satisfies the rule) — the
matrix's own rejection is the check that names pages."
  (let ((keys (u:plist-keys type-def))
        (of-type (getf type-def :of)))
    ;; -- incompatible keys, rejected by key membership --
    (dolist (key '(:table :type :grain :views :children :via
                   :write-to :title-field :author-field :keywords-field
                   :featured-link-field
                   :default-sort :page-description :page-description-open
                   :list-form :add-form :update-form))
      (when (member key keys)
        (report-e "valid-page-matrix"
          "Key ~s is not compatible with :page t on type ~s."
          ~key ~type-key)))
    ;; Compiled-only keys: the add-to-plist overlay merges with (or
    ;; new old), so a computed nil cannot overwrite an author value —
    ;; a zero-bind page computes :page-params as (), and an
    ;; author-supplied :page-params would survive that merge and
    ;; corrupt the runtime bind list. The rejection, not emission
    ;; order, is the guard. :table-name on a page is a lie about a
    ;; table that does not exist; the DDL / DML artifacts describe
    ;; machinery the stage-2 widening declines to run.
    (dolist (key '(:table-name :create-table-sql :insert-sql
                   :update-sql :delete-sql :search-sql
                   :page-table :page-columns :page-where
                   :page-params))
      (when (member key keys)
        (report-e "valid-page-matrix"
          "Key ~s is compiler-owned and not allowed on page type ~s."
          ~key ~type-key)))
    (dolist (key '(:tree :fs-backed :is-leaf :parent-type
                   :user-setting :is-joiner :built-in :base
                   :internal))
      (when (member key keys)
        (report-e "valid-page-matrix"
          "Key ~s is not compatible with :page t on type ~s."
          ~key ~type-key)))
    (dolist (key *lifecycle-keys*)
      (when (member key keys)
        (report-e "valid-page-matrix"
          "Lifecycle slot ~s is not allowed on page type ~s."
          ~key ~type-key)))
    (dolist (key '(:create :update :delete))
      (when (getf type-def key)
        (report-e "valid-page-matrix"
          "Page type ~s is read-only; ~s must be absent or nil."
          ~type-key ~key)))
    (when (and (member :suppress-roles keys)
            (null (getf type-def :suppress-roles)))
      (report-e "valid-page-matrix"
        "Author :suppress-roles nil on page ~s; the compiler ~
         auto-sets :suppress-roles t."
        ~type-key))
    (when (and (member :display keys)
            (not (eq (getf type-def :display) t)))
      (report-e "valid-page-matrix"
        ":display on page type ~s must be t or omitted; use ~
         :hide-tab t to hide its Home tab."
        ~type-key))
    ;; Load-bearing, not belt: the (or new old) overlay would
    ;; silently clobber an author :category with the page's :user,
    ;; and the fallback message interpolates the whole def — this is
    ;; the only check that names pages.
    (when (and (member :category keys)
            (not (eq (getf type-def :category) :user)))
      (report-e "valid-page-matrix"
        ":category on page type ~s must be :user or omitted (the ~
         Home strip is the page surface; settings auto-open and the ~
         Admin strip are not)."
        ~type-key))
    ;; -- :of contract --
    (unless of-type
      (report-e "valid-page-matrix"
        "Page type ~s is missing :of (the content type whose row it ~
         projects)."
        ~type-key))
    (let ((of-def (getf model of-type)))
      (unless of-def
        (report-e "valid-page-matrix"
          "Page type ~s names unknown :of ~s."
          ~type-key ~of-type))
      (when (eq of-type type-key)
        (report-e "valid-page-matrix"
          "Page type ~s names itself as :of; a page projects another ~
           type's row."
          ~type-key))
      ;; Checked on the raw def: stage-1 compiles types one at a
      ;; time, so the target's :phase-a-shape may not exist yet.
      (dolist (key '(:rollup :page :base :built-in :internal
                     :is-joiner :tree :fs-backed))
        (when (getf of-def key)
          (report-e "valid-page-matrix"
            ":of ~s of page ~s must be an ordinary author table ~
             type; ~s is set on it."
            ~of-type ~type-key ~key))))
    ;; -- :filter contract --
    (let ((filter (getf type-def :filter)))
      (unless (and (listp filter) filter (every #'listp filter))
        (report-e "valid-page-matrix"
          ":filter on page ~s must be a non-empty list of 4-tuple ~
           clauses; nil, (), a singular clause, and non-lists are ~
           compile errors."
          ~type-key))
      (dolist (clause filter)
        (valid-model-filter-clause model type-key (list of-type)
          clause)
        (valid-page-column model type-key of-type (second clause)))
      (valid-page-filter-identity model type-key of-type filter))
    ;; -- :view-form and :fields contracts --
    (let ((view-form (getf type-def :view-form :missing)))
      (when (or (eq view-form :missing) (null view-form))
        (report-e "valid-page-matrix"
          "Page type ~s requires :view-form (the ~
           rollup-requires-:list-form precedent): the reader may not ~
           hold read on the content type, so the page cannot borrow ~
           its forms."
          ~type-key))
      (when (member :hide-list (u:plist-keys view-form))
        (report-e "valid-page-matrix"
          ":hide-list on the :view-form of page ~s is a compile ~
           error (even as nil); the key transiently suppresses a ~
           list, and a page has no list."
          ~type-key))
      (when (member :children (u:plist-keys view-form))
        (report-e "valid-page-matrix"
          ":children on the :view-form of page ~s is a compile ~
           error; a page has no list to embed a region into."
          ~type-key))
      (let ((form-fields (getf view-form :fields)))
        (unless (or (eq form-fields t)
                (and (listp form-fields) form-fields))
          (report-e "valid-page-matrix"
            ":view-form :fields on page ~s must be t or a non-empty ~
             field list."
            ~type-key))))
    (let ((fields (getf type-def :fields)))
      (unless (and (u:plistp fields) fields)
        (report-e "valid-page-matrix"
          ":fields on page ~s must be a non-empty plist of ~
           presentation overlays (a rollup-style pair list does not ~
           compile here)."
          ~type-key)))
    of-type))

(defun valid-page-field-ui (model type-key of-type field-key
                            field-def)
  ":private: Validate one page field and return its finalized :ui
plist: the field def is :ui only (any other key is silently ignored
junk on a hand-built compiled field), the key names a projectable
column (valid-page-column), :ui runs finalize-ui, and the finalized
widget must be in the positive page allowlist with its content-type
rules (:link / :markdown / :html / :textarea / :code / :heading need :type :text,
:checkbox needs :boolean, :stars needs a number, :select needs static
:options — finalize-ui checks shape only, and compile-field, which
owns the options requirement everywhere else, never runs on a page
field). Signals report-e."
  (dolist (key (u:plist-keys field-def))
    (unless (eq key :ui)
      (report-e "valid-page-fields"
        "Key ~s on page field ~s of ~s is not allowed; a page field ~
         is a presentation overlay — :ui only."
        ~key ~field-key ~type-key)))
  ;; Page fields bypass compile-field, so reject the filter declaration
  ;; here even for an existing kind or a present nil. A page has no list
  ;; toolbar on which such a control could render.
  (when (member :filter-with
                (u:plist-keys (getf field-def :ui)))
    (report-e "valid-page-field-ui"
      ":filter-with is not valid on page field ~s of ~s; page fields ~
       have no list-form filter control."
      ~field-key ~type-key))
  (let* ((def (valid-page-column model type-key of-type field-key))
         (ui (finalize-ui field-key (getf field-def :ui)))
         (widget (getf ui :widget))
         (col-type (or (getf def :type) :text)))
    (unless (member widget *page-widgets*)
      (report-e "valid-page-fields"
        "Widget ~s on page field ~s of ~s is not in the page ~
         allowlist ~s."
        ~widget ~field-key ~type-key ~*page-widgets*))
    (case widget
      (:link
        (unless (link-column-p def)
          (report-e "valid-page-fields"
            ":widget :link on page field ~s of ~s requires a stored ~
             :type :text content column without :path."
            ~field-key ~type-key)))
      ((:markdown :html)
        (unless (eq col-type :text)
          (report-e "valid-page-fields"
            ":widget ~s on page field ~s of ~s requires a :type :text ~
             content column; it is ~s."
            ~widget ~field-key ~type-key ~col-type)))
      ((:textarea :code :heading)
        (unless (eq col-type :text)
          (report-e "valid-page-fields"
            ":widget ~s on page field ~s of ~s requires a :type ~
             :text content column; it is ~s."
            ~widget ~field-key ~type-key ~col-type)))
      (:checkbox
        (unless (eq col-type :boolean)
          (report-e "valid-page-fields"
            ":widget :checkbox on page field ~s of ~s requires a ~
             :type :boolean content column; it is ~s."
            ~field-key ~type-key ~col-type)))
      (:stars
        (unless (member col-type '(:integer :real))
          (report-e "valid-page-fields"
            ":widget :stars on page field ~s of ~s requires an ~
             :integer or :real content column; it is ~s."
            ~field-key ~type-key ~col-type)))
      (:select
        ;; Static options are the only mode here: relation mode
        ;; needs :target, and a page field cannot declare one.
        (unless (and (listp (getf ui :options))
                 (getf ui :options))
          (report-e "valid-page-fields"
            ":widget :select on page field ~s of ~s requires a ~
             non-empty static :options list (relation mode needs ~
             :target, which a page field cannot declare)."
            ~field-key ~type-key))))
    ui))

(defun valid-page-fields (model type-key type-def of-type)
  ":private: Field-level page matrix: no author :id, every :fields
key validated by valid-page-field-ui (returns the finalized :ui),
at most one :heading field (a page is title and body; the title is
the one heading — a second signals, naming the field), and the
:view-form field list must name declared page fields — :id
included in that prohibition. Returns the plist of finalized :ui
values keyed by field key. Signals report-e."
  (let ((fields (getf type-def :fields)))
    (when (member :id (u:plist-keys fields))
      (report-e "valid-page-fields"
        "Page type ~s must not declare :id; the compiler injects it ~
         as a non-displayed pass-through of the content row's id."
        ~type-key))
    ;; let*, not let: the uis init form (the loop) references its
    ;; sibling binding heading-seen, which a plain let would leave
    ;; unbound during the init evaluation.
    (let* ((heading-seen nil)
           (uis
            (loop
              for field-key in fields by #'cddr
              for field-def in (cdr fields) by #'cddr
              for ui = (valid-page-field-ui model type-key of-type
                         field-key field-def)
              ;; At most one :heading per page: a page is title and
              ;; body, the title is the one heading, and the markdown
              ;; body makes all the headings it wants. Counted here,
              ;; not in valid-page-field-ui — the rule is about the
              ;; page, not one field.
              when (eq (getf ui :widget) :heading)
              do (if heading-seen
                   (report-e "valid-page-fields"
                     "Page ~s declares a second :widget :heading ~
                      field ~s; a page is title and body, the title ~
                      is the one heading, and the markdown body ~
                      makes all the headings it wants."
                     ~type-key ~field-key)
                   (setf heading-seen t))
              nconc (list field-key ui))))
      (let ((form-fields (u:tree-get type-def :view-form :fields)))
        (unless (eq form-fields t)
          (dolist (field-key form-fields)
            (unless (member field-key (u:plist-keys fields))
              (report-e "valid-page-fields"
                ":view-form on page ~s names ~s, which the page does ~
                 not declare in :fields."
                ~type-key ~field-key)))))
      uis)))

(defun compile-page-fields (model raw-fields of-type uis)
  ":private: Build the compiled page :fields plist by hand — page
fields never call compile-field (its :widget :markdown rule requires
:column t, and setting :column t to sneak past would also emit
create-SQL). Each field carries: the content column's effective
:type (omitted model :type means :text), :default :null on every
field (fe-fields emits :default unconditionally, and a hand-built
field without the key serializes its nil as the truthy [] through
plist-to-json — the :user-setting comment's trap), :column nil, the
finalized :ui, :source (:table <of> :column <field>) with no :view
and no :agg (load-bearing: compile-field-stage-2 takes the copy
branch, and fe-fields' wire :table honestly names the content type),
:name-sql from the pure column-name helper on the raw content def,
and :sortable / :searchable / :not-null nil (:searchable nil is
what makes a non-blank search 400). Plus the injected :id
pass-through, first like every injected default (no :ui, so
fe-fields never emits it; a record without an id is not a record)."
  (let ((author-fields
          (loop
            for field-key in raw-fields by #'cddr
            for content-def = (page-content-field-def model of-type
                               field-key)
            append (list field-key
                     (list
                       :type (or (getf content-def :type) :text)
                       :default :null
                       :column nil
                       :ui (getf uis field-key)
                       :source (list :table of-type :column field-key)
                       :name-sql (column-name model of-type field-key
                                   content-def)
                       :sortable nil
                       :searchable nil
                       :not-null nil)))))
    (append
      (list
        :id
        (list
          :type :uuid
          :default :null
          :column nil
          :base-field t
          :source (list :table of-type :column :id)
          :name-sql (column-name model of-type :id
                      (getf (default-fields) :id))))
      author-fields)))

(defun compile-page-type-def (model type-key)
  "Compile a :page t type-def: a read-only, tableless projection of
one row of :of, selected by :filter, rendered through its own
:view-form. No :table-name, no DDL / DML (stage-2 and create-tables
key off :phase-a-shape :page); the runtime query parts (:page-table
/ :page-columns / :page-where / :page-params) are computed in
stage-2. Authorization is the page's own type-resource read (the
be-list dispatch names the page shape); content rows are never
consulted."
  (let* ((type-def (getf model type-key))
         (of-type (valid-page-matrix model type-key type-def))
         (filter (getf type-def :filter))
         (uis (valid-page-fields model type-key type-def of-type))
         (fields (compile-page-fields model
                   (getf type-def :fields) of-type uis))
         (roles (when (type-has-roles type-def)
                  (getf type-def :type-roles '("admin"))))
         ;; add-to-plist over the author def, the
         ;; compile-rollup-type-def shape: the merge computes each
         ;; key as (or new old), so the nil values below land as nil
         ;; precisely because the matrix rejects the author keys
         ;; they guard. Do not diverge into remf / append — a future
         ;; defaulting layer that injects such a key breaks pages
         ;; and rollups identically, and the fix belongs there.
         (final-def (add-to-plist
                      type-def
                      (list
                        :internal nil
                        :create nil
                        :update nil
                        :delete nil
                        :type-roles roles
                        :category :user
                        :fields fields
                        :phase-a-shape :page
                        :of of-type
                        :filter filter
                        :suppress-roles t
                        :display t))))
    ;; The belt: the page's :view-form must be an otherwise-legal
    ;; form plist — *form-keys* is the closed set, there are no
    ;; page-only form keys, and valid-hide-list also rejects
    ;; :default-sort on the view form (the second compile-time wall
    ;; behind page-be-list's sort rejection).
    (valid-form-fields type-key final-def)
    (valid-hide-list type-key final-def)
    final-def))

;;
;; END Page types (:page t — editable content pages)
;;

(defun compile-rollup-type-def (model type-key)
  "Compile a :rollup t type-def (07a/07b/07c/07d Lisp). No :table-name key is
stored — a rollup has no physical table, and a phantom rt_<rollup> must not
exist even as a string. DDL / DML skips key off :phase-a-shape :measure (stage-2
/ create-tables). The measure SQL generator and the be-list branch are 08b."
  (let* ((type-def (getf model type-key))
          (grain (getf type-def :grain))
          (views (getf type-def :views))
          (view-tables (u:tree-get views :main :tables))
          (raw-fields (rollup-normalize-fields type-key
                        (getf type-def :fields))))
    (valid-rollup-matrix model type-key type-def grain views)
    (valid-page-description type-key type-def)
    (valid-rollup-fields type-key raw-fields view-tables)
    (valid-rollup-single-fact model type-key grain raw-fields
      view-tables)
    (valid-model-filter model type-key view-tables)
    (valid-rollup-field-types model type-key raw-fields)
    (let* ((fields (rollup-compile-fields type-key
                     (add-to-plist model
                       (list type-key
                         (add-to-plist type-def
                           (list :fields raw-fields))))
                     grain raw-fields))
            (roles (when (type-has-roles type-def)
                     (getf type-def :type-roles '("admin"))))
            (final-def (add-to-plist
                         type-def
                         (list
                           :internal nil
                           :create nil
                           :type-roles roles
                           :category (compute-category type-def)
                           :fields fields
                           :phase-a-shape :measure
                           :grain grain
                           :suppress-roles t
                           :default-sort (getf type-def :default-sort)
                           :display
                           (if (u:has (u:plist-keys type-def)
                                 :display)
                             (getf type-def :display)
                             t)))))
      (valid-form-fields type-key final-def)
      ;; Required enforcement here, not belt-only: the rollup
      ;; matrix permits extra keys inside :list-form, so this
      ;; validator is the only :hide-list / closed-key check on
      ;; the rollup path.
      (valid-hide-list type-key final-def)
      (valid-default-sort type-key final-def)
      (valid-filter-with-list-form type-key final-def)
      final-def)))

(defun compile-type-def (model type-key)
  (let ((type-def (getf model type-key)))
    (valid-visible-only-to type-key type-def)
    (valid-hide-tab type-key type-def)
    (cond
      ;; :page t is the sole declaration (the :rollup t precedent):
      ;; a present key with any other value is a compile error, not
      ;; an alias.
      ((and (member :page (u:plist-keys type-def))
         (not (eq (getf type-def :page) t)))
        (report-e "compile-type-def"
          ":page on type ~s must be t; nil is not a declaration."
          ~type-key))
      ((and (getf type-def :page) (getf type-def :rollup))
        (report-e "compile-type-def"
          "Type ~s cannot be both :page t and :rollup t."
          ~type-key))
      ((getf type-def :rollup)
        (compile-rollup-type-def model type-key))
      ((getf type-def :page)
        (compile-page-type-def model type-key))
      (t (compile-base-type-def model type-key)))))

(defun valid-field-names (type-key raw-fields)
  ":private: Author field keys must not collide with names the
wire objects already carry: :update / :delete (the per-row
capability flags be-list / be-rec emit on every record — a
same-named author field would be shadowed there), :hide-list (the
form option fe-fields appends beside the field entries in each form
object — a same-named author field would emit into the same JSON
object), and :public-url (the public-page permalink be-list / be-rec
decorate on records of a public type — same shadowing). Runs on the
raw author :fields plist, before add-default-fields / compile-fields,
so injected keys and author keys cannot be confused. Rollups reject
the same names in valid-rollup-fields (their records carry the flags
too, and valid-rollup-fields calls this validator)."
  (loop for field-key in raw-fields by #'cddr
    when (member field-key '(:update :delete :hide-list :public-url))
    do (report-e "valid-field-names"
         "Field key ~s on type ~s is reserved (the per-record ~
          update / delete capability flags, the form option ~
          :hide-list, and the public-page :public-url permalink ~
          ride the same wire objects as author fields); rename the ~
          field."
         ~field-key ~type-key)))

(defun valid-default-field-override (type-key field-key field-def)
  ":private: Author redeclaration of an injected default field
(:id / :created-at / :updated-at) is a presentation override,
not a redefinition. :id cannot be redeclared in v1. The two
timestamps accept :ui and :sortable only; every other key
reshapes the injection's contract and is a compile error.
:sortable nil is rejected outright (add-to-plist merges with
(or new old), so nil cannot beat the injected t; the :false
spelling arrives with Model value vocabulary). :ui must carry
:read-only t and :widget :textbox or :date-time (or omit :widget — finalize-ui
fills it): the field is :base-field and never writable, so an
editable widget would submit a value the write path drops.
An explicit :widget nil is rejected like any other widget
value (presence via u:plist-keys; getf truthiness would treat
it as omission). Signals report-e."
  (when (eq field-key :id)
    (report-e "valid-default-field-override"
      "Field ~s on type ~s is injected and cannot be redeclared ~
       in v1. Presentation overrides are :created-at and ~
       :updated-at only."
      ~field-key ~type-key))
  (dolist (key (u:plist-keys field-def))
    (unless (member key *default-field-override-keys*)
      (report-e "valid-default-field-override"
        "Field ~s on type ~s is injected; only ~{~a~^, ~} may be ~
         overridden. ~s would reshape the injection."
        ~field-key ~type-key ~*default-field-override-keys* ~key)))
  (when (member :sortable (u:plist-keys field-def))
    (let ((sortable (getf field-def :sortable)))
      (unless (eq sortable t)
        (report-e "valid-default-field-override"
          ":sortable on injected field ~s of type ~s must be t or ~
           omitted (the injected default is t). An explicit nil ~
           cannot override it until Model value vocabulary lands ~
           :false; got ~s."
          ~field-key ~type-key ~sortable))))
  (let ((ui (getf field-def :ui)))
    (unless (and ui (u:plistp ui))
      (report-e "valid-default-field-override"
        "Override of injected field ~s on type ~s requires a :ui ~
         plist (the field has no widget otherwise and never ~
         reaches the wire); got ~s."
        ~field-key ~type-key ~ui))
    ;; Presence via u:plist-keys, not getf truthiness: an explicit
    ;; :widget nil must report as a bad :widget, not slip through
    ;; as "omitted" (finalize-ui would fill :textbox silently).
    (when (member :widget (u:plist-keys ui))
      (let ((widget (getf ui :widget)))
        (unless (member widget '(:textbox :date-time))
          (report-e "valid-default-field-override"
            ":widget on injected timestamp ~s of type ~s must be ~
             :textbox, :date-time, or omitted; got ~s."
            ~field-key ~type-key ~widget))))
    (unless (eq (getf ui :read-only) t)
      (report-e "valid-default-field-override"
        ":ui on injected timestamp ~s of type ~s requires ~
         :read-only t (the field is not writable; an editable ~
         widget would drop the edit on save)."
        ~field-key ~type-key))))

(defun valid-default-field-override-walk (type-key fields)
  ":private: Walk the raw author :fields plist and validate every
redeclaration of an injected default field key. Detects duplicate
overrides among injected keys (getf-first-wins in the merge would
otherwise silently drop the second — the silent-lie class this
validator exists to close). Scoped to injected keys only: the M2M
joiner :reference idiom repeats keys deliberately and stays
legal. Signals report-e."
  (let ((injected-keys (default-fields :keys-only t))
        (seen nil))
    (loop
      for field-key in fields by #'cddr
      for field-def = (cadr (member field-key fields))
      when (member field-key injected-keys)
      do
      (when (member field-key seen)
        (report-e "valid-default-field-override-walk"
          "Field ~s on type ~s is injected and redeclared more ~
           than once; merge semantics would silently keep only ~
           the first."
          ~field-key ~type-key))
      (push field-key seen)
      (valid-default-field-override type-key field-key field-def))))

(defun compile-base-type-def (model type-key)
  (valid-non-rollup-keys model type-key)
  ;; valid-page-description runs on the raw author def (type-def
  ;; binds to it on the next line); it fails before any field
  ;; compilation runs. Never final-def — the base overlay never
  ;; injects :display, but the raw def is the contract on both
  ;; compile paths.
  (valid-page-description type-key (getf model type-key))
  ;; Same raw-def position: the reserved-name guard must see the
  ;; author's own :fields (add-default-fields injects :id /
  ;; timestamps below; a guard placed there could not tell an
  ;; author key from an injected one).
  (valid-field-names type-key (u:tree-get model type-key :fields))
  ;; Override guard, same raw-def position: sees the author plist,
  ;; not the merged one, and rejects duplicate injected keys (a
  ;; second copy would never reach the merge's getf).
  (valid-default-field-override-walk
    type-key (u:tree-get model type-key :fields))
  (let* ((type-def (getf model type-key))
          (built-in (getf type-def :built-in))
          (is-joiner (getf type-def :is-joiner))
          (internal (getf type-def :internal is-joiner))
          (create (compile-create (getf type-def :create)))
          ;; Augment model with synthesized status fields so that
          ;; compile-fields / field-source can find them
          (raw-fields (u:deep-copy
                        (u:tree-get model type-key :fields)))
          (validated-fields (progn
                              (ensure-action-on-buttons type-key raw-fields)
                              raw-fields))
          (augmented-fields (synthesize-status-fields type-key
                              validated-fields))
          (tree (getf type-def :tree))
          (is-leaf (getf type-def :is-leaf))
          (parent-type (getf type-def :parent-type))
          (fs-backed (getf type-def :fs-backed))
          (marked-fields (progn
                           (validate-tree model type-key tree is-leaf
                             parent-type fs-backed)
                           (mark-path-field type-key fs-backed
                             augmented-fields)))
          (augmented-model (if (eq marked-fields validated-fields)
                             model
                             (let* ((td (getf model type-key))
                                     (new-td (add-to-plist td
                                               (list :fields marked-fields))))
                               (add-to-plist model
                                 (list type-key new-td)))))
          (fields (let ((compiled (compile-fields type-key
                                  augmented-model)))
                    (valid-target-sibling-keys type-key compiled)
                    (valid-caption-sibling-keys type-key compiled)
                    (valid-sortable-target-fields augmented-model
                      type-key compiled)
                    (mark-suppressed-target-siblings augmented-model
                      type-key compiled)))
          (table-name (table-name type-key built-in))
          (roles (when (type-has-roles type-def)
                   (getf type-def :type-roles '("admin"))))
          (category (compute-category type-def)))
    (let* ((user-setting (getf type-def :user-setting))
            (default-sort (getf type-def :default-sort))
            (augmented-def (augment-update-form type-def fields))
            ;; Expand :compose sugar into lifecycle hook forms
            (compose-hooks (expand-compose-hooks type-key type-def))
            (compose-model (if compose-hooks
                             (let ((td-with-hooks type-def))
                               (loop for (lk forms) on compose-hooks by #'cddr
                                 do (let ((existing (getf td-with-hooks lk)))
                                      (setq td-with-hooks
                                        (add-to-plist td-with-hooks
                                          (list lk
                                            (append
                                              (when (listp existing)
                                                existing)
                                              forms))))))
                               (add-to-plist model
                                 (list type-key td-with-hooks)))
                             model))
            (final-def (add-to-plist
                         augmented-def
                         (append
                           (list
                             :internal internal
                             :create create
                             :type-roles roles
                             :category category
                             :table-name table-name
                             :fields fields
                             :tree tree
                             :is-leaf is-leaf
                             :parent-type parent-type
                             :fs-backed fs-backed
                             :user-setting user-setting
                             :default-sort default-sort
                             :phase-a-shape :base
                             :suppress-roles
                             (or (getf type-def :suppress-roles) user-setting))
                           ;; Compiled lifecycle hooks override raw values on 
                           ;; type-def
                           (compile-lifecycle-hooks compose-model type-key)))))
      (valid-form-fields type-key final-def)
      (valid-hide-list type-key final-def)
      (valid-default-sort type-key final-def)
      (valid-title-field type-key final-def)
      (valid-author-field type-key final-def)
      (valid-keywords-field type-key final-def)
      (valid-featured-link-field type-key final-def)
      (valid-path-field-widget type-key final-def)
      (valid-heading-fields type-key final-def)
      ;; Belt-only on today's rollup matrix (:target is forbidden on
      ;; rollup fields, so has-reference finds nothing); kept so a
      ;; future relaxation does not silently lose the check.
      (valid-filter-with-list-form type-key final-def)
      final-def)))

(defun ordinal-suffix (n)
  ":private: The English ordinal suffix of the positive integer N: st, nd,
rd or th (1st, 2nd, 3rd, 4th; 11th, 12th, 13th; 21st, 111th)."
  (let ((last-two (mod n 100)))
    (if (<= 11 last-two 13)
      "th"
      (case (mod n 10)
        ((1) "st")
        ((2) "nd")
        ((3) "rd")
        (t "th")))))

(defun plist-fault-position (plist)
  ":private: Index of the first key position of PLIST (0, 2, 4, ...) that
holds no keyword — the first place u:plistp finds fault — or nil when every
key position holds one."
  (loop for position from 0 by 2
    for key in plist by #'cddr
    unless (keywordp key)
      return position))

(defun plist-value-text (value)
  ":private: VALUE as a model-fault message shows it: on one line, at most
43 characters. A symbol (a keyword, t, nil) takes the lower case the message
prints keys in; anything else prints as ~s prints it, under *print-pretty*
nil so the image's printer settings cannot alter the result. Each run of
whitespace becomes one space, and a longer text is cut to 40 characters and
ends in ..."
  (let* ((text (let ((*print-pretty* nil)
                     (*print-length* nil)
                     (*print-level* nil))
                 (if (symbolp value)
                   (format nil "~(~s~)" value)
                   (format nil "~s" value))))
         (flat (re:regex-replace-all "\\s+" text " ")))
    (if (> (length flat) 40)
      (concatenate 'string (subseq flat 0 40) "...")
      flat)))

(defun plist-fault-subject (value)
  ":private: VALUE found where a plist key belongs, as a model-fault message
names it: a string or a list by kind (too long to print), any other value as
itself."
  (typecase value
    (string "a string")
    (cons "a list")
    (t (plist-value-text value))))

(defun plist-fault-pair-text (plist position)
  ":private: \"the pair before it is <key> <value>\" for the pair that ends
at the element before POSITION, a key position in PLIST."
  (format nil "the pair before it is ~a ~a"
    (plist-value-text (nth (- position 2) plist))
    (plist-value-text (nth (- position 1) plist))))

(defun plist-fault-description (faulty)
  ":private: One line saying why FAULTY is not a plist. FAULTY is a list
that failed u:plistp — its caller, preliminary-model-check, has just
established that. A key position holding no keyword is reported first: what
was found there, where (1-based, counting every element), and the pair before
it. When every key position holds a keyword the length is odd, and the last
key has no value."
  (let ((position (plist-fault-position faulty))
        (element-count (length faulty)))
    (if position
      (concatenate 'string
        (format nil "~a where a key is expected (~d~a element)"
          (plist-fault-subject (nth position faulty))
          (1+ position)
          (ordinal-suffix (1+ position)))
        (if (>= position 2)
          (format nil "; ~a" (plist-fault-pair-text faulty position))
          ""))
      (let ((last (1- element-count)))
        (concatenate 'string
          (format nil
            "odd length (~d element~:p), so the last key has no value: ~a"
            element-count
            (plist-value-text (nth last faulty)))
          (if (>= last 2)
            (format nil "; ~a" (plist-fault-pair-text faulty last))
            ""))))))

(defun preliminary-model-check (&optional def key-path)
  (loop with current = (apply #'u:tree-get (cons def key-path))
    for key in current by #'cddr
    for sdef in (cdr current) by #'cddr
    do (cond
         ((or (not sdef) (atom sdef))
           nil)
         ((and
            (equal key :children)
            (listp sdef))
           ;; :children is a one-element list of region-spec plists,
           ;; not itself a plist. The walker stops at the region list
           ;; (the :default-sort precedent): shape, keys, and field
           ;; existence belong to valid-children's specific messages,
           ;; and the direction-less sort (:created-at) is not a
           ;; plist. Present-nil skips the walker entirely; the
           ;; key-presence rule in valid-children rejects it.
           t)
         ((and
            (listp sdef)
            (equal (car sdef) 'quote))
           (error
             "Quoted list in model definition at ~{~(~s~)~^ -> ~}."
             (append key-path (list key))))
         ((and
            (member :views key-path)
            (equal key :tables)
            (listp sdef))
           ;; A :tables list is a list of type keys (never a plist,
           ;; never 4-tuples); do not recurse into it. Any nesting
           ;; depth (:views :main :tables and beyond) hits this arm.
           t)
         ((and
            (equal (second key-path) :fields)
            (equal key :validations)
            (listp sdef))
           t)
         ((and
            (equal (second key-path) :fields)
            (equal key :action)
            (or (keywordp sdef) (listp sdef)))
           t)
         ((and
            (member key '(:type-roles :visible-only-to))
            (listp sdef)
            t))
         ((and
            (equal key :filter)
            (listp sdef))
           ;; Type-level :filter (rollup-only, 07c). The walker does not recurse
           ;; into the 4-tuples; grammar validation lives in valid-model-filter.
           t)
         ((equal key :default-sort)
           ;; Type-level :default-sort ((:field :asc|:desc)). The walker
           ;; must not recurse into it: the 2-element form is a plist,
           ;; and the 1-element form is not. Shape, field existence, and
           ;; :sortable are checked in valid-default-sort with specific
           ;; messages.
           t)
         ((and
            (equal key :fields)
            (getf (apply #'u:tree-get (cons def key-path)) :rollup))
           ;; Rollup :fields are written as a list of (key def) pairs (07a–07e
           ;; form). compile-rollup-type-def normalizes them to a plist; the
           ;; pair definitions are validated by the rollup validators and
           ;; compile-field.
           t)
         ((and
            (member key '(:pre-create :post-create
                           :pre-update :post-update
                           :pre-delete :post-delete))
            (listp sdef))
           t)
         ((and
            (member (second key-path)
              '(:list-form :update-form :add-form :view-form))
            (equal key :fields))
           t)
         ((and
            (equal key :options)
            (member :ui key-path)
            (listp sdef))
           t)
         ((and
            (equal key :enabled-when)
            (member :ui key-path)
            (listp sdef))
           ;; :ui (:enabled-when ((:field :op :value) …)) rows. The
           ;; walker must not recurse into the triples; shape,
           ;; operators, and value shapes are validated in
           ;; valid-enabled-when-value, field existence in
           ;; valid-enabled-when-fields.
           t)
         ((and
            (equal key :filter-with)
            (member :ui key-path)
            (listp sdef))
         ;; :filter-with plist (kind/default grammar). Shape, kind set, and
           ;; tail values are validated in valid-filter-with-value; the walker
           ;; must not recurse into it (a future kind's list-valued tail is not
           ;; a plist).
           t)
         ((u:plistp sdef)
           (preliminary-model-check def (append key-path (list key))))
         ((equal 'quote (car sdef))
           (error
             "Quoted list in model definition at ~{~(~s~)~^ -> ~}."
             (append key-path (list key))))
         (t (error
              "Invalid value in model definition at ~{~(~s~)~^ -> ~}: ~a"
              (append key-path (list key))
              (plist-fault-description sdef))))))

(defun valid-base-type-overrides (user-types)
  ":private: Validate redeclarations of *base-model* type keys in
USER-TYPES (the :types plist). A redeclaration is legal only when
the base type is not :internal, the def is a plist carrying
exactly one key — :type-roles — and that value is a non-empty
list (roles replace, never union, the base default; an explicit
empty list is a mistake, not a default). Signals report-e on any
other shape. Types not present in *base-model* are ordinary
author types and are not checked here."
  (loop for key in user-types by #'cddr
    for def = (cadr (member key user-types))
    for base-def = (cadr (member key *base-model*))
    when base-def
    do
    (unless def
      (report-e "valid-base-type-overrides"
        "Redeclared base type ~s has no definition."
        ~key))
    (when (getf base-def :internal)
      (report-e "valid-base-type-overrides"
        "Cannot override internal base type ~s."
        ~key))
    (unless (u:plistp def)
      (report-e "valid-base-type-overrides"
        "Override of base type ~s must be a plist, got ~a."
        ~key ~def))
    (let ((extra-keys (remove :type-roles (u:plist-keys def))))
      (when extra-keys
        (report-e "valid-base-type-overrides"
          "Override of base type ~s may only declare ~
           :type-roles; got ~s."
          ~key ~extra-keys)))
    (let ((roles (getf def :type-roles)))
      (unless (and (listp roles) roles)
        (report-e "valid-base-type-overrides"
          ":type-roles override on ~s must be a non-empty list; ~
           got ~a."
          ~key ~roles)))))

(defun merge-with-base-model (user-types)
  ":private: Returns the plist used to compile: every *base-model*
type in base order, base types redeclared in USER-TYPES patched
with the author's :type-roles (partial overlay — fields, views,
and CRUD functions are kept), then user-only types in author
order. Validated first by valid-base-type-overrides. Does not
mutate *base-model*."
  (valid-base-type-overrides user-types)
  (append
    ;; Base types, in base order, patched with any author override
    (loop for key in *base-model* by #'cddr
      for base-def = (cadr (member key *base-model*))
      for user-roles = (getf (cadr (member key user-types)) :type-roles)
      collect key
      when user-roles
      collect (add-to-plist base-def (list :type-roles user-roles))
      else collect base-def)
    ;; User-only types, in author order
    (loop for key in user-types by #'cddr
      unless (member key *base-model*)
      collect key
      and collect (cadr (member key user-types)))))

(defun stage-1 (model)
  (loop
    with full-model = (merge-with-base-model model)
    initially (preliminary-model-check full-model)
    for type-key in full-model by #'cddr
    for type-def in (cdr full-model) by #'cddr
    for compiled-def = (compile-type-def full-model type-key)
    appending (list type-key compiled-def)))

(defun stage-2 (model)
  (loop
    for type-key in model by #'cddr
    for type-def = (getf model type-key)
    for built-in = (getf type-def :built-in)
    for fields = (getf type-def :fields)
    for joiner = (getf type-def :is-joiner)
    ;; Rollup (measure shape): no DDL / DML, no table-name
    ;; recompute. enrich-views still runs (aliases / columns /
    ;; scope only). Same precedent as the joiner cut.
    for measure = (eq (getf type-def :phase-a-shape) :measure)
    ;; Page shape: the full widening, not just the views skip — the
    ;; six-key new-def filter below drops only *nil* values, and
    ;; unwidened every one of these builders returns non-nil junk
    ;; for a page (table-name derives rt_<page> from the key alone,
    ;; create-table-sql emits an empty-column create table plus its
    ;; trigger against the phantom name, insert-sql / delete-sql
    ;; emit DML against it). create-tables' skip merely declines to
    ;; *execute* the junk — the compiled def still carries it.
    ;; search-sql happens to return nil for a page (no :identity
    ;; fields to collect); do not lean on the accident.
    for page = (eq (getf type-def :phase-a-shape) :page)
    for table-name = (unless (or measure page)
                       (table-name type-key built-in))
    ;; A page declares no :views — enrich-views would invent
    ;; (:main (:tables (,page-type))), alias a phantom table, and
    ;; build SQL parts against it. With the skip, views is nil and
    ;; remove-null-value-pairs drops it: the compiled page simply
    ;; has no :views key. Measures are untouched.
    for views = (unless page (enrich-views model type-key))
    for insert-sql = (unless (or joiner measure page)
                       (insert-sql model type-key))
    for update-sql = (unless (or joiner measure page)
                       (update-sql model type-key))
    for delete-sql = (unless (or joiner measure page)
                       (delete-sql model type-key))
    for search-sql = (unless (or joiner measure page)
                       (search-sql model type-key))
    for create-table-sql = (unless (or measure page)
                             (create-table-sql table-name fields))
    for new-def = (remove-null-value-pairs
                    (list
                      :create-table-sql create-table-sql
                      :views views
                      :insert-sql insert-sql
                      :update-sql update-sql
                      :delete-sql delete-sql
                      :search-sql search-sql))
    ;; Page query parts overlay outside the six-key filter:
    ;; :page-params is legitimately () on a zero-bind page (a
    ;; boolean identity column pins with a truthiness form and
    ;; binds nothing), and remove-null-value-pairs would drop it.
    ;; add-to-plist keeps the key present with its nil value — the
    ;; matrix rejects author copies of these keys, so the merge is
    ;; safe.
    for page-def = (when page
                     (multiple-value-bind (fragments params)
                       (page-where-parts model type-key
                         (getf type-def :filter))
                       (list
                         :page-table
                         (u:tree-get model (getf type-def :of)
                           :table-name)
                         :page-columns
                         (page-select-columns model type-key)
                         :page-where fragments
                         :page-params params)))
    appending (list type-key
                (add-to-plist type-def
                  (append new-def page-def)))))

(defun stage-3 (model)
  (loop
    for type-key in model by #'cddr
    for type-def = (getf model type-key)
    for fields = (compile-fields-stage-2 model type-key)
    ;; Re-emit declared :page-description keys after the last
    ;; merge. add-to-plist overlays compute each key as (or new
    ;; old), so a nil rider cannot be pinned through it — an
    ;; overlay pair :page-description-open nil is indistinguishable
    ;; from an absent overlay key. Survival through the pipeline is
    ;; a guarantee now, not an accident of nobody naming the key.
    ;; The values are captured BEFORE the remf (type-def here is
    ;; the stage-2 entry; remf mutates it in place, and a member
    ;; test after it would see nothing). The remf is hygiene: no
    ;; stale or duplicate copy can survive ahead of the re-emitted
    ;; one if a future overlay ever computes a value.
    for new-def = (let ((pd (getf type-def :page-description))
                    (pd-present
                      (if (member :page-description type-def) t nil))
                    (pdo
                      (getf type-def :page-description-open))
                    (pdo-present
                      (if (member :page-description-open type-def)
                        t nil)))
                    (remf type-def :page-description)
                    (remf type-def :page-description-open)
                    (when pd-present
                      (setf (getf type-def :page-description) pd))
                    (when pdo-present
                      (setf (getf type-def :page-description-open)
                        pdo))
                    (add-to-plist type-def
                      (list
                        :fields fields
                        :searchable-fields
                        (collect-searchable-fields fields))))
    appending (list type-key new-def)))

(defun validate-model (model)
  "Pure validation: structural checks + stage-1 compile + the post-stage-1
cross-type :children pass (valid-children). No side effects (no DB, no RBAC
mutation). Returns the stage-1 compiled model or signals an error."
  (valid-children (stage-1 model)))

(defun compile-model (model)
  (let* ((model-1 (validate-model model))
          (model-2 (stage-2 model-1))
          (model-3 (stage-3 model-2)))
    model-3))

(defun add-system-user-settings ()
  (loop
    for user in (list "admin" "guest")
    for setting-id = (be-value-id :settings :user user "admin")
    unless setting-id do
    (add-user-setting-rows
      :users
      `(:name ,user)
      "admin")))

(defun add-root-fs-resources ()
  (unless (probe-file *doc-root*)
    (error "Document root not found: ~a" *doc-root*))
  (loop
    for type-key in *compiled-model* by #'cddr
    for type-def in (cdr *compiled-model*) by #'cddr
    for roles = (getf type-def :type-roles)
    for tree = (getf type-def :tree)
    for path-field = (path-field type-key)
    for is-leaf = (getf type-def :is-leaf)
    when (and tree (not is-leaf) path-field) do
    (let* ((logical-path "/")
            (type-path (format nil "/~(~a~)/" type-key))
            (fs-path (u:join-paths *doc-root* type-path))
            (resource-name (find-resource-name
                             type-key
                             `((,type-key ,path-field :eq ,logical-path)))))
      (unless resource-name
        (ensure-directories-exist fs-path)
        (be-insert-internal
          :directories
          `(:name ,logical-path)
          "admin"
          :roles roles)))))

(defun resolve-model-path (file)
  "Resolve model name to a path: models/<name>.lisp, then
models/local/<name>.lisp, then models/test/<name>.lisp. Signals a
report-e error if none exists. The local slot (FR-9) comes before
test so a VIP-deployed model named like a fixture (test-model,
m2m-test) shadows it — accepted; runbook item 16. Order matters
the other way too: canonical first, so a checked-in model always
wins over a stale local copy of the same name."
  (let ((primary (u:join-paths *package-root* "models"
                   (format nil "~a.lisp" file)))
        (local (u:join-paths *package-root* "models" "local"
                 (format nil "~a.lisp" file)))
        (fallback (u:join-paths *package-root* "models" "test"
                   (format nil "~a.lisp" file))))
    (cond
      ((u:file-exists-p primary) primary)
      ((u:file-exists-p local) local)
      ((u:file-exists-p fallback) fallback)
      (t (report-e "resolve-model-path"
           "Model file ~a.lisp not found in models/, models/local/, ~
            or models/test/"
           ~file)))))

(defun list-models ()
  "Return model names from the top level of models/ only. Files under
models/test/ are test fixtures and are excluded."
  (mapcar
    (lambda (f) (u:filename-only (u:replace-extension f "")))
    (remove-if
      (lambda (path)
        (search (u:join-paths *package-root* "models" "test")
          (namestring path)))
      (u:directory-listing (u:join-paths *package-root* "models/")
        :files-only t
        :leaf-filter "(?i)\\.lisp$"))))

(defgeneric set-model (model)
  (:method ((model list))
    (loop
      initially
      (when *compiled-model* (reset-tables *compiled-model*))
      (setf
        *compiled-model* nil
        *top-level-settings* (top-level-settings model))
      with compiled-model = (compile-model (getf model :types))
      ;; create-tables' report — (:added … :drift …): the columns the
      ;; pass added to existing tables, and the schema it left for hand
      ;; SQL. The second return value; the summary stays the first.
      ;; add-type-roles appends (:removed …) — the roles it detached
      ;; from type resources — and only when it detached any.
      with report = nil
      for type-key in (u:plist-keys compiled-model)
      for type-def in (u:plist-values compiled-model)
      for table-name = (getf type-def :table-name)
      appending (list type-key table-name) into summary
      finally
      (setf *compiled-model* compiled-model)
      (setf report (create-tables))
      (ensure-declared-roles)
      (ensure-model-roles)
      (let ((removed (add-type-roles)))
        (when removed
          (setf report (append report (list :removed removed)))))
      (add-system-user-settings)
      (add-root-fs-resources)
      ;; The caller-zone repository, warmed before the server listens
      ;; (backlog item "Time zone"). One read per process; a missing
      ;; repository is logged, never fatal — UTC still works.
      (load-time-zone-repository)
      (start-web-server)
      (return (values summary report))))
  (:method ((file string))
    "Accepts a file name (no path and no extension), resolves the path via
RESOLVE-MODEL-PATH (checking models/ then models/test/), reads the model from
that file, and sets that model with SET-MODEL. Model text is read under the
closed lexical vocabulary of READ-MODEL-TEXT — a file that violates it (reader
macros, disallowed tokens, deep nesting) signals before any table work, so a
rejected file changes nothing."
    (let ((path (resolve-model-path file)))
      (set-model (cadr (read-model-text (u:slurp path))))))
  (:documentation ":public: Sets the model to the given plist. If given a
string instead of a plist, resolves the string to a file in the `models`
directory, loads the plist from there, and then sets the model that
plist. Setting the model involves compiling the model into an enriched model
that includes compiled functions (machine code), generated parameterized SQL, as
well as maps, other data structures, and settings that Data UI can use to
efficiently instantiate and support the application described by MODEL."))

(defun reset-to-model (model)
  ":public: Resets the database (drop all records from all tables, drop all
tables associated with user-defined types), then call SET-MODEL with MODEL."
  (reset-database)
  (set-model model))
(defun heal-model ()
  ":public: Re-run SET-MODEL's idempotent tail against the currently
compiled model: create missing tables, indexes, and triggers
(CREATE-TABLES — among them dui_delete_row_resource, with its
function, on every table whose rows own a resources row) — ensure
declared and model roles exist, reconcile each
type resource to its declared roles, and add missing system user
settings and root fs resources. Every step probes before it writes, so
existing tables, rows, row resources, roles, and memberships are never
dropped or rewritten beyond two add-only steps and one built-in
column-type conversion — and one removal, on a type's resource and
never on a table (ADD-TYPE-ROLES, below) — safe to call at any time.

Three things change on existing tables. Two are add-only: a Data UI-managed
table (every type but the seven rbac-owned base tables) gains the nullable
columns the compiled model declares and it lacks, each as an ALTER TABLE
... ADD COLUMN that leaves the rows standing, and every table gains the
identity index and sort indexes it lacks (CREATE [UNIQUE] INDEX IF NOT
EXISTS; a statement naming a missing column is logged and skipped) — and
among the triggers, dui_delete_row_resource on every table whose rows
own a resources row and that lacks it, so a row a foreign-key cascade
takes loses its resources row in the same statement (an orphan resource
that predates the trigger is not swept here). The
third is the one built-in column-type exception: usage.usage_when, when
the catalog still says text and the model says timestamp, is converted in
place (ensure-usage-when-timestamp, the UTC wall clock kept; a failed
cast is logged with the statement and the drift report names what is
left). Everything else the model says and the table does not have is
left for hand SQL and reported, never applied: NOT NULL and primary-key
columns, every other column type and nullability change, leftover
columns, unique and foreign-key shape, and an identity index that stands
shaped differently than the model's. The database clock is not healed
here: init-database pins it to UTC, separately, before any table work.
Returns CREATE-TABLES' report, (:added <entries> :drift <entries>),
carrying a third key, (:removed <entries>), when ADD-TYPE-ROLES
detached a role.

A fourth change, and the only removal, is not on a table: each type
resource is reconciled to its type's declared :type-roles, so a role
the model no longer declares there is detached from it (ADD-TYPE-ROLES)
— never admin, never a row's roles, never a membership. Each detachment
is one warning in the log and one entry under :removed in the report.
A role link on a type is derived from the model and holds no data: it
comes back by redeploying a model that declares it.

The purpose is healing schema and RBAC drift after a snapshot restore onto a
running image: a restore swaps the entire public schema, so tables and
resources introduced by newer code than the dump (e.g. USAGE after the
action-log work) vanish until this runs. Prefer HEAL-MODEL over SET-MODEL
for that case — SET-MODEL drops the loaded model's user tables first
(RESET-TABLES), destroying the just-restored data. A fresh process needs
neither: with *COMPILED-MODEL* nil, SET-MODEL skips RESET-TABLES and heals
at startup."
  (let ((report (create-tables)))
    (ensure-declared-roles)
    (ensure-model-roles)
    (let ((removed (add-type-roles)))
      (when removed
        (setf report (append report (list :removed removed)))))
    (add-system-user-settings)
    (add-root-fs-resources)
    report))

(defun type-ddl-order (m existing)
  ":private: Declaration-stable topological order of M's table
types for DDL: an edge A->B exists only when B is a table type
whose table is absent from EXISTING (a present table gets no
CREATE and constrains nothing; a warm database has zero edges and
returns declaration order unchanged). Kahn's algorithm with the
earliest-declared ready node picked first, so a model with no
forward references produces today's exact order. Rollup (:measure)
and page shapes are not nodes. Self-edges are dropped (an inline
self-FK is legal in one statement). Signals report-e naming the
cycle's types when the walk stalls."
  (let* ((nodes (loop for type-key in m by #'cddr
                  unless (member (u:tree-get m type-key :phase-a-shape)
                           '(:measure :page))
                  collect type-key))
         (edges (loop for type-key in nodes
                  for targets = (remove-duplicates
                                  (loop for field-def
                                    in (u:plist-values
                                         (u:tree-get m type-key :fields))
                                    for target = (getf field-def :target)
                                    when (and target
                                           (not (eq target type-key))
                                           (member target nodes)
                                           (not (u:has existing
                                                   (u:tree-get m target
                                                     :table-name))))
                                    collect target))
                  append (list type-key targets)))
         (done nil)
         (remaining nodes))
    (loop
      (let ((ready (find-if
                     (lambda (type-key)
                       (every
                         (lambda (dep)
                           (or (member dep done)
                             (not (member dep remaining))))
                         (getf edges type-key)))
                     remaining)))
        (cond
          (ready
            (push ready done)
            (setf remaining (remove ready remaining)))
          ((null remaining) (return (nreverse done)))
          (t
            (report-e "type-ddl-order"
              "Dependency cycle among types ~{~s~^, ~}: table ~
               creation cannot be ordered (types targeting each ~
               other)."
              ~remaining edges)))))))

;; --- Schema evolution of an existing table ------------------------------
;;
;; The reload path (set-model on a fresh process, heal-model on a live
;; image) runs create-tables, and create-tables now reconciles each table
;; that already stands with the compiled model: it adds the nullable
;; columns the model declares and the table lacks, keeps every row, and
;; reports — never applies — the schema that stays hand SQL. One built-in
;; column is the named exception to the never-change-a-type rule:
;; usage.usage_when, text before backlog item "Time zone" and a timestamp
;; after it, is converted in place by ensure-usage-when-timestamp (the
;; engine owns its only writer and reader). The database clock is a
;; separate matter, settled once per process before any table work:
;; init-database pins the database and its session to UTC
;; (pin-database-time-zone, database.lisp). The helpers below are the
;; column policy; the catalog reads they read are the three db-table-*
;; probes in database.lisp.

(defun rbac-owned-type-p (model type-key)
  ":private: T when TYPE-KEY's table belongs to the rbac library rather
than to the compiled model: the :base t built-ins except :settings
(users, resources, permissions, roles and their three join tables).
rbac initializes these, and they intentionally differ from
*base-model* — live users carries last_login, roles carries exclusive
and role_description, the join tables carry constraints the model does
not declare — so the reload path neither adds their columns nor
reports their drift."
  (and (u:tree-get model type-key :base)
    (not (eq type-key :settings))
    t))

(defun model-table-column-fields (model type-key)
  ":private: Ordered (field-key . field-def) pairs of the physical
(:column t) fields of TYPE-KEY — the fields that own a table column.
List, file and button fields have no :column and no column."
  (loop with fields = (u:tree-get model type-key :fields)
    for field-key in fields by #'cddr
    for field-def in (cdr fields) by #'cddr
    when (getf field-def :column)
    collect (cons field-key field-def)))

(defun model-identity-columns (model type-key)
  ":private: Ordered :name-sql list of TYPE-KEY's :identity fields — the
column list ix_<table>_identity is declared with."
  (loop for field-def in (u:plist-values (u:tree-get model type-key :fields))
    when (getf field-def :identity)
    collect (getf field-def :name-sql)))

(defun expected-pg-data-type (type-sql)
  ":private: The information_schema.columns.data_type that a compiled
TYPE-SQL should stand as in the catalog, compared by name and without
regard to case; NIL when TYPE-SQL is empty or is not one of the six SQL
types a column can carry — an unknown column type. udt_name is not
used."
  (when (and (stringp type-sql) (plusp (length type-sql)))
    (cdr (assoc (string-downcase type-sql)
            '(("text" . "text")
              ("integer" . "integer")
              ("real" . "real")
              ("boolean" . "boolean")
              ("uuid" . "uuid")
              ("timestamp" . "timestamp without time zone"))
            :test #'string=))))

(defun column-add-fragment (model field-def)
  ":private: The ADD COLUMN fragment for a missing compiled field:
<name-sql> <type-sql>, then the references clause of a :target, then the
default when one is declared. Never PRIMARY KEY, NOT NULL or UNIQUE —
add-missing-columns calls it for nullable non-key fields only, and a
UNIQUE plus a constant default would fail on the rows it backfills
alike. The compiled :default is :null when the author declared none, so
the default clause waits on both :null and nil."
  (let* ((target (getf field-def :target))
         (default (getf field-def :default))
         (references (when target
                       (format nil "references ~a(id) on delete ~a"
                         (table-name target (built-in-p target model))
                         (if (eq (getf field-def :on-delete) :set-null)
                           "set null"
                           "cascade"))))
         (default-sql (when (and default (not (eq default :null)))
                        (format nil "default ~a"
                          (value-sql default (getf field-def :type)
                            :quote t)))))
    (format nil "~{~a~^ ~}"
      (remove nil
        (list (getf field-def :name-sql)
          (getf field-def :type-sql)
          references
          default-sql)))))

(defun missing-column-kind (field-def)
  ":private: Why the compiled FIELD-DEF's column, missing from its
table, is left for hand SQL — :missing-primary-key-column,
:missing-not-null-column or :unknown-column-type — or NIL when the add
is in scope: nullable, not a key, of a supported SQL type. A NOT NULL
field stays manual even with a default."
  (cond
    ((getf field-def :primary-key) :missing-primary-key-column)
    ((getf field-def :not-null) :missing-not-null-column)
    ((null (expected-pg-data-type (getf field-def :type-sql)))
      :unknown-column-type)
    (t nil)))

(defun drift-entry (kind type-key table &rest keys)
  ":private: One schema drift entry: :kind, :type-key and :table always,
then KEYS — :field, :column, expected and actual values, and :hint, the
hand SQL that resolves it, where they apply. create-tables returns the
entries; the tests match the structured keys, never the hint's prose."
  (list* :kind kind :type-key type-key :table table keys))

(defun missing-column-hint (model table field-def kind)
  ":private: The hand SQL for a missing column this pass will not add."
  (case kind
    (:missing-primary-key-column
      (format nil "a primary-key column cannot be added to a table with ~
                   rows; rebuild ~a by hand"
        table))
    (:missing-not-null-column
      (format nil "alter table ~a add column ~a not null (existing rows ~
                   have no value: give a default, or backfill first)"
        table (column-add-fragment model field-def)))
    (t
      (format nil "no supported SQL type for column ~a; add it to ~a ~
                   by hand"
        (getf field-def :name-sql) table))))

(defun add-missing-columns (model type-key table before-columns)
  ":private: Add to the existing TABLE every compiled column of TYPE-KEY
that BEFORE-COLUMNS (db-table-columns, taken before this pass touched
the table) shows missing, when the add is in scope (missing-column-kind
is NIL). One ALTER TABLE ... ADD COLUMN per field, under a:with-rbac; a
database error propagates. There is no IF NOT EXISTS: the catalog probe
is the gate, and a probe bug or a concurrent schema change should fail
loudly rather than skip the promised add — a later pass is safe either
way, since a completed add then stands and an uncompleted one is still
absent. Existing rows are untouched: the new column reads NULL, or its
declared default. Returns (values added drift) — ADDED holds one entry
per column added (:field, :column, :sql), DRIFT one entry per missing
field left for hand SQL."
  (let ((standing (mapcar (lambda (column) (getf column :column-name))
                          before-columns))
        (added nil)
        (drift nil))
    (dolist (pair (model-table-column-fields model type-key))
      (let* ((field-key (car pair))
             (field-def (cdr pair))
             (column (getf field-def :name-sql))
             (kind (missing-column-kind field-def)))
        (unless (member column standing :test #'string=)
          (if kind
            (push (drift-entry kind type-key table
                    :field field-key :column column
                    :hint (missing-column-hint model table field-def kind))
              drift)
            (let ((sql (format nil "alter table ~a add column ~a" table
                         (column-add-fragment model field-def))))
              (a:with-rbac (*rbac*)
                (db:query sql))
              (pl:pinfo :in "create-tables" :state "added column"
                :type-key type-key :table table :field field-key
                :column column :sql sql)
              (push (list :type-key type-key :table table :field field-key
                          :column column :sql sql)
                added))))))
    (values (nreverse added) (nreverse drift))))

(defun sql-null-p (value)
  ":private: T for SQL NULL as the query helper returns it — the keyword
:null, never CL nil — and for nil itself, an absent key."
  (or (null value) (eq value :null)))

(defun catalog-column (columns name)
  ":private: The db-table-columns row of the column NAME, or NIL."
  (find name columns
    :key (lambda (column) (getf column :column-name))
    :test #'string=))

(defun field-not-null-p (field-def)
  ":private: A compiled field is NOT NULL when it says so or is the
primary key: the injected :id carries :primary-key t with :not-null nil,
and its column is NOT NULL all the same."
  (and (or (getf field-def :not-null) (getf field-def :primary-key)) t))

(defun catalog-column-not-null-p (column)
  ":private: db-table-columns' :is-nullable is the string \"NO\" or
\"YES\" — never a Lisp boolean — so it is compared as the text it is."
  (and (string= (getf column :is-nullable) "NO") t))

(defun grouped-rows-by (rows key)
  ":private: Catalog ROWS grouped as ((<key value> . rows) ...) by KEY,
each group's rows in their original order and the groups in first-seen
order."
  (let ((groups nil))
    (dolist (row rows)
      (let ((group (assoc (getf row key) groups :test #'equal)))
        (if group
          (push row (cdr group))
          (push (cons (getf row key) (list row)) groups))))
    (loop for (value . group-rows) in (nreverse groups)
      collect (cons value (nreverse group-rows)))))

(defun unqualified-table-name (name)
  ":private: NAME without a leading public. qualifier — the form
confrelid::regclass::text takes when public is not on the search path."
  (if (u:starts-with name "public.")
    (subseq name (length "public."))
    name))

(defun standing-column-fields (model type-key columns)
  ":private: The (field-key . field-def) pairs of TYPE-KEY's columns that
stand in COLUMNS — the ones the drift checks compare. A model column
COLUMNS lacks was added or reported by add-missing-columns and is not
reported twice here."
  (loop for pair in (model-table-column-fields model type-key)
    when (catalog-column columns (getf (cdr pair) :name-sql))
    collect pair))

(defun existing-column-drift (type-key table fields columns)
  ":private: Type and nullability drift of the model FIELDS that stand in
COLUMNS. Nullability is the field's effective one (field-not-null-p)
against the catalog text. Default expressions are not compared:
Postgres rewrites what it stores ('false' to false, casts on text), so
a textual compare would warn forever."
  (loop for (field-key . field-def) in fields
    for column = (getf field-def :name-sql)
    for row = (catalog-column columns column)
    for expected-type = (expected-pg-data-type (getf field-def :type-sql))
    for actual-type = (getf row :data-type)
    for expected-not-null = (field-not-null-p field-def)
    for actual-not-null = (and row (catalog-column-not-null-p row))
    when (and expected-type actual-type
              (not (string-equal expected-type actual-type)))
    collect (drift-entry :column-type-mismatch type-key table
              :field field-key :column column
              :expected expected-type :actual actual-type
              :hint (format nil "alter table ~a alter column ~a type ~a"
                      table column (getf field-def :type-sql)))
      into drift
    when (and row (not (eq expected-not-null actual-not-null)))
    collect (drift-entry :column-nullability-mismatch type-key table
              :field field-key :column column
              :expected (if expected-not-null "NO" "YES")
              :actual (if actual-not-null "NO" "YES")
              :hint (if expected-not-null
                     (format nil "alter table ~a alter column ~a set not null"
                       table column)
                     (format nil "alter table ~a alter column ~a drop not null"
                       table column)))
      into drift
    finally (return drift)))

(defun extra-column-drift (model type-key table columns)
  ":private: Drift of the columns the model no longer declares — a
dropped field, the old side of a rename, a column added by hand. The
column stays (nothing is dropped here). :not-null-no-default is T when
it is NOT NULL and has no default, which rejects every insert that omits
it."
  (loop with declared = (mapcar (lambda (pair) (getf (cdr pair) :name-sql))
                                (model-table-column-fields model type-key))
    for row in columns
    for column = (getf row :column-name)
    unless (member column declared :test #'string=)
    collect
      (let ((blocking (and (catalog-column-not-null-p row)
                           (sql-null-p (getf row :column-default))
                           t)))
        (drift-entry :extra-column type-key table
          :column column :not-null-no-default blocking
          :hint (format nil "alter table ~a drop column ~a~@[~a~]" table column
                  (and blocking
                    (format nil " (NOT NULL with no default: inserts ~
                                   that omit it fail until then)")))))))

(defun unique-index-covers-p (indexes column)
  ":private: T when COLUMN is the one key of a valid, whole-table unique
index in INDEXES (the db-table-indexes rows): a unique constraint, the
primary key, or a single-column identity index all qualify. A composite
unique index does not — it proves the combination unique, not the
column — and neither does a partial or an invalid one."
  (loop for (name . rows) in (grouped-rows-by indexes :index-name)
    thereis (and (= (length rows) 1)
                 (every (lambda (row) (getf row :is-unique)) rows)
                 (every (lambda (row) (getf row :is-valid)) rows)
                 (notany (lambda (row) (getf row :is-partial)) rows)
                 (string= (getf (first rows) :column-name) column))))

(defun unique-index-drift (type-key table fields indexes)
  ":private: Drift of the model's :unique t columns among FIELDS (the
standing ones): each needs a unique index that covers it alone. A
:unique t column this pass just added has none — the add carries no
constraint — so it is reported here and its index is hand SQL."
  (loop for (field-key . field-def) in fields
    for column = (getf field-def :name-sql)
    when (and (getf field-def :unique)
              (not (unique-index-covers-p indexes column)))
    collect (drift-entry :unique-index-missing type-key table
              :field field-key :column column
              :hint (format nil "create unique index ~a_~a_key on ~a (~a)"
                      table column table column))))

(defun expected-foreign-key (model field-def)
  ":private: The foreign key the compiled FIELD-DEF declares, as
(:target <table> :delete-action <code>), or NIL for a field with no
:target. The table and the action are compile-field's create-sql
spellings — cascade unless :on-delete :set-null — in the catalog's
confdeltype code."
  (let ((target (getf field-def :target)))
    (when target
      (list :target (table-name target (built-in-p target model))
        :delete-action
        (if (eq (getf field-def :on-delete) :set-null) "n" "c")))))

(defun delete-action-name (code)
  ":private: The SQL words for a confdeltype CODE, for hints."
  (cdr (assoc code
          '(("c" . "cascade") ("n" . "set null") ("a" . "no action")
            ("r" . "restrict") ("d" . "set default"))
          :test #'string=)))

(defun foreign-key-constraints (foreign-keys)
  ":private: db-table-foreign-keys rows grouped as one plist per
constraint — :constraint-name, :columns (the constrained columns, in
key order), :target-table (unqualified), :delete-action and :key-count."
  (loop for (name . rows) in (grouped-rows-by foreign-keys :constraint-name)
    for first = (first rows)
    collect
      (list :constraint-name name
        :columns (mapcar (lambda (row) (getf row :column-name)) rows)
        :target-table (unqualified-table-name (getf first :target-table))
        :delete-action (getf first :delete-action)
        :key-count (getf first :key-count))))

(defun foreign-key-mismatch-reason (constraint expected)
  ":private: Why the standing CONSTRAINT does not satisfy the EXPECTED
foreign key of a :target field — :composite, :target or :delete-action
— or NIL when it does."
  (cond
    ((not (= (getf constraint :key-count) 1)) :composite)
    ((not (string= (getf constraint :target-table) (getf expected :target)))
      :target)
    ((not (string= (getf constraint :delete-action)
                   (getf expected :delete-action)))
      :delete-action)))

(defun foreign-key-hint (table column expected mine reason)
  ":private: The hand SQL for one foreign-key mismatch of COLUMN. MINE
are the constraints that name the column; EXPECTED the model's."
  (let ((add (format nil
              "alter table ~a add foreign key (~a) references ~a(id) ~
               on delete ~a"
              table column (getf expected :target)
              (delete-action-name (getf expected :delete-action)))))
    (case reason
      (:missing add)
      (:multiple
        (format nil
          "foreign keys ~{~a~^, ~} all name column ~a; drop all but ~
           one, then: ~a"
          (mapcar (lambda (constraint)
                    (getf constraint :constraint-name))
            mine)
          column add))
      (t
        (format nil "alter table ~a drop constraint ~a; ~a"
          table (getf (first mine) :constraint-name) add)))))

(defun foreign-key-drift (model type-key table fields foreign-keys
                         added-fields)
  ":private: Drift of TABLE's foreign keys against the compiled FIELDS
(the standing (field-key . field-def) pairs). A :target field owes
exactly one single-column constraint on its column, to its target's
table, with its declared delete action; a standing constraint owes a
:target field on one of its columns, and one without is reported
:unexpected — with :field when its column is still a declared field. A
:target field ADDED-FIELDS names was added this pass with its inline
foreign key and is never reported missing. No constraint is added to or
dropped from a standing column here: each entry names the hand SQL."
  (let* ((constraints (foreign-key-constraints foreign-keys))
         (target-columns (loop for (field-key . field-def) in fields
                               when (getf field-def :target)
                               collect (getf field-def :name-sql)))
         (drift nil))
    (loop for (field-key . field-def) in fields
      for expected = (expected-foreign-key model field-def)
      when expected
      do
        (let* ((column (getf field-def :name-sql))
               (mine (remove-if-not
                       (lambda (constraint)
                         (member column (getf constraint :columns)
                           :test #'string=))
                       constraints))
               (reason (cond
                         ((null mine)
                           (unless (member field-key added-fields)
                             :missing))
                         ((cdr mine) :multiple)
                         (t
                           (foreign-key-mismatch-reason (first mine)
                             expected)))))
          (when reason
            (push
              (drift-entry :foreign-key-mismatch type-key table
                :field field-key :column column :reason reason
                :constraint (when mine
                              (getf (first mine) :constraint-name))
                :expected expected
                :actual (when mine
                          (let ((constraint (first mine)))
                            (list :target (getf constraint :target-table)
                              :delete-action
                              (getf constraint :delete-action)
                              :key-count (getf constraint :key-count))))
                :hint (foreign-key-hint table column expected mine reason))
              drift))))
    (loop for constraint in constraints
      unless (intersection (getf constraint :columns) target-columns
               :test #'string=)
      do
        (let* ((column (first (getf constraint :columns)))
               ;; The constraint may still sit on a declared column — a
               ;; field that lost its :target — and then names it.
               (field (loop for (field-key . field-def) in fields
                        when (string= (getf field-def :name-sql) column)
                        return field-key)))
          (push
            (drift-entry :foreign-key-mismatch type-key table
              :field field
              :column column
              :reason :unexpected
              :constraint (getf constraint :constraint-name)
              :actual (list :target (getf constraint :target-table)
                      :delete-action (getf constraint :delete-action)
                      :key-count (getf constraint :key-count))
              :hint (format nil
                      "alter table ~a drop constraint ~a (or restore the ~
                       field's :target)"
                      table (getf constraint :constraint-name)))
            drift)))
    (nreverse drift)))

(defun column-drift (model type-key table columns indexes foreign-keys
                     added-fields)
  ":private: Drift between the compiled TYPE-KEY and its existing TABLE,
read from the post-add catalog — COLUMNS, INDEXES and FOREIGN-KEYS are
the three db-table-* probes of TABLE, taken after add-missing-columns
ran. Only columns that stand are compared, so a column this pass added
is never reported missing, and its inline foreign key is compared
against the catalog that holds it. ADDED-FIELDS names the field keys
this pass added. Checked: column type and effective nullability, columns
the model no longer declares, unique coverage, and foreign-key shape,
target and delete action."
  (let ((fields (standing-column-fields model type-key columns)))
    (append
      (existing-column-drift type-key table fields columns)
      (extra-column-drift model type-key table columns)
      (unique-index-drift type-key table fields indexes)
      (foreign-key-drift model type-key table fields foreign-keys
        added-fields))))

(defun identity-index-name (table)
  ":private: The name create-table-sql gives the identity index of
TABLE."
  (format nil "ix_~a_identity" table))

(defun identity-index-drift (model type-key table indexes)
  ":private: Drift of TABLE's identity index: ix_<table>_identity must
stand with exactly the model's identity columns, in order, as a unique,
valid, whole-table index of plain columns — and must not stand when the
model has no identity field. A list of one entry naming the first
failing check (:missing, :unexpected, :not-unique, :invalid, :partial,
:expression or :columns), or NIL — a list, like every other drift
function, because create-tables appends the lists. An rbac-owned table
is never checked. No index is created, replaced or dropped here: that
DDL is hand SQL until \"Separate index creation\" lands."
  (unless (rbac-owned-type-p model type-key)
    (let* ((expected (model-identity-columns model type-key))
           (name (identity-index-name table))
           (rows (remove-if-not
                   (lambda (row) (string= (getf row :index-name) name))
                   indexes))
           (actual (mapcar (lambda (row) (getf row :column-name))
                     (sort (copy-list rows) #'<
                       :key (lambda (row) (getf row :ordinal)))))
           (reason (cond
                     ((and expected (null rows)) :missing)
                     ((and (null expected) rows) :unexpected)
                     ((and expected rows)
                       (cond
                         ((notevery (lambda (row) (getf row :is-unique)) rows)
                           :not-unique)
                         ((notevery (lambda (row) (getf row :is-valid)) rows)
                           :invalid)
                         ((some (lambda (row) (getf row :is-partial)) rows)
                           :partial)
                         ((some (lambda (row)
                                  (sql-null-p (getf row :column-name)))
                            rows)
                           :expression)
                         ((not (equal actual expected)) :columns)))))
           (hint (case reason
                   (:unexpected
                     (format nil "drop index ~a (the model has no identity ~
                                  field on this type)"
                       name))
                   (:expression
                     (format nil
                       "drop index ~a; create unique index ~a on ~a ~
                        (~{~a~^, ~}) over plain columns"
                       name name table expected))
                   ((nil)
                     nil)
                   (t
                     (format nil
                       "drop index ~a; create unique index ~a on ~a ~
                        (~{~a~^, ~})"
                       name name table expected)))))
      (when reason
        (list
          (drift-entry :identity-index-mismatch type-key table
            :index name :reason reason
            :expected expected :actual actual
            :hint hint))))))

(defun sync-existing-table (model type-key)
  ":private: Bring the existing table of TYPE-KEY up to the compiled
MODEL, then read what still differs. Adds the nullable columns the table
lacks (add-missing-columns), then compares the post-add catalog — probed
again after the adds, so a just-added foreign key is checked against the
catalog that holds it, not the one taken before. Returns (values added
drift index-snapshot): the columns added, the drift entries (not yet
logged), and the post-add db-table-indexes rows the caller compares the
identity index against. An rbac-owned type gains nothing and is checked
for nothing: (values nil nil nil)."
  (if (rbac-owned-type-p model type-key)
    (values nil nil nil)
    (let ((table (u:tree-get model type-key :table-name)))
      (multiple-value-bind (added drift)
          (add-missing-columns model type-key table
            (db-table-columns table))
        (let ((columns (db-table-columns table))
              (indexes (db-table-indexes table))
              (foreign-keys (db-table-foreign-keys table)))
          (values added
            (append drift
              (column-drift model type-key table columns indexes
                foreign-keys
                (mapcar (lambda (entry) (getf entry :field)) added)))
            indexes))))))

(defun report-schema-drift (entry)
  ":private: Log one drift ENTRY with pl:pwarn and return it. Non-fatal
by design: report-e would abort the reload and silence every independent
add after it. The report repeats on every pass until hand SQL resolves
what it names."
  (apply #'pl:pwarn :in "create-tables" :state "schema drift" entry)
  entry)

(defun ensure-indexes (type-key table-name index sort-indexes)
  ":private: Run a type's index DDL (identity index + sort
indexes) on every create-tables pass; the caller has confirmed
the table exists. Every statement is CREATE [UNIQUE] INDEX IF
NOT EXISTS, so a present index is a no-op — and a quiet one: the
server answers it with an \"already exists, skipping\" notice,
which cl-postgres signals as a warning, so that one notice is
muffled here (the drop-table precedent) and a warm boot logs no
warnings. A statement whose column does not exist (an unmigrated
table, the usage_ip shape) is logged and skipped — index healing
never becomes a boot failure (the record-usage swallow
precedent)."
  (a:with-rbac (*rbac*)
    (dolist (ddl (remove nil (cons index sort-indexes)))
      (handler-case
        (handler-bind
          ((warning
             (lambda (w)
               (when (search "already exists, skipping"
                       (format nil "~a" w))
                 (muffle-warning)))))
          (db:query ddl))
        (error (e)
          (pl:pdebug :in "ensure-indexes"
            :state "index skipped" :table table-name
            :type-key type-key :ddl ddl :error e))))))

(defun ensure-usage-when-timestamp ()
  ":private: The one built-in column-type migration, for the :usage :when
column the engine alone writes and reads (record-usage, view-result).
Before backlog item \"Time zone\" it was text; since, a :timestamp.
When the compiled field says timestamp and the catalog still says text,
this converts the column in place with

  ALTER TABLE usage ALTER COLUMN usage_when TYPE timestamp
    USING usage_when::timestamp

which keeps every row's UTC wall-clock value. Any other catalog type is
left alone for the drift report. Returns T when this call converted the
column, NIL when there was nothing to do or the cast failed. A failed
cast (a value that is not a timestamp shape) is logged with the statement
and does not signal: startup continues, the column stays text, and the
ordinary drift check then reports the :column-type-mismatch with the
same hand SQL. Never generalize this to another field — an author
column's type change is reported and left for hand SQL."
  (let* ((field-def (u:tree-get *compiled-model* :usage :fields :when))
         (table (u:tree-get *compiled-model* :usage :table-name))
         (column (getf field-def :name-sql))
         (type-sql (getf field-def :type-sql)))
    (when (and table column type-sql
               (eq (getf field-def :type) :timestamp)
               (table-exists table))
      (let ((catalog (catalog-column (db-table-columns table) column)))
        (when (and catalog
                   (string-equal (getf catalog :data-type) "text"))
          (let ((alter (format nil
                             "ALTER TABLE ~a ALTER COLUMN ~a TYPE ~a ~
                              USING ~a::~a"
                             table column type-sql column type-sql)))
            (handler-case
              (progn
                (a:with-rbac (*rbac*) (db:query alter))
                (pl:pinfo :in "create-tables"
                  :state "converted column type"
                  :type-key :usage :table table :column column
                  :sql alter)
                t)
              (error (e)
                ;; Not fatal by design (the report-schema-drift
                ;; rule): the drift check right after names what is
                ;; left, with this same statement as its hint.
                (pl:perror :in "create-tables"
                  :state "column type conversion failed; the column is left as it was"
                  :type-key :usage :table table :column column
                  :sql alter :hint alter :error e)
                nil))))))))

(defun create-tables ()
  ":private: Create the compiled model's missing tables (with their
triggers and indexes) and reconcile the tables that already stand:
each Data UI-managed one gains the nullable columns the model declares
and it lacks — existing rows survive — and is then drift-checked
against the model (sync-existing-table, identity-index-drift). One
column-type change is applied, and only for the built-in :usage type:
ensure-usage-when-timestamp runs before the sync, converting a text
usage_when to the timestamp the model declares. What the pass does not
apply is left for hand SQL. The pass also keeps the row-resource
delete triggers standing (backlog item \"Fix cascade deletes leaving
orphan resources\"): before the loop it creates or replaces the
dui_delete_row_resource function, and after each type's branch it
installs that AFTER DELETE row trigger on the type's table when the
type's rows own a resources row (row-resource-owner-p) and the
relation lacks it — on a new table and on a standing one alike, so a
row taken by a foreign-key cascade loses its resources row in the same
statement. Neither is an entry in the report, and neither is skipped
on failure: a database error propagates. Returns
(:added <entries> :drift <entries>) in DDL order, or
(:added nil :drift nil) on a clean pass; every add is logged once with
pl:pinfo and every drift entry once with pl:pwarn."
  (ensure-delete-row-resource-function)
  (loop with m = *compiled-model*
    with all-added = nil and all-drift = nil
    for type-key in (type-ddl-order m (existing-db-tables))
    ;; Rollup (measure shape) and page shape: no physical table,
    ;; nothing to create. Do not probe information_schema with a
    ;; nil :table-name and do not db:query nil. (type-ddl-order
    ;; already excludes these shapes; kept as the gate it has
    ;; always been.)
    unless (member (u:tree-get m type-key :phase-a-shape)
             '(:measure :page))
    do
    (let* ((table-name (u:tree-get m type-key :table-name))
            (table (u:tree-get m type-key :create-table-sql :table))
            (trigger (u:tree-get m type-key :create-table-sql :trigger))
            (index (u:tree-get m type-key :create-table-sql :index))
            (sort-indexes (u:tree-get m type-key :create-table-sql
                            :sort-index)))
      (cond
        ((a:with-rbac (*rbac*)
           (a:rbac-query
             (list
               "select 1 from information_schema.tables
                where table_schema = 'public' and table_name = $1"
               table-name)
             :single))
          ;; The one built-in column-type exception, before the sync
          ;; reads the catalog: a text usage_when becomes the
          ;; timestamp the model declares (a no-op once it is).
          (when (eq type-key :usage)
            (ensure-usage-when-timestamp))
          (multiple-value-bind (added drift)
              (sync-existing-table m type-key)
            ;; "Separate index creation": every-pass index DDL, after
            ;; column sync so a newly added sortable column exists to
            ;; index. The index catalog is probed again below, so an
            ;; identity index created here is not reported absent.
            (ensure-indexes type-key table-name index sort-indexes)
            (let ((index-drift (identity-index-drift m type-key
                                table-name
                                (db-table-indexes table-name))))
              (setf all-added (nconc all-added added)
                all-drift (nconc all-drift
                            (mapcar #'report-schema-drift
                              (append drift index-drift)))))))
        (t
          (a:with-rbac (*rbac*)
            (db:query table)
            (db:query trigger))
          (ensure-indexes type-key table-name index sort-indexes)
          (pl:pdebug :in "create-tables"
            :state "added tables, indexes, and triggers"
            :table table-name :type-key type-key)))
      ;; After both branches, the table standing: a type whose rows
      ;; own a resources row gets the row-resource delete trigger when
      ;; the relation lacks it (backlog item "Fix cascade deletes
      ;; leaving orphan resources"). A quiet no-op once it stands.
      (when (row-resource-owner-p m type-key)
        (ensure-delete-row-resource-trigger table-name)))
    finally (return (list :added all-added :drift all-drift))))

(defun type-resource-name (type-key)
  (format nil "type-~(~a~)" type-key))

(defun ensure-model-roles ()
  "Create any roles declared in :type-roles that don't yet exist in RBAC. Called
after compilation (compile-model is now pure) and before add-type-roles (which
needs roles to exist)."
  (loop with m = *compiled-model*
    for type-key in m by #'cddr
    for type-def in (cdr m) by #'cddr
    for roles = (getf type-def :type-roles)
    when (type-has-roles type-def)
    do
    (loop for role-spec in roles
      for role = (if (stringp role-spec) role-spec (car role-spec))
      for permissions = (if (stringp role-spec)
                          '("create" "read" "update" "delete")
                          (cdr role-spec))
      unless (a:get-id *rbac* "roles" role)
      do (a:add-role *rbac* role :permissions permissions))))

(defun ensure-declared-roles ()
  "Create roles declared in the model's :new-roles key that don't yet exist in
RBAC, granting exactly the declared permissions. Existing roles are never
modified. Called from set-model after create-tables and before
ensure-model-roles, so a declared role also named in :type-roles keeps its
declared permissions (ensure-model-roles would otherwise default a new role to
full CRUD)."
  (loop with new-roles = (model-new-roles)
    for rest = new-roles then (cddr rest)
    while rest
    for role-key = (first rest)
    for permissions = (second rest)
    for role = (string-downcase (symbol-name role-key))
    unless (a:get-id *rbac* "roles" role)
    do
    (pl:pinfo :in "ensure-declared-roles" :state "adding declared role"
      :role role :permissions permissions)
    (a:add-role *rbac* role :permissions permissions)))

(defun undeclared-type-roles (resource-name declared)
  ":private: The roles attached to the type resource RESOURCE-NAME that
DECLARED — the type's role names — does not list, admin excepted. What
add-type-roles removes; nil on a converged database."
  (remove-if
    (lambda (role)
      (or (string= role "admin")
        (member role declared :test #'equal)))
    (a:list-resource-role-names *rbac* resource-name)))

(defun add-type-roles ()
  "Attach each type's declared :type-roles to its type resource and
remove every role the declaration no longer names — the model is the
only writer of a type's roles. A missing resource is created with the
declared roles (plus admin, the always-attached default). A
pre-existing resource is reconciled to the declaration: each declared
role it is missing is attached, and each role it carries that the type
neither declares nor is admin is removed. admin is never removed, and
row resources and role memberships are never touched: a role link on a
type is derived from the model, holds no data, and comes back by
redeploying the model that declares it. Each removal is one warning
under in=add-type-roles. Returns the removal entries, nil on a
converged database. Self-converges on every existing database at the
next set-model / heal-model / restart."
  (loop with m = *compiled-model*
    with removed = nil
    for type-key in m by #'cddr
    for type-def in (cdr m) by #'cddr
    for roles = (add-to-list (getf type-def :type-roles) "admin")
    for declared = (mapcar #'declared-role-name roles)
    for resource-name = (type-resource-name type-key)
    when (type-has-roles type-def)
    do
    (let ((existing (a:get-id *rbac* "resources" resource-name)))
      (if (not existing)
        (progn
          (pl:pdebug :in "add-type-roles" :state "adding type role"
            :type-key type-key :resource-name resource-name :type-roles roles)
          (a:add-resource *rbac* resource-name :roles roles))
        (let* ((attached (a:list-resource-role-names *rbac* resource-name))
               (missing (remove-if
                          (lambda (r) (member r attached :test #'equal))
                          roles)))
          (dolist (role missing)
            (pl:pdebug :in "add-type-roles" :state "attaching type role"
              :type-key type-key :resource-name resource-name :role role)
            (a:add-resource-role *rbac* resource-name role))
          (dolist (role (undeclared-type-roles resource-name declared))
            (a:remove-resource-role *rbac* resource-name role)
            (pl:pwarn :in "add-type-roles" :state "removed type role"
              :type-key type-key :resource-name resource-name :role role
              :hint (format nil
                      "Type ~s no longer declares the role ~a in ~
                       :type-roles, so it was removed from the type ~
                       resource. Declare it there to keep it: a role ~
                       granted on a type by hand lasts only until the ~
                       next start, deploy or restore."
                      type-key role))
            (push (list :kind :type-role
                        :type-key type-key
                        :resource-name resource-name
                        :role role)
              removed)))))
    finally (return (nreverse removed))))

(defun model-for (type-key)
  (getf *compiled-model* type-key))

(defun model-views-for (type-key)
  (list :views (u:tree-get *compiled-model* type-key :views)))

(defun model-view-for (type-key view-key)
  (list view-key (u:tree-get *compiled-model* type-key :views view-key)))

(defun model-field-for (type-key field-key)
  (list type-key
    (list :fields
      (list field-key
        (u:tree-get *compiled-model* type-key :fields field-key)))))

(defun model-sql-for (type-key)
  (loop for key in '(:create-table-sql :insert-sql :update-sql :delete-sql)
    for value = (u:tree-get *compiled-model* type-key key)
    append (list key value) into plist
    finally (return (list type-key plist))))

(defun model-fields-for (type-key)
  (list type-key
    (list :fields (u:tree-get *compiled-model* type-key :fields))))

(defun model-view-sql-for (type-key &key (view-key :main))
  (u:tree-get *compiled-model* type-key :views view-key :sql))

(defun model-field-names-for (type-key &key
                               (keys '(:name-sql :alias-key)))
  (loop with fields = (u:tree-get *compiled-model* type-key :fields)
    for field-key in fields by #'cddr
    for field-def in (cdr fields) by #'cddr
    append (list field-key
             (loop for key in keys
               appending (list key (getf field-def key))))))

(defun model-field-create-sql-for (type-key)
  (loop with fields = (u:tree-get *compiled-model* type-key :fields)
    for field-key in fields by #'cddr
    for field-def in (cdr fields) by #'cddr
    for sql = (getf field-def :create-sql)
    append (list field-key sql)))

(defun model-field-attribute-for (type-key attribute)
  (loop with fields = (u:tree-get *compiled-model* type-key :fields)
    for field-key in fields by #'cddr
    for field-def in (cdr fields) by #'cddr
    for attr-value = (getf field-def attribute)
    append (list field-key attr-value)))

(defun booleanp (x)
  (when (member x '(t nil)) t))

(defvar *valid-permissions* '("create" "read" "update" "delete")
  ":private: Closed permission vocabulary for :new-roles lists. These rows
already exist in rbac after initialize-database; anything else fails inside
a:add-role. Keywords are also wrong here — permission values in the model
language are strings.")

(defvar *reserved-role-names*
  '("admin" "admin:exclusive" "guest" "guest:exclusive" "public" "settings"
     "logged-in" "user-creator" "role-creator" "permission-creator")
  ":private: Role names a model may not declare under :new-roles. These exist
after initialize-database or carry rbac semantics of their own;
ensure-declared-roles would silently skip them (they already exist), so they are
compile errors instead. Any name ending in \":exclusive\" or prefixed \"admin:\"
/ \"guest:\" is reserved too (checked separately).")

(defun valid-permission-list (permissions role)
  ":private: Validate PERMISSIONS, the declared permission list for ROLE (a
downcased role-name string) under :new-roles. Each entry must be a non-keyword
string from *valid-permissions*; the list must be non-empty and duplicate-free.
Signals report-e otherwise."
  (unless (and (listp permissions) permissions)
    (report-e "valid-permission-list"
      "Role ~a in :new-roles has an empty permission list."
      ~role))
  (loop for permission in permissions
    unless (stringp permission)
    do (report-e "valid-permission-list"
         "Permission ~s for role ~a in :new-roles must be a string."
         ~permission ~role)
    unless (member permission *valid-permissions* :test #'equal)
    do (report-e "valid-permission-list"
         "Permission ~s for role ~a in :new-roles is not one of ~
            ~{~a~^, ~}."
         ~permission ~role *valid-permissions*)
    when (member permission (cdr (member permission permissions))
           :test #'equal)
    do (report-e "valid-permission-list"
         "Permission ~a appears more than once for role ~a in ~
            :new-roles."
         ~permission ~role)))

(defun reserved-role-name-p (role)
  ":private: T when ROLE (a downcased role-name string) may not be declared
under :new-roles: an entry in *reserved-role-names*, any name ending in
\":exclusive\", or any \"admin:\" / \"guest:\" ~ prefixed name."
  (or
    (member role *reserved-role-names* :test #'equal)
    (u:ends-with role ":exclusive")
    (u:starts-with role "admin:")
    (u:starts-with role "guest:")))

(defun valid-new-roles (value)
  ":private: Validate a :new-roles VALUE: a keyword-keyed plist of role name to
non-empty list of permission strings. Signals report-e on bad shape, duplicate
keys, reserved role names, invalid role names, or bad permission lists. Returns
VALUE unchanged — top-level-settings stores the author plist via getf; no
normalized form exists."
  (unless (u:plistp value)
    (report-e "valid-new-roles"
      ":new-roles value must be a plist of role name to permission ~
       list, got ~s."
      ~value))
  (let ((repeats (plist-repeated-keys value)))
    (when repeats
      (report-e "valid-new-roles"
        ":new-roles has repeated role names ~{~s~^, ~}."
        ~repeats)))
  (loop with role-key = nil and permissions = nil
    for rest = value then (cddr rest)
    while rest
    do
    (setf role-key (first rest) permissions (second rest))
    (unless (keywordp role-key)
      (report-e "valid-new-roles"
        ":new-roles role name ~s must be a keyword."
        ~role-key))
    (let ((role (string-downcase (symbol-name role-key))))
      (when (reserved-role-name-p role)
        (report-e "valid-new-roles"
          ":new-roles role name ~a is reserved for the system."
          ~role))
      (unless (a:valid-role-p *rbac* role)
        (report-e "valid-new-roles"
          ":new-roles role name ~a is not a valid role name."
          ~role))
      (valid-permission-list permissions role))))

(defun model-new-roles ()
  ":public: Declared-roles plist for the current model, or NIL. Keys are
role-name keywords; values are permission-string lists, exactly as the author
wrote them."
  (getf *top-level-settings* :new-roles))

(defun valid-api-roles (value)
  ":private: Validate a :api-roles VALUE: a non-empty list of non-empty,
unique role-name strings. Signals report-e on any other shape. Shape only —
role *existence* is not checked: top-level-settings runs inside set-model
before ensure-declared-roles / ensure-model-roles create :new-roles /
:type-roles roles, so an existence check would fail first-load on custom
names. Returns VALUE unchanged."
  (unless (and (listp value) value (every #'stringp value))
    (report-e "valid-api-roles"
      ":api-roles value must be a list of role-name strings, got ~a."
      ~value))
  (let ((empty (find "" value :test #'equal)))
    (when empty
      (report-e "valid-api-roles"
        ":api-roles role names must be non-empty strings.")))
  (let ((dupes (u:distinct-values value)))
    (unless (= (length dupes) (length value))
      (report-e "valid-api-roles"
        ":api-roles has repeated role names."))))

(defun valid-top-level-value (key value regex &key
                               (required t)
                               (predicates (list #'stringp)))
  (let ((regexes (if (stringp regex) (list regex) regex)))
    (unless (if required value t)
      (error "Value for ~(~s~) is required." key))
    (loop for p in predicates
      unless (funcall p value)
      do (error "~(~s~) value ~s looks fishy, doesn't pass ~{~a~}."
           key value predicates))
    (loop for r in regexes
      unless (or (null value) (re:scan r value))
      do (error "~(~s~) value ~s does not look like a ~(~a~)."
           key value key))))

(defparameter *publisher-keys* '(:name :url :logo)
  ":private: Recognized sub-keys of the top-level :publisher plist.")

(defun valid-publisher-url (url)
  ":private: Validate :publisher :url: a non-empty absolute http:// or
https:// URL with no whitespace, control characters, or userinfo.
Signals report-e."
  (unless (and (stringp url) (plusp (length url)))
    (report-e "valid-publisher-url"
      ":publisher :url must be a non-empty string, got ~s."
      ~url))
  (when (find-if (lambda (c)
                   (let ((code (char-code c)))
                     (or (<= code 32) (= code 127))))
          url)
    (report-e "valid-publisher-url"
      ":publisher :url must not contain whitespace or control characters, got ~a."
      ~url))
  (unless (re:scan "^(?i)https?://[^/@?#]+([/?#].*)?$" url)
    (report-e "valid-publisher-url"
      ":publisher :url must be an absolute http:// or https:// URL ~
       without userinfo, got ~a."
      ~url))
  url)

(defun valid-publisher-logo (logo &optional (types nil types-p))
  ":private: Validate :publisher :logo: a site-absolute
/p/files/<type>/<path> path with no whitespace, controls, ?, #, or trailing /,
safe decoded segments, a lowercase image extension accepted by
public-file-kind, and (when TYPES is supplied) <type> naming a :tree t
:is-leaf t :fs-backed t type in TYPES. Signals report-e."
  (unless (and (stringp logo) (plusp (length logo)))
    (report-e "valid-publisher-logo"
      ":publisher :logo must be a non-empty string, got ~s."
      ~logo))
  (when (find-if (lambda (c)
                   (let ((code (char-code c)))
                     (or (<= code 32) (= code 127))))
          logo)
    (report-e "valid-publisher-logo"
      ":publisher :logo must not contain whitespace or control characters, got ~a."
      ~logo))
  (when (or (position #\? logo) (position #\# logo))
    (report-e "valid-publisher-logo"
      ":publisher :logo must not contain query or fragment components, got ~a."
      ~logo))
  (when (u:ends-with logo "/")
    (report-e "valid-publisher-logo"
      ":publisher :logo must not end with /, got ~a."
      ~logo))
  (let ((groups (nth-value 1
                  (re:scan-to-strings "^/p/files/([a-zA-Z0-9-]+)/(.+)$"
                    logo))))
    (unless groups
      (report-e "valid-publisher-logo"
        ":publisher :logo must be a site-absolute /p/files/<type>/<path> ~
         path, got ~a."
        ~logo))
    (let* ((type-seg (aref groups 0))
           (path-part (aref groups 1))
           (segments (public-decode-segments (re:split "/" path-part))))
      (unless segments
        (report-e "valid-publisher-logo"
          ":publisher :logo contains invalid or unsafe path segments, got ~a."
          ~logo))
      (let ((decoded-path (format nil "/~{~a~^/~}" segments)))
        (unless (eq :image (public-file-kind decoded-path))
          (report-e "valid-publisher-logo"
            ":publisher :logo must have a lowercase image extension ~
             (png, jpg, jpeg, gif, webp), got ~a."
            ~logo)))
      (when types-p
        (let* ((type-key (u:make-keyword type-seg))
               (type-def (and (u:plistp types) (getf types type-key))))
          (unless (and type-def
                    (getf type-def :tree)
                    (getf type-def :is-leaf)
                    (getf type-def :fs-backed))
            (report-e "valid-publisher-logo"
              ":publisher :logo type ~s must name a :tree t :is-leaf t ~
               :fs-backed t type in :types."
              ~type-key logo))))))
  logo)

(defun valid-publisher (value &optional (types nil types-p))
  ":private: Validate a top-level :publisher plist: non-empty plist, no
repeated keys, closed sub-key set *publisher-keys* (:name :url :logo),
required non-blank :name with no C0 controls or DEL, optional valid :url,
optional valid :logo (checked against TYPES when supplied). Returns VALUE
unchanged. Signals report-e."
  (unless (and value (u:plistp value))
    (report-e "valid-publisher"
      ":publisher must be a non-empty plist, e.g. (:name \"...\"), got ~s."
      ~value))
  (let ((repeated (plist-repeated-keys value)))
    (when repeated
      (report-e "valid-publisher"
        ":publisher has repeated keys ~{~s~^, ~}."
        ~repeated)))
  (let* ((keys (u:plist-keys value))
         (extra (remove-if (lambda (k) (member k *publisher-keys*)) keys)))
    (when extra
      (report-e "valid-publisher"
        ":publisher has unknown keys ~{~s~^, ~}."
        ~extra))
    (let ((name (getf value :name)))
      (unless (and (stringp name) (plusp (length (u:trim name))))
        (report-e "valid-publisher"
          ":publisher :name is required and must be a non-blank string, got ~s."
          ~name))
      (when (find-if (lambda (c)
                       (let ((code (char-code c)))
                         (or (< code 32) (= code 127))))
              name)
        (report-e "valid-publisher"
          ":publisher :name must not contain control characters, got ~a."
          ~name)))
    (when (member :url keys)
      (valid-publisher-url (getf value :url)))
    (when (member :logo keys)
      (if types-p
        (valid-publisher-logo (getf value :logo) types)
        (valid-publisher-logo (getf value :logo)))))
  value)

(defvar *usage-states* '(:on :off)
  ":private: Closed state vocabulary for the top-level :usage key.")

(defparameter *usage-keys* '(:state :retention-days :retention-entries)
  ":private: Recognized sub-keys of the top-level :usage plist.")

(defparameter *usage-retention-days* 7
  ":private: Default :usage :retention-days when omitted.")

(defparameter *usage-retention-entries* 20000
  ":private: Default :usage :retention-entries when omitted.")

(defun valid-usage (value)
  "Validate a :usage VALUE: a plist recognizing :state (:on or
:off), :retention-days (a positive integer), and
:retention-entries (a positive integer). Both () and
(:state :on) mean logging on — an absent :state is the :on
default, so the empty plist is legal and must stay that way.
An absent retention key takes its default (*usage-retention-days*
or *usage-retention-entries*). A present :state of nil or any
unknown keyword, a present retention key that is not a positive
integer (0, negative, float, string, nil), or any key outside
*usage-keys* signals report-e with the raw value shown. Returns
VALUE unchanged."
  (unless (u:plistp value)
    (report-e "valid-usage"
      ":usage value must be a plist, e.g. (:state :off), got ~s."
      ~value))
  ;; Key presence via u:plist-keys, not getf truthiness: getf
  ;; cannot tell absent from (:state nil) or (:retention-days nil),
  ;; and an explicit nil must signal with nil in the message, not
  ;; fall through to the default.
  (let ((keys (u:plist-keys value)))
    (when (member :state keys)
      (let ((state (getf value :state)))
        (unless (member state *usage-states*)
          (report-e "valid-usage"
            ":usage :state must be one of :on or :off, or absent. ~
             Got ~s."
            ~state))))
    (dolist (key '(:retention-days :retention-entries))
      (when (member key keys)
        (let ((val (getf value key)))
          (unless (and (integerp val) (plusp val))
            (report-e "valid-usage"
              ":usage ~s must be a positive integer, got ~a."
              ~key ~val)))))
    (let ((extra (remove-if (lambda (k) (member k *usage-keys*))
                   keys)))
      (when extra
        (report-e "valid-usage"
          ":usage has unknown keys ~{~s~^, ~}."
          ~extra))))
  value)

(defun valid-top-level-field (model key)
  (let ((value (getf model key)))
    (case key
      (:title
        (valid-top-level-value
          key value
          "^[a-zA-Z0-9][-a-zA-Z0-9+_',.?/`~!@#$%^&*()+=\\[\\]\\{\\}]*"))
      (:publisher
        (when (member :publisher (u:plist-keys model))
          (valid-publisher value (getf model :types))))
      (:name
        (valid-top-level-value key value "^[a-z][-a-z0-9]*")
        ;; "profile" and "profile-*" deploy as dataui-profile[-*],
        ;; colliding with exposed host-profile HAProxy backends
        ;; (scripts/data-ui expose-profile).
        (when (or (string= value "profile")
                (u:starts-with value "profile-"))
          (error "~(~s~) value ~s is reserved for host-profile HAProxy backends."
            key value)))
      (:version
        (valid-top-level-value key value
          "^[a-z0-9.](?:[a-z0-9]|[._+-][a-z0-9])*$"))
      (:domain
        (valid-top-level-value key value *fqdn-regex*))
      (:domain-stg
        ;; Optional staging FQDN; the compiler derives the default
        ;; from :domain in top-level-settings. Same FQDN rule; the
        ;; predicate tolerates nil so validation can pass it through.
        (valid-top-level-value key value *fqdn-regex*
          :required nil
          :predicates (list (lambda (x) (or (null x) (stringp x)))))
        (when value
          (unless (getf model :domain)
            (error "~(~s~) value ~s requires :domain."
              key value))
          (when (equal value (getf model :domain))
            (error "~(~s~) value ~s must differ from :domain \
(staging and production would claim the same HAProxy map line)."
              key value))))
      (:repl
        (valid-top-level-value key value nil
          :required nil :predicates (list #'booleanp)))
      (:guest-allowed
        (valid-top-level-value key value nil
          :required nil :predicates (list #'booleanp)))
      (:guest-auto
        (valid-top-level-value key value nil
          :required nil :predicates (list #'booleanp)))
      (:api-roles
        ;; getf cannot distinguish "key present, value nil" from "key
        ;; absent" — member on the model plist detects presence so an
        ;; explicit nil / () is rejected while an absent key defaults
        ;; in model-api-roles.
        (when (member :api-roles model)
          (valid-api-roles value)))
      (:landing-page
        (valid-top-level-value key value nil
          :required nil
          :predicates (list (lambda (x) (or (null x) (keywordp x)))))
        (when value
          (unless (getf (getf model :types) value)
            (error "~(~s~) value ~s is not a defined type." key value))
          (when (and (eq (u:tree-get model :types value :page) t)
                     (eq (u:tree-get model :types value :hide-tab) t))
            (report-e "valid-top-level-field"
              ":landing-page ~s cannot declare :hide-tab t."
              ~value))))
      (:types
        (valid-top-level-value key value nil
          :predicates (list #'u:plistp)))
      (:new-roles
        (when value (valid-new-roles value)))
      (:usage
        ;; getf cannot distinguish "key present, value nil" from "key
        ;; absent" — an explicit nil is rejected here with its own
        ;; message (valid-usage's plist check alone would accept nil:
        ;; u:plistp nil is t, the legal empty plist), while an absent
        ;; key defaults to :on in model-usage-state (the :api-roles
        ;; member-gate precedent).
        (if (getf model :usage)
          (valid-usage value)
          (when (member :usage model)
            (report-e "valid-top-level-field"
              ":usage value must be a plist, e.g. (:state :off); ~
               an explicit nil is not the :on default. Omit the ~
               key entirely."
              ~key)))))))

(defun top-level-settings (model)
  (loop for k in *top-level-keys*
    do (valid-top-level-field model k)
    unless (equal k :types)
    append (list k
             (cond
               ;; First compiler-derived top-level default: staging
               ;; FQDN from :domain unless the author wrote one.
               ((and (eq k :domain-stg)
                  (not (getf model :domain-stg)))
                 (domain-stg-from-domain (getf model :domain)))
               ;; :guest-auto fills t when absent (the :domain-stg
               ;; pattern). guest-allowed uses raw getf → nil; if
               ;; :guest-auto did the same AND was registered as a
               ;; JSON boolean, an omitted key would serialize as
               ;; false and the December video would lose auto-guest.
               ((and (eq k :guest-auto)
                  (not (member :guest-auto model)))
                 t)
               (t (getf model k))))))

(defun top-level-model-field (key &key
                               (top-level *top-level-settings*)
                               default)
  (unless top-level
    (error "Model has not been compiled."))
  (or (getf top-level key default)
    (error "~(~s~) missing from model." key)))

(defun model-title ()
  (top-level-model-field :title))

(defun model-name ()
  (top-level-model-field :name))

(defun model-version ()
  (top-level-model-field :version))

(defun model-domain ()
  (top-level-model-field :domain))

(defun model-domain-stg ()
  "Staging FQDN (explicit or derived from :domain by the
compiler)."
  (top-level-model-field :domain-stg))

(defun model-repl ()
  (top-level-model-field :repl :default nil))

(defun model-guest-allowed ()
  "T when the model enables passwordless guest login, NIL otherwise."
  (getf *top-level-settings* :guest-allowed))

(defun model-guest-auto ()
  "T when the frontend may auto-login as guest (default when the
model omits :guest-auto; :guest-auto nil keeps the login page).
Independent of :guest-allowed, which gates the guest login itself."
  (getf *top-level-settings* :guest-auto))

(defun model-api-roles ()
  "Roles required by the app-level API endpoints (types, info,
css-variables). Defaults to (\"logged-in\") when the model omits
the key."
  (or (getf *top-level-settings* :api-roles) '("logged-in")))

(defun model-usage-state ()
  "Usage logging state for the current model: :on or :off. The
gate test is (eq (model-usage-state) :off) — the keyword, never a
boolean. An absent :usage key or an omitted :state inside the
plist both mean :on (today's behavior, the default); :off is the
only spelling of off. record-usage consults this before any
work."
  (or (u:tree-get *top-level-settings* :usage :state) :on))

(defun model-usage-retention-days ()
  "Usage log retention age cut (in days) for the current model.
An absent :usage key or an omitted :retention-days inside the
plist both mean *usage-retention-days* (the default). usage-sweep
consults this on every sweep."
  (or (u:tree-get *top-level-settings* :usage :retention-days)
      *usage-retention-days*))

(defun model-usage-retention-entries ()
  "Usage log retention row-count cap for the current model. An
absent :usage key or an omitted :retention-entries inside the
plist both mean *usage-retention-entries* (the default).
usage-sweep consults this on every sweep."
  (or (u:tree-get *top-level-settings* :usage :retention-entries)
      *usage-retention-entries*))

(defun model-landing-page ()
  "Configured (not user-resolved) landing type, or NIL."
  (getf *top-level-settings* :landing-page))

(defun model-publisher ()
  "Declared top-level :publisher plist, or NIL."
  (getf *top-level-settings* :publisher))

(defun model-publisher-name ()
  "Declared :publisher :name string, or NIL."
  (u:tree-get *top-level-settings* :publisher :name))

(defun model-publisher-url ()
  "Declared :publisher :url string, or NIL."
  (u:tree-get *top-level-settings* :publisher :url))

(defun model-publisher-logo ()
  "Declared :publisher :logo path string, or NIL."
  (u:tree-get *top-level-settings* :publisher :logo))

(defun model-favicon-path ()
  "The public favicon path when guest login is enabled and :publisher :logo
is declared, or NIL."
  (when (model-guest-allowed)
    (model-publisher-logo)))
