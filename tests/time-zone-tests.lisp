;; Purpose: Caller time zones (backlog item "Time zone"). Every :type
;;   :timestamp value crossing the authenticated REST API is read in the
;;   caller's named zone on input and rendered in it on output; storage,
;;   the backend, hooks and public pages stay UTC. Four suites:
;;   time-zone-pure — the conversion core bare, against the system zone
;;     repository (vectors, calendar and DST rejections, the fold, the
;;     explicit repository directory, the empty-repository state).
;;   time-zone-rest — the :settings field, the caller's zone, and every
;;     REST surface on the time-zone-test fixture seeded by tz-seed:
;;     records, palettes with and without records on both envelopes,
;;     target cells and join-table lists in both element shapes, filters
;;     as GET query strings and POST-body tuples, inserts, updates,
;;     action and validation data, 400s that are never 500s, the UTC
;;     caller, server-made timestamps and the rollup.
;;   time-zone-database — the UTC pin and the usage_when migration, on
;;     the run's own test database only.
;;   time-zone-public — the public renderers on public-pages-test.
;; Author: Sofia (via implement-plan)
;; Created: 2026-12-21

(in-package :data-ui)

;; The fixture's :capture button resolves this hook at compile time, so
;; it must be registered before set-model. It records the :data
;; /api/actions hands it and does nothing else.
(defparameter *tz-captured-data* nil
  "The :data /api/actions last handed the :tz-capture hook.")

(register-hook :tz-capture :action
  nil
  (lambda ()
    (lambda (type-key field-key record user &key roles status-field
             set-status data &allow-other-keys)
      (declare (ignore type-key field-key record user roles status-field
                       set-status))
      (setf *tz-captured-data* data)
      nil)))

(def-suite time-zone-suite
  :description "Caller time zones: the conversion core, the REST edge,
the :settings field, the UTC pin and the usage_when migration")

(def-suite time-zone-pure
  :in time-zone-suite
  :description "The conversion core bare (no database)")

(def-suite time-zone-rest
  :in time-zone-suite
  :description "Settings, caller zone and REST surfaces on time-zone-test")

(def-suite time-zone-database
  :in time-zone-suite
  :description "pin-database-time-zone and ensure-usage-when-timestamp
on the test database")

(def-suite time-zone-public
  :in time-zone-suite
  :description "Public renderers stay UTC on public-pages-test")

;;; ---------------------------------------------------------------------------
;;; Constants and helpers
;;; ---------------------------------------------------------------------------

(defparameter *tz-winter* "2026-01-15T16:00:00"
  "08:00 PST, 21:30 IST, 16:00 GMT.")

(defparameter *tz-summer* "2026-07-15T15:00:00"
  "08:00 PDT, 20:30 IST, 16:00 BST.")

(defparameter *tz-midday* "2026-03-01T12:00:00"
  "04:00 PST, 17:30 IST, 12:00 GMT.")

(defparameter *tz-tokens*
  '(("tz-token-pacific" . "tz-pacific")
    ("tz-token-kolkata" . "tz-kolkata")
    ("tz-token-london" . "tz-london")
    ("tz-token-utc" . "tz-utc"))
  "Tokens for the four zoned users behind the validate-access-token
stub; added to the atr harness's map by tz-call.")

(defmacro tz-call (&body body)
  "Run BODY with the zoned users' tokens admitted by the atr harness."
  `(let ((*atr-token-users* (append *tz-tokens* *atr-token-users*)))
     ,@body))

(defun tz-type (type-key)
  "TYPE-KEY as the wire spells a type: lower-case."
  (format nil "~(~a~)" type-key))

(defun tz-json-filters (&rest tuples)
  "The GET-query-string spelling of FILTER tuples — ((type field op
value) ...), a value a string or a list of strings."
  (with-output-to-string (out)
    (write-string "[" out)
    (loop for (type field op value) in tuples
      for first = t then nil
      unless first do (write-string "," out)
      do (format out "[\"~a\",\"~a\",\"~a\",~a]"
           (tz-type type)
           (format nil "~(~a~)" field)
           (tz-type op)
           (if (stringp value)
             (format nil "\"~a\"" value)
             (format nil "[~{~s~^,~}]" value))))
    (write-string "]" out)))

(defun tz-count-text (text string)
  "How many times TEXT occurs in STRING (non-overlapping)."
  (loop with start = 0
    for at = (search text string :start2 start)
    while at
    count at
    do (setf start (1+ at))))

(defun tz-contains (part text)
  "T when TEXT holds PART, whatever the case of either."
  (and (search (string-downcase part) (string-downcase text)) t))

(defun tz-log-count (needle text)
  "How many lines of TEXT — a captured p-log — hold NEEDLE."
  (count-if (lambda (line) (search needle line))
    (u:split-n-trim text :on-regex "\\n")))

(defun tz-post (json)
  "JSON — a POST body — as parse-posted-json hands its handler the tree
(json-to-plist: keys keywordized, the first three elements of each
four-element filter list keywordized, every value as it arrived)."
  (json-to-plist json))

(defun tz-pin-created-at (id value)
  "Set the :events row ID's created_at to VALUE (a UTC wire string) by
hand. A wire string carries whole seconds and a reference resolves its
display value verbatim against the column, so the fixture's
:created-at-displaying target needs its targets on an exact second;
created_at's now() default carries microseconds."
  (query
    (format nil "update ~a set ~a = $1 where ~a = $2"
      (u:tree-get *compiled-model* :events :table-name)
      (u:tree-get *compiled-model* :events :fields :created-at :name-sql)
      (u:tree-get *compiled-model* :events :fields :id :name-sql))
    :params (list value id)))

(defun tz-set-zone (user zone)
  "Store ZONE on USER's settings row through the write path, so the
validation runs. Returns the settings row id."
  (let ((id (be-value-id :settings :user user "admin")))
    (be-update :settings id (list :time-zone zone) "admin")
    id))

(defun tz-seed ()
  "Seed the time-zone-test fixture. Four users, one per zone (UTC, Los
Angeles, Kolkata, London), each holding the rollup's role and tz-writers,
the role the fixture's types declare (the base logged-in role is read
only, so it cannot carry the writes these tests make as zoned callers);
one place; three events, each with a visit through a :target displaying
the event's :created-at (string shape) and one through a :target
displaying :starts-at (integer shape); two int-slots and two str-slots
at the winter and summer instants; an owner of each list holding both
and one of each holding none; and one shift to spawn. Every row carries
the tz-writers role, which each zoned user holds, so each can read and
write it. Returns a plist of ids."
  (dolist (spec '(("tz-utc" . "UTC")
                  ("tz-pacific" . "America/Los_Angeles")
                  ("tz-kolkata" . "Asia/Kolkata")
                  ("tz-london" . "Europe/London")))
    (destructuring-bind (user . zone) spec
      (th-make-user user :roles '("tz-viewers" "tz-writers"))
      (tz-set-zone user zone)))
  (let ((roles '("tz-writers")))
    (be-insert :places '(:name "here") "admin" :roles roles)
    (let* ((winter (be-insert :events
                    `(:name "tz-winter"
                      :starts-at ,*tz-winter*
                      :ends-at "2026-01-15T17:00:00")
                    "admin" :roles roles))
           (summer (be-insert :events
                     `(:name "tz-summer" :starts-at ,*tz-summer*)
                     "admin" :roles roles))
           (noon (be-insert :events
                   `(:name "tz-noon" :starts-at ,*tz-midday*)
                   "admin" :roles roles))
           (cv-winter (be-insert :created-visits
                       `(:name "cv-winter" :event ,winter :place "here"
                         :kind "first")
                       "admin" :roles roles))
           (cv-summer (be-insert :created-visits
                       `(:name "cv-summer" :event ,summer :place "here"
                         :kind "again")
                       "admin" :roles roles))
           (sv-winter (be-insert :starts-visits
                       `(:name "sv-winter" :event ,winter)
                       "admin" :roles roles))
           (sv-summer (be-insert :starts-visits
                       `(:name "sv-summer" :event ,summer)
                       "admin" :roles roles))
           (owner-a (be-insert :int-owners '(:name "owner-a") "admin"
                      :roles roles))
           (owner-none (be-insert :int-owners '(:name "owner-none")
                         "admin" :roles roles))
           (owner-b (be-insert :str-owners
                      '(:name "owner-b" :stamp "2026-03-01T12:00:00")
                      "admin" :roles roles))
           (shift (be-insert :shifts '(:label "shift-one") "admin"
                    :roles roles)))
      (be-insert :int-slots `(:at ,*tz-winter* :label "a") "admin"
        :roles roles)
      (be-insert :int-slots `(:at ,*tz-summer* :label "b") "admin"
        :roles roles)
      (be-insert :str-slots `(:stamp ,*tz-winter* :label "a") "admin"
        :roles roles)
      (be-insert :str-slots `(:stamp ,*tz-summer* :label "b") "admin"
        :roles roles)
      ;; created-at on exact seconds: the created-visits target displays
      ;; it, and its values must resolve (tz-pin-created-at)
      (tz-pin-created-at winter *tz-winter*)
      (tz-pin-created-at summer *tz-summer*)
      (tz-pin-created-at noon *tz-midday*)
      ;; the lists attach once the slots stand (the write path resolves
      ;; each posted value through the related type's identity field)
      (be-update :int-owners owner-a
        `(:slots (,*tz-winter* ,*tz-summer*)) "admin")
      (be-update :str-owners owner-b
        `(:slots (,*tz-winter* ,*tz-summer*)) "admin")
      (list :winter winter :summer summer :noon noon
        :cv-winter cv-winter :cv-summer cv-summer
        :sv-winter sv-winter :sv-summer sv-summer
        :owner-a owner-a :owner-none owner-none
        :owner-b owner-b :shift shift))))

(defun tz-ids ()
  "Fresh id lookups for the seeded rows, so tests stay
order-independent."
  (list
    :winter (be-value-id :events :name "tz-winter" "admin")
    :summer (be-value-id :events :name "tz-summer" "admin")
    :noon (be-value-id :events :name "tz-noon" "admin")
    :cv-winter (be-value-id :created-visits :name "cv-winter" "admin")
    :cv-summer (be-value-id :created-visits :name "cv-summer" "admin")
    :sv-winter (be-value-id :starts-visits :name "sv-winter" "admin")
    :sv-summer (be-value-id :starts-visits :name "sv-summer" "admin")
    :owner-a (be-value-id :int-owners :name "owner-a" "admin")
    :owner-none (be-value-id :int-owners :name "owner-none" "admin")
    :owner-b (be-value-id :str-owners :name "owner-b" "admin")
    :shift (be-value-id :shifts :label "shift-one" "admin")))

(defun tz-record (id type-key &key (form :view-form))
  "The stored row, read by the backend as admin through FORM — UTC wire
strings for the type's own timestamps, the driver's integers elsewhere."
  (getf (rec id "admin" :type-key type-key :form form) :record))

(defun tz-find-record (records id)
  "The record of RECORDS whose :id is ID, or NIL."
  (find id records :key (lambda (record) (getf record :id)) :test #'equal))

(defun tz-sorted (strings)
  "STRINGS in ascending order, a fresh list; an empty list stays NIL —
u:safe-sort picks its predicate from the first element and signals when
there is none."
  (and strings (u:safe-sort (copy-list strings))))

(defun tz-abort (thunk)
  "Run THUNK; return (code message) when it aborted, NIL when it
returned."
  (handler-case
      (progn (funcall thunk) nil)
    (atr-aborted (e)
      (list (atr-aborted-code e) (atr-aborted-message e)))))

(defun tz-missing-uuid ()
  "A well-formed uuid that is no row."
  "00000000-0000-4000-8000-000000000001")

(defun tz-within (now string &optional (slack 300))
  "T when STRING — a stored UTC wire string — is within SLACK seconds of
NOW, a universal time."
  (let ((at (and (stringp string) (time-string-universal-time string))))
    (and at (<= now at (+ now slack)) t)))

;;; ---------------------------------------------------------------------------
;;; Pure: the conversion core
;;; ---------------------------------------------------------------------------

(in-suite time-zone-pure)

(test tz-pure-outbound-vectors
  "A stored UTC wire string renders at the same instant in the caller's
zone: UTC is the identity (the same string), Pacific keeps 08:00 across
the DST change, Kolkata adds its half hour, London takes BST in July."
  (dolist (vector
           `(("UTC" ,*tz-winter* ,*tz-winter*)
             ("UTC" ,*tz-summer* ,*tz-summer*)
             ("America/Los_Angeles" ,*tz-winter* "2026-01-15T08:00:00")
             ("America/Los_Angeles" ,*tz-summer* "2026-07-15T08:00:00")
             ("Asia/Kolkata" ,*tz-winter* "2026-01-15T21:30:00")
             ("Asia/Kolkata" ,*tz-summer* "2026-07-15T20:30:00")
             ("Europe/London" ,*tz-winter* "2026-01-15T16:00:00")
             ("Europe/London" ,*tz-summer* "2026-07-15T16:00:00")))
    (destructuring-bind (zone utc local) vector
      (is (equal local (time-string-in-zone utc zone)) "~a" zone))))

(test tz-pure-inbound-vectors
  "A wall clock typed in the caller's zone stores as the UTC wire string
of the same instant — the outbound vectors read backwards."
  (dolist (vector
           `(("UTC" ,*tz-winter* ,*tz-winter*)
             ("UTC" ,*tz-summer* ,*tz-summer*)
             ("America/Los_Angeles" "2026-01-15T08:00:00" ,*tz-winter*)
             ("America/Los_Angeles" "2026-07-15T08:00:00" ,*tz-summer*)
             ("Asia/Kolkata" "2026-01-15T21:30:00" ,*tz-winter*)
             ("Asia/Kolkata" "2026-07-15T20:30:00" ,*tz-summer*)
             ("Europe/London" "2026-01-15T16:00:00" ,*tz-winter*)
             ("Europe/London" "2026-07-15T16:00:00" ,*tz-summer*)))
    (destructuring-bind (zone local utc) vector
      (is (equal utc (time-string-from-zone local zone)) "~a" zone))))

(test tz-pure-separators-and-pass-through
  "The T-or-space separator of *timestamp-regex* is honored on input and
normalized to T; nil, :null, non-strings, nonmatching strings and a string
the shape gate admits whose hour is no number pass through unchanged in
both directions; a name no repository holds passes through too. Outbound
UTC returns the very object it was given; inbound UTC parses and formats,
an equal string."
  (is (equal *tz-winter* (time-string-from-zone "2026-01-15 08:00:00"
                        "America/Los_Angeles")))
  (is (equal "2026-01-15T08:00:00"
         (time-string-in-zone "2026-01-15 16:00:00" "America/Los_Angeles")))
  (dolist (value (list nil :null :false 42 "" "not a time"
                    "2026-08-29T15:53" "2026-01-15T2[:00:00"))
    (is (eq value (time-string-in-zone value "America/Los_Angeles"))
      "out ~s" value)
    (is (eq value (time-string-from-zone value "America/Los_Angeles"))
      "in ~s" value))
  (let ((string (copy-seq *tz-winter*)))
    (is (eq string (time-string-in-zone string "UTC")))
    (is (equal string (time-string-from-zone string "UTC"))))
  (is (equal *tz-winter* (time-string-in-zone *tz-winter* "Mars/Olympus")))
  (is (equal *tz-winter* (time-string-from-zone *tz-winter* "Mars/Olympus"))))

(test tz-pure-invalid-calendar-signals-validation-error
  "24:00, 2026-02-30, a month of 00 and a month of 13 match the loose
*timestamp-regex* and today's v-type, yet name no real day. Inbound each
signals validation-error — never local-time::invalid-time-specification,
which every REST handler would answer with a 500. Outbound each is returned
unchanged, the string a UTC caller reads: no zone can render a wall clock
that never happened, and a text column's leftover is not moved to the next
real day."
  (dolist (bad (list "2026-01-15T24:00:00" "2026-02-30T10:00:00"
                 "2026-00-01T00:00:00" "2026-13-01T10:00:00"
                 "2026-04-31T00:00:00"))
    (dolist (zone '("UTC" "America/Los_Angeles"))
      (is-true (timestamp-p bad) "~a passes the shape gate" bad)
      (let ((condition
              (handler-case
                  (progn (time-string-from-zone bad zone) nil)
                (error (e) e))))
        (is-true (typep condition 'validation-error) "~a in ~a" bad zone)
        (is-false (typep condition
                    (find-symbol "INVALID-TIME-SPECIFICATION" :local-time))
          "~a in ~a" bad zone)
        (is-true (search "no such calendar time"
                  (princ-to-string condition)) "~a" bad))
      (is (eq bad (time-string-in-zone bad zone)) "~a in ~a" bad zone))))

(test tz-pure-spring-gap-signals-validation-error
  "A wall clock inside a spring-forward gap exists in no offset:
2026-03-08T02:30:00 in Los Angeles signals validation-error, while the
same wall clock is fine in UTC, and so are the instants on either side of
the gap."
  (let ((condition
          (handler-case
              (progn
                (time-string-from-zone "2026-03-08T02:30:00"
                  "America/Los_Angeles")
                nil)
            (error (e) e))))
    (is-true (typep condition 'validation-error))
    (is-true (search "daylight-saving gap" (princ-to-string condition))))
  (is (equal "2026-03-08T02:30:00"
         (time-string-from-zone "2026-03-08T02:30:00" "UTC")))
  (is (equal "2026-03-08T10:30:00"
         (time-string-from-zone "2026-03-08T03:30:00" "America/Los_Angeles")))
  (is (equal "2026-03-08T09:30:00"
         (time-string-from-zone "2026-03-08T01:30:00" "America/Los_Angeles"))))

(test tz-pure-fold-stores-later-instant
  "In the fall-back fold two instants share a wall clock; the later one
is stored — the instant PostgreSQL's own conversion picks — and both
decode back to the typed wall clock."
  (let ((instant (time-string-from-zone "2026-11-01T01:30:00"
                  "America/Los_Angeles")))
    (is (equal "2026-11-01T09:30:00" instant))
    (is (equal "2026-11-01T01:30:00"
          (time-string-in-zone instant "America/Los_Angeles")))
    ;; the earlier instant is real too, and not the one chosen
    (is (equal "2026-11-01T01:30:00"
          (time-string-in-zone "2026-11-01T08:30:00" "America/Los_Angeles")))))

(test tz-pure-error-names-context
  "A conversion error names type, field, value and zone when the caller
supplies the first two, and the value and zone when it does not."
  (let ((message
          (handler-case
              (time-string-from-zone "2026-02-30T10:00:00"
                "America/Los_Angeles" :type-key :events :field-key :starts-at)
            (validation-error (e) (princ-to-string e)))))
    (dolist (part (list ":events" ":starts-at" "2026-02-30T10:00:00"
                    "America/Los_Angeles"))
      (is-true (tz-contains part message) "~a" part)))
  (let ((message
          (handler-case
              (time-string-from-zone "2026-02-30T10:00:00" "UTC")
            (validation-error (e) (princ-to-string e)))))
    (is-true (search "value 2026-02-30T10:00:00" message))
    (is-false (search "NIL" message))))

(test tz-pure-repository-explicit-directory
  "load-time-zone-repository hands local-time the system tzdata
directory explicitly — /usr/share/zoneinfo/, never the library's
bundled default — through its own seam, and reads once per process: a
second call does not read again."
  (is (equal "/usr/share/zoneinfo/" *zoneinfo-directory*))
  (let ((seen nil)
        ;; a fresh process, or a failed earlier load
        (*time-zone-repository-loaded* nil))
    (th-atr-call-with-stubs
      (list
        (list 'reread-time-zone-repository
          (lambda (directory)
            (push directory seen))))
      (lambda ()
        (is-true (load-time-zone-repository))
        (is-true (load-time-zone-repository))
        (is-true *time-zone-repository-loaded*)))
    (is (equal '("/usr/share/zoneinfo/") seen)))
  ;; what stands loaded in this process is the system's data
  (is-true (probe-file "/usr/share/zoneinfo/America/Los_Angeles"))
  (is-true (time-zone "America/Los_Angeles"))
  (is-true (time-zone "Etc/UTC"))
  (is-true (time-zone "posixrules")))

(test tz-pure-zone-lookup
  "The core resolver: \"UTC\" answers lt:+utc-zone+; a known name its
zone; PST, an offset, an unknown name, nil and blank answer nil and
never signal."
  (is (eq lt:+utc-zone+ (time-zone "UTC")))
  (dolist (name '("America/Los_Angeles" "Asia/Kolkata" "Europe/London"))
    (is-true (time-zone-name-p name) "~a" name))
  (dolist (bad '("PST" "PDT" "-08:00" "+05:30" "america/los_angeles"
                "Mars/Olympus" "" "  " " UTC"))
    (is-false (time-zone bad) "~s" bad))
  (is-false (time-zone nil))
  (is-false (time-zone 42))
  (is-false (time-zone-name-p nil))
  (is-true (utc-zone-name-p "UTC"))
  (is-false (utc-zone-name-p "America/Los_Angeles"))
  (dolist (blank (list nil :null "" " " "  "))
    (is-true (blank-time-zone-p blank) "~s" blank))
  (is-false (blank-time-zone-p "UTC")))

(test tz-pure-empty-repository-answers-nil
  "With an empty name table — what a failed repository load leaves —
local-time signals instead of answering nil; the core resolver catches
that and answers nil, so nothing downstream sees it. UTC still resolves,
because it never reads the table."
  (let ((table (find-symbol "*LOCATION-NAME->TIMEZONE*" :local-time)))
    (is-true table)
    (progv (list table) (list (make-hash-table :test 'equal))
      (signals error (lt:find-timezone-by-location-name "America/Los_Angeles"))
      (is-false (time-zone "America/Los_Angeles"))
      (is-false (time-zone-name-p "Asia/Kolkata"))
      (is (eq lt:+utc-zone+ (time-zone "UTC"))))))

(test tz-pure-integer-cell-formatted
  "A universal-time integer — the driver's shape for a column the wire
did not format — is formatted to the UTC wire string and then rendered;
a wire string is rendered; nil and :null pass through; a list-valued
cell is walked element by element."
  (let ((winter (time-string-universal-time *tz-winter*)))
    (is (equal *tz-winter* (zone-value-out winter "UTC")))
    (is (equal "2026-01-15T08:00:00"
          (zone-value-out winter "America/Los_Angeles")))
    (is (equal "2026-01-15T08:00:00"
          (zone-value-out *tz-winter* "America/Los_Angeles")))
    (is-false (time-string-fields "2026-01-15T2[:00:00"))
    (is (equal '(0 0 16 15 1 2026) (time-string-fields *tz-winter*)))
    (is (equal '("2026-01-15T08:00:00" "2026-07-15T08:00:00" "x" nil)
          (wire-cell (list winter *tz-summer* "x" nil)
            "America/Los_Angeles")))
    (dolist (value (list nil :null :false "x"))
      (is (eq value (zone-value-out value "America/Los_Angeles"))))))

;;; ---------------------------------------------------------------------------
;;; The REST edge, on time-zone-test
;;; ---------------------------------------------------------------------------

(in-suite time-zone-rest)

(test tz-settings-field-compiled
  ":settings :time-zone is a nullable text column defaulting to UTC,
named setting_time_zone, with the help text and the :time-zone
validation, on both explicit forms; the table carries the column with
its default; fe-fields emits the help."
  (let* ((def (u:tree-get *compiled-model* :settings :fields :time-zone))
         (column (catalog-column (db-table-columns "settings")
                    "setting_time_zone")))
    (is (eq :text (getf def :type)))
    (is (equal "UTC" (getf def :default)))
    (is (equal "setting_time_zone" (getf def :name-sql)))
    (is-true (getf def :column))
    (is-false (getf def :not-null))
    (is (equal "IANA name, such as America/Los_Angeles. Blank is UTC."
          (u:tree-get def :ui :help)))
    (is (eq :textbox (u:tree-get def :ui :widget)))
    (is-true (member #'v-time-zone (getf def :validations)))
    (is-true (member :time-zone
                (getf (u:tree-get *compiled-model* :settings :list-form)
                  :fields)))
    (is-true (member :time-zone
                (getf (u:tree-get *compiled-model* :settings :add-form)
                  :fields)))
    (is (equal "setting_time_zone" (getf def :name-sql)))
    (is-true column)
    (is (string-equal "text" (getf column :data-type)))
    (is (string-equal "YES" (getf column :is-nullable)))
    (is-true (search "UTC" (getf column :column-default)))
    (is (equal "IANA name, such as America/Los_Angeles. Blank is UTC."
          (u:tree-get (fe-fields :settings "admin") :update-form :time-zone
            :help)))
    ;; the hook is a registry entry of the validation kind
    (is (eq :validation (hook-entry-kind (get-hook :time-zone))))))

(test tz-user-time-zone-reads-the-setting
  "user-time-zone is the stored name, and UTC for a nil user, a user
with no row, a blank setting and the default; a blank or unknown
setting written by hand SQL reads as UTC, an unknown one logging once
per name."
  (is (equal "America/Los_Angeles" (user-time-zone "tz-pacific")))
  (is (equal "Asia/Kolkata" (user-time-zone "tz-kolkata")))
  (is (equal "UTC" (user-time-zone "tz-utc")))
  (is (equal "UTC" (user-time-zone nil)))
  (is (equal "UTC" (user-time-zone "tz-no-such-user")))
  (is (equal "UTC" (user-time-zone "admin")))
  ;; blank, stored by hand SQL
  (query "update settings set setting_time_zone = '  ' where setting_user = (select id from users where user_name = 'tz-london')")
  (is (equal "UTC" (user-time-zone "tz-london")))
  (tz-set-zone "tz-london" "Europe/London")
  (is (equal "Europe/London" (user-time-zone "tz-london")))
  ;; unknown, stored by hand SQL: UTC, and one warning for two reads
  (let ((log
          (ia-debug-log
            (lambda ()
              (query "update settings set setting_time_zone = 'Mars/Olympus' where setting_user = (select id from users where user_name = 'tz-kolkata')")
              (is (equal "UTC" (user-time-zone "tz-kolkata")))
              (is (equal "UTC" (user-time-zone "tz-kolkata")))))))
    (is (= 1 (tz-log-count "unknown stored time zone" log))))
  (tz-set-zone "tz-kolkata" "Asia/Kolkata")
  (is (equal "Asia/Kolkata" (user-time-zone "tz-kolkata"))))

(test tz-v-time-zone
  "The :time-zone validation passes nil, :null, blank, UTC and known
names, and returns the error string for PST, an offset, an unknown name
and a non-string."
  (dolist (good (list nil :null "" "  " "UTC" "America/Los_Angeles"
                  "Asia/Kolkata" "Etc/UTC"))
    (is-false (v-time-zone :settings :time-zone good "admin") "~s" good))
  (dolist (bad (list "PST" "-08:00" "Mars/Olympus" "utc" 42))
    (let ((error (v-time-zone :settings :time-zone bad "admin")))
      (is-true (search "known IANA time zone" error) "~s" bad)
      (is-true (search "setting time-zone" error) "~s" bad)))
  ;; through the write path: an unknown zone is a validation error
  (let ((id (be-value-id :settings :user "tz-utc" "admin")))
    (signals validation-error
      (be-update :settings id '(:time-zone "PST") "admin"))
    (signals validation-error
      (be-update :settings id '(:time-zone "-08:00") "admin"))
    (be-update :settings id '(:time-zone "") "admin")
    (is (equal "UTC" (user-time-zone "tz-utc")))))

(test tz-rest-empty-repository-reads-utc
  "With an empty name table, as after a failed repository load: the
caller's zone is UTC, the validation fails a real name with its error
string, and blank and UTC still pass."
  (let ((table (find-symbol "*LOCATION-NAME->TIMEZONE*" :local-time)))
    (progv (list table) (list (make-hash-table :test 'equal))
      (is (equal "UTC" (user-time-zone "tz-pacific")))
      (is-true (search "known IANA time zone"
                (v-time-zone :settings :time-zone "America/Los_Angeles"
                  "admin")))
      (is-false (v-time-zone :settings :time-zone "UTC" "admin"))
      (is-false (v-time-zone :settings :time-zone "" "admin"))
      ;; and the edge still answers, in UTC
      (let ((result (tz-call (th-atr-rest-list :type "events"
                            :token "tz-token-pacific"))))
        (is-true (consp (getf result :records)))))))

(test tz-wire-record-hand-built
  "wire-record on a hand-built record: on a list field, integers are
formatted then converted and strings converted, an empty list stays nil
and renders [], and a nil scalar still becomes :null. Keys that are not
model fields pass through; the UTC zone leaves wire strings as they
are."
  (let* ((winter (time-string-universal-time *tz-winter*))
         (summer (time-string-universal-time *tz-summer*))
         (record (list :id "abc" :name "owner-a"
                       :slots (list winter summer *tz-winter* "x" nil)
                       :slots-id "not-a-field"))
         (pacific (wire-record :int-owners record
                    :zone "America/Los_Angeles"))
         (utc (wire-record :int-owners record :zone "UTC")))
    (is (equal '("2026-01-15T08:00:00" "2026-07-15T08:00:00"
                 "2026-01-15T08:00:00" "x" nil)
          (getf pacific :slots)))
    (is (equal "abc" (getf pacific :id)))
    (is (equal "not-a-field" (getf pacific :slots-id)))
    (is (equal '("2026-01-15T16:00:00" "2026-07-15T15:00:00"
                 "2026-01-15T16:00:00" "x" nil)
          (getf utc :slots)))
    ;; an empty list stays nil and renders []
    (is (null (getf (wire-record :int-owners '(:id "a" :slots nil)
                      :zone "America/Los_Angeles")
                    :slots)))
    (is-true (search "\"slots\":[]"
              (plist-to-json (wire-record :int-owners '(:id "a" :slots nil)
                            :zone "America/Los_Angeles"))))
    ;; a nil scalar still becomes :null
    (is (eq :null (getf (wire-record :events '(:id "a" :starts-at nil)
                        :zone "America/Los_Angeles")
                      :starts-at)))
    ;; the string shape on the second owner
    (is (equal '("2026-01-15T08:00:00" "2026-07-15T08:00:00")
          (getf (wire-record :str-owners
                    '(:id "b" :slots ("2026-01-15T16:00:00"
                                     "2026-07-15T15:00:00"))
                    :zone "America/Los_Angeles")
                :slots)))
    ;; the default caller: byte-identical strings
    (is (equal *tz-winter*
          (getf (wire-record :events '(:id "a" :starts-at "2026-01-15T16:00:00"))
                :starts-at)))
    (is (eq :null (wire-field-value :events :starts-at nil)))))

(test tz-rest-list-converts-records
  "/api/list renders every timestamp cell in the caller's zone: Pacific
keeps 08:00 across the DST change, Kolkata adds five and a half hours,
London takes BST only in July, and the UTC caller reads the stored
strings."
  (let ((ids (tz-ids)))
    (dolist (vector
             `(("tz-token-pacific" "2026-01-15T08:00:00" "2026-07-15T08:00:00"
                "2026-01-15T09:00:00" "2026-03-01T04:00:00")
               ("tz-token-kolkata" "2026-01-15T21:30:00" "2026-07-15T20:30:00"
                "2026-01-15T22:30:00" "2026-03-01T17:30:00")
               ("tz-token-london" "2026-01-15T16:00:00" "2026-07-15T16:00:00"
                "2026-01-15T17:00:00" "2026-03-01T12:00:00")
               ("tz-token-utc" ,*tz-winter* ,*tz-summer* "2026-01-15T17:00:00"
                ,*tz-midday*)))
      (destructuring-bind (token winter summer ends noon) vector
        (let ((records (getf (tz-call (th-atr-rest-list :type "events"
                                      :token token))
                            :records)))
          (is (= 3 (length records)) "~a" token)
          (let ((row (tz-find-record records (getf ids :winter))))
            (is (equal winter (getf row :starts-at)) "~a" token)
            (is (equal ends (getf row :ends-at)) "~a" token))
          (is (equal summer
                (getf (tz-find-record records (getf ids :summer)) :starts-at))
            "~a" token)
          (is (equal noon
                (getf (tz-find-record records (getf ids :noon)) :starts-at))
            "~a" token)
          ;; the injected timestamps ride the list form and convert too
          (dolist (row records)
            (let ((stored (getf (tz-record (getf row :id) :events)
                               :created-at)))
              (is (equal (time-string-in-zone stored (user-time-zone
                                                      (cdr (assoc token *tz-tokens*
                                                             :test #'equal))))
                    (getf row :created-at))
                "~a" token))))))))

(test tz-rest-palettes-with-zero-records
  "A timestamp palette converts with no records beside it, on a /api/list
envelope (:type-key) and a /api/item envelope (:type), while a text
target palette and a static :ui :options palette are the same values for a
zoned caller and the UTC one, and the synthetic :roles palette is each
caller's own selectable-roles list, untouched by the conversion."
  (tz-call
    (let* ((none "[[\"starts-visits\",\"name\",\"eq\",\"no-such-visit\"]]")
           (pacific (th-atr-rest-list :type "starts-visits" :filters none
                     :token "tz-token-pacific"))
           (utc (th-atr-rest-list :type "starts-visits" :filters none
                  :token "tz-token-utc")))
      (is (null (getf pacific :records)))
      (is (equal 0 (getf pacific :total)))
      (is (equal '("2026-01-15T08:00:00" "2026-03-01T04:00:00"
                   "2026-07-15T08:00:00")
            (tz-sorted (getf (getf pacific :allowed-values) :event))))
      (is (equal '("2026-01-15T16:00:00" "2026-03-01T12:00:00"
                   "2026-07-15T15:00:00")
            (tz-sorted (getf (getf utc :allowed-values) :event)))))
    ;; the :item envelope with no record: its palette converts alone. A
    ;; row the caller cannot read comes back as no envelope at all, so
    ;; the nil-record envelope is handed to the real handler the way
    ;; the backend shapes it: rec stubbed to answer it.
    (let ((palettes (allowed-values :starts-visits "tz-pacific")))
      (dolist (caller `(("tz-token-pacific" "2026-01-15T08:00:00"
                         "2026-03-01T04:00:00" "2026-07-15T08:00:00")
                        ("tz-token-utc" ,*tz-winter* ,*tz-midday*
                         ,*tz-summer*)))
        (destructuring-bind (token &rest expected) caller
          (let ((result
                  (th-atr-call-with-stubs
                    (list
                      (list 'rec
                        (lambda (&rest args)
                          (declare (ignore args))
                          (values
                            (list :type :starts-visits :record nil
                              :allowed-values palettes)
                            nil))))
                    (lambda ()
                      (th-atr-rest-item :type "starts-visits"
                        :id (tz-missing-uuid) :token token)))))
            (is-false (getf result :record))
            (is (equal expected
                  (tz-sorted (getf (getf result :allowed-values) :event)))
              "~a" token)))))

    ;; the controls, on a type with no record matching the filter: a
    ;; text target palette and a static :ui :options palette are the
    ;; same values for both callers
    (let* ((none "[[\"created-visits\",\"name\",\"eq\",\"no-such-visit\"]]")
           (pacific (getf (th-atr-rest-list :type "created-visits"
                         :filters none :token "tz-token-pacific")
                         :allowed-values))
           (utc (getf (th-atr-rest-list :type "created-visits"
                      :filters none :token "tz-token-utc")
                      :allowed-values)))
      (is (equal '("here") (getf pacific :place)))
      (is (equal '("first" "again") (getf pacific :kind)))
      (is (equal (getf utc :place) (getf pacific :place)))
      (is (equal (getf utc :kind) (getf pacific :kind)))
      ;; the synthetic :roles palette is the backend's own list of the
      ;; roles each caller may assign — each viewer's, never converted
      (is (equal (tz-sorted (selectable-roles :created-visits "tz-pacific"))
            (tz-sorted (getf pacific :roles))))
      (is (equal (tz-sorted (selectable-roles :created-visits "tz-utc"))
            (tz-sorted (getf utc :roles))))
      (is-true (member "tz-viewers" (getf pacific :roles) :test #'equal))
      ;; and the timestamp palette of that envelope converts
      (is-false (equal (getf utc :event) (getf pacific :event)))
      (dolist (value (getf pacific :event))
        (is-true (stringp value))))))

(test tz-rest-item-converts-record-and-palette
  "/api/item renders the record in the caller's zone and converts the
palettes of its own envelope; the UTC caller reads the stored strings."
  (let ((ids (tz-ids)))
    (tz-call
      (let* ((pacific (getf (th-atr-rest-item :type "events"
                            :id (getf ids :winter)
                            :token "tz-token-pacific")
                           :record))
             (utc (getf (th-atr-rest-item :type "events"
                        :id (getf ids :winter) :token "tz-token-utc")
                       :record)))
        (is (equal "2026-01-15T08:00:00" (getf pacific :starts-at)))
        (is (equal "2026-01-15T09:00:00" (getf pacific :ends-at)))
        (is (equal *tz-winter* (getf utc :starts-at)))
        (is (equal "2026-01-15T17:00:00" (getf utc :ends-at)))
        (is (equal (getf ids :winter) (getf pacific :id)))
        (is (equal (getf pacific :name) (getf utc :name))))
      (let* ((pacific (th-atr-rest-item :type "created-visits"
                       :id (getf ids :cv-winter) :token "tz-token-pacific"))
             (utc (th-atr-rest-item :type "created-visits"
                    :id (getf ids :cv-winter) :token "tz-token-utc")))
        (is-false (equal (getf (getf pacific :allowed-values) :event)
                   (getf (getf utc :allowed-values) :event)))
        (is (equal (getf (getf pacific :allowed-values) :place)
          (getf (getf utc :allowed-values) :place)))))))

(test tz-rest-value-and-column
  "/api/value returns one cell and /api/column its :values, each in the
caller's zone; a NULL cell passes through as it always did."
  (let ((ids (tz-ids)))
    (tz-call
      (is (equal "2026-01-15T08:00:00"
            (th-atr-rest-value :type "events" :id (getf ids :winter)
              :field "starts-at" :form "list-form"
              :token "tz-token-pacific")))
      (is (equal *tz-winter*
            (th-atr-rest-value :type "events" :id (getf ids :winter)
              :field "starts-at" :form "list-form" :token "tz-token-utc")))
      (is (equal "2026-03-01T17:30:00"
            (th-atr-rest-value :type "events" :id (getf ids :noon)
              :field "starts-at" :form "list-form"
              :token "tz-token-kolkata")))
      (dolist (caller `(("tz-token-pacific"
                         "2026-01-15T08:00:00" "2026-03-01T04:00:00"
                         "2026-07-15T08:00:00")
                        ("tz-token-utc" ,*tz-winter* ,*tz-midday*
                         ,*tz-summer*)))
        (destructuring-bind (token &rest expected) caller
          (let ((values (getf (th-atr-rest-column :type "events"
                               :field "starts-at" :token token)
                             :values)))
            (is (equal expected (tz-sorted values)) "~a" token)
            (is-true (every #'stringp values))))))))

(test tz-rest-target-cells-beside-their-palette
  "For each timestamp-display :target field — one whose cell reaches
the wire as a UTC string, one as a universal-time integer — the /api/list
cell, the /api/item cell, /api/value and every /api/column :values cell
equal that target row's converted palette entry, for a zoned caller and
the UTC one: a zoned caller receives neither an integer nor a UTC
string, the UTC caller the UTC wire string from each. The <field>-id
sibling stays a UUID."
  (let ((ids (tz-ids)))
    (tz-call
      (dolist (spec '((:created-visits "cv-winter" stringp nil)
                      (:starts-visits "sv-winter" integerp
                        "2026-01-15T08:00:00")))
        (destructuring-bind (type-key visit-name shape zoned) spec
          (let ((id (be-value-id type-key :name visit-name "admin"))
                (type (tz-type type-key))
                (utc-cell nil)
                (zoned-cell nil))
            ;; the two shapes are real on this fixture: the backend holds
            ;; a UTC wire string here, the driver's integer there
            (let ((stored (be-val id :event "admin" :type-key type-key
                          :form :list-form)))
              (is-true (funcall shape stored) "~a" type-key)
              (is (equal *tz-winter*
                    (if (stringp stored) stored
                      (dt:timestamp-string :universal-time stored)))
                "~a" type-key))
            (dolist (caller '("tz-token-utc" "tz-token-pacific"))
              (let* ((list (getf (th-atr-rest-list :type type
                               :token caller)
                               :records))
                     (item (getf (th-atr-rest-item :type type
                                  :id id :token caller)
                                :record))
                     (cell (getf (tz-find-record list id) :event))
                     (value (th-atr-rest-value :type type :id id
                              :field "event" :form "list-form"
                              :token caller))
                     (column (getf (th-atr-rest-column :type type
                                   :field "event" :token caller)
                                  :values))
                     (palette (getf
                                (getf (th-atr-rest-list :type type
                                        :token caller)
                                  :allowed-values)
                                :event)))
                (is (= 3 (length palette)) "~a ~a" type-key caller)
                (dolist (v (list cell (getf item :event) value))
                  (is-true (stringp v) "~a ~a" type-key caller)
                  (is-true (member v palette :test #'equal)
                    "~a ~a" type-key caller))
                (is (= 2 (length column)))
                (dolist (v column)
                  (is-true (member v palette :test #'equal)
                    "~a ~a" type-key caller)
                  (is-false (integerp v)))
                ;; the permalink sibling is untouched
                (is (equal (getf ids :winter)
                  (getf (tz-find-record list id) :event-id))
                  "~a ~a" type-key caller)
                (is (equal (getf ids :winter) (getf item :event-id))
                  "~a ~a" type-key caller)
                (if (equal caller "tz-token-utc")
                  (setf utc-cell cell)
                  (setf zoned-cell cell))))
            ;; the UTC caller reads the stored string; the zoned caller
            ;; another spelling of the same instant
            (is (equal *tz-winter* utc-cell) "~a" type-key)
            (is-false (equal utc-cell zoned-cell) "~a" type-key)
            (when zoned
              (is (equal zoned zoned-cell) "~a" type-key))))))))

;;; ---------------------------------------------------------------------------
;;; Join-table lists: cells beside their palette, insert, and the one
;;; update round trip that holds
;;; ---------------------------------------------------------------------------

(test tz-rest-join-list-cells-beside-their-palette
  "For each :join-table list — one whose elements reach the wire as
universal-time integers, one as UTC wire strings — the backend shapes are
asserted first; then each element of the /api/list cell, of the /api/item
cell, of /api/value and of each /api/column :values cell equals a converted
palette entry, for a zoned caller and the UTC one: a zoned caller receives
neither an integer nor a UTC string inside a list, the UTC caller the stored
strings. An empty list stays empty and renders []."
  (tz-call
    (dolist (spec '((:int-owners "owner-a" "owner-none" integerp)
                    (:str-owners "owner-b" nil stringp)))
      (destructuring-bind (type-key owner-name empty-name shape) spec
        (let* ((type (tz-type type-key))
               (owner-id (be-value-id type-key :name owner-name "admin"))
               (stored (be-val owner-id :slots "admin" :type-key type-key
                          :form :list-form)))
          ;; the backend's element shape: the driver's integer on one
          ;; list, a UTC wire string on the other
          (is (= 2 (length stored)) "~a" type-key)
          (dolist (element stored)
            (is-true (funcall shape element) "~a: ~s" type-key element))
          (is (equal (tz-sorted (list *tz-winter* *tz-summer*))
                (tz-sorted
                  (mapcar
                    (lambda (element)
                      (if (stringp element) element
                        (dt:timestamp-string :universal-time element)))
                    stored))))
          (dolist (caller `(("tz-token-pacific" "2026-01-15T08:00:00"
                             "2026-07-15T08:00:00")
                            ("tz-token-utc" ,*tz-winter* ,*tz-summer*)))
            (destructuring-bind (token winter summer) caller
              (let* ((list-result (th-atr-rest-list :type type
                                :token token))
                     (records (getf list-result :records))
                     (cell (getf (tz-find-record records owner-id)
                            :slots))
                     (item (getf (th-atr-rest-item :type type
                                  :id owner-id :token token)
                                :record))
                     (value (th-atr-rest-value :type type :id owner-id
                               :field "slots" :form "list-form"
                               :token token))
                     (column (getf (th-atr-rest-column :type type
                                    :field "slots" :token token)
                                   :values))
                     (palette (getf (getf list-result :allowed-values)
                                :slots))
                     (expected (tz-sorted (list winter summer))))
                ;; the palette is the same set, in the caller's zone
                (is (= 2 (length palette)) "~a ~a" type-key token)
                (dolist (cells (list cell (getf item :slots) value))
                  (is (= 2 (length cells)) "~a ~a" type-key token)
                  (is (equal expected (tz-sorted cells))
                    "~a ~a" type-key token)
                  (dolist (element cells)
                    (is-true (stringp element) "~a ~a" type-key token)
                    (is-false (integerp element) "~a ~a" type-key token)
                    (is-true (member element palette :test #'equal)
                      "~a ~a" type-key token)))
                ;; /api/column: one walked cell per row, an empty one
                ;; still nil
                (is (= (length records) (length column))
                  "~a ~a" type-key token)
                (let ((held (remove nil column)))
                  (is (= 1 (length held)) "~a ~a" type-key token)
                  (dolist (element (first held))
                    (is-true (member element palette :test #'equal)
                      "~a ~a" type-key token)
                    (is-false (integerp element)
                      "~a ~a" type-key token))))))
          (when empty-name
            ;; an empty list renders []; no UTC string rides the wire
            ;; for a zoned caller
            (let ((empty-id (be-value-id type-key :name empty-name "admin"))
                  (json (th-atr-rest-list :type type
                          :token "tz-token-pacific" :render-json t)))
              (is (= 1 (tz-count-text "\"slots\":[]" json)))
              (is (null (th-atr-rest-value :type type :id empty-id
                         :field "slots" :form "list-form"
                         :token "tz-token-pacific")))
              (is-true (search "\"2026-01-15T08:00:00\"" json))
              (is-false (search *tz-winter* json)))))))))

(test tz-rest-join-list-insert-round-trip
  "A :join-table list posted on its owner's insert, typed in the caller's
zone, saves and re-reads converted in both element shapes: each posted
string is resolved through the related type's identity field to the row its
UTC spelling names, so the stored join rows are the rows a UTC caller's
spelling attaches. An empty list attaches nothing. Posted unconverted, the
same strings are no values the backend knows — the control, straight to
be-insert."
  (tz-call
    (dolist (spec '(:int-owners :str-owners))
      (let ((type (tz-type spec))
            (scratch (format nil "tz-scratch-~a" spec)))
        (let ((id (getf (th-atr-rest-insert
                        :token "tz-token-pacific"
                        :tree (tz-post
                                (format nil
                                  "{\"type\":\"~a\",\"data\":{\"name\":\"~a\",\"slots\":[\"2026-01-15T08:00:00\",\"2026-07-15T08:00:00\",\"2026-01-15T08:00:00\"]},\"roles\":[\"tz-writers\"]}"
                                  type scratch)))
                        :id)))
          (unwind-protect
              (progn
                (is-true (uuid-p id) "~a" spec)
                ;; stored: the two rows the UTC spelling names (a
                ;; repeated element attaches once), in each shape
                (let ((stored (be-val id :slots "admin" :type-key spec
                               :form :list-form)))
                  (is (= 2 (length stored)) "~a" spec)
                  (is (equal (tz-sorted (list *tz-winter* *tz-summer*))
                    (tz-sorted
                      (mapcar
                        (lambda (element)
                          (if (stringp element) element
                            (dt:timestamp-string :universal-time
                              element)))
                        stored)))))
                ;; and re-read converted, by the typist and by UTC
                (is (equal '("2026-01-15T08:00:00" "2026-07-15T08:00:00")
                      (tz-sorted
                        (getf (getf (th-atr-rest-item :type type :id id
                                     :token "tz-token-pacific")
                                   :record)
                          :slots)))
                  "~a" spec)
                (is (equal (tz-sorted (list *tz-winter* *tz-summer*))
                      (tz-sorted
                        (getf (getf (th-atr-rest-item :type type :id id
                                     :token "tz-token-utc")
                                   :record)
                          :slots)))
                  "~a" spec))
            (when (uuid-p id) (be-delete spec id "admin"))))
      ;; an empty list attaches nothing, in either shape
      (let ((id (getf (th-atr-rest-insert :token "tz-token-pacific"
                      :tree (tz-post
                              (format nil
                                "{\"type\":\"~a\",\"data\":{\"name\":\"~a\",\"slots\":[]}}"
                                type (format nil "tz-empty-~a" spec))))
                      :id)))
        (unwind-protect
            (progn
              (is-true (uuid-p id) "~a" spec)
              (is (null (be-val id :slots "admin" :type-key spec
                          :form :list-form))))
          (when (uuid-p id) (be-delete spec id "admin"))))
      ;; the control
      (let ((condition
              (handler-case
                  (progn
                    (be-insert spec
                      (list :name "tz-unconverted"
                        :slots '("2026-01-15T08:00:00"))
                      "admin")
                    nil)
                (error (e) e))))
        (is-true (typep condition 'validation-error) "~a" spec)
        (is-false (be-value-id spec :name "tz-unconverted" "admin")))))))

(test tz-rest-join-list-update-round-trip-string-shape
  "The string shape's update round trip: a Pacific caller posts the list
back on its owner's update, typed as it read it, and the list saves and
re-reads converted — one element, then the two again. The integer shape's
update is not asserted: once that list holds an element its owner row
cannot be updated, because be-update diffs the posted strings against the
record's integers — before and after this item alike."
  (let ((owner-b (getf (tz-ids) :owner-b)))
    (tz-call
      (flet ((slots (token)
               (tz-sorted
                 (getf (getf (th-atr-rest-item :type "str-owners"
                              :id owner-b :token token)
                        :record)
                   :slots)))
             (post (elements)
               (th-atr-rest-update
                 :token "tz-token-pacific"
                 :tree
                 (tz-post
                   (format nil
                     "{\"type\":\"str-owners\",\"filters\":\"~a\",\"data\":{\"slots\":~a}}"
                     owner-b elements)))))
        (unwind-protect
            (progn
              (is (equal owner-b (post "[\"2026-07-15T08:00:00\"]")))
              (is (equal '("2026-07-15T08:00:00") (slots "tz-token-pacific")))
              (is (equal '("2026-07-15T15:00:00") (slots "tz-token-utc")))
              (let ((stored (be-val owner-b :slots "admin" :type-key :str-owners
                            :form :list-form)))
                (is (equal '("2026-07-15T15:00:00") stored))
                (is-true (every #'stringp stored))))
          ;; the fixture back: both elements, whichever way the test went
          (be-update :str-owners owner-b
            `(:slots (,*tz-winter* ,*tz-summer*)) "admin"))))))

;;; ---------------------------------------------------------------------------
;;; Writes: insert, update, clear
;;; ---------------------------------------------------------------------------

(test tz-rest-insert-update-clear
  "A wall clock typed by a zoned caller on /api/insert stores as the UTC wire
string of its instant and reads back converted for the typist and stored for
a UTC caller; /api/update takes the same input, in either separator; a JSON
null clears the column, and the clear reads as JSON null for the zoned caller
as it does for a UTC one."
  (tz-call
    (let ((id (getf (th-atr-rest-insert
                    :token "tz-token-pacific"
                    :tree (tz-post
                            "{\"type\":\"events\",\"data\":{\"name\":\"tz-pacific-event\",\"starts-at\":\"2026-01-15T08:00:00\",\"ends-at\":\"2026-07-15T08:00:00\"},\"roles\":[\"tz-writers\"]}"))
                    :id)))
      (unwind-protect
          (progn
            (is-true (uuid-p id))
            (let ((record (tz-record id :events)))
              (is (equal *tz-winter* (getf record :starts-at)))
              (is (equal *tz-summer* (getf record :ends-at))))
            (is (equal "2026-01-15T08:00:00"
                  (th-atr-rest-value :type "events" :id id
                    :field "starts-at" :form "list-form"
                    :token "tz-token-pacific")))
            (is (equal *tz-winter*
                  (th-atr-rest-value :type "events" :id id
                    :field "starts-at" :form "list-form"
                    :token "tz-token-utc")))
            ;; the space separator of *timestamp-regex*, normalized to T
            (is (equal id
                  (th-atr-rest-update :token "tz-token-pacific"
                    :tree (list :type "events" :filters id
                            :data (list :starts-at "2026-07-15 08:00:00")))))
            (is (equal *tz-summer* (getf (tz-record id :events) :starts-at)))
            (is (equal "2026-07-15T08:00:00"
                  (getf (getf (th-atr-rest-item :type "events" :id id
                               :token "tz-token-pacific")
                        :record)
                    :starts-at)))
            ;; clear to NULL
            (is (equal id
                  (th-atr-rest-update :token "tz-token-pacific"
                    :tree (tz-post
                            (format nil
                              "{\"type\":\"events\",\"filters\":\"~a\",\"data\":{\"starts-at\":null}}"
                              id)))))
            (is-false (value-or-nil (getf (tz-record id :events) :starts-at)))
            (dolist (token '("tz-token-pacific" "tz-token-utc"))
              (is (eq :null
                    (th-atr-rest-value :type "events" :id id
                      :field "starts-at" :form "list-form"
                      :token token))
                "~a" token)))
        (when (uuid-p id) (be-delete :events id "admin"))))))

(test tz-rest-one-instant-every-zone
  "What one caller types is read by every other at its own wall clock of the
same instant: a Kolkata caller's 21:30 stores as the winter instant and
reads 08:00 in Los Angeles, 16:00 in London and 16:00 for UTC."
  (tz-call
    (let ((id (getf (th-atr-rest-insert
                    :token "tz-token-kolkata"
                    :tree (tz-post
                            "{\"type\":\"events\",\"data\":{\"name\":\"tz-kolkata-event\",\"starts-at\":\"2026-01-15T21:30:00\"},\"roles\":[\"tz-writers\"]}"))
                    :id)))
      (unwind-protect
          (progn
            (is-true (uuid-p id))
            (is (equal *tz-winter* (getf (tz-record id :events) :starts-at)))
            (dolist (vector `(("tz-token-kolkata" "2026-01-15T21:30:00")
                              ("tz-token-pacific" "2026-01-15T08:00:00")
                              ("tz-token-london" "2026-01-15T16:00:00")
                              ("tz-token-utc" ,*tz-winter*)))
              (destructuring-bind (token expected) vector
                (is (equal expected
                      (th-atr-rest-value :type "events" :id id
                        :field "starts-at" :form "list-form"
                        :token token))
                  "~a" token))))
        (when (uuid-p id) (be-delete :events id "admin"))))))

(test tz-rest-unrelated-update-moves-no-timestamp
  "A Pacific caller updating only :name moves no typed or server-stamped
timestamp by the caller's offset: starts-at and created-at stay where they
were, because the backend never sees the caller's zone. The timestamps the
update path makes afresh are now, in UTC, not seven or eight hours off:
updated-at, and posted-at — a :default :now field the update form does not
carry, so every update falls back to its default and re-stamps it, before
and after this item alike. The row's name is put back after, whichever way
the test went."
  (let* ((ids (tz-ids))
         (id (getf ids :summer))
         (now (get-universal-time))
         (before (tz-record id :events)))
    (unwind-protect
        (progn
          (tz-call
            (is (equal id
                  (th-atr-rest-update :token "tz-token-pacific"
                    :tree (tz-post
                            (format nil
                              "{\"type\":\"events\",\"filters\":\"~a\",\"data\":{\"name\":\"tz-summer-renamed\"}}"
                              id))))))
          (let ((after (tz-record id :events)))
            (is (equal "tz-summer-renamed" (getf after :name)))
            (dolist (key '(:starts-at :created-at))
              (is (equal (getf before key) (getf after key)) "~a" key))
            (dolist (key '(:posted-at :updated-at))
              (is-true (tz-within now (getf after key))
                "~a: ~s" key (getf after key)))))
      ;; the fixture back, whichever way the test went
      (be-update :events id '(:name "tz-summer") "admin"))))

;;; ---------------------------------------------------------------------------
;;; Filters: GET query strings and POST bodies
;;; ---------------------------------------------------------------------------

(test tz-rest-get-filters
  "GET filters are converted after parse-filters, on their tuple's own type
key: :eq, :gte, :lt, :ne and :in operands typed in the caller's zone match
the rows whose stored UTC they name, on /api/list, /api/id and /api/column.
The same digits are another instant for a zoned caller and the stored value
for a UTC one."
  (let ((ids (tz-ids)))
    (tz-call
      (flet ((names (token filters)
               (tz-sorted
                 (mapcar (lambda (record) (getf record :name))
                   (getf (th-atr-rest-list :type "events"
                            :filters filters :token token)
                         :records)))))
        (is (equal '("tz-winter")
              (names "tz-token-pacific"
                (tz-json-filters '(:events :starts-at :eq
                                   "2026-01-15T08:00:00")))))
        (is (equal '("tz-noon" "tz-summer")
              (names "tz-token-pacific"
                (tz-json-filters '(:events :starts-at :gte
                                   "2026-03-01T04:00:00")))))
        (is (equal '("tz-noon" "tz-summer")
              (names "tz-token-pacific"
                (tz-json-filters '(:events :starts-at :ne
                                   "2026-01-15T08:00:00")))))
        (is (equal '("tz-noon" "tz-summer" "tz-winter")
              (names "tz-token-kolkata"
                (tz-json-filters '(:events :starts-at :lt
                                   "2026-07-15T20:30:01")))))
        (is (equal '("tz-summer" "tz-winter")
              (names "tz-token-pacific"
                (tz-json-filters '(:events :starts-at :in
                                   ("2026-01-15T08:00:00"
                                    "2026-07-15T08:00:00"))))))
        ;; the same digits, read as UTC: midnight UTC, no row
        (is (null (names "tz-token-pacific"
                    (tz-json-filters '(:events :starts-at :eq
                                       "2026-01-15T16:00:00")))))
        ;; and the stored value for a UTC caller
        (is (equal '("tz-winter")
              (names "tz-token-utc"
                (tz-json-filters `(:events :starts-at :eq ,*tz-winter*)))))
        ;; /api/id and /api/column take the same converted tuples
        (is (equal (getf ids :winter)
              (th-atr-rest-id :type "events"
                :filters (tz-json-filters '(:events :starts-at :eq
                                            "2026-01-15T08:00:00"))
                :token "tz-token-pacific")))
        (is (null (th-atr-rest-id :type "events"
                  :filters (tz-json-filters '(:events :starts-at :eq
                                              "2026-01-15T16:00:00"))
                  :token "tz-token-pacific")))
        (is (equal '("tz-noon" "tz-summer")
              (tz-sorted
                (getf (th-atr-rest-column :type "events" :field "name"
                         :filters (tz-json-filters '(:events :starts-at :gte
                                                     "2026-03-01T04:00:00"))
                         :token "tz-token-pacific")
                     :values))))))))

(test tz-rest-post-body-filters
  "POST-body filters convert too: on /api/update they arrive from the body's
JSON as keywordized tuples; on /api/delete, whose body carries the filter
list as a JSON string, parse-filters produces them and the one filters
binding feeds the prefetch and be-delete alike. A timestamp operand typed in
the caller's zone selects the row its stored UTC names; the same digits read
as UTC select nothing, so an update built on them changes nothing and a
delete matches no row."
  (let ((ids (tz-ids)))
    (tz-call
      (unwind-protect
          (progn
            ;; /api/update, a tuple from the body's JSON
            (is (equal (getf ids :winter)
                  (th-atr-rest-update
                    :token "tz-token-pacific"
                    :tree (tz-post
                            "{\"type\":\"events\",\"filters\":[[\"events\",\"starts-at\",\"eq\",\"2026-01-15T08:00:00\"]],\"data\":{\"name\":\"tz-winter-renamed\"}}"))))
            (is (equal "tz-winter-renamed"
                  (getf (tz-record (getf ids :winter) :events) :name)))
            (is (equal *tz-winter*
                  (getf (tz-record (getf ids :winter) :events) :starts-at)))
            ;; the UTC digits, read in Pacific: no row, the backend's
            ;; own no-match (a 400 that is no conversion error)
            (destructuring-bind (code message)
                (or (tz-abort
                      (lambda ()
                        (th-atr-rest-update
                          :token "tz-token-pacific"
                          :tree (tz-post
                                  "{\"type\":\"events\",\"filters\":[[\"events\",\"starts-at\",\"in\",[\"2026-01-15T16:00:00\"]]],\"data\":{\"name\":\"tz-nobody\"}}"))))
                  (list nil nil))
              (is (equal 400 code))
              (is-false (tz-contains "not a valid time" message)))
            (is (equal "tz-winter-renamed"
                  (getf (tz-record (getf ids :winter) :events) :name))))
        ;; the fixture back, whichever way the test went
        (be-update :events (getf ids :winter) '(:name "tz-winter") "admin"))
      ;; /api/delete: the filter list rides the body as a JSON string
      (let ((id (getf (th-atr-rest-insert
                      :token "tz-token-pacific"
                      :tree (tz-post
                              "{\"type\":\"events\",\"data\":{\"name\":\"tz-scratch\",\"starts-at\":\"2026-04-01T08:00:00\"},\"roles\":[\"tz-writers\"]}"))
                      :id)))
        (unwind-protect
            (progn
              (is-true (uuid-p id))
              (is (equal "2026-04-01T15:00:00"
                    (getf (tz-record id :events) :starts-at)))
              ;; the UTC digits, read in Pacific: another instant, no row
              (is (null (th-atr-rest-delete
                        :token "tz-token-pacific"
                        :tree (list :type "events"
                                :filters (tz-json-filters
                                           '(:events :starts-at :eq
                                             "2026-04-01T15:00:00"))))))
              (is-true (uuid-exists-p id))
              ;; the typed wall clock: the row
              (is (equal id (th-atr-rest-delete
                            :token "tz-token-pacific"
                            :tree (list :type "events"
                                    :filters (tz-json-filters
                                               '(:events :starts-at :eq
                                                 "2026-04-01T08:00:00"))))))
              (is-false (uuid-exists-p id)))
          (when (and (uuid-p id) (uuid-exists-p id))
            (be-delete :events id "admin")))))))

;;; ---------------------------------------------------------------------------
;;; Reference fields displaying a timestamp
;;; ---------------------------------------------------------------------------

(test tz-rest-target-operands-resolve
  "A singular :target field displaying a timestamp: the converted palette
entry, typed by a zoned caller, resolves through /api/value-id and through a
field-keyed :eq or :in filter to the visit row — the record of the requested
type — that the same entry's UTC spelling resolves to for a UTC caller, in
both shapes. For the zoned caller the UTC digits are another instant and
resolve to nothing. Left unconverted, the typed wall clock is no value the
backend knows — the control."
  (let ((ids (tz-ids)))
    (tz-call
      (dolist (spec '(:created-visits :starts-visits))
        (let* ((type (tz-type spec))
               (visit-id (getf ids (if (eq spec :created-visits)
                                     :cv-winter
                                     :sv-winter)))
               (stored (be-val visit-id :event "admin" :type-key spec
                          :form :list-form))
               (utc-entry (if (stringp stored) stored
                            (dt:timestamp-string :universal-time stored)))
               (zoned-entry (time-string-in-zone utc-entry
                             "America/Los_Angeles"))
               ;; value-id, once per spelling: the typed wall clock by
               ;; the zoned caller, the stored one by UTC, and the stored
               ;; one read in Pacific
               (zoned-id (th-atr-rest-value-id :type type :field "event"
                            :value zoned-entry :token "tz-token-pacific"))
               (utc-id (th-atr-rest-value-id :type type :field "event"
                          :value utc-entry :token "tz-token-utc"))
               (other-id (th-atr-rest-value-id :type type :field "event"
                             :value utc-entry :token "tz-token-pacific")))
          (is (equal *tz-winter* utc-entry) "~a" spec)
          (is (equal "2026-01-15T08:00:00" zoned-entry) "~a" spec)
          (is (equal visit-id zoned-id)
            "~a: the typed wall clock, Pacific; got ~s" spec zoned-id)
          (is (equal visit-id utc-id)
            "~a: the stored spelling, UTC; got ~s" spec utc-id)
          (is-false other-id
            "~a: the stored spelling read in Pacific; got ~s" spec other-id)
          (let ((result (th-atr-rest-list :type type
                          :token "tz-token-pacific"
                          :filters (tz-json-filters
                                     (list spec :event :eq zoned-entry)))))
            (is (equal 1 (getf result :total)) "~a" spec)
            (is (equal (list visit-id)
                  (mapcar (lambda (record) (getf record :id))
                    (getf result :records)))
              "~a" spec))
          (let ((result (th-atr-rest-list :type type
                          :token "tz-token-pacific"
                          :filters (tz-json-filters
                                     (list spec :event :in
                                       (list zoned-entry
                                         "2026-07-15T08:00:00"))))))
            (is (equal 2 (getf result :total)) "~a" spec)
            (is (equal (tz-sorted (list (getf ids :winter)
                                  (getf ids :summer)))
                  (tz-sorted
                    (mapcar (lambda (record) (getf record :event-id))
                      (getf result :records))))
              "~a" spec))
          ;; the control: unconverted, the typed wall clock matches no row
          (is-false (be-value-id spec :event zoned-entry "tz-pacific")
            "~a" spec))))))

(test tz-rest-target-data-resolves
  "A converted palette entry sent back as a singular :target field's data
resolves to the row its UTC spelling names, on insert and on update, in both
shapes; the stored value is the target row's uuid and the cell reads back
converted."
  (let ((ids (tz-ids)))
    (tz-call
      (dolist (spec '(:created-visits :starts-visits))
        (let* ((type (tz-type spec))
               (id (getf (th-atr-rest-insert
                         :token "tz-token-pacific"
                         :tree (tz-post
                                 (format nil
                                   "{\"type\":\"~a\",\"data\":{\"name\":\"tz-scratch-visit\",\"event\":\"2026-07-15T08:00:00\"},\"roles\":[\"tz-writers\"]}"
                                   type)))
                         :id)))
          (unwind-protect
              (progn
                (is-true (uuid-p id) "~a" spec)
                (is (equal (getf ids :summer)
                      (getf (getf (be-rec id "admin" :type-key spec
                                    :form :list-form)
                            :record)
                        :event-id))
                  "~a" spec)
                (is (equal "2026-07-15T08:00:00"
                      (th-atr-rest-value :type type :id id :field "event"
                        :form "list-form" :token "tz-token-pacific"))
                  "~a" spec)
                (is (equal *tz-summer*
                      (th-atr-rest-value :type type :id id :field "event"
                        :form "list-form" :token "tz-token-utc"))
                  "~a" spec)
                (is (equal id
                      (th-atr-rest-update
                        :token "tz-token-pacific"
                        :tree (list :type type :filters id
                                :data (list :event
                                        "2026-01-15T08:00:00"))))
                  "~a" spec)
                (is (equal (getf ids :winter)
                      (getf (getf (be-rec id "admin" :type-key spec
                                    :form :list-form)
                            :record)
                        :event-id))
                  "~a" spec))
            (when (uuid-p id) (be-delete spec id "admin"))))))))

(test tz-rest-has-all-operands-convert
  "A :join-table list's :has-all operands are converted on their tuple's own
type key, in both element shapes: a zoned caller's typed wall clock finds the
owner whose list holds that instant, the same digits read as UTC find none,
and the UTC caller's stored spelling finds it."
  (tz-call
    (dolist (spec '((:int-owners "owner-a") (:str-owners "owner-b")))
      (destructuring-bind (type-key owner-name) spec
        (let ((type (tz-type type-key))
              (owner-id (be-value-id type-key :name owner-name "admin")))
          (flet ((ids-of (token operands)
                   (mapcar (lambda (record) (getf record :id))
                     (getf (th-atr-rest-list :type type :token token
                              :filters (tz-json-filters
                                         (list type-key :slots :has-all
                                           operands)))
                           :records))))
            (is (equal (list owner-id)
                  (ids-of "tz-token-pacific"
                    (list "2026-01-15T08:00:00")))
              "~a" type-key)
            (is (equal (list owner-id)
                  (ids-of "tz-token-pacific"
                    (list "2026-01-15T08:00:00" "2026-07-15T08:00:00")))
              "~a" type-key)
            (is (null (ids-of "tz-token-pacific"
                        (list "2026-03-01T04:00:00")))
              "~a" type-key)
            (is (null (ids-of "tz-token-pacific" (list *tz-winter*)))
              "~a" type-key)
            (is (equal (list owner-id)
                  (ids-of "tz-token-utc" (list *tz-winter*)))
              "~a" type-key)))))))

;;; ---------------------------------------------------------------------------
;;; Action data and validation input
;;; ---------------------------------------------------------------------------

(test tz-rest-action-data-reaches-hook-in-utc
  "The :data of /api/actions is converted before be-action: a Pacific caller's
typed wall clocks reach the hook as UTC wire strings, in either separator,
while the text value beside them is untouched and the row itself is not
written."
  (let ((ids (tz-ids))
        (*tz-captured-data* :nothing-captured))
    (tz-call
      (let ((result
              (th-atr-rest-actions :token "tz-token-pacific"
                :tree (tz-post
                        (format nil
                          "{\"type\":\"events\",\"id\":\"~a\",\"field\":\"capture\",\"data\":{\"starts-at\":\"2026-01-15T08:00:00\",\"ends-at\":\"2026-07-15 08:00:00\",\"name\":\"typed\"}}"
                          (getf ids :winter))))))
        (is (equal "complete" (getf result :status)))
        (is (equal *tz-winter* (getf *tz-captured-data* :starts-at)))
        (is (equal *tz-summer* (getf *tz-captured-data* :ends-at)))
        (is (equal "typed" (getf *tz-captured-data* :name)))
        (let ((record (tz-record (getf ids :winter) :events)))
          (is (equal "tz-winter" (getf record :name)))
          (is (equal *tz-winter* (getf record :starts-at))))))))

(test tz-rest-validation-input-converts
  "Validation input converts before the validators: a typed wall clock that
is real in the caller's zone validates there, a string outside the wire
shape still gets the validators' own answer (valid false, never a 400), and
a form or field value inside a spring-forward gap is a 400 naming the field.
For the UTC caller the same gap wall clock is an ordinary time."
  (tz-call
    (is (equal '(:valid :true)
          (th-atr-rest-validate-field
            :tree (list :type "events" :field "starts-at"
                  :value "2026-01-15T08:00:00")
            :token "tz-token-pacific")))
    (let ((result (th-atr-rest-validate-field
                    :tree (list :type "events" :field "starts-at"
                          :value "2026-01-15T08:00")
                    :token "tz-token-pacific")))
      (is (eq :false (getf result :valid)))
      (is-true (consp (getf result :errors))))
    (is (equal '(:valid :true)
          (th-atr-rest-validate-form :token "tz-token-pacific"
            :tree (list :type "events"
                    :data (list :name "typed"
                            :starts-at "2026-01-15T08:00:00"
                            :ends-at "2026-07-15T08:00:00")))))
    (destructuring-bind (code message)
        (or (tz-abort
              (lambda ()
                (th-atr-rest-validate-form
                  :token "tz-token-pacific"
                  :tree (list :type "events"
                          :data (list :name "typed"
                                  :starts-at "2026-01-15T08:00:00"
                                  :ends-at "2026-03-08T02:30:00")))))
            (list nil nil))
      (is (equal 400 code))
      (is-true (tz-contains "ends-at" message))
      (is-true (tz-contains "2026-03-08T02:30:00" message)))
    (is (equal '(:valid :true)
          (th-atr-rest-validate-field
            :tree (list :type "events" :field "starts-at"
                  :value "2026-03-08T02:30:00")
            :token "tz-token-utc")))))

(test tz-rest-bad-times-are-400-never-500
  "A wall clock that is no real calendar time, or that falls in a
spring-forward gap of the caller's zone, answers 400 on every surface that
takes a timestamp — never 500: filters on the GET handlers and on POST
bodies, data on insert and update, a reference display value on
/api/value-id, action data, and validation input. The message names the
value, the zone, and the type and field where there is one; nothing is
written and the hook does not run. The calendar times are 400 for the UTC
caller too: before this item they reached PostgreSQL."
  (let ((ids (tz-ids)))
    (tz-call
      (let ((id (getf ids :winter))
            (hook-data *tz-captured-data*))
        (flet ((rejected (label thunk token value &key type field)
                 ;; equal, not =: a nil code — nothing aborted — is a
                 ;; failed check, never the type error that would end
                 ;; the test
                 (destructuring-bind (code message)
                     (or (tz-abort thunk) (list nil nil))
                   (is (equal 400 code) "~a, ~a" label token)
                   (is-true (stringp message) "~a, ~a" label token)
                   (when (stringp message)
                     (dolist (part (append
                                     (list value "not a valid time")
                                     (list (cdr (assoc token
                                                '(("tz-token-pacific"
                                                   . "America/Los_Angeles")
                                                  ("tz-token-utc" . "UTC"))
                                                :test #'equal)))
                                     (remove nil (list type field))))
                       (is-true (tz-contains part message)
                         "~a, ~a: ~a" label token part))))))
          (dolist (bad '("2026-02-30T10:00:00" "2026-01-15T24:00:00"
                         "2026-02-29T00:00:00" "2026-04-31T00:00:00"))
            (dolist (token '("tz-token-pacific" "tz-token-utc"))
              (rejected "list"
                (lambda ()
                  (th-atr-rest-list :type "events"
                    :filters (tz-json-filters
                               (list :events :starts-at :eq bad))
                    :token token))
                token bad :type "events" :field "starts-at")
              (rejected "id"
                (lambda ()
                  (th-atr-rest-id :type "events"
                    :filters (tz-json-filters
                               (list :events :starts-at :in (list bad)))
                    :token token))
                token bad :type "events" :field "starts-at")
              (rejected "column"
                (lambda ()
                  (th-atr-rest-column :type "events" :field "name"
                    :filters (tz-json-filters
                               (list :events :starts-at :gte bad))
                    :token token))
                token bad :type "events" :field "starts-at")
              (rejected "value-id"
                (lambda ()
                  (th-atr-rest-value-id :type "starts-visits"
                    :field "event" :value bad :token token))
                token bad :type "starts-visits" :field "event")
              (rejected "insert"
                (lambda ()
                  (th-atr-rest-insert :token token
                    :tree (tz-post
                            (format nil
                              "{\"type\":\"events\",\"data\":{\"name\":\"tz-bad\",\"starts-at\":\"~a\"}}"
                              bad))))
                token bad :type "events" :field "starts-at")
              (rejected "update data"
                (lambda ()
                  (th-atr-rest-update :token token
                    :tree (list :type "events" :filters id
                            :data (list :starts-at bad))))
                token bad :type "events" :field "starts-at")
              (rejected "update filters"
                (lambda ()
                  (th-atr-rest-update :token token
                    :tree (list :type "events"
                            :filters (list
                                       (list :events :starts-at :eq bad))
                            :data (list :name "tz-bad"))))
                token bad :type "events" :field "starts-at")
              (rejected "delete"
                (lambda ()
                  (th-atr-rest-delete :token token
                    :tree (list :type "events"
                            :filters (tz-json-filters
                                       (list :events :starts-at :eq
                                         bad)))))
                token bad :type "events" :field "starts-at")
              (rejected "actions"
                (lambda ()
                  (th-atr-rest-actions :token token
                    :tree (list :type "events" :id id :field "capture"
                            :data (list :starts-at bad))))
                token bad :type "events" :field "starts-at")
              (rejected "validate-field"
                (lambda ()
                  (th-atr-rest-validate-field
                    :tree (list :type "events" :field "starts-at"
                          :value bad)
                    :token token))
                token bad :type "events" :field "starts-at")
              (rejected "validate-form"
                (lambda ()
                  (th-atr-rest-validate-form
                    :token token
                    :tree (list :type "events"
                            :data (list :name "tz-bad"
                                    :starts-at bad))))
                token bad :type "events" :field "starts-at")))
          ;; a spring-forward gap: 400 in Pacific, an ordinary time in
          ;; UTC — a row holding that wall clock is found by the UTC
          ;; caller's filter, and Pacific is refused the same filter
          (let ((gap-id (be-insert :events
                          '(:name "tz-gap-utc" :starts-at "2026-03-08T02:30:00")
                          "admin" :roles '("tz-writers"))))
            (unwind-protect
                (progn
                  (is-true (uuid-p gap-id))
                  (rejected "list, gap"
                    (lambda ()
                      (th-atr-rest-list :type "events"
                        :filters (tz-json-filters
                                   (list :events :starts-at :eq
                                     "2026-03-08T02:30:00"))
                        :token "tz-token-pacific"))
                    "tz-token-pacific" "2026-03-08T02:30:00"
                    :type "events" :field "starts-at")
                  (let ((result (th-atr-rest-list :type "events"
                                  :filters (tz-json-filters
                                             (list :events :starts-at :eq
                                               "2026-03-08T02:30:00"))
                                  :token "tz-token-utc")))
                    (is (equal 1 (getf result :total)))
                    (is (equal (list gap-id)
                          (mapcar (lambda (record) (getf record :id))
                            (getf result :records))))))
              (when (uuid-p gap-id) (be-delete :events gap-id "admin")))))
      ;; nothing was written
      (is (null (be-value-id :events :name "tz-bad" "admin")))
      (is (equal *tz-winter* (getf (tz-record id :events) :starts-at)))
      (is (equal hook-data *tz-captured-data*))))))

(test tz-rest-fold-stores-later-instant
  "In the fall-back fold two instants share a wall clock; the later is
stored. A Pacific caller's 2026-11-01T01:30:00 saves as 2026-11-01T09:30:00
UTC — the instant PostgreSQL's own conversion picks — and reads back as the
typed wall clock for its typist and at each other zone's own."
  (tz-call
    (let ((id (getf (th-atr-rest-insert
                    :token "tz-token-pacific"
                    :tree (tz-post
                            "{\"type\":\"events\",\"data\":{\"name\":\"tz-fold\",\"starts-at\":\"2026-11-01T01:30:00\"},\"roles\":[\"tz-writers\"]}"))
                    :id)))
      (unwind-protect
          (progn
            (is-true (uuid-p id))
            (is (equal "2026-11-01T09:30:00"
                  (getf (tz-record id :events) :starts-at)))
            (dolist (vector '(("tz-token-pacific" "2026-11-01T01:30:00")
                              ("tz-token-utc" "2026-11-01T09:30:00")
                              ("tz-token-london" "2026-11-01T09:30:00")
                              ("tz-token-kolkata" "2026-11-01T15:00:00")))
              (destructuring-bind (token expected) vector
                (is (equal expected
                      (th-atr-rest-value :type "events" :id id
                        :field "starts-at" :form "list-form"
                        :token token))
                  "~a" token))))
        (when (uuid-p id) (be-delete :events id "admin"))))))

;;; ---------------------------------------------------------------------------
;;; The UTC caller
;;; ---------------------------------------------------------------------------

(defun tz-legacy-wire-record (type-key record)
  "wire-record as it stood before this item: a nil scalar of a model field
to :null, a list-valued field's nil kept, every other value as the backend
returned it."
  (loop for (key value) on record by #'cddr
    append (list key
             (let ((field-def (u:tree-get *compiled-model* type-key :fields
                              key)))
               (if (and (null value) field-def
                     (not (list-valued-field-p field-def)))
                 :null
                 value)))))

(test tz-rest-utc-caller-byte-identical
  "The UTC caller gets the JSON the old wire helper produced from the same
backend result. On a type whose cells are stored wire strings the two are
byte-identical, records and palettes both, on the list envelope and on the
item envelope. Where the backend hands over a universal-time integer — a
target cell in the integer shape, a join-table list of that shape — exactly
that cell differs: the integer becomes its UTC wire string, and nothing
else does."
  (tz-call
    (let ((ids (tz-ids)))
      (dolist (type '("events" "created-visits" "str-owners"))
        (let* ((type-key (parse-type type))
               (raw (be-list type-key "tz-utc" :form :list-form
                      :filters nil :limit 20 :offset 0 :sort nil
                      :search nil))
               (legacy (copy-list raw)))
          (setf (getf legacy :records)
            (mapcar (lambda (record)
                      (tz-legacy-wire-record type-key record))
              (getf raw :records)))
          (is (equal (plist-to-json (list :status "success" :result legacy))
                (th-atr-rest-list :type type :token "tz-token-utc"
                  :render-json t))
            "~a" type)))
      ;; the item envelope
      (let* ((raw (be-rec (getf ids :cv-winter) "tz-utc"
                   :type-key :created-visits :form :update-form))
             (legacy (copy-list raw)))
        (setf (getf legacy :record)
          (tz-legacy-wire-record :created-visits (getf raw :record)))
        (is (equal (plist-to-json (list :status "success" :result legacy))
              (th-atr-rest-item :type "created-visits"
                :id (getf ids :cv-winter) :token "tz-token-utc"
                :render-json t))))
      ;; the integer shapes: only the integers differ
      (let* ((raw (be-list :starts-visits "tz-utc" :form :list-form
                   :filters nil :limit 20 :offset 0 :sort nil
                   :search nil))
             (legacy (copy-list raw)))
        (setf (getf legacy :records)
          (mapcar
            (lambda (record)
              (let ((copy (tz-legacy-wire-record :starts-visits record)))
                (setf (getf copy :event)
                  (dt:timestamp-string :universal-time
                    (getf record :event)))
                copy))
            (getf raw :records)))
        (let ((new (th-atr-rest-list :type "starts-visits"
                     :token "tz-token-utc" :render-json t)))
          (is (equal (plist-to-json (list :status "success" :result legacy))
            new))
          (is-true (search "\"event\":\"2026-01-15T16:00:00\"" new))
          (is-false (search (format nil "\"event\":~d"
                              (time-string-universal-time *tz-winter*))
                      new))
          (is-true (every #'integerp
                    (mapcar (lambda (record) (getf record :event))
                      (getf raw :records)))))))
    ;; a join-table list of the integer shape: its integers only
    (let* ((raw (be-list :int-owners "tz-utc" :form :list-form
                 :filters nil :limit 20 :offset 0 :sort nil
                 :search nil))
           (legacy (copy-list raw)))
      (setf (getf legacy :records)
        (mapcar
          (lambda (record)
            (let ((copy (tz-legacy-wire-record :int-owners record)))
              (setf (getf copy :slots)
                (mapcar (lambda (element)
                          (if (integerp element)
                            (dt:timestamp-string :universal-time element)
                            element))
                  (getf record :slots)))
              copy))
          (getf raw :records)))
      (is (equal (plist-to-json (list :status "success" :result legacy))
            (th-atr-rest-list :type "int-owners" :token "tz-token-utc"
              :render-json t))))))

;;; ---------------------------------------------------------------------------
;;; Server-made timestamps and the rollup
;;; ---------------------------------------------------------------------------

(defun tz-with-real-usage (token thunk)
  "Run THUNK on the harness's fake request under the atr harness's
transport stubs for TOKEN, with record-usage left real — the harness stubs
it to a no-op, which would hide the row a handler write."
  (let ((h:*request* (th-atr-fake-request))
        (h:*reply* (make-instance 'h:reply)))
    (declare (dynamic-extent h:*reply*))
    (th-atr-call-with-stubs
      (remove 'record-usage (th-atr-handler-stubs :token token)
        :key #'first)
      thunk)))

(test tz-rest-server-made-timestamps-stay-utc
  "Server-made timestamps never pass the converters and stay within seconds
of UTC now for a zoned caller — not seven or eight hours off: the :now
default, created-at, updated-at, a spawn :close :now, and record-usage's
:when, written by a real /api/list. On the wire each is that instant in the
caller's zone."
  (let ((now (get-universal-time)))
    (tz-call
      ;; inserted by the Pacific caller through /api/insert
      (let ((id (getf (th-atr-rest-insert
                      :token "tz-token-pacific"
                      :tree (tz-post
                              "{\"type\":\"events\",\"data\":{\"name\":\"tz-made\",\"starts-at\":\"2026-01-15T08:00:00\"},\"roles\":[\"tz-writers\"]}"))
                      :id)))
        (unwind-protect
            (let ((record (tz-record id :events)))
              (dolist (key '(:posted-at :created-at :updated-at))
                (is-true (tz-within now (getf record key))
                  "~a: ~s" key (getf record key)))
              (is (equal *tz-winter* (getf record :starts-at)))
              (let ((row (tz-find-record
                           (getf (th-atr-rest-list :type "events"
                                    :token "tz-token-pacific")
                             :records)
                           id)))
                (dolist (key '(:posted-at :created-at))
                  (is (equal (time-string-in-zone (getf record key)
                                "America/Los_Angeles")
                        (getf row key))
                    "~a" key))
                (is (equal "2026-01-15T08:00:00" (getf row :starts-at)))))
          (when (uuid-p id) (be-delete :events id "admin"))))
      ;; spawn :close (:ended-at :now), pressed by the Pacific caller
      (let* ((before (mapcar (lambda (record) (getf record :id))
                        (getf (be-list :shifts "admin") :records)))
             (scratch (be-insert :shifts '(:label "tz-made-shift")
                        "admin" :roles '("tz-writers")))
             (result (th-atr-rest-actions
                        :token "tz-token-pacific"
                        :tree (list :type "shifts" :id scratch
                                :field "end"))))
        (unwind-protect
            (progn
              (is (equal "complete" (getf result :status)))
              (is-true (tz-within now
                  (getf (tz-record scratch :shifts) :ended-at))
                "~s" (getf (tz-record scratch :shifts) :ended-at))
              (let ((successors
                      (set-difference
                        (mapcar (lambda (record) (getf record :id))
                          (getf (be-list :shifts "admin") :records))
                        (append before (list scratch))
                        :test #'equal)))
                (is (= 1 (length successors)))
                (dolist (successor successors)
                  (let ((record (tz-record successor :shifts)))
                    (is-false (value-or-nil (getf record :ended-at)))
                    (is-true (tz-within now (getf record :created-at)))
                    (is-true (tz-within now (getf record :updated-at)))))))
          ;; the successors go, the fixture stays
          (dolist (record (getf (be-list :shifts "admin") :records))
            (unless (member (getf record :id) before :test #'equal)
              (be-delete :shifts (getf record :id) "admin")))))
      ;; record-usage's :when, written by a real /api/list
      (tz-with-real-usage "tz-token-pacific"
        (lambda () (rest-list :type "events")))
      (let ((rows (getf (be-list :usage "admin" :limit 200
                       :filters '((:usage :user-name :eq "tz-pacific")))
                      :records)))
        (is-true (consp rows))
        (dolist (row rows)
          (is-true (tz-within now (getf row :when))
            "~s" (getf row :when)))))))

(test tz-rest-rollup-emit-strings
  "A timestamp rollup measure — :agg :first over a timestamp column —
reaches a zoned caller as a converted string and the UTC caller as the stored
UTC string, never as the driver's universal-time integer; the count measure
beside it stays a number. measure-row-value's :timestamp arm formats the
integer and keeps SQL null as :null, page-row-value's form."
  (let ((ids (tz-ids)))
    (tz-call
      (is (equal *tz-winter*
            (measure-row-value :event-summary :last-start
              (time-string-universal-time *tz-winter*))))
      (is (eq :null (measure-row-value :event-summary :last-start :null)))
      (is (eq :null (measure-row-value :event-summary :last-start nil)))
      (is (equal *tz-winter*
            (measure-row-value :event-summary :last-start *tz-winter*)))
      ;; the backend's own value is the UTC wire string now
      (let ((raw (getf (be-list :event-summary "tz-pacific") :records)))
        (dolist (row raw)
          (is-true (stringp (getf row :last-start)))))
      (dolist (vector `(("tz-token-pacific" "2026-01-15T08:00:00"
                         "2026-07-15T08:00:00" "2026-03-01T04:00:00")
                        ("tz-token-kolkata" "2026-01-15T21:30:00"
                         "2026-07-15T20:30:00" "2026-03-01T17:30:00")
                        ("tz-token-utc" ,*tz-winter* ,*tz-summer*
                         ,*tz-midday*)))
        (destructuring-bind (token winter summer noon) vector
          (let ((records (getf (th-atr-rest-list :type "event-summary"
                               :token token)
                               :records)))
            (is (= 3 (length records)) "~a" token)
            (dolist (pair (list (list (getf ids :winter) winter 1)
                              (list (getf ids :summer) summer 1)
                              (list (getf ids :noon) noon 0)))
              (destructuring-bind (id expected visits) pair
                (let ((row (tz-find-record records id)))
                  (is-true row "~a" token)
                  (is-true (stringp (getf row :last-start)) "~a" token)
                  (is (equal expected (getf row :last-start))
                    "~a" token)
                  (is (= visits (getf row :visit-count))
                    "~a" token))))))))))

(test tz-rest-date-range-operands-convert
  "Both operands of a half-open date range use the caller's zone. The
  Pacific local bounds include the winter row at the lower bound and the
  summer row below the upper bound; moving the lower bound one hour later
  excludes winter, while the upper bound still includes summer."
  (tz-call
    (flet ((names (lower upper)
             (tz-sorted
               (mapcar (lambda (record) (getf record :name))
                 (getf (th-atr-rest-list
                         :type "events"
                         :filters (tz-json-filters
                                    (list :events :starts-at :gte lower)
                                    (list :events :starts-at :lt upper))
                         :token "tz-token-pacific")
                       :records)))))
      (is (equal '("tz-noon" "tz-summer" "tz-winter")
                 (names "2026-01-15T08:00:00" "2026-07-15T09:00:00")))
      (is (equal '("tz-noon" "tz-summer")
                 (names "2026-01-15T09:00:00" "2026-07-15T09:00:00"))))))

(test tz-rest-date-range-gap-is-400
  "A range operand in a spring-forward gap is the documented v1 400,
  not a silent conversion or a 500; the pair never reaches the query."
  (tz-call
    (destructuring-bind (code message)
        (or (tz-abort
              (lambda ()
                (th-atr-rest-list
                  :type "events"
                  :filters (tz-json-filters
                             (list :events :starts-at :gte
                                   "2026-03-08T02:30:00")
                             (list :events :starts-at :lt
                                   "2026-03-09T00:00:00"))
                  :token "tz-token-pacific")))
            (list nil nil))
      (is (equal 400 code))
      (is-true (tz-contains "2026-03-08T02:30:00" message)))))

;;; ---------------------------------------------------------------------------
;;; Database: the UTC pin and the usage_when migration (the run's own test
;;; database only; the app database is never probed)
;;; ---------------------------------------------------------------------------

(in-suite time-zone-database)

(defun tz-db-spec (&key (pooled-p t))
  "A postmodern connection spec for the run's test database, built the way
rbac's with-rbac builds its own; POOLED-P nil opens a fresh connection."
  (list (a:db-name *rbac*) (a:db-user *rbac*) (a:db-password *rbac*)
    (a:db-host *rbac*) :port (a:db-port *rbac*) :pooled-p pooled-p))

(defun tz-session-zone ()
  "The TimeZone of the current connection."
  (db:query "show time zone" :single))

(defun tz-clock-is-utc-p ()
  "T when now() runs on UTC in the current connection: now() read as a UTC
wall clock equals now() read in the session's own zone."
  (db:query "select (now() at time zone 'UTC') = now()::timestamp"
    :single))

(test tz-db-init-pinned-the-test-database
  "The run's init-database already pinned this test database: a pooled
session reads UTC and runs now() on it, and the stored database setting
holds TimeZone=UTC."
  (a:with-rbac (*rbac*)
    (is (string-equal "UTC" (tz-session-zone)))
    (is-true (tz-clock-is-utc-p)))
  (is (database-setting-pinned-p (database-time-zone-setting))))

(test tz-db-pin-database-time-zone
  "With the database default moved off UTC and a pooled session set to
Pacific, pin-database-time-zone restores both, running the real ALTER
DATABASE: the session that ran the pin reads UTC afterwards (it is the
pool's next pick, last released first), a fresh non-pooled connection
inherits UTC and runs now() on it, and pg_db_role_setting holds
TimeZone=UTC. The prior settings are restored in unwind-protect."
  (let* ((database-name (a:with-rbac (*rbac*)
                          (a:rbac-query
                            (list "select current_database()") :single)))
         (quoted (quoted-database-name database-name))
         (prior (database-time-zone-setting))
         (restore
           (cond
             ((null prior)
               (format nil "ALTER DATABASE ~a RESET timezone" quoted))
             ((database-setting-pinned-p prior)
               (format nil "ALTER DATABASE ~a SET TIME ZONE 'UTC'"
                 quoted))
             (t
               (format nil "ALTER DATABASE ~a SET TIME ZONE '~a'" quoted
                 prior))))
         (pooled nil))
    (is-true (or (null prior) (database-setting-pinned-p prior))
      "the test leaves what it found: ~s" prior)
    (unwind-protect
        (progn
          ;; the database default off UTC: a fresh connection inherits it
          (db:with-connection (tz-db-spec :pooled-p nil)
            (db:query (format nil
                        "ALTER DATABASE ~a SET TIME ZONE 'America/Los_Angeles'"
                        quoted)))
          (db:with-connection (tz-db-spec :pooled-p nil)
            (is (string-equal "America/Los_Angeles" (tz-session-zone)))
            (is-false (tz-clock-is-utc-p)))
          ;; a pooled session set to Pacific by hand, then released
          (db:with-connection (tz-db-spec)
            (setf pooled db:*database*)
            (db:query "set time zone 'America/Los_Angeles'")
            (is (string-equal "America/Los_Angeles" (tz-session-zone))))
          ;; the pin
          (is-true (pin-database-time-zone))
          ;; the same pooled connection now reads UTC
          (db:with-connection (tz-db-spec)
            (is-true (eq pooled db:*database*))
            (is (string-equal "UTC" (tz-session-zone)))
            (is-true (tz-clock-is-utc-p)))
          ;; the stored setting
          (is-true (database-setting-pinned-p (database-time-zone-setting)))
          (is-true (search "TimeZone=UTC" (database-time-zone-setting)
                      :test #'string-equal))
          ;; a fresh non-pooled connection inherits UTC
          (db:with-connection (tz-db-spec :pooled-p nil)
            (is (string-equal "UTC" (tz-session-zone)))
            (is-true (tz-clock-is-utc-p))))
      ;; restore
      (db:with-connection (tz-db-spec :pooled-p nil)
        (db:query restore))
      (a:with-rbac (*rbac*)
        (db:query "set time zone 'UTC'")))))

(test tz-db-pin-failed-verification-stops-startup
  "A pin whose verification fails signals instead of returning: with the
stored-setting read answering a non-UTC value, pin-database-time-zone
signals an error naming the hand SQL — both statements, spelled as the code
runs them — and the ownership ALTER DATABASE needs. The statements did run
on this test database, which stands pinned as before."
  (let* ((database-name (a:with-rbac (*rbac*)
                          (a:rbac-query
                            (list "select current_database()") :single)))
         (condition
           (handler-case
               (progn
                 (th-atr-call-with-stubs
                   (list
                     (list 'database-time-zone-setting
                       (lambda () "{TimeZone=America/Los_Angeles}")))
                   #'pin-database-time-zone)
                 nil)
             (error (e) e))))
    (is-true condition)
    (let ((text (princ-to-string condition)))
      (is-true (search (format nil "ALTER DATABASE ~a SET TIME ZONE 'UTC'"
                        (quoted-database-name database-name))
                  text))
      (is-true (search "SET TIME ZONE 'UTC'" text))
      (is-true (search "owner" text))))
  (is (database-setting-pinned-p (database-time-zone-setting))))

(defun tz-usage-column ()
  "The catalog row of the usage table's usage_when column."
  (catalog-column
    (db-table-columns (u:tree-get *compiled-model* :usage :table-name))
    (u:tree-get *compiled-model* :usage :fields :when :name-sql)))

(defun tz-usage-text-shape (value)
  "Put usage_when back in its pre-item text shape, with one row in the
table for a cast to read — the REST tests stub record-usage, so the table
stands empty here — and every row holding VALUE. The row is written first,
through record-usage (the sanctioned writer), while the column is still a
timestamp."
  (let ((table (u:tree-get *compiled-model* :usage :table-name))
        (column (u:tree-get *compiled-model* :usage :fields :when
                   :name-sql)))
    (unless (query (format nil "select 1 from ~a limit 1" table)
              :result-type :single)
      (record-usage "tz-usage-fixture" :list :on :events
        :detail "tz-usage-fixture" :dedup nil))
    (query (format nil "alter table ~a alter column ~a type text"
            table column))
    (query (format nil "update ~a set ~a = '~a'" table column value))))

(test tz-db-usage-when-converts
  "The one built-in column-type migration. With usage_when back in its old
text shape holding a known UTC wall clock, the drift check names it;
ensure-usage-when-timestamp converts it in place to a timestamp with the
same wall clock, logs the conversion, is a no-op on a second call, and
leaves the drift check clean."
  (unwind-protect
      (progn
        (tz-usage-text-shape "2026-11-02T10:14:03")
        (is (string-equal "text" (getf (tz-usage-column) :data-type)))
        (multiple-value-bind (added drift)
            (sync-existing-table *compiled-model* :usage)
          (declare (ignore added))
          (is-true (find :column-type-mismatch drift
                      :key (lambda (entry) (getf entry :kind)))))
        (let ((log (ia-debug-log
                     (lambda () (is-true (ensure-usage-when-timestamp))))))
          (is-true (search "USING usage_when::timestamp" log))
          (is (= 1 (tz-log-count "in=create-tables" log))))
        (is (string-equal "timestamp without time zone"
              (getf (tz-usage-column) :data-type))
          "~s" (getf (tz-usage-column) :data-type))
        ;; the same UTC wall clock, read back as text
        (is (equal "2026-11-02T10:14:03"
              (query
                (format nil "select to_char(~a, 'YYYY-MM-DD\"T\"HH24:MI:SS') from ~a limit 1"
                  (u:tree-get *compiled-model* :usage :fields :when :name-sql)
                  (u:tree-get *compiled-model* :usage :table-name))
                :result-type :single)))
        ;; a second call is a no-op, and the drift check is clean
        (is-false (ensure-usage-when-timestamp))
        (multiple-value-bind (added drift)
            (sync-existing-table *compiled-model* :usage)
          (declare (ignore added))
          (is (null drift)
            "~{~s~^ ~}" drift)))
    ;; the fixture back, whichever way the test went
    (tz-usage-text-shape "2026-11-02T10:14:03")
    (ensure-usage-when-timestamp)))

(test tz-db-usage-when-cast-failure-continues
  "A usage_when the cast cannot read does not stop startup:
ensure-usage-when-timestamp logs the error and the statement, returns nil
and leaves the column as it was; create-tables then completes and reports
the remaining :column-type-mismatch with the same hand SQL. The fixture is
restored in cleanup."
  (unwind-protect
      (progn
        (tz-usage-text-shape "not a time")
        (let ((log (ia-debug-log
                     (lambda () (is-false (ensure-usage-when-timestamp))))))
          (is-true (search "in=create-tables" log))
          (is-true (search "USING usage_when::timestamp" log))
          (is-true (search "[error]" log :test #'char-equal)))
        (is (string-equal "text" (getf (tz-usage-column) :data-type)))
        (let* ((report nil)
               (log (ia-debug-log
                      (lambda () (setf report (create-tables))))))
          ;; create-tables returns one plist, (:added … :drift …)
          (let ((entry (find-if
                         (lambda (entry)
                           (and (eq (getf entry :kind)
                                 :column-type-mismatch)
                                (eq (getf entry :type-key) :usage)))
                         (getf report :drift))))
            (is-true entry)
            (is (eq :when (getf entry :field)))
            (is (equal "timestamp without time zone" (getf entry :expected)))
            (is (equal "text" (getf entry :actual)))
            ;; the hint is the same statement, and the start logged it
            (is-true (and entry
                      (search "alter table usage alter column usage_when type timestamp"
                        (getf entry :hint) :test #'char-equal)))
            (is-true (and entry (search (getf entry :hint) log))))))
    ;; the fixture back, whichever way the test went
    (tz-usage-text-shape "2026-11-02T10:14:03")
    (ensure-usage-when-timestamp)))

;;; ---------------------------------------------------------------------------
;;; Public: the renderers stay UTC on public-pages-test
;;; ---------------------------------------------------------------------------

(in-suite time-zone-public)

(test tz-public-renderers-stay-utc
  "The guest's zone is set to America/Los_Angeles — and user-time-zone reads
it back as that zone — yet every public surface keeps the UTC spelling:
guest-records' timestamps equal the admin read (the backend's UTC wire
string), timestamp-or-nil formats a universal time as UTC, iso-utc suffixes
Z and rfc822-utc +0000 from zone 0, a timestamp field renders with its Z, and
the record document, the feed and the sitemap carry the UTC instants and
never the Pacific ones."
  (tz-set-zone *guest-user* "America/Los_Angeles")
  (is (equal "America/Los_Angeles" (user-time-zone *guest-user*)))
  (let* ((ids (pp-ids))
         (id (getf ids :commented))
         (admin (getf (rec id "admin" :form :update-form :type-key :posts)
                    :record))
         (created (getf admin :created-at))
         (updated (getf admin :updated-at))
         (pacific (time-string-in-zone created "America/Los_Angeles"))
         (records (guest-records :posts :sort '(:created-at :desc)))
         (wrapper (find id records
                     :key (lambda (w) (getf (getf w :record) :id))
                     :test #'equal))
         (universal (time-string-universal-time created)))
    (is-true (stringp created))
    (is-false (equal created pacific))
    (is-true wrapper)
    (is (equal created (getf wrapper :created-at)))
    (is (equal updated (getf wrapper :updated-at)))
    (is (equal created (getf (guest-record :posts id) :created-at)))
    ;; the pure helpers
    (is (equal created (timestamp-or-nil universal)))
    (is-false (timestamp-or-nil nil))
    (is-false (timestamp-or-nil :null))
    (is (equal (format nil "~aZ" created) (iso-utc created)))
    (is (equal (subseq created 0 10) (iso-utc-date created)))
    (multiple-value-bind (second minute hour date month year day)
        (decode-universal-time universal 0)
      (is (equal
            (format nil "~a, ~2,'0d ~a ~d ~2,'0d:~2,'0d:~2,'0d +0000"
              (aref *rfc822-days* day) date
              (aref *rfc822-months* (1- month)) year hour minute second)
            (rfc822-utc created))))
    ;; a timestamp field renders as its UTC instant whatever the zone
    (is (equal "2026-01-15T16:00:00Z"
          (scalar-value-html :usage :when *tz-winter*)))
    ;; the record document: the UTC instants, with their Z
    (let ((html (render-record-document :posts id :origin *pp-origin*)))
      (is-true (search (format nil "~aZ" created) html))
      (is-true (search (format nil "~aZ" updated) html))
      (is-false (search (format nil "~aZ" pacific) html))
      (is-false (search pacific html)))
    ;; the feed: RFC 822 from the UTC wall clock
    (let ((xml (render-feed :posts :origin *pp-origin*))
          (pacific-rfc822
            (multiple-value-bind (second minute hour date month year day)
                (decode-universal-time (- universal 28800) 0)
              (format nil "~a, ~2,'0d ~a ~d ~2,'0d:~2,'0d:~2,'0d +0000"
                (aref *rfc822-days* day) date
                (aref *rfc822-months* (1- month)) year hour minute second))))
      (is-true (search (format nil "<pubDate>~a</pubDate>"
                        (rfc822-utc created))
                  xml))
      (is-false (search pacific-rfc822 xml)))
    ;; the sitemap: the UTC date
    (is (equal (iso-utc-date created)
          (iso-utc-date (getf wrapper :created-at))))))

