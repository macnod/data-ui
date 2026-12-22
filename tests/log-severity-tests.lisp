(in-package :data-ui)

;; Tests for LOG_SEVERITY and log redaction (the backlog item "Debug
;; logging in production"): the threshold the environment names, the
;; startup gate that refuses an unknown word, and the redaction that
;; keeps known credentials off the INFO / WARN / ERROR log paths — the
;; two error funnels (report-e / report-ve, abort-request) and the
;; access line's URI.
;;
;; The credential rules read the compiled model (:password fields,
;; :secrets :value) and the HTTP legs call the live server, so the
;; suite runs under a model: these are not database-free tests.
;;
;; Captures use the ia-debug-log / sms-capture-page-sql device — a
;; sink with a unique name on a string stream, closed in an
;; unwind-protect — and never touch the process's own "data-ui" sink.
;; DEBUG is not credential-safe by design (rbac and the backend log
;; query values there), so a secret is owed absent from every captured
;; line only where it is a token or a raw body, and from every line of
;; severity info, warn or error everywhere else.

(def-suite log-severity-suite
  :description
  "LOG_SEVERITY and credential redaction of the log (base model, test-model context)")

(in-suite log-severity-suite)

;;; ---------------------------------------------------------------------------
;;; Helpers
;;; ---------------------------------------------------------------------------

(defvar *ls-sink-count* 0
  "Unique capture-sink names: one per capture, so a sink a failed test
left open cannot be in the next one's way.")

(defun ls-sink-name ()
  "A name no earlier sink of this suite carries."
  (format nil "ls-test-~a-~a" (get-universal-time) (incf *ls-sink-count*)))

(defun ls-capture (threshold thunk)
  "Run THUNK with a p-log sink of its own beside the process's sinks — a
unique name, a string stream, JSONL, THRESHOLD — and return what it
wrote and THUNK's first value. The sink is closed on every exit."
  (let* ((stream (make-string-output-stream))
         (name (ls-sink-name)))
    (pl:make-log-stream name stream :severity-threshold threshold)
    (unwind-protect
        (let ((result (funcall thunk)))
          (force-output stream)
          (values (get-output-stream-string stream) result))
      (pl:close-log-stream name))))

(defun ls-with-installed-sink (threshold thunk)
  "Open a sink through install-log-sink — a unique name, a string
stream, THRESHOLD — run THUNK, return what the sink wrote (its
confirmation entry first), and close the sink on every exit."
  (let* ((stream (make-string-output-stream))
         (name (ls-sink-name)))
    (install-log-sink :name name :destination stream :threshold threshold)
    (unwind-protect
        (progn
          (funcall thunk)
          (force-output stream)
          (get-output-stream-string stream))
      (pl:close-log-stream name))))

(defun ls-lines (text)
  "The lines of TEXT — a captured p-log — as sent, blank ones dropped."
  (u:split-n-trim text :on-regex "\\n"))

(defun ls-parse (line)
  "One JSONL line as a yason hash table: `severity` at the top, the
logged plist under `message`."
  (y:parse line :json-arrays-as-vectors t :object-as :hash-table))

(defun ls-entries (text)
  "The entries of TEXT — a captured p-log — oldest first (ls-parse)."
  (mapcar #'ls-parse (ls-lines text)))

(defun ls-field (entry &rest keys)
  "ENTRY's value under KEYS, each naming a JSON object key; `message` is
written explicitly: (ls-field entry \"message\" \"in\"). NIL when a key
is absent or a value is no object."
  (reduce (lambda (table key)
            (and (hash-table-p table) (gethash key table)))
    keys :initial-value entry))

(defun ls-severity (entry)
  (ls-field entry "severity"))

(defun ls-in (entry)
  (ls-field entry "message" "in"))

(defun ls-by-in (text in)
  "The entries of TEXT whose `in` is IN, oldest first."
  (loop for entry in (ls-entries text)
    when (equal in (ls-in entry))
    collect entry))

(defun ls-severities (text)
  "The severities of TEXT's entries, in order."
  (mapcar #'ls-severity (ls-entries text)))

(defun ls-uris (text)
  "The request URIs of TEXT's access entries (acceptor-log-access), in
order — what the access log printed."
  (loop for entry in (ls-by-in text "acceptor-log-access")
    collect (ls-field entry "message" "uri")))

(defun ls-confirmation (text)
  "The entry install-log-sink wrote to open its sink, found by its
message: `in` is install-log-sink and `status` is log sink open."
  (loop for entry in (ls-by-in text "install-log-sink")
    when (equal "log sink open" (ls-field entry "message" "status"))
    return entry))

(defun ls-lines-with (text needle)
  "The captured lines of TEXT holding NEEDLE, at any severity."
  (loop for line in (ls-lines text)
    when (search needle line)
    collect line))

(defun ls-unsafe-lines (text secrets)
  "The captured lines of TEXT — a debug capture — of severity info, warn
or error that hold any of SECRETS: empty while the INFO guarantee
holds. DEBUG is not credential-safe and is not asked."
  (loop for line in (ls-lines text)
    for entry = (ls-parse line)
    when (and (member (ls-severity entry) '("info" "warn" "error")
                :test #'string=)
           (some (lambda (secret) (search secret line)) secrets))
    collect line))

(defun ls-signal (thunk)
  "Run THUNK; return (values message condition) when it signalled an
error — the message a client reads — or (values nil nil) when it
returned."
  (handler-case
      (progn (funcall thunk) (values nil nil))
    (error (e) (values (format nil "~a" e) e))))

(defun ls-holds (part text)
  "T when TEXT — a string — holds PART whatever the case; NIL when TEXT is
no string. A named function: FiveAM's is reads a three-element form as
(predicate expected actual)."
  (and (stringp text)
    (search (string-upcase part) (string-upcase text))
    t))

(defun ls-url (endpoint query)
  "The rest-tests device's make-url with QUERY appended raw after its ? —
for a query that device cannot spell (a hand-built filters text)."
  (format nil "~a?~a" (make-url endpoint) query))

(defun ls-http (url &key token content)
  "URL on the live server: a GET, or a POST with the raw JSON body
CONTENT; TOKEN rides as a Bearer header. The result has the http-get /
http-post shape's :data and :code, so a test reads either the same
way."
  (multiple-value-bind (body code)
      (let ((dr:*text-content-types* '((nil . "json"))))
        (dr:http-request url
          :method (if content :post :get)
          :accept "application/json"
          :preserve-uri t
          :decode-content t
          :additional-headers (when token
                                (list (cons :authorization
                                            (concatenate 'string "Bearer "
                                              token))))
          :content content
          :content-type (when content "application/json")))
    (list
      :data (json-to-plist (typecase body
                              (string body)
                              (vector (b:octets-to-string body :encoding :utf-8))
                              (t "")))
      :code code)))

(defun ls-admin-token ()
  "A live access token for admin, issued in-process (the suite's own
image signs with *jwt-secret*); no login row is written."
  (issue-access-token (a:get-id *rbac* "users" "admin")))

(defun ls-abort-entry (text)
  "TEXT's first abort-request entry — the error line abort-request
wrote — or NIL."
  (first (ls-by-in text "abort-request")))

;;; ---------------------------------------------------------------------------
;;; The resolver
;;; ---------------------------------------------------------------------------

(test ls-severity-resolver
  "log-severity answers :info for no setting — nil, empty, whitespace —
the four words in any case with surrounding space, and an unknown word
as the invalid keyword it is, which *log-severities* does not hold."
  (dolist (blank (list nil "" "   " (format nil "~a~a" #\Tab #\Newline)))
    (is (eq :info (log-severity blank))))
  (is (eq :info (log-severity (format nil " ~a " "info"))))
  (is (eq :debug (log-severity "debug")))
  (is (eq :debug (log-severity "DEBUG")))
  (is (eq :debug (log-severity "Debug")))
  (is (eq :info (log-severity "InFo")))
  (is (eq :warn (log-severity "warn")))
  (is (eq :warn (log-severity "WARN")))
  (is (eq :error (log-severity "error")))
  (is (eq :error (log-severity "ErRoR")))
  (is (eq :warning (log-severity "warning")))
  (is (eq :bogus (log-severity "bogus")))
  (is (eq :info (log-severity "  ")))
  (is-false (member :warning *log-severities*))
  (is-false (member (log-severity "bogus") *log-severities*))
  (is (equal '(:debug :info :warn :error) *log-severities*)))

(test ls-valid-log-severity
  "valid-log-severity admits the four severities and signals report-e on
anything else, naming LOG_SEVERITY and the word."
  (dolist (severity '(:debug :info :warn :error))
    (is (eq t (valid-log-severity severity))))
  (dolist (bad (list :warning (log-severity "bogus") nil))
    (multiple-value-bind (message condition)
        (ls-signal (lambda () (valid-log-severity bad)))
      (is-true condition "expected a signal for ~s" bad)
      (is-true (ls-holds "LOG_SEVERITY" message))
      (is-true (ls-holds (format nil "~a" bad) message)))))

;;; ---------------------------------------------------------------------------
;;; The sink
;;; ---------------------------------------------------------------------------

(test ls-install-log-sink-admits-by-threshold
  "install-log-sink admits entries of its threshold and above: at :info no
debug entry, at :debug the debug one, at :error neither info nor debug.
The confirmation entry is on every capture — an :error sink writes it
too — and the severity it was logged at is the JSONL line's own
`severity` field, since the entry carries no key of its own. No line
reports a reserved key."
  (flet ((probe (threshold)
           (ls-with-installed-sink threshold
             (lambda ()
               (pl:pdebug :in "ls-probe" :status "debug")
               (pl:pinfo :in "ls-probe" :status "info")
               (pl:perror :in "ls-probe" :status "error")))))
    (let ((text (probe :info)))
      (is-false (member "debug" (ls-severities text) :test #'string=))
      (is-true (member "info" (ls-severities text) :test #'string=))
      (is-true (member "error" (ls-severities text) :test #'string=))
      (is (equal "info" (ls-severity (ls-confirmation text)))))
    (let ((text (probe :debug)))
      (is-true (member "debug" (ls-severities text) :test #'string=))
      (is (equal "debug" (ls-severity (ls-confirmation text)))))
    (let ((text (probe :error)))
      (is-false (member "info" (ls-severities text) :test #'string=))
      (is-false (member "debug" (ls-severities text) :test #'string=))
      ;; the probe's error entry and the confirmation
      (is (equal 2 (count "error" (ls-severities text) :test #'string=)))
      (is (equal "error" (ls-severity (ls-confirmation text)))))))

(test ls-install-log-sink-confirmation-shape
  "The confirmation is exactly one entry with in = install-log-sink and
status = log sink open; its line holds no other key, and p-log wrote no
complaint about a reserved key or a missing :in."
  (let* ((text (ls-with-installed-sink :info (lambda () nil)))
         (entries (ls-by-in text "install-log-sink"))
         (message (gethash "message" (first entries))))
    (is (equal 1 (length entries)))
    (is-true (and (hash-table-p message)
               (equal 2 (hash-table-count message))))
    (is (equal "install-log-sink" (gethash "in" message)))
    (is (equal "log sink open" (gethash "status" message)))
    (is-false (ls-by-in text "plog"))
    (is-false (ls-lines-with text "reserved keys ignored"))
    (is-false (ls-lines-with text "missing :in key"))))

(test ls-install-log-sink-refuses
  "An invalid threshold signals before a sink exists — :warning, and the
invalid keyword an unknown LOG_SEVERITY word resolves to — and leaves no
sink under the test name and nothing on the stream; a nil destination
signals the same way."
  (dolist (threshold (list :warning (log-severity "bogus") :info))
    (let ((name (ls-sink-name))
          (stream (make-string-output-stream)))
      (multiple-value-bind (message condition)
          (ls-signal
            (lambda ()
              (install-log-sink :name name
                :destination stream :threshold threshold)))
        (if (eq threshold :info)
          ;; the control: the valid one opens, writes its confirmation
          ;; and is closed here
          (progn
            (is-false condition)
            (is-true (member name (pl:list-log-streams) :test #'string=))
            (pl:close-log-stream name))
          (progn
            (is-true condition "expected a signal for ~s" threshold)
            (is-true (ls-holds "LOG_SEVERITY" message))
            (is-true (ls-holds (format nil "~a" threshold) message))
            (is-false (member name (pl:list-log-streams) :test #'string=))
            (is (equal "" (get-output-stream-string stream))))))))
  (let ((name (ls-sink-name)))
    (multiple-value-bind (message condition)
        (ls-signal (lambda () (install-log-sink :name name :destination nil)))
      (is-true condition)
      (is-true (ls-holds "destination" message))
      (is-false (member name (pl:list-log-streams) :test #'string=)))))

;;; ---------------------------------------------------------------------------
;;; credential-field-p
;;; ---------------------------------------------------------------------------

(test ls-credential-field-p
  "Every compiled :password field and exactly :secrets :value are
credential fields, by keyword or by wire string; ordinary fields, an
unknown type or field, and arguments that are no type or field at all
are not; without a compiled model nothing is."
  (dolist (case '((:users :password) ("users" "password")
                   (:settings :current-password) (:settings :new-password)
                   (:secrets :value) ("secrets" "value")
                   ("USERS" "Password") ("users" :password)))
    (is-true (credential-field-p (first case) (second case))))
  (dolist (case '((:users :name) (:users :email) (:secrets :name)
                   (:secrets :description) (:secrets :user)
                   (:todos :name) (:nope :password) (:users :nope)
                   (:todos :nope) (:nope :nope)))
    (is-false (credential-field-p (first case) (second case))))
  (dolist (case '((nil :password) (:users nil) (nil nil)
                   (42 :password) (:users 42) (:users (1 2)) ((1 2) :password)
                   ("users" (vector "password"))))
    (is-false (credential-field-p (first case) (second case))))
  (let ((*compiled-model* nil))
    (is-false (credential-field-p :users :password))
    (is-false (credential-field-p :secrets :value))))

;;; ---------------------------------------------------------------------------
;;; redact-filters
;;; ---------------------------------------------------------------------------

(test ls-redact-filters-credential-tuples
  "A filters value is replaced whole when it is, or holds, a tuple whose
first two elements name a credential field — one tuple, or a list with
one among others, in keywords or in wire strings — and is returned as
the same object when it holds none."
  (dolist (secret (list '(:users :password :eq "ls-pw")
                        '("users" "password" "eq" "ls-pw")
                        '(:settings :new-password :eq)
                        '(:secrets :value)
                        '((:todos :name :eq "x") (:users :password :eq "ls-pw"))
                        '(("todos" "name" "eq" "x")
                          ("settings" "current-password" "eq" "ls-pw"))))
    (is (eq *log-redacted* (redact-filters secret)) "~s" secret))
  (dolist (ordinary (list nil
                          '((:todos :name :eq "x"))
                          '(("todos" "name" "eq" "x"))
                          '(:todos :name)
                          '(:todos)
                          '((:users) (:password))
                          '("users" "name" "eq" "admin")))
    (is (eq ordinary (redact-filters ordinary)) "~s" ordinary)))

(test ls-redact-filters-text
  "A filters string passes only as a bare UUID or as a JSON array no
tuple of which names a credential field — the raw JSON of an ordinary
list passes byte for byte — and any other string, JSON that does not
parse included, is replaced whole."
  (let ((ordinary "[[\"todos\",\"name\",\"eq\",\"x\"]]")
        (secret "[[\"todos\",\"name\",\"eq\",\"x\"],[\"users\",\"password\"]]"))
    (dolist (safe (list "00000000-0000-4000-8000-000000000001" ordinary "[]"))
      (is (string= safe (redact-filters safe)) "~s" safe))
    (dolist (unsafe (list secret
                          "[[\"users\",\"password\",\"eq\",\"ls-pw\"]]"
                          "[[\"secrets\",\"value\",\"eq\",\"ls-pw\"]]"
                          "[[" "[" "ls-not-json" "" "   "))
      (is (eq *log-redacted* (redact-filters unsafe)) "~s" unsafe))))

(test ls-redact-filters-malformed
  "Values that are no filters value at all — a number, a keyword, a
dotted list, a vector — pass through as the same object, and nothing
signals."
  (dolist (value (list 42 :null :ls-keyword '(a . b) '(:users . :password)
                       (vector :users :password :eq "ls-pw")))
    (is (eq value (redact-filters value)) "~s" value)))

;;; ---------------------------------------------------------------------------
;;; redact-uri
;;; ---------------------------------------------------------------------------

(test ls-redact-uri-token
  "The token parameter's value is replaced wherever the parameter sits —
first, middle, last, empty — and only it: tokens=, xtoken= and the
uppercase TOKEN= are other parameters and stay, as does a URI with no
query. Non-string input is returned unchanged."
  (flet ((expect (wanted uri)
           (is (string= wanted (redact-uri uri)) "~s" uri)))
    (expect "/api/file?type=todos&path=a.png&token=<redacted>"
      "/api/file?type=todos&path=a.png&token=ls-token-value")
    (expect "/api/file?token=<redacted>&type=todos&path=a.png"
      "/api/file?token=ls-token-value&type=todos&path=a.png")
    (expect "/api/file?type=todos&token=<redacted>&path=a.png"
      "/api/file?type=todos&token=ls-token-value&path=a.png")
    (expect "/api/list?type=todos&token=<redacted>"
      "/api/list?type=todos&token=")
    (expect "/api/file?type=todos&path=a.png&tokens=ls-token-value&xtoken=ls-token-value&TOKEN=ls-token-value"
      "/api/file?type=todos&path=a.png&tokens=ls-token-value&xtoken=ls-token-value&TOKEN=ls-token-value")
    (expect "/api/list" "/api/list")
    (expect "/api/list?" "/api/list?")
    (expect "/x?a=1" "/x?a=1")
    (expect "/x?token=<redacted>" "/x?token"))
  (is (null (redact-uri nil)))
  (is (eq :ls-not-a-uri (redact-uri :ls-not-a-uri))))

(test ls-redact-uri-value-of-credential-lookup
  "The value parameter is replaced only when the same query's type and
field, URL-decoded, name a credential field: a looked-up value
rest-value-id carries. An ordinary field, a missing or unknown type or
field, and every other parameter stay as they were."
  (flet ((expect (wanted uri)
           (is (string= wanted (redact-uri uri)) "~s" uri)))
    (expect "/api/value-id?type=users&field=password&value=<redacted>"
      "/api/value-id?type=users&field=password&value=ls-pw")
    (expect "/api/value-id?type=secrets&field=value&value=<redacted>"
      "/api/value-id?type=secrets&field=value&value=ls-pw")
    (expect "/api/value-id?type=%75sers&field=passw%6Frd&value=<redacted>"
      "/api/value-id?type=%75sers&field=passw%6Frd&value=ls-pw")
    (expect "/api/value-id?type=users&field=name&value=admin"
      "/api/value-id?type=users&field=name&value=admin")
    (expect "/api/value-id?type=secrets&field=name&value=ls-name"
      "/api/value-id?type=secrets&field=name&value=ls-name")
    (expect "/api/value-id?type=nope&field=password&value=ls-pw"
      "/api/value-id?type=nope&field=password&value=ls-pw")
    (expect "/api/value-id?type=users&field=nope&value=ls-pw"
      "/api/value-id?type=users&field=nope&value=ls-pw")
    (expect "/api/value-id?field=password&value=ls-pw"
      "/api/value-id?field=password&value=ls-pw")
    (expect "/api/value-id?type=users&value=ls-pw"
      "/api/value-id?type=users&value=ls-pw")
    (expect "/api/value-id?type=users&field=password&other=ls-pw"
      "/api/value-id?type=users&field=password&other=ls-pw")))

(test ls-redact-uri-filters
  "A percent-encoded filters parameter is replaced whole when one of its
tuples names a credential field and when its JSON is broken, and is
left byte-identical for ordinary tuples and for a bare UUID."
  (flet ((expect (wanted uri)
           (is (string= wanted (redact-uri uri)) "~s" uri)))
    (expect "/api/list?type=users&filters=<redacted>"
      "/api/list?type=users&filters=%5B%5B%22users%22%2C%22password%22%2C%22eq%22%2C%22ls-pw%22%5D%5D")
    (expect "/api/list?type=users&filters=<redacted>&form=list-form"
      "/api/list?type=users&filters=%5B%5B&form=list-form")
    (expect "/api/list?type=users&filters=<redacted>"
      "/api/list?type=users&filters=ls-not-json")
    (expect "/api/list?type=todos&form=list-form&filters=%5B%5B%22todos%22%2C%22name%22%2C%22eq%22%2C%22a%20b%22%5D%5D"
      "/api/list?type=todos&form=list-form&filters=%5B%5B%22todos%22%2C%22name%22%2C%22eq%22%2C%22a%20b%22%5D%5D")
    (expect "/api/list?type=todos&filters=00000000-0000-4000-8000-000000000001"
      "/api/list?type=todos&filters=00000000-0000-4000-8000-000000000001")))

;;; ---------------------------------------------------------------------------
;;; redact-log-plist
;;; ---------------------------------------------------------------------------

(test ls-redact-log-plist-credential-keys
  "The value of a credential key is replaced at the top level, at any
depth, and whatever its type; the other keys and values survive; the
input is not mutated and holds its secrets still."
  (let* ((secret "ls-plist-secret")
         (nested (list :note "keep" :password secret :count 3))
         (input (list :token secret :user "bob" :nested nested
                      :json (format nil "{\"password\":\"~a\"}" secret)
                      :access-token 12345 :refresh-token :ls-keyword
                      :authorization (list secret)))
         (copy (redact-log-plist input)))
    (is (string= *log-redacted* (getf copy :token)))
    (is (string= *log-redacted* (getf (getf copy :nested) :password)))
    (is (string= *log-redacted* (getf copy :json)))
    (is (string= *log-redacted* (getf copy :access-token)))
    (is (string= *log-redacted* (getf copy :refresh-token)))
    (is (string= *log-redacted* (getf copy :authorization)))
    (is (equal "bob" (getf copy :user)))
    (is (equal "keep" (getf (getf copy :nested) :note)))
    (is (eql 3 (getf (getf copy :nested) :count)))
    (is (equal (u:plist-keys input) (u:plist-keys copy)))
    ;; the copy is a copy, the original is as it was
    (is-false (eq copy input))
    (is-false (eq (getf copy :nested) nested))
    (is (string= secret (getf input :token)))
    (is (string= secret (getf (getf input :nested) :password)))
    (is (eql 12345 (getf input :access-token)))
    (is-false (ls-holds secret (prin1-to-string copy)))))

(test ls-redact-log-plist-record-data
  "Record :data beside a sibling :type or :type-key has its credential
fields replaced — :users :password, :secrets :value — while its other
fields stay: :secrets :name and :description, an unknown field. A :data
without a type, or of an unknown type, is walked only by key."
  (flet ((redacted (plist) (redact-log-plist plist)))
    (let ((copy (redacted (list :type "users"
                                :data (list :name "bob" :password "ls-pw"
                                       :email "bob@x")))))
      (is (equal "bob" (u:tree-get copy :data :name)))
      (is (equal "bob@x" (u:tree-get copy :data :email)))
      (is (equal *log-redacted* (u:tree-get copy :data :password))))
    (let ((copy (redacted (list :type-key :settings
                                :data (list :user "bob" :current-password "ls-old"
                                       :new-password "ls-new"
                                       :display-name "Bob")))))
      (is (equal *log-redacted* (u:tree-get copy :data :current-password)))
      (is (equal *log-redacted* (u:tree-get copy :data :new-password)))
      (is (equal "Bob" (u:tree-get copy :data :display-name))))
    (let ((copy (redacted (list :type "secrets"
                                :data (list :name "ls-name" :value "ls-value"
                                       :description "ls-description")))))
      (is (equal *log-redacted* (u:tree-get copy :data :value)))
      (is (equal "ls-name" (u:tree-get copy :data :name)))
      (is (equal "ls-description" (u:tree-get copy :data :description))))
    (let ((copy (redacted (list :type "todos"
                                :data (list :name "ls-name" :value "ls-value")))))
      (is (equal "ls-name" (u:tree-get copy :data :name)))
      (is (equal "ls-value" (u:tree-get copy :data :value))))
    (let ((copy (redacted (list :data (list :name "ls-name" :value "ls-value")))))
      (is (equal "ls-value" (u:tree-get copy :data :value)))
      (is (equal "ls-name" (u:tree-get copy :data :name))))))

(test ls-redact-log-plist-single-value
  "A single :value is replaced only beside a :type / :type-key and a
:field / :field-key naming a credential field — the wire spelling
rest-value-id logs and the internal one valid-value-type and db-value
log — and survives beside an ordinary field, an unknown one, or no
context."
  (flet ((value (plist) (getf (redact-log-plist plist) :value)))
    (is (equal *log-redacted* (value (list :type "users" :field "password"
                                    :value "ls-pw"))))
    (is (equal *log-redacted* (value (list :type-key :users :field-key :password
                                    :value "ls-pw"))))
    (is (equal *log-redacted* (value (list :type "secrets" :field "value"
                                    :value "ls-secret"))))
    (is (equal *log-redacted* (value (list :type-key :secrets :field-key :value
                                    :value 42))))
    (is (equal "bob" (value (list :type "users" :field "name" :value "bob"))))
    (is (equal "ls-pw" (value (list :type "users" :field "nope" :value "ls-pw"))))
    (is (equal "ls-pw" (value (list :type "nope" :field "password" :value "ls-pw"))))
    (is (equal "ls-pw" (value (list :field "password" :value "ls-pw"))))
    (is (equal "ls-pw" (value (list :type "users" :value "ls-pw"))))
    (is (equal "ls-pw" (value (list :value "ls-pw"))))))

(test ls-redact-log-plist-filters-keys
  "The three keys a filters value rides — :filters, :filters-json and
:filter — go through redact-filters at the top level and inside
:details; a filters value naming no credential field stays the same
object."
  (dolist (key '(:filters :filters-json :filter))
    (let ((secret (list key '(:users :password :eq "ls-pw"))))
      (is (equal *log-redacted* (getf (redact-log-plist secret) key))))
    (let ((text "[[\"users\",\"password\",\"eq\",\"ls-pw\"]]"))
      (is (equal *log-redacted*
                (getf (redact-log-plist (list key text)) key))))
    (let ((ordinary (list :todos :name :eq "x"))
          (json "[[\"todos\",\"name\",\"eq\",\"x\"]]"))
      (is (eq ordinary (getf (redact-log-plist (list key ordinary)) key)))
      (is (eq json (getf (redact-log-plist (list key json)) key))))
    (let ((copy (redact-log-plist
                  (list :in "abort-request"
                        :details (list :type "users" key
                                 '((:todos :name :eq "x")
                                   (:users :password :eq "ls-pw")))))))
      (is (equal *log-redacted* (u:tree-get copy :details key))))))

(test ls-redact-log-plist-values-that-stay
  "Dotted lists, vectors, objects and nil are values: the same object
comes back, nothing signals, and a list that is no plist is walked
element by element; nil and a plist are copies with their keys in
order."
  (let* ((dotted '(a . b))
         (dotted-pair (list* :a :b :c))
         (vector (vector 1 2 3))
         (object (make-hash-table))
         (input (list :dotted dotted :pair dotted-pair :vector vector
                      :object object :nil nil :flag t :number 7
                      :list (list (list :token "ls-t") "keep")))
         (copy (redact-log-plist input)))
    (is (eq dotted (getf copy :dotted)))
    (is (eq dotted-pair (getf copy :pair)))
    (is (eq vector (getf copy :vector)))
    (is (eq object (getf copy :object)))
    (is (null (getf copy :nil)))
    (is (eq t (getf copy :flag)))
    (is (eql 7 (getf copy :number)))
    (is (equal *log-redacted* (getf (first (getf copy :list)) :token)))
    (is (equal "keep" (second (getf copy :list))))
    (is (equal "ls-t" (getf (first (getf input :list)) :token)))
    (is (equal (u:plist-keys input) (u:plist-keys copy)))
    (is-false (eq (getf copy :list) (getf input :list)))
    ;; a node that is a value, not a plist, is that same value
    (is (eq dotted (redact-log-plist dotted)))
    (is (eq vector (redact-log-plist vector)))
    (is (equal '(1 2 3) (redact-log-plist '(1 2 3)))))
  (is (null (redact-log-plist nil)))
  (is (equal *log-redacted*
            (getf (redact-log-plist (list :keep "k" :token "ls-t")) :token)))
  (is (equal (list :keep "k" :password *log-redacted*)
    (redact-log-plist (list :keep "k" :password "ls-pw"))))
  (is (equal '(:keep "k" :password nil)
    (redact-log-plist (list :keep "k" :password nil)))))

;;; ---------------------------------------------------------------------------
;;; The report funnel (report-e / report-ve → guru-meditation-number)
;;; ---------------------------------------------------------------------------

(test ls-report-funnel-redacts-credential-value
  "A report-ve carrying a credential field's value writes neither the
value nor a message quoting it, and keeps the nonsecret context — the
type, the field, the expected type. valid-value-type's message for a
credential field stops at the expected type; an ordinary field's
message still shows the value it got."
  (dolist (case (list (list :settings :new-password :ls-report-secret
                            ":SETTINGS" ":NEW-PASSWORD" ":PASSWORD")
                      (list :users :password :ls-report-second
                            ":USERS" ":PASSWORD" ":PASSWORD")
                      (list :secrets :value '(1 2 3)
                            ":SECRETS" ":VALUE" ":TEXT")))
    (destructuring-bind (type field value &rest names) case
      (multiple-value-bind (text message)
          (ls-capture :debug
            (lambda ()
              (ls-signal (lambda () (valid-value-type type field value)))))
        (is-true (stringp message))
        (dolist (name names)
          (is-true (ls-holds name message)))
        (is-false (ls-lines-with text (princ-to-string value)))
        (is-false (ls-holds (princ-to-string value) message)
                  "the message never quotes the value")
        (let ((entry (first (ls-by-in text "valid-value-type"))))
          (is-true (and entry (equal "valid-value-type" (ls-in entry))))
          (is (equal *log-redacted* (ls-field entry "message" "value")))
          (is (equal (format nil "~a" type) (ls-field entry "message" "type-key")))
          (is (equal (format nil "~a" field) (ls-field entry "message" "field-key")))
          (is-true (ls-holds (subseq message 0 (min 40 (length message)))
                             (ls-field entry "message" "error")))))))
  (multiple-value-bind (text message)
      (ls-capture :debug
        (lambda ()
          (ls-signal (lambda () (valid-value-type :todos :points "ls-ordinary")))))
    (is-true (ls-holds "Expected type :INTEGER, but got value \"ls-ordinary\""
                       message))
    (is (equal "ls-ordinary"
      (ls-field (first (ls-by-in text "valid-value-type")) "message" "value")))
    (is-false (ls-lines-with text *log-redacted*))))

(test ls-validation-error-string-suppresses-credential-echo
  "validation-error-string — every validation hook's message — never
echoes a credential field's value, not even its twenty characters: a
bad password or Secrets value is named by its field alone. An ordinary
field keeps today's message, the twenty-character echo with its
ellipsis included."
  (is (equal "user password is not a valid password."
    (validation-error-string :users :password "ls-pw" "is not a valid password.")))
  (is (equal "user password is required."
    (validation-error-string :users :password "" "is required.")))
  (is (equal "secret value is required."
    (validation-error-string :secrets :value "ls-secret-value" "is required.")))
  (is (equal "setting new-password must be a valid :PASSWORD."
    (validation-error-string :settings :new-password 4711
      "must be a valid :PASSWORD.")))
  (is (equal "todo name \"short name\" is required."
    (validation-error-string :todos :name "short name" "is required.")))
  (let ((long "abcdefghijklmnopqrstuvwxyz"))
    (is (equal "todo name \"abcdefghijklmnopqrst...\" is required."
      (validation-error-string :todos :name long "is required."))))
  (is (equal "todo points is required."
    (validation-error-string :todos :points nil "is required."))))

(test ls-valid-filter-credential-arms
  "valid-filter, arm by arm, for a filter on a credential field: a
wrong-typed value takes the filter-value-type-p arm, whose signalled
message and :error string omit the value and still name the type, the
field and the expected type, and whose captured line has no :filter
key; a malformed list takes a shape arm, whose message names the type,
the field and the element count instead of the tuple and whose captured
line carries :filter redacted. An ordinary field's messages are what
they were."
  ;; the filter-value-type-p arm: the value reaches neither the
  ;; message nor the log plist
  (multiple-value-bind (text message)
      (ls-capture :debug
        (lambda ()
          (ls-signal
            (lambda () (valid-filter '(:settings :new-password :eq :ls-wrong-typed))))))
    (is-true (ls-holds "Invalid value type for field :SETTINGS :NEW-PASSWORD" message))
    (is-true (ls-holds "Expected a value of type :PASSWORD." message))
    (is-false (ls-holds "ls-wrong-typed" message))
    (is-false (ls-holds "got value" message))
    (is-false (ls-lines-with text "ls-wrong-typed"))
    (let ((entry (first (ls-by-in text "valid-filter"))))
      (is-true entry)
      (is-false (gethash "filter" (gethash "message" entry)))
      (is-true (ls-holds "Expected a value of type :PASSWORD."
                         (ls-field entry "message" "error")))))
  ;; the :in / :not-in spelling of the same arm
  (multiple-value-bind (text message)
      (ls-capture :debug
        (lambda ()
          (ls-signal
            (lambda ()
              (valid-filter (list :secrets :value :in :ls-wrong-typed))))))
    (is-true (ls-holds "Expected a non-empty list of values of type :TEXT." message))
    (is-false (ls-holds "ls-wrong-typed" message))
    (is-false (ls-lines-with text "ls-wrong-typed"))
    (is-false (gethash "filter"
                 (gethash "message" (first (ls-by-in text "valid-filter"))))))
  ;; the shape arm: a tuple that names a credential field and is not
  ;; four elements long
  (dolist (case (list
                  (list '(:users :password :eq "ls-shape-secret" :extra) "5")
                  (list '(:users :password :eq) "3")
                  (list '("secrets" "value") "2")))
    (destructuring-bind (filter count) case
      (multiple-value-bind (text message)
          (ls-capture :debug
            (lambda () (ls-signal (lambda () (valid-filter filter)))))
        (is-true (ls-holds (format nil "Filter on ~s ~s with ~a element~:p"
                           (first filter) (second filter) count)
                           message))
        (is-true (ls-holds "does not have 4 elements" message))
        (is-false (ls-holds "ls-shape-secret" message))
        (is-false (ls-lines-with text "ls-shape-secret"))
        (let ((entry (first (ls-by-in text "valid-filter"))))
          (is-true entry)
          (is (equal *log-redacted* (ls-field entry "message" "filter")))
          (is (equal (format nil "~a" (first filter))
                     (ls-field entry "message" "type-key")))
          (is (equal (format nil "~a" (second filter))
                     (ls-field entry "message" "field-key")))
          (is (equal count (ls-field entry "message" "count")))))))
  ;; an ordinary field: today's messages, value and all. The shape arm
  ;; prints the tuple in its message, and the tuple rides the line
  ;; under :filter as it was.
  (multiple-value-bind (text message)
      (ls-capture :debug
        (lambda ()
          (ls-signal
            (lambda () (valid-filter '(:todos :name :eq "ls-ordinary" :extra))))))
    (is-true (ls-holds "Filter (:TODOS :NAME :EQ \"ls-ordinary\" :EXTRA) does not have 4 elements."
                       message))
    (is-true (ls-lines-with text "ls-ordinary"))
    (is-false (ls-lines-with text *log-redacted*))
    (is-true (find "ls-ordinary"
                   (ls-field (first (ls-by-in text "valid-filter"))
                     "message" "filter")
                   :test #'string=)))
  ;; the filter-value-type-p arm: the message alone carries the value
  (multiple-value-bind (text message)
      (ls-capture :debug
        (lambda ()
          (ls-signal
            (lambda () (valid-filter '(:todos :points :eq "ls-ordinary"))))))
    (is-true (ls-holds "Invalid value type for field :TODOS :POINTS. Expected a value of type :INTEGER, but got value \"ls-ordinary\"."
                       message))
    (is-true (ls-lines-with text "ls-ordinary"))
    (is-false (ls-lines-with text *log-redacted*))
    (is-false (gethash "filter"
                 (gethash "message" (first (ls-by-in text "valid-filter"))))))
  ;; the "not a list" arm: today's message — a value that is not a
  ;; list names no field, so it is printed. Under :filter the funnel
  ;; applies the filters rule as to any value: a string that is neither
  ;; a bare UUID nor a JSON array is replaced whole, and any other atom
  ;; rides the line as it is.
  (multiple-value-bind (text message)
      (ls-capture :debug
        (lambda () (ls-signal (lambda () (valid-filter "ls-ordinary")))))
    (is-true (ls-holds "Filter \"ls-ordinary\" is not a list." message))
    (is-true (ls-holds "Filter \"ls-ordinary\" is not a list."
                       (ls-field (first (ls-by-in text "valid-filter"))
                         "message" "error")))
    (is (equal *log-redacted*
            (ls-field (first (ls-by-in text "valid-filter"))
              "message" "filter"))))
  (multiple-value-bind (text message)
      (ls-capture :debug
        (lambda () (ls-signal (lambda () (valid-filter 42)))))
    (is-true (ls-holds "Filter 42 is not a list." message))
    (is (equal "42"
            (ls-field (first (ls-by-in text "valid-filter"))
              "message" "filter")))
    (is-false (ls-lines-with text *log-redacted*))))

;;; ---------------------------------------------------------------------------
;;; The abort funnel
;;; ---------------------------------------------------------------------------

(test ls-abort-funnel-redacts
  "abort-request logs a redacted copy of its details — a token, record
data carrying a password field's value, a raw JSON body — and throws
the response built from the originals, with the nonsecret context
intact on the line."
  (let ((token "ls-abort-token")
        (password "ls-abort-password")
        (body "{\"password\":\"ls-abort-body\"}"))
    (multiple-value-bind (text response)
        (ls-capture :debug
          (lambda ()
            (let ((h:*reply* (make-instance 'h:reply)))
              (catch (find-symbol "HANDLER-DONE" :hunchentoot)
                (abort-request 400 "ls probe"
                  (list :token token :type "users"
                    :data (list :name "bob" :password password)
                    :json body))
                :no-throw))))
      ;; the abort threw the response, and it carries the originals
      (is-false (eq :no-throw response))
      (is-true (stringp response))
      (is-true (and (search token response) (search password response)
                 (search "ls-abort-body" response)))
      ;; the error line: redacted, and still saying what happened
      (is-false (ls-lines-with text token))
      (is-false (ls-lines-with text password))
      (is-false (ls-lines-with text "ls-abort-body"))
      (let ((entry (ls-abort-entry text)))
        (is-true entry)
        (is (equal "abort-request" (ls-in entry)))
        (is (equal "400" (ls-field entry "message" "error-code")))
        (is (equal "ls probe" (ls-field entry "message" "reason")))
        (is (equal *log-redacted* (ls-field entry "message" "details" "token")))
        (is (equal *log-redacted* (ls-field entry "message" "details" "json")))
        (is (equal "users" (ls-field entry "message" "details" "type")))
        ;; the record data is one string on the line: bob stays, the
        ;; password does not
        (let ((data (ls-field entry "message" "details" "data")))
          (is-true (and (stringp data) (search "bob" data)))
          (is-true (and (stringp data) (search *log-redacted* data))))))))

(test ls-abort-funnel-filters-keys
  "Every key a handler gives a filters value reaches the abort line
redacted when the value names a credential field: the raw GET text
under :filters, the broken text under :filters-json, a parsed tuple
under :filters, and one tuple under :filter."
  (dolist (case (list
                  (list :filters
                    "[[\"users\",\"password\",\"eq\",\"ls-filters-secret\"]]")
                  (list :filters-json "ls-broken-filters-secret")
                  (list :filters
                    '((:users :password :eq "ls-filters-secret")))
                  (list :filter
                    '(:users :password :eq "ls-filters-secret"))))
    (destructuring-bind (key value) case
      (multiple-value-bind (text response)
          (ls-capture :debug
            (lambda ()
              (let ((h:*reply* (make-instance 'h:reply)))
                (catch (find-symbol "HANDLER-DONE" :hunchentoot)
                  (abort-request 400 "ls probe" (list :type "users" key value))
                  :no-throw))))
        (is-false (ls-lines-with text "ls-filters-secret") "~a" key)
        (is-false (ls-lines-with text "ls-broken-filters-secret") "~a" key)
        (is (equal *log-redacted*
                  (ls-field (ls-abort-entry text) "message" "details"
                    (format nil "~(~a~)" key))))
        ;; the response is the caller's, unredacted
        (is-true (and (stringp response) (search "ls-" response)))))))

;;; ---------------------------------------------------------------------------
;;; The access line and the error funnels over the live server
;;; ---------------------------------------------------------------------------

(test ls-http-query-token
  "The token the client puts in /api/file's query — the live credential
of web/src/ImageWidgets.tsx — reaches no captured line at any severity:
the access line's URI carries token=<redacted>, whatever the handler
answers. A live token riding a request that succeeds is hidden the same
way, on an info access line."
  (let ((garbage "ls-query-garbage-token")
        (jwt (ls-admin-token)))
    (multiple-value-bind (text response)
        (ls-capture :debug
          (lambda ()
            (http-get (make-url "/api/file" :type "todos"
                        :path "ls-missing.png" :token garbage))))
      (is (equal 401 (getf response :code)))
      (is (equal "invalid token" (u:tree-get response :data :error)))
      (is (member "/api/file?type=todos&path=ls-missing.png&token=<redacted>"
                  (ls-uris text) :test #'string=))
      (is-false (ls-lines-with text garbage)))
    (multiple-value-bind (text response)
        (ls-capture :debug
          (lambda ()
            (ls-http (make-url "/api/list" :type "todos" :token jwt) :token jwt)))
      (is (equal 200 (getf response :code)))
      (is (member "/api/list?type=todos&token=<redacted>" (ls-uris text)
                  :test #'string=))
      (is-true (some (lambda (entry) (equal "info" (ls-severity entry)))
                  (ls-by-in text "acceptor-log-access")))
      (is-false (ls-lines-with text jwt)))))

(test ls-http-expired-and-malformed-tokens
  "An expired and a malformed access token each answer 401 with a
static message and the condition's type in place of the third-party
text that quoted the token, and the token is on no captured line."
  (let ((expired (issue-jwt "access" (a:get-id *rbac* "users" "admin") -3600))
        (malformed "ls-not-a-jwt.token"))
    (dolist (case (list (list expired "token expired" "jwt-claims-expired")
                        (list malformed "invalid token" "jws-invalid-format")))
      (destructuring-bind (token error condition-type) case
        (multiple-value-bind (text response)
            (ls-capture :debug
              (lambda ()
                (ls-http (make-url "/api/list" :type "todos") :token token)))
          (is (equal 401 (getf response :code)) "~a" error)
          (is (equal error (u:tree-get response :data :error)) "~a" error)
          (is (equal "access" (u:tree-get response :data :details :type)))
          (is-true (ls-holds condition-type (u:tree-get response :data :details :condition)))
          (is-false (ls-lines-with text token) "~a: the token is on no line" error)
          (is-true (ls-holds condition-type
                       (ls-field (ls-abort-entry text) "message" "details" "condition"))))))))

(test ls-http-malformed-body
  "A malformed JSON body holding a password does not put that body in
the log at any severity: the 400's line carries the :json key
redacted, while the response still returns the original body."
  (let ((secret "ls-body-secret"))
    (multiple-value-bind (text response)
        (ls-capture :debug
          (lambda ()
            (ls-http (make-url "/api/insert")
              :content (format nil
                          "{\"type\":\"users\",\"data\":{\"name\":\"ls-x\",\"password\":\"~a\""
                          secret))))
      (is (equal 400 (getf response :code)))
      (is (equal "Invalid JSON in request body."
        (u:tree-get response :data :details :reason)))
      (is-true (and (stringp (u:tree-get response :data :details :json))
                 (ls-holds secret (u:tree-get response :data :details :json))))
      (is-false (ls-lines-with text secret))
      (is (equal *log-redacted*
                (ls-field (ls-abort-entry text) "message" "details" "json"))))))

(test ls-http-failing-secrets-write
  "A failing Secrets write does not log its value at any severity: the
400's line carries the record with :value redacted and the other fields
intact, and the response still names the fault to the caller."
  (let ((secret "ls-secret-value"))
    (multiple-value-bind (text response)
        (ls-capture :debug
          (lambda ()
            (ls-http (make-url "/api/insert")
              :token (ls-admin-token)
              :content (format nil "{\"type\":\"secrets\",\"data\":{\"name\":\"ls-secret-name\",\"value\":\"~a\",\"bogus\":\"x\"}}"
                          secret))))
      (is (equal 400 (getf response :code)))
      (is-true (ls-holds "Unknown field key :BOGUS" (u:tree-get response :data :error)))
      (is (equal secret (u:tree-get response :data :details :data :value)))
      (is-false (ls-lines-with text secret))
      (let ((entry (ls-abort-entry text)))
        (is (equal "secrets" (ls-field entry "message" "details" "type")))
        (let ((data (ls-field entry "message" "details" "data")))
          (is-true (and (stringp data) (search "ls-secret-name" data)))
          (is-true (and (stringp data) (search *log-redacted* data))))))))

(test ls-http-value-id-lookup
  "A GET /api/value-id lookup on a credential field logs
value=<redacted> on its access line, whatever it answers — the looked-up
value is on no line of severity info or above. An ordinary field's
lookup is logged as it was."
  (let ((secret "ls-pw-lookup-secret"))
    (multiple-value-bind (text response)
        (ls-capture :debug
          (lambda ()
            (ls-http (make-url "/api/value-id" :type "users" :field "password"
                        :value secret)
              :token (ls-admin-token))))
      (is (equal 200 (getf response :code)))
      (is (equal "/api/value-id?type=users&field=password&value=<redacted>"
        (first (ls-uris text))))
      (is-false (ls-unsafe-lines text (list secret))))
    (multiple-value-bind (text response)
        (ls-capture :debug
          (lambda ()
            (ls-http (make-url "/api/value-id" :type "users" :field "name"
                        :value "admin")
              :token (ls-admin-token))))
      (is (equal 200 (getf response :code)))
      (is-true (uuid-p (u:tree-get response :data :result)))
      (is (equal "/api/value-id?type=users&field=name&value=admin"
        (first (ls-uris text)))))))

(test ls-http-list-filters-on-credential-field
  "A GET /api/list whose filters parameter names a credential field
logs filters=<redacted> on its access line and the operand on no line
of severity info or above; and when another tuple in the same
parameter makes the request fail, the error line's :filters is
redacted too."
  (let ((secret "ls-filter-secret"))
    (multiple-value-bind (text response)
        (ls-capture :debug
          (lambda ()
            (ls-http (ls-url "/api/list"
                       (format nil "type=users&filters=~a"
                         (h:url-encode
                           (format nil "[[\"users\",\"password\",\"eq\",\"~a\"]]" secret))))
              :token (ls-admin-token))))
      (is (equal 200 (getf response :code)))
      (is (equal "/api/list?type=users&filters=<redacted>" (first (ls-uris text))))
      (is-false (ls-unsafe-lines text (list secret))))
    (multiple-value-bind (text response)
        (ls-capture :debug
          (lambda ()
            (ls-http (ls-url "/api/list"
                       (format nil "type=users&filters=~a"
                         (h:url-encode
                           (format nil "[[\"users\",\"password\",\"eq\",\"~a\"],[\"todos\",\"points\",\"eq\",\"ls-not-a-number\"]]"
                             secret))))
              :token (ls-admin-token))))
      (is (equal 400 (getf response :code)))
      (is-false (ls-unsafe-lines text (list secret)))
      (is (equal *log-redacted*
                (ls-field (ls-abort-entry text) "message" "details" "filters"))))))

(test ls-http-broken-filters-parameter
  "A broken filters parameter, sent in a hand-built URL, answers 400
with its text on no captured line at any severity: the access line
shows filters=<redacted> and the error line's :filters-json is
redacted, while the response still returns the text."
  (let ((broken "ls-broken-filters-text"))
    (multiple-value-bind (text response)
        (ls-capture :debug
          (lambda ()
            (ls-http (ls-url "/api/list" (format nil "type=todos&filters=~a" broken))
              :token (ls-admin-token))))
      (is (equal 400 (getf response :code)))
      (is (equal "Invalid JSON in filters parameter."
        (u:tree-get response :data :details :reason)))
      (is (equal broken (u:tree-get response :data :details :filters-json)))
      (is-false (ls-lines-with text broken))
      (is (equal "/api/list?type=todos&filters=<redacted>" (first (ls-uris text))))
      (is (equal *log-redacted*
                (ls-field (ls-abort-entry text) "message" "details" "filters-json"))))))
