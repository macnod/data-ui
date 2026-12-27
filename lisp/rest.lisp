(in-package :data-ui)

;; Environment variables
(defparameter *http-host* (u:getenv "HTTP_HOST" :default "127.0.0.1"))
(defparameter *http-port* (u:getenv "HTTP_PORT" :default 8080 :type :integer))
(defparameter *web-directory* (u:getenv "WEB_DIRECTORY" :default "/app/web"))
(defparameter *jwt-secret*
  (b:string-to-octets (u:getenv "JWT_SECRET" :default "32-char secret")))

;; Constants

;; Global variables
(defparameter *guest* "guest")
(defparameter *favicon* (u:join-paths *web-directory* "favicon.ico"))
(defvar *http-server* nil)

;;
;; BEGIN Custom Hunchentoot acceptor
;; For plog logging
;;
(defclass fs-acceptor (h:easy-acceptor)
  ())

(defmethod h:acceptor-log-access ((acceptor fs-acceptor) &key return-code)
  "Override to route access logs through pl:plog."
  (let* ((code (h:return-code*))
          ;; redact-uri: the client puts a live token in /api/file's
          ;; query (web/src/ImageWidgets.tsx fileUrl), a looked-up value
          ;; in /api/value-id's, and a successful request logs at :info.
          (uri (redact-uri (h:request-uri*)))
          (health-log (equal uri "/health"))
          (log-severity (cond
                          (health-log :debug)
                          ((< code 300) :info)
                          ((< code 500) :warn)
                          (t :error))))
    (unless (and health-log *log-suppress-health*)
      (pl:plog log-severity
        (list
          :in "acceptor-log-access"
          :type "access"
          :client (h:real-remote-addr)
          :hop (h:remote-addr*)
          :server (h:local-addr*)
          :host (h:host)
          :method (h:request-method*)
          :uri uri
          :status (or return-code code)
          :content-length (or (h:content-length*) 0)
          :content-type (or (h:content-type*) "")
          :referer (or (h:referer) "")
          :agent (or (h:user-agent) ""))))))

(defmethod h:acceptor-log-message ((acceptor fs-acceptor)
                                    log-level
                                    format-string &rest format-arguments)
  (let* ((log-severity (case log-level
                         (:error :error)
                         (:warning :warn)
                         (:info :info)
                         (t :debug)))
          (message (apply #'format (append (list nil format-string) format-arguments))))
    (pl:plog log-severity (list :in "acceptor-log-message" :text message))))

;;
;; BEGIN Interim request serialization
;; (todo "Interim request serialization" in the Data UI Backlog)
;; Run at most one dispatched request at a time per process; only the
;; exact /health script name bypasses the gate, so liveness probes
;; keep answering while a real request holds the lock. Both MP4 routes
;; authorize and open under the gate; only the transfer runs after it.
;; Async workers, REPL activity, and other processes are not covered.
;; Remove when "Deadlock under concurrent requests" is fixed. Keep
;; the mutex in a defvar so a reload cannot replace a lock an
;; in-flight request still holds.
;;
(defvar *request-serialization-mutex*
  (sb-thread:make-mutex :name "data-ui-request-serialization"))

(defvar *request-serialization-test-hook* nil
  "Function called with the request after the serialization mutex is
acquired and before dispatch. NIL in production; tests setf it for
deterministic server-thread control. Global (not dynamically bound)
because Hunchentoot handlers run on worker threads that would not see
a client-thread let binding.")

(defvar *request-serialization-entered-count* 0)

(defvar *request-serialization-counter-mutex*
  (sb-thread:make-mutex :name "data-ui-request-serialization-counter"))

(defun request-serialization-entered-count ()
  ":private: Synchronized read of the number of requests that have
entered dispatch and not yet released the serialization gate (the
pre-mutex queue signal the tests poll)."
  (sb-thread:with-mutex (*request-serialization-counter-mutex*)
    *request-serialization-entered-count*))

(defun update-request-serialization-entered-count (delta)
  ":private: Add DELTA to the entered-dispatch counter under the
counter lock (acquired, used, released — never held across the
serialization gate). Its only caller is the gate method below."
  (sb-thread:with-mutex (*request-serialization-counter-mutex*)
    (incf *request-serialization-entered-count* delta)))

(defmethod h:acceptor-dispatch-request ((acceptor fs-acceptor) request)
  (when (equal (h:script-name request) "/health")
    (return-from h:acceptor-dispatch-request (call-next-method)))
  (update-request-serialization-entered-count 1)
  (let ((response
          (unwind-protect
              (sb-thread:with-mutex (*request-serialization-mutex*)
                (when *request-serialization-test-hook*
                  (funcall *request-serialization-test-hook* request))
                (call-next-method))
            ;; Also runs on abort-request-handler's handler-done throw.
            (update-request-serialization-entered-count -1))))
    (if (mp4-transfer-p response)
      (funcall (mp4-transfer-send response))
      response)))
;;
;; END Interim request serialization
;;
;;
;; END Custom Hunchentoot acceptor
;;

;; Where Hunchentoot should store temporary files during uploads
(setf h:*tmp-directory* *temp-directory*)

;;
;; BEGIN JWT Token
;;

(defun issue-jwt (type user-id expiration-seconds)
  ":private: Issue a JWT token of the specifiied type for a user."
  (let* ((claims `(("sub" . ,user-id)
                    ("exp" . ,(+ (dt:universal-time-to-unix-time)
                                expiration-seconds))
                    ("type" . ,type))))
    (j:encode :hs256 *jwt-secret* claims)))

(defun issue-access-token (user-id &optional (expiration-seconds 3600))
  ":private: Issue a JWT access token for a user."
  (issue-jwt "access" user-id expiration-seconds))

(defun issue-refresh-token (user-id &optional (expiration-seconds (* 24 3600 7)))
  ":private: Issue a JWT refresh token for a user."
  (issue-jwt "refresh" user-id expiration-seconds))

(defun validate-jwt (token type)
  ":private: Validate a JWT token of the given type. Returns username if JWT
token validates and user exists. Otherwise, logs a message and returns NIL."
  (handler-case
    (multiple-value-bind (claims headers sig)
      (jose:decode :hs256 *jwt-secret* token)
      (declare (ignore headers sig))
      (when claims
        (let* ((user-id (cdr (assoc "sub" claims :test #'string=)))
                (token-type (cdr (assoc "type" claims :test #'string=)))
                (user (when user-id
                        (handler-case
                          (a:get-value *rbac* "users" "user_name" "id" user-id)
                          (error (e)
                            (pl:pwarn :in "validate-jwt"
                              :status "error looking up user id in database"
                              :user-id user-id
                              :condition (princ-to-string e)))))))
          (cond
            ((not (equal token-type type))
              (pl:pwarn :in "validate-jwt"
                :status "invalid token type"
                :expected-type type
                :actual-type token-type
                :claims claims)
              nil)
            ((not user-id)
              (pl:pwarn :in "validate-jwt"
                :status "missing user id in token"
                :claims claims)
              nil)
            ((not user)
              (pl:pwarn :in "validate-jwt"
                :status "user id not found in database"
                :user-id user-id)
              nil)
            (t user)))))
    (jose/errors:jwt-claims-expired (e)
      ;; The message is static and the details carry the condition's
      ;; type, never its text: jose's own printout quotes the token.
      (abort-auth "token expired" :type type :condition (type-of e)))
    (error (e)
      (abort-auth "invalid token" :type type :condition (type-of e)))))

(defun validate-access-token (token)
  ":private: Validate a JWT access token. Returns username if JWT token
validates and user exists. Otherwise, logs a message and returns NIL."
  (validate-jwt token "access"))

(defun validate-refresh-token (token)
  ":private: Validate a JWT refresh token. Returns username if JWT token
validates and user exists. Otherwise, logs a message and returns NIL."
  (validate-jwt token "refresh"))

;;
;; END JWT Token
;;

(defun get-bearer-token ()
  "Extracts the JWT from the Authorization: Bearer header."
  (let* ((auth (h:header-in* "Authorization"))
         (bearer (and auth (u:starts-with auth "Bearer ") t)))
    ;; :present says a header came and :bearer that it was a Bearer one;
    ;; neither the header nor the token is logged.
    (pl:pdebug :in "get-bearer-token" :present (and auth t) :bearer bearer)
    (when bearer
      (u:trim (subseq auth 7)))))

(defun get-access-token ()
  "Extract JWT from Bearer header or ?token= query parameter.
  Returns the token string or NIL."
  (or (get-bearer-token)
      (h:get-parameter "token")))

(defun current-user (&optional required-roles)
  "Returns (VALUES USER ALLOWED REQUIRED-ROLES).
  - USER is the authenticated user or *GUEST* if no valid token.
  - ALLOWED is T if the user has at least one of the REQUIRED-ROLES.
  - REQUIRED-ROLES is the same as what was passed in, for convenience."
  (let* ((token (get-bearer-token))
          (user (if token (validate-access-token token) *guest*))
          (user-roles (when user (a:list-user-role-names *rbac* user)))
          (allowed (if required-roles
                     (u:has-some required-roles user-roles)
                     t)))
    ;; The token itself is never logged: :token-present says one came.
    (pl:pdebug :in "current-user" :token-present (and token t) :user user
      :user-roles user-roles
      :required-roles required-roles :allowed allowed)
    (unless user
      (abort-auth "Invalid or expired token."))
    (values user allowed required-roles)))

(defun store-token (username token)
  ":private: Store the JWT token in the database."
  (handler-case
    (let ((id (be-value-id :tokens :user username "admin"))
           (data `(:user ,username :value ,token)))
      (if id
        (be-update :tokens id data "admin")
        (be-insert-internal :tokens data "admin")))
    (error (e)
      ;; Neither the token nor its duplicate rides the error details.
      (abort-error e :reason "Error storing token in database."
        :username username))))

(defun make-json-error (status-code error-string &optional details-plist)
  (let ((errors (cond ((listp error-string)
                        (format nil "~{~a~^ ~}." error-string))
                  ((stringp error-string)
                    error-string)
                  (t (format nil "Bad error string: ~s"
                       error-string)))))
    (setf (h:content-type*) "application/json")
    (setf (h:return-code*) status-code)
    (plist-to-json
      (add-to-plist
        (list
          :status "fail"
          :status-code status-code
          :error errors)
        (when details-plist
          (list :details details-plist))))))

(defun render-output (result)
  (setf (h:content-type*) "application/json")
  (plist-to-json (list
                   :status "success"
                   :result result)))

(defun require-auth (&optional required-roles)
  "Returns the current user if authorized.
   Otherwise aborts the request with 401 or 403."
  ;; The following two lines are temporary, until I implement the login
  ;; endpoint. As soon as I've done that, I need to remove these two lines
  ;; and uncomment the lines that follow.
  (handler-case
    (multiple-value-bind (user allowed required)
      (current-user required-roles)
      (pl:pdebug :in "require-auth" :user user :allowed allowed :required required)
      (cond
        ((not (stringp (get-bearer-token)))
          (abort-auth "Missing or invalid token"))
        ((not allowed)
          (abort-auth "User does not have required roles"
            :user user :required-roles required-roles))
        ((not user)
          (abort-auth "User not found"
            :user user :required-roles required-roles))
        (t user)))
    (error (e)
      (abort-auth e :reason "error during authentication"
        :required-roles required-roles))))

(defun require-auth-with-query-token (&optional required-roles)
  "Like require-auth, but also accepts JWT via ?token= query param.
  For endpoints that need browser-native loading (e.g. <img src>)."
  (handler-case
    (multiple-value-bind (user allowed required)
      (let* ((token (get-access-token))
             (user (if token
                     (validate-access-token token)
                     *guest*))
             (user-roles (when user
                          (a:list-user-role-names *rbac* user)))
             (allowed (if required-roles
                        (u:has-some required-roles user-roles)
                        t)))
        (unless user
          (abort-auth "Invalid or expired token."))
        (values user allowed required-roles))
      (cond
        ((not (get-access-token))
          (abort-auth "Missing or invalid token"))
        ((not allowed)
          (abort-auth "User does not have required roles"
            :user user :required-roles required-roles))
        ((not user)
          (abort-auth "User not found"
            :user user :required-roles required-roles))
        (t user)))
    (error (e)
      (abort-auth e :reason "error during authentication"
        :required-roles required-roles))))

(defun abort-request (error-code message &optional details-plist)
  (let ((details (loop for key in details-plist by #'cddr
                   for val in (cdr details-plist) by #'cddr
                   when val append (list key val))))
    ;; The log gets a redacted copy of the details (redact-log-plist):
    ;; this line is :error even for a 400, so a raised threshold removes
    ;; none of it, and a raw :json body, a :data carrying a password
    ;; field, or a filters parameter naming one all pass through here.
    ;; The response still carries the details as they were.
    (pl:plog :error
      (add-to-plist
        (list
          :in "abort-request"
          :error-code error-code
          :reason message)
        (when details-plist (list :details (redact-log-plist details)))))
    (h:abort-request-handler (make-json-error error-code message details))))

(defun abort-not-found (error-object &rest details-plist)
  (abort-request
    h:+http-not-found+
    (princ-to-string error-object)
    details-plist))

(defun abort-bad-request (error-object &rest details-plist)
  (abort-request
    h:+http-bad-request+
    (princ-to-string error-object)
    details-plist))

(defun abort-error (error-object &rest details-plist)
  (abort-request
    h:+http-internal-server-error+
    (princ-to-string error-object)
    details-plist))

(defun abort-forbidden (error-object &rest details-plist)
  (abort-request
    h:+http-forbidden+
    (princ-to-string error-object)
    details-plist))

(defun abort-auth (error-object &rest details-plist)
  (abort-request
    h:+http-authorization-required+
    (princ-to-string error-object)
    details-plist))

(defun parse-posted-json ()
  (let ((json (h:raw-post-data :force-text t)))
    (handler-case (json-to-plist json)
      (error (e)
        (abort-bad-request e
          :reason "Invalid JSON in request body."
          :json json)))))

(defun parse-id (id)
  (cond
    ((uuid-p id) id)
    ((or (null id) (zerop (length id)))
      (abort-bad-request "Parameter 'id' is required."))
    (t (abort-bad-request
         "The value for 'id' is not a valid UUID."
         :id id))))

(defun parse-type (type-string)
  (if (and
        type-string
        (stringp type-string)
        (not (zerop (length type-string)))
        (re:scan "^[-a-zA-Z0-9]" type-string)
        (not (re:scan "^[-0-9]|[-0-9]$" type-string))
        (u:tree-get *compiled-model* (u:make-keyword type-string)))
    (u:make-keyword type-string)
    (if type-string
      (abort-not-found "Type not found." :type type-string)
      (abort-bad-request "Parameter 'type' is required."))))

(defun parse-field (type-key field-string)
  (if (and
        type-key
        (keywordp type-key)
        field-string
        (stringp field-string)
        (not (zerop (length field-string)))
        (re:scan "^[-a-zA-Z0-9]" field-string)
        (not (re:scan "^[-0-9]|[-0-9]$" field-string))
        (u:tree-get *compiled-model* type-key :fields
          (u:make-keyword field-string)))
    (u:make-keyword field-string)
    (abort-not-found "Field not found"
      :type type-key
      :field field-string)))

(defun parse-operator (operator-string)
  (if (and
        (stringp operator-string)
        (not (zerop (length operator-string)))
        (< (length operator-string) 20)
        (re:scan "^[-a-zA-Z]+$" operator-string)
        (handler-case (operator-sql (u:make-keyword operator-string))
          (error nil)))
    (u:make-keyword operator-string)
    (abort-bad-request "Operator not found" :operator operator-string)))

(defun parse-filters (filters-json &key allow-id)
  (handler-case
    (when filters-json
      (if (and allow-id (uuid-p filters-json))
        filters-json
        (loop with lists = (y:parse filters-json)
          for (type-string field-string op-string value) in lists
          for type-key = (parse-type type-string)
          for field-key = (parse-field type-key field-string)
          for op-key = (parse-operator op-string)
          ;; Boolean wire format: a JSON string ":true" / ":false" on a
          ;; :type :boolean field is coerced to the keyword — the only
          ;; encoding value-type-p accepts. Non-boolean fields keep the
          ;; raw string (valid-filters rejects it there, correctly).
          for coerced-value =
            (if (and (member value '(":true" ":false") :test #'equal)
                     (eq (u:tree-get *compiled-model* type-key :fields
                           field-key :type)
                         :boolean))
              (u:make-keyword value)
              value)
          for filter = (append
                         (remove-if-not
                           #'identity
                           (list type-key field-key op-key))
                         (list coerced-value))
          when (every #'identity filter)
          collect filter into good
          else collect filter into bad
          finally
          (if bad
            (abort-bad-request "Bad filters ~{~s~^ ~}" bad)
            (return good)))))
    (error (e)
      (abort-bad-request e
        :reason "Invalid JSON in filters parameter."
        :filters-json filters-json
        :allow-id allow-id))))

(defun parse-form (form-string)
  (loop for form-key in *forms*
    when (equal (format nil "~(~a~)" form-key) form-string)
    do (return form-key)
    finally (abort-bad-request "Form not found" :form form-string)))

(defun parse-page-param (value name default)
  ":private: Parse a string VALUE as a non-negative integer for paging.
Returns DEFAULT when VALUE is nil or empty. Returns 400 on invalid input."
  (cond
    ((or (null value) (zerop (length value))) default)
    ((re:scan "^\\d+$" value) (parse-integer value))
    (t (abort-bad-request
         (format nil "Parameter '~a' must be a non-negative integer." name)
         :name name :value value))))

(defun parse-sort-param (sort-string type-key)
  ":private: Parse a sort string like \"field:asc\" or \"field:desc\".
Returns nil when SORT-STRING is nil or empty. Returns a plist
(:field-key :asc|:desc). Returns 400 on invalid field, non-sortable
field, or bad direction."
  (cond
    ((or (null sort-string) (zerop (length sort-string))) nil)
    (t
      (let* ((parts (u:split-n-trim sort-string :on-regex ":"))
             (field-string (car parts))
             (direction-string (or (cadr parts) "asc"))
             (field-key (u:make-keyword field-string))
             (direction-key (u:make-keyword direction-string))
             (field-def (u:tree-get *compiled-model*
                           type-key :fields field-key)))
        (unless field-def
          (abort-bad-request
            (format nil "Unknown sort field '~a' for type '~a'."
              field-string type-key)
            :sort sort-string :type type-key))
        (unless (getf field-def :sortable)
          (abort-bad-request
            (format nil "Field '~a' is not sortable for type '~a'."
              field-string type-key)
            :sort sort-string :type type-key))
        (unless (member direction-key '(:asc :desc))
          (abort-bad-request
            (format nil "Invalid sort direction '~a'. Use 'asc' or 'desc'."
              direction-key)
            :sort sort-string))
        (list field-key direction-key)))))

(defun parse-search-param (value)
  ":private: Parse a search query string. Returns nil when VALUE is nil, empty,
or whitespace-only. Trims whitespace and silently clamps to 200 characters."
  (cond
    ((or (null value) (zerop (length value))) nil)
    (t (let* ((trimmed (u:trim value))
               (clamped (if (> (length trimmed) 200)
                          (subseq trimmed 0 200)
                          trimmed)))
         (when (plusp (length clamped))
           clamped)))))

;;
;; Wire shape of record values (the [] truthy trap on records):
;; plist-to-json renders nil as [], so a NULL scalar would reach the
;; frontend as a truthy empty array. These helpers run only at the
;; REST edge, after be-list / be-rec / be-val return: every internal
;; reader (public pages, be-update's record, hooks, actions) keeps
;; seeing nil.
;;

(defun list-valued-field-p (field-def)
  ":private: T when FIELD-DEF's value is a list on the wire, so an empty
value stays []: a :type :list field, a join-table (M2M) field, or a
:list / :distinct aggregate. Every other field is a scalar."
  (or (eq (getf field-def :type) :list)
    (getf field-def :join-table)
    (member (u:tree-get field-def :source :agg) '(:list :distinct))))

(defun timestamp-column-p (type-key field-key)
  ":private: T when the compiled field FIELD-KEY of TYPE-KEY is :type
:timestamp."
  (eq (u:tree-get *compiled-model* type-key :fields field-key :type)
    :timestamp))

(defun timestamp-source-column-p (source)
  ":private: T when SOURCE — a compiled :source or :source-all plist —
names a :table and a :column whose field, on that table's type, is :type
:timestamp: the column a reference field or a table-sourced list
displays."
  (let ((table (getf source :table))
        (column (getf source :column)))
    (and table column
      (eq (u:tree-get *compiled-model* table :fields column :type)
        :timestamp)
      t)))

(defun timestamp-field-p (type-key field-key)
  ":private: T when a value of FIELD-KEY on TYPE-KEY is a timestamp cell,
so the wire renders it in the caller's zone and input reads it in that
zone (backlog item \"Time zone\"). A field's own :type decides first;
otherwise its row-display :source does — a :target field declares :type
:text though it displays another type's column, and a join-table list
declares :type :list — so a reference field displaying a timestamp
column is typed by the column it displays, never by the text it is
declared as. The same predicate types the operands the backend matches
against that column (inbound-*)."
  (or (timestamp-column-p type-key field-key)
    (timestamp-source-column-p
      (u:tree-get *compiled-model* type-key :fields field-key :source))))

(defun timestamp-palette-p (type-key field-key)
  ":private: T when the :allowed-values palette under FIELD-KEY of
TYPE-KEY holds timestamps. A palette is typed by the field its values
are read from, never by the referencing field's own :type — the
allowed-values-for-field resolution: a :target / :join-table palette
through the referencing field's :source-all, else its :source; a static
:ui :options palette by the referencing field itself, since those
option strings are its own stored values. The synthetic :roles palette
names no model field and is never typed."
  (let ((field-def (u:tree-get *compiled-model* type-key :fields field-key)))
    (if (u:tree-get field-def :ui :options)
      (timestamp-column-p type-key field-key)
      (timestamp-source-column-p
        (or (getf field-def :source-all) (getf field-def :source))))))

(defun wire-cell (value zone)
  ":private: VALUE — one cell of a timestamp column — as a caller in
ZONE (a zone name) sees it. A list-valued cell (a join-table list's, a
:list / :distinct aggregate's) is walked element by element; a scalar is
one value. In either, an integer — the driver's universal time, for a
column view-result left unformatted — is formatted to the UTC wire
string and then rendered, a wire string is rendered, and nil, :null and
anything else pass through: an empty list stays nil and renders [],
while a nil scalar still becomes :null in wire-field-value."
  (if (consp value)
    (mapcar (lambda (element) (zone-value-out element zone)) value)
    (zone-value-out value zone)))

(defun wire-allowed-values (type-key allowed-values zone)
  ":private: A copy of an :allowed-values plist with each timestamp
palette (timestamp-palette-p) passed through wire-cell in ZONE. Every
other palette — a text one, the synthetic :roles — is kept as the same
object, so its JSON is byte-identical."
  (loop for (key value) on allowed-values by #'cddr
    append (list key
             (if (timestamp-palette-p type-key key)
               (wire-cell value zone)
               value))))

(defun wire-field-value (type-key field-key value &key (zone *utc-zone-name*))
  ":private: VALUE as it rides the wire: :null (JSON null) when VALUE is nil
and FIELD-KEY is a scalar field of TYPE-KEY, else VALUE unchanged. Keys that
are not model fields (the synthetic :roles, the capability flags, the
<field>-id siblings) pass through untouched. A timestamp cell
(timestamp-field-p) is then rendered in ZONE, a zone name; UTC — the
default, and every direct caller's — leaves a wire string byte-identical
and still formats an integer to the UTC wire string."
  (let ((value
          (let ((field-def (u:tree-get *compiled-model* type-key :fields
                              field-key)))
            (if (and (null value)
                  field-def
                  (not (list-valued-field-p field-def)))
              :null
              value))))
    (if (timestamp-field-p type-key field-key)
      (wire-cell value zone)
      value)))

(defun wire-record (type-key record &key (zone *utc-zone-name*))
  ":private: RECORD (a field plist of TYPE-KEY) with each nil scalar value
replaced by :null. List-valued fields keep nil, which plist-to-json renders
as []. Timestamp cells are rendered in ZONE."
  (loop for (key value) on record by #'cddr
    append (list key (wire-field-value type-key key value :zone zone))))

(defun wire-list-result (result &key (zone *utc-zone-name*))
  ":private: A be-list RESULT with its :records passed through wire-record
and each timestamp palette of its :allowed-values through wire-cell, in
ZONE. The copy is non-destructive and the two walks are independent: an
empty :records must not skip a palette, and a palette is converted when
there are no records. The envelope's own keys (:type-key,
:allowed-values, :type-roles, ...) are otherwise untouched, so an empty
:records stays []."
  (let ((type-key (getf result :type-key))
        (records (getf result :records))
        (allowed-values (getf result :allowed-values)))
    (if (and type-key (or records allowed-values))
      (let ((copy (copy-list result)))
        (when records
          (setf (getf copy :records)
            (mapcar (lambda (record)
                      (wire-record type-key record :zone zone))
              records)))
        (when allowed-values
          (setf (getf copy :allowed-values)
            (wire-allowed-values type-key allowed-values zone)))
        copy)
      result)))

(defun wire-item-result (result &key (zone *utc-zone-name*))
  ":private: A be-rec RESULT with its :record passed through wire-record
and each timestamp palette of its :allowed-values through wire-cell, in
ZONE — the list helper's twin, reading its type key from :type where
wire-list-result reads :type-key. A nil RESULT or a nil :record
(unreadable or missing row) keeps its palettes converted; a nil RESULT
is returned as is."
  (let ((type-key (getf result :type))
        (record (getf result :record))
        (allowed-values (getf result :allowed-values)))
    (if (and type-key (or record allowed-values))
      (let ((copy (copy-list result)))
        (when record
          (setf (getf copy :record)
            (wire-record type-key record :zone zone)))
        (when allowed-values
          (setf (getf copy :allowed-values)
            (wire-allowed-values type-key allowed-values zone)))
        copy)
      result)))

;;
;; Caller-zone input (backlog item "Time zone"): the inbound twins of
;; the wire helpers. A timestamp cell that arrives as a wire-shape
;; string in the caller's zone becomes the UTC wire string of the same
;; instant before it reaches the backend, so every be-* function,
;; hook, validator and SQL comparison sees UTC. A conversion error is a
;; validation-error, and each inbound-* helper answers it with
;; abort-bad-request itself (the parse-filters rule), naming type,
;; field, value and zone — no handler relies on its own handler-case
;; for it.
;;

(defun inbound-cell (type-key field-key value zone)
  ":private: One data, filter or action value of FIELD-KEY on TYPE-KEY as
it is stored. A field that is not a timestamp cell (timestamp-field-p)
returns VALUE untouched, whatever it looks like. On one, a list is
walked element by element — an :in / :not-in / :has-all operand list, a
join-table list's data — and anything else is one scalar: a string
becomes its UTC wire string (time-string-from-zone; a string that does
not match *timestamp-regex* is left for the validators), and every other
element passes through."
  (if (not (timestamp-field-p type-key field-key))
    value
    (if (consp value)
      (mapcar
        (lambda (element)
          (zone-value-in element zone
            :type-key type-key
            :field-key field-key))
        value)
      (zone-value-in value zone
        :type-key type-key
        :field-key field-key))))

(defun inbound-filter (filter zone)
  ":private: One filter tuple — (type-key field-key op-key value) — with
its value converted on the tuple's own type key (inbound-cell)."
  (destructuring-bind (type-key field-key op-key value) filter
    (list type-key field-key op-key
      (inbound-cell type-key field-key value zone))))

(defun inbound-filters (filters zone)
  ":private: FILTERS — a list of tuples as parse-filters returns them, or
a bare UUID string — with each tuple's value converted (inbound-filter).
Anything that is not a four-element list passes through untouched for
the validators that already reject it."
  (handler-case
      (if (and filters (listp filters))
        (mapcar
          (lambda (filter)
            (if (and (consp filter) (= (length filter) 4))
              (inbound-filter filter zone)
              filter))
          filters)
        filters)
    (validation-error (e)
      (abort-bad-request e :filters filters :zone zone))))

(defun inbound-data (type-key data zone)
  ":private: DATA — a field plist of TYPE-KEY — with each timestamp
field's value converted (inbound-cell). DATA that is not a plist passes
through for the backend's own rejection."
  (handler-case
      (if (u:plistp data)
        (loop for (key value) on data by #'cddr
          append (list key (inbound-cell type-key key value zone)))
        data)
    (validation-error (e)
      (abort-bad-request e :type type-key :data data :zone zone))))

(defun inbound-value (type-key field-key value zone)
  ":private: One VALUE of FIELD-KEY on TYPE-KEY converted (inbound-cell)."
  (handler-case
      (inbound-cell type-key field-key value zone)
    (validation-error (e)
      (abort-bad-request e
        :type type-key :field field-key :value value :zone zone))))

(h:define-easy-handler (health :uri "/health") ()
  (format nil "OK~%"))

(h:define-easy-handler (rest-list :uri "/api/list" :default-request-type :get)
  (type
    (filters :init-form nil)
    (form :init-form "list-form")
    (limit :init-form nil)
    (offset :init-form nil)
    (sort :init-form nil)
    (search :init-form nil))
  ":public: Endpoint for listing items.

Method

GET

Parameters

type

Required. This will be converted to a keyword and used to look up the type in
the model. Examples 'user', 'permissions', 'todos'.

filters

Optional. A JSON string representing a list of filters. Each filter is a list of
[type field operator value]. Example:

    [[\"user\", \"name\", \"like\", \"j%\"]]

form

Optional. The name of the form to use for rendering the output. This will be
converted to a keyword and used to look up the form in the model.  Valid values
are 'list-form', 'update-form', 'add-form', and 'view-form'.

limit

Optional. Maximum number of records to return (default 20, max 200).

offset

Optional. Number of records to skip (default 0).

sort

Optional. Sort specification: \"field:asc\" or \"field:desc\".
Direction defaults to ascending if omitted.

search

Optional. Free-text search term matched with ILIKE against fields marked
:searchable t. Blank/whitespace is ignored. Clamped to 200 characters."
  (let* ((type-key (parse-type type))
          (user (require-auth))
          (zone (user-time-zone user))
          (filters-parsed (inbound-filters (parse-filters filters) zone))
          (form-key (when form (parse-form form)))
          (limit-val (parse-page-param limit "limit" 20))
          (offset-val (parse-page-param offset "offset" 0))
          (sort-val (parse-sort-param sort type-key))
          (search-val (parse-search-param search))
          (result (handler-case
                    (be-list type-key user
                      :form form-key :filters filters-parsed
                      :limit limit-val :offset offset-val :sort sort-val
                      :search search-val)
                    (validation-error (e)
                      (abort-bad-request e :type type :filters filters
                        :form form))
                    (error (e)
                      (abort-error e :type type :filters filters :form form)))))
    ;; Usage log: after be-list returns (a signaled rejection never
    ;; reaches here). dedup stays at its default, so repeated lists
    ;; inside the window collapse. rest-list of :usage itself writes
    ;; nothing — record-usage's self-log guard drops it.
    (record-usage user :list :on type-key :detail search-val
      :ip (h:real-remote-addr))
    (render-output (wire-list-result result :zone zone))))

(h:define-easy-handler (rest-item :uri "/api/item" :default-request-type :get)
  (type id (form :init-form "update-form"))
  ":public: Endpoint for getting a single item.
Method

GET

Parameters

type

Required. This will be converted to a keyword and used to look up the type in
the model. Examples 'user', 'permissions', 'todos'.

id

Required. The UUID of the item to retrieve.

form

Optional. The name of the form to use for rendering the output. This will be
converted to a keyword and used to look up the form in the model.  Valid values
are 'list-form', 'update-form', 'add-form', and 'view-form'.

GET /api/item"
  (let* ((id (parse-id id))
          (type-key (parse-type type))
          (user (require-auth))
          (zone (user-time-zone user))
          (form-key (when form (parse-form form)))
          (result (handler-case
                    (be-rec id user :type-key type-key :form form-key)
                    (validation-error (e)
                      (abort-bad-request e :type type :id id :form form))
                    (error (e) (abort-error e :type type :id id :form form)))))
    ;; Usage log: a view is a view-form fetch that returned a record.
    ;; The edit form fetches this endpoint with update-form too —
    ;; logging every item fetch would double-count an edit as a view.
    ;; A nil :record (missing uuid, or unreadable) writes nothing.
    ;; Detail names the viewed row (identity / uuid).
    (when (and (eq form-key :view-form) (getf result :record))
      (record-usage user :view :on type-key
        :detail (usage-detail-for type-key id) :dedup nil
        :ip (h:real-remote-addr)))
    (render-output (wire-item-result result :zone zone))))

(h:define-easy-handler (rest-id :uri "/api/id" :default-request-type :get)
  (type filters)
  ":public: Endpoint for getting a single item ID based on filters.

Method

GET

Parameters

type

Required. This will be converted to a keyword and used to look up the type in
the model. Examples 'user', 'permissions', 'todos'.

filters

Required. A JSON string representing a list of filters. Each filter is a list of
[type field operator value]. For this endpoint, the filters must uniquely
identify a single record. Example:

    [[\"user\", \"name\", \"eq\", \"admin\"]]

Alternatively, a single ID can be specified as the filter, in which case the
'filters' parameter value consists of a simple UUID string instead of a
JSON-encoded list of lists.

GET /api/id"
  (let* ((type-key (parse-type type))
          (user (require-auth))
          (zone (user-time-zone user))
          (filters-parsed (inbound-filters (parse-filters filters) zone))
          (result (handler-case
                    (be-id type-key filters-parsed user)
                    (validation-error (e)
                      (abort-bad-request e :type type :filters filters))
                    (error (e)
                      (abort-error e :type type :filters filters)))))
    (render-output result)))

(h:define-easy-handler (rest-value-id :uri "/api/value-id"
                         :default-request-type :get)
  (type field value)
  ":public: Endpoint for getting the ID of a record based on a field value. This
is useful for lookups where the client knows a unique field value but not the ID
of the associated record.
Method

GET

Parameters

type

Required. This will be converted to a keyword and used to look up the type in
the model. Examples 'user', 'permissions', 'todos'.

field

Required. The name of a unique field in the type. This will be converted to a
keyword and used to look up the field in the model.

value

Required. The value to look up in the specified field.

GET /api/id"
  (let* ((type-key (parse-type type))
          (user (require-auth))
          (zone (user-time-zone user))
          (field-key (parse-field type-key field))
          (value-in (inbound-value type-key field-key value zone))
          (result (handler-case
                    (be-value-id type-key field-key value-in user)
                    (validation-error (e)
                      (abort-bad-request e
                        :type type :field field :value value))
                    (error (e)
                      (abort-error e :type type :field field :value value)))))
    (render-output result)))

(h:define-easy-handler (rest-value :uri "/api/value" :default-request-type :get)
  (type id field (form :init-form "udpate-form"))
  ":public: Endpoint for getting the value of a specific field in the record
with the specified ID.

Method

GET

Parameters

type

Required. This will be converted to a keyword and used to look up the type in
the model. Examples 'user', 'permissions', 'todos'.

id

Required. The UUID of the record to retrieve.

field

Required. The name of the field to retrieve. This will be converted to a keyword
and used to look up the field in the model.

GET /api/value"
  (let* ((id (parse-id id))
          (type-key (parse-type type))
          (user (require-auth))
          (zone (user-time-zone user))
          (form-key (if form (parse-form form) :update-form))
          (field-key (parse-field type-key field))
          (result (handler-case
                    (be-val id field-key user :form form-key :type-key type-key)
                    (validation-error (e)
                      (abort-bad-request e
                        :type type :id id :field field :form form))
                    (error (e)
                      (abort-error e
                        :type type :id id :field field :form form)))))
    (render-output (wire-field-value type-key field-key result :zone zone))))

(h:define-easy-handler (rest-column :uri "/api/column"
                         :default-request-type :get)
  (type field filters (form :init-form "list-form"))
  ":public: Endpoint for getting a list of values from a specific field, with
optional filters to narrow down the records. This is useful for populating
dropdowns or for autocomplete functionality.
Method

GET

Parameters

type

Required. This will be converted to a keyword and used to look up the type in
the model. Examples 'user', 'permissions', 'todos'.

field

Required. The name of the field to retrieve values from. This will be converted
to a keyword and used to look up the field in the model.

filters

Optional. A JSON string representing a list of filters. Each filter is a list of
type, field, operator, and value. Example:

    [[\"user\", \"name\", \"like\", \"j%\"]]

form

Optional. The name of the form to use for rendering the output. This will be
converted to a keyword and used to look up the form in the model.  Valid values
are 'list-form', 'update-form', 'add-form', and 'view-form'.

GET /api/column"
  (let* ((type-key (parse-type type))
          (user (require-auth))
          (zone (user-time-zone user))
          (field-key (parse-field type-key field))
          (filters-parsed (inbound-filters (parse-filters filters) zone))
          (form-key (parse-form form))
          (result (handler-case
                    (be-list-column type-key field-key user
                      :form form-key :filters filters-parsed)
                    (validation-error (e)
                      (abort-bad-request e
                        :type type :field field :filters filters :form form))
                    (error (e)
                      (abort-error e
                        :type type :field field :filters filters :form form)))))
    ;; :values are cells of the request type's own field and bypass
    ;; the wire helpers: on a timestamp field each goes through the
    ;; same cell function in the caller's zone, a list-valued cell
    ;; among them walked element by element. Nothing else changes.
    (render-output
      (if (timestamp-field-p type-key field-key)
        (let ((copy (copy-list result)))
          (setf (getf copy :values)
            (mapcar (lambda (cell) (wire-cell cell zone))
              (getf result :values)))
          copy)
        result))))

(h:define-easy-handler (rest-insert :uri "/api/insert"
                         :default-request-type :post)
  ()
  ":public: Endpoint for inserting a new record.

Method

POST

Body

The body of the POST request should be a JSON object with a structure that is
similar to the following example:

    {
      \"type\": \"todos\",
      \"data\": {
        \"name\": \"clean kitchen\",
        \"points\": 3,
        \"tags\": [\"home\", \"chores\"]
      },
      \"roles\": [\"role-1\", \"role-2\"]
    }

The 'type' field is required and will be used to look up the type in the model.

The 'data' field is an object whose keys are field names of the type. Any other
key is rejected with 400 and nothing is inserted. 'roles' is a key of the body,
beside 'data', never inside it: on every type but 'users' and 'resources', where
roles is a real field, 'roles' inside 'data' is one of those rejected keys, with
a message that says where it goes.

The 'roles' field is optional and can be used to specify a list of roles that
the new record will be associated with. You can only specify roles that you
have yourself. On every type but 'users', 'roles' and 'permissions', if you
don't specify any roles, the new record carries only the 'admin' role and your
exclusive role: it is private, and visible only to you and to admin. No matter
what roles you specify, the system always assigns the 'admin' role to every
record. Except that in the case of the 'users' type, the system assigns the
'logged-in' and 'public' roles instead of 'admin'. The system also assigns the
user's exclusive role to the record, but that exclusive role is never listed.
The exclusive role of the user is always '{username}:exclusive', for example
'alice:exclusive'. A user's exclusive role is unique to the user and can never
be assigned to another user. It allows users to make resources available to
themselves only.

This endpoint returns a JSON object with the following structure:

    {
      \"status\": \"success\",
      \"result\": {
        \"id\": \"uuid-of-new-record\",
        \"inserted\": true
      }

If the record already exists and therefore was not inserted, the 'inserted'
field in the result will be false. Otherwise, if the record was successfully
inserted, the 'inserted' field will be true. In either case, the 'id' field
will containe the UUID of the new or existing record.

If the record already exists, this endpoint will not update the existing
record in any way. It will simply return the ID of the existing record.

The POST must include the header 'Content-Type: application/json'.

POST /api/insert"
  (let* ((tree (parse-posted-json))
          (type (getf tree :type))
          (file-token (getf tree :file-token))
          (data (getf tree :data))
          (roles (getf tree :roles))
          (type-key (parse-type type))
          (type-roles (get-type-roles type-key))
          (user (require-auth type-roles))
          (zone (user-time-zone user))
          (path-field (path-field type-key))
          (logical-path (when path-field (getf data path-field)))
          (data-in (inbound-data type-key data zone)))
    (pl:pdebug :in "rest-insert" :endpoint "/api/insert"
      :path-field path-field :logical-path logical-path
      :type type-key :user user :roles roles :type-roles type-roles)
    (multiple-value-bind (id inserted)
      (handler-case
        (progn
          (valid-new-directory type-key logical-path file-token user roles)
          (be-insert type-key data-in user :roles roles :file-token file-token))
        (validation-error (e)
          (abort-bad-request
            e :type type :data data :roles roles :user user))
        (error (e)
          (abort-error e :type type :data data :roles roles :user user)))
      ;; Usage log: only a real insert (inserted true). A duplicate
      ;; identity (inserted nil) returns the existing id and is not
      ;; an insert. Detail names the new row (identity / uuid) —
      ;; the identity comes from the data the frontend just sent,
      ;; so it is present even when an out-of-band write (write-to,
      ;; compose) reshaped it.
      (when inserted
        (record-usage user :insert :on type-key
          :detail (usage-detail-for type-key id) :dedup nil
          :ip (h:real-remote-addr)))
      (render-output (list :id id :inserted (if inserted :true :false))))))

(defun upload-requested-roles (parameters)
  ":private: The roles an /api/upload request asked for, from the
multipart alist parse-rfc2388-form-data builds. Same-name parts are
separate entries. h:post-parameter returns only the first, and a text
part is a string, so (if (listp r) (list r)) dropped every tick and
valid-file-meta inherited the folder's roles — including the creator's
exclusive, and never the tick of public. String parts are the ticks,
in part order. No roles part is (NIL): (listp nil) is true.
valid-file-meta reads (NIL) as no roles requested — neither of its
checks runs, nothing is inherited from the folder, and the insert that
follows is expected to name no roles too, which makes a private file.
An omitted part does not inherit. A non-string part (a file part)
keeps the old single-value wrap."
  (let ((values (loop for (name . value) in parameters
                  when (and (stringp name) (string= name "roles"))
                  collect value)))
    (cond
      ((null values) (list nil))
      ((every #'stringp values) values)
      (t (list (first values))))))

(h:define-easy-handler (rest-upload :uri "/api/upload")
  ()
  ":public: Accepts a file upload and returns a path to the temporary location
of the uploaded file. A POST to this endpoint should occur immediately prior
to a POST to /api/insert. Unlike regular POSTs to /api/insert, the POST that
follows the upload should include an additional top-level field called `file`.

The POST to this endpoing must be in the format multipart/form-data, and it must
include the same fields, in that format, as the later POST to /api/insert:

'type' (required)

    String denoting the user-defined type for this upload. The string must match
    one of the user-defined types in the model, and that type must include a
    file field (`:type :file`) and a path field (`:path t`).

{path} (required)

    The name of this field must be the name of the field tagged with `:path t`
    in the definition of the given type. The value must be the path where you
    want the file to be stored in Data UI. This is not the path to the file in
    the client's computer. The path must be a valid absolute Linux path that
    ends with a file name. The directory portion of the path (up to the file
    name) must point to a directory that already exists in Data UI.

'roles' (optional)

    Repeat this field once per role name, as its own multipart string part.
    Those names are what the upload checks: each must already be on the parent
    directory, and each must be a role the uploader holds (admin and
    admin:exclusive excepted). This endpoint does not assign roles. The
    following /api/insert does, from its own JSON roles list. An omitted
    roles part names no roles: neither check runs for it, nothing is
    inherited from the directory, and the following /api/insert is
    expected to name no roles too — the file is then private to its
    uploader and admin.

{file} (required)

    The name of this field must correspond to the field tagged with `:type
    :file` in the definition of the given type. The value must be the uploaded
    file.

This POST returns JSOn that looks like this:

    {
      \"status\": \"success\",
      \"result\": {
        \"token\": \"/a/b/c.txt\"
    }

The `token` key and value must be submitted at the top level of the JSON POST
to /api/insert, which should follow this post immediately.

This endpoint will return failure if any of these conditions arise:

  - The file already exists.
  - The user doesn't have create permissions on the parent directory.
  - The parent directory doesn't exist.
  - The user doesn't have create permission on the given type.
  - The type has no file field or no path field.
  - The POST carries no file part, or no path (a blank path is none).
  - The user tries to assign roles that the parent directory or the user doesn't
    have.

The POST must include the header 'Content-Type: multipart/form-data'.

POST /api/upload"
  (unless (search "multipart/form-data" (h:header-in* :content-type))
    (abort-bad-request "Content-Type header must be multipart/form-data"
      :content-type (h:header-in* :content-type)))
  ;; Page / rollup rejection before any file or path work (the
  ;; widened guard): today the rejection happens only inside
  ;; valid-file-meta, which runs after file-field / path-field
  ;; lookups (both nil on a page) have been formatted into "nil" /
  ;; "NIL" strings and an fs-path computed from a nil path — work
  ;; that can error with an uncontrolled 500. The early call is a
  ;; deterministic 400 with no nil-field work; the same
  ;; validation-error → abort-bad-request handling the handler
  ;; already uses lower down (an unhandled report-ve signal would
  ;; itself 500).
  (let* ((type (h:post-parameter "type" h:*request*))
          (type-key (parse-type type)))
    (handler-case
      (valid-non-rollup-type-key type-key)
      (validation-error (e)
        (abort-bad-request e :type type))
      (error (e)
        (abort-error e :type type)))
    (let* ((file-field (format nil "~(~a~)" (file-field type-key)))
           (file (h:post-parameter file-field h:*request*))
           ;; A non-file part arrives as a string; (first ...) would
           ;; signal on it, outside the handler-case below.
           (temp-path (when (listp file)
                        (format nil "~a" (first file))))
           (target-field (format nil "~(~a~)" (path-field type-key)))
           (logical-path (h:post-parameter target-field h:*request*))
           (fs-path (fs-path type-key logical-path))
           ;; Every roles part, not post-parameter's first hit. A
           ;; string tick used to become NIL and inherit the folder.
           (roles (upload-requested-roles
                    (h:post-parameters h:*request*)))
           (type-roles (get-type-roles type-key))
           (user (require-auth type-roles))
           (file-token (u:safe-encode fs-path)))
      (pl:pdebug :in "rest-upload" :type type :type-key type-key
        :target-field target-field :logical-path logical-path
        :temp-path temp-path :type-roles type-roles
        :file-field file-field
        :file-token file-token
        :fs-path fs-path)
      (handler-case
        (progn
          ;; The named parts come first. Without them valid-file-meta
          ;; runs on a nil path and dc-eclectic's "PATH must be a
          ;; string or a pathname" leaves through the error arm — a
          ;; 500 that names no missing part. A blank path is missing.
          (valid-upload-parts type-key file logical-path)
          ;; TODO: Check file size and available disk space?
          (valid-file-meta type-key logical-path user roles)
          (u:copy-file temp-path fs-path)
          (render-output (list :file-token file-token)))
        (validation-error (e)
          (abort-bad-request e
            :type type
            :type-key type-key
            :path-field target-field
            :logical-path logical-path
            :roles roles
            :user user
            :file-token file-token))
        (error (e)
          (abort-error e
            :type type
            :type-key type-key
            :path-field target-field
            :logical-path logical-path
            :roles roles
            :user user
            :file-token file-token))))))

(h:define-easy-handler (rest-update :uri "/api/update"
                          :default-request-type :post)
  ()
  ":public: Endpoint for updating an existing record.

Method

POST

Body

The body of the POST request must be a JSON object with a structure that is
similar to the following example:

    {
      \"type\": \"todos\",
      \"filters\": [[\"todo\", \"name\", \"eq\", \"clean kitchen\"]],
      \"data\": {\"points\": 5},
      \"roles\": [\"role-1\", \"role-2\"]
    }

The 'type' field is required and will be used to look up the type in the model.

The 'filters' field is required and should be a JSON string representing a list
of filters. Each filter is a list of [type field operator value]. The filters
specify which record should be updated. The list of filters must uniquely
identify a single record. Alternatively, instead of a list of filters, you can
specify a single ID as the filter, in which case the 'filters' parameter
consists of a single string instead of a list of lists.

The 'data' field is an object containing the field names and new values for the
record to be updated. The field names must match the field names defined in the
model for the specified type. Any fields that are not included in the 'data'
object will be left unchanged.

The 'roles' field requires that you specify the new, complet list of roles that
the record should have. The system will add and remove roles as necessary to
match the list you provide. A newly added role must be one you hold yourself
(an admin-role holder may add any role), with these additions allowed
regardless: a role declared in the type's :type-roles, public, and another
user's shareable exclusive role; admin and the current actor's exclusive role
are force-added server-side and never an unheld user-selected add. Roles the
row already carries may be retained or removed freely, whether or not you hold
them. If you don't specify any roles, the record will keep the same roles it
had.

The POST must include the header 'Content-Type: application/json'.

POST /api/update"
  (let* ((tree (parse-posted-json))
          (type (getf tree :type))
          (type-key (parse-type type))
          (user (require-auth))
          (zone (user-time-zone user))
          ;; POST-body filters are already tuples (json-to-plist-aux
          ;; keywordizes each four-element list), so they convert
          ;; here; GET filters convert after parse-filters.
          (filters (inbound-filters (getf tree :filters) zone))
          (data (getf tree :data))
          (roles (getf tree :roles))
          (data-in (inbound-data type-key data zone))
          (result (handler-case
                    (be-update type-key filters data-in user :roles roles)
                    (validation-error (e)
                      (abort-bad-request e
                        :type type :filters filters :data data :roles roles))
                    (error (e)
                      (abort-error e
                        :type type :filters filters :data data :roles roles)))))
    ;; Usage log: after be-update returns (the handler-case abort
    ;; paths write nothing). be-update returns the uuid; detail
    ;; names the updated row (identity / uuid) read back after the
    ;; write. A non-uuid return (base types write in place and the
    ;; uuid is still returned; anything else) degrades gracefully.
    (record-usage user :update :on type-key
      :detail (usage-detail-for type-key result) :dedup nil
      :ip (h:real-remote-addr))
    (render-output result)))

(h:define-easy-handler (rest-delete :uri "/api/delete"
                         :default-request-type :post)
  ()
  ":public: Endpoint for deleting a record.

Method

POST

Body

The body of the POST request must be a JSON object with a structure that is
similar to the following example:

    {
      \"type\": \"todos\",
      \"filters\": [[\"todo\", \"name\", \"eq\", \"clean kitchen\"]]
    }

The 'type' field is required and will be used to look up the type in the mode.

The 'filters' field is required and should be a JSON string representing a list
of filters. Each filter is a list of [type field operator value]. The filters
specify which record should be deleted. The list of filters must uniquely
identify a single record. Alternatively, instead of a list of filters, you can
specify a single ID as the filter, in which case the 'filters' value consists of
a single string instead of a list of lists.

The POST must include the header 'Content-Type: application/json'.

POST /api/delete"
  (let* ((tree (parse-posted-json))
          (type (getf tree :type))
          (type-key (parse-type type))
          (user (require-auth))
          (zone (user-time-zone user))
          ;; One binding, converted once: the prefetch, be-id and
          ;; be-delete all read this same value, so they can never
          ;; disagree.
          (filters (inbound-filters
                     (parse-filters (getf tree :filters) :allow-id t)
                     zone))
          (record (handler-case
                    (let ((id (if (stringp filters)
                                filters
                                (be-id type-key filters "admin"))))
                      (when (and id (uuid-p id))
                        (rec id "admin" :form :update-form
                          :type-key type-key)))
                    (error () nil)))
          (result (handler-case
                    (be-delete type-key filters user)
                    (validation-error (e)
                      (abort-bad-request e :type type :filters filters))
                    (error (e)
                      (abort-error e :type type :filters filters)))))
    ;; Usage log: only a delete that matched (be-delete returns the
    ;; uuid; nothing matched returns nil and writes nothing). Detail
    ;; names the deleted row from the pre-fetch above (read before
    ;; the write — after it, the row is gone); a failed pre-fetch
    ;; (bad filters, unreadable row) degrades to uuid-only. The
    ;; pre-fetch resolves the uuid and reads the row as admin (the
    ;; deleter passed be-delete's own permission gate, and the
    ;; identity of a row being deleted is not a secret).
    (when result
      (record-usage user :delete :on type-key
        :detail (usage-detail-for type-key result
                   :identity (usage-identity-from-record
                               type-key
                               (and record (getf record :record))))
        :dedup nil
        :ip (h:real-remote-addr)))
    (render-output result)))

(h:define-easy-handler (rest-actions :uri "/api/actions"
                         :default-request-type :post)
  ()
  ":public: Endpoint for executing an action hook on a record.

Method

POST

Body

The body of the POST request must be a JSON object with a structure that is
similar to the following example:

    {
      \"type\": \"models\",
      \"id\": \"<record-uuid>\",
      \"field\": \"deploy\",
      \"data\": {\"current-password\": \"\", \"new-password\": \"\"}
    }

The 'type' field is required and identifies the type in the model.

The 'id' field is required and identifies the target record by UUID.

The 'field' field is required and must name a :button field that has a compiled
action hook.

The optional 'data' field is an object of form-field names to the values the
user typed on the edit form (string-valued fields only).  It is forwarded to
the action hook as its :data keyword; hooks that need typed input (e.g.
:change-password) read it, other hooks ignore it.

The response will be a JSON object with the following structure:

    {
      \"status\": \"success\",
      \"result\": {
        \"status\": \"complete\"
      }
    }

The 'result.status' value will be \"complete\" (sync success), \"accepted\" with
an 'async' flag (async hook started), or \"failed\" with a 'message' field (sync
error during hook execution).

Validation errors (unknown type, bad field, missing permissions, action already
running) return 400. Other errors return 500.

POST /api/actions"
  (let* ((tree (parse-posted-json))
          (type (getf tree :type))
          (id (getf tree :id))
          (field (getf tree :field))
          (data (getf tree :data))
          (type-key (parse-type type))
          (user (require-auth))
          (zone (user-time-zone user))
          (data-in (inbound-data type-key data zone))
          (field-key (when field
                       (if (stringp field)
                           (u:make-keyword field)
                           (abort-bad-request
                            "Parameter 'field' must be a string."
                            :field field))))
          (result (handler-case
                    (be-action type-key id field-key user data-in)
                    (validation-error (e)
                      (abort-bad-request
                       e :type type :id id :field field :user user))
                    (error (e)
                      (abort-error
                       e :type type :id id :field field :user user)))))
    ;; Usage log: log a failed action too — the user did press the
    ;; button, and :detail names the button (field key) and the row
    ;; (identity / uuid), not user content. A rejected click
    ;; (be-action signals; the abort stub is what makes that
    ;; observable in tests) writes nothing: the handler-case paths
    ;; return before this line.
    (record-usage user :action :on type-key
      :detail (usage-detail-for type-key id :extra field-key)
      :dedup nil
      :ip (h:real-remote-addr))
    (render-output result)))

(h:define-easy-handler (rest-validate-field :uri "/api/validate-field"
                         :default-request-type :post)
  ()
  ":public: Endpoint for validating a field value. The front end can use this to
check fields in a form as the user fills them out.

Method

POST

Body

The body of the POST request must be a JSON object with a structure that is
similar to the following example:

    {
      \"type\": \"todos\",
      \"field\": \"name\",
      \"value\": \"clean kitchen\"
    }

The 'type' field is required and will be used to look up the type in the model.

The 'field' field is required and will be used to look up the field in the
model.

The 'value' field is required and is the value to validate. The validation rules
are defined in the model for each field. For example, you can specify that a
field is required, or that it must be a number. The model supports a variety of
validation rules, which you can specify with keywords. The model also supports
custom validation function, which you can provide as parameterized
registry entries.

The response will be a JSON object with the following structure:

    {
      \"status\": \"success\",
      \"result\": {
        \"valid\": true,
        \"errors\": []
      }
    )

If the value is valid, the 'valid' field in the result will be true and the
'errors' field will be an empty list. If the value is invalid, the 'valid' field
will be false and the 'errors' field will contain a list of error messages
explaining why the value is invalid.

POST /api/validate-field"
  (let* ((tree (parse-posted-json))
          (type (getf tree :type))
          (field (getf tree :field))
          (value (getf tree :value))
          (type-key (parse-type type))
          (type-roles (get-type-roles type-key))
          (user (require-auth type-roles))
          (zone (user-time-zone user))
          (field-key (parse-field type-key field))
          (value-in (inbound-value type-key field-key value zone))
          (result (handler-case
                    (be-validate-field type-key field-key value-in user)
                    (validation-error (e)
                      (abort-bad-request
                        e :type type :field field :value value))
                    (error (e)
                      (abort-error e :type type :field field :value value)))))
    (render-output result)))

(h:define-easy-handler (rest-validate-form :uri "/api/validate-form"
                         :default-request-type :post)
  ()
  ":public: Endpoint for validating a form. The front end can use this to check
all the fields in a form at once, for example just prior to submitting the
form. While this is more efficient that validating each field individually, it
is in practice still helpful to provide the field-level validation endpoint to
give users more immediate feedback as they fill out the form.

Method

POST

Body

The body of the POST request must be a JSON object with a structure that is
similar to the following example:

    {
      \"type\": \"todos\",
      \"data\": {
        \"name\": \"clean kitchen\",
        \"points\": 3,
        \"tags\": [\"home\", \"chores\"]
      }
    }

The 'type' field is required and will be used to look up the type in the model.

The 'data' field is an object containing the field names and values for the form
to be validated. The field names must match the field names defined in the model
for the specified type. The validation rules are defined in the model for each
field. For example, you can specify that a field is required, or that it must be
a number. The model supports a variety of validation rules, which you can
specify with keywords. The model also supports custom validation
function, which you can provide as parameterized registry entries.

The response will be a JSON object with the following structure:

    {
      \"status\": \"success\",
      \"result\": {
        \"valid\": false,
        \"errors\": {
          \"field1\": [\"error message 1\", \"error message 2\"],
          \"field2\": [\"error message 3\"]
        }
      }
    }

If the form is valid, the 'valid' field in the result will be true and the
'errors' field will be an empty object. If the form is invalid, the 'valid'
field will be false and the 'errors' field will be an object where the keys
are the names of the fields that have errors and the values are lists of
error messages explaining what is wrong with the value in that field.

POST /api/validate-form"
  (let* ((tree (parse-posted-json))
          (type (getf tree :type))
          (data (getf tree :data))
          (type-key (parse-type type))
          (type-roles (get-type-roles type-key))
          (user (require-auth type-roles))
          (zone (user-time-zone user))
          (data-in (inbound-data type-key data zone))
          (result (handler-case
                    (be-validate-form type-key data-in user)
                    (validation-error (e)
                      (abort-bad-request e :type type :data data))
                    (error (e)
                      (abort-error e :type type :data data)))))
    (render-output result)))

(h:define-easy-handler (rest-types :uri "/api/types" :default-request-type :get)
  ()
  ":public: Endpoint for getting a list of all the defined types. This is useful
for dynamically creating a menu in the frontend.

GET /api/types"
  (let* ((user (require-auth (model-api-roles))))
    (render-output
      (mapcar
        (lambda (e)
          (append
            (list :name (format nil "~(~a~)" (getf e :name))
                  :category (getf e :category)
                  ;; :user-setting types are single-record per user
                  ;; (e.g. settings); the frontend auto-opens their
                  ;; single record. :true/:false (not t/nil — nil
                  ;; would serialize as [], which JS reads as truthy).
                  :user-setting (if (getf e :user-setting)
                                  :true :false))
            ;; Keys emitted only when the author declared them
            ;; (minimal payload; be-types enforces the same
            ;; discipline). Booleans keyword-encoded for the same
            ;; []-is-truthy reason as :user-setting.
            (when (getf e :page-description)
              (list :page-description (getf e :page-description)))
            (when (member :page-description-open e)
              (list :page-description-open
                (if (getf e :page-description-open)
                  :true
                  :false)))
            ;; Page projection flag (be-types emits :page-type t
            ;; only on pages — absent means not a page, so every
            ;; existing payload stays byte-identical). Keyword-
            ;; encoded :true for the []-is-truthy reason; never
            ;; named "page" (pagination owns the query-param /
            ;; wire namespaces).
            (when (getf e :page-type)
              (list :page-type :true))))
        (be-types user)))))

(h:define-easy-handler (rest-public-info
                         :uri "/api/public-info"
                         :default-request-type :get)
  ()
  ":public: Unauthenticated endpoint for non-sensitive app metadata.
Returns the model title and whether the model allows passwordless
guest login (the login screen uses :guest-allowed to offer /
auto-run the guest path without needing a token), plus :guest-auto
(FR-6: whether the frontend may auto-login; nil keeps the login
page as the first screen), and optional :favicon (the :publisher
:logo path when guest login is enabled; omitted otherwise).

GET /api/public-info"
  (render-output
    (append
      (list :title (getf *top-level-settings* :title)
        :guest-allowed (model-guest-allowed)
        :guest-auto (model-guest-auto))
      (let ((favicon (model-favicon-path)))
        (when favicon (list :favicon favicon))))))

(defun info-settings (user)
  ":private: The settings plist /api/info renders:
*top-level-settings* copied (never mutated), the per-user landing
page, :new-roles and :api-roles removed (deployment data the
frontend does not need), absent :publisher removed, and the styling
slots when they exist — each key omitted when nil (the [] truthy
trap: plist-to-json renders an unregistered nil key as a truthy empty
array, so never emit a nil value for these keys)."
  (let ((settings (copy-list *top-level-settings*)))
    ;; :null, not nil, for a user who can see no types: a nil landing
    ;; page would serialize as the truthy [].
    (setf (getf settings :landing-page)
          (or (be-landing-page user) :null))
    ;; Declared roles are deployment data that the frontend does not need
    (remf settings :new-roles)
    ;; The roles required by app-level endpoints are authorization
    ;; internals, not frontend data
    (remf settings :api-roles)
    ;; Omit absent :publisher so plist-to-json never serializes nil as [].
    (unless (getf settings :publisher)
      (remf settings :publisher))
    (let ((banner (styling-slot "banner"))
          (footer (styling-slot "footer"))
          (heading (styling-slot "heading")))
      (when banner (setf (getf settings :banner) banner))
      (when footer (setf (getf settings :footer) footer))
      (when heading (setf (getf settings :heading) heading)))
    settings))

(h:define-easy-handler (rest-info :uri "/api/info" :default-request-type :get)
  ()
  ":public: Endpoint for retrieving information about the deployed app,
including title, name, version, domain, and repl (which indicates if the app
provides a Common Lisp REPL.

GET /api/info"
  (let* ((user (require-auth (model-api-roles))))
    (when user
      (render-output (info-settings user)))))

(h:define-easy-handler (rest-css-variables
                         :uri "/api/css-variables"
                         :default-request-type :get)
  ()
  ":public: Returns a JSON map of field-name -> value for every :css-value t
field on the current user's settings record. Pure data extraction — the frontend
owns all CSS interpretation. The settings row is looked up as the \"admin\"
row but read with the requesting user's permissions; a user who cannot read
it (e.g. guest) gets an empty JSON object, never a blank body — the frontend
treats that as the default light theme.

GET /api/css-variables"
  (let* ((user (require-auth (model-api-roles)))
         (settings-id (be-value-id :settings :user user "admin")))
    (render-output
      (loop
        with record = (when settings-id
                        (be-rec settings-id user :type-key :settings))
        with rec-data = (getf record :record)
        with fields = (u:tree-get *compiled-model* :settings :fields)
        for field-key in fields by #'cddr
        for field-def in (cdr fields) by #'cddr
        when (and rec-data (getf field-def :css-value))
        append (list field-key (getf rec-data field-key))))))

(defun login-user-id (username password)
  ":private: User ID for USERNAME given PASSWORD, covering the passwordless
guest path. When the model sets :guest-allowed and USERNAME is the guest
user, returns the guest's user ID without checking PASSWORD (the guest
account carries only a seed placeholder password, which is not documented
anywhere). Otherwise both values must be strings: RBAC's login generic
specializes on (RBAC-PG STRING STRING), so a nil or non-string value on
either side returns NIL — the caller's ordinary mismatch path — instead
of signaling no-applicable-method. Empty strings stay on the a:login
path, where RBAC's own validators reject them."
  (if (and (equal username *guest*) (model-guest-allowed))
    (a:get-id *rbac* "users" *guest*)
    (when (and (stringp username) (stringp password))
      (a:login *rbac* username password))))

(h:define-easy-handler (rest-login :uri "/api/login" :default-request-type :post)
  ()
  ":public: Endpoint for logging in and getting a JWT token.

POST /api/login"
  (let* ((tree (parse-posted-json))
          (username (getf tree :username))
          (password (getf tree :password))
          (user-id (let ((id (handler-case
                               (login-user-id username password)
                               (error (e) (abort-error e
                                            :reason "Error during login")))))
                     (unless id
                       ;; Usage log: a failed login for a known or
                       ;; unknown name, logged before the abort (the
                       ;; abort never returns). Only a non-empty
                       ;; string name — a blank username is not a
                       ;; person.
                       (when (and (stringp username)
                              (plusp (length username)))
                         (record-usage username :login-failed :dedup nil
                           :ip (h:real-remote-addr)))
                       (abort-auth "Invalid username or password"))
                     id))
          (refresh-token (issue-refresh-token user-id))
          (access-token (issue-access-token user-id))
          (result `(:access-token ,access-token
                     :refresh-token ,refresh-token)))
    (store-token username refresh-token)
    ;; Usage log: guest takes this same success path (login-user-id
    ;; short-circuits a:login for the guest name).
    (record-usage username :login :dedup nil :ip (h:real-remote-addr))
    (render-output result)))

(h:define-easy-handler (rest-refresh :uri "/api/refresh" :default-request-type :post)
  ()
  ":public: Endpoint for refreshing a JWT token. This is useful for getting a
new short-lived token using a long-lived token, without requiring the user to
log in again with their username and password.

POST /api/refresh"
  (let* ((token (get-bearer-token))
          (user (when token (validate-refresh-token token)))
          (user-id (when user (a:get-id *rbac* "users" user)))
          (token-exists (when user-id
                          (handler-case
                            (be-value-id :tokens :value token "admin")
                            (error (e)
                              (abort-error e
                                :reason "Error looking up token"))))))
    (pl:pdebug :in "rest-refresh" :user user :user-id user-id
      :token-exists token-exists)
    (if token-exists
      (render-output `(:access-token ,(issue-access-token user-id)))
      (abort-auth "Invalid or expired token"))))

(defun authorized-file-path (type-key path user)
  ":private: /api/file's body as a reusable helper: the filesystem
path for the fs-backed TYPE-KEY row at logical PATH, authorized for
USER. Returns two values — the path (fs-path returns a string) and
nil on success, or nil and a reason keyword: :missing (no file or no
row) or :forbidden (row and file exist, USER lacks read). The public
file route calls this as the guest and collapses both reasons to 404;
rest-file keeps 403 vs 404."
  (let* ((fs-path (fs-path type-key path))
          (path-field (path-field type-key))
          (resource (find-resource-name type-key
                      `((,type-key ,path-field :eq ,path)))))
    (cond
      ((not (and (u:file-exists-p fs-path) resource))
        (values nil :missing))
      ((not (a:user-allowed *rbac* user "read" resource))
        (values nil :forbidden))
      (t (values fs-path nil)))))

(defun serve-api-mp4 (path)
  ":private: Keep handle-static-file's conditional GET, but use the
same range and transfer code as /p/files/ without its public cache
headers. The caller has authorized PATH for the authenticated user."
  (let ((time (or (file-write-date path) (get-universal-time))))
    (setf (h:content-type*) "video/mp4"
          (h:header-out :last-modified) (h:rfc-1123-date time)
          (h:header-out :accept-ranges) "bytes")
    (h:handle-if-modified-since time)
    (serve-authorized-file path nil "video/mp4" h:+http-ok+)))

(h:define-easy-handler (rest-file :uri "/api/file" :default-request-type :get)
  (type path)
  (let* ((type-key (parse-type type))
          (user (require-auth-with-query-token)))
    (multiple-value-bind (fs-path reason)
      (authorized-file-path type-key path user)
      (cond
        ((eq reason :missing)
          (abort-not-found "File not found" :file path))
        ((eq reason :forbidden)
          (abort-forbidden "User lacks read permission on this file."
            :user user :type type :file path))
        ((and (not (wild-pathname-p fs-path))
              (equal (h:mime-type fs-path) "video/mp4"))
          (serve-api-mp4 fs-path))
        (t (h:handle-static-file fs-path))))))

(defun shell-text (path)
  ":private: The file at PATH as text: its octets in one read-sequence
(the shape open-public-file and the tests' pp-file-bytes use), decoded
as UTF-8 explicitly. Not u:slurp, which has no external-format
argument and decodes with the image's default — a container's
environment does not guarantee it."
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (let ((octets (make-array (file-length in)
                    :element-type '(unsigned-byte 8))))
      (read-sequence octets in)
      (b:octets-to-string octets :encoding :utf-8))))

(defun shell-document (path)
  ":private: The described shell for the index.html at PATH — its text
carrying the public site's meta block (shell-with-meta) — or nil, so
that serve-frontend serves the file as it stands. The gate runs first
and inside the same handler-case: shell-meta answering nil reads
nothing, so on a model it does not admit index.html is opened once, by
h:handle-static-file, and no error line is written. Any error, from the
gate as from the read or the render, is logged and answers nil, so the
app's root can never turn into an error page over this block (the
server runs *show-lisp-errors-p* t)."
  (handler-case
      (let ((meta (shell-meta)))
        (when meta
          (shell-with-meta (shell-text path) meta)))
    (error (e)
      (pl:perror :in "serve-frontend"
        :error e
        :path path)
      nil)))

(defun serve-frontend ()
  "Serve a real file from *web-directory* if it exists; otherwise serve
index.html so client-side routing can take over. On a model whose /p/
serves its landing page's document, that index.html answer carries the
public site's meta tags and a <noscript> link to /p/ (shell-with-meta)
as Cache-Control: public, max-age=60 with no Last-Modified; any failure
in building it serves the file as it stands."
  (let* ((web-root (uiop:ensure-directory-pathname *web-directory*))
          (rel-path (h:request-pathname h:*request* "/"))
          (file (and rel-path
                  (probe-file (merge-pathnames rel-path web-root)))))
    (if (and file (not (uiop:directory-pathname-p file)))
      (h:handle-static-file file)
      (let* ((index (merge-pathnames "index.html" web-root))
             (document (shell-document index)))
        (if document
          (progn
            (setf (h:content-type*) "text/html; charset=utf-8"
                  (h:header-out "Cache-Control") "public, max-age=60")
            document)
          (h:handle-static-file index))))))

(defun start-web-server (&optional restart)
  (when (and restart *http-server*) (stop-web-server))
  (unless *http-server*
    (setf *http-server* (make-instance 'fs-acceptor
                          :address *http-host*
                          :port *http-port*
                          :document-root *doc-root*))
    (setf
      h:*show-lisp-errors-p* t
      (h:acceptor-persistent-connections-p *http-server*) nil
      h:*dispatch-table* (list
                           ;; /api/*, /health
                           'h:dispatch-easy-handlers
                           ;; /p, /p/..., /sitemap.xml, /robots.txt
                           ;; (public pages; claims only those — a
                           ;; prefix dispatcher for /p would also
                           ;; capture /posts and /piano)
                           'public-dispatcher
                           ;; everything else
                           (h:create-prefix-dispatcher "/" 'serve-frontend)))
    (pl:pinfo :in "start-web-server"
      :status "web server started"
      :endpoint (format nil "http://localhost:~d" *http-port*))
    (h:start *http-server*)))

(defun stop-web-server ()
  (h:stop *http-server*)
  (setf *http-server* nil)
  (pl:pinfo :in "start-web-server" :status "web server stopped"))

