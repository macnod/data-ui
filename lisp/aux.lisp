(in-package :data-ui)

(defparameter *guru-meditation-number-function*
  (make-hash-table :test 'equal))

(define-condition validation-error (simple-error error)
  ((context :initarg :context :reader context))
  (:report (lambda (c s)
             (apply #'format s
               (simple-condition-format-control c)
               (simple-condition-format-arguments c)))))

(defun signal-validation-error (format-control &rest format-arguments)
  (error 'validation-error
    :format-control format-control
    :format-arguments format-arguments
    :context 'validation))

(defun eformat (s &rest params)
  ":private: Formats S with PARAMS, just like the FORMAT function would. But, it
first replaces any single newline in S with a space *unless* that newline is
followed by whitespace (to preserve indented lists, bullets, poems, code
blocks, etc.). Paragraph breaks (two or more consecutive newlines) are
preserved. The result is trimmed of leading/trailing whitespace. This is useful
for formatting error messages and multi-line strings. It's main purpose is to
make long texts readable in the source code without affecting the formatting of
the final string."
  (let ((ss (re:regex-replace-all "([^\\n])\\n([^\\s])" s "\\1 \\2")))
    (u:trim (apply #'format (append (list nil ss) params)))))

(defun plist-repeated-keys (plist)
  ":private: Returns a list of non-distinct keys in PLIST. If there are no
repeated keys, returns NIL."
  (loop with seen = (make-hash-table)
    for key in plist by #'cddr
    do (incf (gethash key seen 0))
    finally (return (remove-if-not
                      (lambda (k) (> (gethash k seen) 1))
                      (u:hash-keys seen)))))

(defun add-to-plist (plist plist-new)
  ":private: Returns a new plist that is the result of adding the key-value
pairs from PLIST-NEW to PLIST. If a key exists in both PLIST and PLIST-NEW,
the value from PLIST-NEW is used. This function works only for PLISTS that
have unique keys. If there are duplicate keys, this function throws an error.
The function does not modify the original PLIST or PLIST-NEW."
  (let ((repeated-in-plist (plist-repeated-keys plist))
         (repeated-in-plist-new (plist-repeated-keys plist-new)))
    (when repeated-in-plist
      (error "PLIST has repeated keys ~{~s~^, ~}" repeated-in-plist))
    (when repeated-in-plist-new
      (error "PLIST-NEW has repeated keys ~{~s~^, ~}" repeated-in-plist-new)))
  (loop with keys = (u:distinct-values
                      (append
                        (u:plist-keys plist)
                        (u:plist-keys plist-new)))
    for key in keys
    for value = (or (getf plist-new key) (getf plist key))
    appending (list key value)))

(defun remove-null-value-pairs (plist)
  ":private: Returns a new plist that is the result of removing any key-value
pairs from PLIST where the value is NIL. This function does not modify the
original PLIST."
  (loop for k in plist by #'cddr
    for v in (cdr plist) by #'cddr
    when v append (list k v)))

(defun gmn-fname (guru-meditation-number)
  (gethash
    (subseq guru-meditation-number 0 (position #\- guru-meditation-number))
    *guru-meditation-number-function*))

(defun guru-meditation-number (function-name format-string &key
                                (condition #'error)
                                params
                                log)
  ":private: Generates a log entry and signals an error condition with a Guru
Guru Meditation Number. FUNCTION-NAME is a string with the name of the function
where the error occurred. FORMAT-STRING is a format string like the one the
FORMAT function accepts. CONDITION is the function to call to signal the error
condition. It defaults to ERROR. LOG is a plist that will be used to make a log
entry. If LOG does not include the :in key, that key is filled in with the value
from FUNCTION-NAME. If LOG does not include the :error key, then the string
created from the format string and parameters is used. If the LOG does not
include the :gmn key, then the key is added to LOG with a Guru Meditation Number
generated with the function name (converted into a 6-digit hexadecimal hash) and
a random hexadecimal number with 3 digits. The format of the Guru Meditation
Number is XXXXXX-XXX. The function name can be extracted from that number with
the GMN-FNAME funcition."
  (let* ((fname-hash (u:hash-string function-name :size 6))
          (number (format nil "~a-~a" fname-hash (u:random-hex-number 3)))
          (in (getf log :in function-name))
          (text (apply #'format (append (list nil format-string) params)))
          (text-gmn (format nil "~a [Guru Meditation Number ~a]" text number))
          (logpl (add-to-plist
                   log
                   (list :in in :error text :guru-meditation-number number))))
    (setf (gethash fname-hash *guru-meditation-number-function*) function-name)
    ;; The log gets a redacted copy (redact-log-plist); the condition
    ;; keeps the original text.
    (pl:plog :error (redact-log-plist logpl))
    (funcall condition text-gmn)))

(defun gmn-ve (function-name format-string &key params log)
  ":private: Shortcut for calling GURU-MEDITATION-NUMBER with the
SIGNAL-VALIDATION-ERROR function."
  (guru-meditation-number function-name format-string
    :params params :log log :condition #'signal-validation-error))

(defmacro report-ve (function-name format-string &rest var-specs)
  "Report a validation error. FUNCTION-NAME is the name of the function where
REPORT-VE is called. FORMAT-STRING is a format string like the ones that the
FORMAT function accepts. VAR-SPECS is a list of variable names. If a variable
name in this list is prefixed with a tilde (~), it forms part of the list of
variables to be passed to FORMAT-STRING. The variables are passed to
FORMAT-STRING without the tilde. All variables, prefixed by a tilde or not
are passed to the logger, stripped of any tilde."
  (let* ((cleaned (mapcar (lambda (spec)
                            (if (and (symbolp spec)
                                  (char= (char (symbol-name spec) 0) #\~))
                              (intern (subseq (symbol-name spec) 1)
                                (symbol-package spec))
                              spec))
                    var-specs))
          (param-symbols (remove-if-not
                           (lambda (spec)
                             (and (symbolp spec)
                               (char= (char (symbol-name spec) 0) #\~)))
                           var-specs))
          (param-cleaned (mapcar (lambda (sym)
                                   (intern (subseq (symbol-name sym) 1)
                                     (symbol-package sym)))
                           param-symbols))
          (log-pairs (mapcan (lambda (sym)
                               (list (u:make-keyword sym) sym))
                       cleaned)))
    `(gmn-ve ,function-name ,format-string
       :params (list ,@param-cleaned)
       :log (list ,@log-pairs))))

(defun gmn-e (function-name format-string &key params log)
  ":private: Shortcut for calling GURU-MEDITATION-NUMBER with the ERROR
function."
  (guru-meditation-number function-name format-string
    :params params :log log :condition #'error))

(defmacro report-e (function-name format-string &rest var-specs)
  "Report an error with automatic param and log construction.

   Symbols starting with ~ are included in :params (without the ~).
   All symbols go into :log (without the ~)."
  (let* ((cleaned (mapcar (lambda (spec)
                            (if (and (symbolp spec)
                                     (char= (char (symbol-name spec) 0) #\~))
                                (intern (subseq (symbol-name spec) 1)
                                        (symbol-package spec))
                                spec))
                          var-specs))
         (param-symbols (remove-if-not
                         (lambda (spec)
                           (and (symbolp spec)
                                (char= (char (symbol-name spec) 0) #\~)))
                         var-specs))
         (param-cleaned (mapcar (lambda (sym)
                                  (intern (subseq (symbol-name sym) 1)
                                          (symbol-package sym)))
                                param-symbols))
         (log-pairs (mapcan (lambda (sym)
                              (list (u:make-keyword sym) sym))
                            cleaned)))
    `(gmn-e ,function-name ,format-string
       :params (list ,@param-cleaned)
       :log (list ,@log-pairs))))

;;
;; BEGIN Log redaction
;;
;; A log at INFO and above carries no credential this repository knows by
;; shape: a token, a password field's value, a raw JSON body, the
;; built-in Secrets value. The two error funnels — guru-meditation-number
;; above (report-e / report-ve) and abort-request in rest.lisp — log a
;; copy of their plist through redact-log-plist, and the access line's
;; URI goes through redact-uri. The rule reads keys and model metadata,
;; never patterns: free text (a search term above all), third-party
;; condition text, and a credential stored in an ordinary :text field are
;; not recognized. DEBUG is not covered — rbac and the backend log query
;; values there.
;;

(defparameter *log-redacted* "<redacted>"
  ":private: What a redacted credential reads as in a log entry.")

(defparameter *log-redacted-keys*
  '(:token :auth :authorization :access-token :refresh-token
    :password :current-password :new-password :json)
  ":private: Log-plist keys whose value is a credential by the key alone,
whatever it is and wherever it sits in a redacted plist.")

(defparameter *log-filters-keys* '(:filters :filters-json :filter)
  ":private: Log-plist keys whose value is a filters value and goes through
redact-filters: the raw GET text (rest-list, rest-id, rest-column), the
text a parse-filters failure reports (:filters-json), and the parsed
tuples (inbound-filters, rest-update, rest-delete) — and the one tuple
valid-filter reports under :filter.")

(defun credential-field-p (type field)
  ":private: T when FIELD of TYPE is a credential field: every compiled
:password field (:users :password, :settings :current-password and
:new-password, an author's own) and exactly the built-in :secrets
:value, which is :type :text and secret all the same. TYPE and FIELD
are each a wire string or a keyword. An argument that is neither, an
unknown type or field, no compiled model and anything malformed answer
NIL — it never signals, because the access line asks it of request
text."
  (and (or (stringp type) (keywordp type))
       (or (stringp field) (keywordp field))
       (u:plistp *compiled-model*)
       (let* ((type-key (u:make-keyword type))
              (type-def (getf *compiled-model* type-key))
              (field-key (u:make-keyword field)))
         (and (u:plistp type-def)
           (u:plistp (getf type-def :fields))
           (let ((field-def (u:tree-get *compiled-model* type-key :fields
                            field-key)))
             (and field-def
               (or (eq (getf field-def :type) :password)
                   (and (eq type-key :secrets) (eq field-key :value)))))))))

(defun log-proper-list-p (list)
  ":private: T when LIST is a proper list, nil-terminated at its last cons;
NIL for an atom and for a dotted list, signaling on neither. The
redaction walk asks this before u:plistp or length touches a list, so a
malformed one is only a value."
  (and (listp list)
    (null (cdr (last list)))))

(defun credential-tuple-p (tuple)
  ":private: T when TUPLE — a proper list or a vector, as a handler holds a
filter or as its wire text parses — has at least two elements whose
first two, a type and a field in wire strings or in keywords, name a
credential field (credential-field-p); well-formed or not. NIL for
anything else; never signals."
  (and (typecase tuple
        (cons (log-proper-list-p tuple))
        (vector t)
        (t nil))
    (>= (length tuple) 2)
    (credential-field-p (elt tuple 0) (elt tuple 1))
    t))

(defun filters-json-safe-p (text)
  ":private: T when TEXT — a filters parameter as the wire sends it — is a
JSON array no tuple of which names a credential field. NIL for anything
else, text that does not parse included."
  (handler-case
      (let ((parsed (y:parse text :json-arrays-as-vectors t
                             :object-as :hash-table)))
        (and (vectorp parsed)
          (notany #'credential-tuple-p parsed)
          t))
    (error () nil)))

(defun redact-filters (filters)
  ":private: One filters value — as the wire sends it (the GET parameter's
text) or as a handler holds it (a list of tuples, one tuple, a bare
UUID) — unchanged, or *log-redacted* in its place. Never a rewritten
copy, and never a signal. A list is replaced whole when the list itself
or any of its elements is a tuple whose first two elements name a
credential field. A string passes only as a bare UUID (the allow-id form
of /api/delete) or as a JSON array no tuple of which names one, so text
that does not parse is replaced whole too. Whole on purpose: no
request's text is re-serialized, no value hides inside a malformed
tuple, and the cost falls only on the rare line that names a credential
field — its other tuples go with it."
  (cond
    ((null filters) filters)
    ((stringp filters)
      (if (or (uuid-p filters) (filters-json-safe-p filters))
        filters
        *log-redacted*))
    ((log-proper-list-p filters)
      (if (or (credential-tuple-p filters)
              (some #'credential-tuple-p filters))
        *log-redacted*
        filters))
    (t filters)))

(defun url-decoded (text)
  ":private: TEXT as Hunchentoot decodes a query parameter — %XX pairs, and
+ as space — or TEXT itself when it does not decode."
  (handler-case (h:url-decode text)
    (error () text)))

(defun uri-query-pieces (query)
  ":private: QUERY — the text after a request URI's ? — one (name value
raw) triple per &-separated piece: the name and the value split at the
first = and each URL-decoded the way Hunchentoot decodes GET parameters
(a missing = leaves the value empty), and the piece as sent."
  (loop for raw in (re:split "&" query)
    for at = (position #\= raw)
    collect (list (url-decoded (if at (subseq raw 0 at) raw))
                  (url-decoded (if at (subseq raw (1+ at)) ""))
                  raw)))

(defun query-value (pieces name)
  ":private: The URL-decoded value of the first piece named NAME among
PIECES — the one Hunchentoot's get-parameter answers — or NIL."
  (loop for (piece-name value) in pieces
    when (string= piece-name name)
    return value))

(defun redact-uri-piece (piece credential-lookup)
  ":private: One (name value raw) PIECE of a URI query as the access log
prints it: the piece as sent, or its name over *log-redacted* when it is
the token parameter, the value parameter of a credential-field lookup
(CREDENTIAL-LOOKUP), or a filters parameter redact-filters replaces."
  (destructuring-bind (name value raw) piece
    (flet ((redacted ()
             (concatenate 'string
               (if (position #\= raw) (subseq raw 0 (position #\= raw)) raw)
               "=" *log-redacted*)))
      (cond
        ((string= name "token") (redacted))
        ((and credential-lookup (string= name "value")) (redacted))
        ((and (string= name "filters")
              (string= (redact-filters value) *log-redacted*))
          (redacted))
        (t raw)))))

(defun redact-uri (uri)
  ":private: A request URI as the access log prints it, with its
credentials replaced by *log-redacted*. Only the query changes, and in
it only three parameters: token, wherever it appears — the
case-sensitive name get-access-token reads, so tokens=, xtoken= and
TOKEN= are not authentication spellings and stay as they are; value,
when the same query's type and field parameters, URL-decoded, name a
credential field (rest-value-id carries a looked-up value there, and
every status it can answer logs the URI at info or above); and filters,
whole, when redact-filters replaces its URL-decoded value. The path and
every other parameter stay byte for byte as they were. A non-string is
returned unchanged, and nothing signals: text that does not URL-decode
is read as sent."
  (if (not (stringp uri))
    uri
    (let ((at (position #\? uri)))
      (if (not at)
        uri
        (let* ((pieces (uri-query-pieces (subseq uri (1+ at))))
               (credential-lookup
                 (credential-field-p (query-value pieces "type")
                   (query-value pieces "field"))))
          (concatenate 'string
            (subseq uri 0 (1+ at))
            (format nil "~{~a~^&~}"
              (mapcar (lambda (piece)
                        (redact-uri-piece piece credential-lookup))
                pieces))))))))

(defun redact-log-context (plist keys)
  ":private: The first of PLIST's KEYS — :type or :type-key, :field or
:field-key — that holds a string or a keyword: the model context the
sibling :data and :value of that plist are read against."
  (loop for key in keys
    for value = (getf plist key)
    when (or (stringp value) (keywordp value))
    return value))

(defun redact-log-data (data type)
  ":private: Record DATA — a field plist of TYPE — with every credential
field's value (credential-field-p) replaced by *log-redacted*. The other
fields follow the ordinary value rules, except that a field named like a
filters key is a field here, not a filters value."
  (loop for (key value) on data by #'cddr
    append
    (list key
      (cond
        ((credential-field-p type key) *log-redacted*)
        ((and value (member key *log-redacted-keys*)) *log-redacted*)
        (t (redact-log-node value))))))

(defun redact-log-value (key value type field)
  ":private: VALUE, logged under KEY beside its plist's model context TYPE
and FIELD (redact-log-context), under the rule the key names: a
credential key is *log-redacted*; a filters key goes through
redact-filters; a :value of a credential field is *log-redacted*; a
:data is record data of TYPE; anything else is walked on."
  (cond
    ((and value (member key *log-redacted-keys*)) *log-redacted*)
    ((member key *log-filters-keys*) (redact-filters value))
    ((and (eq key :value) (credential-field-p type field)) *log-redacted*)
    ((and (eq key :data) type
          (log-proper-list-p value) (u:plistp value))
      (redact-log-data value type))
    (t (redact-log-node value))))

(defun redact-log-node (node)
  ":private: NODE — a value somewhere in a log plist — redacted: a plist is
walked key by key (redact-log-value) and a proper list element by
element, so a list of records or of tuples is covered. Anything else —
an atom, a dotted list, a vector, an object — is a value and stays the
same object."
  (cond
    ((and (log-proper-list-p node) (u:plistp node))
      (let ((type (redact-log-context node '(:type :type-key)))
            (field (redact-log-context node '(:field :field-key))))
        (loop for (key value) on node by #'cddr
          append (list key (redact-log-value key value type field)))))
    ((log-proper-list-p node)
      (mapcar #'redact-log-node node))
    (t node)))

(defun redact-log-plist (plist)
  ":private: A redacted copy of PLIST — the plist report-e, report-ve and
abort-request log — with PLIST itself untouched, so the response still
carries the original details. Every key survives, in order, and only a
credential value changes: the value of a credential key
(*log-redacted-keys*) at any depth, a filters value that names a
credential field (redact-filters) under :filters, :filters-json or
:filter, a credential field's value in record :data beside a sibling
:type or :type-key, and a single :value beside :type / :type-key and
:field / :field-key naming a credential field. The internal spellings
are read beside the wire ones because valid-value-type and db-value log
:type-key and :field-key. Other keys and values survive as they are,
and nothing signals: dotted lists, vectors, objects and nil are values."
  (redact-log-node plist))

;;
;; END Log redaction
;;

;; TODO: Tests
(defun add-to-list (existing-list &rest new-elements)
  (let ((to-add (set-difference new-elements existing-list :test 'equal)))
    (append existing-list to-add)))

(defun stable-set-difference (list-1 list-2 &key (test #'equal))
  ":private: Like set-difference, but retains the order of LIST-1."
  (loop with keys = (set-difference list-1 list-2 :test test)
    for key in list-1
    when (u:has keys key) collect key))

(defun scoped-path (type-key path)
  (u:join-paths (format nil "~(~a~)" type-key) path))

(defun placeholders (fields &key (start-at 1))
  (loop for a from start-at to (1- (+ start-at (length fields)))
    collect (format nil "$~d" a)))

(defun value-or-nil (value)
  ":private: Returns value unless value is the keyword :null, in which case this
function returns NIL. This is useful for dealing the values that the database
returns for fields that are null."
  (if (equal value :null) nil value))

(defparameter *model-text-max-length* 262144
  ":private: Cap on model text accepted by READ-MODEL-TEXT (characters,
comments included). The largest model today is about 17K; 256K leaves room
for heavily spaced and commented large models.")

(defparameter *model-text-max-depth* 64
  ":private: Cap on nesting depth accepted by READ-MODEL-TEXT. The deepest
model today is 8; this cap, not the length cap, keeps a paren nest from
exhausting the stack.")

(defparameter *model-text-max-float-digits* 7
  ":private: Most digits (both sides of the point combined) a float literal
may carry in model text. Seven survive single precision exactly.")

(defun model-text-shadow (text)
  ":private: Shadow copy of TEXT for lexical checks: every string becomes
\"\" (plus any newlines it contained), every ; comment is dropped, and a
comment's newline is kept — so shadow line N is line N of TEXT. Iterative,
one pass, O(n). Signals report-ve on an unterminated string. The shadow is
what VALID-MODEL-SHADOW and VALID-MODEL-TOKENS scan: because all suspicious
characters live only inside strings and comments, and those are blanked
here, the shadow's view of string/comment boundaries matches the reader's."
  (with-output-to-string (out)
    (let ((len (length text))
          (state :code)
          (i 0)
          (line 1))
      (declare (ignorable state))
      (loop
        while (< i len)
        for ch = (char text i)
        do
        (ecase state
          (:code
            (cond
              ((char= ch #\") (write-char #\" out) (setf state :string))
              ((char= ch #\;) (setf state :comment))
              (t (when (char= ch #\Newline) (incf line))
                 (write-char ch out))))
          (:string
            (cond
              ((char= ch #\\)
               (let ((next (and (< (1+ i) len) (char text (1+ i)))))
                 (when (char= (or next #\Null) #\Newline)
                   (write-char #\Newline out))
                 (incf i)))
              ((char= ch #\") (write-char #\" out) (setf state :code))
              ((char= ch #\Newline) (write-char #\Newline out))))
          (:comment
            (when (char= ch #\Newline)
              (write-char #\Newline out)
              (setf state :code))))
        (incf i))
      (when (eq state :string)
        (report-ve "model-text-shadow"
          "model text line ~a: unterminated string" ~line)))))

(defun valid-model-char-p (ch)
  ":private: T when CH is allowed in a model-text shadow: ASCII letters and
digits, dash, colon, dot, parens, the shadow's own \"\" pair, whitespace
(space, tab, newline, return), or the one leading quote."
  (or (char<= #\a ch #\z)
      (char<= #\A ch #\Z)
      (char<= #\0 ch #\9)
      (member ch '(#\- #\: #\. #\( #\) #\" #\' #\Space #\Tab #\Newline
                   #\Return)
              :test #'char=)))

(defun valid-model-quote (shadow)
  ":private: Check the leading quote on SHADOW: the first non-whitespace
character must be ', the next non-whitespace character after it must be (,
and ' must not appear again. Signals report-ve otherwise. Returns T. Runs
last in VALID-MODEL-SHADOW — the atom-after-quote shape ('not-a-plist
(...)) has balanced parens, so only the quote rule catches the trailing
list."
  (flet ((reject ()
           (report-ve "valid-model-quote"
             "model text must be one quoted plist '(...)'")))
    (let ((start (position-if
                  (lambda (ch) (not (member ch '(#\Space #\Tab #\Newline
                                                 #\Return)
                                      :test #'char=)))
                  shadow)))
      (unless (and start (char= (char shadow start) #\'))
        (reject))
      (let ((open (position-if
                   (lambda (ch) (not (member ch '(#\Space #\Tab #\Newline
                                                  #\Return)
                                       :test #'char=)))
                   shadow :start (1+ start))))
        (unless (and open (char= (char shadow open) #\()) (reject))
        (when (position #\' shadow :start (1+ start)) (reject)))
      t)))

(defun valid-model-shadow (shadow)
  ":private: Character, quote, paren and trailing-content checks on SHADOW
(the output of MODEL-TEXT-SHADOW). Signals report-ve on the first violation
with the line number; returns T otherwise. Newlines survive MODEL-TEXT-SHADOW
from comments and strings, so shadow line N is line N of the original text."
  (loop
    with line = 1
    with depth = 0
    with closed = nil
    for ch across shadow
    do
    (unless (valid-model-char-p ch)
      (let ((display
              (handler-case (format nil "~a" ch)
                (error () (format nil "~a" (char-name ch))))))
        (report-ve "valid-model-shadow"
          "model text line ~a: disallowed character ~a" ~line ~display)))
    (when (char= ch #\Newline) (incf line))
    (cond
      ((char= ch #\() (incf depth)
        (let ((max *model-text-max-depth*))
          (when (> depth max)
            (report-ve "valid-model-shadow"
              "model text line ~a: nesting deeper than ~a" ~line ~max))))
      ((char= ch #\))
        (decf depth)
        (when (< depth 0)
          (report-ve "valid-model-shadow"
            "model text line ~a: unbalanced ')'" ~line))
        (when (and (zerop depth) (not closed))
          (setf closed t)))
      ((and closed (not (member ch '(#\Space #\Tab #\Newline #\Return)
                            :test #'char=)))
        (report-ve "valid-model-shadow"
          "model text line ~a: content after the model's closing ')'" ~line)))
    finally
    (unless (zerop depth)
      (report-ve "valid-model-shadow"
        "model text: ~a unclosed '('" ~depth))
    (return (valid-model-quote shadow))))

(defun model-text-token-p (token)
  ":private: T when TOKEN matches an allowed model-text token shape:
keyword (colon + letters/digits/dashes, no second colon), integer
(-?digits), simple float (-?digits.digits with at most
*MODEL-TEXT-MAX-FLOAT-DIGITS* digits total), or t / nil (either case).
Anything else — 1e3, .5, 1., +1, foo, a:b, ::x — is NIL."
  (flet ((digit-p (ch) (char<= #\0 ch #\9)))
    (cond
      ((member token '("t" "T" "nil" "NIL") :test #'equal) t)
      ((and (>= (length token) 2)
            (char= (char token 0) #\:)
            (notevery (lambda (ch) (char= ch #\:)) token)
            (every
              (lambda (ch)
                (or (char<= #\a ch #\z)
                    (char<= #\A ch #\Z)
                    (digit-p ch)
                    (char= ch #\-)))
              (subseq token 1)))
       t)
      (t
       (let* ((dash-p (and (> (length token) 1)
                           (char= (char token 0) #\-)))
              (body (if dash-p (subseq token 1) token))
              (dot (position #\. body)))
         (if dot
           ;; simple float: digits.digits, one dot, digit on both sides
           (and (every
                  (lambda (ch)
                    (or (char<= #\0 ch #\9) (char= ch #\.)))
                  body)
             (= (count #\. body :test #'char=) 1)
             (/= dot 0)
             (/= dot (1- (length body)))
             (<= (count-if
                   (lambda (ch) (char<= #\0 ch #\9)) body)
               *model-text-max-float-digits*))
           ;; integer: digits only
           (and (plusp (length body))
             (every (lambda (ch) (char<= #\0 ch #\9)) body))))))))

(defun model-text-float-shape-p (token)
  ":private: T when TOKEN matches -?digits.digits regardless of digit
count (the shape alone). VALID-MODEL-TOKENS uses this to give floats with
too many digits their own message."
  (let* ((dash-p (and (> (length token) 1)
                      (char= (char token 0) #\-)))
         (body (if dash-p (subseq token 1) token))
         (dot (position #\. body)))
    (and dot
      (every
        (lambda (ch) (or (char<= #\0 ch #\9) (char= ch #\.)))
        body)
      (= (count #\. body :test #'char=) 1)
      (/= dot 0)
      (/= dot (1- (length body))))))

(defun model-text-token-digit-count (token)
  ":private: Digits (0-9) in TOKEN."
  (count-if (lambda (ch) (char<= #\0 ch #\9)) token))

(defun model-text-token-error (token line)
  ":private: Signal the right report-ve for an invalid TOKEN on LINE: a
float shape with more than *MODEL-TEXT-MAX-FLOAT-DIGITS* digits gets the
digit-count message; anything else is an invalid token. Long tokens are
never embedded — the message names their length instead."
  (let* ((digits (model-text-token-digit-count token))
         (shown (if (<= (length token) 40) token
                  (format nil "(~a characters)" (length token))))
         (max *model-text-max-float-digits*))
    (if (and (model-text-float-shape-p token) (> digits max))
      (report-ve "valid-model-tokens"
        "model text line ~a: float ~a has more than ~a digits" ~line ~shown
        ~max)
      (report-ve "valid-model-tokens"
        "model text line ~a: invalid token ~a" ~line ~shown))))

(defun valid-model-tokens (shadow)
  ":private: Check every token in SHADOW against the allowed shapes (see
MODEL-TEXT-TOKEN-P): keywords, integers, simple floats of at most
*MODEL-TEXT-MAX-FLOAT-DIGITS* digits, t, nil. Signals report-ve on the first
violation with its line. Runs only after VALID-MODEL-SHADOW, so the shadow
holds only allowed characters. Bare symbols never reach the reader, so they
are never interned. Returns T."
  (loop
    with line = 1
    with start = nil
    for i from 0 to (length shadow)
    for done = (= i (length shadow))
    for ch = (and (not done) (char shadow i))
    do
    (when (or done
              (member ch '(#\( #\) #\" #\' #\Space #\Tab #\Newline #\Return)
                :test #'char=))
      (when start
        (let ((token (subseq shadow start i)))
          (unless (model-text-token-p token)
            (model-text-token-error token line)))
        (setf start nil))
      (when (and ch (char= ch #\Newline)) (incf line)))
    (unless (or done start)
      (when (and ch (not (member ch '(#\( #\) #\" #\' #\Space #\Tab
                                      #\Newline #\Return)
                            :test #'char=)))
        (setf start i))))
  t)

(defun valid-model-data (form)
  ":private: Walk FORM (the plist read by READ-MODEL-TEXT) and signal
report-ve on any value that is not model data: strings, integers,
single-floats, keywords, t, nil, or lists of those. A backstop behind the
token rule — it fires only if the token grammar and the reader disagree.
Lists are walked with dolist and recursion is only into list elements, so
recursion depth equals paren depth (at most *MODEL-TEXT-MAX-DEPTH*); a list
with 100,000 elements does not deepen the stack. Returns T."
  (labels
    ((bad (value)
       (let* ((kind (format nil "~a" (type-of value)))
              (text (format nil "~s" value))
              (short (when (<= (length text) 40)
                       (format nil " ~a" text))))
         (report-ve "valid-model-data"
           "model text: ~a~a not allowed in model data" ~kind ~short)))
     (valid-value (value)
       (typecase value
         (null t)
         ((or keyword string integer) t)
         (single-float t)
         (symbol (if (member value '(t nil)) t (bad value)))
         (cons (dolist (element value) (valid-value element)) t)
         (otherwise (bad value)))))
    (valid-value form)))

(defun read-model-text (text)
  ":public: Read model text (an LLM or user artifact) under a closed
lexical vocabulary, returning (quote <plist>) like a plain READ of '(...).
The text is capped at *MODEL-TEXT-MAX-LENGTH* characters; a shadow copy
(strings and ; comments blanked, newlines kept — see MODEL-TEXT-SHADOW) is
checked for allowed characters, exactly one leading ' before (, balanced
and depth-capped parens, and nothing after the closing paren; every token
must be a keyword, an integer, a simple float of at most
*MODEL-TEXT-MAX-FLOAT-DIGITS* digits, t or nil. The original text is then
read with *READ-EVAL* nil as a backstop, and the plist read is walked by
VALID-MODEL-DATA. Signals report-ve (validation-error) on any violation.
Callers take CADR, as with plain READ."
  (unless (and (stringp text) (<= (length text)
                                 *model-text-max-length*))
    (report-ve "read-model-text"
      "model text exceeds ~a characters"
      ~*model-text-max-length*))
  (let* ((shadow (model-text-shadow text))
         (valid-shadow (valid-model-shadow shadow))
         (valid-tokens (valid-model-tokens shadow))
         (form (handler-case
                 (let ((*read-eval* nil))
                   (read-from-string text))
                 (error ()
                   (report-ve "read-model-text"
                     "model text could not be read")))))
    (declare (ignore valid-shadow valid-tokens))
    (valid-model-data (cadr form))
    (list 'quote (cadr form))))

(defun get-deployed-admin-password (model-name)
  ":private: ADMIN_PASSWORD from the deploy script's secrets.env for
MODEL-NAME, or NIL when there is no such file. The path must match
DEPLOY_STATE_DIR in scripts/data-ui (DATA_UI_STATE/deploy/<name>), which
moved off ~/.local/state/data-ui-deploy when DATA_UI_STATE was introduced."
  (handler-case
    (fourth
      (re:split
        "\\n|="
        (u:slurp
          (u:join-paths
            (u:getenv "DATA_UI_STATE" :default "/data/data-ui")
            "deploy" model-name "secrets.env"))))
    (file-error () nil)))

;;
;; BEGIN Public file classification and segment decoding
;;

(defparameter *public-file-content-types*
  '(("png" . "image/png")
    ("jpg" . "image/jpeg")
    ("jpeg" . "image/jpeg")
    ("gif" . "image/gif")
    ("webp" . "image/webp")
    ("mp4" . "video/mp4")
    ("pdf" . "application/pdf"))
  "The public file route's extension whitelist: the stored path's
extension (the route does not sniff bytes) must name one of these, so
the public route cannot become a generic download path. mp4 is the one
video type served; svg and html are refused: both can run script on the
site's origin.")

(defun public-file-content-type (path)
  ":private: The Content-Type the public file route sends for a
stored PATH — its extension in the route's whitelist — or nil when
the route refuses it. The one classification the route and the
renderer share, so a page never shows a link the route answers 404."
  (cdr (assoc (string-downcase (or (u:file-extension path) ""))
              *public-file-content-types* :test #'equal)))

(defun public-file-kind (path)
  ":private: :image when the route serves PATH as an image, :file
when it serves it any other way (pdf and mp4), nil when it refuses it
(svg, html, an extension not on the whitelist)."
  (let ((type (public-file-content-type path)))
    (cond
      ((null type) nil)
      ((u:starts-with type "image/") :image)
      (t :file))))

(defun public-video-p (path)
  ":private: T when the public file route serves PATH as a video — its
extension names a whitelist entry whose type is video/* (mp4) — else
nil. It classifies by the same table the route does, so a page never
draws a player for a path the route answers 404."
  (let ((type (public-file-content-type path)))
    (and type (u:starts-with type "video/") t)))

(defun hex-byte (hi lo)
  ":private: Two hex characters to a byte value, or nil."
  (let ((h (digit-char-p hi 16))
        (l (digit-char-p lo 16)))
    (and h l (+ (* 16 h) l))))

(defun percent-decode-segment (segment)
  ":private: %XX pairs to bytes, the bytes through UTF-8, nothing
else — never + to space (a file named a+b.png must stay findable).
NIL on anything it cannot decode (defense in depth for a future
Hunchentoot or Flexi-Streams default; over the wire a malformed
escape is Hunchentoot's 400 before dispatch)."
  (with-input-from-string (in segment)
    (loop
      with buffer = (make-array 64
                          :element-type '(unsigned-byte 8)
                          :fill-pointer 0 :adjustable t)
      for ch = (read-char in nil nil)
      while ch
      do (cond
           ((char= ch #\%)
             (let ((hi (read-char in nil nil))
                   (lo (read-char in nil nil)))
               (let ((byte (and hi lo (hex-byte hi lo))))
                 (unless byte
                   (return-from percent-decode-segment nil))
                 (vector-push-extend byte buffer))))
           (t
             ;; Only ASCII travels the raw path; anything else has
             ;; already lost its encoding. Refuse, never guess.
             (let ((code (char-code ch)))
               (if (< code 128)
                 (vector-push-extend code buffer)
                 (return-from percent-decode-segment nil)))))
      finally
      (return
        (handler-case
            (b:octets-to-string
              (subseq buffer 0 (fill-pointer buffer))
              :encoding :utf-8)
          (error () nil))))))

(defun public-segment-safe-p (segment)
  ":private: NIL when a decoded path segment is empty, holds NUL, a
C0 control or DEL, a decoded slash, or a backslash, or is .. or . —
no request string becomes a filesystem path except through the file
route's own joins, and a decoded %2F must not become one either."
  (and segment
    (plusp (length segment))
    (not (find-if
           (lambda (c)
             (let ((code (char-code c)))
               (or (< code 32) (= code 127))))
           segment))
    (not (position #\/ segment))
    (not (position #\\ segment))
    (not (member segment '(".." ".") :test #'string=))))

(defun public-decode-segments (raw-segments)
  ":private: Decode a list of raw segments; nil when any fails to
decode or fails path safety."
  (let ((segments
          (loop for raw in raw-segments
            collect (percent-decode-segment raw))))
    (when (every #'public-segment-safe-p segments)
      segments)))

;;
;; END Public file classification and segment decoding
;;
