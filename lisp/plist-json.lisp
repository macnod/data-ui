(in-package :data-ui)

;;
;; plist -> JSON
;;

(defun escape-json-string (str)
  "Escapes a string for safe inclusion in JSON.
   Handles \", \\, and all control characters (including newlines)."
  (with-output-to-string (out)
    (loop for char across str
          do (case char
               (#\" (write-string "\\\"" out))
               (#\\ (write-string "\\\\" out))
               (#\backspace (write-string "\\b" out))
               (#\page (write-string "\\f" out))
               (#\newline (write-string "\\n" out))
               (#\return (write-string "\\r" out))
               (#\tab (write-string "\\t" out))
               (t
                (if (and (char<= #\nul char) (char<= char #\us)) ; control characters
                    (format out "\\u~4,'0x" (char-code char))
                    (write-char char out)))))))

(defun plist-to-json-atom (x &key (nil-value "[]"))
  "Convert an atom to its JSON representation."
  (cond
    ((null x) nil-value)
    ((eq x :false) "false")
    ((or (eq x t) (eq x :true)) "true")
    ((eq x :null) "null")
    ((stringp x)
     (format nil "\"~a\"" (escape-json-string x)))
    ((numberp x)
     (princ-to-string x))
    ((symbolp x)
     (format nil "\"~(~a~)\"" x))
    (t
     (princ-to-string x))))

(defvar *json-boolean-keys*
  (make-hash-table :test 'eq)
  "Registry of keys whose values must be serialized as JSON booleans.
  When a key in this table has value T, emit \"true\"; when NIL, emit
  \"false\".  Register new boolean keys with REGISTER-JSON-BOOLEAN-KEY.")

(defun register-json-boolean-key (key)
  "Mark KEY (a keyword symbol) as a boolean key for JSON serialization."
  (setf (gethash key *json-boolean-keys*) t))

(defun json-boolean-key-p (key)
  "Return non-nil if KEY is a registered boolean key."
  (gethash key *json-boolean-keys*))

;; Register known boolean keys
(register-json-boolean-key :read-only)
;; :hide-label stays registered: only t and an explicit nil take the
;; boolean special cases (true / false — never the [] an unregistered
;; nil would render, which is truthy in JavaScript). The scoped values
;; (:add, :update, :view, :everywhere) fall through to the symbol path
;; and serialize as lowercase strings. Deliberately not true for
;; :everywhere: an older bundle hides only on a strict === true, so it
;; shows a scoped label rather than losing one, while legacy t keeps
;; hiding everywhere on old and new bundles alike.
(register-json-boolean-key :hide-label)
(register-json-boolean-key :hide-list)
(register-json-boolean-key :searchable)
(register-json-boolean-key :sortable)
(register-json-boolean-key :guest-allowed)
(register-json-boolean-key :page-description-open)
(register-json-boolean-key :guest-auto)
(register-json-boolean-key :not-null)
(register-json-boolean-key :path)
(register-json-boolean-key :identity)
(register-json-boolean-key :hidden-by-default)
;; :keep-open rides be-action's sync result (docs/rest.md → POST
;; /api/actions): true when the hook changed nothing the edit form must
;; reload. Registered so an explicit nil serializes as false, never []
;; (truthy in JS) — the same reason :hide-list above is registered.
(register-json-boolean-key :keep-open)

(defun plist-to-json-plist (plist &key (nil-value "[]"))
  "Convert a plist to a JSON object."
  (with-output-to-string (s)
    (write-char #\{ s)
    (loop for (key value) on plist by #'cddr
          for first = t then nil
          for key-sym = (if (keywordp key) key (u:make-keyword key))
          for key-str = (format nil "~(~a~)" key)
          for val-str = (cond
                          ;; Registered boolean keys: emit true/false
                          ((and 
                             (json-boolean-key-p key-sym)
                             (eq value t))
                           "true")
                          ((and
                             (json-boolean-key-p key-sym)
                             (null value))
                           "false")
                          (t (plist-to-json-aux value :nil-value nil-value)))
          do (unless first
               (write-char #\, s))
             (format s "\"~a\":~a" key-str val-str))
    (write-char #\} s)))

(defun plist-to-json-list (lst &key (nil-value "[]"))
  "Convert a regular list (not a plist) to a JSON array."
  (with-output-to-string (s)
    (write-char #\[ s)
    (loop for el in lst
          for first = t then nil
          do (let ((el-str (plist-to-json-aux el :nil-value nil-value)))
               (unless first
                 (write-char #\, s))
               (write-string el-str s)))
    (write-char #\] s)))

(defun plist-to-json-aux (x &key (nil-value "[]"))
  "Internal recursive dispatcher for plist-to-json."
  (cond
    ((atom x) (plist-to-json-atom x :nil-value nil-value))
    ((u:plistp x) (plist-to-json-plist x :nil-value nil-value))
    (t (plist-to-json-list x))))

(defun plist-to-json (data &key (nil-value "[]"))
  "Converts a nested plist (or regular list) into a JSON string according to the specified rules.
   Requires `u:plistp` to be available."
  (plist-to-json-aux data :nil-value nil-value))


;;
;; JSON -> plist
;;

(defun json-string-to-symbol (str)
  "Convert a JSON key string to a keyword symbol (upper-cased)."
  (intern (string-upcase str) :keyword))

(defun parse-json-atom (token)
  "Parse a JSON atomic value (string, number, true, false, null)."
  (let ((result (cond
                  ((stringp token)
                    token)
                  ((numberp token)
                    token)
                  ((eq token yason:true) :true)
                  ((eq token yason:false) :false)
                  ((eq token :null) :null)
                  (t
                    (error "Unexpected JSON atom: ~S" token)))))
    result))

(defun json-to-plist-object (obj)
  "Convert a parsed JSON object (alist of (string . value)) to a plist."
  (loop for (key . value) in obj
        nconc (list (json-string-to-symbol key)
                    (json-to-plist-aux value))))

(defun json-to-plist-array (arr)
  "Convert a parsed JSON array (list) to a regular Lisp list."
  (mapcar #'json-to-plist-aux arr))

(defun json-to-plist-aux (x)
  "Internal recursive dispatcher."
  (cond
    ((null x) nil)                      ; [] or null in some contexts → nil
    ((and
       (listp x)
       (every #'listp x)
       (= (handler-case (length (car x)) (error (e) (declare (ignore e)) 0)) 4)
       (operator-string-p (handler-case (third (car x)) (error (e) (declare (ignore e)) ""))))
      (loop for y in x
        collect
        (loop for z in (butlast y)
          collect (json-string-to-symbol z) into keys
          finally (return (append keys (last y))))))
    ((and
       (listp x)
       (every (lambda (pair) (and (consp pair) (stringp (car pair)))) x))
      ;; It's a JSON object (represented as alist with string keys)
      (json-to-plist-object x))
    ((listp x)
     ;; It's a JSON array
     (json-to-plist-array x))
    (t
     ;; atom: string, number, t, :false, :null
     (parse-json-atom x))))

(defun json-to-plist (json)
  "Converts a JSON string into a nested plist / list structure (inverse of
plist-to-json).  Returns a plist for top-level objects, a list for top-level
arrays."
  (let ((yason:*parse-object-as* :alist)
         (yason:*parse-json-booleans-as-symbols* t))
    (handler-case
      (json-to-plist-aux (yason:parse json))
      (error (e) (error "Failed to parse JSON: ~a" e)))))
