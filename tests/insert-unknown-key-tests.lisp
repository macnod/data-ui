(in-package :data-ui)

(def-suite insert-unknown-key-suite
  :description "be-insert and be-insert-internal validate the caller's
data as received: a key that is not a field of the type is rejected —
roles with a message of its own — instead of being dropped by
full-data for a false success. Runs on the test-model fixture.")

(in-suite insert-unknown-key-suite)

;;; ---------------------------------------------------------------------------
;;; Helpers
;;; ---------------------------------------------------------------------------

(defun iuk-error-message (thunk)
  "Run THUNK; return the validation error's message, or NIL when
THUNK finishes (the ad-error-message idiom)."
  (handler-case
      (progn (funcall thunk) nil)
    (validation-error (e) (princ-to-string e))))

(defun iuk-says (message text)
  "T when MESSAGE is non-nil and contains TEXT. search, never equal:
  report-ve suffixes a Guru Meditation Number, and char-equal keeps
  the assertion independent of *print-case*."
  (and message (search text message :test #'char-equal) t))

(defun iuk-todo-id (name)
  "The id of the :todos row named NAME (admin lookup), or NIL."
  (be-value-id :todos :name name "admin"))

(defun iuk-forget-todo (name)
  "Delete the :todos row named NAME when one stands (cleanup, and
leftover removal first, so the tests stay order-independent)."
  (let ((id (iuk-todo-id name)))
    (when id (be-delete :todos id "admin"))))

(defun iuk-todo-points (id)
  "The :points of the :todos row ID, read as admin."
  (getf (getf (be-rec id "admin" :type-key :todos) :record) :points))

;;; ---------------------------------------------------------------------------
;;; A key that is not a field
;;; ---------------------------------------------------------------------------

(test iuk-stray-key-rejected
  "An otherwise complete insert plus one key that is not a field:
  be-insert signals, names the key, and writes nothing. Before the
  fix full-data dropped the key and the row was inserted."
  (iuk-forget-todo "iuk-stray")
  (let ((message
          (iuk-error-message
            (lambda ()
              (be-insert :todos '(:name "iuk-stray" :bogus 1)
                "admin")))))
    (is-true (iuk-says message
                "unknown field key :bogus for type :todos"))
    (is-false (iuk-says message "beside `data`")))
  (is-false (iuk-todo-id "iuk-stray"))
  ;; Control: the same data without the stray key inserts.
  (let ((id (be-insert :todos '(:name "iuk-ctl") "admin")))
    (is-true (uuid-p id))
    (be-delete :todos id "admin")))

(test iuk-stray-key-rejected-internal
  "be-insert-internal, the second entry point (store-token, the
  user-setting rows and the root directories go through it), makes
  the same check."
  (iuk-forget-todo "iuk-int")
  (let ((message
          (iuk-error-message
            (lambda ()
              (be-insert-internal :todos
                '(:name "iuk-int" :bogus 1) "admin")))))
    (is-true (iuk-says message
                "unknown field key :bogus for type :todos")))
  (is-false (iuk-todo-id "iuk-int")))

(test iuk-roles-in-data-rejected
  "The 2026-12-09 request: an insert with roles inside data. It
  succeeded and filed a private row; it must signal, with the message
  that says where roles goes, and write nothing."
  (iuk-forget-todo "iuk-roles")
  (let ((message
          (iuk-error-message
            (lambda ()
              (be-insert :todos
                '(:name "iuk-roles" :roles ("public")) "admin")))))
    (is-true (iuk-says message "beside `data`"))
    (is-true (iuk-says message "private"))
    (is-false (iuk-says message "unknown field key")))
  (is-false (iuk-todo-id "iuk-roles"))
  ;; Control: roles beside data inserts, and the row carries the role.
  (let ((id (be-insert :todos '(:name "iuk-roles") "admin"
                :roles '("public"))))
    (is-true (uuid-p id))
    (is (member "public"
            (a:list-resource-role-names *rbac*
              (find-resource-name :todos id))
            :test #'equal))
    (be-delete :todos id "admin")))

(test iuk-roles-in-data-kept-where-it-is-a-field
  "users and resources carry a real roles field. There roles inside
  data is a field value, not a misplaced parameter, and valid-data
  takes it; on users the insert itself succeeds. resources cannot be
  inserted into directly (:create nil, :internal t), so its half is
  the valid-data assertion. On users the memberships still come from
  the roles argument: this test claims acceptance, not effect."
  (finishes (valid-data :users '(:name "iuk-user" :roles ("public"))))
  (finishes
    (valid-data :resources '(:name "iuk:name:x" :roles ("public"))))
  (let ((user-id (a:get-id *rbac* "users" "iuk-user")))
    (when user-id (be-delete :users user-id "admin")))
  (multiple-value-bind (id inserted)
      (be-insert :users
        '(:name "iuk-user" :password "password-1" :roles ("public"))
        "admin")
    (is-true (uuid-p id))
    (is-true inserted)
    (be-delete :users id "admin")))

(test iuk-correct-inserts-unchanged
  "The check adds a rejection and changes nothing else: absent
  fields still take their defaults, a repeated identity still returns
  the first row's id, roles omitted still inserts, and empty data
  still meets the required-field error."
  (dolist (name '("iuk-dflt" "iuk-priv")) (iuk-forget-todo name))
  (multiple-value-bind (id inserted)
      (be-insert :todos '(:name "iuk-dflt" :points 3) "admin")
    (is-true inserted)
    (is (equal 3 (iuk-todo-points id)))
    (multiple-value-bind (again inserted-again)
        (be-insert :todos '(:name "iuk-dflt" :points 3) "admin")
      (is (equal id again))
      (is-false inserted-again)))
  (multiple-value-bind (id inserted)
      (be-insert :todos '(:name "iuk-priv") "admin")
    (is-true (and (uuid-p id) inserted))
    (is (equal 0 (iuk-todo-points id))))
  ;; Empty data is no unknown key: the required :name still fails it.
  (is-true
    (iuk-error-message (lambda () (be-insert :todos nil "admin"))))
  (dolist (name '("iuk-dflt" "iuk-priv")) (iuk-forget-todo name)))

;;; ---------------------------------------------------------------------------
;;; Through the handler, in the driver's shape
;;; ---------------------------------------------------------------------------

(test iuk-rest-insert-roles-in-data-is-400
  "roles inside data answers 400 with the message, where it answered
  a success envelope. th-atr-rest-insert stubs the transport only;
  the handler, require-auth and be-insert run for real."
  (iuk-forget-todo "iuk-rest")
  (handler-case
      (progn
        (th-atr-rest-insert
          :tree '(:type "todos" :data (:name "iuk-rest" :roles ("public")))
          :token "atr-token-admin")
        (fail "the insert should have been rejected"))
    (atr-aborted (e)
      (is (= 400 (atr-aborted-code e)))
      (is-true (iuk-says (atr-aborted-message e) "beside `data`"))))
  (is-false (iuk-todo-id "iuk-rest")))

(test iuk-rest-insert-roles-beside-data
  "Control: the same body with roles beside data answers the success
  envelope (render-output is stubbed to identity here) and the row
  stands."
  (iuk-forget-todo "iuk-rest-ok")
  (let ((reply
          (th-atr-rest-insert
            :tree '(:type "todos" :data (:name "iuk-rest-ok")
                     :roles ("public"))
            :token "atr-token-admin")))
    (is-true (uuid-p (getf reply :id)))
    (is (eq :true (getf reply :inserted)))
    (is-true (iuk-todo-id "iuk-rest-ok")))
  (iuk-forget-todo "iuk-rest-ok"))
