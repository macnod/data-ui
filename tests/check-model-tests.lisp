(in-package :data-ui)

;; Tests for the :check-model action hook (the backlog item "Syntax
;; check"): three suites, by what they need.
;;
;; check-model-pure-suite needs neither a model nor a database: the
;; registry entry, resolve-hook-form's rejections, the compile-time
;; field validator (validate-model probes), the hook itself called
;; directly (validate-deploy-model-text is pure), the compile of
;; models/modelbank.lisp, and the keep-open JSON spelling.
;;
;; check-model-integration-suite runs on modelbank-test, whose :models
;; carries the :check button: be-action end to end.
;;
;; check-model-plain-sync-suite runs on test-model, whose :test-action is
;; the nil-returning :test-sync hook — modelbank-test has no plain sync
;; hook — and pins that such a hook's result gains no :keep-open.

(def-suite check-model-pure-suite
  :description ":check-model registry, factory, compile-time and hook
tests (no model, no DB)")

(def-suite check-model-integration-suite
  :description ":check-model through be-action (modelbank-test)")

(def-suite check-model-plain-sync-suite
  :description "be-action's plain sync result is unchanged (test-model)")

;;; ---------------------------------------------------------------------------
;;; Fixtures
;;; ---------------------------------------------------------------------------

;; Probe for non-execution: model text must never run code, so a #.
;; form that sets this proves nothing ran it.
(defvar *cm-probe* nil)

(defun th-cm-valid-text (name)
  "Model text that passes validate-deploy-model-text — a quoted
plist whose :types names one table type with a text identity field —
under NAME."
  (format nil "'(:title \"Check\" :name \"~a\" :version \"0.1\"
  :types (:notes (:table t
    :create :auto :update :auto :delete :auto :display t
    :fields (:name (:type :text :identity t
      :ui (:label \"Name\" :widget :textbox)
      :source (:view :main :column :name :agg :first)
      :column t :not-null t :unique t))
    :list-form (:fields t)
    :update-form (:fields t)
    :add-form (:fields t))))"
    name))

(defparameter *cm-valid-model* (th-cm-valid-text "cm-valid")
  "A valid model under one name.")
(defparameter *cm-other-valid-model* (th-cm-valid-text "cm-other")
  "A valid model under another name: proof that the typed text, not
the saved one, was what got checked.")
(defparameter *cm-unclosed*
  "'(:types (:notes (:fields (:body (:type :text))))"
  "A syntax error: one paren short.")
(defparameter *cm-sharp-dot*
  "'(:name \"x\" :types (:a #.(setf *cm-probe* t)))"
  "A reader-macro probe: rejected, and never run.")
(defparameter *cm-no-types*
  "'(:title \"No types\" :name \"cm-no-types\")"
  "A quoted plist with no :types key.")
(defparameter *cm-bad-ui*
  "'(:title \"X\" :name \"cm-bad-ui\" :types (:notes (:table t
  :fields (:body (:type :text :ui (:bogus 1))))))"
  "A model whose error comes from validate-model: an unknown :ui key.")

(defun th-cm-invalid-cases ()
  "The invalid model texts the failed path runs on: (label text)."
  (list
    (list "syntax error" *cm-unclosed*)
    (list "#. probe" *cm-sharp-dot*)
    (list "no :types" *cm-no-types*)
    (list "unknown :ui key" *cm-bad-ui*)
    (list "empty string" "")
    (list "not a string" 123)))

(defun th-cm-ungmn (text)
  "TEXT without its Guru Meditation Number. report-e appends one whose
last three digits are random, so two calls on the same fault differ
only there."
  (re:regex-replace-all
    " \\[Guru Meditation Number [0-9a-f]+-[0-9a-f]+\\]" text ""))

(defun th-cm-validator-message (text)
  "validate-deploy-model-text's message for TEXT, Guru Meditation Number
removed: the string the hook must return as the reason."
  (th-cm-ungmn
    (getf (validate-deploy-model-text text) :error)))

(defun th-cm-read-model (relative-path)
  "The raw plist of the model file at RELATIVE-PATH under the package
root — an explicit path, so nothing in models/local/ can shadow it —
read the way set-model reads a file."
  (cadr (read-model-text
          (u:slurp (u:join-paths *package-root* relative-path)))))

(defun th-cm-probe-model (action)
  "A one-type model for validate-model probes: :models carries :name,
:model (text), :rating (integer) and :draft (a text field with no
column), and a :check button whose action is ACTION."
  (list
    :models
    (list :table t :create :auto :update :auto :delete :auto :display t
      :type-roles '("models-user")
      :views (list :main (list :tables '(:models)))
      :fields (list
                :name (list :type :text :identity t
                        :ui (list :label "Name" :widget :textbox)
                        :source (list :view :main :column :name
                                :agg :first)
                        :column t :not-null t)
                :model (list :type :text
                         :ui (list :label "Model Code" :widget :code)
                         :source (list :view :main :column :model
                                 :agg :first)
                         :column t)
                :rating (list :type :integer
                          :ui (list :label "Rating" :widget :stars)
                          :source (list :view :main :column :rating
                                  :agg :first)
                          :column t)
                :draft (list :type :text
                         :ui (list :label "Draft" :widget :textbox))
                :check (list :type :button
                         :ui (list :label "Check" :widget :button)
                         :action action))
      :list-form (list :fields t)
      :update-form (list :fields t)
      :add-form (list :fields t))))

(defun th-cm-probe-error (action)
  "The message validate-model raises for a probe model whose :check
button's action is ACTION — nil when it raises none. A validation
error is what the hook's own validator raises; an error of any other
kind is named as such, so a crash cannot pass for a clean rejection."
  (handler-case
      (progn (validate-model (th-cm-probe-model action)) nil)
    (validation-error (e) (th-cm-ungmn (format nil "~a" e)))
    (error (e) (format nil "some other error: ~a" e))))

(defun th-cm-hook ()
  "The :check-model hook function, as compile-field resolves it."
  (resolve-hook-form '(:check-model :field :model)
    :kind :action :type-key :models :field-key :check))

;;; ---------------------------------------------------------------------------
;;; Pure tests (no model, no DB)
;;; ---------------------------------------------------------------------------

(in-suite check-model-pure-suite)

(test check-model-is-registered-as-an-action
  ":check-model sits in the registry as an :action hook taking one
:keyword parameter, and is listed under its kind."
  (let ((entry (get-hook :check-model)))
    (is-true entry)
    (is (eq (hook-entry-kind entry) :action))
    (is (equal (hook-entry-parameters entry) '(:field :keyword))))
  (is-true (member :check-model (list-hook-names :action)))
  (is-false (member :check-model (list-hook-names :validation)))
  (is-false (member :check-model (list-hook-names :lifecycle))))

(test check-model-resolves-to-a-function
  "A well-formed action form resolves to the hook function."
  (is-true (functionp (th-cm-hook))))

(test check-model-factory-rejects-a-bad-field
  "A bare-keyword form (which skips valid-hook-params), a form with no
:field, and a non-keyword :field (the :keyword tag is pass-through) are
all caught at the factory, as validation errors."
  (signals validation-error
    (resolve-hook-form :check-model :kind :action))
  (signals validation-error
    (resolve-hook-form '(:check-model) :kind :action))
  (signals validation-error
    (resolve-hook-form '(:check-model :field "model") :kind :action)))

(test check-model-field-must-be-a-text-field
  "validate-model — hence compile-field's button branch — accepts a
:field that is a text column or a text field with no column, and
rejects an integer field, a button, a field the type lacks, and a
:field that is not a keyword or is missing."
  (dolist (action '(:model :draft :name))
    (is (null (th-cm-probe-error (list :check-model :field action)))
        ":field ~a must compile" action))
  (is (search "must be a :text field; it is :INTEGER"
      (th-cm-probe-error '(:check-model :field :rating))))
  (is (search "must be a :text field; it is :BUTTON"
      (th-cm-probe-error '(:check-model :field :check))))
  (is (search ":field :NO-SUCH-FIELD does not exist"
      (th-cm-probe-error '(:check-model :field :no-such-field))))
  (is (search "requires :field to be a keyword"
      (th-cm-probe-error '(:check-model))))
  (is (search "requires :field to be a keyword"
      (th-cm-probe-error '(:check-model :field "model")))))

(test check-model-leaves-deploy-model-params-alone
  ":deploy-model's :field is not run through the :check-model
validator: the guard in compile-field's button branch keys on the
hook's name."
  (is (null (th-cm-probe-error '(:deploy-model :field :model)))))

(test check-model-hook-prefers-typed-data
  "Typed :data wins over the saved record, whatever the record holds."
  (let ((hook (th-cm-hook))
        (record (list :model *cm-unclosed*)))
    (is (equal (funcall hook :models :check record "someone"
                  :data (list :model *cm-valid-model*))
        (list :status "complete" :keep-open t)))
    (is (equal (funcall hook :models :check record "someone"
                  :data (list :model *cm-other-valid-model*))
        (list :status "complete" :keep-open t)))
    (let ((result (funcall hook :models :check
                     (list :model *cm-valid-model*) "someone"
                     :data (list :model *cm-unclosed*))))
      (is (equal (getf result :status) "failed"))
      (is (equal (th-cm-ungmn (getf result :message))
            (th-cm-validator-message *cm-unclosed*))))))

(test check-model-hook-distinguishes-blank-from-absent
  "A present blank — \"\" or nil (JSON null) — is the user's text and
fails as empty; only an absent key falls back to the record."
  (let ((hook (th-cm-hook))
        (record (list :model *cm-valid-model*)))
    (dolist (blank (list "" nil))
      (let ((result (funcall hook :models :check record "someone"
                        :data (list :model blank))))
        (is (equal (getf result :status) "failed"))
        (is (equal (getf result :message) "model text is empty"))))
    (dolist (data (list nil (list :description "x") "not a plist" 42))
      (let ((result (funcall hook :models :check record "someone"
                        :data data)))
        (is (equal result (list :status "complete" :keep-open t))
            "data ~s must fall back to the record" data)))))

(test check-model-hook-falls-back-to-the-saved-model
  "With no typed text, the saved :model is checked — valid or not."
  (let ((hook (th-cm-hook)))
    (is (equal (funcall hook :models :check
                  (list :model *cm-valid-model*) "someone")
          (list :status "complete" :keep-open t)))
    (let ((result (funcall hook :models :check
                   (list :model *cm-unclosed*) "someone")))
      (is (equal (getf result :status) "failed"))
      (is (equal (th-cm-ungmn (getf result :message))
            (th-cm-validator-message *cm-unclosed*))))))

(test check-model-hook-reports-the-validator-s-message
  "Every failure carries validate-deploy-model-text's own message and
:keep-open t, and never signals."
  (let ((hook (th-cm-hook)))
    (dolist (case (th-cm-invalid-cases))
      (let* ((label (first case))
             (text (second case))
             (result (funcall hook :models :check nil "someone"
                       :data (list :model text))))
        (is (equal (getf result :status) "failed") "~a" label)
        (is-true (getf result :keep-open) "~a" label)
        (is (equal (th-cm-ungmn (getf result :message))
              (th-cm-validator-message text))
            "~a" label)))))

(test check-model-hook-never-runs-the-text
  "A #. form in the model text is rejected without being read, and the
hook changes no global: the compiled model is the same object after."
  (let* ((*cm-probe* nil)
         (compiled *compiled-model*)
         (result (funcall (th-cm-hook) :models :check nil "someone"
                    :data (list :model *cm-sharp-dot*))))
    (is (equal (getf result :status) "failed"))
    (is-false *cm-probe*)
    (is (eq *compiled-model* compiled))))

(test check-model-hook-ignores-its-other-arguments
  "The hook reads neither the type, nor the button, nor the user, nor
the roles: the same text gives the same verdict under each."
  (let ((hook (th-cm-hook)))
    (dolist (user (list "someone" "admin" nil))
      (is (equal (funcall hook :models :check nil user
                    :roles '("deployer")
                    :data (list :model *cm-valid-model*))
            (list :status "complete" :keep-open t))))))

(test modelbank-compiles-with-check
  "models/modelbank.lisp carries the Check button beside Deploy and
its synthesized status companion, and compiles cleanly (a pure
compile-model: no database is touched)."
  (let* ((model (th-cm-read-model "models/modelbank.lisp"))
         (compiled (compile-model (getf model :types)))
         (check (u:tree-get compiled :models :fields :check))
         (status (u:tree-get compiled :models :fields :check-status)))
    (is (equal (getf model :version) "0.8")
        "the version is bumped for the :visible-only-to type key")
    (is (equal (getf check :type) :button))
    (is (equal (getf check :action) '(:check-model :field :model)))
    (is (equal (u:tree-get check :ui :label) "Check"))
    (is-true (functionp (getf check :compiled-hook)))
    (is (equal (getf status :create-sql)
          "model_check_status text not null default 'idle'"))
    (is (equal (getf status :name-sql) "model_check_status"))
    (is (equal (u:tree-get status :ui :label) "Check Status"))
    (is-true (u:tree-get status :ui :read-only))))

(test modelbank-demo-link-is-independent-of-generation
  "A model can be published without a running application. Adding its
URL later must not require editing the prompt or the generated source."
  (let* ((model (th-cm-read-model "models/modelbank.lisp"))
         (models (getf (compile-model (getf model :types)) :models))
         (generate (u:tree-get models :fields :generate :action)))
    (is (eq :app-url (getf models :featured-link-field)))
    (is-false (u:tree-get models :fields :app-url :not-null))
    (is (eq :link (u:tree-get models :fields :app-url :ui :widget)))
    (is (equal "Try the application"
          (u:tree-get models :fields :app-url :ui :open-label)))
    (is-true (member :app-url (u:tree-get models :add-form :fields)))
    (is (eq :description (getf (rest generate) :description-field)))
    (is (eq :model (getf (rest generate) :model-field)))))

(test modelbank-test-fixture-mirrors-modelbank
  "The three Model Bank buttons are defined identically in the demo
and in its test fixture."
  (let ((demo (th-cm-read-model "models/modelbank.lisp"))
        (fixture (th-cm-read-model "models/test/modelbank-test.lisp")))
    (dolist (button '(:check :deploy :generate))
      (is (equal (u:tree-get demo :types :models :fields button)
            (u:tree-get fixture :types :models :fields button))
          "~a must match the demo" button))))

(test keep-open-serializes-as-a-json-boolean
  ":keep-open is a registered boolean key: t is true, an explicit nil
is false (never [], which is truthy in JS), and an absent key stays
absent."
  (is-true (json-boolean-key-p :keep-open))
  (is (equal (plist-to-json (list :status "complete" :keep-open t))
        "{\"status\":\"complete\",\"keep-open\":true}"))
  (is (equal (plist-to-json (list :status "complete" :keep-open nil))
        "{\"status\":\"complete\",\"keep-open\":false}"))
  (is (equal (plist-to-json (list :status "complete"))
        "{\"status\":\"complete\"}")))

;;; ---------------------------------------------------------------------------
;;; Integration (with-model "modelbank-test")
;;; ---------------------------------------------------------------------------

(in-suite check-model-integration-suite)

(defun th-cm-make-user (name)
  "Create NAME as a plain models-user — neither deployer nor ai-user —
through the ordinary insert path. Returns NAME."
  (th-make-user name :roles '("models-user"))
  name)

(defun th-cm-drop-user (name)
  "Delete USER when an earlier run left them behind. Safe when absent."
  (let ((id (a:get-id *rbac* "users" name)))
    (when id (be-delete :users id "admin"))))

(defun th-cm-drop-row (name)
  "Delete the :models row named NAME through be-delete (its resource
goes with it), when one is left over. Safe when absent."
  (let ((id (be-value-id :models :name name "admin")))
    (when id (be-delete :models id "admin"))))

(defun th-cm-insert-row (user name model-text &key roles)
  "Insert a :models row named NAME for USER with MODEL-TEXT stored.
ROLES rides be-insert: nil makes the row private to USER and admin."
  (be-insert :models
    (list :name name
      :description "check-model test"
      :model model-text)
    user
    :roles roles))

(defmacro th-cm-with-row ((id user name model-text &key roles) &body body)
  "Make USER (a plain models-user), insert a :models row named NAME
holding MODEL-TEXT for them, bind its id to ID, run BODY, then delete
the row and the user — however BODY ends. A row or user of the same
name left by an earlier run is dropped first, so tests need no order."
  `(progn
     (th-cm-drop-row ,name)
     (th-cm-drop-user ,user)
     (th-cm-make-user ,user)
     (unwind-protect
       (let ((,id (th-cm-insert-row ,user ,name ,model-text
                     :roles ,roles)))
         (unwind-protect
           (progn ,@body)
           (th-cm-drop-row ,name)))
       (th-cm-drop-row ,name)
       (th-cm-drop-user ,user))))

(defun th-cm-record (id)
  "The :models record ID as admin reads it (admin reaches every row)."
  (getf (rec id "admin" :type-key :models) :record))

(defun th-cm-status (id)
  "The row's check-status companion."
  (getf (th-cm-record id) :check-status))

(defun th-cm-stored-model (id)
  "The row's stored :model."
  (getf (th-cm-record id) :model))

(defun th-cm-check (id user text)
  "Press Check on the row ID as USER with TEXT typed in the form."
  (be-action :models id :check user (list :model text)))

(test check-valid-typed-data-completes
  "Typed :data with text that compiles: the result is complete with
:keep-open t, the status column reads complete, the row's stored
:model is not written, and the loaded model is the same object."
  (let ((compiled *compiled-model*))
    (th-cm-with-row (id "cm-own" "cm-own-row" *cm-unclosed*)
      (let ((result (th-cm-check id "cm-own" *cm-valid-model*)))
        (is (equal result (list :status "complete" :keep-open t)))
        (is (equal (th-cm-status id) "complete"))
        (is (equal (th-cm-stored-model id) *cm-unclosed*)
            "the saved :model is never written")
        (is (eq *compiled-model* compiled)
            "nothing recompiled or reloaded the model")))))

(test check-invalid-typed-data-fails
  "Typed :data that does not compile — a syntax error, a #. probe that
must not run, a missing :types, an unknown :ui key, a blank, a
non-string — fails with :keep-open t and the validator's own message;
the status column reads \"failed: <message>\"; the stored :model does
not change."
  (let ((*cm-probe* nil))
    (th-cm-with-row (id "cm-own" "cm-own-row" *cm-valid-model*)
      (dolist (case (th-cm-invalid-cases))
        (let* ((label (first case))
               (text (second case))
               (result (th-cm-check id "cm-own" text)))
          (is (equal (getf result :status) "failed") "~a" label)
          (is-true (getf result :keep-open) "~a" label)
          (is (equal (th-cm-ungmn (getf result :message))
                (th-cm-validator-message text))
              "~a" label)
          (is (equal (th-cm-status id)
                (format nil "failed: ~a" (getf result :message)))
              "~a" label)
          (is (equal (th-cm-stored-model id) *cm-valid-model*)
              "~a" label)))
      (is-false *cm-probe*)
      (is (search "failed" (th-cm-status id))))))

(test check-empty-typed-data-does-not-fall-back
  "An explicit blank in :data — \"\" or nil (JSON null) — is the
user's text, not a missing key: with a valid model saved on the row
the verdict is still \"model text is empty\", never a check of the
stale saved copy."
  (th-cm-with-row (id "cm-blank" "cm-blank-row" *cm-valid-model*)
    (dolist (blank (list "" nil))
      (let ((result (th-cm-check id "cm-blank" blank)))
        (is (equal (getf result :status) "failed"))
        (is-true (getf result :keep-open))
        (is (equal (getf result :message) "model text is empty"))))
    (is (equal (th-cm-status id) "failed: model text is empty"))
    (is (equal (th-cm-stored-model id) *cm-valid-model*))))

(test check-falls-back-to-the-saved-model
  "Without the key in :data — :data omitted, nil, or carrying only
other fields — the saved :model is what gets checked: complete when
it compiles, failed when it does not."
  (th-cm-with-row (id "cm-saved" "cm-saved-row" *cm-valid-model*)
    (dolist (result (list (be-action :models id :check "cm-saved")
                          (be-action :models id :check "cm-saved" nil)
                          (be-action :models id :check "cm-saved"
                            (list :description "x"))))
      (is (equal result (list :status "complete" :keep-open t))))
    (is (equal (th-cm-status id) "complete")))
  (th-cm-with-row (id "cm-saved-bad" "cm-saved-bad-row" *cm-unclosed*)
    (let ((result (be-action :models id :check "cm-saved-bad")))
      (is (equal (getf result :status) "failed"))
      (is-true (getf result :keep-open))
      (is (equal (th-cm-ungmn (getf result :message))
            (th-cm-validator-message *cm-unclosed*))))))

(test check-needs-no-special-role
  "A plain models-user — neither deployer nor ai-user — checks her own
row and gets the verdict."
  (th-cm-with-row (id "cm-plain" "cm-plain-row" "")
    (let ((roles (a:list-user-role-names *rbac* "cm-plain")))
      (is-false (member "deployer" roles :test #'equal))
      (is-false (member "ai-user" roles :test #'equal)))
    (let ((result (th-cm-check id "cm-plain" *cm-valid-model*)))
      (is (equal result (list :status "complete" :keep-open t)))
      (is (equal (th-cm-status id) "complete")))))

(test check-peer-without-update-permission-is-refused
  "A models-user peer cannot check a row he may not update: be-action
refuses with a validation error before anything runs, and the status
column stays idle."
  (th-cm-drop-row "cm-private-row")
  (th-cm-drop-user "cm-owner")
  (th-cm-drop-user "cm-peer")
  (th-cm-make-user "cm-owner")
  (th-cm-make-user "cm-peer")
  (unwind-protect
    (let ((id (th-cm-insert-row "cm-owner" "cm-private-row"
                *cm-valid-model*)))
      (unwind-protect
        (progn
          (is-true id)
          (is-false (user-allowed-resource "cm-peer" id "update"))
          (signals validation-error
            (th-cm-check id "cm-peer" *cm-unclosed*))
          (is (equal (th-cm-status id) "idle")))
        (th-cm-drop-row "cm-private-row")))
    (th-cm-drop-row "cm-private-row")
    (th-cm-drop-user "cm-owner")
    (th-cm-drop-user "cm-peer")))

(test check-is-repeatable-and-guarded-while-running
  "A failed check re-runs cleanly to complete on the same row. A
status left at running — the sync hook never leaves one, so it is
forced — refuses a second call and changes nothing."
  (th-cm-with-row (id "cm-again" "cm-again-row" "")
    (let ((failed (th-cm-check id "cm-again" *cm-unclosed*)))
      (is (equal (getf failed :status) "failed"))
      (is (equal (th-cm-status id)
            (format nil "failed: ~a" (getf failed :message)))))
    (let ((complete (th-cm-check id "cm-again" *cm-valid-model*)))
      (is (equal complete (list :status "complete" :keep-open t))
          "the second run completes")
      (is (equal (th-cm-status id) "complete")))
    (be-set-field-value :models id :check-status "running" "admin")
    (signals validation-error
      (th-cm-check id "cm-again" *cm-unclosed*))
    (is (equal (th-cm-status id) "running"))))

(test failed-result-without-keep-open-stays-plain
  "A sync failure built without :keep-open — :deploy-model's role
check on a row whose owner is no deployer — reaches the caller exactly
as built: no key on the Lisp side, none on the wire."
  (th-cm-with-row (id "cm-nodeploy" "cm-nodeploy-row" "")
    (let* ((result (be-action :models id :deploy "cm-nodeploy"))
           (json (plist-to-json
                   (list :status "success" :result result))))
      (is (equal result
            (list :status "failed" :message "deployer role required")))
      (is-false (getf result :keep-open))
      (is-false (search "keep-open" json)))))

(test check-wire-shape
  "fe-fields puts the button on the update form alone and its status
companion on the update form; the action's answer carries keep-open as
a JSON boolean on both verdicts."
  (let ((fe (fe-fields :models "admin")))
    (dolist (form '(:list-form :add-form :view-form))
      (is-false (getf (getf fe form) :check)
          "~a must not carry the button" form))
    (is-true (getf (getf fe :update-form) :check))
    (is-true (getf (getf fe :update-form) :check-status))
    (dolist (form '(:list-form :add-form))
      (is-false (getf (getf fe form) :check-status)
          "~a must not carry the status companion" form)))
  (th-cm-with-row (id "cm-wire" "cm-wire-row" "")
    (dolist (case (list (list *cm-valid-model* "complete")
                        (list "" "failed")))
      (let* ((text (first case))
             (status (second case))
             (result (th-cm-check id "cm-wire" text))
             (json (plist-to-json
                     (list :status "success" :result result))))
        (is (search "\"keep-open\":true" json))
        (is (search (format nil "\"status\":\"~a\"" status) json))))))

(test modelbank-test-loads-check-and-its-status-column
  "The compiled fixture carries the button's hook and the companion
column, read-only and labelled from the button's label."
  (let ((check (u:tree-get *compiled-model* :models :fields :check))
        (status (u:tree-get *compiled-model* :models :fields
                    :check-status)))
    (is-true (functionp (getf check :compiled-hook)))
    (is-false (getf check :column) "a button stores nothing")
    (is (equal (getf status :create-sql)
          "model_check_status text not null default 'idle'"))
    (is (equal (u:tree-get status :ui :label) "Check Status"))
    (is-true (u:tree-get status :ui :read-only))
    (is (equal (getf status :default) "idle"))))

;;; ---------------------------------------------------------------------------
;;; The plain sync contract (with-model "test-model")
;;; ---------------------------------------------------------------------------

(in-suite check-model-plain-sync-suite)

(test plain-sync-hook-gains-no-keep-open
  "A hook that returns nil — test-model's :test-action (:test-sync) —
gets be-action's plain complete plist: no :keep-open on the Lisp side,
none on the wire, and its status column still reads complete. The
existing sync hooks keep their wire shape byte for byte."
  (be-delete :todos '((:todos :name :eq "cm-plain-sync-todo")) "admin")
  (unwind-protect
    (let ((id (be-insert :todos
                '(:name "cm-plain-sync-todo" :points 1) "admin")))
      (is-true id)
      (let* ((result (be-action :todos id :test-action "admin"))
             (json (plist-to-json
                     (list :status "success" :result result))))
        (is (equal result (list :status "complete")))
        (is-false (getf result :keep-open))
        (is (equal json
              "{\"status\":\"success\",\"result\":{\"status\":\"complete\"}}"))
        (is (equal (getf (getf (rec id "admin" :type-key :todos)
                              :record)
                        :test-action-status)
              "complete"))))
    (be-delete :todos '((:todos :name :eq "cm-plain-sync-todo"))
      "admin")))
