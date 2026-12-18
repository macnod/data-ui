;; Purpose: :ui :hidden-by-default tests (backlog item
;;   "Default-hidden list columns"): the closed-set key and its
;;   t / nil value rule, the JSON boolean registration, the
;;   untouched timestamp-override grammar, and the flag riding every
;;   form's field entry verbatim. Compile and wire probes run bare
;;   against compile-model's return value — no model fixture, no
;;   database: the suite binds *compiled-model* itself (the
;;   identity-wire-tests.lisp pattern).
;; Author: Sofia
;; Created: 2026-12-17
;; Prompt: the item's canonical plan, "Plan: Default-hidden list
;;   columns" (kind Simple), via loop-implement-plan

(in-package :data-ui)

(def-suite hidden-by-default-suite
  :description "The :ui :hidden-by-default subkey: the t / nil value
rule, its JSON boolean serialization, and the verbatim wire")

(in-suite hidden-by-default-suite)

;;; --- Helpers ---
;;;
;;; hidden-by-default-suite reuses widget-compile
;;; (widget-tests.lisp) and iw-count (identity-wire-tests.lisp),
;;; both loaded earlier by data-ui.asd.

(defun hbd-types ()
  "Types plist: :hbd-post flags an author field (:title), an injected
timestamp override (:created-at — widget omitted, finalize-ui fills
:textbox) and an explicit nil (:body); :hbd-bare is the control: no
flag, no override, its list form naming :created-at — the closed
ui gate, non-vacuous because :note carries a widget."
  (list
    :hbd-post
    (list :table t :create :auto :update :auto :delete :auto
      :views (list :main (list :tables '(:hbd-post)))
      :fields (list
                :title (list :type :text :identity t
                        :ui (list :label "Title" :widget :textbox
                                  :hidden-by-default t)
                        :source (list :view :main :column :title
                                  :agg :first)
                        :column t :not-null t)
                :body (list :type :text
                        :ui (list :label "Body" :widget :textarea
                                  :hidden-by-default nil)
                        :source (list :view :main :column :body
                                  :agg :first)
                        :column t)
                :created-at (list
                              :ui (list :label "Posted" :read-only t
                                    :hidden-by-default t)))
      :list-form (list :fields '(:title :body :created-at))
      :add-form (list :fields t)
      :update-form (list :fields t)
      :view-form (list :fields t))
    :hbd-bare
    (list :table t :create :auto :update :auto :delete :auto
      :views (list :main (list :tables '(:hbd-bare)))
      :fields (list
                :note (list :type :text :identity t
                        :ui (list :label "Note" :widget :textbox)
                        :source (list :view :main :column :note
                                  :agg :first)
                        :column t :not-null t))
      :list-form (list :fields '(:note :created-at :updated-at))
      :add-form (list :fields t)
      :update-form (list :fields t))))

(defun hbd-compile ()
  "Compile (hbd-types) and return the whole compiled model plist
(type-key to type-def) — the shape *compiled-model* holds and
fe-fields looks type keys up in. compile-model runs no SQL."
  (compile-model (hbd-types)))

(defun hbd-form (type-key form)
  "One whole fe-fields FORM for TYPE-KEY — a plist of field key to
wire entry — read as \"admin\" under a *compiled-model* bound to
the compiled fixture (the binding restores on exit). An entry is
\(getf (hbd-form type-key form) :key)."
  (let ((*compiled-model* (hbd-compile)))
    (getf (fe-fields type-key "admin") form)))

(defun hbd-error-string (thunk)
  "Run THUNK, return nil when it returns normally, else the error
message string."
  (handler-case
      (progn (funcall thunk) nil)
    (error (e) (format nil "~a" e))))

(defun hbd-plist-with (plist key value)
  "A copy of PLIST with KEY's value replaced by VALUE (KEY must be a
key of PLIST)."
  (loop for (k v) on plist by #'cddr
    append (list k (if (eq k key) value v))))

(defun hbd-types-with-created-at (created-at-def)
  "The fixture's types plist with :hbd-post's :created-at override
swapped for CREATED-AT-DEF — one lever on one field, everything
else as the fixture has it (the tro-types-with precedent in
timestamp-override-tests.lisp)."
  (let ((post (getf (hbd-types) :hbd-post)))
    (hbd-plist-with (hbd-types) :hbd-post
      (hbd-plist-with post :fields
        (hbd-plist-with (getf post :fields) :created-at
          created-at-def)))))

;;; --- Compile ---

(test hbd-flag-compiles-verbatim
  "A declared :hidden-by-default t survives compilation unchanged
on the field's :ui plist — an author field and the timestamp
override alike."
  (let ((m (hbd-compile)))
    (is (eq t (u:tree-get m :hbd-post :fields :title :ui
                          :hidden-by-default)))
    (is (eq t (u:tree-get m :hbd-post :fields :created-at :ui
                          :hidden-by-default)))))

(test hbd-absent-leaves-no-key
  "Nothing is injected: a field that does not declare the key
carries none after compilation."
  (let ((ui (u:tree-get (hbd-compile) :hbd-bare :fields :note :ui)))
    (is-false (member :hidden-by-default (u:plist-keys ui)))))

(test hbd-explicit-nil-compiles
  "An explicit :hidden-by-default nil is legal, and stays a present
nil on the compiled :ui (getf alone could not tell it from absent)."
  (let ((ui (u:tree-get (hbd-compile) :hbd-post :fields :body :ui)))
    (is-true (member :hidden-by-default (u:plist-keys ui)))
    (is-false (getf ui :hidden-by-default))))

(test hbd-rejects-non-boolean
  "A value that is neither t nor nil signals from the value rule —
\"yes\", 1 and :true alike (a JSON spelling is not a Lisp one)."
  (dolist (bad (list "yes" 1 :true))
    (let ((msg (hbd-error-string
                 (lambda ()
                   (widget-compile
                     (cons :my-field
                       (list :type :text
                             :ui (list :label "My Field"
                                       :widget :textbox
                                       :hidden-by-default bad)
                             :source (list :view :main :column :my-field
                                       :agg :first)
                             :column t)))))))
      (is-true (search ":hidden-by-default must be t or nil" msg)
               "~a is rejected by the value rule" bad))))

(test hbd-override-grammar-unchanged
  "The flag loosens nothing in the timestamp-override grammar: an
override whose :ui lacks :read-only t still signals, naming it,
and one that carries both compiles."
  (let ((msg (hbd-error-string
               (lambda ()
                 (compile-model
                   (hbd-types-with-created-at
                     (list :ui (list :label "Posted"
                               :hidden-by-default t))))))))
    (is-true (search "read-only" msg)))
  (finishes
    (compile-model
      (hbd-types-with-created-at
        (list :ui (list :label "Posted" :read-only t
                  :hidden-by-default t))))))

;;; --- Wire ---

(test hbd-registered-boolean-key
  ":hidden-by-default is a registered JSON boolean key: t serializes
as true and nil as false — never the [] an unregistered nil would
render, which is truthy in JavaScript."
  (is-true (json-boolean-key-p :hidden-by-default))
  (is-true (search "\"hidden-by-default\":true"
                   (plist-to-json '(:hidden-by-default t))))
  (is-true (search "\"hidden-by-default\":false"
                   (plist-to-json '(:hidden-by-default nil)))))

(test hbd-wire-author-field
  "fe-fields spreads :ui into every field entry: :title's list-form
entry carries t, :body's a present nil, and the control's :note
entry no key at all."
  (let ((post (hbd-form :hbd-post :list-form))
        (note (getf (hbd-form :hbd-bare :list-form) :note)))
    (is (eq t (getf (getf post :title) :hidden-by-default)))
    (is-true (member :hidden-by-default
                     (u:plist-keys (getf post :body))))
    (is-false (getf (getf post :body) :hidden-by-default))
    (is-false (member :hidden-by-default (u:plist-keys note)))))

(test hbd-wire-timestamp-override
  "The override presents the injected timestamp with the flag and
:read-only t; the control, whose list form names both timestamps
with no override, still emits neither (the closed :ui gate). The
keys pin the fixture's wire."
  (let ((post (hbd-form :hbd-post :list-form))
        (bare (hbd-form :hbd-bare :list-form)))
    (is (equal '(:created-at :title :body) (u:plist-keys post)))
    (is (eq t (getf (getf post :created-at) :hidden-by-default)))
    (is (eq t (getf (getf post :created-at) :read-only)))
    (is (equal '(:note) (u:plist-keys bare)))))

(test hbd-wire-flag-rides-every-form
  "The flag rides the add-, update- and view-form entries too — the
override's timestamp on the t-fielded add form included, which is
why models/backlog.lisp lists its add-form fields explicitly."
  (is (equal '(:created-at :title :body :roles)
             (u:plist-keys (hbd-form :hbd-post :add-form))))
  (dolist (form '(:add-form :update-form :view-form))
    (let ((fields (hbd-form :hbd-post form)))
      (dolist (key '(:created-at :title))
        (is (eq t (getf (getf fields key) :hidden-by-default))
            "~a :~a carries t" form key))
      (is-true (member :hidden-by-default
                       (u:plist-keys (getf fields :body))))
      (is-false (getf (getf fields :body) :hidden-by-default)))))

(test hbd-wire-json-serializes-booleans
  "The serialized list form holds exactly two
\"hidden-by-default\":true (the override and :title) and exactly one
\"hidden-by-default\":false (:body's explicit nil)."
  (let ((json (plist-to-json (hbd-form :hbd-post :list-form))))
    (is (= 2 (iw-count json "\"hidden-by-default\":true")))
    (is (= 1 (iw-count json "\"hidden-by-default\":false")))))
