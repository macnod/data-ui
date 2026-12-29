;; Purpose: The Canonical checkbox on a Model Bank model row (backlog
;;   item "Canonical model checkbox (Model Bank)"): models/modelbank.lisp
;;   0.9 gains :canonical on :models — a boolean checkbox, off by
;;   default, on the Add form and the list, with help text naming the
;;   two kinds of model. Two suites, by what they need.
;;
;;   modelbank-canonical-pure needs neither a model fixture nor a
;;   database: it reads models/modelbank.lisp, compiles it bare, and
;;   reads the wire under a *compiled-model* binding of that compile.
;;
;;   modelbank-canonical-deploy runs on schema-evolution-test: the
;;   deploy path for exactly the field's shape — a nullable boolean
;;   with :default :false — on a populated table.
;; Author: Sofia
;; Created: 2026-12-27
;; Prompt: the item's canonical plan, "Plan: Canonical model checkbox
;;   (Model Bank)" (kind Simple), via loop-implement-plan

(in-package :data-ui)

(def-suite modelbank-canonical-pure
  :description
  "The Canonical checkbox read off models/modelbank.lisp: its
declaration, its column and its wire (no model loaded, no database)")

(def-suite modelbank-canonical-deploy
  :description
  "The deploy path of the field's shape on a populated table
(schema-evolution-test)")

;;; ---------------------------------------------------------------------------
;;; Pure: the demo model, read and compiled bare
;;; ---------------------------------------------------------------------------

(in-suite modelbank-canonical-pure)

(defun mbc-model ()
  "The raw plist of models/modelbank.lisp under the package root, read
the way set-model reads a file (an explicit path, so nothing in
models/local/ can shadow it)."
  (cadr (read-model-text
          (u:slurp
            (u:join-paths *package-root* "models" "modelbank.lisp")))))

(defun mbc-compile ()
  "The demo's :types compiled bare — the shape *compiled-model* holds.
compile-model runs no SQL."
  (compile-model (getf (mbc-model) :types)))

(defun mbc-field ()
  "The compiled :canonical field of :models."
  (u:tree-get (mbc-compile) :models :fields :canonical))

(defun mbc-help ()
  "The :help the demo declares on :canonical."
  (u:tree-get (mbc-model) :types :models :fields :canonical :ui :help))

(defun mbc-wire (form)
  "One whole fe-fields FORM for :models, a plist of field key to wire
entry, read as \"admin\" under a *compiled-model* bound to the compiled
demo (the hidden-by-default-tests.lisp pattern; the binding restores on
exit)."
  (let ((*compiled-model* (mbc-compile)))
    (getf (fe-fields :models "admin") form)))

(defun mbc-before (form)
  "The field key that precedes :canonical in the wire order of FORM, or
NIL when :canonical is absent or first."
  (let* ((keys (u:plist-keys (mbc-wire form)))
         (index (position :canonical keys)))
    (when (and index (plusp index))
      (nth (1- index) keys))))

(test modelbank-is-at-0.9-and-compiles
  "models/modelbank.lisp is at 0.9 and compiles (a pure compile-model:
no database is touched)."
  (is (equal "0.9" (getf (mbc-model) :version)))
  (is-true (listp (mbc-compile))))

(test canonical-is-a-checkbox-off-by-default
  ":canonical on :models is a boolean checkbox labelled Canonical, off
by default, a stored column fed from the list's main view."
  (let ((field (mbc-field)))
    (is (eq :boolean (getf field :type)))
    (is (eq :false (getf field :default)))
    (is-true (getf field :column))
    (is (eq :checkbox (u:tree-get field :ui :widget)))
    (is (equal "Canonical" (u:tree-get field :ui :label)))
    (is (equal '(:view :main :column :canonical :agg :first)
          (u:tree-get (mbc-model) :types :models :fields :canonical
            :source)))))

(test canonical-column-is-one-the-reload-adds
  "The column is nullable with its default — the one shape the reload
adds to the live rt_models without hand SQL. A :not-null t field is
reported and left for hand SQL (docs/migration.md), so the model leaves
it off, and the column carries the default the existing rows read."
  (let ((field (mbc-field)))
    (is-false (getf field :not-null))
    (is (equal "model_canonical" (getf field :name-sql)))
    (is (equal "model_canonical boolean default 'false'"
          (getf field :create-sql)))))

(test canonical-help-names-the-two-kinds
  "The help text is markdown that names a canonical model and a regular
model, says where a canonical model's code is committed, and what a
deploy does."
  (let ((help (mbc-help)))
    (is-true (stringp help))
    (dolist (phrase '("canonical model" "regular model"
                      "models/<name>.lisp" "deploy"))
      (is-true (search phrase help :test #'char-equal)
        "the help must name ~a" phrase))))

(test canonical-is-on-the-add-form-and-the-list
  ":canonical is on the Add form and the list form; the Edit and View
forms list every field already."
  (let ((models (u:tree-get (mbc-model) :types :models)))
    (is-true (member :canonical (u:tree-get models :add-form :fields)))
    (is-true (member :canonical (u:tree-get models :list-form :fields)))
    (is (eq t (u:tree-get models :update-form :fields)))
    (is (eq t (u:tree-get models :view-form :fields)))))

(test canonical-rides-every-form-after-the-application
  "fe-fields emits :canonical on the list, Add, Edit and View forms of
:models with the checkbox widget, the label, the default and the help
verbatim. The wire order is the declaration order, so it follows
:description on the list (where :app-url is not a column) and :app-url
on the three forms."
  (dolist (form '(:list-form :add-form :update-form :view-form))
    (let ((entry (getf (mbc-wire form) :canonical)))
      (is-true entry "~a must carry :canonical" form)
      (is (eq :checkbox (getf entry :widget)) "~a: the widget" form)
      (is (equal "Canonical" (getf entry :label)) "~a: the label" form)
      (is (eq :false (getf entry :default)) "~a: off by default" form)
      (is-false (getf entry :not-null) "~a: nullable" form)
      (is (equal (mbc-help) (getf entry :help))
        "~a: the help text verbatim" form)))
  (is (eq :description (mbc-before :list-form)))
  (dolist (form '(:add-form :update-form :view-form))
    (is (eq :app-url (mbc-before form)) "~a: after :app-url" form)))

(test canonical-serializes-its-default-and-help
  "The wire entry serializes as the frontend reads it: the default and
:not-null as JSON booleans (false, never [] or null), the widget and
the help as strings."
  (let ((json (plist-to-json (getf (mbc-wire :add-form) :canonical))))
    (is (search "\"default\":false" json))
    (is (search "\"not-null\":false" json))
    (is (search "\"widget\":\"checkbox\"" json))
    (is (search "\"help\":\"" json))))

;;; ---------------------------------------------------------------------------
;;; Deploy shape: the field's column on a populated table
;;; ---------------------------------------------------------------------------

(in-suite modelbank-canonical-deploy)

;; modelbank-canonical-deploy reuses the se- helpers of
;; schema-evolution-tests.lisp, loaded earlier by data-ui.asd.

(test canonical-deploy-shape-leaves-every-row-off
  "The deploy path on a populated table, for exactly the field's shape
(a nullable :type :boolean with :default :false): the fresh-process
set-model adds the column — it is in :added, nothing is drift — and
every row survives reading false, never NULL (the query helper returns
:null for NULL and nil for false). A second pass adds nothing. A row
inserted without the key is off, one inserted with it is on, and an
update ticks and unticks."
  (let* ((ids (se-seed 3))
         (before (se-notes-count))
         (richer (se-model-with-fields (se-fixture-model) :notes
                   (se-field :canonical :type :boolean :default :false
                     :ui (list :label "Canonical" :widget :checkbox)))))
    (setf *compiled-model* nil)
    (multiple-value-bind (summary report)
        (set-model richer)
      (declare (ignore summary))
      (let ((column (se-column :canonical)))
        (is (equal (se-added report) '(:canonical)))
        (is (null (getf report :drift)))
        (is (= before (se-notes-count)) "every row survives")
        (loop for id in ids
          do (is (null (se-cell column id))
               "row ~a reads its default, false — never NULL" id))
        (is (equal (create-tables) '(:added nil :drift nil))
          "a second pass adds nothing and reports nothing")
        (let* ((off (be-insert :notes
                      (list :title "mbc-off" :author "se-author"
                        :body "b")
                      "admin"))
               (on (be-insert :notes
                     (list :title "mbc-on" :author "se-author"
                       :body "b" :canonical :true)
                     "admin")))
          (is-true (stringp off))
          (is-true (stringp on))
          (is (null (se-cell column off))
            "a row added without the key is off")
          (is-true (se-cell column on) "a row added with the key is on")
          (is (equal off (be-update :notes off (list :canonical :true)
                         "admin"))
            "ticking writes true")
          (is-true (se-cell column off))
          (is (equal on (be-update :notes on (list :canonical :false)
                         "admin"))
            "unticking writes false")
          (is (null (se-cell column on))))))))
