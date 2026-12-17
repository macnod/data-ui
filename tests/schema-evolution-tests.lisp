(in-package :data-ui)

(def-suite schema-evolution-suite
  :description "Schema evolution of an existing table on the reload
path: create-tables adds the nullable columns a changed model declares
(fresh-process set-model, heal-model), keeps every row, and reports —
never applies — the schema it leaves for hand SQL. The fixture is
models/test/schema-evolution-test.lisp; each test starts from a fresh
with-model of it and builds its richer model from the fixture file.")

(in-suite schema-evolution-suite)

;;; ---------------------------------------------------------------------------
;;; The test form
;;; ---------------------------------------------------------------------------

(defmacro se-test (name docstring &body body)
  "A FiveAM test that starts from a fresh with-model of the fixture.
  The suite mutates schema by hand DDL and swaps the compiled model, so
  one shared context would leak both from test to test; the fixture
  read at the top of each body is the same file with-model just loaded."
  `(test ,name ,docstring
     (with-model "schema-evolution-test" nil
       ,@body)))

;;; ---------------------------------------------------------------------------
;;; Helpers (se-)
;;; ---------------------------------------------------------------------------

(defun se-fixture-model ()
  "The schema-evolution-test fixture as set-model reads it — a fresh
model plist per call, so variants built from it share no structure with
*compiled-model* or with each other."
  (cadr (read-model-text
          (u:slurp (resolve-model-path "schema-evolution-test")))))

(defun se-type-def (model type-key)
  (getf (getf model :types) type-key))

(defun se-fields (model type-key)
  (getf (se-type-def model type-key) :fields))

(defun se-without-keys (plist &rest keys)
  "PLIST without KEYS (a copy). add-to-plist cannot drop a key — a nil
value in its second plist never overrides — so removal is its own walk."
  (loop for key in plist by #'cddr
    for value in (cdr plist) by #'cddr
    unless (member key keys)
    append (list key value)))

(defun se-model-with-type (model type-key &rest changes)
  "A copy of MODEL with CHANGES (a plist) merged over TYPE-KEY's
definition the way add-to-plist merges: a key in CHANGES replaces the
type's own; every other key and the type order stay."
  (add-to-plist model
    (list :types
      (loop for key in (getf model :types) by #'cddr
        for def in (cdr (getf model :types)) by #'cddr
        append (list key (if (eq key type-key)
                           (add-to-plist def changes)
                           def))))))

(defun se-model-with-fields (model type-key &rest fields)
  "A copy of MODEL with FIELDS (each a (field-key definition) pair)
  appended to TYPE-KEY's."
  (apply #'se-model-with-type model type-key
    (list :fields (apply #'append (se-fields model type-key) fields))))

(defun se-model-without-fields (model type-key &rest field-keys)
  "A copy of MODEL with FIELD-KEYS gone from TYPE-KEY's fields — a
dropped field, or the old side of a rename."
  (apply #'se-model-with-type model type-key
    (list :fields
      (apply #'se-without-keys (se-fields model type-key) field-keys))))

(defun se-model-with-field (model type-key field-key &rest changes)
  "A copy of MODEL with CHANGES (a plist) merged over TYPE-KEY's
FIELD-KEY definition."
  (apply #'se-model-with-type model type-key
    (list :fields
      (loop for key in (se-fields model type-key) by #'cddr
        for def in (cdr (se-fields model type-key)) by #'cddr
        append (list key (if (eq key field-key)
                           (add-to-plist def changes)
                           def))))))

(defun se-model-without-field-keys (model type-key field-key &rest keys)
  "A copy of MODEL with KEYS gone from TYPE-KEY's FIELD-KEY definition
— :identity t coming off a field, for instance."
  (se-model-with-type model type-key
    :fields (loop for key in (se-fields model type-key) by #'cddr
              for def in (cdr (se-fields model type-key)) by #'cddr
              append (list key (if (eq key field-key)
                                 (apply #'se-without-keys def keys)
                                 def)))))

(defun se-model-with-types (model &rest types)
  "A copy of MODEL with TYPES (each a (type-key definition) pair)
  appended after its own — a type declared after the type that will
  reference it."
  (add-to-plist model
    (list :types (apply #'append (getf model :types) types))))

(defun se-field (field-key &rest def)
  "A column field definition: DEF (a plist) over the boilerplate every
added column carries — :column t, a :ui (insert-sql and update-sql
enrol only fields that have both, so a column without one is never
written by the backend), and the :source compile-field demands of a
field whose column is not named after its key."
  (list field-key
    (add-to-plist
      (list :column t
        :ui (list :label (se-label field-key) :widget :textbox)
        :source (list :view :main :column field-key :agg :first))
      def)))

(defun se-label (field-key)
  "FIELD-KEY as a field label: :publish-status → \"Publish Status\"."
  (substitute #\Space #\- (string-capitalize (symbol-name field-key))))

(defun se-reference-field (field-key target &rest def)
  "A nullable :target field definition toward TARGET — the
nullable-fk-test shape."
  (list field-key
    (add-to-plist
      (list :type :text :target target :column t
        :ui (list :label (se-label field-key) :widget :textbox)
        :source (list :view :main :table target :column :name :agg :first))
      def)))

(defun se-type (type-key &rest field-plist)
  "A type in the fixture's shape: CRUD, display, the logged-in role, and
FIELDS (a field plist) — the identity :name when none is given."
  (list type-key
    (list :table t
      :create :auto :update :auto :delete :auto :display t
      :type-roles (list "logged-in")
      :fields (or field-plist
                (list :name
                  (list :type :text :identity t
                    :source (list :view :main :column :name :agg :first)
                    :column t :not-null t :unique t)))
      :list-form (list :fields t)
      :update-form (list :fields t)
      :view-form (list :fields t)
      :add-form (list :fields t))))

(defun se-joiner (type-key &rest targets)
  "An internal joiner toward TARGETS, the test-model M2M shape: two
:reference fields — a repeated key add-to-plist would refuse, hence
built by hand."
  (list type-key
    (list :table t :is-joiner t :internal t
      :fields (loop for target in targets
                append (list :reference (list :target target))))))

(defun se-install (model)
  "Compile MODEL's :types, install the result in *compiled-model* and
run create-tables — the compiled-model swap a reload makes, minus
set-model's reset-tables, which would drop the populated tables under
test — and return create-tables' report. *top-level-settings* stays
the fixture's: the variants change :types only. A variant that fails
to compile signals before *compiled-model* changes."
  (setf *compiled-model* (compile-model (getf model :types)))
  (create-tables))

(defun se-column (field-key &optional (type-key :notes))
  "The compiled :name-sql of FIELD-KEY on TYPE-KEY — read from the
compiled model, never spelled by hand."
  (u:tree-get *compiled-model* type-key :fields field-key :name-sql))

(defun se-table (type-key)
  (u:tree-get *compiled-model* type-key :table-name))

(defun se-columns (table)
  "The column names of TABLE, in ordinal order."
  (mapcar (lambda (column) (getf column :column-name))
    (db-table-columns table)))

(defun se-seed (count)
  "COUNT notes titled se-<number> with a body, by the author se-author,
  as admin — inserted through the backend, so their resources stand
  too. Returns the note ids."
  (be-insert :authors (list :name "se-author") "admin")
  (loop for i from 1 to count
    collect (be-insert :notes
               (list :title (format nil "se-~d" i)
                 :author "se-author"
                 :body (format nil "body ~d" i))
               "admin")))

(defun se-cell (column id)
  "The value of COLUMN on the notes row with ID."
  (query (format nil "select ~a from rt_notes where id = $1" column)
    :params (list id) :result-type :single))

(defun se-null-cell-p (column id)
  "T when COLUMN reads SQL NULL on the notes row with ID: the query
helper returns the keyword :null for it, never CL nil."
  (eq (se-cell column id) :null))

(defun se-warnings (log)
  "The lines of LOG that are p-log warnings. The plain log format spells
the :warn severity [WARN]; the match ignores case."
  (remove-if-not (lambda (line) (search "[warn]" line :test #'char-equal))
    (re:split "\\n" log)))

(defun se-notes-count ()
  (query "select count(*) from rt_notes" :result-type :single))

(defun se-ddl (sql)
  "Hand SQL — the restore's effect or an operator's edit, which the
  reload path must report and never undo."
  (query sql))

(defun se-index-rows (table index-name)
  "The db-table-indexes rows of INDEX-NAME on TABLE."
  (remove-if-not
    (lambda (row) (string= (getf row :index-name) index-name))
    (db-table-indexes table)))

(defun se-index-columns (index-name)
  "The ordered key columns of INDEX-NAME on the notes table."
  (mapcar (lambda (row) (getf row :column-name))
    (sort (se-index-rows (se-table :notes) index-name) #'<
      :key (lambda (row) (getf row :ordinal)))))

(defun se-fk (column)
  "The db-table-foreign-keys row of the foreign key naming COLUMN on
  the notes table, or NIL when none does."
  (find column (db-table-foreign-keys (se-table :notes))
    :key (lambda (row) (getf row :column-name)) :test #'string=))

(defun se-fk-target (column)
  "The table the foreign key on COLUMN references, without its schema
  qualifier."
  (unqualified-table-name (getf (se-fk column) :target-table)))

(defun se-fk-action (column)
  "The confdeltype code of the foreign key on COLUMN: \"c\" cascade,
  \"n\" set null."
  (getf (se-fk column) :delete-action))

(defun se-added (report)
  "The :field list of the report's :added entries, in DDL order."
  (mapcar (lambda (entry) (getf entry :field)) (getf report :added)))

(defun se-drift (report &key kind field column)
  "The report's :drift entries matching KIND, FIELD (:field) and
COLUMN — a nil argument matches anything."
  (remove-if-not
    (lambda (entry)
      (and (or (null kind) (eq (getf entry :kind) kind))
           (or (null field) (eq (getf entry :field) field))
           (or (null column) (equal (getf entry :column) column))))
    (getf report :drift)))

(defun se-kinds (report)
  "The :kind list of the report's :drift entries, sorted."
  (u:safe-sort
    (mapcar (lambda (entry) (getf entry :kind)) (getf report :drift))))

(defun se-capture-pass (thunk)
  "Run THUNK — a create-tables pass — under the ia-debug-log device (a
  temporary plain-format p-log sink on a string stream) and return
  (values result log): the pass's report, and what it wrote to the
  log. The device returns the text alone, so the report leaves the
  thunk through a closure."
  (let ((result nil))
    (let ((log (ia-debug-log (lambda () (setf result (funcall thunk))))))
      (values result log))))

;;; ---------------------------------------------------------------------------
;;; The clean pass
;;; ---------------------------------------------------------------------------

(se-test se-clean-second-pass
  "An unchanged model over an existing, populated schema adds nothing
and reports nothing. No false positives: the injected :id is NOT NULL
through :primary-key alone, the identity field's :unique t is covered
by ix_rt_notes_identity, the :author foreign key matches, and the
Data UI-owned built-ins are checked and clean. The rbac-owned tables
are skipped — live users carries last_login, which the model does not
declare — and produce no drift."
  (let ((ids (se-seed 3))
        (before (se-notes-count)))
    ;; The skip is load-bearing: the live rbac table does differ from
    ;; the model, and the check that would report it can run.
    (is-true
      (set-difference (se-columns "users")
        (mapcar (lambda (pair) (getf (cdr pair) :name-sql))
          (model-table-column-fields *compiled-model* :users))
        :test #'string=)
      "precondition: rbac's users table carries a column the model lacks")
    (is-true (extra-column-drift *compiled-model* :users "users"
                (db-table-columns "users"))
      "precondition: unskipped, that difference would be reported")
    (loop for type-key in '(:users :resources :permissions :roles
                            :role-permissions :resource-roles :role-users)
      do (is-true (rbac-owned-type-p *compiled-model* type-key)
           "~a is rbac-owned" type-key)
         (is (equal (multiple-value-list
                      (sync-existing-table *compiled-model* type-key))
                    '(nil nil nil))
           "~a is neither added to nor checked" type-key))
    (loop for type-key in '(:settings :secrets :saved-views :tokens :usage
                            :styling)
      do (is-false (rbac-owned-type-p *compiled-model* type-key)
           "~a is Data UI-owned" type-key)
         (multiple-value-bind (added drift indexes)
             (sync-existing-table *compiled-model* type-key)
           (declare (ignore indexes))
           (is (null added) "~a: nothing added" type-key)
           (is (null drift) "~a: no drift" type-key)))
    (multiple-value-bind (report log)
        (se-capture-pass
          (lambda ()
            (prog1 (create-tables)
              ;; A control warning, so that "nothing was logged" below
              ;; reads the capture and not a closed sink.
              (pl:pwarn :in "se-test-control" :note "capture is live"))))
      (is (equal report '(:added nil :drift nil)))
      (is (= 1 (length (se-warnings log)))
        "only the control warning was logged — the clean pass logs none")
      (is-false (search "in=create-tables" log)
        "the clean pass logs nothing under create-tables")
      (is (= before (se-notes-count)) "row count unchanged")
      (loop for id in ids
        for i from 1
        do (is (equal (format nil "se-~d" i) (se-cell (se-column :title) id))
               "row ~a survives untouched" id)))))

;;; ---------------------------------------------------------------------------
;;; The adds
;;; ---------------------------------------------------------------------------

(se-test se-fresh-process-adds-nullable-columns
  "The deploy path: no model compiled, set-model on the changed model
(the nil guard skips reset-tables). rt_notes gains a nullable text
column, an integer defaulting to 5, a :real defaulting to 1.5 and a
:password defaulting to a string, in one pass; the rows survive with
NULL, 5, 1.5 and the string on them; all four are in :added, nothing is
drift, a second pass adds nothing, and the backend writes the new
fields like any other. set-model's first value stays its type/table
summary; the report is its second."
  (let* ((ids (se-seed 3))
         (before (se-notes-count))
         (richer (se-model-with-fields (se-fixture-model) :notes
                   (se-field :caption :type :text)
                   (se-field :priority :type :integer :default 5)
                   (se-field :score :type :real :default 1.5)
                   (se-field :passcode :type :password :default "pw"))))
    (setf *compiled-model* nil)
    (multiple-value-bind (summary report) (set-model richer)
      (let ((caption (se-column :caption))
            (priority (se-column :priority))
            (score (se-column :score))
            (passcode (se-column :passcode)))
        (is (equal (list (getf summary :notes) (getf summary :authors))
                (list (se-table :notes) (se-table :authors)))
          "set-model's first value is still its type/table summary")
        (is-true (every #'stringp (u:plist-values summary))
          "the summary stays a flat type-key / table-name plist")
        (is (equal (se-added report) '(:caption :priority :score :passcode)))
        (is (null (getf report :drift)))
        (is (= before (se-notes-count)) "every row survives")
        (loop for id in ids
          do (is-true (se-null-cell-p caption id) "caption reads NULL")
             (is (= 5 (se-cell priority id)) "priority reads its default")
             (is (= 1.5 (se-cell score id)) "score reads its default")
             (is (equal "pw" (se-cell passcode id))
               "passcode reads its default"))
        (is (equal (create-tables) '(:added nil :drift nil))
          "a second pass adds nothing and reports nothing")
        (let ((id (be-insert :notes
                     (list :title "se-new" :caption "c" :priority 9
                       :score 2.5 :body "b")
                     "admin")))
          (is-true (stringp id) "the backend inserts through the new columns")
          (when (stringp id)
            (is (equal "c" (se-cell caption id)))
            (is (= 9 (se-cell priority id)))
            (is (= 2.5 (se-cell score id)))
            (is (equal id (be-update :notes id
                           (list :caption "c2" :score 3.5) "admin"))
              "the backend updates through the new columns")
            (is (equal "c2" (se-cell caption id)))
            (is (= 3.5 (se-cell score id)))
            (is (= 9 (se-cell priority id))
              "an update that omits a new column leaves it standing")))))))

(se-test se-heal-readds-missing-column
  "The restore path: a dump older than the model lacks note_body, and
the live image holds the compiled model that declares it. The restore's
effect — the column gone — is undone by heal-model: the column returns
nullable, the rows keep their other values, and heal-model returns it
in :added. A second heal adds nothing and reports nothing."
  (let* ((ids (se-seed 3))
         (before (se-notes-count))
         (body (se-column :body)))
    (se-ddl (format nil "alter table rt_notes drop column ~a" body))
    (is-false (member body (se-columns (se-table :notes)) :test #'string=)
      "precondition: the column is gone")
    (let ((report (heal-model)))
      (is (equal (se-added report) '(:body)))
      (is (null (getf report :drift))))
    (is-true (member body (se-columns (se-table :notes)) :test #'string=)
      "the column is back")
    (is (string= "YES"
          (getf (catalog-column (db-table-columns (se-table :notes)) body)
            :is-nullable))
      "nullable, as declared")
    (is (= before (se-notes-count)) "every row survives")
    (loop for id in ids
      for i from 1
      do (is-true (se-null-cell-p body id) "the rows read NULL on it")
         (is (equal (format nil "se-~d" i) (se-cell (se-column :title) id))
           "the row's other values stay"))
    (is (equal (heal-model) '(:added nil :drift nil))
      "a second heal adds nothing and reports nothing")))

(se-test se-nullable-references-ride-along
  "A new nullable :target field is added as column and foreign key in
one statement: one toward a table that stands (:authors, on delete set
null) and one toward a type declared after :notes whose table does not
exist yet (:groups, cascade). type-ddl-order puts the new target first,
so the reference lands in the same pass. Existing rows read NULL on
both, both constraints stand with their target and action, and neither
is reported :foreign-key-mismatch."
  (let* ((ids (se-seed 2))
         (model (se-fixture-model))
         (richer (se-model-with-types
                   (se-model-with-type model :notes
                     :views (list :main
                             (list :tables
                               (list :notes :authors :groups)))
                     :fields (append (se-fields model :notes)
                               (se-reference-field :reviewer :authors
                                 :on-delete :set-null)
                               (se-reference-field :group :groups)))
                   (se-type :groups)))
         (compiled (compile-model (getf richer :types))))
    ;; Creation order, before the pass: :groups is absent from the
    ;; database and :notes references it, so it is ordered first.
    (let ((order (type-ddl-order compiled
                  (remove (u:tree-get compiled :groups :table-name)
                    (existing-db-tables)))))
      (is-true (< (position :groups order) (position :notes order))
        "the absent target is created before the existing referrer"))
    (let* ((report (se-install richer))
           (reviewer (se-column :reviewer))
           (group (se-column :group)))
      (is (equal (se-added report) '(:reviewer :group)))
      (is (null (getf report :drift))
        "no drift at all — no false :foreign-key-mismatch on the adds")
      (is (equal (se-fk-target reviewer) (se-table :authors)))
      (is (equal (se-fk-action reviewer) "n"))
      (is (equal (se-fk-target group) (se-table :groups)))
      (is (equal (se-fk-action group) "c"))
      (loop for id in ids
        do (is-true (se-null-cell-p reviewer id) "reviewer reads NULL")
           (is-true (se-null-cell-p group id) "group reads NULL"))
      (is (equal (create-tables) '(:added nil :drift nil))))))

;;; ---------------------------------------------------------------------------
;;; What stays hand SQL
;;; ---------------------------------------------------------------------------

(se-test se-missing-not-null-columns-reported
  "Fields the add will not carry: a NOT NULL text, a NOT NULL integer
with a default (Postgres would accept it; the scope keeps it manual), a
required reference, and the :<button>-status field a new button
synthesizes (:not-null t). None is added; each is
:missing-not-null-column, and each is logged once as a warning under
create-tables naming its column."
  (let* ((before (se-notes-count))
         (richer (se-model-with-fields (se-fixture-model) :notes
                   (se-field :headline :type :text :not-null t)
                   (se-field :rank :type :integer :not-null t :default 5)
                   (se-reference-field :editor :authors :not-null t)
                   (list :publish
                     (list :type :button
                       :ui (list :label "Publish" :widget :button)
                       :action (list :test-sync))))))
    (multiple-value-bind (report log)
        (se-capture-pass (lambda () (se-install richer)))
      (is (null (getf report :added)) "nothing is added")
      (let ((missing (se-drift report :kind :missing-not-null-column)))
        (is (equal (se-kinds report)
                '(:missing-not-null-column :missing-not-null-column
                  :missing-not-null-column :missing-not-null-column)))
        (is (equal (u:safe-sort (mapcar (lambda (entry) (getf entry :field))
                                  missing))
                '(:editor :headline :publish-status :rank)))
        (is (equal (getf (first (se-drift report :field :publish-status))
                       :column)
          (se-column :publish-status)))
        (loop for entry in missing
          do (is-false (member (getf entry :column)
                            (se-columns (se-table :notes)) :test #'string=)
               "~a is not added" (getf entry :field))
             (is-true (search (getf entry :column) log)
               "a warning names the column ~a" (getf entry :column))
             (is-true (search (getf entry :hint) log)
               "the warning carries the hand-SQL hint")))
      (is-true (search "in=create-tables" log)
        "the warnings are logged under create-tables")
      (is (= 4 (length (se-warnings log)))
        "each of the four is logged exactly once")
      (is (= before (se-notes-count)) "no row is touched"))))

(se-test se-existing-column-type-and-nullability-drift
  "A changed column on an existing table is reported and left as it
stands, in both directions. Type: the model now says :count is text;
the column stays integer. Nullability: the model now says :done is NOT
NULL over a nullable column, and hand SQL has made note_body NOT NULL
where the model says nullable."
  (let* ((ids (se-seed 2))
         (model (se-fixture-model))
         (count (se-column :count))
         (done (se-column :done))
         (body (se-column :body)))
    (se-ddl (format nil "alter table rt_notes alter column ~a set not null"
              body))
    (let ((report (se-install
                    (se-model-with-field
                      (se-model-with-field model :notes :done :not-null t)
                      :notes :count :type :text))))
      (is (null (getf report :added)) "nothing is added")
      (is (equal (se-kinds report)
              '(:column-nullability-mismatch :column-nullability-mismatch
                :column-type-mismatch)))
      (let ((type (first (se-drift report :kind :column-type-mismatch))))
        (is (eq (getf type :field) :count))
        (is (equal (getf type :column) count))
        (is (equal (getf type :expected) "text"))
        (is (equal (getf type :actual) "integer")))
      (let ((nullability (se-drift report :kind :column-nullability-mismatch)))
        (is (equal (u:safe-sort
                     (mapcar (lambda (entry) (getf entry :field)) nullability))
                '(:body :done))
          "both directions are reported")
        (dolist (entry nullability)
          (if (eq (getf entry :field) :done)
            (is (equal (list (getf entry :expected) (getf entry :actual))
                    '("NO" "YES"))
              "the model says NOT NULL; the column is nullable")
            (is (equal (list (getf entry :expected) (getf entry :actual))
                    '("YES" "NO"))
              "the column is NOT NULL; the model says nullable"))))
      ;; The database is left exactly as it was.
      (let ((columns (db-table-columns (se-table :notes))))
        (is (equal (getf (catalog-column columns count) :data-type) "integer"))
        (is (string= (getf (catalog-column columns done) :is-nullable) "YES"))
        (is (string= (getf (catalog-column columns body) :is-nullable) "NO")))
      (is (= (length ids) (se-notes-count)) "every row survives"))))

(se-test se-dropped-renamed-and-hand-added-columns
  "A dropped field's column stays and is reported :extra-column
(note_secret); a rename is that same report for the old name (:count)
plus the nullable add of the new one (:total); a hand-added NOT NULL
column with no default is :extra-column too, and the only one flagged
:not-null-no-default — it alone rejects an insert that omits it.
Nothing is dropped."
  (let ((ids (se-seed 2))
        (model (se-fixture-model))
        (count (se-column :count))
        (secret (se-column :secret)))
    ;; NOT NULL cannot be added to populated rows in one step: the
    ;; blocking shape is what an operator leaves behind — a default for
    ;; the add, dropped after it.
    (se-ddl (format nil "alter table rt_notes add column se_legacy_block ~
                         text not null default 'x'"))
    (se-ddl "alter table rt_notes alter column se_legacy_block drop default")
    (let ((report (se-install
                    (se-model-with-fields
                      (se-model-without-fields model :notes :secret :count)
                      :notes (se-field :total :type :integer)))))
      (is (equal (se-added report) '(:total))
        "the nullable new name is added")
      (let ((extra (se-drift report :kind :extra-column)))
        (is (equal (u:safe-sort
                     (mapcar (lambda (entry) (getf entry :column)) extra))
                (u:safe-sort (list count secret "se_legacy_block"))))
        (is (equal (mapcar (lambda (entry) (getf entry :column))
                      (remove-if-not
                        (lambda (entry) (getf entry :not-null-no-default))
                        extra))
                '("se_legacy_block"))
          "only the blocking column is flagged"))
      (is (equal (se-kinds report)
              '(:extra-column :extra-column :extra-column)))
      ;; Nothing is dropped.
      (let ((columns (se-columns (se-table :notes))))
        (dolist (column (list count secret "se_legacy_block"))
          (is (u:has columns column) "~a stays" column))
        (is (u:has columns (se-column :total)) "the new column stands"))
      (is (= (length ids) (se-notes-count)) "every row survives")
      (loop for id in ids
        do (is-true (se-null-cell-p (se-column :total) id)
             "the new name reads NULL on the old rows")))))

(se-test se-new-unique-column-index-missing
  "A new nullable :unique t field has its column added — with no unique
constraint, which the add never carries — and is reported
:unique-index-missing: its index is hand SQL until Separate index
creation. The baseline's own :unique t identity column (note_title) is
covered by ix_rt_notes_identity and is not reported."
  (let ((report (se-install
                  (se-model-with-fields (se-fixture-model) :notes
                    (se-field :slug :type :text :unique t)))))
    (is (equal (se-added report) '(:slug)))
    (let ((missing (se-drift report :kind :unique-index-missing)))
      (is (= 1 (length missing)))
      (is (eq (getf (first missing) :field) :slug))
      (is (equal (getf (first missing) :column) (se-column :slug))))
    (is (null (se-drift report :field :title))
      "the identity-backed unique column is covered and not reported")
    (is-false (unique-index-covers-p (db-table-indexes (se-table :notes))
                (se-column :slug)))
    (is-true (unique-index-covers-p (db-table-indexes (se-table :notes))
                (se-column :title)))))

;;; ---------------------------------------------------------------------------
;;; The identity index
;;; ---------------------------------------------------------------------------

(se-test se-identity-index-healed-and-non-unique
  "The identity index is healed, then compared. Dropped by hand: the
pass re-creates it as declared — unique, on the model's columns — and
has nothing to report; the drift check reads the catalog after the
index DDL, so the index the pass has just created is not reported
:missing. Replaced by a non-unique index of the same name: reported
:not-unique, and still non-unique afterwards — an index that exists
under its name is never rewritten. Recreated as declared: clean."
  (se-seed 1)
  (let ((index (identity-index-name (se-table :notes)))
        (title (se-column :title)))
    (se-ddl (format nil "drop index ~a" index))
    (is (equal (create-tables) '(:added nil :drift nil))
      "the pass re-created the index and had nothing to report")
    (is (equal (se-index-columns index) (list title))
      "re-created as declared")
    (is-true (every (lambda (row) (getf row :is-unique))
                (se-index-rows (se-table :notes) index))
      "and unique")
    (se-ddl (format nil "drop index ~a" index))
    (se-ddl (format nil "create index ~a on ~a (~a)" index (se-table :notes)
              title))
    (let ((drift (se-drift (create-tables) :kind :identity-index-mismatch)))
      (is (= 1 (length drift)))
      (is (eq (getf (first drift) :reason) :not-unique)))
    (is (equal '(nil)
            (mapcar (lambda (row) (getf row :is-unique))
              (se-index-rows (se-table :notes) index)))
      "the pass replaced nothing")
    (se-ddl (format nil "drop index ~a" index))
    (se-ddl (format nil "create unique index ~a on ~a (~a)" index
              (se-table :notes) title))
    (is (equal (create-tables) '(:added nil :drift nil)))))

(se-test se-identity-index-composite-columns
  "The model's identity grows to (title, edition): the new identity
column is nullable, so it is added — but the standing
ix_rt_notes_identity still lists note_title alone. Reported :columns
with both lists, and left exactly as it was."
  (let ((report (se-install
                  (se-model-with-fields (se-fixture-model) :notes
                    (se-field :edition :type :text :identity t)))))
    (is (equal (se-added report) '(:edition)))
    (let ((drift (se-drift report :kind :identity-index-mismatch)))
      (is (= 1 (length drift)))
      (is (eq (getf (first drift) :reason) :columns))
      (is (equal (getf (first drift) :expected)
              (list (se-column :title) (se-column :edition))))
      (is (equal (getf (first drift) :actual) (list (se-column :title)))))
    (is (equal (se-index-columns (identity-index-name (se-table :notes)))
            (list (se-column :title)))
      "the index is untouched")))

(se-test se-identity-index-unexpected
  "No identity field in the model and an identity index in the
database: reported :unexpected and left alone. :notes loses its
identity (the fixture's index stays), and a type introduced without one
gets an index by hand after the pass creates its table without any."
  (let* ((model (se-fixture-model))
         (title (se-column :title))
         (richer (se-model-with-types
                   (se-model-without-field-keys model :notes :title :identity)
                   (apply #'se-type :logs (se-field :message :type :text))))
         (report (se-install richer)))
    (is (null (getf report :added)))
    (let ((drift (se-drift report :kind :identity-index-mismatch)))
      (is (= 1 (length drift)))
      (is (eq (getf (first drift) :reason) :unexpected))
      (is (eq (getf (first drift) :type-key) :notes)))
    (is (null (se-index-rows (se-table :logs) (identity-index-name (se-table :logs))))
      "a type without identity gets no identity index")
    (se-ddl (format nil "create unique index ~a on ~a (~a)"
              (identity-index-name (se-table :logs)) (se-table :logs)
              (se-column :message :logs)))
    (let ((drift (se-drift (create-tables) :kind :identity-index-mismatch)))
      (is (equal (mapcar (lambda (entry) (getf entry :type-key)) drift)
              '(:notes :logs)))
      (is-true (every (lambda (entry) (eq (getf entry :reason) :unexpected))
                  drift)))
    (is (equal (se-index-columns (identity-index-name (se-table :notes)))
            (list title))
      "the fixture's index is untouched")))

;;; ---------------------------------------------------------------------------
;;; Existing foreign keys
;;; ---------------------------------------------------------------------------

(se-test se-foreign-key-missing-left-alone
  "The :author constraint dropped by hand: reported :missing, and the
pass does not add a constraint back to the standing column."
  (se-seed 1)
  (let* ((author (se-column :author))
         (constraint (getf (se-fk author) :constraint-name)))
    (is-true constraint "precondition: the constraint stands")
    (se-ddl (format nil "alter table rt_notes drop constraint ~a" constraint))
    (let ((drift (se-drift (create-tables) :kind :foreign-key-mismatch)))
      (is (= 1 (length drift)))
      (is (eq (getf (first drift) :reason) :missing))
      (is (eq (getf (first drift) :field) :author))
      (is (equal (getf (first drift) :column) author))
      (is (equal (getf (first drift) :expected)
              (list :target (se-table :authors) :delete-action "c")))
      (is (null (getf (first drift) :constraint))))
    (is-false (se-fk author) "the constraint is not added back")))

(se-test se-foreign-key-wrong-action-and-target
  "A standing foreign key that no longer matches the model is reported
— by reason — and never rewritten. The model turns :author to on
delete set null (:delete-action), then retargets it at a type
introduced after it (:target); the constraint still cascades to
rt_authors after both passes."
  (let* ((model (se-fixture-model))
         (author (se-column :author))
         (authors (se-table :authors))
         (constraint (getf (se-fk author) :constraint-name))
         (report (se-install (se-model-with-field model :notes :author
                            :on-delete :set-null))))
    (is (null (getf report :added)))
    (let ((drift (se-drift report :kind :foreign-key-mismatch)))
      (is (= 1 (length drift)))
      (is (eq (getf (first drift) :reason) :delete-action))
      (is (equal (getf (first drift) :expected)
              (list :target authors :delete-action "n")))
      (is (equal (getf (first drift) :actual)
              (list :target authors :delete-action "c" :key-count 1)))
      (is (equal (getf (first drift) :constraint) constraint)))
    (is (equal (se-fk-action author) "c") "still the old action")
    (let* ((retargeted (se-model-with-types
                         (se-model-with-field model :notes :author
                           :target :editors
                           :source (list :view :main :table :editors
                                     :column :name :agg :first))
                         (se-type :editors)))
           (report (se-install retargeted)))
      (is (null (getf report :added)))
      (let ((drift (se-drift report :kind :foreign-key-mismatch)))
        (is (= 1 (length drift)))
        (is (eq (getf (first drift) :reason) :target))
        (is (equal (getf (first drift) :expected)
                (list :target (se-table :editors) :delete-action "c")))
        (is (equal (getf (first drift) :actual)
                (list :target authors :delete-action "c" :key-count 1))))
      (is (equal (se-fk-target author) authors) "still the old target")
      (is (equal (se-fk-action author) "c") "still the old action"))))

(se-test se-foreign-key-unexpected
  "A constraint the model no longer asks for. :author loses its :target
— a plain uuid column now — and the standing foreign key is reported
:unexpected with its field; a hand-added column carrying a foreign key
the model never declared is :extra-column and :unexpected alike.
Neither is dropped."
  (let* ((model (se-fixture-model))
         (author (se-column :author))
         (authors (se-table :authors))
         (constraint (getf (se-fk author) :constraint-name)))
    (se-ddl (format nil "alter table rt_notes add column se_old_owner uuid ~
                         references ~a(id)" authors))
    (let* ((report (se-install
                     (se-model-with-field
                       (se-model-without-field-keys model :notes :author
                         :target)
                       :notes :author :type :uuid
                       :ui (list :label "Author" :widget :textbox)
                       :source (list :view :main :column :author :agg :first))))
           (unexpected (se-drift report :kind :foreign-key-mismatch)))
      (is (null (getf report :added)))
      (is (= 2 (length unexpected)))
      (is-true (every (lambda (entry) (eq (getf entry :reason) :unexpected))
                  unexpected))
      (let ((mine (se-drift report :kind :foreign-key-mismatch
                      :field :author)))
        (is (= 1 (length mine)))
        (is (equal (getf (first mine) :column) author))
        (is (equal (getf (first mine) :constraint) constraint)))
      (let ((old (se-drift report :column "se_old_owner")))
        (is (equal (u:safe-sort
                     (mapcar (lambda (entry) (getf entry :kind)) old))
                '(:extra-column :foreign-key-mismatch))
          "the hand-added column is extra, and its constraint unexpected")))
    ;; Neither constraint is dropped.
    (is (equal (getf (se-fk author) :constraint-name) constraint))
    (is (equal (se-fk-target "se_old_owner") authors))))

;;; ---------------------------------------------------------------------------
;;; Fields that own no column
;;; ---------------------------------------------------------------------------

(se-test se-non-column-fields-add-nothing
  "A :list field (through a new joiner), a virtual :file field and a
:button own no column of rt_notes: the pass adds none, creates the
joiner and its target, and reports only the button's synthesized
physical field — :publish-status, NOT NULL — as
:missing-not-null-column."
  (let* ((model (se-fixture-model))
         (richer (se-model-with-types
                   (se-model-with-type model :notes
                     :views (list :main
                             (list :tables
                               (list :notes :note-tags :tags :authors))
                             :tags (list :tables (list :tags)))
                     :fields (apply #'append (se-fields model :notes)
                               (list
                                 (list :tags
                                   (list :type :list
                                     :ui (list :label "Tags"
                                       :widget :checkbox-list)
                                     :validations (list :join-items-exist)
                                     :source (list :view :main :table :tags
                                       :column :name :agg :distinct)
                                     :source-all (list :view :tags :table :tags
                                       :column :name :agg :list)
                                     :join-table :note-tags))
                                 (list :attachment
                                   (list :type :file
                                     :ui (list :label "Attachment"
                                       :widget :file)))
                                 (list :publish
                                   (list :type :button
                                     :ui (list :label "Publish"
                                       :widget :button)
                                     :action (list :test-sync))))))
                   (se-type :tags)
                   (se-joiner :note-tags :notes :tags))))
    (let ((report (se-install richer)))
      (is (null (getf report :added)) "no column of rt_notes is added")
      (is (null (se-column :tags)))
      (is (null (se-column :attachment)))
      (is (null (se-column :publish)))
      (is-true (table-exists (se-table :note-tags)) "the joiner is created")
      (is-true (table-exists (se-table :tags)) "its target is created")
      (is (equal (se-kinds report) '(:missing-not-null-column)))
      (let ((status (first (se-drift report :kind :missing-not-null-column))))
        (is (eq (getf status :field) :publish-status))
        (is (equal (getf status :column) (se-column :publish-status)))))))
