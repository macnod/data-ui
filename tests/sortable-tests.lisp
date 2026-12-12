(in-package :data-ui)

(def-suite sortable-suite
  :description "Tests for :sortable field attribute and sort behavior.")

(in-suite sortable-suite)

(test sortable-compiles-on-base-column
  ":sortable t on a base-column field compiles and appears in
the compiled field plist."
  (is-true
    (u:tree-get *compiled-model* :todos :fields :name :sortable)))

(test sortable-absent-when-not-declared
  "Fields without :sortable t should have :sortable nil in the
compiled field plist."
  (is-false
    (u:tree-get *compiled-model* :todos :fields :done :sortable)))

(test sortable-forwarded-in-fe-fields
  "fe-fields forwards :sortable into the list-form field plist
for sortable fields."
  (let ((list-form (getf (fe-fields :todos "admin") :list-form)))
    (is-true (getf (getf list-form :points) :sortable))
    (is-false (getf (getf list-form :done) :sortable))))

(test sortable-index-emitted-for-non-indexed-field
  "create-table-sql emits a sort index for :sortable t fields
that don't already have a covering index."
  (let ((sort-index (u:tree-get *compiled-model*
                       :todos :create-table-sql :sort-index)))
    (is-true sort-index)
    (is-true
      (some (lambda (ddl)
              (search "ix_rt_todos_todo_points" ddl))
        sort-index))))

(test sortable-no-index-for-unique-field
  "create-table-sql does NOT emit a sort index for :sortable t
fields that already have :unique t (the unique constraint
already covers the index)."
  (let ((sort-index (u:tree-get *compiled-model*
                       :todos :create-table-sql :sort-index)))
    (is-false
      (some (lambda (ddl)
              (search "todo_name" ddl))
        sort-index))))

(test sortable-default-order-by-id
  "When sort is nil, phase-a-build-order-by defaults to
ORDER BY <table>.id."
  (let ((clause (phase-a-build-order-by :todos nil)))
    (is-true
      (search "order by rt_todos.id" clause))))

(test sortable-valid-field-asc
  "phase-a-build-order-by produces correct ORDER BY for a
sortable field with :asc direction."
  (let ((clause (phase-a-build-order-by :todos '(:points :asc))))
    (is-true (search "order by" clause))
    (is-true (search "ASC" clause))))

(test sortable-valid-field-desc
  "phase-a-build-order-by produces correct ORDER BY for a
sortable field with :desc direction."
  (let ((clause (phase-a-build-order-by :todos '(:points :desc))))
    (is-true (search "order by" clause))
    (is-true (search "DESC" clause))))

(test sortable-rejects-non-sortable-field
  "phase-a-order-by-column signals a validation error when the
sort field is not marked :sortable."
  (signals error
    (phase-a-order-by-column :todos '(:done))))

(test sortable-rejects-unknown-field
  "phase-a-order-by-column signals a validation error when the
sort field does not exist."
  (signals error
    (phase-a-order-by-column :todos '(:nonexistent))))

(test sortable-be-list-with-sort
  "be-list returns records sorted by the sortable field."
  ;; Insert test data
  (be-insert :todos '(:name "Charlie" :points 30) "admin")
  (be-insert :todos '(:name "Alice" :points 10) "admin")
  (be-insert :todos '(:name "Bob" :points 20) "admin")
  ;; Sort by points ascending
  (let* ((result (be-list :todos "admin" :sort '(:points :asc)))
          (records (getf result :records))
          (names (loop for r in records collect (getf r :name))))
    (is (equal '("Alice" "Bob" "Charlie") names)))
  ;; Cleanup
  (loop for r in (getf (be-list :todos "admin") :records)
        do (be-delete :todos (getf r :id) "admin")))

(test sortable-be-list-with-sort-desc
  "be-list returns records sorted descending by the sortable field."
  (be-insert :todos '(:name "Charlie" :points 30) "admin")
  (be-insert :todos '(:name "Alice" :points 10) "admin")
  (be-insert :todos '(:name "Bob" :points 20) "admin")
  (let* ((result (be-list :todos "admin" :sort '(:points :desc)))
          (records (getf result :records))
          (names (loop for r in records collect (getf r :name))))
    (is (equal '("Charlie" "Bob" "Alice") names)))
  ;; Cleanup
  (loop for r in (getf (be-list :todos "admin") :records)
        do (be-delete :todos (getf r :id) "admin")))

(test sortable-target-field-compiles
  ":sortable t on a :target field compiles when the display source
names the target and the target is in the :main view (the
joined-column sort; the rejection shapes are pinned in
target-sort-tests)."
  (finishes
    (compile-model
      (list
        :things
        (list :table t :create :auto :update :auto :delete :auto
          :views (list :main (list :tables '(:things :users)))
          :fields (list
                    :name (list :type :text :identity t
                            :source (list :view :main :column :name
                                      :agg :first)
                            :column t :not-null t)
                    :owner (list :type :text :target :users
                             :sortable t
                             :source (list :view :main :table :users
                                       :column :name :agg :first)
                             :column t :not-null t))
          :list-form (list :fields t)
          :update-form (list :fields t)
          :add-form (list :fields t))))))

(test sortable-target-field-compiles-without-sortable
  "Control: the same inline model minus :sortable t still compiles
(fixes the shape itself as legal, separate from the sortable
question)."
  (finishes
    (compile-model
      (list
        :things
        (list :table t :create :auto :update :auto :delete :auto
          :views (list :main (list :tables '(:things :users)))
          :fields (list
                    :name (list :type :text :identity t
                            :source (list :view :main :column :name
                                      :agg :first)
                            :column t :not-null t)
                    :owner (list :type :text :target :users
                             :source (list :view :main :table :users
                                       :column :name :agg :first)
                             :column t :not-null t))
          :list-form (list :fields t)
          :update-form (list :fields t)
          :add-form (list :fields t))))))

;;; --- The :sortable rule's branches (compile-field) ---
;;;
;;; Pure compile probes on inline models (no DB). The rule rejects
;;; :sortable t off a base column and on a rollup's :list / :distinct
;;; measures; its rollup test once read (getf model type-key :rollup),
;;; always true because getf's third argument is a default, so the
;;; base branch was unreachable. Messages are matched with search, never
;;; equal: report-e suffixes a Guru Meditation Number.

(defun sortable-error-message (thunk)
  "Run THUNK; return its error message string, or NIL when it
finishes (the ad-error-message idiom)."
  (handler-case
      (progn (funcall thunk) nil)
    (error (e) (princ-to-string e))))

(defun sortable-says (msg text)
  "T when the captured error message MSG contains TEXT (the cc-says
idiom)."
  (and msg (search text msg :test #'char-equal) t))

(defun sortable-things (&key secret-sortable)
  "Types plist with one base type :things: an identity :name and
:secret, a :column nil virtual field (the settings :current-password
shape: form-only, no storage) that carries :sortable t when
SECRET-SORTABLE. The inline shape of sortable-target-field-compiles."
  (list
    :things
    (list :table t :create :auto :update :auto :delete :auto
      :views (list :main (list :tables '(:things :users)))
      :fields (list
                :name (list :type :text :identity t
                        :source (list :view :main :column :name :agg :first)
                        :column t :not-null t)
                :secret (append
                          (list :type :text
                            :ui (list :label "Secret" :widget :textbox))
                          (when secret-sortable (list :sortable t))))
      :list-form (list :fields t)
      :update-form (list :fields t)
      :add-form (list :fields t))))

(defun sortable-ratings (&key avg-sortable)
  "Types plist with one base type :ratings carrying a Phase B measure
(the rollup-sort-test fixture's hybrid shape): :value is a stored
column, :user targets :users and :avg-rating averages :value. The
measure is a :column nil field of a base type and carries :sortable t
when AVG-SORTABLE."
  (list
    :ratings
    (list :table t :create :auto :update :auto :delete :auto
      :type-roles '("rating-user")
      :views (list :main (list :tables '(:ratings :users)))
      :fields (list
                :value (list :type :integer
                        :ui (list :label "Value" :widget :textbox)
                        :source (list :view :main :column :value :agg :first)
                        :column t :not-null t)
                :user (list :type :text
                        :ui (list :label "User" :widget :textbox)
                        :target :users
                        :source (list :view :main :table :users
                                  :column :name :agg :first)
                        :column t :not-null t)
                :avg-rating (append
                              (list :type :real
                                :source (list :view :main :table :ratings
                                          :column :value :agg :avg)
                                :ui (list :label "Avg Rating"))
                              (when avg-sortable (list :sortable t))))
      :list-form (list :fields t)
      :update-form (list :fields t)
      :view-form (list :fields t)
      :add-form (list :fields t))))

(defun sortable-scores (measure-agg &key name-sortable measure-sortable)
  "Types plist with a fact type :scores keyed to :users and a rollup
:score-board over it. :name is the grain pass-through (:sortable t
when NAME-SORTABLE); :titles reads :scores :title with MEASURE-AGG
(:list or :distinct) and carries :sortable t when MEASURE-SORTABLE."
  (list
    :scores
    (list :table t :create :auto :update :auto :delete :auto
      :type-roles '("score-user")
      :views (list :main (list :tables '(:scores :users)))
      :fields (list
                :title (list :type :text :identity t
                        :ui (list :label "Title" :widget :textbox)
                        :source (list :view :main :column :title :agg :first)
                        :column t :not-null t)
                :user (list :type :text
                        :ui (list :label "User" :widget :textbox)
                        :target :users
                        :source (list :view :main :table :users
                                  :column :name :agg :first)
                        :column t :not-null t))
      :list-form (list :fields t)
      :update-form (list :fields t)
      :add-form (list :fields t))

    :score-board
    (list :rollup t
      :grain :users
      :type-roles '("board-viewers")
      :views (list :main (list :tables '(:users :scores)))
      :list-form (list :fields t)
      :fields
      (list
        (list :name
          (append
            (list :source (list :view :main :table :users
                          :column :name :agg :first)
              :ui (list :label "User"))
            (when name-sortable (list :sortable t))))
        (list :titles
          (append
            (list :type :text
              :source (list :view :main :table :scores :column :title
                        :agg measure-agg)
              :ui (list :label "Titles"))
            (when measure-sortable (list :sortable t))))))))

(test sortable-rejects-non-column-field
  ":sortable t on a :column nil field of a base type signals the
base-column message — the rule's base branch, never the rollup one."
  ;; Control: the shape itself is legal, so a signal below is
  ;; :sortable t's and nothing else's.
  (finishes (compile-model (sortable-things)))
  (let ((msg (sortable-error-message
               (lambda ()
                 (compile-model (sortable-things :secret-sortable t))))))
    (is-true (sortable-says msg
               ":sortable t is only valid on base-column fields"))
    (is-true (sortable-says msg
               "field :SECRET of type :THINGS has no :column t"))
    (is-false (sortable-says msg "rollup"))))

(test sortable-rejects-hybrid-measure
  ":sortable t on a hybrid's Phase B measure — a :column nil field of
a base type — signals the base-column message: an aggregated field of
a regular type cannot be sorted honestly (model-reference known gap
14)."
  (finishes (compile-model (sortable-ratings)))
  (let ((msg (sortable-error-message
               (lambda ()
                 (compile-model (sortable-ratings :avg-sortable t))))))
    (is-true (sortable-says msg
               ":sortable t is only valid on base-column fields"))
    (is-true (sortable-says msg
               "field :AVG-RATING of type :RATINGS has no :column t"))
    (is-false (sortable-says msg "rollup"))))

(test sortable-rollup-list-distinct-measures-rejected
  ":sortable t on a rollup's :list / :distinct measure still signals
the rollup message, and the relaxation survives: the same rollup
compiles without :sortable t and with :sortable t on the grain
pass-through."
  (dolist (agg '(:list :distinct))
    (finishes (compile-model (sortable-scores agg)))
    (let ((msg (sortable-error-message
                 (lambda ()
                   (compile-model
                     (sortable-scores agg :measure-sortable t))))))
      (is-true (sortable-says msg
                 ":sortable t is not valid on :list / :distinct measures"))
      (is-true (sortable-says msg "field :TITLES of rollup :SCORE-BOARD"))
      (is-false (sortable-says msg "base-column"))))
  (is-true
    (u:tree-get (compile-model (sortable-scores :list :name-sortable t))
      :score-board :fields :name :sortable)))
