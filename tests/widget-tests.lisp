(in-package :data-ui)

(def-suite widget-suite :description "Widget allow-list and UI emission tests")

(in-suite widget-suite)

;;; --- Helpers for building minimal test models ---

(defun widget-test-model (&rest field-plists)
  "Build a minimal types plist with one type :wt whose fields
are FIELD-PLISTS. Each entry is (field-key . field-def-plist)."
  `(:wt
     (:table t
       :create :auto :update :auto :delete :auto
       :type-roles ("wt-users")
       :views (:main (:tables (:wt)))
       :fields
       ,(loop
          for (key . def) in field-plists
          appending (list key def))
       :list-form (:fields t)
       :update-form (:fields t)
       :add-form (:fields t))))

(defun widget-compile (&rest field-plists)
  "Compile a minimal model with the given fields and return
the compiled :wt type definition."
  (getf (compile-model (apply #'widget-test-model field-plists)) :wt))

(defun widget-site-field (&key (ui '(:widget :link)) (type :text)
                           (column t) extra
                           (source '(:view :main :column :site :agg :first)))
  "A stored URL field for widget-compile, with one rule varied at a time."
  `(:site :type ,type :column ,column :ui ,ui :source ,source ,@extra))

(defun compiled-field-ui (type-key field-key)
  "Extract the :ui plist from a compiled field in *compiled-model*."
  (let* ((fields (u:tree-get *compiled-model* type-key :fields))
         (def (getf fields field-key)))
    (getf def :ui)))

;;; --- Tests ---

(test widget-happy-path
  "test-model compiles and sample fields have valid :widget values."
  (let ((name-ui (compiled-field-ui :todos :name)))
    (is (eq :textbox (getf name-ui :widget))))
  (let ((done-ui (compiled-field-ui :todos :done)))
    (is (eq :checkbox (getf done-ui :widget))))
  (let ((tags-ui (compiled-field-ui :todos :tags)))
    (is (eq :checkbox-list (getf tags-ui :widget)))))

(test widget-default-missing-widget
  "A field whose :ui has :label but no :widget defaults to :textbox."
  (let* ((compiled (widget-compile
                     (cons :my-field
                       '(:type :text
                          :ui (:label "My Field")
                          :source (:view :main :column :my-field :agg :first)
                          :column t))))
         (fields (getf compiled :fields))
         (def (getf fields :my-field))
         (ui (getf def :ui)))
    (is (eq :textbox (getf ui :widget)))))

(test widget-default-image-read-only
  ":image and :image-list without :read-only get :read-only t."
  (let* ((compiled (widget-compile
                     (cons :img
                       '(:type :text
                          :ui (:widget :image :table :images)
                          :source (:view :main :column :img :agg :first)
                          :column t))
                     (cons :imgs
                       '(:type :text
                          :ui (:widget :image-list :table :images)
                          :source (:view :main :column :imgs :agg :first)
                          :column t))))
         (fields (getf compiled :fields)))
    (is (eq t (getf (getf (getf fields :img) :ui) :read-only)))
    (is (eq t (getf (getf (getf fields :imgs) :ui) :read-only)))))

(test widget-reject-image-read-only-nil
  ":image with :read-only nil fails compile."
  (signals error
    (widget-compile
      (cons :img
        '(:type :text
           :ui (:widget :image :read-only nil :table :images)
           :source (:view :main :column :img :agg :first)
           :column t)))))

(test widget-default-missing-label
  "Missing :label is humanized from the field key."
  (let* ((compiled (widget-compile
                     (cons :average-rating
                       '(:type :text
                          :ui (:widget :stars)
                          :source (:view :main :column :average-rating :agg :first)
                          :column t))))
         (fields (getf compiled :fields))
         (label (getf (getf (getf fields :average-rating) :ui) :label)))
    (is (equal "Average Rating" label))))

(test widget-link-default-open-label
  "Only :link gets an action label; the field label is independent."
  (let* ((compiled (widget-compile
                     (widget-site-field)
                     '(:note :type :text :column t :ui (:widget :textbox)
                       :source (:view :main :column :note :agg :first))))
         (site (u:tree-get compiled :fields :site :ui))
         (note (u:tree-get compiled :fields :note :ui)))
    (is (eq :link (getf site :widget)))
    (is (equal "Site" (getf site :label)))
    (is (equal "Open" (getf site :open-label)))
    (is-false (member :open-label (u:plist-keys note)))))

(test widget-link-featured-field
  "A featured :link keeps its field label and :open-label through
compilation, :hide-label t included — the caption is link text, not
field chrome, so a hidden label is no rejection. A blank label and a
non-link widget still signal."
  (flet ((featured (ui)
           (let ((wt (getf (widget-test-model (widget-site-field :ui ui))
                       :wt)))
             (compile-model
               (list :wt (append wt '(:view-form (:fields t)
                                      :featured-link-field :site)))))))
    (dolist (ui (list '(:widget :link :label "Website"
                        :open-label "Visit site")
                      '(:widget :link :label "Website"
                        :open-label "Visit site" :hide-label t)))
      (let* ((model (featured ui))
             (site (u:tree-get model :wt :fields :site :ui)))
        (is (eq :site (u:tree-get model :wt :featured-link-field)))
        (is (equal "Website" (getf site :label)))
        (is (equal "Visit site" (getf site :open-label)))))
    (signals error
      (featured '(:widget :link :label "   " :hide-label t
                    :open-label "Visit site")))
    (signals error
      (featured '(:widget :code :label "Website" :hide-label t)))))

(test widget-link-invalid-open-label
  "Explicit nil, non-strings and blanks are errors, as is another widget."
  (dolist (label (list nil :missing 42 "" "   " (format nil "~c~%" #\Tab)))
    (signals validation-error
      (widget-compile
        (widget-site-field :ui (list :widget :link :open-label label)))))
  (dolist (ui '((:open-label "Open") (:widget :textbox :open-label "Open")))
    (signals error (widget-compile (widget-site-field :ui ui)))))

(test widget-link-requires-stored-scalar-text
  "A text display type alone doesn't guarantee one stored URL."
  (dolist (args '((:type :integer)
                  (:type :list)
                  (:type :file)
                  (:column nil)
                  (:extra (:target :users))
                  (:extra (:join-table :role-users)
                   :source (:view :main :table :roles :column :name
                            :agg :distinct))
                  (:source (:view :main :column :site :agg :list))
                  (:source (:view :main :column :site :agg :distinct))
                  (:source (:view :main :column :id :agg :first))))
    (signals error (widget-compile (apply #'widget-site-field args)))))

(test widget-link-rejects-file-path-and-rollup
  "Neither a file path nor a rollup's text pass-through is a URL column."
  (let ((types (fp-file-types :name-ui '(:widget :link))))
    (signals error (compile-model types)))
  (let* ((board (ru-leaderboard))
         (name (second (assoc :name (getf board :fields)))))
    (setf (getf name :ui) '(:widget :link))
    (signals error (ru-compile board))))

(test widget-reject-unknown-widget
  "Unknown :widget value fails compile."
  (signals error
    (widget-compile
      (cons :bad
        '(:type :text
           :ui (:widget :not-a-widget)
           :source (:view :main :column :bad :agg :first)
           :column t)))))

(test widget-search-select-compiles
  ":search-select with :target survives compilation with the
widget intact."
  (let* ((compiled (widget-compile
                     (cons :pick
                       '(:type :text
                          :ui (:widget :search-select)
                          :target :users
                          :source (:view :main :table :users
                                   :column :name :agg :first)
                          :source-all (:view :main :table :users
                                        :column :name :agg :list)
                          :column t))))
         (def (getf (getf compiled :fields) :pick)))
    (is (eq :search-select
          (getf (getf def :ui) :widget)))))

(test widget-search-select-requires-target
  "A bare :widget :search-select with no :target fails compile
(empty dropdowns are not a valid mode; the :select rule)."
  (signals error
    (widget-compile
      (cons :bare
        '(:type :text
           :ui (:widget :search-select)
           :source (:view :main :column :bare :agg :first)
           :column t)))))

(test widget-search-select-rejects-options
  ":options + :search-select fails compile (valid-options-value
gates :options to :select; static lists stay :select only)."
  (signals error
    (widget-compile
      (cons :stat
        '(:type :text
           :ui (:widget :search-select :options ("a" "b"))
           :source (:view :main :column :stat :agg :first)
           :column t)))))

(test widget-reject-read-only-as-widget
  ":read-only is not a valid widget value."
  (signals error
    (widget-compile
      (cons :ro
        '(:type :text
           :ui (:widget :read-only)
           :source (:view :main :column :ro :agg :first)
           :column t)))))

(test widget-reject-line-and-text-widgets
  ":line and :text are dead widget values (use :textbox)."
  (signals error
    (widget-compile
      (cons :f1
        '(:type :text
           :ui (:widget :line)
           :source (:view :main :column :f1 :agg :first)
           :column t))))
  (signals error
    (widget-compile
      (cons :f2
        '(:type :text
           :ui (:widget :text)
           :source (:view :main :column :f2 :agg :first)
           :column t)))))

(test widget-reject-dead-ui-keys
  "Dead keys :render-as, :input-type, :form-control fail compile."
  (signals error
    (widget-compile
      (cons :f1
        '(:type :text
           :ui (:render-as :stars :widget :textbox)
           :source (:view :main :column :f1 :agg :first)
           :column t))))
  (signals error
    (widget-compile
      (cons :f2
        '(:type :text
           :ui (:input-type :textbox)
           :source (:view :main :column :f2 :agg :first)
           :column t))))
  (signals error
    (widget-compile
      (cons :f3
        '(:type :text
           :ui (:form-control :textbox)
           :source (:view :main :column :f3 :agg :first)
           :column t)))))

(test widget-reject-unknown-ui-key
  "A :ui key outside *ui-keys* fails compile."
  (signals error
    (widget-compile
      (cons :f1
        '(:type :text
           :ui (:labell "My Field")
           :source (:view :main :column :f1 :agg :first)
           :column t)))))

(test widget-reject-label-keyword
  ":label must be a string, not a keyword."
  (signals error
    (widget-compile
      (cons :f1
        '(:type :text
           :ui (:label :my-field)
           :source (:view :main :column :f1 :agg :first)
           :column t)))))

(test widget-reject-precision-string
  ":precision must be a number, not a string."
  (signals error
    (widget-compile
      (cons :f1
        '(:type :real
           :ui (:precision "1")
           :source (:view :main :column :f1 :agg :first)
           :column t)))))

(test widget-reject-table-string
  ":table must be a keyword, not a string."
  (signals error
    (widget-compile
      (cons :f1
        '(:type :text
           :ui (:table "images")
           :source (:view :main :column :f1 :agg :first)
           :column t)))))

(test widget-filter-with-rejects-non-boolean-value
  ":filter-with :select fails compile (:boolean and :reference are
the legal kinds)."
  (signals error
    (widget-compile
      (cons :f1
        '(:type :boolean
           :ui (:filter-with :select)
           :source (:view :main :column :f1 :agg :first)
           :column t)))))

(test widget-filter-with-boolean-compiles
  ":filter-with :boolean compiles on :type :boolean with :column t, and
the compiled :ui still carries :filter-with."
  (let* ((compiled
           (widget-compile
             (cons :f1
               '(:type :boolean
                  :ui (:filter-with :boolean)
                  :source (:view :main :column :f1 :agg :first)
                  :column t))))
         (ui (getf (getf (getf compiled :fields) :f1) :ui)))
    (is (eq :boolean (getf ui :filter-with)))))

(test widget-filter-with-rejects-text-field
  ":filter-with :boolean on a :type :text field fails compile."
  (signals error
    (widget-compile
      (cons :f1
        '(:type :text
           :ui (:filter-with :boolean)
           :source (:view :main :column :f1 :agg :first)
           :column t)))))

(test widget-filter-with-rejects-no-column
  ":filter-with :boolean on a :type :boolean field without :column t
fails compile."
  (signals error
    (widget-compile
      (cons :f1
        '(:type :boolean
           :ui (:filter-with :boolean)
           :source (:view :main :column :f1 :agg :first))))))

(test filter-with-wire-value
  "Boolean :eq over REST. parse-filters coerces the strings \":true\" and
\":false\" to keywords when the field is :type :boolean, which is the only
encoding value-type-p accepts. Runs against the live *compiled-model*
(todos is loaded), whose :settings :dark-mode is :type :boolean with
:column t."
  (is (value-type-p :settings :dark-mode :true))
  (is (equal '((:settings :dark-mode :eq :true))
        (parse-filters
          "[[\"settings\",\"dark-mode\",\"eq\",\":true\"]]")))
  (finishes
    (valid-filters
      (parse-filters
        "[[\"settings\",\"dark-mode\",\"eq\",\":true\"]]"))))

(test widget-filter-with-plist-default-compiles
  "The configured form (:kind :boolean :default :true) compiles on
:type :boolean / :column t and survives verbatim into the compiled
:ui. The default is frontend initial state only; the compiler
stores the plist untouched."
  (let* ((compiled
           (widget-compile
             (cons :f1
               '(:type :boolean
                  :ui (:filter-with (:kind :boolean :default :true))
                  :source (:view :main :column :f1 :agg :first)
                  :column t))))
         (ui (getf (getf (getf compiled :fields) :f1) :ui)))
    (is (equal '(:kind :boolean :default :true)
          (getf ui :filter-with)))))

(test widget-filter-with-plist-no-default-compiles
  "(:kind :boolean) with no :default compiles — omitted default is Any."
  (let* ((compiled
           (widget-compile
             (cons :f1
               '(:type :boolean
                  :ui (:filter-with (:kind :boolean))
                  :source (:view :main :column :f1 :agg :first)
                  :column t))))
         (ui (getf (getf (getf compiled :fields) :f1) :ui)))
    (is (equal '(:kind :boolean)
          (getf ui :filter-with)))))

(test widget-filter-with-rejects-default-any
  ":default :any is a compile error — Any is the omitted default and
is not spellable."
  (signals error
    (widget-compile
      (cons :f1
        '(:type :boolean
             :ui (:filter-with (:kind :boolean :default :any))
             :source (:view :main :column :f1 :agg :first)
             :column t)))))

(test widget-filter-with-rejects-default-maybe
  ":default :maybe is a compile error — only :true / :false are legal."
  (signals error
    (widget-compile
      (cons :f1
        '(:type :boolean
             :ui (:filter-with (:kind :boolean :default :maybe))
             :source (:view :main :column :f1 :agg :first)
             :column t)))))

(test widget-filter-with-rejects-unknown-kind
  "(:kind :select ...) fails compile — :select is not in
*filter-with-kinds*."
  (signals error
    (widget-compile
      (cons :f1
        '(:type :boolean
             :ui (:filter-with (:kind :select :default :true))
             :source (:view :main :column :f1 :agg :first)
             :column t)))))

(test widget-filter-with-rejects-positional-form
  "(:boolean :true) fails compile — the positional form is a
keyword-headed plist with no :kind."
  (signals error
    (widget-compile
      (cons :f1
        '(:type :boolean
             :ui (:filter-with (:boolean :true))
             :source (:view :main :column :f1 :agg :first)
             :column t)))))

(test widget-filter-with-rejects-unknown-tail-key
  "(:kind :boolean :bogus :x) fails compile — the tail key set is
closed (:kind, :default)."
  (signals error
    (widget-compile
      (cons :f1
        '(:type :boolean
             :ui (:filter-with (:kind :boolean :bogus :x))
             :source (:view :main :column :f1 :agg :first)
             :column t)))))

(test widget-filter-with-plist-rejects-text-field
  "The plist form on a :type :text field fails compile (field gate,
new shape)."
  (signals error
    (widget-compile
      (cons :f1
        '(:type :text
             :ui (:filter-with (:kind :boolean :default :false))
             :source (:view :main :column :f1 :agg :first)
             :column t)))))

(test widget-filter-with-plist-rejects-no-column
  "The plist form without :column t fails compile (field gate, new
shape)."
  (signals error
    (widget-compile
      (cons :f1
        '(:type :boolean
             :ui (:filter-with (:kind :boolean :default :false))
             :source (:view :main :column :f1 :agg :first))))))

(test widget-filter-with-plist-wire-json
  "Wire tripwire: the :filter-with plist rides the :ui verbatim
passthrough. plist-to-json renders :true / :false as JSON booleans
(plist-to-json-atom's :true / :false rule, not the quoted-string
symbol path — the plan's quoted-string expectation was wrong; the
frontend normalizes both) and the bare (:kind :boolean) form with
no default key at all. Fails if anyone 'fixes' the serializer."
  (let* ((compiled
           (widget-compile
             (cons :f1
               '(:type :boolean
                  :ui (:filter-with (:kind :boolean :default :false))
                  :source (:view :main :column :f1 :agg :first)
                  :column t))
             (cons :f2
               '(:type :boolean
                  :ui (:filter-with (:kind :boolean))
                  :source (:view :main :column :f2 :agg :first)
                  :column t))))
         (ui-1 (getf (getf (getf compiled :fields) :f1) :ui))
         (ui-2 (getf (getf (getf compiled :fields) :f2) :ui))
         (json-1 (plist-to-json (list :filter-with
                                (getf ui-1 :filter-with))))
         (json-2 (plist-to-json (list :filter-with
                                (getf ui-2 :filter-with)))))
    (is (search "\"filter-with\":{\"kind\":\"boolean\",\"default\":false}"
          json-1))
    (is (search "{\"kind\":\"boolean\"}" json-2))
    (is (null (search "default" json-2)))))

(test widget-filter-with-plist-reference-wire-json
  "Reference wire tripwire: (:kind :reference) serializes as
{\"kind\":\"reference\"} with no default key, and the bare keyword
as \"reference\" — the verbatim-passthrough tripwire for the second
kind."
  (let* ((compiled
           (widget-compile
             (cons :f1
               '(:type :text
                  :target :users
                  :ui (:filter-with (:kind :reference)
                        :widget :search-select)
                  :source (:view :main :table :users :column :name
                           :agg :first)
                  :column t))
             (cons :f2
               '(:type :text
                  :target :users
                  :ui (:filter-with :reference :widget :search-select)
                  :source (:view :main :table :users :column :name
                           :agg :first)
                  :column t))))
         (ui-1 (getf (getf (getf compiled :fields) :f1) :ui))
         (ui-2 (getf (getf (getf compiled :fields) :f2) :ui))
         (json-1 (plist-to-json (list :filter-with
                                (getf ui-1 :filter-with))))
         (json-2 (plist-to-json (list :filter-with
                                (getf ui-2 :filter-with)))))
    (is (search "{\"kind\":\"reference\"}" json-1))
    (is (null (search "default" json-1)))
    (is (search "\"filter-with\":\"reference\"" json-2))))

(test widget-filter-with-reference-compiles
  "Bare :filter-with :reference on a :target :users field compiles,
and the compiled :ui carries it verbatim."
  (let* ((compiled
           (widget-compile
             (cons :f1
               '(:type :text
                  :target :users
                  :ui (:widget :search-select :filter-with :reference)
                  :source (:view :main :table :users :column :name
                           :agg :first)
                  :column t))))
         (ui (getf (getf (getf compiled :fields) :f1) :ui)))
    (is (eq :reference (getf ui :filter-with)))))

(test widget-filter-with-plist-reference-compiles
  "(:kind :reference) on a :target field survives verbatim."
  (let* ((compiled
           (widget-compile
             (cons :f1
               '(:type :text
                  :target :users
                  :ui (:widget :search-select
                       :filter-with (:kind :reference))
                  :source (:view :main :table :users :column :name
                           :agg :first)
                  :column t))))
         (ui (getf (getf (getf compiled :fields) :f1) :ui)))
    (is (equal '(:kind :reference) (getf ui :filter-with)))))

(test widget-filter-with-reference-rejects-no-target
  ":filter-with :reference on a :type :text field with no :target
fails compile."
  (signals error
    (widget-compile
      (cons :f1
        '(:type :text
           :ui (:filter-with :reference)
           :source (:view :main :column :f1 :agg :first)
           :column t)))))

(test widget-filter-with-reference-rejects-join-table
  ":filter-with :reference on an M2M (:join-table) field fails
compile — M2M chip filtering is automatic. Builds the joiner +
target shape (base-model :roles / :role-permissions precedent):
:wt-tags is a joiner type referencing :wt and :tags; the M2M field
on :wt declares :type :list, :join-table :wt-tags, and a
:source (:view … :table :tags :column :name :agg :list)."
  (signals error
    (compile-model
      `(:tags
         (:table t
           :create :auto :update :auto :delete :auto
           :type-roles ("wt-users")
           :views (:main (:tables (:tags)))
           :fields
           (:name
             (:type :text :identity t
               :ui (:label "Tag" :widget :textbox)
               :source (:view :main :column :name :agg :first)
               :column t :not-null t :unique t))
           :list-form (:fields t)
           :update-form (:fields t)
           :add-form (:fields t))
         :wt-tags
         (:table t
           :is-joiner t
           :internal t
           :fields
           (:wt
             (:type :uuid :target :wt :column t)
            :roles
             (:type :uuid :target :tags :column t)))
          :wt
         (:table t
           :create :auto :update :auto :delete :auto
           :type-roles ("wt-users")
           :views (:main (:tables (:wt :tags)))
           :fields
           (:name
             (:type :text :identity t
               :ui (:label "Wt" :widget :textbox)
               :source (:view :main :column :name :agg :first)
               :column t :not-null t :unique t)
             :tags
             (:type :list
               :ui (:widget :checkbox-list
                    :filter-with :reference)
               :join-table :wt-tags
               :source (:view :main :table :tags :column :name
                        :agg :list)
               :column t))
           :list-form (:fields t)
           :update-form (:fields t)
           :add-form (:fields t))))))


(test widget-filter-with-reference-rejects-default
  "(:kind :reference :default …) fails compile in both value
spellings — a reference filter starts unfiltered; every tail key
is rejected. Full input spelled (a bare :default :x is not a
:filter-with value at all)."
  (signals error
    (widget-compile
      (cons :f1
        '(:type :text
           :target :users
           :ui (:widget :search-select
                :filter-with (:kind :reference :default "alice"))
           :source (:view :main :table :users :column :name :agg :first)
           :column t))))
  (signals error
    (widget-compile
      (cons :f1
        '(:type :text
           :target :users
           :ui (:widget :search-select
                :filter-with (:kind :reference :default :x))
           :source (:view :main :table :users :column :name :agg :first)
           :column t)))))

(test widget-filter-with-reference-source-column
  "The compiled :source of a :reference FK field passes a spelled
:column through verbatim (the write path's own passthrough; the
wire :column is identity-field-based and pinned separately in
reference-chip-tests)."
  (let* ((compiled
           (widget-compile
             (cons :f1
               '(:type :text
                  :target :users
                  :ui (:widget :search-select :filter-with :reference)
                  :source (:view :main :table :users :column :name
                           :agg :first)
                  :column t))))
         (source (u:tree-get (getf compiled :fields) :f1 :source)))
    (is (eq :name (getf source :column)))))

(test widget-filter-with-date-compiles-and-wire
  "Bare and plist :date declarations survive verbatim, including their
  two JSON spellings, on stored timestamp columns."
  (let* ((compiled
           (widget-compile
             (cons :starts-at
               '(:type :timestamp
                 :ui (:filter-with :date)
                 :source (:view :main :column :starts-at :agg :first)
                 :column t))
             (cons :ends-at
               '(:type :timestamp
                 :ui (:filter-with (:kind :date))
                 :source (:view :main :column :ends-at :agg :first)
                 :column t))))
         (bare (u:tree-get compiled :fields :starts-at :ui :filter-with))
         (plist (u:tree-get compiled :fields :ends-at :ui :filter-with)))
    (is (eq :date bare))
    (is (equal '(:kind :date) plist))
    (is (search "\"filter-with\":\"date\""
                (plist-to-json (list :filter-with bare))))
    (is (search "{\"kind\":\"date\"}"
                (plist-to-json (list :filter-with plist))))))

(test widget-filter-with-date-rejects-bad-fields-and-tails
  ":date requires a timestamp column and has no v1 tail keys."
  (signals error
    (widget-compile
      (cons :at
        '(:type :text
          :ui (:filter-with :date)
          :source (:view :main :column :at :agg :first)
          :column t))))
  (signals error
    (widget-compile
      (cons :at
        '(:type :timestamp
          :ui (:filter-with :date)
          :source (:view :main :column :at :agg :first)))))
  (dolist (fw '((:kind :date :default "2026-01-01")
                (:kind :date :bogus t)))
    (signals error
      (widget-compile
        (cons :at
          (list :type :timestamp
            :ui (list :filter-with fw)
            :source '(:view :main :column :at :agg :first)
            :column t))))))

(test widget-filter-with-date-list-form-and-injected-override
  "A date control must be on the list form, and an injected timestamp
  presentation override may carry it without changing its contract."
  (let ((model
          (widget-test-model
            (cons :name
              '(:type :text :identity t
                :source (:view :main :column :name :agg :first)
                :column t))
            (cons :at
              '(:type :timestamp
                :ui (:filter-with :date)
                :source (:view :main :column :at :agg :first)
                :column t))))
        (compiled
          (widget-compile
            (cons :name
              '(:type :text :identity t
                :source (:view :main :column :name :agg :first)
                :column t))
            (cons :created-at
              '(:ui (:widget :date-time :read-only t
                    :filter-with :date))))))
    ;; widget-test-model's backquote template is shared; copy before
    ;; changing the list form so later compile probes stay independent.
    (setf model (u:deep-copy model))
    (setf (getf (getf (getf model :wt) :list-form) :fields) '(:name))
    (signals error (compile-model model))
    (is (eq :timestamp
            (u:tree-get compiled :fields :created-at :type)))
    (is (eq :date
            (u:tree-get compiled :fields :created-at :ui :filter-with)))
    (is-true (u:tree-get compiled :fields :created-at :base-field))))

(test widget-filter-with-date-base-usage
  "The base usage :when declaration carries the new control."
  (let ((compiled (compile-model (list))))
    (is (eq :date
            (u:tree-get compiled :usage :fields :when :ui :filter-with)))))

(test widget-roles-injection-keyword
  "Roles injection uses keyword :checkbox-list, not string."
  ;; The roles field is injected by fe-fields, not compile-field,
  ;; so we check fe-fields output on a non-base type.
  ;; fe-fields merges :ui into the field plist, so :widget
  ;; appears at the top level of the emitted field.
  (let ((fe (fe-fields :todos "admin")))
    (let ((update-fields (getf fe :update-form)))
      (is (getf update-fields :roles)
          ":roles should appear in update-form")
      (let ((roles-def (getf update-fields :roles)))
        (is (eq :checkbox-list (getf roles-def :widget))
            ":roles widget must be keyword :checkbox-list")))))

(test widget-button-status-synthesis
  "Button status fields synthesize :widget :textbox + :read-only t."
  (let ((status-ui (compiled-field-ui :todos :test-action-status)))
    (is (eq :textbox (getf status-ui :widget)))
    (is (eq t (getf status-ui :read-only)))))

(test widget-all-models-compile
  "Every real model file in models/ (including models/test/) compiles
under the allow-list. Skips widgets.lisp (a template with :model:
placeholders, not a loadable model)."
  (let ((model-dir (u:join-paths *package-root* "models")))
    (loop for file in (u:directory-listing model-dir
                        :files-only t
                        :leaf-filter "(?i)\\.lisp$")
          for stem = (pathname-name file)
          unless (string= stem "widgets")
          do (finishes
               (with-open-file (in file)
                 (compile-model
                   (getf (cadr (read in)) :types)))))))
