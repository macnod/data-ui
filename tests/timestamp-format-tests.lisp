;; Purpose: Timestamp display format (backlog item "Timestamp display
;;   format"). Where a timestamp is only read — list cells and tooltips,
;;   the view form, the date-time picker's trigger — the app renders it
;;   in the user's Timestamp Format; the wire keeps YYYY-MM-DDTHH:MM:SS.
;;   The frontend can only do that if the wire says which field entries
;;   hold a timestamp, so every form field entry gains :timestamp, and
;;   :settings gains :timestamp-format, the two-shape select that rides
;;   /api/css-variables. Two suites:
;;   timestamp-format-wire — the :timestamp flag: compile only, the
;;     identity-wire shape — no fixture file and no database, the suite
;;     binds *compiled-model* to a compile-model of *tsf-types* itself
;;     (derived from the time-zone-test shapes, never from a demo
;;     model). The flag is an explicit :true / :false and never a
;;     registered JSON boolean key: the registry matches every plist by
;;     key at any depth, records included, so a registered :timestamp
;;     would turn a record's empty list under a field named "timestamp"
;;     from [] into false — which the suite pins both ways.
;;   timestamp-format-settings — the base model's :settings
;;     :timestamp-format field on test-model: its compiled shape, the
;;     v-options validator and the write path, /api/css-variables, and
;;     the reload add on a populated settings table. Each test sets up
;;     the row it reads; the one hand DDL (a dropped column) is undone
;;     by create-tables inside the same test.
;; Author: Sofia (via loop-implement-plan)
;; Created: 2026-12-30

(in-package :data-ui)

(defparameter *tsf-12-hour* "YYYY-MM-DD h:mm AM/PM"
  "The default Timestamp Format option — the stored value is the label.")

(defparameter *tsf-24-hour* "YYYY-MM-DDThh:mm:ss"
  "The other Timestamp Format option: the wire string as it stands.")

(def-suite timestamp-format-suite
  :description "Timestamp display format: the :timestamp wire flag, the
:settings :timestamp-format field, /api/css-variables and the reload add")

(def-suite timestamp-format-wire
  :in timestamp-format-suite
  :description "The :timestamp flag on every form field entry (compile
only — no fixture and no database)")

(def-suite timestamp-format-settings
  :in timestamp-format-suite
  :description "The :settings :timestamp-format field, /api/css-variables
and the reload add, on test-model")

;;; ---------------------------------------------------------------------------
;;; Helpers (tsf-)
;;; ---------------------------------------------------------------------------

;; The probe types, compiled as they stand: one own :type :timestamp
;; column per widget (:date-time and :textbox), an injected timestamp
;; under a presentation override (the todos shape), a :target field and
;; a :join-table list displaying a timestamp column, and a rollup's
;; :timestamp measure beside its controls. Derived from
;; models/test/time-zone-test.lisp, never from a demo model.
(defparameter *tsf-types*
  '(:probe
    (:table t :create :auto :update :auto :delete :auto :display t
      :type-roles ("tsf-users")
      :views (:main (:tables (:probe)))
      :fields
      (:name
        (:type :text :identity t
          :ui (:label "Name" :widget :textbox)
          :source (:view :main :column :name :agg :first)
          :column t :not-null t)
       :at
        (:type :timestamp
          :ui (:label "At" :widget :date-time)
          :source (:view :main :column :at :agg :first)
          :column t)
       :noted
        (:type :timestamp
          :ui (:label "Noted" :widget :textbox)
          :source (:view :main :column :noted :agg :first)
          :column t)
       ;; The todos shape: an injected timestamp reaches the wire only
       ;; through a presentation override.
       :created-at
        (:ui (:label "Created" :widget :textbox :read-only t)
          :sortable t)
       :updated-at
        (:ui (:label "Updated" :widget :textbox :read-only t)
          :sortable t))
      :list-form (:fields (:name :at :noted :created-at :updated-at))
      :add-form (:fields (:name :at :noted))
      :update-form (:fields (:name :at :noted))
      :view-form (:fields (:name :at :noted :created-at)))
   :places
    (:table t :create :auto :update :auto :delete :auto :display t
      :type-roles ("tsf-users")
      :views (:main (:tables (:places)))
      :fields
      (:name
        (:type :text :identity t
          :ui (:label "Place" :widget :textbox)
          :source (:view :main :column :name :agg :first)
          :column t :not-null t :unique t))
      :list-form (:fields (:name))
      :add-form (:fields (:name))
      :update-form (:fields (:name))
      :view-form (:fields (:name)))
   :visits
    (:table t :create :auto :update :auto :delete :auto :display t
      :type-roles ("tsf-users")
      :views (:main (:tables (:visits :probe :places)))
      :fields
      (:name
        (:type :text :identity t
          :ui (:label "Name" :widget :textbox)
          :source (:view :main :column :name :agg :first)
          :column t :not-null t)
       ;; A reference field displaying a timestamp column.
       :probe
        (:type :text :target :probe
          :ui (:label "Probe" :widget :search-select)
          :source (:view :main :table :probe :column :at :agg :first)
          :column t)
       :place
        (:type :text :target :places
          :ui (:label "Place" :widget :search-select)
          :source (:view :main :table :places :column :name :agg :first)
          :column t)
       :kind
        (:type :text
          :ui (:label "Kind" :widget :select :options ("first" "again"))
          :source (:view :main :column :kind :agg :first)
          :column t))
      :list-form (:fields (:name :probe :place :kind))
      :add-form (:fields (:name :probe :place :kind))
      :update-form (:fields (:name :probe :place :kind))
      :view-form (:fields (:name :probe :place :kind)))
   :slabs
    (:table t :create :auto :update :auto :delete :auto :display t
      :type-roles ("tsf-users")
      :views (:main (:tables (:slabs)))
      :fields
      (:stamp
        (:type :timestamp :identity t
          :ui (:label "Stamp" :widget :textbox)
          :source (:view :main :column :stamp :agg :first)
          :column t :not-null t :unique t)
       :label
        (:type :text
          :ui (:label "Label" :widget :textbox)
          :source (:view :main :column :label :agg :first)
          :column t))
      :list-form (:fields (:stamp :label))
      :add-form (:fields (:stamp :label))
      :update-form (:fields (:label))
      :view-form (:fields (:stamp :label)))
   :owners
    (:table t :create :auto :update :auto :delete :auto :display t
      :type-roles ("tsf-users")
      :views (:main (:tables (:owners :owner-slabs :slabs)))
      :fields
      (:name
        (:type :text :identity t
          :ui (:label "Name" :widget :textbox)
          :source (:view :main :column :name :agg :first)
          :column t :not-null t)
       ;; A join-table list displaying a timestamp column, named for
       ;; the wire flag's key: the suite pins that a record's empty
       ;; list under a field called "timestamp" still reads [] — the
       ;; reason the flag is not a registered JSON boolean key.
       :timestamp
        (:type :list
          :ui (:label "Stamps" :widget :checkbox-list)
          :validations (:join-items-exist)
          :source (:view :main :table :slabs :column :stamp :agg :distinct)
          :source-all (:view :slabs :table :slabs :column :stamp
                       :agg :list)
          :join-table :owner-slabs))
      :list-form (:fields (:name :timestamp))
      :add-form (:fields (:name :timestamp))
      :update-form (:fields (:name :timestamp))
      :view-form (:fields (:name :timestamp)))
   :owner-slabs
    (:table t :is-joiner t :internal t
      :fields
      (:reference (:target :owners)
        :reference (:target :slabs)))
   :probe-summary
    (:rollup t
      :grain :probe
      :type-roles ("tsf-viewers")
      :views (:main (:tables (:probe :visits)))
      :list-form (:fields t)
      :fields
      ((:name (:source (:view :main :table :probe :column :name :agg :first)
                 :ui (:label "Probe")))
       (:last-at (:type :timestamp
                   :source (:view :main :table :probe :column :at
                             :agg :first)
                   :ui (:label "Last At")))
       (:visit-count (:type :integer
                       :source (:view :main :table :visits :column :id
                                 :agg :count)
                       :ui (:label "Visits")))))))

(defun tsf-compile ()
  "Compile *tsf-types* and return the whole compiled model plist — the
shape *compiled-model* holds and fe-fields and timestamp-field-p look
type keys up in (the iw-compile precedent). compile-model runs no SQL
(the form-fields precedent), so the wire suite needs no database."
  (compile-model *tsf-types*))

(defun tsf-fe (m type-key)
  "fe-fields of TYPE-KEY for admin under the compiled model M."
  (let ((*compiled-model* m))
    (fe-fields type-key "admin")))

(defun tsf-entries (m)
  "Every (type-key form field-key entry) of the compiled model M as
fe-fields emits them for admin: base types and the probe types alike,
the synthetic :roles and an injected timestamp included. A form-level
key that rides the fields plist (:hide-list) is not an entry."
  (loop for type-key in (u:plist-keys m)
    append
    (loop with fe = (tsf-fe m type-key)
          for form in (u:plist-keys fe)
          append
          (loop with fields = (getf fe form)
                for field-key in (u:plist-keys fields)
                for entry = (getf fields field-key)
                when (u:plistp entry)
                collect (list type-key form field-key entry)))))

(defun tsf-entry (m type-key form field-key)
  "The fe-fields entry of FIELD-KEY on TYPE-KEY's FORM under M, or NIL
when the form does not name the field."
  (u:tree-get (tsf-fe m type-key) form field-key))

(defun tsf-flags (m type-key field-key)
  "The :timestamp flags fe-fields gives FIELD-KEY of TYPE-KEY under M —
one per form that names the field, in *forms* order."
  (loop for form in *forms*
    for entry = (tsf-entry m type-key form field-key)
    when entry
    collect (getf entry :timestamp)))

(defun tsf-count (s sub)
  "Count non-overlapping occurrences of SUB in S (the iw-count shape)."
  (loop with pos = 0
        with count = 0
        for j = (search sub s :start2 pos)
        while j
        do (incf count)
           (setf pos (+ j (length sub)))
        finally (return count)))

(defun tsf-settings-record (id)
  "The :record of the :settings row ID, read as admin."
  (getf (be-rec id "admin" :type-key :settings) :record))

(defun tsf-set-format (id value)
  "Store VALUE on the :settings row ID through the write path, as
admin, so the validation runs."
  (be-update :settings id (list :timestamp-format value) "admin"))

(defun tsf-css-variables ()
  "/api/css-variables as the admin caller receives its result object:
the easy handler called directly under the atr stub harness, with the
transport stubbed and authorization real, render-output left as
identity so the value is the plist the JSON is made from."
  (th-atr-call #'rest-css-variables :token "atr-token-admin"))

;;; ---------------------------------------------------------------------------
;;; The wire flag — compile only
;;; ---------------------------------------------------------------------------

(in-suite timestamp-format-wire)

(test tsf-wire-probe-shape
  "The probe compiles to what the tests need: :probe's list form names
the injected timestamps through their overrides beside the own fields,
:owners' names the list field called :timestamp, and the rollup's names
the timestamp measure."
  (let ((m (tsf-compile)))
    (is (equal '(:created-at :updated-at :name :at :noted)
          (u:plist-keys (getf (tsf-fe m :probe) :list-form))))
    (is (equal '(:name :timestamp)
          (u:plist-keys (getf (tsf-fe m :owners) :list-form))))
    (is (equal '(:name :last-at :visit-count)
          (u:plist-keys (getf (tsf-fe m :probe-summary) :list-form))))
    ;; One own timestamp column per widget.
    (is (eq :date-time
          (u:tree-get (tsf-entry m :probe :list-form :at) :widget)))
    (is (eq :textbox
          (u:tree-get (tsf-entry m :probe :list-form :noted) :widget)))))

(test tsf-wire-flag-on-every-entry
  "Every field entry of every form of every type — base types and the
probe types alike — carries :timestamp: present, and eq to :true or to
:false, never a bare t and never nil. The key never goes missing, as
:identity never does, so the frontend can gate on === true."
  (let* ((m (tsf-compile))
         (entries (tsf-entries m)))
    (is-true entries)
    (dolist (entry entries)
      (destructuring-bind (type-key form field-key def) entry
        (is-true (member :timestamp (u:plist-keys def))
          "~a ~a ~a carries the :timestamp key" type-key form field-key)
        (is-true (member (getf def :timestamp) '(:true :false))
          "~a ~a ~a: :timestamp is :true or :false, got ~s"
          type-key form field-key (getf def :timestamp))))))

(test tsf-wire-flag-follows-the-cell
  "The flag is typed by timestamp-field-p — the predicate the wire's
zone rendering uses — so it follows the cell, not the declaration:
:true on every form that names an own :type :timestamp column whatever
its widget, an injected timestamp under a presentation override, a
:target field and a :join-table list displaying a timestamp column (the
latter declared :type :list, and named for the wire key itself), and a
rollup's :timestamp measure; :false on text fields, a reference field
displaying text, a static select and a count measure."
  (let ((m (tsf-compile)))
    (dolist (spec '((:probe . (:at :noted :created-at :updated-at))
                    (:visits . (:probe))
                    (:owners . (:timestamp))
                    (:probe-summary . (:last-at))))
      (dolist (field-key (rest spec))
        (let ((flags (tsf-flags m (first spec) field-key)))
          (is-true flags
            "~a ~a is on at least one form" (first spec) field-key)
          (dolist (flag flags)
            (is (eq :true flag)
              "~a ~a answers :true on every form that names it"
              (first spec) field-key)))))
    (dolist (spec '((:probe . (:name))
                    (:visits . (:place :kind))
                    (:owners . (:name))
                    (:probe-summary . (:name :visit-count))))
      (dolist (field-key (rest spec))
        (let ((flags (tsf-flags m (first spec) field-key)))
          (is-true flags
            "~a ~a is on at least one form" (first spec) field-key)
          (dolist (flag flags)
            (is (eq :false flag)
              "~a ~a answers :false on every form that names it"
              (first spec) field-key)))))))

(test tsf-wire-flag-on-the-synthetic-roles
  "The synthetic :roles fe-fields adds to a non-base type's add and
update forms is no timestamp cell — it names no model field — and
answers :false there; the list form does not carry it."
  (let ((m (tsf-compile)))
    (dolist (form '(:add-form :update-form))
      (is (eq :false
              (getf (tsf-entry m :probe form :roles) :timestamp))
        "~a :roles answers :false" form))
    (is-false (tsf-entry m :probe :list-form :roles))))

(test tsf-wire-flag-not-registered
  ":timestamp stays out of the JSON boolean registry — the guard on the
design, since the registry reaches record data — and needs no entry
there: a bare :true / :false keyword serializes as a boolean with
nothing registered, so every emitted entry carries \"timestamp\":true or
\"timestamp\":false."
  (is-false (json-boolean-key-p :timestamp))
  (is (equal "{\"timestamp\":true}" (plist-to-json '(:timestamp :true))))
  (is (equal "{\"timestamp\":false}" (plist-to-json '(:timestamp :false))))
  (let ((m (tsf-compile)))
    (dolist (entry (tsf-entries m))
      (destructuring-bind (type-key form field-key def) entry
        (let ((json (plist-to-json def)))
          (is-true (or (search "\"timestamp\":true" json)
                       (search "\"timestamp\":false" json))
            "~a ~a ~a serializes its flag as a boolean: ~a"
            type-key form field-key json))))))

(test tsf-wire-list-form-counts
  "The serialized :probe list form holds exactly as many
\"timestamp\":true as timestamp fields — four: created-at, updated-at, at
and noted — and one \"timestamp\":false, on name, and never
\"timestamp\":[] (the nil trap). The :owners list form holds
\"timestamp\":true once — the flag on the entry for the field named
:timestamp — beside \"timestamp\":false on name's entry, while its own
\"timestamp\" key, the field's entry, is an object and never a boolean."
  (let* ((m (tsf-compile))
         (probe (plist-to-json (getf (tsf-fe m :probe) :list-form)))
         (owners (plist-to-json (getf (tsf-fe m :owners) :list-form))))
    (is (= 4 (tsf-count probe "\"timestamp\":true")))
    (is (= 1 (tsf-count probe "\"timestamp\":false")))
    (is-false (search "\"timestamp\":[]" probe))
    (is (= 1 (tsf-count owners "\"timestamp\":true")))
    (is (= 1 (tsf-count owners "\"timestamp\":false")))
    (is (= 1 (tsf-count owners "\"timestamp\":{")))))

(test tsf-wire-record-data-untouched
  "The flag is metadata on form entries; record data is untouched. A
record of :owners whose :timestamp list is empty serializes
\"timestamp\":[] — the empty list a registration would have made false —
and with two stamps, the array of the two wire strings."
  (let ((m (tsf-compile)))
    (let ((*compiled-model* m))
      (is (equal "{\"id\":\"o1\",\"name\":\"n\",\"timestamp\":[]}"
            (plist-to-json
              (wire-record :owners
                '(:id "o1" :name "n" :timestamp nil)))))
      (is (equal (concatenate 'string
                  "{\"id\":\"o1\",\"name\":\"n\",\"timestamp\":"
                  "[\"2026-12-29T12:41:05\",\"2026-12-30T08:00:00\"]}")
            (plist-to-json
              (wire-record :owners
                '(:id "o1" :name "n"
                  :timestamp ("2026-12-29T12:41:05"
                              "2026-12-30T08:00:00")))))))))

;;; ---------------------------------------------------------------------------
;;; The :settings field, on test-model
;;; ---------------------------------------------------------------------------

(in-suite timestamp-format-settings)

(test tsf-settings-field-compiled
  ":settings :timestamp-format is a nullable text column defaulting to
the 12-hour option, named setting_timestamp_format — a static select
whose stored value is the option string — on both explicit forms, with
:css-value t so /api/css-variables carries it. The table carries the
column with its default; fe-fields emits the select and its options."
  (let* ((def (u:tree-get *compiled-model* :settings :fields
                  :timestamp-format))
         (options (list *tsf-12-hour* *tsf-24-hour*))
         (entry (u:tree-get (fe-fields :settings "admin") :update-form
                   :timestamp-format))
         (column (catalog-column (db-table-columns "settings")
                    "setting_timestamp_format")))
    (is (eq :text (getf def :type)))
    (is (equal *tsf-12-hour* (getf def :default)))
    (is (equal "setting_timestamp_format" (getf def :name-sql)))
    (is-true (getf def :column))
    (is-false (getf def :not-null))
    (is-true (getf def :css-value))
    (is (eq :select (u:tree-get def :ui :widget)))
    (is (equal options (u:tree-get def :ui :options)))
    (is-true (member #'v-options (getf def :validations)))
    (is-true (member :timestamp-format
                (getf (u:tree-get *compiled-model* :settings :list-form)
                  :fields)))
    (is-true (member :timestamp-format
                (getf (u:tree-get *compiled-model* :settings :add-form)
                  :fields)))
    (is (eq :select (getf entry :widget)))
    (is (equal options (getf entry :options)))
    (is (equal (concatenate 'string
                  "{\"options\":[\"YYYY-MM-DD h:mm AM/PM\","
                  "\"YYYY-MM-DDThh:mm:ss\"]}")
          (plist-to-json (list :options (getf entry :options)))))
    (is-true column)
    (is (string-equal "text" (getf column :data-type)))
    (is (string-equal "YES" (getf column :is-nullable)))
    (is-true (search *tsf-12-hour* (getf column :column-default)))
    ;; The pure statement of the reload add: the column is nullable, so
    ;; the pass adds it, with the declared default.
    (is-false (missing-column-kind def))
    (is (equal "setting_timestamp_format text default 'YYYY-MM-DD h:mm AM/PM'"
          (column-add-fragment *compiled-model* def))
      "column-add-fragment names the column, its type and its default")))

(test tsf-settings-options-validator
  "v-options — the validation every :options field carries, nil for a
value it takes and an error string for one it does not — passes both
options and nil (a NULL column), and answers an error for the empty
string and for a value outside the list: the write path never stores a
blank, only one of the two options. Through it the 24-hour option is
stored and read back; a value outside the list fails the write with a
validation error and leaves what was stored as it was."
  (dolist (value (list *tsf-12-hour* *tsf-24-hour* nil))
    (is-false (v-options :settings :timestamp-format value "admin")
      "~s passes v-options" value))
  (dolist (value (list "" "12-hour"))
    (is-true (search "must be one of"
              (v-options :settings :timestamp-format value "admin"))
      "~s answers an error naming the options" value))
  (let ((id (be-value-id :settings :user "admin" "admin")))
    (is-true id "admin's settings row")
    (tsf-set-format id *tsf-24-hour*)
    (is (equal *tsf-24-hour*
          (getf (tsf-settings-record id) :timestamp-format)))
    (signals validation-error (tsf-set-format id "12-hour"))
    (is (equal *tsf-24-hour*
          (getf (tsf-settings-record id) :timestamp-format))
      "the rejected write left the stored value as it was")))

(test tsf-css-variables-carries-the-format
  "/api/css-variables answers one pair per :css-value t field of the
caller's settings row — dark-mode and timestamp-format — with the stored
value. A NULL column answers nil there, which the wire renders as []
(the nil trap): the shape the frontend reads as the default."
  (let ((id (be-value-id :settings :user "admin" "admin")))
    (is-true id "admin's settings row")
    (tsf-set-format id *tsf-24-hour*)
    (let ((vars (tsf-css-variables)))
      (is-true (member :dark-mode (u:plist-keys vars)))
      (is (equal *tsf-24-hour* (getf vars :timestamp-format))
        "the stored value rides the endpoint"))
    (query "update settings set setting_timestamp_format = null
            where id = $1"
      :params (list id))
    (let ((vars (tsf-css-variables)))
      (is-false (getf vars :timestamp-format))
      (is-true (member :timestamp-format (u:plist-keys vars))
        "the key still rides the endpoint")
      (is-true (search "\"timestamp-format\":[]" (plist-to-json vars))
        "a NULL renders as [] on the wire"))))

(test tsf-reload-adds-the-column
  "The reload path adds a missing settings.setting_timestamp_format to
the populated table: the catalog shows the column gone, then
create-tables' :added holds one entry for the field, the catalog shows
the column again — nullable, with the default — and the row that stood
through the drop reads the default option."
  (query "alter table settings drop column setting_timestamp_format")
  (is-false (catalog-column (db-table-columns "settings")
              "setting_timestamp_format")
    "the column is gone")
  (let* ((report (create-tables))
         (added
           (loop for entry in (getf report :added)
                 when (and (eq (getf entry :field) :timestamp-format)
                           (equal (getf entry :column)
                             "setting_timestamp_format"))
                 collect entry))
         (column (catalog-column (db-table-columns "settings")
                    "setting_timestamp_format"))
         (id (be-value-id :settings :user "admin" "admin")))
    (is (= 1 (length added)) "one added column, for the field")
    (is (equal "settings" (getf (first added) :table)))
    (is-true (search "setting_timestamp_format" (getf (first added) :sql)))
    (is-true column "the column stands again")
    (is (string-equal "YES" (getf column :is-nullable)))
    (is-true (search *tsf-12-hour* (getf column :column-default)))
    (is-true id "admin's row stood through the drop")
    (is (equal *tsf-12-hour*
          (getf (tsf-settings-record id) :timestamp-format))
      "the row reads the column default")))
