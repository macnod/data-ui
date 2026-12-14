(in-package :data-ui)

(def-suite date-time-suite
  :description "Compile, wire, and write-path tests for the :date-time widget")

(def-suite date-time-compile
  :in date-time-suite
  :description "Pure compile-model probes for :widget :date-time (no DB)")

(def-suite date-time-wire
  :in date-time-suite
  :description "Wire emission and write-path probes on date-time-test")

(in-suite date-time-compile)

(defun dtw-error-string (thunk)
  "Run THUNK, return nil when it returns normally, else the error
message string."
  (handler-case
      (progn (funcall thunk) nil)
    (error (e) (format nil "~a" e))))

(defun dtw-name-field ()
  "A minimal regular column so widget-compile types always carry a
non-base field."
  (cons :name
    '(:type :text :identity t
       :ui (:label "Name" :widget :textbox)
       :source (:view :main :column :name :agg :first)
       :column t :not-null t)))

(test dtw-compiles-on-timestamp
  ":widget :date-time compiles on a :type :timestamp field, keeps
:widget :date-time, and humanizes a missing :label."
  (let* ((compiled (widget-compile
                     (cons :at
                       '(:type :timestamp
                          :ui (:widget :date-time)
                          :source (:view :main :column :at :agg :first)
                          :column t))))
         (ui (u:tree-get compiled :fields :at :ui)))
    (is (eq :date-time (getf ui :widget)))
    (is (equal "At" (getf ui :label)))))

(test dtw-rejects-non-timestamp
  ":widget :date-time is rejected on non-timestamp fields (naming
:date-time and :timestamp) and when :type is omitted."
  (dolist (bad-type '(:text :integer))
    (let ((thunk (lambda ()
                   (widget-compile
                     (cons :at
                       (list :type bad-type
                         :ui '(:widget :date-time)
                         :source '(:view :main :column :at :agg :first)
                         :column t))))))
      (signals error (funcall thunk))
      (let ((msg (dtw-error-string thunk)))
        (is-true (search ":date-time" msg))
        (is-true (search ":timestamp" msg)))))
  (signals error
    (widget-compile
      (cons :at
        '(:ui (:widget :date-time)
           :source (:view :main :column :at :agg :first)
           :column t)))))

(test dtw-rejects-near-miss-keywords
  "Only :date-time joined *widgets*; near-miss keywords signal."
  (dolist (bad-widget '(:date :datetime :timestamp))
    (signals error
      (widget-compile
        (cons :at
          (list :type :timestamp
            :ui (list :widget bad-widget)
            :source '(:view :main :column :at :agg :first)
            :column t))))))

(test dtw-override-compiles
  "Injected :created-at override with :widget :date-time and
:read-only t compiles and keeps its injected contract."
  (let* ((compiled (widget-compile
                     (dtw-name-field)
                     (cons :created-at
                       '(:ui (:label "Created"
                               :widget :date-time
                               :read-only t)))))
         (def (u:tree-get compiled :fields :created-at))
         (ui (getf def :ui)))
    (is (eq :timestamp (getf def :type)))
    (is-true (getf def :base-field))
    (is (eq :now (getf def :default)))
    (is-true (getf def :not-null))
    (is-true (getf def :sortable))
    (is (eq :date-time (getf ui :widget)))
    (is-true (getf ui :read-only))))

(test dtw-override-requires-read-only
  "Injected timestamp override with :widget :date-time still requires
:read-only t."
  (dolist (bad-ui '((:widget :date-time)
                    (:widget :date-time :read-only nil)))
    (let ((thunk (lambda ()
                   (widget-compile
                     (dtw-name-field)
                     (cons :created-at (list :ui bad-ui))))))
      (signals error (funcall thunk))
      (let ((msg (dtw-error-string thunk)))
        (is-true (search "read-only" msg))))))

(test dtw-override-stays-out-of-dml
  "Overridden :created-at and :updated-at with :widget :date-time
stay absent from :insert-sql and :update-sql :main statements and
parameter lists."
  (let ((compiled (widget-compile
                    (dtw-name-field)
                    (cons :created-at
                      '(:ui (:label "Created"
                              :widget :date-time
                              :read-only t)))
                    (cons :updated-at
                      '(:ui (:label "Updated"
                              :widget :date-time
                              :read-only t))))))
    (dolist (stmt-key '(:insert-sql :update-sql))
      (let ((main (u:tree-get compiled stmt-key :main)))
        (is-true main)
        (is-false (member :created-at (cdr main)))
        (is-false (member :updated-at (cdr main)))
        (is-false (search "created_at" (car main)))
        (is-false (search "updated_at" (car main)))))))

(in-suite date-time-wire)

(test dtw-wire-forms-carry-the-widget
  "fe-fields emits :widget :date-time on every form for :starts-at,
keeps :textbox on :ends-at, serializes \"widget\":\"date-time\" on
the wire, and carries :date-time / :read-only / :sortable on
:created-at for list-form and view-form."
  (let ((fields (fe-fields :events "admin")))
    (dolist (form *forms*)
      (is (eq :date-time (u:tree-get fields form :starts-at :widget)))
      (is (eq :textbox (u:tree-get fields form :ends-at :widget))))
    (is-true (search "\"widget\":\"date-time\""
               (plist-to-json (getf fields :add-form))))
    (dolist (form '(:list-form :view-form))
      (let ((entry (u:tree-get fields form :created-at)))
        (is (eq :date-time (getf entry :widget)))
        (is-true (getf entry :read-only))
        (is-true (getf entry :sortable))))))

(test dtw-wire-region-child-carries-the-widget
  "The :reminders region child's add-form emits :widget :date-time
for :remind-at."
  (let ((add-form (getf (fe-fields :reminders "admin") :add-form)))
    (is (eq :date-time (u:tree-get add-form :remind-at :widget)))))

(test dtw-wire-insert-read-round-trip
  "A picker-shaped value is stored and returned byte-identical."
  (let ((id (be-insert :events
              '(:name "dtw-a" :starts-at "2026-08-29T15:53:12")
              "admin")))
    (unwind-protect
         (let ((record (getf (rec id "admin" :type-key :events
                                :form :list-form)
                             :record)))
           (is (equal "2026-08-29T15:53:12"
                  (getf record :starts-at)))
           (is-true (timestamp-p (getf record :starts-at))))
      (be-delete :events id "admin"))))

(test dtw-wire-minute-only-rejected
  "The contract behind the frontend's :00 padding: a datetime-local
value without seconds fails the existing write gate."
  (signals validation-error
    (be-insert :events
      '(:name "dtw-b" :starts-at "2026-08-29T15:53") "admin")))

(test dtw-wire-clear-to-null
  "The Edit form's cleared picker (JSON null) clears a nullable
column."
  (let ((id (be-insert :events
              '(:name "dtw-c" :starts-at "2026-08-29T15:53:12")
              "admin")))
    (unwind-protect
         (progn
           (be-update :events id '(:starts-at nil) "admin")
           (is-false
             (value-or-nil
               (getf (getf (rec id "admin" :type-key :events)
                           :record)
                     :starts-at))))
      (be-delete :events id "admin"))))
