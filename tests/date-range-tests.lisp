;; Date-range filter compiler, wire and half-open SQL behavior tests.
;; The fixture is models/test/date-range-test.lisp; no demo model is used.

(in-package :data-ui)

(def-suite date-range-suite
  :description "Civil-date range filter declarations and timestamp rows")

(def-suite date-range-compile-suite
  :in date-range-suite
  :description "Pure compile probes for :filter-with :date")

(def-suite date-range-behavior-suite
  :in date-range-suite
  :description "Timestamp filter parsing, SQL and boundary behavior")

(in-suite date-range-compile-suite)

(defun dr-page-types-with-filter (kind)
  "The page-type fixture with KIND added to its :about title UI."
  (let* ((model
           (with-open-file
               (in (u:join-paths *package-root* "models" "test"
                                 "page-type-test.lisp"))
             (read in)))
         (types (getf (cadr model) :types))
         (about (getf types :about))
         (fields (getf about :fields))
         (title (getf fields :title)))
    (setf (getf (getf title :ui) :filter-with) kind)
    types))

(test dr-date-fixture-compiles
  "Bare, plist and injected-timestamp declarations all compile."
  (let ((compiled
          (compile-model
            (getf (cadr (read-model-text
                          (u:slurp (resolve-model-path "date-range-test"))))
                  :types))))
    (is (eq :date
            (u:tree-get compiled :events :fields :starts-at
              :ui :filter-with)))
    (is (equal '(:kind :date)
            (u:tree-get compiled :events :fields :ends-at
              :ui :filter-with)))
    (is (eq :date
            (u:tree-get compiled :events :fields :created-at
              :ui :filter-with)))
    (is (eq :timestamp
            (u:tree-get compiled :events :fields :created-at :type)))))

(test dr-date-rejects-text-and-tail
  "A text field and every date tail key are compile errors."
  (signals error
    (widget-compile
      (cons :at
        '(:type :text
          :ui (:filter-with :date)
          :source (:view :main :column :at :agg :first)
          :column t))))
  (dolist (fw '((:kind :date :default "2026-01-01")
                (:kind :date :unknown t)))
    (signals error
      (widget-compile
        (cons :at
          (list :type :timestamp
            :ui (list :filter-with fw)
            :source '(:view :main :column :at :agg :first)
            :column t))))))

(test dr-date-requires-list-form-membership
  "A declared date field omitted from :list-form cannot compile."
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
                :column t)))))
    (setf model (u:deep-copy model))
    (setf (getf (getf (getf model :wt) :list-form) :fields) '(:name))
    (signals error (compile-model model))))

(test dr-page-filter-with-is-rejected-for-every-kind
  "Page fields bypass compile-field; the page validator rejects even the
  already-existing boolean and reference declarations, not just :date."
  (dolist (kind '(:date :boolean :reference))
    (signals error (compile-model (dr-page-types-with-filter kind)))))

(in-suite date-range-behavior-suite)

(defun dr-seed ()
  "Rows at both sides of December, year and leap-day boundaries."
  (dolist (spec '(("dr-year-before" "2025-12-31T23:59:59")
                  ("dr-year-lower" "2026-01-01T00:00:00")
                  ("dr-before" "2026-11-30T23:59:59")
                  ("dr-lower" "2026-12-01T00:00:00")
                  ("dr-inside" "2026-12-15T12:00:00")
                  ("dr-dec-end" "2026-12-31T23:59:59")
                  ("dr-year-upper" "2027-01-01T00:00:00")
                  ("dr-leap-before" "2024-02-28T23:59:59")
                  ("dr-leap-lower" "2024-02-29T00:00:00")
                  ("dr-leap-upper" "2024-03-01T00:00:00")))
    (destructuring-bind (name at) spec
      (be-insert :events (list :name name :starts-at at) "admin")))
  nil)

(defun dr-range-names (from to)
  "Sorted names in the half-open [FROM, TO) timestamp range."
  (let ((names
          (mapcar (lambda (record) (getf record :name))
            (getf (be-list :events "admin"
                    :filters `((:events :starts-at :gte ,from)
                               (:events :starts-at :lt ,to)))
                  :records))))
    (and names (u:safe-sort names :predicate #'string<))))

(test dr-full-timestamp-pair-parses-and-validates
  "Full timestamp operands pass the existing parser and validator; a bare
  civil date is not silently accepted as a timestamp operand."
  (let ((filters
          (parse-filters
            "[[\"events\",\"starts-at\",\"gte\",\"2026-12-01T00:00:00\"],[\"events\",\"starts-at\",\"lt\",\"2027-01-01T00:00:00\"]]")))
    (is (equal '((:events :starts-at :gte "2026-12-01T00:00:00")
                 (:events :starts-at :lt "2027-01-01T00:00:00"))
               filters))
    (finishes (valid-filters filters :type-key :events)))
  (signals validation-error
    (valid-filters
      (parse-filters
        "[[\"events\",\"starts-at\",\"gte\",\"2026-12-01\"]]")
      :type-key :events)))

(test dr-add-where-clause-is-half-open
  "The SQL builder emits inclusive lower and exclusive upper predicates
  with the two full timestamp strings as bind values."
  (let ((result
          (add-where-clause
            "select * from rt_events"
            '((:events :starts-at :gte "2026-12-01T00:00:00")
              (:events :starts-at :lt "2027-01-01T00:00:00"))
            "admin")))
    (is (search ">= $1" (car result)))
    (is (search "< $2" (car result)))
    (is (equal '("2026-12-01T00:00:00" "2027-01-01T00:00:00")
               (cdr result)))))

(test dr-month-boundary-inclusion-and-exclusion
  "December includes its lower midnight and its last second, and excludes
  the next year's first midnight."
  (is (equal '("dr-dec-end" "dr-inside" "dr-lower")
             (dr-range-names "2026-12-01T00:00:00"
                             "2027-01-01T00:00:00"))))

(test dr-year-and-leap-boundaries
  "The same SQL predicates pin year and leap-day edges, rather than
  reimplementing calendar arithmetic in the test."
  (is (equal '("dr-before" "dr-dec-end" "dr-inside" "dr-lower"
               "dr-year-lower")
             (dr-range-names "2026-01-01T00:00:00"
                             "2027-01-01T00:00:00")))
  (is (equal '("dr-leap-lower")
             (dr-range-names "2024-02-29T00:00:00"
                             "2024-03-01T00:00:00"))))

(test dr-date-wire-forms
  "The list form carries both :date spellings and the base usage control."
  (let ((fields (fe-fields :events "admin")))
    (is (eq :date (u:tree-get fields :list-form :starts-at :filter-with)))
    (is (equal '(:kind :date)
            (u:tree-get fields :list-form :ends-at :filter-with)))
    (is (search "\"filter-with\":\"date\""
                (plist-to-json (getf fields :list-form))))
    (is (search "{\"kind\":\"date\"}"
                (plist-to-json (getf fields :list-form))))))
