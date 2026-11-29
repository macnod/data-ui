;; Readable ids as one array parameter (backlog item "Readable ids as
;; one array parameter (B)"): the id filters of a list read — the
;; readable-id :in filter that filters-for-be-list adds, and Phase B's
;; hydrate clause — travel as one uuid[] bind parameter each, and the
;; debug lines of add-where-clause carry the size of an id set instead
;; of its contents. The SQL-shape tests need only a compiled model;
;; the row tests insert and delete their own rows on test-model.
(in-package :data-ui)

(def-suite id-array-suite
  :description "One uuid[] parameter for the id filters of a list
read: SQL shape, parameter count, placeholder numbering, debug-line
size, and row parity with the placeholder form.")

(in-suite id-array-suite)

;;; ---------------------------------------------------------------------------
;;; Helpers
;;; ---------------------------------------------------------------------------

(defun ia-uuids (n)
  "N well-formed uuid strings that are not rows of any table."
  (loop for i from 1 to n
    collect (format nil "00000000-0000-4000-8000-~12,'0x" i)))

(defun ia-placeholder-counts (result)
  "Returns (placeholders values sequential) for one add-where-clause
result: how many $N the SQL carries, how many bind values came back,
and whether the numbers run 1..n with no gap."
  (let* ((sql (car result))
         (numbers (sort (mapcar
                          (lambda (m)
                            (parse-integer (subseq m 1)))
                          (re:all-matches-as-strings "\\$\\d+" sql))
                        #'<)))
    (list (length numbers) (length (cdr result))
      (and numbers (= (first numbers) 1)
        (equal numbers
          (loop for i from 1 to (length numbers) collect i))))))

(defun ia-todos-base-sql ()
  (u:tree-get *compiled-model* :todos :views :main :phase-a-base-sql))

(defun ia-debug-log (thunk)
  "Run THUNK and return what it wrote to the debug log, through a
temporary plain-format p-log sink on a string stream (the
sms-capture-page-sql device)."
  (let ((stream (make-string-output-stream)))
    (pl:make-log-stream "ia-test" stream
      :log-format :plain :severity-threshold :debug)
    (unwind-protect
      (progn
        (funcall thunk)
        (force-output stream)
        (get-output-stream-string stream))
      (pl:close-log-stream "ia-test"))))

(defun ia-seed (prefix n &key points)
  "N todos named <prefix><number> (zero-padded to four places), as
admin; POINTS, when given, is called with the number for the :points
value. Returns their ids."
  (loop for i from 1 to n
    collect
    (be-insert :todos
      (append
        (list :name (format nil "~a~4,'0d" prefix i))
        (when points (list :points (funcall points i))))
      "admin" :roles '("admin"))))

(defun ia-seed-tags (n)
  "N tags named ia-tag-<number>, as admin. Returns their ids."
  (loop for i from 1 to n
    collect (be-insert :tags
               `(:name ,(format nil "ia-tag-~3,'0d" i)) "admin")))

(defun ia-phase-a-queries (ids)
  "Returns (values page-query count-query): the two Phase A
statements base-be-list runs for the readable set IDS of :todos, as
admin, default sort, page 1 of 20."
  (let* ((sort (default-list-sort :todos))
         (base-sql (phase-a-select-sql :todos nil sort))
         (order-by (phase-a-build-order-by :todos sort))
         (where (add-where-clause base-sql
                   (filters-for-be-list :todos ids nil "admin") "admin")))
    (values
      (add-page-clause (format nil "~a~a" (car where) order-by)
        (cdr where) 20 0)
      (phase-a-build-count-sql base-sql where))))

;;; ---------------------------------------------------------------------------
;;; Pure: the two helpers
;;; ---------------------------------------------------------------------------

(test ia-uuid-array-literal
  "uuid-array-literal joins the ids as one PostgreSQL array literal:
braces, commas, no spaces. An empty list is the empty array."
  (is (equal (uuid-array-literal (ia-uuids 3))
            (concatenate 'string
              "{00000000-0000-4000-8000-000000000001,"
              "00000000-0000-4000-8000-000000000002,"
              "00000000-0000-4000-8000-000000000003}")))
  (is (equal (uuid-array-literal (ia-uuids 1))
            "{00000000-0000-4000-8000-000000000001}"))
  (is (equal (uuid-array-literal nil) "{}")))

(test ia-log-brief
  "log-brief leaves ordinary debug values alone and replaces only
what grows with a table — a list of more than 100 elements, a string
of more than 4,000 characters — at any depth."
  (is (equal "abc" (log-brief "abc")))
  (is (equal 7 (log-brief 7)))
  (is (eq :null (log-brief :null)))
  (is (null (log-brief nil)))
  (is (equal '("a" "b") (log-brief '("a" "b"))))
  (is (equal (ia-uuids 100) (log-brief (ia-uuids 100))))
  (is (equal "<list of 101 elements>" (log-brief (ia-uuids 101))))
  (let ((at-limit (make-string 4000 :initial-element #\x)))
    (is (equal at-limit (log-brief at-limit))))
  (is (equal "<string of 4001 characters>"
        (log-brief (make-string 4001 :initial-element #\x))))
  ;; a filter list: the id set is replaced, the row around it is not
  (is (equal '((:todos :id :in "<list of 500 elements>")
               (:todos :name :eq "x"))
        (log-brief `((:todos :id :in ,(ia-uuids 500))
                     (:todos :name :eq "x")))))
  ;; a parameter list: the literal is replaced, its neighbors are not
  (is (equal '("<string of 18501 characters>" 20 0)
        (log-brief (list (uuid-array-literal (ia-uuids 500)) 20 0)))))

;;; ---------------------------------------------------------------------------
;;; Pure: SQL shape
;;; ---------------------------------------------------------------------------

(test ia-where-clause-id-filter-is-one-parameter
  "filters-for-be-list's id filter renders as one condition against
one parameter, and only one value is collected."
  (let* ((ids (ia-uuids 50))
         (filters (filters-for-be-list :todos ids nil "admin"))
         (result (add-where-clause (ia-todos-base-sql) filters
                    "admin")))
    (is (search "rt_todos.id = any($1::uuid[])" (car result)
          :test #'char-equal))
    (is-false (search "$2" (car result)))
    (is (equal (list (uuid-array-literal ids)) (cdr result)))
    (destructuring-bind (placeholders values sequential)
        (ia-placeholder-counts result)
      (is (= 1 placeholders))
      (is (= 1 values))
      (is-true sequential))))

(test ia-where-clause-exact
  "The whole result for an id filter followed by a user filter: the
condition, the cast, the one literal, and the later filter at $2."
  (is (equal
        (add-where-clause
          "select rt_todos.id from rt_todos"
          `((:todos :id :in ,(ia-uuids 2))
            (:todos :name :eq "x"))
          "admin")
        (list
          "select rt_todos.id from rt_todos
where
  rt_todos.id = any($1::uuid[])
  and rt_todos.todo_name = $2
"
          (concatenate 'string
            "{00000000-0000-4000-8000-000000000001,"
            "00000000-0000-4000-8000-000000000002}")
          "x"))))

(test ia-where-clause-numbering-with-user-filters
  "The id array counts as one value for the numbering of the filters
around it: filters before it get $1..$k, it gets $k+1, and filters
after it start at $k+2. The placeholder count and the bind count
agree."
  (let ((result (add-where-clause (ia-todos-base-sql)
                  `((:todos :name :eq "before")
                     (:todos :id :in ,(ia-uuids 40))
                     (:todos :points :eq 3)
                     (:todos :name :in ("x" "y"))
                     (:todos :done :eq nil))
                   "admin")))
    (is (search "rt_todos.todo_name = $1" (car result) :test #'char-equal))
    (is (search "rt_todos.id = any($2::uuid[])" (car result)
          :test #'char-equal))
    (is (search "rt_todos.todo_points = $3" (car result) :test #'char-equal))
    (is (search "rt_todos.todo_name in ($4, $5)" (car result)
          :test #'char-equal))
    ;; the nil :eq takes no placeholder at all
    (is-false (search "$6" (car result)))
    (destructuring-bind (placeholders values sequential)
        (ia-placeholder-counts result)
      (is (= 5 placeholders))
      ;; 1 + 1 (the array) + 1 + 2 + 0
      (is (= 5 values))
      (is-true sequential))))

(test ia-where-clause-array-after-nil-eq
  "The array filter numbered after a nil :eq (which takes no
placeholder), with a value-bearing filter behind it: the three keep
the count in step."
  (let ((result (add-where-clause (ia-todos-base-sql)
                  `((:todos :done :eq nil)
                     (:todos :id :in ,(ia-uuids 10))
                     (:todos :name :eq "z"))
                   "admin")))
    (is (search "rt_todos.id = any($1::uuid[])" (car result)
          :test #'char-equal))
    (is (search "rt_todos.todo_name = $2" (car result) :test #'char-equal))
    (destructuring-bind (placeholders values sequential)
        (ia-placeholder-counts result)
      (is (= 2 placeholders))
      (is (= 2 values))
      (is-true sequential))))

(test ia-where-clause-two-id-filters
  "A caller's :in over :id takes the same form as the readable-id
filter beside it: two conditions, two parameters, numbered in order."
  (let* ((mine (ia-uuids 3))
         (readable (ia-uuids 30))
         (result (add-where-clause (ia-todos-base-sql)
                   (filters-for-be-list :todos readable
                     `((:todos :id :in ,mine)) "admin")
                   "admin")))
    (is (search "rt_todos.id = any($1::uuid[])" (car result)
          :test #'char-equal))
    (is (search "rt_todos.id = any($2::uuid[])" (car result)
          :test #'char-equal))
    (is (equal (list (uuid-array-literal mine)
                 (uuid-array-literal readable))
          (cdr result)))))

(test ia-where-clause-other-list-filters-unchanged
  "Every other list filter keeps one placeholder per element: an :in
over a text field, and a :not-in over :id."
  (let ((result (add-where-clause (ia-todos-base-sql)
                  '((:todos :name :in ("a" "b" "c")))
                  "admin")))
    (is (search "rt_todos.todo_name in ($1, $2, $3)" (car result)
          :test #'char-equal))
    (is (equal '("a" "b" "c") (cdr result))))
  (let* ((ids (ia-uuids 3))
         (result (add-where-clause (ia-todos-base-sql)
                   `((:todos :id :not-in ,ids))
                   "admin")))
    (is (search "rt_todos.id not in ($1, $2, $3)" (car result)
          :test #'char-equal))
    (is (equal ids (cdr result)))))

(test ia-where-clause-debug-lines-stay-small
  "The debug lines of add-where-clause carry the size of an id set,
never its contents: with 5,000 ids in the filter one call logs under
2,000 characters and no id. A short :in list is still printed."
  (let* ((ids (ia-uuids 5000))
         (text (ia-debug-log
                 (lambda ()
                   (add-where-clause (ia-todos-base-sql)
                     (filters-for-be-list :todos ids nil "admin")
                     "admin")))))
    (is (< (length text) 2000))
    (is-false (search (first ids) text))
    (is (search "<list of 5000 elements>" text))
    (is (search "<string of 185001 characters>" text)))
  (let ((text (ia-debug-log
                (lambda ()
                  (add-where-clause (ia-todos-base-sql)
                    '((:todos :name :in ("ia-a" "ia-b")))
                    "admin")))))
    (is (search "ia-a" text))
    (is (search "ia-b" text))))

;;; ---------------------------------------------------------------------------
;;; Against the database
;;; ---------------------------------------------------------------------------

(test ia-phase-a-statement-parity
  "Phase A with the array parameter returns the same page and the
same total as the placeholder form of the same statement."
  (let ((made (ia-seed "ia-pa-" 12 :points (lambda (i) (mod i 3)))))
    (unwind-protect
      (let* ((user "admin")
             (ids (readable-row-ids :todos user))
             (sort (default-list-sort :todos))
             (base-sql (phase-a-select-sql :todos nil sort))
             (order-by (phase-a-build-order-by :todos sort))
             (array-where
               (add-where-clause base-sql
                 (filters-for-be-list :todos ids nil user) user))
             (array-page (add-page-clause
                           (format nil "~a~a" (car array-where) order-by)
                           (cdr array-where) 7 2))
             (array-count (phase-a-build-count-sql base-sql
                             array-where))
             (in-list (format nil "rt_todos.id in (~{$~d~^, ~})"
                        (loop for i from 1 to (length ids) collect i)))
             (old-page
               (cons
                 (format nil "~a~%where ~a~a~%limit $~d offset $~d"
                   base-sql in-list order-by (1+ (length ids))
                   (+ 2 (length ids)))
                 (append ids (list 7 2))))
             (old-count
               (cons
                 (format nil "select count(*) from rt_todos where ~a"
                   in-list)
                 ids))
             (new-rows (a:with-rbac (*rbac*) (a:rbac-query array-page)))
             (old-rows (a:with-rbac (*rbac*) (a:rbac-query old-page)))
             (new-total (a:with-rbac (*rbac*)
                          (a:rbac-query array-count :single)))
             (old-total (a:with-rbac (*rbac*)
                          (a:rbac-query old-count :single))))
        (is (>= (length ids) 12))
        ;; 1 (the array) + limit + offset
        (is (= 3 (length (cdr array-page))))
        (is (= 1 (length (cdr array-count))))
        (is (equal new-rows old-rows))
        (is (= new-total old-total))
        (is (= (length ids) new-total)))
      (loop for id in made do (be-delete :todos id "admin")))))

(test ia-phase-b-hydrate-parity
  "Phase B with the array parameter returns the same rows as the
placeholder form of the hydrate statement."
  (let ((made (ia-seed "ia-pb-" 5)))
    (unwind-protect
      (let* ((all (readable-row-ids :todos "admin"))
             (ids (subseq all 0 (min 5 (length all))))
             (sql (u:tree-get *compiled-model* :todos :views :main :sql))
             (new (add-ids-clause :todos sql ids))
             (old
               (cons
                 (format nil "~a~%where rt_todos.id in (~{$~d~^, ~})"
                   sql (loop for i from 1 to (length ids) collect i))
                 ids))
             (new-rows (a:with-rbac (*rbac*) (a:rbac-query new)))
             (old-rows (a:with-rbac (*rbac*) (a:rbac-query old))))
        (is (= 5 (length ids)))
        (is (= 1 (length (cdr new))))
        (is (equal new-rows old-rows))
        (is (>= (length new-rows) 5)))
      (loop for id in made do (be-delete :todos id "admin")))))

(test ia-be-list-returns-the-readable-rows
  "be-list is unchanged for the caller: the five new rows are listed
and the total moves with them."
  (let ((before (getf (be-list :todos "admin" :limit 1) :total))
        (made (loop for i from 1 to 5
                  collect (be-insert :todos
                              `(:name ,(format nil "ia-row-~d" i))
                              "admin" :roles '("admin")))))
    (unwind-protect
      (let* ((r (be-list :todos "admin" :limit 200
                   :filters '((:todos :name :like "ia-row-%"))
                   :sort '(:name :asc)))
             (names (mapcar (lambda (x) (getf x :name))
                       (getf r :records))))
        (is (= (+ before 5) (getf (be-list :todos "admin" :limit 1)
                            :total)))
        (is (= 5 (getf r :total)))
        (is (equal '("ia-row-1" "ia-row-2" "ia-row-3" "ia-row-4"
                     "ia-row-5")
                names)))
      (loop for id in made do (be-delete :todos id "admin")))))

(test ia-be-list-caller-id-filter
  "A caller's :in over :id — validated, then sent as its own array
parameter beside the readable-id one — lists exactly those rows; an
id that is no row matches nothing."
  (let ((made (ia-seed "ia-pick-" 6)))
    (unwind-protect
      (let* ((picked (list (second made) (fifth made)))
             (r (be-list :todos "admin" :limit 200
                  :filters `((:todos :id :in
                               ,(append picked (ia-uuids 2))))
                  :sort '(:name :asc))))
        (is (= 2 (getf r :total)))
        (is (equal picked
              (mapcar (lambda (x) (getf x :id)) (getf r :records))))
        (is (equal '("ia-pick-0002" "ia-pick-0005")
              (mapcar (lambda (x) (getf x :name)) (getf r :records)))))
      (loop for id in made do (be-delete :todos id "admin")))))

(test ia-be-list-paging
  "Paging through a list: pages are disjoint and the total is steady
across pages. The cleanup is an unpaged be-list-column read, so the
hydrate clause carries every matching id."
  (unwind-protect
    (progn
      (ia-seed "ia-page-" 14)
      (let* ((filter '((:todos :name :like "ia-page-%")))
             (r1 (be-list :todos "admin" :limit 5 :offset 0
                    :filters filter :sort '(:name :asc)))
             (r2 (be-list :todos "admin" :limit 5 :offset 5
                    :filters filter :sort '(:name :asc)))
             (r3 (be-list :todos "admin" :limit 5 :offset 10
                    :filters filter :sort '(:name :asc)))
             (ids (lambda (r)
                    (mapcar (lambda (x) (getf x :id))
                      (getf r :records)))))
        (is (= 14 (getf r1 :total)))
        (is (= 14 (getf r2 :total)))
        (is (= 14 (getf r3 :total)))
        (is (= 5 (length (funcall ids r1))))
        (is (= 5 (length (funcall ids r2))))
        (is (= 4 (length (funcall ids r3))))
        (is-false (intersection (funcall ids r1) (funcall ids r2)
                      :test #'equal))
        (is-false (intersection (funcall ids r2) (funcall ids r3)
                      :test #'equal))
        (is (= 14
              (length (union (union (funcall ids r1) (funcall ids r2)
                                 :test #'equal)
                       (funcall ids r3) :test #'equal))))
        ;; page 3 is the tail, in sort order
        (is (equal '("ia-page-0011" "ia-page-0012" "ia-page-0013"
                     "ia-page-0014")
                (mapcar (lambda (x) (getf x :name))
                  (getf r3 :records))))))
    (let ((left (getf (be-list-column :todos :id "admin"
                        :filters '((:todos :name :like "ia-page-%")))
                  :values)))
      (is (= 14 (length left)))
      (loop for id in left do (be-delete :todos id "admin")))))

(test ia-be-list-unreadable-row-excluded
  "A row the viewer may not read is still left out: a todo that
carries only the admin role is invisible to guest, who reads nothing
of :todos, while admin sees it."
  (let ((id (be-insert :todos '(:name "ia-private") "admin"
               :roles '("admin"))))
    (unwind-protect
      (progn
        (is (null (readable-row-ids :todos "guest")))
        (is (= 0 (getf (be-list :todos "guest" :limit 200) :total)))
        (is (null (getf (be-list :todos "guest" :limit 200) :records)))
        (is-true (member "ia-private"
                   (mapcar (lambda (x) (getf x :name))
                     (getf (be-list :todos "admin" :limit 200
                             :filters '((:todos :name :eq "ia-private")))
                       :records))
                   :test #'equal)))
      (be-delete :todos id "admin"))))

(test ia-palette-parity
  "The palette fast path, whose only filter is the readable ids,
returns the same values as the placeholder form of the same
statement, and the same values the legacy palette path computes."
  (let ((made (ia-seed-tags 9)))
    (unwind-protect
      (let* ((user "admin")
             (ids (readable-row-ids :tags user))
             (column (u:tree-get *compiled-model* :tags :fields :name
                       :source :column-name))
             (table (u:tree-get *compiled-model* :tags :table-name))
             (base (format nil "select ~a from ~a" column table))
             (order-by (phase-a-build-order-by :tags
                          (default-list-sort :tags)))
             (new-where (add-where-clause base
                          (filters-for-be-list :tags ids nil user)
                          user))
             (new-query (cons (format nil "~a~a" (car new-where)
                               order-by)
                         (cdr new-where)))
             (in-list (format nil "rt_tags.id in (~{$~d~^, ~})"
                        (loop for i from 1 to (length ids) collect i)))
             (old-query (cons
                          (format nil "~a~%where ~a~a" base in-list
                            order-by)
                          ids))
             (new-values (a:with-rbac (*rbac*)
                           (a:rbac-query new-query :column)))
             (old-values (a:with-rbac (*rbac*)
                           (a:rbac-query old-query :column)))
             (fast (fast-palette-values :tags :name user))
             (legacy (legacy-palette-values :tags :name user)))
        (is (>= (length ids) 9))
        (is (= 1 (length (cdr new-query))))
        (is (equal new-values old-values))
        (is (equal new-values fast))
        (is (equal new-values legacy)))
      (loop for id in made do (be-delete :tags id "admin")))))

(test ia-large-id-set
  "The parameter count does not grow with the readable set: with
more than 65,535 ids in the set — past the bind-parameter limit of
the wire protocol, where one placeholder per id cannot be sent at
all — both Phase A statements carry 3 and 1 bind values, both run,
and the count is the number of those ids that are rows."
  (let ((made (ia-seed "ia-big-" 12)))
    (unwind-protect
      (let* ((real (readable-row-ids :todos "admin"))
             (ids (append real (ia-uuids 70000))))
        (multiple-value-bind (page count) (ia-phase-a-queries ids)
          (is (= 3 (length (cdr page))))
          (is (= 1 (length (cdr count))))
          (let ((n (a:with-rbac (*rbac*)
                     (a:rbac-query count :single)))
                (rows (a:with-rbac (*rbac*)
                        (a:rbac-query page))))
            (is (= (length real) n))
            ;; test-model holds fewer than 20 todos here, so the page
            ;; is every readable row, in order
            (is (= (min 20 (length real)) (length rows))))))
      (loop for id in made do (be-delete :todos id "admin")))))

(test ia-list-large-set-sorted-and-filtered
  "With a large readable set, a user filter, a search term, and a
sort compose with the array parameter: the placeholder numbering
holds, and the page holds the right rows in the right order."
  (let ((made (ia-seed "ia-mid-" 300 :points (lambda (i) (mod i 3)))))
    (unwind-protect
      (let ((r (be-list :todos "admin" :limit 50 :offset 0
                  :filters '((:todos :name :like "ia-mid-%")
                             (:todos :points :eq 1))
                  :sort '(:name :asc)))
            (s (be-list :todos "admin" :limit 50 :offset 0
                :filters '((:todos :name :like "ia-mid-%"))
                :search "ia-mid-02")))
        ;; 100 of the 300 rows have points 1 (i = 1, 4, 7, ...)
        (is (= 100 (getf r :total)))
        (is (= 50 (length (getf r :records))))
        (is-true (every (lambda (x) (= 1 (getf x :points)))
                    (getf r :records)))
        (is-true (every (lambda (x) (u:starts-with (getf x :name)
                                        "ia-mid-"))
                    (getf r :records)))
        ;; the search matches ia-mid-0200 .. ia-mid-0299 (100 rows)
        (is (= 100 (getf s :total))))
      (loop for id in made do (be-delete :todos id "admin")))))
