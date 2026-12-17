(in-package :data-ui)

(def-suite index-heal-suite
  :description "create-tables heals missing indexes on existing
tables; a missing column degrades to a skip.")

(in-suite index-heal-suite)

(defun th-index-exists-p (index-name)
  "T when INDEX-NAME exists in pg_indexes."
  ;; Bare query (lisp/database.lisp) wraps a:with-rbac + a:rbac-query
  ;; with signature (sql &key params (result-type :plists)) — matching
  ;; th-al-row-exists-p in tests/action-log-tests.lisp.
  (not (null (query "select 1 from pg_indexes where indexname = $1"
                   :params (list index-name)
                   :result-type :single))))

(test index-heal-present-index-quiet
  "A present index is a quiet no-op: create-tables against a
fully indexed database signals no warning. Postgres answers
CREATE INDEX IF NOT EXISTS on an existing index with an
\"already exists, skipping\" notice, which cl-postgres signals
as a warning; ensure-indexes muffles that notice (the drop-table
precedent), so the warm-boot path — every ordinary restart —
logs no warnings. Only that notice text is muted: any other
warning still surfaces."
  (let ((warned nil))
    (handler-bind
      ((warning
         (lambda (w)
           (push (format nil "~a" w) warned)
           (muffle-warning))))
      (create-tables))
    (is-false warned "warnings from create-tables: ~a" warned)))

(test index-heal-present-index-no-op
  "create-tables against a table whose indexes already exist is
a no-op: finishes cleanly and the indexes are still there (the
most-executed production path — every ordinary restart of an
up-to-date DB takes it)."
  (finishes (create-tables))
  (is-true (th-index-exists-p "ix_rt_todos_todo_points"))
  (is-true (th-index-exists-p "ix_rt_todos_identity")))

(test index-heal-adds-missing-indexes
  "create-tables re-creates dropped sort and identity indexes on
an existing table without touching its rows (the heal
never-touch promise: data survives, table is not recreated)."
  (be-insert :todos '(:name "survivor" :points 1) "admin")
  (query "drop index ix_rt_todos_todo_points")
  (query "drop index ix_rt_todos_identity")
  (is-false (th-index-exists-p "ix_rt_todos_todo_points"))
  (create-tables)
  (is-true (th-index-exists-p "ix_rt_todos_todo_points"))
  (is-true (th-index-exists-p "ix_rt_todos_identity"))
  (is (= 1 (length (getf (be-list :todos "admin") :records)))))

(test index-heal-heal-model-path
  "heal-model reaches the same healing (it calls create-tables)."
  (query "drop index ix_rt_todos_todo_points")
  (heal-model)
  (is-true (th-index-exists-p "ix_rt_todos_todo_points")))

(test index-heal-missing-column-skips
  "An index statement naming a column the table lacks (the
usage_ip unmigrated shape: index never created and column absent)
is skipped, not fatal: create-tables finishes, the index stays
absent, and the column and index are restored for any later test.
Drop ix_usage_usage_event before renaming usage_event: Postgres
ALTER TABLE ... RENAME COLUMN keeps existing index names
retargeted at the renamed column, so without the drop the
absence check would fail even after the skip arm ran.
Assumption: *base-model* :usage declares :sortable t on
usage_event, so the compiled model names ix_usage_usage_event
and its usage_event column — if a :usage edit renames either,
this test (and only this test) breaks by design; update the
strings together. The unwind-protect restore is belt; suspenders
is with-model's set-model calling reset-tables, which drops
non-base tables including usage (:base nil) and recreates them."
  (query "drop index ix_usage_usage_event")
  (query "alter table usage rename column usage_event to usage_event_gone")
  (unwind-protect
      (progn
        (finishes (create-tables))
        (is-false (th-index-exists-p "ix_usage_usage_event")))
    (query "alter table usage rename column usage_event_gone to usage_event")
    (create-tables)))
