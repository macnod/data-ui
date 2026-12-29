(in-package :data-ui)

;;; ---------------------------------------------------------------------------
;;; Cascade deletes and row resources (backlog item "Fix cascade deletes
;;; leaving orphan resources").
;;;
;;; Every row of a row-resourced table owns a resources row through its
;;; id (REFERENCES resources(id) ON DELETE CASCADE). A DELETE that takes
;;; a row by cascade — an item whose notes and plans reference it — used
;;; to take only the row: the row's resources row stayed behind, one
;;; orphan per cascaded row. create-tables now installs one AFTER DELETE
;;; row trigger, dui_delete_row_resource, on every owner table, running
;;; one function that deletes the row's resources row; the trigger fires
;;; in the same statement, whichever way the row went — be-delete's
;;; :auto arm, a custom delete function (:users), a purge, direct SQL.
;;;
;;; Fixture: models/test/cascade-delete-test.lisp.
;;; ---------------------------------------------------------------------------

(defparameter *cdt-coverage-sql*
  "select c.conrelid::regclass as owner,
       exists (select 1 from pg_trigger t
               where t.tgrelid = c.conrelid
                 and t.tgname = 'dui_delete_row_resource'
                 and not t.tgisinternal and t.tgenabled = 'O'
                 and t.tgtype = 9
                 and t.tgfoid = to_regprocedure(
                       'public.dui_delete_row_resource()')) as covered
from pg_constraint c
join pg_attribute a  on a.attrelid  = c.conrelid  and a.attnum  = c.conkey[1]
join pg_attribute fa on fa.attrelid = c.confrelid and fa.attnum = c.confkey[1]
where c.contype = 'f' and c.connamespace = 'public'::regnamespace
  and c.confrelid = 'public.resources'::regclass
  and array_length(c.conkey, 1) = 1
  and a.attname = 'id' and fa.attname = 'id' and c.confdeltype = 'c'
order by 1;"
  "The coverage statement — one text for this suite, docs/migration.md
and the per-app rollout check. One row per public single-column
id → resources(id) cascade foreign key — the owner tables, read from
the catalog and never from the model — and whether that owner carries
the dui_delete_row_resource trigger: by name, on that exact relation,
not internal, enabled for ordinary deletes ('O'), a row AFTER DELETE
trigger (tgtype 9) on the one function. The function is read with
to_regprocedure, never a ::regprocedure cast: on a database without
the function the cast stops the statement with an error instead of
answering — and a missing function is a state this statement exists to
find — while to_regprocedure answers NULL and the owner reads
uncovered.")

(defparameter *cdt-namesake-sql*
  "select t.tgrelid::regclass as owner, count(*) as triggers
from pg_trigger t
where t.tgname = 'dui_delete_row_resource' and not t.tgisinternal
group by t.tgrelid
order by 1;"
  "The second statement: every table carrying a dui_delete_row_resource
trigger, and how many. Its rows must be the coverage statement's owners
and no others — exactly one per owner and none elsewhere. pg_trigger's
unique index on (tgrelid, tgname) keeps every count at 1, so what the
statement tells is its set of rows.")

(def-suite cascade-delete-suite
  :description "A cascaded row loses its resources row, and its role
links, in the same DELETE statement: the backlog shape redone through
be-delete, depth and branching from the parent, a lone leaf, the SET
NULL survivor, preservation of what is unrelated, direct SQL and the
:user delete path — then the catalog: every owner table covered by one
dui_delete_row_resource trigger, its repair by create-tables and
heal-model, and the quiet warm pass.")

(in-suite cascade-delete-suite)

;;; ---------------------------------------------------------------------------
;;; Raw SQL
;;; ---------------------------------------------------------------------------

(defun cdt-rows (sql &rest params)
  "Raw SQL with bound parameters under a:with-rbac — the rows as
  plists. Never be-list: it permission-filters, and would hide a
  resource that lost its roles rather than one that was deleted (the
  reset-tables-tests precedent). Table and column names in the SQL are
  literals of the fixture's compiled output; every value is a
  parameter."
  (a:with-rbac (*rbac*)
    (a:rbac-query (cons sql params) :plists)))

(defun cdt-single (sql &rest params)
  "The first column of the first row of raw SQL under a:with-rbac, or
  NIL when the statement returns no row."
  (a:with-rbac (*rbac*)
    (a:rbac-query (cons sql params) :single)))

(defun cdt-column (sql &rest params)
  "The first column of every row of raw SQL under a:with-rbac."
  (a:with-rbac (*rbac*)
    (a:rbac-query (cons sql params) :column)))

(defun cdt-ddl (sql &rest params)
  "Raw DDL under a:with-rbac. The server answers DROP … CASCADE with a
  \"drop cascades\" notice, which cl-postgres signals as a warning;
  that notice is muffled here (the drop-table precedent in
  lisp/database.lisp) and any other warning still surfaces."
  (a:with-rbac (*rbac*)
    (handler-bind
        ((warning
           (lambda (w)
             (when (search "drop cascades" (format nil "~a" w))
               (muffle-warning)))))
      (a:rbac-query (cons sql params) :plists))))

;;; ---------------------------------------------------------------------------
;;; Reading the model and the database
;;; ---------------------------------------------------------------------------

(defun cdt-sorted (list)
  "LIST — strings — in ascending order, as a sorted copy; NIL for the
  empty list, which u:safe-sort cannot pick a predicate for (it reads
  the first element's type)."
  (when list
    (u:safe-sort list)))

(defun cdt-owners ()
  "The compiled model's owner tables, in declaration order: every type
  whose :id field targets :resources — the built-ins :secrets,
  :saved-views, :tokens, :usage and :styling included. A row of one of
  these tables owns a resources row. A base table, the joiner, an
  internal or a non-table shape has no such :id and is not an owner."
  (loop for type-key in *compiled-model* by #'cddr
    when (eq (u:tree-get *compiled-model* type-key :fields :id :target)
             :resources)
    collect (u:tree-get *compiled-model* type-key :table-name)))

(defun cdt-orphan-ids ()
  "The orphan resources' ids, sorted: every non-type resource whose id
  is no row's id in any owner table. Compared as a set before and after
  an operation — never required empty, since a test may keep a
  deliberate orphan — and required empty on a clean baseline."
  (cdt-sorted
    (mapcar (lambda (row) (getf row :id))
      (cdt-rows
        (format nil
          "select r.id from resources r ~
           where r.resource_name not like 'type-%' ~
             and r.id not in (~{select id from ~a~^ union all ~})"
          (cdt-owners))))))

(defun cdt-type-resource-ids ()
  "The ids of the type resources, sorted — what a delete must leave
  standing, untouched."
  (cdt-sorted
    (cdt-column
      "select id from resources where resource_name like 'type-%'")))

(defun cdt-row-p (table id)
  "T when TABLE holds the row with ID."
  (and (cdt-single (format nil "select 1 from ~a where id = $1" table)
         id)
    t))

(defun cdt-count (table column value)
  "The rows of TABLE whose COLUMN equals VALUE: 0 once the rows are
  gone."
  (cdt-single
    (format nil "select count(*) from ~a where ~a = $1" table column)
    value))

(defun cdt-resource-p (id)
  "T when the resources row with ID stands."
  (and (cdt-single "select 1 from resources where id = $1" id) t))

(defun cdt-link-count (id)
  "resource_roles rows linked to the resource with ID — 0 once the
  resource is gone, its links cascading after it."
  (cdt-single
    "select count(*) from resource_roles where resource_id = $1" id))

(defun cdt-links (id)
  "The role ids linked to the resource with ID, sorted: the set a
  surviving row must keep, compared with equal."
  (cdt-sorted
    (cdt-column
      "select role_id from resource_roles where resource_id = $1" id)))

(defun cdt-stands-p (table id)
  "T when the row of TABLE with ID stands whole: the row, its resources
  row, and at least one role link on that resource."
  (and (cdt-row-p table id)
    (cdt-resource-p id)
    (plusp (cdt-link-count id))
    t))

(defun cdt-gone-p (table id)
  "T when the row of TABLE with ID is gone whole: the row, its
  resources row, and every role link that resource had."
  (and (not (cdt-row-p table id))
    (not (cdt-resource-p id))
    (eql 0 (cdt-link-count id))
    t))

(defun cdt-coverage ()
  "The coverage statement's rows as an alist ((<owner> . covered) …),
  owner names unqualified, in the statement's order."
  (mapcar
    (lambda (row)
      (cons (unqualified-table-name (getf row :owner)) (getf row :covered)))
    (cdt-rows *cdt-coverage-sql*)))

(defun cdt-namesakes ()
  "The second statement's rows as an alist ((<owner> . trigger count)
  …), owner names unqualified."
  (mapcar
    (lambda (row)
      (cons (unqualified-table-name (getf row :owner))
        (getf row :triggers)))
    (cdt-rows *cdt-namesake-sql*)))

(defun cdt-covered-p (table)
  "The coverage statement's answer for the owner TABLE: T, NIL, or :absent
  when the statement does not list it at all."
  (let ((entry (assoc table (cdt-coverage) :test #'string=)))
    (if entry (cdr entry) :absent)))

(defun cdt-all-covered-p ()
  "T when the coverage statement lists every owner table and each reads
  covered."
  (let ((coverage (cdt-coverage)))
    (and (= (length (cdt-owners)) (length coverage))
      (every #'cdr coverage)
      t)))

(defun cdt-function-body ()
  "The stored definition of the trigger function — pg_get_functiondef's
  text — or NIL when the database has no such function (the query
  answers SQL NULL in a row, which reads :null, never nil)."
  (let ((body
          (cdt-single
            "select pg_get_functiondef(to_regprocedure(
                     'public.dui_delete_row_resource()'))")))
    (unless (sql-null-p body)
      body)))

(defun cdt-add-ghost ()
  "A deliberately pre-existing orphan: a resource named like a row's,
  with no row behind it. Returns its id; the caller removes it."
  (a:add-resource *rbac*
    (format nil "cd-notes:title:ghost:~a" (u:uuid))))

(defun cdt-remove (ids)
  "Delete by exact id the resources IDS — the id foreign keys cascade
  each row and its role links — and skip the ids already gone."
  (let ((ids (remove nil ids)))
    (when ids
      (apply #'cdt-rows
        (format nil "delete from resources where id in (~{ $~d~^, ~})"
          (loop for i from 1 to (length ids) collect i))
        ids))))

(defun cdt-remove-user (name)
  "be-delete the scratch user NAME as admin, when it still stands."
  (let ((id (a:get-id *rbac* "users" name)))
    (when id
      (be-delete :users id "admin"))))

(defmacro cdt-with-rows (&body body)
  "Run BODY with two local seeding functions, and clean up after it —
  also when it signals midway. cdt-insert (type-key data user) inserts
  through be-insert and remembers the row's id; cdt-user (name) makes a
  scratch user and remembers its name. The cleanup deletes what stands
  of every remembered row by exact id and deletes the users, so a test
  leaves no row, resource or link for the next one."
  `(let ((rows nil) (users nil))
     (flet ((cdt-insert (type-key data &optional (user "admin"))
              (let ((id (be-insert type-key data user)))
                (push id rows)
                id))
            (cdt-user (name)
              (th-make-user name)
              (push name users)
              name))
       (unwind-protect
           (progn ,@body)
         (cdt-remove rows)
         (dolist (name users)
           (cdt-remove-user name))))))

;;; ---------------------------------------------------------------------------
;;; The delete, through be-delete
;;; ---------------------------------------------------------------------------

(test cdt-item-delete-takes-every-child-resource
  "The backlog shape, and the headline. One item, two notes and one
  plan: deleting the item through be-delete is one DELETE statement,
  and it takes all four rows, the item-plan join link, the four
  resources and every role link of theirs, leaving no new orphan.
  be-delete's :auto arm removes only the item's own resource; the
  foreign keys take the three child rows, and before the fix their
  resources stayed behind — one orphan per note and per plan."
  (cdt-with-rows
    (let ((before (cdt-orphan-ids)))
      (is (null before) "clean baseline: no orphan stands — ~a" before)
      (let* ((plan (cdt-insert :cd-plans '(:title "cdt-plan-i1")))
             (item (cdt-insert :cd-items
                      (list :name "cdt-item-i1"
                        :plans (list "cdt-plan-i1"))))
             (note-1 (cdt-insert :cd-notes '(:title "cdt-note-i1a")))
             (note-2 (cdt-insert :cd-notes '(:title "cdt-note-i1b")))
             (ids (list item note-1 note-2 plan)))
        (be-set-field-value :cd-notes note-1 :item item "admin")
        (be-set-field-value :cd-notes note-2 :item item "admin")
        (be-set-field-value :cd-plans plan :item item "admin")
        ;; The rows stand, each with its resource and role links on it.
        (dolist (id ids)
          (is-true (cdt-resource-p id) "the resource of ~a stands" id)
          (is-true (plusp (cdt-link-count id))
            "the resource of ~a has role links" id))
        (is-true (cdt-stands-p "rt_cd_items" item) "the item row stands")
        (is-true (cdt-stands-p "rt_cd_notes" note-1)
          "the first note row stands")
        (is-true (cdt-stands-p "rt_cd_notes" note-2)
          "the second note row stands")
        (is-true (cdt-stands-p "rt_cd_plans" plan) "the plan row stands")
        (is (= 1 (cdt-count "rt_cd_item_plans" "cd_item_id" item))
          "the item-plan join link stands")
        (is (equal item (be-delete :cd-items item "admin"))
          "be-delete returns the deleted record's id")
        (dolist (id ids)
          (is-false (cdt-resource-p id) "the resource of ~a is gone" id)
          (is (eql 0 (cdt-link-count id))
            "every role link of ~a is gone" id))
        (is (eql 0 (cdt-count "rt_cd_items" "id" item))
          "the item row is gone")
        (is (eql 0 (cdt-count "rt_cd_notes" "id" note-1))
          "the first note row is gone")
        (is (eql 0 (cdt-count "rt_cd_notes" "id" note-2))
          "the second note row is gone")
        (is (eql 0 (cdt-count "rt_cd_plans" "id" plan))
          "the plan row is gone")
        (is (eql 0 (cdt-count "rt_cd_item_plans" "cd_item_id" item))
          "the join link is gone")
        (is (equal before (cdt-orphan-ids))
          "no orphan is new: ~a" (cdt-orphan-ids))))))

(test cdt-parent-delete-reaches-depth-and-branches
  "From the parent: depth and branching. Two items under one parent,
  a note under each, and a plan with its join link under one of them.
  be-delete on the parent takes the whole tree — six rows, the join
  link, six resources and their role links — and leaves no new orphan."
  (cdt-with-rows
    (let ((before (cdt-orphan-ids)))
      (is (null before) "clean baseline: no orphan stands — ~a" before)
      (let* ((parent (cdt-insert :cd-parents '(:name "cdt-parent-p")))
             (plan (cdt-insert :cd-plans '(:title "cdt-plan-p")))
             (item-1 (cdt-insert :cd-items
                        (list :name "cdt-item-p1"
                          :plans (list "cdt-plan-p"))))
             (item-2 (cdt-insert :cd-items '(:name "cdt-item-p2")))
             (note-1 (cdt-insert :cd-notes '(:title "cdt-note-p1")))
             (note-2 (cdt-insert :cd-notes '(:title "cdt-note-p2")))
             (ids (list parent item-1 item-2 note-1 note-2 plan)))
        (be-set-field-value :cd-items item-1 :parent parent "admin")
        (be-set-field-value :cd-items item-2 :parent parent "admin")
        (be-set-field-value :cd-notes note-1 :item item-1 "admin")
        (be-set-field-value :cd-notes note-2 :item item-2 "admin")
        (be-set-field-value :cd-plans plan :item item-1 "admin")
        (is-true (every #'cdt-resource-p ids)
          "every row's resource stands before the delete")
        (is-true (every (lambda (id) (plusp (cdt-link-count id))) ids)
          "every resource has role links before the delete")
        (is (= 1 (cdt-count "rt_cd_item_plans" "cd_item_id" item-1))
          "the join link stands")
        (is (equal parent (be-delete :cd-parents parent "admin"))
          "be-delete returns the deleted record's id")
        (is-true (every (lambda (id) (not (cdt-resource-p id))) ids)
          "every resource is gone")
        (is-true (every (lambda (id) (eql 0 (cdt-link-count id))) ids)
          "every role link is gone")
        (is (eql 0 (cdt-count "rt_cd_parents" "id" parent))
          "the parent row is gone")
        (is (eql 0 (cdt-count "rt_cd_items" "cd_item_parent" parent))
          "both item rows are gone")
        (is (eql 0 (cdt-count "rt_cd_notes" "id" note-1))
          "the first note row is gone")
        (is (eql 0 (cdt-count "rt_cd_notes" "id" note-2))
          "the second note row is gone")
        (is (eql 0 (cdt-count "rt_cd_plans" "id" plan))
          "the plan row is gone")
        (is (eql 0 (cdt-count "rt_cd_item_plans" "cd_item_id" item-1))
          "the join link is gone")
        (is (equal before (cdt-orphan-ids))
          "no orphan is new: ~a" (cdt-orphan-ids))))))

(test cdt-leaf-delete-preserves-its-parent-and-sibling
  "One leaf alone. Deleting a note takes its row, its resource and its
  role links; its item and the sibling note keep their rows, their
  resources and their role links exactly, and no orphan is new."
  (cdt-with-rows
    (let ((before (cdt-orphan-ids)))
      (is (null before) "clean baseline: no orphan stands — ~a" before)
      (let* ((item (cdt-insert :cd-items '(:name "cdt-item-l")))
             (note-1 (cdt-insert :cd-notes '(:title "cdt-note-l1")))
             (note-2 (cdt-insert :cd-notes '(:title "cdt-note-l2"))))
        (be-set-field-value :cd-notes note-1 :item item "admin")
        (be-set-field-value :cd-notes note-2 :item item "admin")
        (let ((item-links (cdt-links item))
              (note-2-links (cdt-links note-2)))
          (is-true (and item-links note-2-links)
            "the survivors' resources have role links")
          (is (equal note-1 (be-delete :cd-notes note-1 "admin"))
            "be-delete returns the deleted record's id")
          (is-true (cdt-gone-p "rt_cd_notes" note-1)
            "the deleted leaf is gone whole")
          (is-true (cdt-stands-p "rt_cd_items" item)
            "its item stands whole")
          (is (equal item-links (cdt-links item))
            "with identical role links")
          (is-true (cdt-stands-p "rt_cd_notes" note-2)
            "the sibling note stands whole")
          (is (equal note-2-links (cdt-links note-2))
            "with identical role links")
          (is (equal before (cdt-orphan-ids))
            "no orphan is new: ~a" (cdt-orphan-ids)))))))

(test cdt-set-null-reminder-outlives-its-item
  ":on-delete :set-null is not a cascade. A reminder pointing at the
  deleted item survives it: its row stands with a NULL reference, its
  resource and its role links identical to what they were — the
  resource is no orphan, its row stands behind it — and no orphan is
  new."
  (cdt-with-rows
    (let ((before (cdt-orphan-ids)))
      (is (null before) "clean baseline: no orphan stands — ~a" before)
      (let* ((item (cdt-insert :cd-items '(:name "cdt-item-r")))
             (reminder (cdt-insert :cd-reminders '(:name "cdt-reminder-r"))))
        (be-set-field-value :cd-reminders reminder :item item "admin")
        (let ((links (cdt-links reminder)))
          (is-true links "the reminder's resource has role links")
          (is (= 1 (cdt-count "rt_cd_reminders" "cd_reminder_item" item))
            "the reminder points at the item")
          (is (equal item (be-delete :cd-items item "admin"))
            "be-delete returns the deleted record's id")
          (is-true (cdt-gone-p "rt_cd_items" item) "the item is gone whole")
          (is (= 1 (cdt-count "rt_cd_reminders" "id" reminder))
            "the reminder row stands")
          (is-true (cdt-single
                     (format nil "select cd_reminder_item is null ~
                                  from rt_cd_reminders where id = $1")
                     reminder)
            "its item reference reads NULL")
          (is-true (cdt-resource-p reminder) "its resource stands")
          (is (equal links (cdt-links reminder))
            "with identical role links")
          (is (equal before (cdt-orphan-ids))
            "no orphan is new: ~a" (cdt-orphan-ids)))))))

(test cdt-delete-preserves-the-unrelated-and-an-old-orphan
  "A delete takes only the deleted tree. Rows outside it keep their
  rows, resources and role links; the type resources stand; and an
  orphan that predates the delete is not swept — the triggers remove
  what a delete takes, never what history left. The orphan set after
  the delete is the one before it: the ghost, and nothing else."
  (cdt-with-rows
    (let* ((ghost (cdt-add-ghost))
           (type-ids (cdt-type-resource-ids)))
      (unwind-protect
          (let* ((item (cdt-insert :cd-items '(:name "cdt-item-u")))
                 (note (cdt-insert :cd-notes '(:title "cdt-note-u")))
                 (other-item (cdt-insert :cd-items '(:name "cdt-item-o")))
                 (other-note (cdt-insert :cd-notes '(:title "cdt-note-o"))))
            (be-set-field-value :cd-notes note :item item "admin")
            (be-set-field-value :cd-notes other-note :item other-item "admin")
            (let ((before (cdt-orphan-ids))
                  (item-links (cdt-links other-item))
                  (note-links (cdt-links other-note)))
              (is (equal (list ghost) before)
                "the ghost is the only orphan before the delete")
              (is (equal item (be-delete :cd-items item "admin"))
                "be-delete returns the deleted record's id")
              (is-true (cdt-gone-p "rt_cd_items" item)
                "the item is gone whole")
              (is-true (cdt-gone-p "rt_cd_notes" note)
                "its note is gone whole")
              (is-true (cdt-stands-p "rt_cd_items" other-item)
                "the unrelated item stands whole")
              (is (equal item-links (cdt-links other-item))
                "with identical role links")
              (is-true (cdt-stands-p "rt_cd_notes" other-note)
                "the unrelated note stands whole")
              (is (equal note-links (cdt-links other-note))
                "with identical role links")
              (is (equal type-ids (cdt-type-resource-ids))
                "the type resources are the same rows")
              (is-true (every #'cdt-resource-p type-ids)
                "and each stands")
              (is-true (cdt-resource-p ghost) "the old orphan stands")
              (is (equal before (cdt-orphan-ids))
                "the orphan set is unchanged: ~a" (cdt-orphan-ids))))
        (cdt-remove (list ghost))))))

(test cdt-sql-delete-takes-resources-single-and-multi-row
  "The trigger does the work, not be-delete. A plain SQL DELETE of one
  note row, and a two-row DELETE of plans, each take the row's
  resources and role links in the statement, and leave no new orphan."
  (cdt-with-rows
    (let ((before (cdt-orphan-ids)))
      (is (null before) "clean baseline: no orphan stands — ~a" before)
      (let ((note (cdt-insert :cd-notes '(:title "cdt-note-s")))
            (plan-1 (cdt-insert :cd-plans '(:title "cdt-plan-s1")))
            (plan-2 (cdt-insert :cd-plans '(:title "cdt-plan-s2"))))
        (is-true (every #'cdt-resource-p (list note plan-1 plan-2))
          "every resource stands before the deletes")
        (cdt-rows "delete from rt_cd_notes where id = $1" note)
        (is-true (cdt-gone-p "rt_cd_notes" note)
          "the single-row SQL delete takes the note whole")
        (cdt-rows "delete from rt_cd_plans where id = $1 or id = $2"
          plan-1 plan-2)
        (is-true (cdt-gone-p "rt_cd_plans" plan-1)
          "the multi-row SQL delete takes the first plan whole")
        (is-true (cdt-gone-p "rt_cd_plans" plan-2)
          "and the second")
        (is (equal before (cdt-orphan-ids))
          "no orphan is new: ~a" (cdt-orphan-ids))))))

(test cdt-user-delete-takes-secrets-and-saved-views
  "The :users path. :users deletes through rbac-remove-user, not the
  :auto arm, and its row cascades into secrets and saved views in
  every app. A scratch user inserts a secret and a saved view;
  be-delete on the user as admin takes the user, both rows, their
  resources and their role links, and leaves no new orphan."
  (cdt-with-rows
    (let ((user (cdt-user "cdt-user-u"))
          (before (cdt-orphan-ids)))
      (is (null before) "clean baseline: no orphan stands — ~a" before)
      (let* ((user-id (a:get-id *rbac* "users" user))
             (secret (cdt-insert :secrets
                        '(:name "cdt-secret" :value "cdt-value"
                          :description "cdt description")
                        user))
             (view (cdt-insert :saved-views
                      '(:list-type "cd-items" :name "cdt-view"
                        :query "type=cd-items")
                      user)))
        (is-true (and (stringp user-id) (stringp secret) (stringp view))
          "the user, the secret and the saved view are inserted")
        (is-true (cdt-stands-p "secrets" secret)
          "the secret row stands whole, its own user's")
        (is-true (cdt-stands-p "saved_views" view)
          "the saved view row stands whole, its own user's")
        (is (= 1 (cdt-count "secrets" "secret_user" user-id))
          "the secret points at the user")
        (is (= 1 (cdt-count "saved_views" "saved_view_user" user-id))
          "the saved view points at the user")
        (is (equal user-id (be-delete :users user-id "admin"))
          "be-delete returns the deleted record's id")
        (is-false (a:get-id *rbac* "users" user) "the user is gone")
        (is-true (cdt-gone-p "secrets" secret)
          "the user's secret is gone whole")
        (is-true (cdt-gone-p "saved_views" view)
          "the user's saved view is gone whole")
        (is (eql 0 (cdt-count "secrets" "secret_user" user-id))
          "no secret row of the user stands")
        (is (eql 0 (cdt-count "saved_views" "saved_view_user" user-id))
          "no saved view row of the user stands")
        (is (equal before (cdt-orphan-ids))
          "no orphan is new: ~a" (cdt-orphan-ids))))))

;;; ---------------------------------------------------------------------------
;;; The catalog: coverage, and its repair
;;; ---------------------------------------------------------------------------

(test cdt-catalog-covers-every-owner-once-and-nowhere-else
  "The catalog against the compiled model. The coverage statement
  lists every public single-column id → resources(id) cascade foreign
  key — exactly the compiled model's owner tables, the five resourced
  built-ins and the fixture's five — and every owner reads covered.
  The second statement lists the same owners and no others, one
  trigger each: no joiner, user, settings or RBAC table carries one.
  On one fixture table the trigger's definition and the function body
  are read back, so the catalog check is not the only witness to what
  was installed."
  (let* ((owners (cdt-sorted (cdt-owners)))
         (coverage (cdt-coverage))
         (namesakes (cdt-namesakes)))
    (is (equal owners
              (cdt-sorted
                (list "secrets" "saved_views" "tokens" "usage" "styling"
                  "rt_cd_parents" "rt_cd_items" "rt_cd_notes" "rt_cd_plans"
                  "rt_cd_reminders")))
      "the compiled model's owners are the five resourced built-ins ~
       and the fixture's five tables")
    (is (equal owners (cdt-sorted (mapcar #'car coverage)))
      "the coverage statement lists exactly the owner tables")
    (is-true (every #'cdr coverage)
      "every owner reads covered; uncovered: ~a"
      (remove-if #'cdr coverage))
    (is (equal owners (cdt-sorted (mapcar #'car namesakes)))
      "the namesake triggers stand on exactly the owners, and nowhere ~
       else")
    (is-true (every (lambda (count) (eql 1 count)) (mapcar #'cdr namesakes))
      "one trigger per owner: ~a" namesakes)
    (is-false (assoc "rt_cd_item_plans" namesakes :test #'string=)
      "the joiner carries none")
    (let ((definition
            (cdt-single
              (format nil "select pg_get_triggerdef(t.oid) ~
                           from pg_trigger t ~
                           where t.tgname = 'dui_delete_row_resource' ~
                             and t.tgrelid = 'public.rt_cd_items'::regclass")))
          (body (cdt-function-body)))
      (is-true (and (not (sql-null-p definition))
                 ;; schema-qualified, as the DO block installs it
                 (search "AFTER DELETE ON public.rt_cd_items" definition
                   :test #'string-equal)
                 (search "FOR EACH ROW" definition :test #'string-equal)
                 (search "EXECUTE FUNCTION dui_delete_row_resource()"
                   definition :test #'string-equal))
        "the trigger on rt_cd_items reads ~s" definition)
      (is-true (and (not (sql-null-p body))
                 (search "delete from public.resources where id = old.id"
                   body :test #'string-equal))
        "the function body deletes the row's resources row: ~s" body))))

(test cdt-create-tables-restores-a-dropped-trigger
  "A missing trigger is repaired by the next pass. One fixture trigger
  dropped, both statements read the gap — the coverage statement shows
  that owner uncovered and every other owner covered, the second no
  longer lists it — then create-tables restores it: full coverage
  again, the owner listed once, and a delete under it clean."
  (unwind-protect
      (progn
        (is-true (cdt-covered-p "rt_cd_notes")
          "precondition: rt_cd_notes is covered")
        (is-true (cdt-all-covered-p)
          "precondition: every owner is covered")
        (cdt-ddl
          "drop trigger dui_delete_row_resource on rt_cd_notes")
        (let ((coverage (cdt-coverage))
              (namesakes (cdt-namesakes)))
          (is-false (cdr (assoc "rt_cd_notes" coverage :test #'string=))
            "the coverage statement reads the gap on rt_cd_notes")
          (is-true (every #'cdr
                      (remove "rt_cd_notes" coverage :key #'car
                        :test #'string=))
            "every other owner still reads covered")
          (is-false (assoc "rt_cd_notes" namesakes :test #'string=)
            "the second statement no longer lists it"))
        (create-tables)
        (is-true (cdt-all-covered-p)
          "full coverage after create-tables")
        (is (eql 1 (cdr (assoc "rt_cd_notes" (cdt-namesakes)
                          :test #'string=)))
          "rt_cd_notes is listed once more")
        ;; And a delete under the restored trigger is clean.
        (cdt-with-rows
          (let* ((item (cdt-insert :cd-items '(:name "cdt-item-h1")))
                 (note (cdt-insert :cd-notes '(:title "cdt-note-h1"))))
            (be-set-field-value :cd-notes note :item item "admin")
            (is (equal item (be-delete :cd-items item "admin")))
            (is-true (cdt-gone-p "rt_cd_notes" note)
              "the cascaded note is gone whole"))))
    (create-tables)))

(test cdt-create-tables-leaves-a-disabled-trigger-alone
  "The pass checks existence, nothing more: a namesake trigger someone
  disabled by hand stands, so create-tables neither rewrites nor
  re-enables it — manual changes are never silently overwritten — and
  the coverage statement keeps reading that owner uncovered, which is
  where such a trigger is meant to be caught. The trigger is enabled
  again afterwards, under unwind-protect."
  (unwind-protect
      (progn
        (is-true (cdt-covered-p "rt_cd_plans")
          "precondition: rt_cd_plans is covered")
        (cdt-ddl
          "alter table rt_cd_plans disable trigger dui_delete_row_resource")
        (is-false (cdt-covered-p "rt_cd_plans")
          "the coverage statement reads the disabled trigger uncovered")
        (is (eql 1 (cdr (assoc "rt_cd_plans" (cdt-namesakes)
                          :test #'string=)))
          "while the second statement still lists it")
        (create-tables)
        (is-false (cdt-covered-p "rt_cd_plans")
          "create-tables does not re-enable it")
        (is-false (cdt-all-covered-p)
          "so the catalog audit still reads the gap"))
    (cdt-ddl
      "alter table rt_cd_plans enable trigger dui_delete_row_resource"))
  (is-true (cdt-covered-p "rt_cd_plans")
    "restored: rt_cd_plans is covered again"))

(test cdt-heal-model-restores-the-function-and-its-triggers
  "The restore shape on a live image. With the function dropped —
  CASCADE takes every trigger that ran it — the coverage statement
  answers instead of raising: every owner uncovered, no owner missing,
  no namesake trigger left. The rows survive the drop. heal-model
  reinstalls the function and every trigger, the rows survive the heal
  too, and a delete afterwards is clean."
  (cdt-with-rows
    (let ((survivor (cdt-insert :cd-items '(:name "cdt-item-survivor"))))
      (unwind-protect
          (progn
            (is-true (cdt-function-body)
              "precondition: the function stands")
            (is-true (cdt-all-covered-p)
              "precondition: every owner is covered")
            (cdt-ddl
              (format nil "drop function if exists ~
                           public.dui_delete_row_resource() cascade"))
            (is-false (cdt-function-body) "the function is gone")
            (let ((coverage (cdt-coverage)))
              (is (= (length (cdt-owners)) (length coverage))
                "the coverage statement still lists every owner — no ~
                 error on the missing function")
              (is-true (every (lambda (entry) (null (cdr entry))) coverage)
                "every owner uncovered: ~a" coverage))
            (is (null (cdt-namesakes))
              "no namesake trigger stands: the cascade took them all")
            (is-true (cdt-stands-p "rt_cd_items" survivor)
              "the rows survive the drop")
            (heal-model)
            (is-true (cdt-function-body) "the function stands again")
            (is-true (cdt-all-covered-p)
              "heal-model covers every owner again")
            (let ((namesakes (cdt-namesakes)))
              (is (equal (cdt-sorted (cdt-owners))
                        (cdt-sorted (mapcar #'car namesakes)))
                "one namesake trigger per owner, and nowhere else")
              (is-true (every (lambda (count) (eql 1 count))
                          (mapcar #'cdr namesakes))
                "exactly one each: ~a" namesakes))
            (is-true (cdt-stands-p "rt_cd_items" survivor)
              "the rows survive the heal")
            (is (equal survivor (be-delete :cd-items survivor "admin")))
            (is-true (cdt-gone-p "rt_cd_items" survivor)
              "and a delete after the heal is clean"))
        (heal-model)))))

(test cdt-warm-create-tables-is-quiet-and-adds-nothing
  "The most-executed production path: every ordinary restart of an
  up-to-date database. A warm create-tables signals no warning, returns
  (:added nil :drift nil), and installs nothing twice — every owner
  still reads covered, with exactly one namesake trigger, nowhere else
  (the index-heal precedent)."
  (let (warned report)
    (handler-bind
        ((warning
           (lambda (w)
             (push (format nil "~a" w) warned)
             (muffle-warning))))
      (setf report (create-tables)))
    (is-false warned "warnings from create-tables: ~a" warned)
    (is (equal report '(:added nil :drift nil)))
    (let ((namesakes (cdt-namesakes)))
      (is-true (cdt-all-covered-p) "every owner still reads covered")
      (is (equal (cdt-sorted (cdt-owners))
                (cdt-sorted (mapcar #'car namesakes)))
        "the namesake triggers stand on exactly the owners")
      (is-true (every (lambda (count) (eql 1 count))
                  (mapcar #'cdr namesakes))
        "one per owner, no duplicate: ~a" namesakes))))
