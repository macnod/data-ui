(in-package :data-ui)

;; Database
(defparameter *db-host* (u:getenv "DB_HOST" :default "localhost")
  "The database host. Retrieved from environment variable DB_HOST. Defaults to
'localhost'.")
(defparameter *db-port* (u:getenv "DB_PORT" :default 5432 :type :integer)
  "The database port. Retrieved from environment variable DB_PORT. Defaults to
5432.")
(defparameter *db-name* (u:getenv "DB_NAME" :default "dataui")
  "The name of the database. Retrieved from environment variable DB_NAME.
Defaults to 'dataui'.")
(defparameter *db-user* (u:getenv "DB_USER" :default "dataui")
  "The user name for connecting to the database. Retrieved from environment
variable DB_USER. Defaults to 'dataui'.")
(defparameter *db-password* (u:getenv "DB_PASSWORD"
                              :default "dataui-password")
  "The password for connecting to the database. Retrieved from environment
variable DB_PASSWORD. Default to 'dataui-password'.")

;; admin user
(defparameter *admin-user* "admin")
(defparameter *admin-password* (u:getenv "ADMIN_PASSWORD"
                                 :default "admin-password-1234"))

;; guest user
(defparameter *guest-user* "guest")
(defparameter *guest-password* "guest-password-1234")

;; Roles
(defparameter *admin-role* "admin")
(defparameter *system-role* "system")
(defparameter *public-role* "public")
(defparameter *logged-in-role* "logged-in")

;; Tables
(defparameter *users-table* "users")
(defparameter *roles-table* "roles")
(defparameter *resources-table* "resources")

;; Database handle
(defparameter *rbac* nil)

;; This will be redefined later, in the model module. Defining here for now to
;; avoid compilation warnings
(defparameter *base-model* nil)

(defun table-exists (table)
  (when (and
          table
          (a:with-rbac (*rbac*)
            (a:rbac-query
              (list
                "select 1 from information_schema.tables where table_name = $1"
                table)
              :single)))
          t))

(defun drop-table (table)
  (when (table-exists table)
    (let ((sql (format nil "drop table if exists ~a cascade" table)))
      (a:with-rbac (*rbac*)
        (handler-bind
          ((warning (lambda (w)
                      (when (search "drop cascades" (format nil "~a" w))
                        (muffle-warning)))))
          (a:rbac-query (list sql))))
      t)))

(defun delete-row-resources (compiled-model)
  "Delete the resources owned by the rows of the row tables that
reset-tables is about to drop, in one statement executed before any
drop. The doomed set is derived from the compiled model — the drop
predicate plus an :id field targeting :resources — so base tables
and internal joiners fall out. The ids are frozen by one UNION ALL
over every doomed table: resources of rows that die by cross-table
ON DELETE CASCADE are removed too, where a sequential per-table
removal would leak them. The delete is id membership, never a name
sweep: type resources, base-table rows, and resources matching no
row are untouched. Returns the doomed table names."
  (loop with m = compiled-model
    for type-key in m by #'cddr
    for table-name = (u:tree-get m type-key :table-name)
    for is-table = (u:tree-get m type-key :table)
    for is-base = (u:tree-get m type-key :base)
    for is-settings = (equal type-key :settings)
    for id-target = (u:tree-get m type-key :fields :id :target)
    when (and is-table (or (not is-base) is-settings)
              (equal id-target :resources)
              (table-exists table-name))
    collect table-name into tables
    finally
    (when tables
      (let ((sql (format nil
                  "delete from resources where id in ~
                   (~{select id from ~a~^ union all ~})"
                  tables)))
        (a:with-rbac (*rbac*)
          (a:rbac-query (list sql)))
        (return tables)))))

(defun reset-tables (compiled-model)
  (delete-row-resources compiled-model)
  (loop with m = compiled-model
    for type-key in m by #'cddr
    for type-def in (cdr m) by #'cddr
    for table-name = (u:tree-get m type-key :table-name)
    for is-table = (u:tree-get m type-key :table)
    for is-base = (u:tree-get m type-key :base)
    for is-settings = (equal type-key :settings)
    when (and is-table (or (not is-base) is-settings))
    do (drop-table table-name)
    finally (initialize-tables)))

(defun existing-db-tables ()
  (query
    (format nil
      "select table_name from information_schema.tables ~
       where table_schema = 'public'")
    :result-type :column))

;; The three probes below are read-only catalog reads for the reload
;; path's schema evolution (add-missing-columns and the drift checks in
;; model.lisp). They carry no model policy: each returns the catalog as
;; Postgres spells it, and the policy layer decides what the rows mean.
;; All three are bound to the public schema, like existing-db-tables.

(defun db-table-columns (table)
  "Read-only catalog probe: one plist per column of TABLE in the public
schema, in ordinal order — :column-name and :data-type (strings),
:is-nullable (the string \"YES\" or \"NO\", never a Lisp boolean) and
:column-default (the default expression as Postgres stores it, or :null
for SQL NULL)."
  (query
    (format nil
      "select column_name, data_type, is_nullable, column_default ~
       from information_schema.columns ~
       where table_schema = 'public' and table_name = $1 ~
       order by ordinal_position")
    :params (list table)))

(defun db-table-indexes (table)
  "Read-only catalog probe: one plist per key column of each index on
TABLE in the public schema, in index and key order — :index-name
(string), :is-unique, :is-valid and :is-partial (t or nil), :ordinal (the
key's position, from 1) and :column-name (string; :null for an
expression key, which pg_attribute has no name for). Key columns only
(indnkeyatts): the INCLUDE columns of a covering index are left out.
Callers group the rows by :index-name."
  (query
    (format nil
      "select i.relname as index_name, ~
       ix.indisunique as is_unique, ~
       ix.indisvalid as is_valid, ~
       (ix.indpred is not null) as is_partial, ~
       k.ord as ordinal, ~
       a.attname as column_name ~
       from pg_index ix ~
       join pg_class i on i.oid = ix.indexrelid ~
       join pg_class t on t.oid = ix.indrelid ~
       join pg_namespace n on n.oid = t.relnamespace ~
       join lateral unnest(ix.indkey::int2[]) with ordinality ~
         as k(attnum, ord) on true ~
       left join pg_attribute a ~
         on a.attrelid = t.oid and a.attnum = k.attnum ~
       where n.nspname = 'public' and t.relname = $1 ~
         and k.ord <= ix.indnkeyatts ~
       order by i.relname, k.ord")
    :params (list table)))

(defun db-table-foreign-keys (table)
  "Read-only catalog probe: one plist per key column of each FOREIGN KEY
constraint on TABLE in the public schema — :constraint-name and
:column-name (strings), :target-table (the referenced table as regclass
text, which may carry a public. prefix), :delete-action (the confdeltype
code as text: \"c\" cascade, \"n\" set null, \"a\" no action, \"r\"
restrict, \"d\" set default) and :key-count (the constraint's column
count; above 1 is composite). Composite and multiple constraints stay
visible rather than collapsing: the policy layer reports them, it never
guesses."
  (query
    (format nil
      "select c.conname as constraint_name, ~
       a.attname as column_name, ~
       c.confrelid::regclass::text as target_table, ~
       c.confdeltype::text as delete_action, ~
       array_length(c.conkey, 1) as key_count ~
       from pg_constraint c ~
       join pg_class t on t.oid = c.conrelid ~
       join pg_namespace n on n.oid = t.relnamespace ~
       join lateral unnest(c.conkey) as k(attnum) on true ~
       left join pg_attribute a ~
         on a.attrelid = t.oid and a.attnum = k.attnum ~
       where n.nspname = 'public' and t.relname = $1 ~
         and c.contype = 'f' ~
       order by c.conname, k.attnum")
    :params (list table)))

(defun reset-database ()
  (loop
    with sql-tables = (format nil
                        "select table_name from information_schema.tables ~
                         where table_name like 'rt_%'")
    with tables = (query sql-tables :result-type :column)
    for table in tables
    do (drop-table table))
  (loop with sql = "truncate ~{~a~^, ~} cascade"
    and existing = (existing-db-tables)
    for table-key in *base-model* by #'cddr
    for table-def in (cdr *base-model*) by #'cddr
    for is-base = (u:tree-get *base-model* table-key :base)
    for built-in = (u:tree-get *base-model* table-key :built-in)
    for table-name = (table-name table-key built-in)
    for table-exists = (u:has existing table-name)
    when (and is-base table-exists) collect table-name into tables
    finally
    (query (format nil sql tables)))
  (a:initialize-database *rbac* *admin-password*))

(defun initialize-tables ()
  (a:initialize-database *rbac* *admin-password*))

(defun admin-user-present ()
  (When (a:get-id *rbac* *users-table* *admin-user*) t))

(defun quoted-database-name (name)
  ":private: NAME — the server's own current_database() text — as a
double-quoted SQL identifier: every embedded double quote is doubled."
  (format nil "\"~a\"" (re:regex-replace-all "\"" name "\"\"")))

(defun database-time-zone-setting ()
  ":private: The TimeZone setting the server stores for the current
database as a whole (pg_db_role_setting, no role) — the text of its
setconfig array, such as \"{TimeZone=UTC}\" — or NIL when none stands."
  (a:with-rbac (*rbac*)
    (a:rbac-query
      (list
        (format nil
          "select s.setconfig::text from pg_db_role_setting s ~
           where s.setdatabase = (select oid from pg_database ~
                                  where datname = current_database()) ~
             and s.setrole = 0"))
      :single)))

(defun database-setting-pinned-p (setting)
  ":private: T when SETTING, a pg_db_role_setting setconfig text, holds
the element TimeZone=UTC — compared as its own element, so TimeZone=UTCx
or a mention inside another setting does not pass."
  (and (stringp setting)
    (member "TimeZone=UTC"
      (u:split-n-trim (string-trim "{}" setting) :on-regex ",")
      :test #'string-equal)
    t))

(defun pin-database-time-zone ()
  ":public: Make UTC the database's clock by decision, not by the
server's default (backlog item \"Time zone\"). On one connection it runs

  ALTER DATABASE \"<current database>\" SET TIME ZONE 'UTC'
  SET TIME ZONE 'UTC'

— the first takes no TO: with one it is a syntax error (42601) — and then
verifies both: the session (SHOW TIME ZONE) and the stored database
setting (pg_db_role_setting). The database setting is what every
connection opened later inherits, the pooled ones of every request
included; the session statement covers this connection, the one
initializing tables and the first admin and guest rows. Every now(), the
UTC timestamp defaults and trigger, the retention and :last-days /
:calendar comparisons and RBAC's own last_login then read one clock.

init-database calls this once, after *rbac* stands and before any table
or user is written. A failed statement or a failed verification signals
report-e's error — startup stops rather than run on a clock left to
chance — naming the two statements, spelled as they run here, and the
ownership ALTER DATABASE requires. That ownership is the connecting
user's to hold: every start runs the ALTER again, so a statement run once
by hand as the owner does not spare the next start. This file loads
before aux.lisp, so the report goes through gmn-e, the function report-e
expands to. Returns T."
  (let* ((database-name (a:with-rbac (*rbac*)
                          (a:rbac-query
                            (list "select current_database()") :single)))
         (alter-sql (format nil "ALTER DATABASE ~a SET TIME ZONE 'UTC'"
                      (quoted-database-name database-name)))
         (session-sql "SET TIME ZONE 'UTC'"))
    (labels
        ((pin-fail (message &rest log)
           ;; report-e's expansion: aux.lisp is not loaded when this
           ;; file compiles, so the macro is unavailable here. The
           ;; text is rendered first and handed to format as an
           ;; argument, never as its control string: a database name
           ;; or an error text holding a tilde is data. The remedy is
           ;; the ownership, not a statement someone else runs once:
           ;; every start runs the ALTER again as the connecting user.
           (gmn-e "pin-database-time-zone" "~a"
             :params
             (list
               (format nil
                 "The database clock could not be pinned to UTC: ~a. ~
                  The two statements run on every start as this ~
                  connection's user, and ALTER DATABASE needs the ~
                  database's ownership: make that user the database's ~
                  owner, or a member of its owning role, then restart. ~
                  To run by hand as the owner meanwhile: ~a; ~a."
                 message alter-sql session-sql))
             :log (list* :database database-name log))))
      (destructuring-bind (session-zone database-zone)
          (handler-case
              (a:with-rbac (*rbac*)
                (a:rbac-query (list alter-sql))
                (a:rbac-query (list session-sql))
                (list (a:rbac-query (list "show time zone") :single)
                  (database-time-zone-setting)))
            (error (e)
              (pin-fail (format nil "the statement failed (~a)" e) :error e)))
        (unless (and (stringp session-zone) (string-equal session-zone "UTC"))
          (pin-fail (format nil "the session still reports time zone ~a"
                  session-zone)
            :session-zone session-zone))
        (unless (database-setting-pinned-p database-zone)
          (pin-fail (format nil "the stored database setting reads ~a"
                  database-zone)
            :database-setting database-zone))
        (pl:pinfo :in "pin-database-time-zone"
          :status "database clock pinned to UTC"
          :database database-name
          :time-zone session-zone)
        t))))

(defun init-database ()
  (pl:pinfo :in "init-database"
    :host *db-host*
    :port *db-port*
    :db-name *db-name*
    :db-user *db-user*)
  ;; Create the connection
  (setf *rbac* (make-instance 'a:rbac-pg
                 :db-host *db-host*
                 :db-port *db-port*
                 :db-name *db-name*
                 :db-user *db-user*
                 :db-password *db-password*
                 :resource-regex "^.+$"))
  (pl:pdebug :in "init-database" :status "set *rbac*"
    :rbac *rbac*)
  ;; UTC by decision (backlog item "Time zone"): the database and this
  ;; session are pinned before any table or initial user is written,
  ;; and a pin that cannot be verified stops startup here.
  (pin-database-time-zone)
  (unless (admin-user-present) (initialize-tables))
  *rbac*)

;; TODO: Dead?
(defun immutable-user-roles (user-name)
  (let ((roles (list "public" (a:exclusive-role-for user-name))))
    (unless (equal user-name *guest-user*)
      (push *logged-in-role* roles))
    (u:safe-sort roles)))

;; dcdebug: Debug-only. Remove at some point.
(defun query (sql &key params (result-type :plists))
  (a:with-rbac (*rbac*) (a:rbac-query (cons sql params) result-type)))
