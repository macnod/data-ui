(in-package :data-ui)

(def-suite backend-suite :description "Backend tests")

(in-suite backend-suite)

;; TODO: Make sure all tests clean up after themselves. No test records of any
;;       kind should remain after the tests are done.

(test placeholders
  (is (equal (placeholders (list "a" "b" "c")) '("$1" "$2" "$3")))
  (let ((count 10))
    (is (equal
          (placeholders
            (loop for a from 0 below count
              collect (format nil "~a" (code-char (+ a 97)))))
          (loop for a from 1 to count
            collect (format nil "$~d" a)))))
  (is-false (placeholders nil)))

(test aggregate-values
  (is (equal (aggregate-values :first '(1 2 3)) 1))
  (is (equal (aggregate-values :list '(1 2 3)) '(1 2 3)))
  (is (equal (aggregate-values :distinct '(1 1 1 2 2 3)) '(1 2 3)))
  (is (equal (aggregate-values :first '("abc" "def")) "abc"))
  (is (equal (aggregate-values :first '("a")) "a"))
  (is (equal (aggregate-values :distinct '("a" "b" "a")) '("a" "b")))
  (is (equal (aggregate-values :count '(1 2 3)) 3))
  (is (equal (aggregate-values :count '(1 nil 3 nil 5)) 3))
  (is (equal (aggregate-values :count '("a" "b")) 2))
  (is (equal (aggregate-values :count '(nil nil)) nil))
  (is (equal (aggregate-values :count nil) nil))
  (is (equal (aggregate-values :sum '(1 2 3)) 6))
  (is (equal (aggregate-values :sum '(10 nil 20 nil 30)) 60))
  (is (equal (aggregate-values :sum '(5)) 5))
  (is (equal (aggregate-values :sum '(nil nil)) nil))
  (is (equal (aggregate-values :sum nil) nil))
  (signals error (aggregate-values :unknown '(1 2 3))))

(test field-values-for-id
  (let* ((id (a:get-id *rbac* "users" "admin"))
          (query (list "
select
  users.id            users_id,
  users.created_at    users_created_at,
  users.updated_at    users_updated_at,
  users.user_name     users_user_name,
  users.password_hash users_password_hash,
  users.email         users_email,
  roles.id            roles_id,
  roles.created_at    roles_created_at,
  roles.updated_at    roles_updated_at,
  roles.role_name     roles_role_name
from users
  join role_users on users.id = role_users.user_id
  join roles on role_users.role_id = roles.id
where
  users.id = $1
order by
  roles.role_name
"
                   id))
          (view-result (a:with-rbac (*rbac*) (a:rbac-query query))))
    (is (field-values-for-id
          view-result :users-id id :roles-role-name :first)
      "admin")))

(test view-result-values
  (let* ((id (a:get-id *rbac* "users" "admin"))
          (query (list "
select
  users.id            users_id,
  users.created_at    users_created_at,
  users.updated_at    users_updated_at,
  users.user_name     users_user_name,
  users.password_hash users_password_hash,
  users.email         users_email,
  roles.id            roles_id,
  roles.created_at    roles_created_at,
  roles.updated_at    roles_updated_at,
  roles.role_name     roles_role_name
from users
  join role_users on users.id = role_users.user_id
  join roles on role_users.role_id = roles.id
where
  users.id = $1
"
                   id))
          (view-result (a:with-rbac (*rbac*) (a:rbac-query query)))
          (field-keys (form-field-keys :users :list-form))
          (result (car (view-result-values :users field-keys view-result)))
          (roles (getf result :roles)))
    (is (equal (getf result :id) id))
    (is (equal (getf result :name) "admin"))
    (is (equal (getf result :email) "no-email"))
    (is (>= (length roles) 6))
    (is (member "admin" roles :test 'equal))
    (is (member "logged-in" roles :test 'equal))
    (is (member "public" roles :test 'equal))))

(test view-result-ids
  (loop for id in (query "select id from rt_todos" :result-type :column)
    for resource-name = (id-to-resource-name id)
    do (a:remove-resource *rbac* resource-name))
  (loop for id in (query "select id from rt_tags" :result-type :column)
    for resource-name = (id-to-resource-name id)
    do (a:remove-resource *rbac* resource-name))
  (let* ((tag-names (loop for tag from 1 to 5
                      for tag-name = (format nil "~r" tag)
                      collect tag-name))
          (tag-ids (loop for tag-name in tag-names
                     collect (be-insert :tags `(:name ,tag-name) "admin")))
          (todo-ids (loop for todo from 10 to 15
                      for todo-name = (format nil "~r" todo)
                      for tags = (u:choose-some tag-names (+ 1 (mod todo 3)))
                      collect
                      (be-insert :todos
                        `(:name ,todo-name :tags ,tags)
                        "admin")))
          (tag-keys (form-field-keys :tags :list-form))
          (todo-keys (form-field-keys :todos :list-form))
          (tags-sql (u:tree-get *compiled-model* :tags :views :main :sql))
          (todos-sql (u:tree-get *compiled-model* :todos :views :main :sql))
          (tag-vr (a:with-rbac (*rbac*) (a:rbac-query (list tags-sql))))
          (todo-vr (a:with-rbac (*rbac*) (a:rbac-query (list todos-sql))))
          (tag-vr-ids (view-result-ids :tags tag-keys tag-vr))
          (todo-vr-ids (view-result-ids :todos todo-keys todo-vr)))
    (is (equal (sort tag-ids #'string<) (sort tag-vr-ids #'string<)))
    (is (equal (sort todo-ids #'string<) (sort todo-vr-ids #'string<)))
    ;; Clean up
    (loop for tag-id in tag-ids do
      (is-true (uuid-p (be-delete :tags tag-id "admin"))))
    (loop for todo-id in todo-ids do
      (is-true (uuid-p (be-delete :todos todo-id "admin"))))))

(test next-param-index
  (is (= (next-param-index
           "select * from users where id = $1 and name = $2")
        3))
  (is (= (next-param-index
           "select * from users where id = $1 and name = $2 and email = $5")
           6))
  (is (= (next-param-index "") 1))
  (is (= (next-param-index "select * from users") 1))
  (is (= (next-param-index "select * from users where id = $10") 11)))

(test add-where-clause
  (is (equal
        (add-where-clause
          "
select users.user_name users_user_name from users"
          '((:users :name :eq "admin"))
          "admin")
        (list "
select users.user_name users_user_name from users
where
  users.user_name = $1
"
          "admin"))))

(test add-ids-clause
  "One bind parameter, however many ids: the ids go in as one
PostgreSQL array literal."
  (let* ((ids (list "00000000-0000-4000-8000-000000000001"
                    "00000000-0000-4000-8000-000000000002"
                    "00000000-0000-4000-8000-000000000003"))
         (result (add-ids-clause
                   :users
                   "
select users.user_name users_user_name from users"
                   ids)))
    (is (equal
          (car result)
          "
select users.user_name users_user_name from users
where users.id = any($1::uuid[])"))
    (is (= 1 (length (cdr result))))
    (is (equal
          (list (format nil "{~{~a~^,~}}" ids))
          (cdr result)))))

(test add-ids-clause-single-id
  "A page of one id is still one parameter."
  (let ((result (add-ids-clause :users "select users.id from users"
                  (list "00000000-0000-4000-8000-00000000000a"))))
    (is (search "= any($1::uuid[])" (car result) :test #'char-equal))
    (is (equal (list "{00000000-0000-4000-8000-00000000000a}")
              (cdr result)))))

(test form-field-keys-1
  (is (equal
        (u:safe-sort (form-field-keys :users :list-form))
        (u:safe-sort '(:id :created-at :updated-at :name :email :roles))))
  (is (equal
        (u:safe-sort (form-field-keys :users :update-form))
        (u:safe-sort
          '(:id :created-at :updated-at :name :password :email :roles)))))

(test alias-keys-1
  (is (equal
        (u:safe-sort
          (alias-keys :users (form-field-keys :users :list-form)))
        (u:safe-sort
          '(:users-id :users-created-at :users-updated-at
             :users-user-name :users-email :roles-role-name))))
  (is (equal
        (u:safe-sort
          (alias-keys :users (form-field-keys :users :update-form)))
        (u:safe-sort '(:users-id :users-created-at :users-updated-at
                        :users-user-name :users-password-hash :users-email
                        :roles-role-name))))
  (is (equal
        (u:safe-sort
          (alias-keys :todos (form-field-keys :todos :list-form)))
        (u:safe-sort
          '(:rt-todos-id :rt-todos-created-at :rt-todos-updated-at
             :rt-todos-todo-name :rt-todos-todo-points
             :rt-todos-todo-done
             :rt-todos-todo-test-action-status
             :rt-todos-todo-test-async-action-status
             :rt-todos-todo-test-error-action-status
             :rt-tags-tag-name)))))

(test aggregations
  (is (equal
        (aggregations :todos (form-field-keys :todos :list-form))
        (list :first :first :first :first :first :first :distinct
              :first :first :first))))

(test resource-id-keys
  (is (equal (resource-id-keys :todos) '(:id :todo-id)))
  (is (equal (resource-id-keys :users) '(:id :user-id))))

(test local-fields
  (is (equal (local-fields :todos)
             '(:name :points :done
               :test-action-status
               :test-async-action-status
               :test-error-action-status)))
  (is (equal (local-fields :users) '(:name :password :email))))

(test make-resource-name
  (let ((resource-name (make-resource-name :todos '(:name "Buy milk"))))
    (is-true (and
               (u:starts-with resource-name "todos:name:Buy-milk:")
               (uuid-p (fourth (re:split ":" resource-name))))))
  (let ((resource-name (make-resource-name
                         :todos '(:name "Buy milk" :points 10))))
    (is-true (and
               (u:starts-with resource-name "todos:name:Buy-milk:")
               (uuid-p (fourth (re:split ":" resource-name))))))
  (let ((resource-name (make-resource-name
                         :todos '(:points 10 :name "Buy milk"))))
    (is-true (and
               (u:starts-with resource-name "todos:name:Buy-milk:")
               (uuid-p (fourth (re:split ":" resource-name))))))
  (let ((resource-name (make-resource-name :todos '(:points 10))))
    (is-true (and
               (u:starts-with resource-name "todos:points:10:")
               (uuid-p (fourth (re:split ":" resource-name))))))
  (signals validation-error (make-resource-name :users '(:name "user-1")))
  (signals validation-error (make-resource-name :todos '(:xxxx "xxxx"))))

(test find-resource-name
  (let ((name "todo-1"))
    (be-delete :todos `((:todos :name :eq ,name)) "admin")
    (let ((id (be-insert :todos `(:name ,name) "admin")))
      (is (equal
            (id-to-resource-name id)
            (find-resource-name :todos `((:todos :name :eq ,name)))))
      (is-true (uuid-p (be-delete :todos id "admin"))))))

;; Credit: grok-4.20-0309-reasoning
(test insert-main-query
  ;; Happy path - uses compiled :insert-sql :main, supplies UUID for :id,
  ;; collects data values for subsequent keys (skipping :id)
  (let* ((type-key :tags)
         (insert (u:tree-get *compiled-model* type-key :insert-sql))
         (uuid "123e4567-e89b-12d3-a456-426614174000")
         (data '(:name "Test Tag"))
         (result (insert-main-query type-key insert uuid data "admin"))
         (main-qt (getf insert :main)))
    (is (and (consp result) (= 3 (length result))))
    (is (equal (first result) (first main-qt)))
    (is (equal (second result) uuid))
    (is (equal (third result) (getf data :name))))

  (let* ((type-key :todos)
         (insert (u:tree-get *compiled-model* type-key :insert-sql))
         (uuid "123e4567-e89b-12d3-a456-426614174000")
         (data '(:name "Test Todo"))
         (result (insert-main-query type-key insert uuid data "admin"))
         (main-qt (getf insert :main)))
    (is (and (consp result) (= 8 (length result))))
    (is (equal (first result) (first main-qt)))
    (is (equal (second result) uuid))
    (is (equal (third result) (getf data :name))))

  ;; Validation error paths (insert-main-query calls valid-insert, valid-uuid,
  ;; valid-data)
  (signals error (insert-main-query :nonexistent-type '(:main t) "bad-uuid"
                   '(:name "x") "admin"))
  (let ((insert (u:tree-get *compiled-model* :tags :insert-sql))
        (uuid "123e4567-e89b-12d3-a456-426614174000"))
    (signals error (insert-main-query :tags nil uuid '(:name "foo") "admin"))
    (signals error (insert-main-query :tags insert "invalid-uuid-string"
                     '(:name "foo") "admin"))
    (signals error (insert-main-query :tags insert uuid
                     '(:unknown-field "value") "admin"))))

;; Credit: grok-4.20-0309-reasoning
(test id-from-filters
  (is-false (id-from-filters nil))
  (is-false (id-from-filters '((:users :name :eq "foo"))))
  (is (equal "123" (id-from-filters '((:users :id :eq "123")))))
  (is (equal "abc" (id-from-filters '((:users :name :eq "foo")
                                      (:todos :id :eq "abc")))))
  (is-false (id-from-filters '((:users :id :like "%123%")))))

;; Credit: grok-4.20-0309-reasoning
(test id-from-filters-and-data
  ;; Filters is string
  (is (equal "abc123" (id-from-filters-and-data :users "abc123")))
  ;; Data has :id
  (is (equal
        "def456"
        (id-from-filters-and-data
          :users '((:users :name :eq "foo")) '(:id "def456" :name "bar"))))
  ;; Uses id-from-filters
  (is (equal
        "ghi789"
        (id-from-filters-and-data :users '((:users :id :eq "ghi789")))))
  ;; No id in data or filters, does lookup (uses existing test data like admin
  ;; user)
  (let ((admin-id (a:get-id *rbac* "users" "admin")))
    (is (equal
          admin-id
          (id-from-filters-and-data :users '((:users :name :eq "admin")))))
    ;; Returns nil when no match
    (is-false (id-from-filters-and-data
                :users '((:users :name :eq "nonexistent-user"))))))

(test update-roles
  (let ((test-todo-name "test-roles-todo")
        (test-tag-name "test-update-roles-tag"))
    ;; Cleanup from any previous partial test run
    (be-delete :todos `((:todos :name :eq ,test-todo-name)) "admin")
    (be-delete :tags `((:tags :name :eq ,test-tag-name)) "admin")
    ;; Test with a new :todos record
    (let* ((data `(:name ,test-todo-name))
            (filters `((:todos :name :eq ,test-todo-name)))
            (todo-id (be-insert :todos data "admin"))
            (resource-name (find-resource-name :todos filters))
            (initial-roles (a:list-resource-role-names *rbac* resource-name)))
      (is-true (u:has initial-roles "admin"))
      ;; Update to add roles (forces admin)
      (let ((resource-name-1 (update-roles :todos todo-id "admin"
                               '("public" "logged-in"))))
        (is (equal resource-name resource-name-1)))
      (let ((roles (a:list-resource-role-names *rbac* resource-name)))
        (is (equal (u:safe-sort roles)
              '("admin" "admin:exclusive" "logged-in" "public"))))
      ;; Update to remove all but admin
      (let ((resource-name-2 (update-roles :todos todo-id "admin" '("admin"))))
        (is (equal resource-name resource-name-2)))
      (let ((roles (a:list-resource-role-names *rbac* resource-name)))
        (is (equal '("admin" "admin:exclusive") roles)))
      (is-true (uuid-p (be-delete :todos todo-id "admin"))))
    ;; Test adding roles to a new :tags record
    (let* ((tag-id (be-insert :tags `(:name ,test-tag-name) "admin"))
            (filters `((:tags :name :eq ,test-tag-name)))
            (resource-name (find-resource-name :tags filters)))
      (let ((resource-name-1 (update-roles :tags tag-id "admin" '("admin" "public"))))
        (is (equal resource-name resource-name-1)))
      (let ((roles (a:list-resource-role-names *rbac* resource-name)))
        (is (equal '("admin" "admin:exclusive" "public") (u:safe-sort roles))))
      (is-true (uuid-p (be-delete :tags tag-id "admin"))))))

(test list-ids
  ;; Empty values list returns NIL/falsey
  (is-false (list-ids :todos :name nil))
  (is (null (list-ids :todos :name '())))
  ;; Cleanup
  (be-delete :todos '((:todos :name :eq "ten")) "admin")
  (be-delete :todos '((:todos :name :eq "twelve")) "admin")
  (be-delete :todos '((:todos :name :eq "fifteen")) "admin")
  (be-delete :tags '((:tags :name :eq "one")) "admin")
  (be-delete :tags '((:tags :name :eq "four")) "admin")
  ;; Insert todos and tags
  (be-insert :todos '(:name "ten") "admin")
  (be-insert :todos '(:name "twelve") "admin")
  (be-insert :todos '(:name "fifteen") "admin")
  (be-insert :tags '(:name "one") "admin")
  (be-insert :tags '(:name "four") "admin")
  ;; Returns list of UUID strings for matching names (uses existing test data)
  (let ((todo-ids (list-ids :todos :name '("ten" "twelve" "fifteen"))))
    (is (= 3 (length todo-ids)))
    (is (every #'stringp todo-ids))
    (let ((tag-ids (list-ids :tags :name '("one" "four"))))
      (is (= 2 (length tag-ids)))
      (is (every #'stringp tag-ids))
      ;; Validation errors
      (signals error (list-ids :nonexistent-type :name '("x")))
      (signals error (list-ids :todos :unknown-field '("x")))
      (signals error (list-ids :todos :name "not-a-list"))
      ;; Cleanup
      (loop for todo-id in todo-ids do
        (is-true (uuid-p (be-delete :todos todo-id "admin"))))
      (loop for tag-id in tag-ids do
        (is-true (uuid-p (be-delete :tags tag-id "admin")))))))

(test id-to-resource-name
  ;; Cleanup
  (be-delete :todos '((:todos :name :eq "ten")) "admin")
  (be-delete :tags '((:tags :name :eq "one")) "admin")
  ;; Create resources
  (be-insert :todos '(:name "ten") "admin")
  (be-insert :tags '(:name "one") "admin")
  ;; Returns resource name string for valid ID (uses existing test data)
  (let* ((todo-id (car (list-ids :todos :name '("ten"))))
         (tag-id (car (list-ids :tags :name '("one"))))
         (todo-rn (id-to-resource-name todo-id))
         (tag-rn (id-to-resource-name tag-id)))
    (is (stringp todo-rn))
    (is (search "todos:name:ten:" todo-rn))
    (is (stringp tag-rn))
    (is (search "tags:name:one:" tag-rn)))
  ;; Returns NIL for non-existent ID
  (is-false (id-to-resource-name "00000000-0000-0000-0000-000000000000"))
  ;; Validation (expects valid UUID or queries safely)
  (is-false (id-to-resource-name nil))
  ;; Cleanup
  (is-true (uuid-p (be-delete :todos '((:todos :name :eq "ten")) "admin")))
  (is-true (uuid-p (be-delete :tags '((:tags :name :eq "one")) "admin"))))

(test eformat
  ;; Single newlines collapse to spaces (paragraph flow)
  (is (equal "Hello world. This is a test."
             (eformat "Hello world.
This is a test.")))
  ;; Double newlines preserve paragraph breaks
  (is (equal "Paragraph one.

Paragraph two."
             (eformat "Paragraph one.

Paragraph two.")))
  ;; Indented lines (bullets, lists, poems) are preserved
  (is (equal "Here's a poem:

  - She drew a circle
  - That shut me out
  - Heretic rebel
  - A thing to flout

Do you like it?"
             (eformat "
Here's a poem:

  - She drew a circle
  - That shut me out
  - Heretic rebel
  - A thing to flout

Do you like it?
")))
  ;; Numbers, letters, other whitespace-prefixed lines preserved
  (is (equal "Steps:
  1. First
  2. Second

Notes:
  a. Alpha
  b. Beta"
             (eformat "Steps:
  1. First
  2. Second

Notes:
  a. Alpha
  b. Beta")))
  ;; Trimming of leading/trailing whitespace and newlines
  (is (equal "Trimmed text."
             (eformat "

  Trimmed text.


")))
  ;; Formatting with params (like FORMAT)
  (is (equal "Value: 42 and string: hello"
             (eformat "Value: ~a and string: ~a" 42 "hello")))
  ;; Edge cases
  (is (equal "" (eformat "")))
  (is (equal "" (eformat "


")))
  (is (equal "Single line." (eformat "Single line."))))

(test validation-error
  (signals validation-error (signal-validation-error "Test error."))
  (handler-case
      (signal-validation-error "Invalid ~s for ~s." :foo :bar)
    (validation-error (e)
      (is (equal "Invalid :FOO for :BAR." (princ-to-string e)))
      (is (eq 'validatioN (context e))))))

(test valid-filter
  ;; Valid filter (no error)
  (is (null (valid-filter '(:todos :name :eq "test"))))
  ;; Required but missing
  (signals validation-error (valid-filter nil :required t))
  ;; Not a list
  (signals validation-error (valid-filter "not-a-list"))
  ;; Wrong number of elements
  (signals validation-error (valid-filter '(:todos :name :eq)))
  ;; Invalid type key
  (signals validation-error (valid-filter '(:invalid-type :name :eq "test")))
  ;; Invalid field key
  (signals validation-error (valid-filter '(:todos :invalid-field :eq "test")))
  ;; Invalid operator
  (signals validation-error (valid-filter '(:todos :name :invalid-op "test")))
  ;; Invalid value type
  (signals validation-error (valid-filter '(:todos :name :eq 123)))
  ;; :in accepts a non-empty list of the field's atom type
  (is (null (valid-filter '(:todos :name :in ("a" "b")))))
  ;; :in with an empty list rejects (in () is invalid SQL)
  (signals validation-error (valid-filter '(:todos :name :in ())))
  ;; :has-all accepts the M2M list field (todos :tags carries
  ;; :join-table :todo-tags in the test-model fixture)
  (is (null (valid-filter '(:todos :tags :has-all ("a" "b")))))
  ;; :has-all on a non-M2M field rejects (no :join-table)
  (signals validation-error (valid-filter '(:todos :name :has-all ("a"))))
  ;; :has-all with an empty list rejects (same shape as :in)
  (signals validation-error (valid-filter '(:todos :tags :has-all ()))))

(test valid-filters
  ;; Valid filters list (no error)
  (is (null (valid-filters '((:todos :name :eq "test")
                             (:tags :name :eq "tag1")))))
  ;; Required but NIL/empty
  (signals validation-error (valid-filters nil :required t))
  (signals validation-error (valid-filters '() :required t))
  ;; Invalid filter inside list
  (signals validation-error (valid-filters '((:todos :name :eq "ok")
                                             "invalid-filter"))))

(test valid-type-key
  (is (null (valid-type-key :todos)))
  (signals validation-error (valid-type-key :invalid-type))
  (signals validation-error (valid-type-key nil))
  (signals validation-error (valid-type-key "string")))

(test valid-field-key
  (is (null (valid-field-key :todos :name)))
  (signals validation-error (valid-field-key :todos :invalid-field))
  (signals validation-error (valid-field-key :invalid-type :name))
  (signals validation-error (valid-field-key nil :name)))

(test valid-data
  ;; Valid data for :todos
  (is (null (valid-data :todos '(:name "Test Todo" :tags ("one" "two")))))
  ;; Invalid type-key
  (signals validation-error (valid-data :invalid-type '(:name "x")))
  ;; Invalid field
  (signals validation-error (valid-data :todos '(:invalid-field "x")))
  ;; Wrong value type
  (signals validation-error (valid-data :todos '(:name 123)))
  ;; Invalid UUID for :id
  (signals validation-error (valid-data :todos '(:id "not-uuid")))
  ;; Join table must be list of atomic values
  (signals validation-error (valid-data :todos '(:tags '(1 (2 3))))))

(test valid-uuid
  (is (null (valid-uuid "123e4567-e89b-12d3-a456-426614174000")))
  (signals validation-error (valid-uuid "not-uuid"))
  (signals validation-error (valid-uuid nil))
  (signals validation-error (valid-uuid 123)))

(test valid-insert
  (let ((insert (u:tree-get *compiled-model* :todos :insert-sql)))
    (is (null (valid-insert insert))))
  (signals validation-error (valid-insert nil))
  (signals validation-error (valid-insert '(:not-main t))))

(test valid-roles
  (is (null (valid-roles '("admin" "public"))))
  (is (null (valid-roles nil)))
  (signals validation-error (valid-roles '("abc def")))
  (signals validation-error (valid-roles '("ADMIN" "PUBLIC")))
  (signals validation-error (valid-roles '("Admin" "Public")))
  (signals validation-error (valid-roles '("!@#$%%%^" ")(*)*)SDF"))))

(test valid-existing-roles
  (is (null (valid-existing-roles '("admin"))))
  (signals validation-error (valid-existing-roles '("nonexistent-role"))))

(test valid-values-list
  (is (null (valid-values-list '("a" "b"))))
  (is (null (valid-values-list nil)))
  (signals validation-error (valid-values-list "not-list"))
  (signals validation-error (valid-values-list '(1 (2 3)))))

(test id-key
  (is (eq :todo-id (id-key :todos)))
  (is (eq :user-id (id-key :users)))
  (is (eq :tag-id (id-key :tags)))
  (is (eq :role-id (id-key :roles)))
  ;; Edge cases
  (signals validation-error (id-key nil))
  (signals validation-error (id-key :foo)))

(test be-id
  (let ((test-todo-name "test-be-id-todo")
         (test-tag-name "test-be-id-tag"))
    ;; Cleanup any previous test data
    (be-delete :todos `((:todos :name :eq ,test-todo-name)) "admin")
    (be-delete :tags `((:tags :name :eq ,test-tag-name)) "admin")
    ;; Create test records
    (let ((tag-id (be-insert :tags `(:name ,test-tag-name) "admin"))
           (todo-id (be-insert :todos `(:name ,test-todo-name) "admin")))
      ;; By string UUID
      (is (equal todo-id (be-id :todos todo-id "admin")))
      (is (equal tag-id (be-id :tags tag-id "admin")))
      ;; By filter on unique field
      (is (equal todo-id (be-id :todos
                           `((:todos :name :eq ,test-todo-name))
                           "admin")))
      (is (equal tag-id (be-id :tags
                          `((:tags :name :eq ,test-tag-name))
                          "admin")))
      ;; No match returns NIL
      (is-false (be-id :todos '((:todos :name :eq "nonexistent-todo")) "admin"))
      ;; Cleanup
      (is-true (uuid-p (be-delete :todos todo-id "admin")))
      (is-true (uuid-p (be-delete :tags tag-id "admin")))))
  ;; Invalid inputs
  (signals error (be-id :invalid-type '((:users :name :eq "x")) "admin"))
  (signals error (be-id :users "not-uuid-string" "admin")))

(test be-value-id
  (let ((test-tag-name "test-be-value-id-tag"))
    (be-delete :tags `((:tags :name :eq ,test-tag-name)) "admin")
    (let ((tag-id (be-insert :tags `(:name ,test-tag-name) "admin")))
      ;; Basic lookup by value
      (is (equal tag-id (be-value-id :tags :name test-tag-name "admin")))
      ;; No match
      (is-false (be-value-id :tags :name "nonexistent-tag" "admin"))
      ;; Cleanup
      (is-true (uuid-p (be-delete :tags tag-id "admin"))))))

(test be-rec
  (let ((test-todo-name "test-be-rec-todo")
        (test-tag-name "test-be-rec-tag"))
    ;; Cleanup
    (be-delete :todos `((:todos :name :eq ,test-todo-name)) "admin")
    (be-delete :tags `((:tags :name :eq ,test-tag-name)) "admin")
    (let* ((tag-id (be-insert :tags `(:name ,test-tag-name) "admin"))
           (todo-id (be-insert :todos
                      `(:name ,test-todo-name :tags (,test-tag-name))
                      "admin")))
      ;; Default :update-form
      (let ((item (getf (be-rec todo-id "admin" :type-key :todos) :record)))
        (is (equal todo-id (getf item :id)))
        (is (equal test-todo-name (getf item :name)))
        (is (member test-tag-name (getf item :tags) :test #'equal)))
      ;; :list-form
      (let ((item (getf
                    (be-rec todo-id "admin" :form :list-form :type-key :todos)
                    :record)))
        (is (equal todo-id (getf item :id)))
        (is (equal test-todo-name (getf item :name))))
      ;; No :type-key
      (is (equal
            (u:tree-get (be-rec todo-id "admin") :record :name)
            test-todo-name))
      ;; Cleanup
      (is-true (uuid-p (be-delete :todos todo-id "admin")))
      (is-true (uuid-p (be-delete :tags tag-id "admin"))))))

(test be-rec-includes-roles
  "rec (used by /api/item) includes :roles on the :update-form record
  — the roles the edit/view forms seed their checkbox-list from. The
  :list-form record carries no synthetic :roles (list views show no
  Roles column; list records have none either)."
  (let ((test-todo-name "rec-roles-test"))
    ;; Cleanup
    (be-delete :todos `((:todos :name :eq ,test-todo-name)) "admin")
    (let* ((todo-id (be-insert :todos
                     `(:name ,test-todo-name)
                     "admin"
                     :roles '("public" "logged-in"))))
      ;; rec with :update-form (the form the edit form uses)
      (let ((record (getf (be-rec todo-id "admin" :type-key :todos)
                          :record)))
        (is-true (getf record :roles)
          "rec must include a :roles key in the record")
        (is-true (member "public" (getf record :roles) :test 'equal)
          "rec record must include the 'public' role")
        (is-true (member "logged-in" (getf record :roles) :test 'equal)
          "rec record must include the 'logged-in' role"))
      ;; rec with :list-form carries no synthetic :roles
      (let ((record (getf (be-rec todo-id "admin"
                           :form :list-form :type-key :todos)
                          :record)))
        (is-false (getf record :roles)
          "rec :list-form record must not include a synthetic :roles"))
      ;; Cleanup
      (is-true (uuid-p (be-delete :todos todo-id "admin"))))))

(test be-val
  (let ((todo-name "test-be-val-todo")
         (tag-names '("test-be-val-tag-1" "test-be-val-tag-2")))
    ;; Cleanup
    (be-delete :todos `((:todos :name :eq ,todo-name)) "admin")
    (loop for name in tag-names
      do (be-delete :tags `((:tags :name :eq ,name)) "admin"))
    ;; Insert test records
    (let* ((tag-ids (loop for name in tag-names collect
                      (be-insert :tags `(:name ,name) "admin")))
            (todo-id (be-insert :todos
                       `(:name ,todo-name :tags ,tag-names) "admin")))
      ;; Tag name lookup
      (is (equal (car tag-names)
            (be-val (car tag-ids) :name "admin" :type-key :tags)))
      ;; Tag name lookup with no :type-key
      (is (equal (cadr tag-names) (be-val (cadr tag-ids) :name "admin")))
      ;; Todo name lookup
      (is (equal todo-name (be-val todo-id :name "admin" :type-key :todos)))
      ;; Todo tags lookup
      (is (equal
            (u:safe-sort tag-names)
            (sort (be-val todo-id :tags "admin") #'string<))))
    ;; Cleanup
    (is-true (uuid-p (be-delete :todos
                       `((:todos :name :eq ,todo-name))
                       "admin")))
    (loop for name in tag-names do
      (is-true (uuid-p (be-delete :tags `((:tags :name :eq ,name)) "admin"))))))

(test be-list
  (let ((todo-1-name "todo-1")
         (todo-2-name "todo-2")
         (todo-3-name "todo-3")
         (tag-1-name "tag-1")
         (tag-2-name "tag-2")
         (role "role-1")
         (user "user-1"))
    ;; Clean up any previous test data. This data shouldn't exist in the first
    ;; place, but if a previous test run failed partway...
    (loop with todo-ids = (getf
                            (be-list-column :todos :name "admin"
                              :filters '((:todos :name :like "todo-%")))
                            :records)
      for id in todo-ids do (be-delete :todos id "admin"))
    (be-delete :tags `((:tags :name :eq ,tag-1-name)) "admin")
    (be-delete :tags `((:tags :name :eq ,tag-2-name)) "admin")
    (be-delete :users `((:users :name :eq ,user)) "admin")
    ;; Add new role and user for this test
    (unless (a:get-id *rbac* "roles" role)
      (a:add-role *rbac* role :permissions '("read" "create")))
    (unless (a:get-id *rbac* "users" user)
      (a:add-user *rbac* user "no-email" "password-1" :roles (list role)))
    ;; Insert some tags and todos
    (let ((tag-1-id (be-insert :tags `(:name ,tag-1-name)
                      "admin" :roles (list role)))
           (tag-2-id (be-insert :tags `(:name ,tag-2-name)
                       "admin" :roles (list role)))
           (todo-1-id (be-insert :todos
                        `(:name ,todo-1-name
                           :tags (,tag-1-name ,tag-2-name))
                        "admin"
                        :roles '("admin")))
           (todo-2-id nil)
           (todo-3-id nil))
      ;; :todos does not yet have the "role-1" role; insert should fail
      (signals validation-error
        (be-insert :todos `(:name ,todo-2-name :tags (,tag-1-name ,tag-2-name))
          user :roles (list role)))
      (be-add-type-roles :todos "admin" role)
      (be-add-type-roles :tags "admin" role)
      ;; :todos now has the "role-1" role; insert should work
      (setf todo-2-id
        (be-insert :todos `(:name ,todo-2-name :tags (,tag-1-name ,tag-2-name))
          user :roles (list role)))
      (setf todo-3-id
        (be-insert :todos `(:name ,todo-3-name :tags (,tag-1-name ,tag-2-name))
          user :roles (list role)))
      ;; Admin sees all todos
      (let ((todo-ids (mapcar
                        (lambda (i) (getf i :id))
                        (getf (be-list :todos "admin") :records))))
        (is-true (member todo-1-id todo-ids :test #'equal))
        (is-true (member todo-2-id todo-ids :test #'equal))
        (is-true (member todo-3-id todo-ids :test #'equal)))
      ;; be-list-user sees the todos with the "role-1" role only
      (let ((todo-ids (mapcar
                        (lambda (i) (getf i :id))
                        (getf (be-list :todos user) :records))))
        (is-false (member todo-1-id todo-ids :test #'equal))
        (is-true (member todo-2-id todo-ids :test #'equal))
        (is-true (member todo-3-id todo-ids :test #'equal)))
      ;; Admin request with name filter should return only one todo
      (let ((todos (getf
                     (be-list :todos "admin"
                       :filters `((:todos :name :eq ,todo-1-name)))
                     :records)))
        (is (= 1 (length todos)))
        (is (equal todo-1-id (getf (car todos) :id))))
      ;; be-list-user request with name filter (for todos without role-1),
      ;; should return no todos
      (is-true (zerop
                 (length
                   (getf (be-list :todos user
                           :filters `((:todos :name :eq ,todo-1-name)))
                     :records))))
      ;; be-list-user request with like name filter that matches all three
      ;; todos should return only the two role-1 todos
      (let ((todos (getf
                     (be-list :todos user
                       :filters '((:todos :name :like "todo-%")))
                     :records)))
        (is (= 2 (length todos)))
        (is (member todo-2-id (mapcar (lambda (x) (getf x :id)) todos)
              :test #'equal))
        (is (member todo-3-id (mapcar (lambda (x) (getf x :id)) todos)
              :test #'equal)))
      ;; Cleanup
      (is-true (uuid-p (be-delete :todos todo-1-id "admin")))
      (is-true (uuid-p (be-delete :todos todo-2-id "admin")))
      (is-true (uuid-p (be-delete :todos todo-3-id "admin")))
      (is-true (uuid-p (be-delete :tags tag-1-id "admin")))
      (is-true (uuid-p (be-delete :tags tag-2-id "admin")))
      (a:remove-user *rbac* user)
      (a:remove-role *rbac* role))))

(test be-insert-todo
  (let ((test-todo-name "test-be-insert-todo")
        (test-tag-name "test-be-insert-tag"))
    ;; Cleanup
    (be-delete :todos `((:todos :name :eq ,test-todo-name)) "admin")
    (be-delete :tags `((:tags :name :eq ,test-tag-name)) "admin")
    (when (a:get-id *rbac* "users" "todo-user-1")
      (a:remove-user *rbac* "todo-user-1"))
    (when (a:get-id *rbac* "roles" "todo-creator")
      (a:remove-role *rbac* "todo-creator"))
    ;; Basic insert without roles/tags
    (let ((todo-id (be-insert :todos `(:name ,test-todo-name) "admin")))
      (is (uuid-p todo-id))
      (let ((item (getf (be-rec todo-id "admin" :type-key :todos) :record)))
        (is (equal todo-id (getf item :id)))
        (is (equal test-todo-name (getf item :name))))
      (is-true (uuid-p (be-delete :todos todo-id "admin"))))
    ;; Insert with tags and roles
    (let ((tag-id (be-insert :tags `(:name ,test-tag-name) "admin"))
          (todo-id (be-insert
                     :todos `(:name ,test-todo-name :tags (,test-tag-name))
                     "admin"
                     :roles '("public"))))
      (is (uuid-p todo-id))
      (let ((item (getf (be-rec todo-id "admin" :type-key :todos) :record)))
        (is (equal test-todo-name (getf item :name)))
        (is (member test-tag-name (getf item :tags) :test #'equal)))
      (is-true (uuid-p (be-delete :todos todo-id "admin")))
      (is-true (uuid-p (be-delete :tags tag-id "admin"))))
    ;; Validation errors
    (signals validation-error (be-insert :invalid-type '(:name "x") "admin"))
    (signals validation-error (be-insert :todos '(:invalid-field "x") "admin"))
    (signals validation-error (be-insert :todos '(:name "x")
                                "admin"
                                :roles '("invalid-role")))
    (signals validation-error (be-insert :todos '(:name "x")
                                "unknown-user"
                                :roles '("admin")))
    (signals validation-error
      (be-insert :todos '(:name "test-insert-todo-guest") "guest"))
    ;; Add a new role 'todo-creator' with 'create' permission, add a user with
    ;; that new role, then add a :todos record with that user to test that the
    ;; new role is properly recognized by the backend permissions check.
    (a:add-role *rbac* "todo-creator"
      :permissions '("create" "read" "update" "delete"))
    (a:add-user *rbac* "todo-user-1" "no-email" "password-1"
      :roles '("todo-creator"))
    (be-add-type-roles :todos "admin" "todo-creator")
    (is (uuid-p (be-insert :todos
                  '(:name "test-todo-creator")
                  "todo-user-1")))
    ;; Clean
    (is-true (uuid-p (be-delete :todos
                       '((:todos :name :eq "test-todo-creator"))
                       "admin")))
    (a:remove-user *rbac* "todo-user-1")
    (a:remove-role *rbac* "todo-creator")))

(test be-insert-setting
  (let* ((role-data '(:name "role-1" :permissions ("create" "read")))
          (user-data '(:name "user-1" :password "password-1" :email "no-email"))
          (role (getf role-data :name))
          (user (getf user-data :name)))
    ;; Cleanup
    (be-delete :roles `((:roles :name :eq ,role)) "admin")
    (be-delete :users `((:users :name :eq ,user)) "admin")
    ;; Insert resources
    (let ((role-id (be-insert :roles role-data "admin"))
           (user-id (be-insert :users user-data "admin" :roles (list role))))
      (is-true (uuid-p role-id))
      (is-true (uuid-p user-id))
      (is-true (uuid-p (be-id :settings `((:users :name :eq ,user)) "admin")))
      ;; Delete the user, which should delete the user's settings row
      (is-true (uuid-p (be-delete :users user-id "admin")))
      (is-false (be-id :settings `((:users :name :eq ,user)) "admin"))
      ;; Clean up
      (is-true (uuid-p (be-delete :roles role-id "admin"))))))

(test be-insert-role-1
  (let ((role "role-1")
         (permissions '("create" "read")))
    (when (a:get-id *rbac* "roles" role)
      (a:remove-role *rbac* role))
    (let ((id (be-insert :roles `(:name ,role :permissions ,permissions)
                "admin")))
      (is-true (be-rec id "admin"))
      (is (equal id (a:get-id *rbac* "roles" role)))
      (is (equal id (u:tree-get
                      (be-list :roles "admin"
                        :filters `((:roles :name :eq ,role)))
                      :records 0 :id)))
      (is (equal
            (u:safe-sort permissions)
            (u:safe-sort (u:tree-get
                           (be-rec id "admin")
                           :record :permissions))))
      (be-delete :roles id "admin")
      (is-false (be-rec id "admin")))))

(test be-update
  (let* ((tags (loop for tag-index from 1 to 10
                 collect
                 (list :name (format nil "be-update-tag-~d" tag-index))))
          (tag-names (mapcar (lambda (tag) (getf tag :name)) tags))
          (todos (loop for todo-index from 1 to 2
                   collect
                   (list
                     :name (format nil "be-update-todo-~d" todo-index)
                     :tags (u:choose-some tag-names 3))))
          (todo-names (mapcar (lambda (todo) (getf todo :name)) todos)))
    ;; Cleanup
    (loop
      with filters = '((:tags :name :like "be-update-tag-%"))
      with stale-tags = (getf (be-list :tags "admin" :filters filters) :records)
      for tag in stale-tags
      for id = (getf tag :id)
      for resource-name = (id-to-resource-name id)
      do (a:remove-resource *rbac* resource-name))
    (loop
      with filters = '((:todos :name :like "be-update-todo-%"))
      with stale-todos = (getf
                           (be-list :todos "admin" :filters filters)
                           :records)
      for todo in stale-todos
      for id = (getf todo :id)
      for resource-name = (id-to-resource-name id)
      do (a:remove-resource *rbac* resource-name))
    ;; Insert
    (let* ((tag-ids (loop for tag in tags collect
                      ;; Insert tag
                      (setf (getf tag :id)
                        (be-insert :tags tag "admin"))))
            (todo-ids (loop for todo in todos collect
                        (setf (getf todo :id)
                          (be-insert :todos todo "admin")))))
      ;; Check that the new tag records exist
      (is-true
        (loop
          for tag-id in tag-ids
          for tag-name in tag-names
          always (equal (be-val tag-id :name "admin" :type-key :tags)
                   tag-name)))
      ;; Check that the new todo records exist
      (is-true
        (loop
          for todo-id in todo-ids
          for todo-name in todo-names
          always (equal (be-val todo-id :name "admin" :type-key :todos) todo-name)))
      ;; Update the first tag using the tag id
      (let ((tag-name-1 (format nil "~a-1" (car tag-names))))
        (be-update :tags (car tag-ids) `(:name ,tag-name-1) "admin")
        (is (equal
              (be-val (car tag-ids) :name "admin" :type-key :tags)
              tag-name-1)))
      ;; Updated the tag again
      (let ((tag-name-2 (format nil "~a-2" (car tag-names))))
        (be-update :tags (car tag-ids) `(:name ,tag-name-2) "admin")
        (is (equal
              (be-val (car tag-ids) :name "admin" :type-key :tags)
              tag-name-2)))
      ;; Refresh the list of tag names now that we've updated one of them
      (setf tag-names (mapcar
                        (lambda (id) (be-val id :name "admin" :type-key :tags))
                        tag-ids))
      ;; Update the first todo's name using a filter with the todo's name
      (let* ((todo-name-1 (format nil "~a-1" (car todo-names)))
              (filters `((:todos :name :eq ,(car todo-names)))))
        (be-update :todos filters `(:name ,todo-name-1) "admin")
        (is (equal
              (be-val (car todo-ids) :name "admin" :type-key :todos)
              todo-name-1)))
      ;; Add tags to the first todo
      (let* ((existing (be-val (car todo-ids) :tags "admin" :type-key :todos))
              (new (append
                     existing
                     (u:choose-some
                       (set-difference tag-names existing :test #'equal) 2))))
        (pl:pdebug :in "be-update test"
          :status "adding tags to todo"
          :todo-id (car todo-ids)
          :tag-names tag-names
          :existing-tags existing
          :tags new)
        (be-update :todos (car todo-ids) `(:tags ,new) "admin")
        (is (equal
              (u:safe-sort (be-val (car todo-ids) :tags "admin" :type-key :todos))
              (u:safe-sort new))))
      ;; Remove tags from the first todo
      (let* ((existing (be-val (car todo-ids) :tags "admin" :type-key :todos))
              (new (subseq existing 2)))
        (be-update :todos (car todo-ids) `(:tags ,new) "admin")
        (is (equal
              (sort (be-val (car todo-ids) :tags "admin" :type-key :todos)
                #'string<)
              (sort new #'string<))))
      ;; Add and remove tags from the second todo
      (let* ((existing (be-val (cadr todo-ids) :tags "admin" :type-key :todos))
              (new (append
                     (subseq existing 1)
                     (u:choose-some
                       (set-difference tag-names existing :test 'equal) 1))))
        (be-update :todos (cadr todo-ids) `(:tags ,new) "admin")
        (is (equal
              (sort (be-val (cadr todo-ids) :tags "admin" :type-key :todos)
                #'string<)
              (sort new #'string<)))))
    ;; Cleanup
    (loop
      with filters = '((:tags :name :like "be-update-tag-%"))
      with stale-tags = (getf (be-list :tags "admin" :filters filters) :records)
      for tag in stale-tags
      for id = (getf tag :id)
      for resource-name = (id-to-resource-name id)
      do (a:remove-resource *rbac* resource-name))
    (loop
      with filters = '((:todos :name :like "be-update-todo-%"))
      with stale-todos = (getf
                           (be-list :todos "admin" :filters filters)
                           :records)
      for todo in stale-todos
      for id = (getf todo :id)
      for resource-name = (id-to-resource-name id)
      do (a:remove-resource *rbac* resource-name))))


(test be-delete
  (let ((todo-name "test-be-delete-todo")
        (tag-name "test-be-delete-tag"))
    ;; Cleanup
    (be-delete :todos `((:todos :name :eq ,todo-name)) "admin")
    (be-delete :tags `((:tags :name :eq ,tag-name)) "admin")
    ;; Test delete by UUID string (ID)
    (let ((tag-id (be-insert :tags `(:name ,tag-name) "admin")))
      (is (equal tag-id (be-delete :tags tag-id "admin")))
      (is-false (be-id :tags `((:tags :name :eq ,tag-name)) "admin"))
      (is-false (be-rec tag-id "admin" :type-key :tags)))
    ;; Test delete by filter list
    (let ((todo-id (be-insert :todos `(:name ,todo-name) "admin")))
      (is (equal todo-id (be-delete :todos
                           `((:todos :name :eq ,todo-name)) "admin")))
      (is-false (be-id :todos todo-id "admin"))
      (is-false (be-rec todo-id "admin")))
    ;; Non-existent record returns NIL silently
    (is-false (be-delete :tags `((:tags :name :eq "nonexistent")) "admin"))
    ;; Validation errors
    (signals error (be-delete :nonexistent-type
                     '((:tags :name :eq "x")) "admin"))
    (signals error (be-delete :tags "not-a-valid-uuid" "admin"))
    (signals error (be-delete :tags nil "admin"))))

(test be-add-type-roles
  (let* ((role-1 "role-1")
          (role-2 "role-2")
          (roles (list role-1 role-2)))
    ;; Cleanup
    (loop for role in roles
      when (a:get-id *rbac* "roles" role)
      do (a:remove-role *rbac* role))
    (let ((existing-roles (u:safe-sort
                            (a:list-resource-role-names
                              *rbac*
                              (type-resource-name :todos)))))
      ;; Add the new roles
      (loop for role in roles do (a:add-role *rbac* role))
      ;; Make sure the :todos type starts out with the existing roles only
      (is (equal
            (u:safe-sort
              (a:list-resource-role-names *rbac* (type-resource-name :todos)))
            existing-roles))
      ;; Add a new role to the :todos type
      (be-add-type-roles :todos "admin" role-1)
      (is (equal
            (u:safe-sort (a:list-resource-role-names
                           *rbac*
                           (type-resource-name :todos)))
            (u:safe-sort (cons role-1 existing-roles))))
      ;; Add another role to the :todos type
      (be-add-type-roles :todos "admin" role-2)
      (is (equal
            (u:safe-sort (a:list-resource-role-names
                           *rbac*
                           (type-resource-name :todos)))
            (u:safe-sort (append roles existing-roles))))
      ;; Clean up again
      (loop for role in roles do (a:remove-role *rbac* role)))))

(test be-remove-type-roles
  (let ((role-1 "role-1")
         (role-2 "role-2")
         (permissions '("create" "read" "update" "delete")))
    ;; Cleanup
    (when (a:get-id *rbac* "roles" role-1)
      (a:remove-role *rbac* role-1))
    (when (a:get-id *rbac* "roles" role-2)
      (a:remove-role *rbac* role-2))
    (let ((existing-roles (a:list-resource-role-names
                            *rbac*
                            (type-resource-name :todos))))
      ;; Add the new roles and assign them to the :todos type
      (a:add-role *rbac* role-1 :permissions permissions)
      (a:add-role *rbac* role-2 :permissions permissions)
      (be-add-type-roles :todos "admin" role-1 role-2)
      ;; Remove one of the roles from the :todos type
      (be-remove-type-roles :todos "admin" role-1)
      (is (equal
            (u:safe-sort (a:list-resource-role-names
                           *rbac*
                           (type-resource-name :todos)))
            (u:safe-sort (cons role-2 existing-roles))))
      ;; Remove the other role from the :todos type, leaving only "admin"
      (be-remove-type-roles :todos "admin" role-2)
      (is (equal
            (a:list-resource-role-names
              *rbac*
              (type-resource-name :todos))
            (u:safe-sort existing-roles)))
      (a:remove-role *rbac* role-1)
      (a:remove-role *rbac* role-2))))

(test be-validate-field
  ;; Validate a good todo name
  (is (equal
        (be-validate-field :todos :name "clean kitchen" "admin")
        '(:valid :true)))
  ;; Validate a bad todo name (more than 19 characters). This validation is
  ;; specified as (:max-length :max 19) in the model, testing that
  ;; parameterized registry hooks are properly compiled and invoked.
  (is (equal
        (be-validate-field :todos :name "This is a very long name" "admin")
        `(:valid :false
           :errors (,(format nil
                       "todo name ~s must be at most 19 characters."
                       "This is a very long ...")))))
  ;; Validate a good todo points value. The front end always sends all values
  ;; as strings, so this checks that the string can be successfully validated
  ;; as an integer.
  (is (equal
        (be-validate-field :todos :points "5" "admin")
        '(:valid :true)))
  ;; Validate a bad todo points value (not an integer)
  (is (equal
        (be-validate-field :todos :points "five" "admin")
        '(:valid :false
           :errors ("todo points \"five\" must be a valid :INTEGER."))))
  ;; Validate that a required tag field (name) is present
  (is (equal
        (be-validate-field :tags :name "test-tag" "admin")
        '(:valid :true)))
  (is (equal
        (be-validate-field :tags :name "" "admin")
        '(:valid :false
           :errors ("tag name is required."))))
  ;; Validate a foreign key field that has a :join-items-exist validator. This
  ;; check that the provided tag names exist in the :tags table.
  (be-insert :tags `(:name "tag-1") "admin")
  (be-insert :tags `(:name "tag-2") "admin")
  (is (equal
        (be-validate-field :todos :tags '("tag-1" "tag-2") "admin")
        '(:valid :true)))
  ;; Clean up the tags
  (be-delete :tags `((:tags :name :eq "tag-1")) "admin")
  (be-delete :tags `((:tags :name :eq "tag-2")) "admin"))

(test be-validate-form
  ;; Valid data for the :todos update form
  (be-insert :tags '(:name "tag-1") "admin")
  (be-insert :tags '(:name "tag-2") "admin")
  (is (equal
        (be-validate-form
          :todos
          '(:name "test todo"
             :points "3"
             :tags ("tag-1" "tag-2"))
          "admin")
        '(:valid :true)))
  (is (equal
        (be-validate-form
          :todos
          '(:name "test todo"
             :points 3
             :tags ("tag-1" "tag-2"))
          "admin")
        '(:valid :true)))
  (is (equal
        (be-validate-form
          :todos
          '(:name "this is a very long name"
             :points "three"
             :tags ("tag-1" "tag-2" "tag-3"))
          "admin")
        `(:valid :false
           :errors
           (,(format nil "~a ~s ~a"
              "todo name"
              "this is a very long ..."
              "must be at most 19 characters.")
             "todo points \"three\" must be a valid :INTEGER."
             "todo tags not found: tag-3"))))
  (is (equal
        (be-validate-form
          :todos
          '(:name "test todo"
             :tags ("tag-1" "tag-2"))
          "admin")
        '(:valid :true)))
  ;; Clean up the tags
  (be-delete :tags `((:tags :name :eq "tag-1")) "admin")
  (be-delete :tags `((:tags :name :eq "tag-2")) "admin"))

;;
;; Write-path field validation tests
;;

(test write-path-missing-required-fails
  "Insert with a missing required field should fail with validation-error."
  ;; :name is :required with no default — omitting it should fail
  (signals validation-error
    (be-insert :todos '(:points 5) "admin")))

(test write-path-bad-max-length-fails
  "Insert with a value that fails the :max-length validator should fail."
  ;; :name has (:max-length :max 19)
  (signals validation-error
    (be-insert :todos '(:name "this-name-is-too-long") "admin")))

(test write-path-bad-type-fails
  "Insert with a value that fails v-type should fail."
  ;; :points is :integer — string should fail
  (signals validation-error
    (be-insert :todos '(:name "ok-name" :points "not-a-number") "admin")))

(test write-path-happy-path-succeeds
  "Valid data should insert and update successfully."
  (let ((id (be-insert :todos '(:name "valid-todo" :points 3) "admin")))
    (is-true (uuid-p id))
    ;; Update with valid data
    (is-true (uuid-p (be-update :todos id
                     '(:name "updated-todo" :points 7) "admin")))
    ;; Verify the update
    (let ((rec (getf (be-rec id "admin" :type-key :todos) :record)))
      (is (equal "updated-todo" (getf rec :name)))
      (is (equal 7 (getf rec :points))))
    ;; Clean up
    (is-true (uuid-p (be-delete :todos id "admin")))))

(test write-path-update-bad-value-fails
  "Update with a value that fails validation should fail without writing."
  (let ((id (be-insert :todos '(:name "orig-todo" :points 1) "admin")))
    (is-true (uuid-p id))
    ;; Attempt update with too-long name — should fail
    (signals validation-error
      (be-update :todos id '(:name "this-name-is-too-long") "admin"))
    ;; Verify original value is unchanged
    (let ((rec (getf (be-rec id "admin" :type-key :todos) :record)))
      (is (equal "orig-todo" (getf rec :name))))
    ;; Clean up
    (is-true (uuid-p (be-delete :todos id "admin")))))

(test write-path-validate-api-still-works
  "be-validate-field and be-validate-form should still work without writing."
  ;; be-validate-field
  (is (equal (getf (be-validate-field :todos :name "x" "admin") :valid)
             :true))
  (is (equal (getf (be-validate-field :todos :name
                                       "this-is-too-long-name" "admin")
                   :valid)
             :false))
  ;; be-validate-form
  (is (equal (getf (be-validate-form :todos
                                     '(:name "ok" :points 1) "admin")
                   :valid)
             :true))
  (is (equal (getf (be-validate-form :todos
                                     '(:name "ok" :points "bad") "admin")
                   :valid)
             :false))
  ;; Verify nothing was inserted
  (is-false (be-id :todos '((:todos :name :eq "ok")) "admin")))

;;
;; BEGIN User name policy tests (lowercase, alphanumeric, dash)
;;
;; v-user-name enforces ^[a-z][a-z0-9-]*[a-z0-9]$ plus the rbac
;; length cap — strictly tighter than the rbac default, which still
;; gates login (decision 2 of restrict-user-names-plan.org: legacy
;; names must keep signing in).
;;

(test user-name-policy-insert-rejects-bad-names
  "be-insert :users with names that violate the policy signals
validation-error: uppercase, space, dot, underscore, plus, non-ASCII,
leading digit, leading dash, trailing dash, single character."
  (dolist (bad '("Bad Name" "John.Doe" "alice_1" "user+plus"
                 "Ümlaut" "9start" "-start" "end-" "a"))
    (signals validation-error
      (be-insert :users
        `(:name ,bad :password "password-1" :email "no-email")
        "admin")
      "~a should be rejected" bad)))

(test user-name-policy-insert-accepts-good-names
  "be-insert :users with conforming names (2+ chars, lowercase
letters/digits/dashes, letter first, letter-or-digit last) succeeds
and cleans up after itself."
  (dolist (good '("good-name-2" "ab" "user9"))
    (unwind-protect
      (let ((id (be-insert :users
                   `(:name ,good :password "password-1"
                     :email "no-email")
                   "admin")))
        (is-true (uuid-p id) "~a should be accepted" good))
      (be-delete :users `((:users :name :eq ,good)) "admin"))))

(test user-name-policy-update-rejects-bad-name
  "be-update :users with a policy-violating :name signals; with a
conforming one it succeeds."
  (let ((user "un-policy-user"))
    (th-make-user user)
    (unwind-protect
      (progn
        (signals validation-error
          (be-update :users
            `((:users :name :eq ,user))
            `(:name "Renamed.User" :password nil :email "no-email")
            "admin"))
        ;; Original name unchanged
        (is-true (a:get-id *rbac* "users" user))
        ;; Conforming rename round-trips
        (be-update :users
          `((:users :name :eq ,user))
          `(:name "un-policy-user-2" :password nil :email "no-email")
          "admin")
        (is-true (a:get-id *rbac* "users" "un-policy-user-2")
          "rename should land"))
      ;; Pre-existing rbac quirk: renaming a user orphans the old
      ;; exclusive role (no rename at the rbac layer), so be-delete
      ;; on the renamed user dies inside a:remove-user. Clean up
      ;; surgically: drop the user row (tolerating the role error),
      ;; then the stale role, then the settings row.
      (ignore-errors (a:remove-user *rbac* "un-policy-user-2"))
      (a:remove-role *rbac* "un-policy-user:exclusive")
      (let ((sid (be-value-id :settings :user "un-policy-user" "admin")))
        (when sid (delete-by-id :settings sid))))))

(test user-name-policy-validate-form-reports-error
  "be-validate-form :users (the frontend pre-save path) returns the
error string for a bad name and :valid :true for a good one."
  (is (equal (getf (be-validate-form :users
                      '(:name "John.Doe" :password "password-1"
                        :email "no-email")
                      "admin")
                   :valid)
             :false))
  (is (equal (getf (be-validate-form :users
                      '(:name "john-doe" :password "password-1"
                        :email "no-email")
                      "admin")
                   :valid)
             :true))
  (is (equal (be-validate-field :users :name "John.Doe" "admin")
             `(:valid :false
                :errors (,(v-user-name :users :name "John.Doe"
                            "admin"))))))

(test user-name-policy-login-still-honors-legacy-names
  "Login keeps the rbac policy, not v-user-name (decision 2): a
legacy-format name that v-user-name would reject still signs in via
a:login. Guards against someone 'fixing' login to reuse the tighter
hook. (Legacy names are lowercase-only in practice: rbac creates the
name:exclusive role on a:add-user, and its role regex rejects
uppercase — dot/underscore/plus are the realistic legacy shapes.)"
  (let ((legacy "legacy.user_1"))
    (a:add-user *rbac* legacy "no-email" "password-1")
    (unwind-protect
      (is-true (a:login *rbac* legacy "password-1"))
      (a:remove-user *rbac* legacy))))

;;
;; END User name policy tests
;;

;;
;; BEGIN Form Roles tests
;;

(test shareable-exclusive-role-p
  "Exclusive roles (except admin/guest) are shareable."
  (is-true (shareable-exclusive-role-p "bob:exclusive"))
  (is-true (shareable-exclusive-role-p "alice:exclusive"))
  (is-false (shareable-exclusive-role-p "admin:exclusive"))
  (is-false (shareable-exclusive-role-p "guest:exclusive"))
  (is-false (shareable-exclusive-role-p "logged-in"))
  (is-false (shareable-exclusive-role-p "public"))
  (is-false (shareable-exclusive-role-p "todo-users"))
  (is-false (shareable-exclusive-role-p ""))
  (is-false (shareable-exclusive-role-p nil)))

(test exclusive-role-p
  "Every :exclusive-suffixed role is an exclusive role, including
system exclusives."
  (is-true (exclusive-role-p "bob:exclusive"))
  (is-true (exclusive-role-p "alice:exclusive"))
  (is-true (exclusive-role-p "admin:exclusive"))
  (is-true (exclusive-role-p "guest:exclusive"))
  (is-false (exclusive-role-p "logged-in"))
  (is-false (exclusive-role-p "public"))
  (is-false (exclusive-role-p "todo-users"))
  (is-false (exclusive-role-p ""))
  (is-false (exclusive-role-p nil)))

(test selectable-roles-admin
  "Admin sees all roles minus system exclusives."
  (let* ((all-roles (a:list-role-names *rbac*))
         (result (selectable-roles :todos "admin"))
         (expected (remove-if
                     (lambda (r)
                       (member r '("admin" "admin:exclusive"
                                    "guest:exclusive" "settings"
                                    "logged-in")
                         :test 'equal))
                     all-roles)))
    (is (equal (u:safe-sort result) (u:safe-sort expected)))
    (is-false (member "admin" result :test 'equal))
    (is-false (member "admin:exclusive" result :test 'equal))
    (is-false (member "guest:exclusive" result :test 'equal))
    (is-false (member "settings" result :test 'equal))
    (is-false (member "logged-in" result :test 'equal))))

(test selectable-roles-non-admin
  "Non-admin sees own roles + public + type-roles + every other
user's shareable exclusive role, minus system exclusives."
  (let ((user "roles-test-user")
        (other "roles-other-user"))
    ;; Create test user with a role, plus a second user whose
    ;; exclusive role must appear on the first user's palette.
    (th-make-user user :roles '("todo-users"))
    (th-make-user other)
    (unwind-protect
      (let* ((result (selectable-roles :todos user)))
        ;; User's own role is present
        (is-true (member "todo-users" result :test 'equal))
        ;; Public is present
        (is-true (member "public" result :test 'equal))
        ;; Type role is present (same as user's role in this case)
        (is-true (member "todo-users" result :test 'equal))
        ;; The other user's exclusive role is present
        (is-true (member (a:exclusive-role-for other) result :test 'equal))
        ;; The viewer's own exclusive role is absent
        (is-false (member (a:exclusive-role-for user) result :test 'equal))
        ;; System exclusives are absent
        (is-false (member "admin" result :test 'equal))
        (is-false (member "admin:exclusive" result :test 'equal))
        (is-false (member "guest:exclusive" result :test 'equal))
        ;; The fixture user must hold "logged-in" (every non-guest
        ;; does) or this assertion proves nothing — it tests the
        ;; filter, not the grant
        (is-false (member "logged-in" result :test 'equal))
        ;; No duplicates
        (is (= (length result)
               (length (remove-duplicates result :test 'equal)))))
      ;; Cleanup
      (be-delete :users
        `((:users :name :eq ,user)) "admin")
      (be-delete :users
        `((:users :name :eq ,other)) "admin"))))

(test selectable-roles-non-admin-includes-all-shareable-exclusives
  "Any future regression that drops all shareable exclusives from
the non-admin palette fails here (the inverted some pattern of
allowed-values-for-field-excludes-other-users-exclusives)."
  (let ((user-a "share-palette-user-a")
        (user-b "share-palette-user-b"))
    (th-make-user user-a :roles '("todo-users"))
    (th-make-user user-b)
    (unwind-protect
      (let* ((result (selectable-roles :todos user-a))
             (exclusives (list (a:exclusive-role-for user-a)
                               (a:exclusive-role-for user-b))))
        ;; Some shareable exclusive is on the palette — user-b's at
        ;; minimum, since the viewer's own is excluded.
        (is-true (some #'shareable-exclusive-role-p result))
        (is-true (member (second exclusives) result :test 'equal))
        ;; The viewer's own exclusive stays absent.
        (is-false (member (first exclusives) result :test 'equal))
        ;; System exclusives never appear.
        (is-false (member "admin:exclusive" result :test 'equal))
        (is-false (member "guest:exclusive" result :test 'equal)))
      ;; Cleanup
      (be-delete :users `((:users :name :eq ,user-a)) "admin")
      (be-delete :users `((:users :name :eq ,user-b)) "admin"))))

(test selectable-roles-includes-type-roles
  "Type roles appear in selectable-roles even if user doesn't have them."
  (let ((user "roles-test-user-2"))
    ;; Create test user with NO roles (just exists)
    (th-make-user user)
    (unwind-protect
      (let ((result (selectable-roles :todos user)))
        ;; Type role "todo-users" is present even though user doesn't have it
        (is-true (member "todo-users" result :test 'equal))
        ;; Public is present
        (is-true (member "public" result :test 'equal)))
      ;; Cleanup
      (be-delete :users
        `((:users :name :eq ,user)) "admin"))))

(test allowed-values-for-field-excludes-system-roles-from-users-roles
  "The :users type's :roles allowed-values excludes system internals
like settings, logged-in, and every exclusive role — a stricter set
than selectable-roles, since exclusive roles are never assignable on
users. The admin viewer (an admin-role holder) sees admin, ai-user
and deployer. This is the path the Add form hits for :users."
  (let ((roles (getf (allowed-values :users "admin") :roles)))
    (is-false (member "settings" roles :test 'equal))
    (is-true (member "admin" roles :test 'equal))
    (is-false (member "admin:exclusive" roles :test 'equal))
    (is-false (member "guest:exclusive" roles :test 'equal))
    (is-false (member "logged-in" roles :test 'equal))
    (is-false (member (a:exclusive-role-for "admin") roles
                :test 'equal))
    ;; Normal roles are still present
    (is-true (member "public" roles :test 'equal))
    (is-true (member "user-creator" roles :test 'equal))))

;; FR-11: admin-only assignment of ai-user / deployer on :users (D12).
;; Seed the two roles on the test-model fixture via :new-roles; the
;; fixture has neither today.

(test fr11-palette-hides-admin-only-roles-from-non-admin
  "Non-admin :users roles palette omits ai-user / deployer."
  (let ((user "fr11-palette-user"))
    (th-make-user user :roles '("todo-users" "user-creator"))
    (unwind-protect
      (let ((roles (getf (allowed-values :users user) :roles)))
        (is-false (member "ai-user" roles :test 'equal))
        (is-false (member "deployer" roles :test 'equal)))
      (be-delete :users `((:users :name :eq ,user)) "admin"))))

(test fr11-palette-hides-admin-from-non-admin
  "Non-admin :users roles palette omits admin too (FR-11's third
admin-only role) — the palette side of the item."
  (let ((user "fr11-palette-admin-user"))
    (th-make-user user :roles '("todo-users" "user-creator"))
    (unwind-protect
      (let ((roles (getf (allowed-values :users user) :roles)))
        (is-false (member "admin" roles :test 'equal)))
      (be-delete :users `((:users :name :eq ,user)) "admin"))))

(test fr11-palette-shows-admin-only-roles-to-admin
  "Admin :users roles palette still lists ai-user / deployer."
  (let ((roles (getf (allowed-values :users "admin") :roles)))
    (is-true (member "ai-user" roles :test 'equal))
    (is-true (member "deployer" roles :test 'equal))))

(test fr11-palette-shows-admin-to-admin-holder
  "A second admin (holds the admin role, granted via a:add-user-role)
sees admin, ai-user and deployer in the :users palette — the headline
fix: admin is a visible checkbox for every admin holder, not just the
user named admin."
  (let ((user "fr11-palette-admin2"))
    (th-make-user user)
    (a:add-user-role *rbac* user "admin")
    (unwind-protect
      (let ((roles (getf (allowed-values :users user) :roles)))
        (is-true (member "admin" roles :test 'equal))
        (is-true (member "ai-user" roles :test 'equal))
        (is-true (member "deployer" roles :test 'equal)))
      (be-delete :users `((:users :name :eq ,user)) "admin"))))

(test fr11-non-admin-cannot-add-admin-only-role
  "FR-11 the hole: non-admin be-update :users with keyword :roles
including ai-user signals validation-error (the Edit-form path).
Drive be-update directly as the non-admin actor; th-make-user
bypasses every gate and is not coverage."
  (let ((actor "fr11-actor")
        (target "fr11-target"))
    (th-make-user actor :roles '("todo-users" "user-creator"))
    (th-make-user target)
    (unwind-protect
      (progn
        ;; Actor needs update on :users — user-creator's default
        ;; permissions are create/read/update/delete.
        (signals validation-error
          (be-update :users
            `((:users :name :eq ,target))
            `(:name ,target :password nil :email "no-email")
            actor
            :roles '("public" "ai-user"))))
      (be-delete :users `((:users :name :eq ,actor)) "admin")
      (be-delete :users `((:users :name :eq ,target)) "admin"))))

(test fr11-non-admin-cannot-add-admin-on-update
  "The escalation regression: be-update validated only the roles the
actor holds (remove-existing-non-user-roles), so a user-creator could
add any existing role it lacked. The non-admin's be-update :users
with keyword :roles including admin signals, and the target still
lacks admin."
  (let ((actor "fr11-esc-actor")
        (target "fr11-esc-target"))
    (th-make-user actor :roles '("todo-users" "user-creator"))
    (th-make-user target)
    (unwind-protect
      (progn
        (signals validation-error
          (be-update :users
            `((:users :name :eq ,target))
            `(:name ,target :password nil :email "no-email")
            actor
            :roles '("public" "admin")))
        (is-false (a:user-has-role *rbac* target "admin")))
      (be-delete :users `((:users :name :eq ,actor)) "admin")
      (be-delete :users `((:users :name :eq ,target)) "admin"))))

(test fr11-non-admin-cannot-add-unheld-role-on-update
  "The holder check on adds closes the escalation for every role,
not just the admin-only ones: adding role-creator (exists, not held)
signals; adding todo-users (held) still succeeds."
  (let ((actor "fr11-unheld-actor")
        (target "fr11-unheld-target"))
    (th-make-user actor :roles '("todo-users" "user-creator"))
    (th-make-user target)
    (unwind-protect
      (progn
        (signals validation-error
          (be-update :users
            `((:users :name :eq ,target))
            `(:name ,target :password nil :email "no-email")
            actor
            :roles '("public" "role-creator")))
        (is-false (a:user-has-role *rbac* target "role-creator"))
        (be-update :users
          `((:users :name :eq ,target))
          `(:name ,target :password nil :email "no-email")
          actor
          :roles '("public" "todo-users"))
        (is-true (a:user-has-role *rbac* target "todo-users")))
      (be-delete :users `((:users :name :eq ,actor)) "admin")
      (be-delete :users `((:users :name :eq ,target)) "admin"))))

(test fr11-belt-data-plist-roles
  "Belt: non-admin be-update :users with :roles *inside* data
including ai-user signals (the update-join-tables path)."
  (let ((actor "fr11-belt-actor")
        (target "fr11-belt-target"))
    (th-make-user actor :roles '("todo-users" "user-creator"))
    (th-make-user target)
    (unwind-protect
      (signals validation-error
        (be-update :users
          `((:users :name :eq ,target))
          `(:name ,target :password nil :email "no-email"
            :roles ("public" "ai-user"))
          actor))
      (be-delete :users `((:users :name :eq ,actor)) "admin")
      (be-delete :users `((:users :name :eq ,target)) "admin"))))

(test fr11-belt-echo-actor-role-admin
  "The belt escalation: the belt used to baseline on the *actor's*
roles, so a payload echoing one of them (user-creator) slipped admin
through. The echo shape is the point — the bare (\"public\"
\"admin\") shape passed either way. Now it signals and the target
still lacks admin."
  (let ((actor "fr11-belt-esc-actor")
        (target "fr11-belt-esc-target"))
    (th-make-user actor :roles '("todo-users" "user-creator"))
    (th-make-user target)
    (unwind-protect
      (progn
        (signals validation-error
          (be-update :users
            `((:users :name :eq ,target))
            `(:name ,target :password nil :email "no-email"
              :roles ("public" "user-creator" "admin"))
            actor))
        (is-false (a:user-has-role *rbac* target "admin")))
      (be-delete :users `((:users :name :eq ,actor)) "admin")
      (be-delete :users `((:users :name :eq ,target)) "admin"))))

(test fr11-belt-unheld-role
  "The belt's holder check: data-plisted roles naming a role the
actor does not hold (role-creator) signal."
  (let ((actor "fr11-belt-unheld-actor")
        (target "fr11-belt-unheld-target"))
    (th-make-user actor :roles '("todo-users" "user-creator"))
    (th-make-user target)
    (unwind-protect
      (progn
        (signals validation-error
          (be-update :users
            `((:users :name :eq ,target))
            `(:name ,target :password nil :email "no-email"
              :roles ("public" "user-creator" "role-creator"))
            actor))
        (is-false (a:user-has-role *rbac* target "role-creator")))
      (be-delete :users `((:users :name :eq ,actor)) "admin")
      (be-delete :users `((:users :name :eq ,target)) "admin"))))

(test fr11-belt-echo-actor-role-ai-user
  "The ai-user shape of the belt hole (an existing gap on master for
ai-user): an actor holding ai-user sends data-plisted (\"public\"
\"ai-user\") for a fresh target, and it signals."
  (let ((actor "fr11-belt-ai-actor")
        (target "fr11-belt-ai-target"))
    (th-make-user actor :roles '("ai-user" "user-creator"))
    (th-make-user target)
    (unwind-protect
      (progn
        (signals validation-error
          (be-update :users
            `((:users :name :eq ,target))
            `(:name ,target :password nil :email "no-email"
              :roles ("public" "ai-user"))
            actor))
        (is-false (a:user-has-role *rbac* target "ai-user")))
      (be-delete :users `((:users :name :eq ,actor)) "admin")
      (be-delete :users `((:users :name :eq ,target)) "admin"))))

(test fr11-create-regression-guard
  "Create regression guard: non-admin be-insert :users with keyword
:roles including ai-user signals — the existing valid-user-roles
holder check. The test pins it so a future loosening fails loudly."
  (let ((actor "fr11-create-actor"))
    (th-make-user actor :roles '("todo-users" "user-creator"))
    (unwind-protect
      (signals validation-error
        (be-insert :users
          '(:name "fr11-created" :password "password-1" :email "no-email")
          actor
          :roles '("public" "ai-user")))
      (be-delete :users `((:users :name :eq ,actor)) "admin")
      (be-delete :users '((:users :name :eq "fr11-created")) "admin"))))

(test rbac-add-user-belt-new-user
  "A direct rbac-add-user call (the be-insert-internal path) as a
non-admin with :roles including admin signals — the belt treats every
role as an add for a user that does not exist yet, so the user is
never created."
  (let ((actor "fr11-rbac-belt-actor")
        (target "fr11-rbac-belt-target"))
    (th-make-user actor :roles '("todo-users" "user-creator"))
    (unwind-protect
      (progn
        (signals validation-error
          (rbac-add-user :users
            `(:name ,target :password "password-1" :email "no-email")
            actor
            :roles '("admin")))
        (is-false (a:get-id *rbac* "users" target)))
      (be-delete :users `((:users :name :eq ,actor)) "admin")
      (be-delete :users `((:users :name :eq ,target)) "admin"))))

(test fr11-nil-baseline-on-create
  "The nil-baseline hole on create: a non-admin actor that itself holds
deployer cannot create a user with deployer or admin through the direct
rbac-add-user / be-insert-internal path. The belt's baseline is the new
user's memberships — nil, the user does not exist yet — not the actor's,
so a role the actor happens to hold is still an add. The be-insert-internal
deployer shape is the sharp one: its own holder check passes (the actor
holds deployer), so only the FR-11 belt can stop it. A held non-admin-only
role (user-creator) must still be grantable, so the fix does not
over-block."
  (let ((actor "fr11-nil-create-actor")
        (target "fr11-nil-create-target"))
    (th-make-user actor :roles '("todo-users" "user-creator" "deployer"))
    (unwind-protect
      (progn
        (signals validation-error
          (rbac-add-user :users
            `(:name ,target :password "password-1" :email "no-email")
            actor
            :roles '("public" "deployer")))
        (is-false (a:get-id *rbac* "users" target))
        (signals validation-error
          (be-insert-internal :users
            `(:name ,target :password "password-1" :email "no-email")
            actor
            :roles '("public" "deployer")))
        (is-false (a:get-id *rbac* "users" target))
        (signals validation-error
          (rbac-add-user :users
            `(:name ,target :password "password-1" :email "no-email")
            actor
            :roles '("public" "admin")))
        (is-false (a:get-id *rbac* "users" target))
        (rbac-add-user :users
          `(:name ,target :password "password-1" :email "no-email")
          actor
          :roles '("public" "user-creator"))
        (is-true (a:user-has-role *rbac* target "user-creator")))
      (be-delete :users `((:users :name :eq ,actor)) "admin")
      (be-delete :users `((:users :name :eq ,target)) "admin"))))

(test fr11-nil-baseline-on-update
  "The nil-baseline hole on the be-update data-plist belt: a non-admin
actor that holds deployer cannot add deployer to a target user who
currently has no roles. The belt passes the target's memberships as the
baseline; nil must mean every submitted role is an add, not fall back
to the actor's own roles (which contain deployer, so the grant would
slip through). The target is built with raw a:add-user plus
a:remove-user-role because every be-insert-created user holds base
roles."
  (let ((actor "fr11-nil-update-actor")
        (target "fr11-nil-update-target"))
    (th-make-user actor :roles '("todo-users" "user-creator" "deployer"))
    (a:add-user *rbac* target "no-email" "password-1")
    (dolist (r (a:list-user-role-names *rbac* target))
      (a:remove-user-role *rbac* target r))
    (unwind-protect
      (progn
        (is-false (a:list-user-role-names *rbac* target))
        (signals validation-error
          (be-update :users
            `((:users :name :eq ,target))
            `(:name ,target :password nil :email "no-email"
              :roles ("public" "deployer"))
            actor))
        (is-false (a:user-has-role *rbac* target "deployer")))
      (be-delete :users `((:users :name :eq ,actor)) "admin")
      (be-delete :users `((:users :name :eq ,target)) "admin"))))

(test fr11-admin-can-add-and-strip
  "Admin be-update :users adding ai-user succeeds, then stripping it
also succeeds."
  (let ((target "fr11-admin-target"))
    (th-make-user target)
    (unwind-protect
      (progn
        (be-update :users
          `((:users :name :eq ,target))
          `(:name ,target :password nil :email "no-email")
          "admin"
          :roles '("public" "ai-user"))
        (is-true (a:user-has-role *rbac* target "ai-user"))
        (be-update :users
          `((:users :name :eq ,target))
          `(:name ,target :password nil :email "no-email")
          "admin"
          :roles '("public"))
        (is-false (a:user-has-role *rbac* target "ai-user")))
      (be-delete :users `((:users :name :eq ,target)) "admin"))))

(test fr11-admin-holder-can-grant-admin-and-admin-only
  "A second admin (holds the admin role) grants exactly like the user
named admin: be-insert a user that already holds admin, and
be-update another user to add then strip admin, ai-user and deployer."
  (let ((actor "fr11-admin2")
        (created "fr11-admin2-created")
        (target "fr11-admin2-target"))
    (th-make-user actor)
    (a:add-user-role *rbac* actor "admin")
    (th-make-user target)
    (unwind-protect
      (progn
        ;; Create path: a user born holding admin.
        (be-insert :users
          `(:name ,created :password "password-1" :email "no-email")
          actor
          :roles '("public" "admin"))
        (is-true (a:user-has-role *rbac* created "admin"))
        ;; Update path: add then strip every admin-only role.
        (be-update :users
          `((:users :name :eq ,target))
          `(:name ,target :password nil :email "no-email")
          actor
          :roles '("public" "admin" "ai-user" "deployer"))
        (is-true (a:user-has-role *rbac* target "admin"))
        (is-true (a:user-has-role *rbac* target "ai-user"))
        (is-true (a:user-has-role *rbac* target "deployer"))
        (be-update :users
          `((:users :name :eq ,target))
          `(:name ,target :password nil :email "no-email")
          actor
          :roles '("public"))
        (is-false (a:user-has-role *rbac* target "admin"))
        (is-false (a:user-has-role *rbac* target "ai-user"))
        (is-false (a:user-has-role *rbac* target "deployer")))
      (be-delete :users `((:users :name :eq ,actor)) "admin")
      (be-delete :users `((:users :name :eq ,created)) "admin")
      (be-delete :users `((:users :name :eq ,target)) "admin"))))

(test fr11-admin-holder-can-grant-unheld-role
  "The holder check exempts admins: a second admin who does not hold
role-creator can still add it."
  (let ((actor "fr11-admin3")
        (target "fr11-admin3-target"))
    (th-make-user actor)
    (a:add-user-role *rbac* actor "admin")
    (th-make-user target)
    (unwind-protect
      (progn
        (is-false (a:user-has-role *rbac* actor "role-creator"))
        (be-update :users
          `((:users :name :eq ,target))
          `(:name ,target :password nil :email "no-email")
          actor
          :roles '("public" "role-creator"))
        (is-true (a:user-has-role *rbac* target "role-creator")))
      (be-delete :users `((:users :name :eq ,actor)) "admin")
      (be-delete :users `((:users :name :eq ,target)) "admin"))))

(test fr11-non-admin-can-strip-stale-grant
  "Non-admin stripping ai-user from a user that already has it
succeeds (demos cannot lock a VIP in)."
  (let ((actor "fr11-strip-actor")
        (target "fr11-strip-target"))
    (th-make-user actor :roles '("todo-users" "user-creator"))
    (th-make-user target)
    ;; Grant via the admin-only path
    (a:add-user-role *rbac* target "ai-user")
    (unwind-protect
      (progn
        (be-update :users
          `((:users :name :eq ,target))
          `(:name ,target :password nil :email "no-email")
          actor
          :roles '("public"))
        (is-false (a:user-has-role *rbac* target "ai-user")))
      (be-delete :users `((:users :name :eq ,actor)) "admin")
      (be-delete :users `((:users :name :eq ,target)) "admin"))))

(test fr11-non-admin-keeping-role-preserves-system-roles
  "Non-admin be-update :users *keeping* ai-user with the view-shaped
list (what the frontend actually sends): no validation error, and the
post-save role set keeps ai-user, re-attaches settings, and keeps
logged-in / the exclusive intact (keep-only, D12). A no-signal-only
assertion passes while settings silently vanishes — the role-set
assertion is the point."
  (let ((actor "fr11-keep-actor")
        (target "fr11-keep-target"))
    (th-make-user actor :roles '("todo-users" "user-creator"))
    ;; Target holds ai-user (granted as admin) and gets settings +
    ;; logged-in from rbac-add-user; the view strips logged-in /
    ;; settings / the exclusive, leaving ("public" "ai-user").
    (th-make-user target)
    (a:add-user-role *rbac* target "ai-user")
    (unwind-protect
      (progn
        (be-update :users
          `((:users :name :eq ,target))
          `(:name ,target :password nil :email "no-email")
          actor
          :roles '("public" "ai-user"))
        (let ((roles (a:list-user-role-names *rbac* target)))
          (is-true (member "ai-user" roles :test 'equal))
          (is-true (member "settings" roles :test 'equal))
          (is-true (member "logged-in" roles :test 'equal))
          (is-true (member (a:exclusive-role-for target)
                      roles :test 'equal))))
      (be-delete :users `((:users :name :eq ,actor)) "admin")
      (be-delete :users `((:users :name :eq ,target)) "admin"))))

(test fr11-guest-round-trip-keep-only
  "Guest round-trip (admin actor, no gate involved): be-update :users
on guest with guest's view-shaped list ((\"public\") — the view strips
guest:exclusive) leaves guest's roles exactly as they were: no
logged-in, no settings. The old unconditional add-to-list
force-added logged-in here."
  (let ((before (a:list-user-role-names *rbac* "guest")))
    (be-update :users
      '((:users :name :eq "guest"))
      '(:name "guest" :password nil :email "no-email")
      "admin"
      :roles '("public"))
    (let ((after (a:list-user-role-names *rbac* "guest")))
      (is (equal (u:safe-sort before) (u:safe-sort after)))
      (is-false (member "logged-in" after :test 'equal))
      (is-false (member "settings" after :test 'equal)))))

(test fr11-resource-roles-unaffected
  "Keyword :roles on a non-:users insert is resource roles: a user
holding ai-user can still put it on a todo row."
  (let ((user "fr11-res-user")
        (todo-name "fr11-res-todo"))
    (th-make-user user :roles '("todo-users"))
    (a:add-user-role *rbac* user "ai-user")
    (unwind-protect
      (let ((id (be-insert :todos
                   `(:name ,todo-name)
                   user
                   :roles '("public" "ai-user"))))
        (is-true (uuid-p id))
        (be-delete :todos id "admin"))
      (be-delete :users `((:users :name :eq ,user)) "admin"))))

;; FR-12: protected system accounts and base roles (D17).


;; Row-role holder check on update (the update-roles otherwise
;; branch): additions need a held role minus the row-specific
;; exemptions; removals and retention stay free.

(defun th-rrh-row-roles (todo-id)
  "The current role names on TODO-ID's row resource. be-update
renames the resource on every save (update-resource-name mints a
fresh uuid suffix before update-roles runs — pre-existing
ordering, not part of the gate), so row-role assertions must
resolve through the id, never a resource name captured earlier."
  (a:list-resource-role-names *rbac* (id-to-resource-name todo-id)))

(test row-role-declared-name-normalizes-spec-shapes
  "declared-role-name normalizes both :type-roles spec shapes: a
string is its own name, a permission form names its car."
  (is (equal "todo-users" (declared-role-name "todo-users")))
  (is (equal "todo-users" (declared-role-name
                            '("todo-users" :read :update)))))

(test row-role-holder-rejects-unheld-add
  "The source-level hole's direct regression: a non-admin who can
update a todo but does not hold the existing role-creator role
submits it in :roles; the update signals and role-creator is not
attached to the row's resource. The actor's exclusive role supplies
row-update permission."
  (let ((actor "rrh-unheld-actor")
        (todo-name "rrh-unheld-todo"))
    (th-make-user actor)
    (unwind-protect
      (let ((todo-id (be-insert :todos `(:name ,todo-name) "admin"
                       :roles (list "admin"
                         (a:exclusive-role-for actor)))))
        (is-false (a:user-has-role *rbac* actor "role-creator"))
        (signals validation-error
          (be-update :todos todo-id `(:name ,todo-name) actor
            :roles '("public" "role-creator")))
        (is-false (member "role-creator" (th-rrh-row-roles todo-id)
                    :test 'equal))
        (is-true (uuid-p (be-delete :todos todo-id "admin"))))
      (be-delete :todos `((:todos :name :eq ,todo-name)) "admin")
      (be-delete :users `((:users :name :eq ,actor)) "admin"))))

(test row-role-holder-allows-held-add
  "A held ordinary role (role-creator) attaches through be-update
:roles. Not todo-users, whose type-role exemption would not isolate
the held-role path."
  (let ((actor "rrh-held-actor")
        (todo-name "rrh-held-todo"))
    (th-make-user actor :roles '("role-creator"))
    (unwind-protect
      (let ((todo-id (be-insert :todos `(:name ,todo-name) "admin"
                       :roles (list "admin"
                         (a:exclusive-role-for actor)))))
        (is-true (a:user-has-role *rbac* actor "role-creator"))
        (be-update :todos todo-id `(:name ,todo-name) actor
          :roles '("public" "role-creator"))
        (is-true (member "role-creator" (th-rrh-row-roles todo-id)
                    :test 'equal))
        (is-true (uuid-p (be-delete :todos todo-id "admin"))))
      (be-delete :todos `((:todos :name :eq ,todo-name)) "admin")
      (be-delete :users `((:users :name :eq ,actor)) "admin"))))

(test row-role-holder-allows-unheld-type-role
  "The declared :type-roles exemption: an actor who does not hold
todo-users can still attach it to a todo (the edit palette offers
it — selectable-roles — so a bare valid-user-roles gate would break
the UI)."
  (let ((actor "rrh-tr-actor")
        (todo-name "rrh-tr-todo"))
    (th-make-user actor)
    (unwind-protect
      (let ((todo-id (be-insert :todos `(:name ,todo-name) "admin"
                       :roles (list "admin"
                         (a:exclusive-role-for actor)))))
        (is-false (a:user-has-role *rbac* actor "todo-users"))
        (be-update :todos todo-id `(:name ,todo-name) actor
          :roles '("public" "todo-users"))
        (is-true (member "todo-users" (th-rrh-row-roles todo-id)
                    :test 'equal))
        (is-true (uuid-p (be-delete :todos todo-id "admin"))))
      (be-delete :todos `((:todos :name :eq ,todo-name)) "admin")
      (be-delete :users `((:users :name :eq ,actor)) "admin"))))

(test row-role-holder-allows-unheld-public
  "The public exemption: an actor who does not even hold public
(each fresh user's default is removed in setup) can attach public
to a todo. The actor's exclusive role still supplies row-update
permission, so the explicit palette-compatible public exception is
proven rather than relying on the default membership."
  (let ((actor "rrh-pub-actor")
        (todo-name "rrh-pub-todo"))
    (th-make-user actor)
    (a:remove-user-role *rbac* actor "public")
    (unwind-protect
      (let ((todo-id (be-insert :todos `(:name ,todo-name) "admin"
                       :roles (list "admin"
                         (a:exclusive-role-for actor)))))
        (is-false (a:user-has-role *rbac* actor "public"))
        (be-update :todos todo-id `(:name ,todo-name) actor
          :roles '("public"))
        (is-true (member "public" (th-rrh-row-roles todo-id)
                    :test 'equal))
        (is-true (uuid-p (be-delete :todos todo-id "admin"))))
      (be-delete :todos `((:todos :name :eq ,todo-name)) "admin")
      (be-delete :users `((:users :name :eq ,actor)) "admin"))))

(test row-role-holder-allows-shareable-exclusive
  "Another user's shareable exclusive role attaches by the actor
(point-to-point sharing); valid-user-roles' existing exemption
carries it through the row gate."
  (let ((actor "rrh-sh-actor")
        (other "rrh-sh-other")
        (todo-name "rrh-sh-todo"))
    (th-make-user actor)
    (th-make-user other)
    (unwind-protect
      (let ((todo-id (be-insert :todos `(:name ,todo-name) "admin"
                       :roles (list "admin"
                         (a:exclusive-role-for actor))))
            (other-exclusive (a:exclusive-role-for other)))
        (is-false (a:user-has-role *rbac* actor other-exclusive))
        (be-update :todos todo-id `(:name ,todo-name) actor
          :roles (list "public" other-exclusive))
        (is-true (member other-exclusive (th-rrh-row-roles todo-id)
                    :test 'equal))
        (is-true (uuid-p (be-delete :todos todo-id "admin"))))
      (be-delete :todos `((:todos :name :eq ,todo-name)) "admin")
      (be-delete :users `((:users :name :eq ,actor)) "admin")
      (be-delete :users `((:users :name :eq ,other)) "admin"))))

(test row-role-holder-retention-and-removal-are-free
  "The gate reads to-add, not the full request or to-remove: an
unheld stale grant attached directly with a:add-resource-role is
first retained (no rejection) and then removed by omission. Both
submissions carry a nonempty residual list."
  (let ((actor "rrh-free-actor")
        (todo-name "rrh-free-todo"))
    (th-make-user actor)
    (unwind-protect
      (let ((todo-id (be-insert :todos `(:name ,todo-name) "admin"
                       :roles (list "admin"
                         (a:exclusive-role-for actor)))))
        ;; stale-grant setup: an unheld ordinary role on the row
        (a:add-resource-role *rbac* (id-to-resource-name todo-id)
          "role-creator")
        (is-false (a:user-has-role *rbac* actor "role-creator"))
        ;; retain it: no signal, still attached
        (be-update :todos todo-id `(:name ,todo-name) actor
          :roles '("public" "role-creator"))
        (is-true (member "role-creator" (th-rrh-row-roles todo-id)
                    :test 'equal))
        ;; omit it: removal is free
        (be-update :todos todo-id `(:name ,todo-name) actor
          :roles '("public"))
        (is-false (member "role-creator" (th-rrh-row-roles todo-id)
                    :test 'equal))
        (is-true (uuid-p (be-delete :todos todo-id "admin"))))
      (be-delete :todos `((:todos :name :eq ,todo-name)) "admin")
      (be-delete :users `((:users :name :eq ,actor)) "admin"))))

(test row-role-holder-forced-roles-do-not-trip
  "Neither force-added role trips the gate. The actor updates
through a held todo-users grant rather than an attached actor
exclusive, submits a list omitting both forced roles, and admin
plus the actor's exclusive are present afterward. The mandatory
second pass then detaches admin from the row and repeats the
update: the reattachment succeeds without a validation error —
the focused proof that the forced-admin exemption is
load-bearing (an implementation without it would pass every other
test because admin is normally already attached)."
  (let ((actor "rrh-forced-actor")
        (todo-name "rrh-forced-todo"))
    (th-make-user actor :roles '("todo-users"))
    (unwind-protect
      (let ((todo-id (be-insert :todos `(:name ,todo-name) "admin"
                       :roles '("admin" "todo-users")))
            (actor-exclusive (a:exclusive-role-for actor)))
        ;; First pass: omit both forced roles; both reattach.
        (be-update :todos todo-id `(:name ,todo-name) actor
          :roles '("todo-users"))
        (let ((roles (th-rrh-row-roles todo-id)))
          (is-true (member "admin" roles :test 'equal))
          (is-true (member actor-exclusive roles :test 'equal)))
        ;; Second pass (mandatory): detach admin, repeat, verify the
        ;; force reattach still passes the gate. The actor's held
        ;; todo-users still supplies update permission.
        (a:remove-resource-role *rbac* (id-to-resource-name todo-id)
          "admin")
        (is-false (member "admin" (th-rrh-row-roles todo-id)
                    :test 'equal))
        (be-update :todos todo-id `(:name ,todo-name) actor
          :roles '("todo-users"))
        (let ((roles (th-rrh-row-roles todo-id)))
          (is-true (member "admin" roles :test 'equal))
          (is-true (member actor-exclusive roles :test 'equal)))
        (is-true (uuid-p (be-delete :todos todo-id "admin"))))
      (be-delete :todos `((:todos :name :eq ,todo-name)) "admin")
      (be-delete :users `((:users :name :eq ,actor)) "admin"))))

(test row-role-holder-admin-bypass
  "The admin-holder bypass mirrors fr11-admin-holder-can-grant-unheld-role
on the row side: a second admin-role holder who does not hold
role-creator attaches it to a todo row."
  (let ((actor "rrh-admin-actor")
        (todo-name "rrh-admin-todo"))
    (th-make-user actor)
    (a:add-user-role *rbac* actor "admin")
    (unwind-protect
      (let ((todo-id (be-insert :todos `(:name ,todo-name) "admin")))
        (is-false (a:user-has-role *rbac* actor "role-creator"))
        (be-update :todos todo-id `(:name ,todo-name) actor
          :roles '("public" "role-creator"))
        (is-true (member "role-creator" (th-rrh-row-roles todo-id)
                    :test 'equal))
        (is-true (uuid-p (be-delete :todos todo-id "admin"))))
      (be-delete :todos `((:todos :name :eq ,todo-name)) "admin")
      (be-delete :users `((:users :name :eq ,actor)) "admin"))))

(test fr12-non-admin-cannot-delete-admin
  "Non-admin be-delete :users on admin signals; admin still exists."
  (let ((actor "fr12-actor"))
    (th-make-user actor :roles '("todo-users" "user-creator"))
    (unwind-protect
      (progn
        (signals validation-error
          (be-delete :users '((:users :name :eq "admin")) actor))
        (is-true (a:get-id *rbac* "users" "admin")))
      (be-delete :users `((:users :name :eq ,actor)) "admin"))))

(test fr12-non-admin-cannot-delete-guest
  "Non-admin be-delete :users on guest signals."
  (let ((actor "fr12-guest-actor"))
    (th-make-user actor :roles '("todo-users" "user-creator"))
    (unwind-protect
      (progn
        (signals validation-error
          (be-delete :users '((:users :name :eq "guest")) actor))
        (is-true (a:get-id *rbac* "users" "guest")))
      (be-delete :users `((:users :name :eq ,actor)) "admin"))))

(test fr12-non-admin-cannot-change-admin-password-or-name
  "Non-admin be-update :users on admin with a new :password signals
and admin login still works with the old password; a new :name
signals too."
  (let ((actor "fr12-pass-actor"))
    (th-make-user actor :roles '("todo-users" "user-creator"))
    (unwind-protect
      (progn
        (signals validation-error
          (be-update :users
            '((:users :name :eq "admin"))
            '(:password "hacked-password-1")
            actor))
        (is-true (a:login *rbac* "admin" (u:getenv "ADMIN_PASSWORD")))
        (signals validation-error
          (be-update :users
            '((:users :name :eq "admin"))
            '(:name "hacked-admin")
            actor))
        (is-true (a:get-id *rbac* "users" "admin")))
      (be-delete :users `((:users :name :eq ,actor)) "admin"))))

(test fr12-non-admin-cannot-set-guest-roles
  "Non-admin be-update :users on guest with keyword :roles including
settings signals (the D1 theme leak via the form, closed from this
side too)."
  (let ((actor "fr12-guest-roles-actor"))
    (th-make-user actor :roles '("todo-users" "user-creator"))
    (unwind-protect
      (signals validation-error
        (be-update :users
          '((:users :name :eq "guest"))
          '(:name "guest" :password nil :email "no-email")
          actor
          :roles '("public" "settings")))
      (be-delete :users `((:users :name :eq ,actor)) "admin"))))

(test fr12-protected-users-env-var
  "PROTECTED_USERS bound to a user's name: non-admin be-update on
that user signals; unbound, the same call succeeds. The actor needs
creator roles on :users to reach the gate (a guest fails earlier on
the permission check, which is not what this test pins)."
  (let ((actor "fr12-env-actor")
        (target "fr12-env-target"))
    (th-make-user actor :roles '("todo-users" "user-creator"))
    (th-make-user target)
    (unwind-protect
      (progn
        (sb-posix:putenv (format nil "PROTECTED_USERS=~a" target))
        (signals validation-error
          (be-update :users
            `((:users :name :eq ,target))
            `(:name ,target :password nil :email "no-email")
            actor))
        (sb-posix:putenv "PROTECTED_USERS=")
        (be-update :users
          `((:users :name :eq ,target))
          `(:name ,target :password nil :email "no-email")
          actor))
      (sb-posix:putenv "PROTECTED_USERS=")
      (be-delete :users `((:users :name :eq ,actor)) "admin")
      (be-delete :users `((:users :name :eq ,target)) "admin"))))

(test fr12-non-admin-cannot-edit-public-role
  "Non-admin be-update :roles on public adding create to
:permissions signals; public's permission set unchanged."
  (let ((actor "fr12-role-actor"))
    (th-make-user actor :roles '("todo-users" "role-creator"))
    (unwind-protect
      (let ((before (a:list-role-permission-names *rbac* "public")))
        (signals validation-error
          (be-update :roles
            '((:roles :name :eq "public"))
            '(:permissions ("read" "create" "update" "delete"))
            actor))
        (is (equal before (a:list-role-permission-names *rbac* "public"))))
      (be-delete :users `((:users :name :eq ,actor)) "admin"))))

(test fr12-non-admin-cannot-delete-logged-in
  "Non-admin be-delete :roles on logged-in signals."
  (let ((actor "fr12-li-actor"))
    (th-make-user actor :roles '("todo-users" "role-creator"))
    (unwind-protect
      (progn
        (signals validation-error
          (be-delete :roles '((:roles :name :eq "logged-in")) actor))
        (is-true (a:get-id *rbac* "roles" "logged-in")))
      (be-delete :users `((:users :name :eq ,actor)) "admin"))))

(test fr12-model-declared-role-editable
  "Non-admin be-update :roles on a model-declared role (ai-user)
succeeds — the gate is the list, not the type."
  (let ((actor "fr12-model-role-actor"))
    (th-make-user actor :roles '("todo-users" "role-creator"))
    (unwind-protect
      (progn
        (be-update :roles
          '((:roles :name :eq "ai-user"))
          '(:permissions ("read" "create" "update" "delete"))
          actor)
        ;; restore
        (be-update :roles
          '((:roles :name :eq "ai-user"))
          '(:permissions ("read"))
          "admin"))
      (be-delete :users `((:users :name :eq ,actor)) "admin"))))

(test fr12-non-admin-cannot-delete-read-permission
  "Non-admin be-delete :permissions on read signals."
  (let ((actor "fr12-perm-actor"))
    (th-make-user actor :roles '("todo-users" "permission-creator"))
    (unwind-protect
      (progn
        (signals validation-error
          (be-delete :permissions
            '((:permissions :name :eq "read"))
            actor))
        (is-true (a:get-id *rbac* "permissions" "read")))
      (be-delete :users `((:users :name :eq ,actor)) "admin"))))

(test fr12-admin-exempt
  "Admin be-update :users on guest still succeeds (the FR-11 guest
round-trip covers guest); here admin changes admin's own email."
  (let ((id (a:get-id *rbac* "users" "admin")))
    (be-update :users
      '((:users :name :eq "admin"))
      '(:name "admin" :password nil :email "no-email")
      "admin")
    (is (equal id (a:get-id *rbac* "users" "admin")))))

;; Built-in admin invariant: the user named admin always keeps the
;; admin role and cannot be deleted, by any actor including itself.
;; With a permanent root admin, second admins may demote themselves
;; or each other freely — no last-admin counting.

(test admin-keeps-admin-role
  "Admin stripping its own admin role via keyword :roles signals,
and admin still holds admin. Destructive on failure, so the cleanup
re-grants the role."
  (unwind-protect
    (progn
      (signals validation-error
        (be-update :users
          '((:users :name :eq "admin"))
          '(:name "admin" :password nil :email "no-email")
          "admin"
          :roles '("public")))
      (is-true (a:user-has-role *rbac* "admin" "admin")))
    (unless (a:user-has-role *rbac* "admin" "admin")
      (a:add-user-role *rbac* "admin" "admin"))))

(test admin-keeps-admin-role-data-plist
  "The same strip sent as data-plisted :roles (the update-join-tables
path) signals too, and admin still holds admin."
  (unwind-protect
    (progn
      (signals validation-error
        (be-update :users
          '((:users :name :eq "admin"))
          '(:name "admin" :password nil :email "no-email"
            :roles ("public"))
          "admin"))
      (is-true (a:user-has-role *rbac* "admin" "admin")))
    (unless (a:user-has-role *rbac* "admin" "admin")
      (a:add-user-role *rbac* "admin" "admin"))))

(test second-admin-can-demote-self
  "A second admin removing its own admin role succeeds — only the
user named admin is pinned."
  (let ((user "demote-self-admin"))
    (th-make-user user)
    (a:add-user-role *rbac* user "admin")
    (unwind-protect
      (progn
        (be-update :users
          `((:users :name :eq ,user))
          `(:name ,user :password nil :email "no-email")
          user
          :roles '("public"))
        (is-false (a:user-has-role *rbac* user "admin")))
      (be-delete :users `((:users :name :eq ,user)) "admin"))))

(test fr12-second-admin-cannot-edit-admin-record
  "FR-12 stays name-based: a second admin's be-update :users on the
admin record signals (the settled decision — a second admin is not
the user named admin for record protection)."
  (let ((user "fr12-second-admin"))
    (th-make-user user)
    (a:add-user-role *rbac* user "admin")
    (unwind-protect
      (progn
        (signals validation-error
          (be-update :users
            '((:users :name :eq "admin"))
            '(:name "admin" :password nil :email "no-email")
            user))
        (is-true (a:get-id *rbac* "users" "admin")))
      (be-delete :users `((:users :name :eq ,user)) "admin"))))

(test admin-cannot-be-deleted
  "Admin deleting itself signals, and admin still exists. The gate
fires in be-delete before any deletion runs, so the assertion is
safe; this test runs last in the block because a failure here cannot
be repaired inside the suite."
  (signals validation-error
    (be-delete :users '((:users :name :eq "admin")) "admin"))
  (is-true (a:get-id *rbac* "users" "admin")))

(test allowed-values-for-field-excludes-other-users-exclusives
  "The :users :roles palette never contains another user's
name:exclusive role — the RBAC layer rejects such assignments, so
they must not be offered."
  (let ((user-a "excl-palette-user-a")
        (user-b "excl-palette-user-b"))
    (th-make-user user-a)
    (th-make-user user-b)
    (unwind-protect
      (let* ((roles (getf (allowed-values :users "admin") :roles))
             (exclusives (list (a:exclusive-role-for user-a)
                               (a:exclusive-role-for user-b))))
        (is-false (member (first exclusives) roles :test 'equal))
        (is-false (member (second exclusives) roles :test 'equal))
        ;; Any future exclusive leak fails, not just these two.
        (is-false (some #'exclusive-role-p roles))
        ;; A shared role is still assignable.
        (is-true (member "public" roles :test 'equal)))
      (be-delete :users `((:users :name :eq ,user-a)) "admin")
      (be-delete :users `((:users :name :eq ,user-b)) "admin"))))

(test allowed-values-for-field-prefers-source-all
  "When :source-all is present, allowed-values-for-field uses its
:table/:column rather than :source. Temporarily points :todos :tags
:source-all at :users while :source stays on :tags."
  (let* ((field (u:tree-get *compiled-model* :todos :fields :tags))
         (orig-all (getf field :source-all)))
    (be-insert :tags '(:name "src-all-tag-a") "admin")
    (be-insert :tags '(:name "src-all-tag-b") "admin")
    (unwind-protect
         (progn
           (setf (getf field :source-all)
                 '(:view :users :table :users :column :name :agg :list))
           (let ((vals (allowed-values-for-field :todos :tags "admin")))
             (is-true (member "admin" vals :test #'equal))
             (is-false (member "src-all-tag-a" vals :test #'equal))
             (is-false (member "src-all-tag-b" vals :test #'equal))))
      (setf (getf field :source-all) orig-all)
      (ignore-errors
        (be-delete :tags '((:tags :name :eq "src-all-tag-a")) "admin"))
      (ignore-errors
        (be-delete :tags '((:tags :name :eq "src-all-tag-b")) "admin")))))

(test allowed-values-for-field-falls-back-to-source
  "When :source-all is absent, allowed-values-for-field uses :source."
  (let* ((field (u:tree-get *compiled-model* :todos :fields :tags))
         (orig-all (getf field :source-all)))
    (be-insert :tags '(:name "src-fallback-tag") "admin")
    (unwind-protect
         (progn
           (setf (getf field :source-all) nil)
           (let ((vals (allowed-values-for-field :todos :tags "admin")))
             (is-true (member "src-fallback-tag" vals :test #'equal))))
      (setf (getf field :source-all) orig-all)
      (ignore-errors
        (be-delete :tags '((:tags :name :eq "src-fallback-tag"))
                   "admin")))))

(test valid-user-roles-allows-exclusive-sharing
  "A user can assign another user's exclusive role for sharing."
  (let ((user "share-test-user")
        (other "share-test-other"))
    (th-make-user user :roles '("todo-users"))
    (th-make-user other)
    (unwind-protect
      (let ((other-exclusive (a:exclusive-role-for other)))
        ;; User can assign other's exclusive role
        (is (null (valid-user-roles user
                     (list "public" other-exclusive))))
        ;; User can assign own roles
        (is (null (valid-user-roles user '("todo-users" "public"))))
        ;; User CANNOT assign roles they don't have (non-exclusive)
        (signals validation-error
          (valid-user-roles user '("some-random-role")))
        ;; Admin can assign anything
        (is (null (valid-user-roles "admin"
                     (list "todo-users" other-exclusive)))))
      ;; Cleanup
      (be-delete :users `((:users :name :eq ,user)) "admin")
      (be-delete :users `((:users :name :eq ,other)) "admin"))))

(test valid-user-roles-blocks-system-exclusives
  "Users cannot assign admin:exclusive or guest:exclusive."
  (let ((user "block-excl-user"))
    (th-make-user user :roles '("todo-users"))
    (unwind-protect
      (progn
        ;; admin:exclusive is NOT shareable even though it matches pattern
        (signals validation-error
          (valid-user-roles user '("admin:exclusive")))
        ;; guest:exclusive is NOT shareable
        (signals validation-error
          (valid-user-roles user '("guest:exclusive"))))
      ;; Cleanup
      (be-delete :users `((:users :name :eq ,user)) "admin"))))

(test show-roles-p-non-admin
  "show-roles-p returns t for non-base, non-suppressed types on the
  add/update forms only — nil on :list-form (list views carry no
  Roles column)."
  (let ((user "show-roles-user"))
    (th-make-user user :roles '("todo-users"))
    (unwind-protect
      (progn
        ;; List views show no Roles column, for any user
        (is-false (show-roles-p :todos :list-form user))
        (is-false (show-roles-p :todos :list-form "admin"))
        ;; Add/update forms keep the Roles checkbox-list
        (is-true (show-roles-p :todos :add-form user))
        (is-true (show-roles-p :todos :update-form "admin")))
      ;; Cleanup
      (be-delete :users `((:users :name :eq ,user)) "admin"))))

(test show-roles-p-base-types
  "show-roles-p returns nil for base types, and for :list-form on
  non-base types (the form gate: base types never had the injection;
  non-base types stop injecting on the list view)."
  (is-false (show-roles-p :users :list-form "admin"))
  (is-false (show-roles-p :roles :list-form "admin"))
  (is-false (show-roles-p :todos :list-form "admin")))

(test fe-fields-roles-form-placement
  "The synthetic :roles field appears on the add/update form schemas
  only — never :list-form. allowed-values keeps its :roles palette
  (the Add form seeds from it), and :users' real :roles M2M field
  stays in the list form."
  ;; No synthetic roles in the list-form schema
  (is-false (getf (getf (fe-fields :todos "admin") :list-form) :roles))
  ;; Add and update forms keep it
  (is-true (getf (getf (fe-fields :todos "admin") :add-form) :roles))
  (is-true (getf (getf (fe-fields :todos "admin") :update-form) :roles))
  ;; Palette untouched (Add form depends on it)
  (is-true (getf (allowed-values :todos "admin") :roles))
  ;; :users' real M2M field still listed
  (is-true (getf (getf (fe-fields :users "admin") :list-form) :roles)))

(test be-list-records-lack-roles
  "be-list :records on a non-base type carry no synthetic :roles key
  (the list view attaches roles to no record)."
  (is-false (some (lambda (r) (getf r :roles))
                  (getf (be-list :todos "admin") :records))))

(test add-roles-to-view-filters-creator-exclusive
  "add-roles-to-view filters out admin and creator's exclusive role
  (asserted on the update-form record: list records carry no roles)."
  (let ((user "filter-excl-user")
        (todo-name "filter-excl-todo"))
    (th-make-user user :roles '("todo-users"))
    ;; Clean up any previous test data
    (be-delete :todos `((:todos :name :eq ,todo-name)) "admin")
    (unwind-protect
      (let* ((todo-id (be-insert :todos
                       `(:name ,todo-name) user
                       :roles '("public")))
             (record (getf (be-rec todo-id user
                          :form :update-form :type-key :todos)
                          :record))
             (roles (getf record :roles)))
        (is-true (member "public" roles :test 'equal))
        ;; Admin is filtered out
        (is-false (member "admin" roles :test 'equal))
        ;; Creator's exclusive role is filtered out
        (is-false
          (member (a:exclusive-role-for user) roles :test 'equal))
        ;; Cleanup
        (be-delete :todos todo-id "admin"))
      ;; Cleanup
      (be-delete :users `((:users :name :eq ,user)) "admin")
      (be-delete :todos `((:todos :name :eq ,todo-name)) "admin"))))

(test list-result-includes-type-roles
  "list-result includes :type-roles from the compiled model."
  (let ((result (list-result :todos "admin" :list-form)))
    (is-true (member "todo-users"
                     (getf result :type-roles)
                     :test 'equal))))

;;
;; END Form Roles tests
;;

;;
;; BEGIN Phase A (id-first paging) tests
;;

(test phase-a-total-count-present
  "be-list response always includes :total."
  (let ((result (be-list :roles "admin")))
    (is-true (getf result :total))
    (is (integerp (getf result :total)))))

(test phase-a-limit-returns-correct-page-size
  "LIMIT returns exactly the requested number of records (when enough exist)."
  (let ((result (be-list :roles "admin" :limit 3)))
    (is (= 3 (length (getf result :records))))
    (is (>= (getf result :total) 3))))

(test phase-a-limit-nil-returns-all
  "LIMIT nil returns all matching rows (backward compat)."
  (let* ((total (getf (be-list :roles "admin" :limit nil) :total))
         (records (getf (be-list :roles "admin" :limit nil) :records)))
    (is (= total (length records)))))

(test phase-a-offset-skips-records
  "OFFSET skips the first N records."
  (let* ((page0 (getf (be-list :roles "admin" :limit 5 :offset 0) :records))
         (page1 (getf (be-list :roles "admin" :limit 5 :offset 5) :records))
         (ids0 (mapcar (lambda (r) (getf r :id)) page0))
         (ids1 (mapcar (lambda (r) (getf r :id)) page1)))
    ;; No overlap between page 0 and page 1
    (is (= 5 (length ids0)))
    (is (= 5 (length ids1)))
    (is-false (intersection ids0 ids1 :test #'equal))))

(test phase-a-total-matches-unfiltered
  ":total equals the count of all rows the user can see (no user filters)."
  (let* ((result (be-list :roles "admin" :limit 1))
         (total (getf result :total))
         (all-records (getf (be-list :roles "admin" :limit nil) :records)))
    (is (= total (length all-records)))))

(test phase-a-total-matches-filtered
  ":total equals the count of rows matching the filter (before paging)."
  (let* ((admin-role-id (a:get-id *rbac* "roles" "admin"))
         (result (be-list :roles "admin"
                   :limit 1
                   :filters `((:roles :id :eq ,admin-role-id))))
         (total (getf result :total))
         (all-matching (getf (be-list :roles "admin"
                               :limit nil
                               :filters `((:roles :id :eq ,admin-role-id)))
                             :records)))
    (is (= total (length all-matching)))
    (is (= 1 total))))

(test phase-a-empty-page-when-offset-too-high
  "OFFSET beyond total returns empty records with correct :total."
  (let* ((total (getf (be-list :roles "admin" :limit nil) :total))
         (result (be-list :roles "admin" :limit 5 :offset (* 10 total))))
    (is (null (getf result :records)))
    (is (= total (getf result :total)))))

(test phase-a-sort-ascending
  "ORDER BY :asc produces ascending order on a sortable column."
  (be-insert :todos '(:name "Charlie" :points 30) "admin")
  (be-insert :todos '(:name "Alice" :points 10) "admin")
  (be-insert :todos '(:name "Bob" :points 20) "admin")
  (unwind-protect
    (let ((names (mapcar
                   (lambda (r) (getf r :name))
                   (getf (be-list :todos "admin"
                           :limit 100
                           :sort (list :name :asc))
                     :records))))
      (is (equal names (sort (copy-seq names) #'string<))))
    ;; Cleanup
    (loop for r in (getf (be-list :todos "admin") :records)
          do (be-delete :todos (getf r :id) "admin"))))

(test phase-a-sort-descending
  "ORDER BY :desc produces descending order on a sortable column."
  (be-insert :todos '(:name "Charlie" :points 30) "admin")
  (be-insert :todos '(:name "Alice" :points 10) "admin")
  (be-insert :todos '(:name "Bob" :points 20) "admin")
  (unwind-protect
    (let ((names (mapcar
                   (lambda (r) (getf r :name))
                   (getf (be-list :todos "admin"
                           :limit 100
                           :sort (list :name :desc))
                     :records))))
      (is (equal names (sort (copy-seq names) #'string>))))
    ;; Cleanup
    (loop for r in (getf (be-list :todos "admin") :records)
          do (be-delete :todos (getf r :id) "admin"))))

(test phase-a-default-sort-by-id
  "Without explicit sort, results are ordered by id (stable default)."
  (let ((ids (mapcar
               (lambda (r) (getf r :id))
               (getf (be-list :roles "admin" :limit 100) :records))))
    ;; IDs should be in ascending order (the default ORDER BY id).
    (is (equal ids (sort (copy-seq ids) #'string<)))))

(test phase-a-clamp-limit
  "LIMIT is clamped to +max-limit+ (200)."
  ;; Requesting a huge limit should not error and should return at most
  ;; +max-limit+ records.
  (let ((result (be-list :roles "admin" :limit 1000000)))
    (is (<= (length (getf result :records)) +max-limit+))))

(test phase-a-limit-default-is-20
  "Default LIMIT (omitting the keyword) is 20."
  (let ((result (be-list :roles "admin")))
    (is (<= (length (getf result :records)) 20))))

(test phase-a-todos-paging-with-data
  "Paging works on user-defined types with actual data."
  (let ((prefix "phase-a-paging-")
        (count 8))
    ;; Clean up any stale data
    (loop with old = (getf
                       (be-list-column :todos :name "admin"
                         :filters `((:todos :name :like ,(format nil "~a%" prefix))))
                       :records)
      for id in old do (be-delete :todos id "admin"))
    ;; Insert test data
    (loop for i from 1 to count
      do (be-insert :todos
           `(:name ,(format nil "~a~2,'0d" prefix i))
           "admin" :roles '("admin")))
    ;; Page through all records
    (unwind-protect
      (let* ((page1 (be-list :todos "admin"
                     :limit 3 :offset 0
                     :filters `((:todos :name :like ,(format nil "~a%" prefix)))))
             (page2 (be-list :todos "admin"
                     :limit 3 :offset 3
                     :filters `((:todos :name :like ,(format nil "~a%" prefix)))))
             (page3 (be-list :todos "admin"
                     :limit 3 :offset 6
                     :filters `((:todos :name :like ,(format nil "~a%" prefix))))))
        (is (= 3 (length (getf page1 :records))))
        (is (= 3 (length (getf page2 :records))))
        (is (= 2 (length (getf page3 :records))))
        (is (= count (getf page1 :total)))
        (is (= count (getf page2 :total)))
        (is (= count (getf page3 :total)))
        ;; Pages don't overlap
        (let ((ids1 (mapcar (lambda (r) (getf r :id)) (getf page1 :records)))
              (ids2 (mapcar (lambda (r) (getf r :id)) (getf page2 :records)))
              (ids3 (mapcar (lambda (r) (getf r :id)) (getf page3 :records))))
          (is-false (intersection ids1 ids2 :test #'equal))
          (is-false (intersection ids1 ids3 :test #'equal))
          (is-false (intersection ids2 ids3 :test #'equal))))
      ;; Cleanup
      (loop with old = (getf
                         (be-list-column :todos :name "admin"
                           :filters `((:todos :name :like ,(format nil "~a%" prefix))))
                         :records)
        for id in old do (be-delete :todos id "admin")))))

(test phase-a-join-filter-pushdown
  "Join-table filters are pushed into Phase A (correct page size + total)."
  ;; This test uses the test-model fixture which has :todos with tags (M2M).
  ;; We filter on :tags (a joined table) and verify that the page contains
  ;; the correct number of records and the total matches.
  (let ((todo-prefix "phase-a-join-")
        (tag-name "phase-a-join-tag"))
    ;; Clean up
    (loop with old = (getf
                       (be-list-column :todos :name "admin"
                         :filters `((:todos :name :like ,(format nil "~a%" todo-prefix))))
                       :records)
      for id in old do (be-delete :todos id "admin"))
    (be-delete :tags `((:tags :name :eq ,tag-name)) "admin")
    (unwind-protect
      (let ((tag-id (be-insert :tags `(:name ,tag-name) "admin"
                      :roles '("admin"))))
        ;; Insert 5 todos with the tag, 3 without
        (loop for i from 1 to 5
          do (be-insert :todos
               `(:name ,(format nil "~a~2,'0d" todo-prefix i)
                  :tags (,tag-name))
               "admin" :roles '("admin")))
        (loop for i from 6 to 8
          do (be-insert :todos
               `(:name ,(format nil "~a~2,'0d" todo-prefix i))
               "admin" :roles '("admin")))
        ;; Filter on tag name — should find exactly 5
        (let ((result (be-list :todos "admin"
                        :limit 3
                        :filters `((:todos :name :like ,(format nil "~a%" todo-prefix))
                                   (:tags :name :eq ,tag-name)))))
          (is (= 3 (length (getf result :records))))
          (is (= 5 (getf result :total))))
        ;; Page 2 of the filtered set
        (let ((result (be-list :todos "admin"
                        :limit 3 :offset 3
                        :filters `((:todos :name :like ,(format nil "~a%" todo-prefix))
                                   (:tags :name :eq ,tag-name)))))
          (is (= 2 (length (getf result :records))))
          (is (= 5 (getf result :total)))))
      ;; Cleanup
      (loop with old = (getf
                         (be-list-column :todos :name "admin"
                           :filters `((:todos :name :like ,(format nil "~a%" todo-prefix))))
                         :records)
        for id in old do (be-delete :todos id "admin"))
      (be-delete :tags `((:tags :name :eq ,tag-name)) "admin"))))

(test phase-a-count-query-agreement
  "The :total count always matches the ID count from the same predicates
without LIMIT/OFFSET."
  ;; Insert some data, then verify that total == full count for various
  ;; filter combinations.
  (let ((prefix "phase-a-agree-"))
    (loop with old = (getf
                       (be-list-column :todos :name "admin"
                         :filters `((:todos :name :like ,(format nil "~a%" prefix))))
                       :records)
      for id in old do (be-delete :todos id "admin"))
    (unwind-protect
      (progn
        (loop for i from 1 to 6
          do (be-insert :todos
               `(:name ,(format nil "~a~2,'0d" prefix i))
               "admin" :roles '("admin")))
        ;; No filter, paged
        (let* ((paged (be-list :todos "admin"
                        :limit 2
                        :filters `((:todos :name :like ,(format nil "~a%" prefix)))))
               (full (be-list :todos "admin"
                       :limit nil
                       :filters `((:todos :name :like ,(format nil "~a%" prefix))))))
          (is (= (getf paged :total) (length (getf full :records)))))
        ;; With name filter
        (let* ((paged (be-list :todos "admin"
                        :limit 1
                        :filters `((:todos :name :eq ,(format nil "~a~2,'0d" prefix 1)))))
               (full (be-list :todos "admin"
                       :limit nil
                       :filters `((:todos :name :eq ,(format nil "~a~2,'0d" prefix 1))))))
          (is (= (getf paged :total) (length (getf full :records)))))
        ;; With LIKE filter
        (let* ((paged (be-list :todos "admin"
                        :limit 2 :offset 2
                        :filters `((:todos :name :like ,(format nil "~a0%" prefix)))))
               (full (be-list :todos "admin"
                       :limit nil
                       :filters `((:todos :name :like ,(format nil "~a0%" prefix))))))
          (is (= (getf paged :total) (length (getf full :records))))))
      ;; Cleanup
      (loop with old = (getf
                         (be-list-column :todos :name "admin"
                           :filters `((:todos :name :like ,(format nil "~a%" prefix))))
                         :records)
        for id in old do (be-delete :todos id "admin")))))

(test phase-a-compile-time-sql-generated
  "enrich-views generates :phase-a-base-sql and :phase-a-join-sql."
  (let ((base (u:tree-get *compiled-model* :todos :views :main :phase-a-base-sql))
         (join (u:tree-get *compiled-model* :todos :views :main :phase-a-join-sql)))
    (is-true base)
    (is-true join)
    (is (search "select rt_todos.id from rt_todos" base :test #'char-equal))
    (is (search "select distinct rt_todos.id from rt_todos" join :test #'char-equal))
    (is (search " join " join :test #'char-equal))))

;;
;; END Phase A tests
;;

;;
;; BEGIN Phase B tests
;;
;; Phase B hydrates only the IDs selected by Phase A. It applies no
;; filters beyond WHERE id IN (...). Record order matches the Phase A
;; ID order. See workbench/list-plan/03-phase-b-hydrate.org.
;;

(test phase-b-hydrate-exact-id-set
  "Phase B returns exactly the records for the IDs from Phase A, no more, no
fewer."
  (let ((prefix "pb-ex-"))
    (loop with old = (getf
                       (be-list-column :todos :name "admin"
                         :filters `((:todos :name :like ,(format nil "~a%" prefix))))
                       :records)
      for id in old do (be-delete :todos id "admin"))
    (unwind-protect
      (progn
        (loop for i from 1 to 5
          do (be-insert :todos
               `(:name ,(format nil "~a~2,'0d" prefix i))
               "admin" :roles '("admin")))
        (let* ((filter `((:todos :name :like ,(format nil "~a%" prefix))))
               (result (be-list :todos "admin"
                         :limit 3 :filters filter))
               (records (getf result :records)))
          (is (= 3 (length records)))
          (is (= 5 (getf result :total)))
          (loop for r in records
            do (is (u:starts-with (getf r :name) prefix)))))
      (loop with old = (getf
                         (be-list-column :todos :name "admin"
                           :filters `((:todos :name :like ,(format nil "~a%" prefix))))
                         :records)
        for id in old do (be-delete :todos id "admin")))))

(test phase-b-no-extra-filters
  "Phase B does not re-apply filters. When Phase A selects 3 IDs, Phase B
hydrates exactly those 3, even if other records exist."
  (let ((prefix "pb-nf-"))
    (loop with old = (getf
                       (be-list-column :todos :name "admin"
                         :filters `((:todos :name :like ,(format nil "~a%" prefix))))
                       :records)
      for id in old do (be-delete :todos id "admin"))
    (unwind-protect
      (progn
        (loop for i from 1 to 10
          do (be-insert :todos
               `(:name ,(format nil "~a~2,'0d" prefix i))
               "admin" :roles '("admin")))
        (let* ((filter `((:todos :name :like ,(format nil "~a%" prefix))))
               (result (be-list :todos "admin"
                         :limit 3 :filters filter)))
          (is (= 3 (length (getf result :records))))
          (is (= 10 (getf result :total)))))
      (loop with old = (getf
                         (be-list-column :todos :name "admin"
                           :filters `((:todos :name :like ,(format nil "~a%" prefix))))
                         :records)
        for id in old do (be-delete :todos id "admin")))))

(test phase-b-preserves-phase-a-order
  "Phase B output order matches the Phase A ID order, not the
database's natural row order."
  (let ((prefix "pb-or-"))
    (loop with old = (getf
                       (be-list-column :todos :name "admin"
                         :filters `((:todos :name :like ,(format nil "~a%" prefix))))
                       :records)
      for id in old do (be-delete :todos id "admin"))
    (unwind-protect
      (progn
        (loop for i from 5 downto 1
          do (be-insert :todos
               `(:name ,(format nil "~a~2,'0d" prefix i))
               "admin" :roles '("admin")))
        (let* ((filter `((:todos :name :like ,(format nil "~a%" prefix))))
               (result (be-list :todos "admin"
                         :limit 5
                         :sort '(:name :asc)
                         :filters filter))
               (names (mapcar (lambda (r) (getf r :name))
                       (getf result :records))))
          (is (= 5 (length names)))
          (is (equal (format nil "~a01" prefix) (first names)))
          (is (equal (format nil "~a05" prefix) (fifth names)))))
      (loop with old = (getf
                         (be-list-column :todos :name "admin"
                           :filters `((:todos :name :like ,(format nil "~a%" prefix))))
                         :records)
        for id in old do (be-delete :todos id "admin")))))

(test phase-b-m2m-fanout-collapse
  "Phase B collapses fan-out from multiple M2M joiners into one record per ID.
Uses m2m-test fixture with two join tables.  No-ops when :items is not in the
compiled model (e.g. test-model)."
  (if (u:tree-get *compiled-model* :items)
    (let ((prefix "pb-m2m-"))
    (loop with old = (getf
                       (be-list-column :items :name "admin"
                         :filters `((:items :name :like ,(format nil "~a%" prefix))))
                       :records)
      for id in old do (be-delete :items id "admin"))
    (unwind-protect
      (progn
        (be-insert :items
          `(:name ,(format nil "~a01" prefix) :tags ("red" "blue"))
          "admin" :roles '("m2m-users"))
        (be-insert :items
          `(:name ,(format nil "~a02" prefix) :tags ("green"))
          "admin" :roles '("m2m-users"))
        (be-insert :items
          `(:name ,(format nil "~a03" prefix)
             :tags ("red" "blue" "green"))
          "admin" :roles '("m2m-users"))
        (let* ((filter `((:items :name :like ,(format nil "~a%" prefix))))
               (result (be-list :items "admin"
                         :limit 10 :filters filter))
               (records (getf result :records)))
          (is (= 3 (length records)))
          (is (= 3 (getf result :total)))
          (loop for r in records
            do (is (stringp (getf r :name))))
          (let ((item3 (find (format nil "~a03" prefix)
                        records
                        :key (lambda (r) (getf r :name))
                        :test #'equal)))
            (is-true item3)
            (is (= 3 (length (getf item3 :tags)))))))
      (loop with old = (getf
                         (be-list-column :items :name "admin"
                           :filters `((:items :name :like ,(format nil "~a%" prefix))))
                         :records)
        for id in old do (be-delete :items id "admin"))))
    (pass "No :items type in this model")))

;;
;; END Phase B tests
;;

;;
;; Landing page fallback
;;

(test be-landing-page-fallback-skips-builtins
  "be-landing-page's fallback picks the first author-defined
type, not a built-in one. :secrets is :built-in t :base nil, so
the old not-base-type-p predicate matched it for every
settings-role user (admin included); built-in-p skips it."
  (is (eq (be-landing-page "admin") :todos))
  (is-false (built-in-p (be-landing-page "admin"))))

(test be-landing-page-fallback-settings-role-user
  "A user holding the settings role still lands on the first
author-defined type: :secrets is visible to them, and the
fallback must skip it anyway. Needs todo-users too — :todos is
type-role gated on test-model, and without it :secrets is not
ahead of an author type the user can see (probe-verified:
settings-only sees just the five built-ins)."
  (let ((user "lp-settings-user"))
    (th-make-user user :roles '("settings" "todo-users"))
    (unwind-protect
      (is (eq (be-landing-page user) :todos))
      (ignore-errors
        (be-delete :users
          `((:users :name :eq ,user)) "admin")))))

;;
;; insert-normal resource-leak regression tests
;;

(defun th-bt-call-with-stubs (bindings thunk)
  "Install symbol-function stubs from BINDINGS — a list of
(function-name lambda) entries — for the duration of THUNK,
restoring the real definitions on every exit including a signal
(the th-al-call-with-stubs shape, kept local because
backend-tests.lisp loads before action-log-tests.lisp)."
  (let ((saved nil))
    (unwind-protect
        (progn
          (dolist (binding bindings)
            (let ((fn (first binding))
                  (lambda (second binding)))
              (push (cons fn (symbol-function fn)) saved)
              (setf (symbol-function fn) lambda)))
          (funcall thunk))
      (dolist (pair saved)
        (setf (symbol-function (car pair)) (cdr pair))))))

(defmacro th-bt-with-stubs (bindings &body body)
  "Run BODY with symbol-function stubs installed. BINDINGS is a
literal list of (function-name lambda) pairs."
  `(th-bt-call-with-stubs ,bindings (lambda () ,@body)))

(defun th-bt-resource-role-count (uuid)
  "Count of resource_roles rows linked to the resource with UUID."
  (car (query "select count(*) from resource_roles where resource_id = $1"
          :params (list uuid)
          :result-type :column)))

(defun th-bt-row-count (table column uuid)
  "Count of TABLE rows whose COLUMN equals UUID."
  (car (query (format nil "select count(*) from ~a where ~a = $1"
                 table column)
          :params (list uuid)
          :result-type :column)))

(defun th-bt-remove-resource-if-present (resource-name)
  "Remove RESOURCE-NAME only when it still resolves: a failed
regression run against broken code leaves the resource behind,
and a:remove-resource signals on a missing resource."
  (when (and resource-name (a:get-id *rbac* "resources" resource-name))
    (a:remove-resource *rbac* resource-name)))

(test insert-normal-early-failure-cleans-resource
  "A failure after a:add-resource but before the main row insert
(stubbed insert-main-query — the pdebug argument construction
fires it first) must remove the just-created resource before
re-signaling, leaving no resources row, no resource_roles links,
and no rt_todos row."
  (let ((todo-name "in-early-fail")
        (sentinel (make-condition 'simple-error
                    :format-control
                    "insert-normal early-failure sentinel"))
        (captured-uuid nil)
        (captured-name nil))
    ;; Cleanup from any previous partial test run
    (be-delete :todos `((:todos :name :eq ,todo-name)) "admin")
    (unwind-protect
        (th-bt-with-stubs
            (list (list 'insert-main-query
                    (lambda (type-key insert uuid data user)
                      (declare (ignore type-key insert data user))
                      (setf captured-uuid uuid)
                      (setf captured-name (id-to-resource-name uuid))
                      (error sentinel))))
          (let ((caught
                  (handler-case
                      (insert-normal :todos `(:name ,todo-name) nil
                        "admin")
                    (error (e) e))))
            (is (eq caught sentinel)
              "the original condition escapes insert-normal")
            (is-true (uuid-p captured-uuid)
              "real resource creation occurred (uuid captured)")
            (is-true (and captured-name (stringp captured-name)
                       (search "todos:name:in-early-fail:" captured-name))
              "real resource creation occurred (name captured)")
            (is-false (id-to-resource-name captured-uuid)
              "the resource UUID no longer resolves")
            (is-false (a:get-id *rbac* "resources" captured-name)
              "the resource name no longer resolves")
            (is (= 0 (th-bt-resource-role-count captured-uuid))
              "no resource_roles rows remain")
            (is (= 0 (th-bt-row-count "rt_todos" "id" captured-uuid))
              "no rt_todos row remains")))
      ;; Broken code leaks the resource; failed runs must not
      ;; contaminate later tests.
      (th-bt-remove-resource-if-present captured-name))))

(test insert-normal-late-failure-cleans-resource
  "A failure after the main row and join-table rows were written
(stubbed update-roles signals on entry) must remove the resource
— cascading the resource_roles links, the rt_todos row, and the
rt_todo_tags rows — before re-signaling. An implementation
protecting only the main insert cannot pass."
  (let ((todo-name "in-late-fail")
        (tag-name "in-late-tag")
        (sentinel (make-condition 'simple-error
                    :format-control
                    "insert-normal late-failure sentinel"))
        (captured-uuid nil)
        (captured-name nil)
        (todo-rows-before nil)
        (join-rows-before nil))
    ;; Cleanup from any previous partial test run
    (be-delete :todos `((:todos :name :eq ,todo-name)) "admin")
    (be-delete :tags `((:tags :name :eq ,tag-name)) "admin")
    (let ((tag-id (be-insert :tags `(:name ,tag-name) "admin")))
      (declare (ignore tag-id))
      (unwind-protect
          (th-bt-with-stubs
              (list (list 'update-roles
                      (lambda (type-key filters user roles)
                        (declare (ignore type-key user roles))
                        (setf captured-uuid filters)
                        (setf captured-name (id-to-resource-name filters))
                        (setf todo-rows-before
                              (th-bt-row-count "rt_todos" "id" filters))
                        (setf join-rows-before
                              (th-bt-row-count "rt_todo_tags" "todo_id"
                                filters))
                        (error sentinel))))
            (let ((caught
                    (handler-case
                        (insert-normal :todos
                          `(:name ,todo-name :tags (,tag-name))
                          nil "admin")
                      (error (e) e))))
              (is (eq caught sentinel)
                "the original condition escapes insert-normal")
              (is-true (uuid-p captured-uuid)
                "real resource creation occurred (uuid captured)")
              (is-true (and captured-name (stringp captured-name)
                         (search "todos:name:in-late-fail:"
                           captured-name))
                "real resource creation occurred (name captured)")
              (is (= 1 todo-rows-before)
                "the main row existed before the failure")
              (is (= 1 join-rows-before)
                "the join-table row existed before the failure")
              (is-false (id-to-resource-name captured-uuid)
                "the resource UUID no longer resolves")
              (is-false (a:get-id *rbac* "resources" captured-name)
                "the resource name no longer resolves")
              (is (= 0 (th-bt-resource-role-count captured-uuid))
                "no resource_roles rows remain")
              (is (= 0 (th-bt-row-count "rt_todos" "id" captured-uuid))
                "the rt_todos row is gone")
              (is (= 0 (th-bt-row-count "rt_todo_tags" "todo_id"
                          captured-uuid))
                "the rt_todo_tags rows are gone")))
        ;; Broken code leaks the resource plus its rows: the todo
        ;; resource goes first (its removal cascades the row and the
        ;; join rows), then the seeded tag.
        (th-bt-remove-resource-if-present captured-name)
        (ignore-errors
          (be-delete :tags `((:tags :name :eq ,tag-name)) "admin"))))))
