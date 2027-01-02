(in-package :data-ui)

(defparameter *test-model* "test-model")
(defparameter *fixture* nil)

;; TODO: Dead?
;; Improved error checking
(defmacro error-matches (expr regex failure-text)
  `(handler-case
      (progn
        ,expr
        (fail ,failure-text))
     (error (e)
       (is (re:scan ,regex (format nil "~a" e))))))

(defmacro with-model (model-name seeding-fn &body body)
  (let ((fixture (gensym "fixture")))
    `(let ((,fixture (progn
                       (reset-database)
                       (set-model ,model-name)
                       (when ,seeding-fn (funcall ,seeding-fn)))))
       (let ((*fixture* ,fixture))
         ,@body))))

;;
;; BEGIN Test Helpers
;;
;; These functions help avoid boiler plate in tests to make the tests easier
;; to buiild, and more readable. Functions of this type start with the prefix
;; `th-`.
;;

(defun th-make-user (user &key
                      (password "password-1")
                      (email "no-email")
                      roles)
  "Create a user via be-insert, with name USER and PASSWORD. Using be-insert
ensures that :post-create hooks (e.g., creating a settings row) fire.
Beyond that, this function assigns each role in ROLES to the user, if the
role hasn't been assigned yet. If a role in ROLES does not exist, this
function creates it. Returns USER or NIL, depending on success."
  ;; Create any roles in ROLES that don't already exist
  (loop for role in roles
    unless (a:get-id *rbac* "roles" role)
    do (a:add-role *rbac* role
         :description (format nil "Test role created for user ~a" user)))
  ;; Create a user via be-insert so :post-create hooks fire
  (be-insert :users
    `(:name ,user :password ,password :email ,email)
    "admin")
  ;; Associate user with any roles in ROLES that the user doesn't already have
  (loop for role in roles
    unless (a:user-has-role *rbac* user role)
    do (a:add-user-role *rbac* user role))
  user)

(defun th-slurp-model (name)
  "Slurps the file with file name tests/model-template.lisp, replaces the
place-holders in the file with NAME, and returns the resulting model as a
string. This is useful for creating test models when the attributes of the
model don't matter."
  (let* ((template-file (u:join-paths *package-root*
                          "tests" "model-template.lisp"))
          (template (u:slurp template-file)))
    (re:regex-replace-all ":model:" template name)))

(defun th-make-model (model-name user &key roles)
  "Insert a :models record via be-insert. Returns the record ID."
  (be-insert :models
    `(:name ,model-name
       :description ,(format nil "Test model ~s" model-name)
       :model ,(th-slurp-model "widgets"))
    user
    :roles roles))

(defun th-make-file (type-key logical-path &key
                      (data-string "bogus data") source-file)
  "Creates a file at the appropriate file-system location. The location is
derived from the system's root directory for files, TYPE, and LOGICAL-PATH,
and the contents of the file is taken from SOURCE-FILE or DATA-STRING. This
function ensures that the path portion of the file points to a path that
already exists in the file system and that is already tracked as a resource.
Returns a file token that is just like the one that the ReST endpoint
/api/upload returns, This file token can be used with BE-INSERT. "
  (unless (u:starts-with logical-path "/")
    (error "LOGICAL-PATH ~s must start with `/`" logical-path))
  (unless (getf *compiled-model* type-key)
    (error "UNKNOWN type key ~(~s~)" type-key))
  (unless (path-field type-key)
    (error "Type ~(~s~) is not file-system-backed" type-key))
  ;; Make sure that the parent directory exists in both the file system as well
  ;; as in the database
  (let* ((fs-path (fs-path type-key logical-path))
          (logical-parent (u:path-parent logical-path))
          (fs-parent (u:path-parent fs-path))
          (parent-type-key (u:tree-get *compiled-model* type-key :parent-type))
          (parent-path-field (path-field parent-type-key))
          (parent-rn (find-resource-name
                       parent-type-key
                       `((,parent-type-key
                           ,parent-path-field :eq ,logical-parent)))))
    (unless (u:directory-exists-p fs-parent)
      (error "Parent directory does not exist in file system: ~s" fs-parent))
    (unless parent-rn
      (error "Parent not in database: ~(~s~) ~s" parent-type-key logical-parent))
    (if source-file
      (u:copy-file source-file fs-path)
      (u:spew (format nil "~a~%" data-string) fs-path))
    (u:safe-encode fs-path)))

(defun th-make-mb-image (logical-path user model-name
                          &key
                          (roles (u:tree-get *compiled-model* 
                                   :images :type-roles))
                          (source-data (format nil "bogus image data for ~a"
                                         logical-path))
                          source-file)
  "Creates an image by simulating an upload. This function creates the file in
the correct directory and creates the associated resource in the database,
in the same way that the file and resource would be created if the image was
uploaded via the ReST API. In the case of this helper, the image that is being
created is defined in modelbank. That image includes foreign-key fields to
the :users type and to the :models type.

LOGICAL-PATH is the logical path of the image file. Something like /file.txt.
The logical path must start with a / and must end in a file name. The path
that precedes the file name must exist. The only path that exists by default
is /.

USER is a string that identifies the user.

MODEL-NAME is a string that identifies the model.

ROLES is a list of strings representing the roles that you want to assign to
the new image. These roles must already exist.

SOURCE-DATA is a string. The string will be written to the file, and the file
will not be a proper image file. But the file will exist and allow us to pass
some tests.

SOURCE-FILE is a file-system path to an existing image file. This file will be
copied to the final location of the image file. If this value is specified
SOURCE-DATA will be ignored.
"

  (let ((images-resource (type-resource-name :images))
         (models-resource (type-resource-name :models)))
    (unless (a:user-allowed *rbac* user "create" images-resource)
      (error "User ~s does not have ~s permission on ~s."
        user "create" :images))
    (unless (a:user-allowed *rbac* user "create" models-resource)
      (error "User ~s does not have ~s permission on reosurce ~s."
        user "create" :models))
    (let ((file-token (th-make-file 
                        :images logical-path 
                        :data-string source-data
                        :source-file source-file))
           (path-field (path-field :images)))
      ;; Insert image
      (be-insert :images (list
                           path-field logical-path
                           :user user
                           :model model-name)
        user
        :roles roles
        :file-token file-token))))

(defun th-make-directory (type-key logical-path &key
                           (roles '("directories-user")))
  "Insert a directory record. Returns the directory record ID."
  (let* ((path-field (path-field type-key))
          (id (be-id type-key
               `((,type-key ,path-field :eq ,logical-path)) "admin")))
    (unless id
      (let* ((fs-path (fs-path type-key logical-path))
              (path-parent (u:path-parent logical-path))
              (fs-path-parent (u:path-parent fs-path))
              (is-dir (and (u:starts-with logical-path "/")
                        (u:ends-with logical-path "/"))))
        (unless (u:directory-exists-p fs-path-parent)
          (error "Parent directory does not exist: ~a." fs-path-parent))
        (unless is-dir
          (error "Directory must start and end with a /."))
        (ensure-directories-exist fs-path)
        (a:add-resource *rbac*
          (make-resource-name type-key `(,path-field ,logical-path))
          :roles roles
          :description (format nil "Test directory ~a" logical-path))))))

(defun th-seed-scoping-fixture ()
  "Seed shared state for the scoping test suite. Creates 2 users (user-1,
user-2), with appropriate roles and one model. Returns a plist, bound to 
*fixture*, that looks like this:
  (:users (\"user-1\" \"user-2\") :models (\"model-1\"))"
  (th-make-user "user-1" :roles '("role-1"))
  (th-make-user "user-2" :roles '("role-1"))
  (th-make-model "model-1" "user-1" :roles '("role-1"))
  (list :users '("user-1" "user-2") :models '("model-1")))

(defun th-seed-users (count &rest roles)
  "Add some users, tags, and todo items to the todos app."
  (loop with names = (u:choose-some
                       (mapcar
                         #'string-downcase
                         (re:split "\\n"
                           (u:slurp
                             (u:join-paths *package-root* "tests/names.txt"))))
                       count)
    for name in names
    for password = (format nil "password-1-~a" (u:safe-encode name))
    for email = "no-email"
    for listing = (be-list :users "admin" :filters `((:users :name :eq ,name)))
    for exists = (plusp (length (getf listing :records)))
    unless exists
    do (be-insert
         :users
         `(:name ,name :password ,password :email ,email)
         "admin"
         :roles roles)
    and count name))

(defun th-seeded-user-password (user)
  (format nil "password-1-~a" (u:safe-encode user)))

(defun th-seed-chores (count)
  "Add some tags and chores to the chores model."
  (let ((new-tags (loop for a from 1 to 9 collect (format nil "tag-~d" a)))
         (existing-tags (mapcar
                          (lambda (r) (getf r :name))
                          (getf (be-list :tags "admin" :limit 1000) :records))))
    (loop for tag in new-tags
      unless (u:has existing-tags tag) do
      (be-insert :tags `(:name ,tag) "admin" :roles '("chore-users")))
    (loop
      with existing-chores = (mapcar
                               (lambda (c) (getf c :name))
                               (getf 
                                 (be-list :chores "admin" :limit 1000)
                                 :records))
      for a from 1 to count
      for name = (format nil "chore-~2,'0d" a)
      unless (u:has existing-chores name) do
      (be-insert :chores
        (list
          :name name
          :description (format nil "Long description for ~a" name)
          :points (1+ (mod a 4))
          :tags (u:choose-some new-tags 2))
        "admin"
        :roles '("chore-users"))
      and count name)))

(defun th-seed-tags (count &rest roles)
  (loop 
    with new-tags = (loop for a from 1 to count
                      collect (format nil "tag-~d" a))
    and existing-tags = (mapcar
                          (lambda (r) (getf r :name))
                          (getf (be-list :tags "admin" :limit 1000) :records))
    for tag in new-tags
    unless (u:has existing-tags tag) do
    (be-insert :tags `(:name ,tag) "admin" :roles roles)
    finally (return new-tags)))

(defun th-seed-todos (count &rest roles)
  (loop
    with tags = (mapcar
                  (lambda (r) (getf r :name))
                  (getf (be-list :tags "admin" :limit 1000) :records))
    with existing-todos = (mapcar
                            (lambda (r) (getf r :name))
                            (getf
                              (be-list :todos "admin" :limit 1000)
                              :records))
    for a from 1 to count
    for todo = (format nil "todo-~2,'0d" a)
    for points = (random 5)
    for todo-tag-count = (1+ (random 3))
    for todo-tags = (u:choose-some tags todo-tag-count)
    unless (u:has existing-todos todo) do
    (be-insert :todos
      (list
        :name todo
        :points points
        :tags todo-tags)
      "admin"
      :roles roles)))

(defun th-seed-todos-real ()
  (let* ((todos-path "/home/macnod/workbench/todos-demo.lisp")
          (todos (with-open-file (in todos-path) (cadr (read in))))
          (roles '("public" "todo-users")))
    (loop
      with existing-tags = (mapcar 
                             (lambda (x) (getf x :name))
                             (getf
                               (be-list :tags "admin" :limit 1000)
                               :records))
      for tag in (getf todos :tags)
      unless (member tag existing-tags)
      do (be-insert :tags `(:name ,tag) "admin" :roles roles))
    (loop
      with existing-todos = (mapcar
                              (lambda (x) (getf x :name))
                              (getf
                                (be-list :todos "admin" :limit 1000)
                                :records))
      for todo in (getf todos :todos)
      for name = (getf todo :title)
      for tags = (getf todo :tags)
      for done = (if (getf todo :done) :true :false)
      unless (member todo existing-todos)
      do (be-insert :todos `(:name ,name :done ,done :tags ,tags)
           "admin" :roles roles))))
      
      

(defun th-seed-recurring (count)
  "Add some tags and recurring chores to the recurring model."
  (let ((new-tags (loop for a from 1 to 9 collect (format nil "tag-~d" a)))
         (existing-tags (mapcar
                          (lambda (r) (getf r :name))
                          (getf (be-list :tags "admin" :limit 1000) :records))))
    (loop for tag in new-tags
      unless (u:has existing-tags tag) do
      (be-insert :tags `(:name ,tag) "admin" :roles '("chore-users")))
    (loop
      with existing-chores = (mapcar
                               (lambda (c) (getf c :name))
                               (getf 
                                 (be-list :chores "admin" :limit 1000)
                                 :records))
      for a from 1 to count
      for name = (format nil "chore-~2,'0d" a)
      unless (u:has existing-chores name) do
      (be-insert :chores
        (list
          :name name
          :description (format nil "Long description for ~a" name)
          :points (1+ (mod a 4))
          :tags (u:choose-some new-tags 2))
        "admin"
        :roles '("chore-users"))
      and count name)))
  

(defun th-seed-models (count)
  "Add some models to the modelbank model."
  (loop with users = (u:exclude
                       (mapcar
                         (lambda (r) (getf r :name))
                         (getf (be-list :users "admin" :limit 1000) :records))
                       '("admin" "guest"))
    and roles = '("models-user")
    and existing-models = (mapcar
                            (lambda (m) (getf m :name))
                            (getf 
                              (be-list :users "admin" :limit 1000)
                              :records))
    for a from 1 to count
    for name = (format nil "Model ~2,'0d" a)
    for user = (u:choose-one users)
    for description = (format nil "Description of ~a" name)
    for model = (format nil "'(:title ~s)" name)
    for rating = (1+ (random 5))
    unless (u:has existing-models name) do
    (be-insert :models
      (list
        :name name
        :user user
        :description description
        :model model
        :rating rating)
      user
      :roles roles)
    and count name))

(defun th-seed-books-model-users (books-directory)
  (loop with existing-users = (u:exclude
                                (mapcar
                                  (lambda (r) (getf r :name))
                                  (getf
                                    (be-list :users "admin" :limit 1000)
                                    :records))
                                '("admin" "guest"))
    with new-users = (u:exclude
                       (re:split "\\n"
                         (u:slurp
                           (u:join-paths books-directory "book-users.txt")))
                       existing-users)
    and roles = '("public" "books-user")
    and email = "no-email"
    for user in new-users
    for password = (format nil "password-1-~a" (u:safe-encode user))
    do (be-insert :users
         `(:name ,user :password ,password :email ,email)
         "admin"
         :roles roles)
    counting user))

(defun th-seed-book-cover (title source)
  (let* ((logical-path (u:join-paths "/" (u:filename-only source)))
          (file-token (th-make-file :covers logical-path :source-file source))
          (in-database (be-list :covers "admin" 
                         :filters `((:covers :name :eq ,logical-path)))))
    (unless (plusp (length (getf in-database :records)))
      (be-insert :covers
        `(:name ,logical-path :book ,title)
        "admin"
        :roles '("public" "books-user")
        :file-token file-token))))

(defun th-seed-books-model-authors (books-directory)
  (loop with existing-authors = (mapcar 
                                  (lambda (b) (getf b :title))
                                  (getf 
                                    (be-list :authors "admin" :limit 1000)
                                    :records))
    with books-path = (u:join-paths books-directory "books.lisp")
    with books = (with-open-file (in books-path) (cadr (read in)))
    and new-author-count = 0
    for book in books
    for authors = (getf book :authors)
    do (loop for author in authors
         unless (u:has existing-authors author) do
         (be-insert :authors `(:name ,author) "admin"
           :roles '("public" "books-user"))
         (push author existing-authors)
         (incf new-author-count))
    finally (return new-author-count)))

(defun th-seed-books-model-genres (books-directory)
  (loop with existing-genres = (mapcar
                                  (lambda (g) (getf g :name))
                                  (getf
                                    (be-list :genres "admin" :limit 1000)
                                    :records))
    with books-path = (u:join-paths books-directory "books.lisp")
    with books = (with-open-file (in books-path) (cadr (read in)))
    and new-genre-count = 0
    for book in books
    for genres = (getf book :genres)
    do (loop for genre in genres
         unless (u:has existing-genres genre) do
         (be-insert :genres `(:name ,genre) "admin"
           :roles '("public" "books-user"))
         (push genre existing-genres)
         (incf new-genre-count))
    finally (return new-genre-count)))

(defun th-seed-books-model-books (books-directory)
  (loop with existing-books = (mapcar
                                (lambda (b) (getf b :title))
                                (getf
                                  (be-list :books "admin" :limit 1000)
                                  :records))
    with books-path = (u:join-paths books-directory "books.lisp")
    with books = (with-open-file (in books-path) (cadr (read in)))
    with one-day = (* 3600 24)
    with ten-years = (* one-day 365 10)
    with ten-years-ago = (- (get-universal-time) ten-years)
    for book in books
    for title = (getf book :title)
    for genres = (getf book :genres)
    for description = (getf book :description)
    for isbn = (getf book :isbn)
    for authors = (getf book :authors)
    for covers = (getf book :cover)
    for random-time = (- (+ ten-years-ago (random ten-years)) one-day)
    for published = (dt:timestamp-string :universal-time  random-time)
    unless (u:has existing-books title) do
    (be-insert :books
      `(:title ,title
         :genres ,genres
         :description ,description
         :isbn ,isbn
         :authors ,authors
         :published ,published)
      "admin"
      :roles '("public" "books-user"))
    and count book))

(defun th-seed-books-model-covers (books-directory)
  (loop with existing-covers = (mapcar
                                 (lambda (c) (getf c :name))
                                 (getf
                                   (be-list :covers "admin" :limit 1000)
                                   :records))
    and books-path = (u:join-paths books-directory "books.lisp")
    with books = (with-open-file (in books-path) (cadr (read in)))
    for book in books
    for title = (getf book :title)
    for covers = (getf book :cover)
    for front-source = (car covers)
    for back-source = (cadr covers)
    for front-name = (u:join-paths "/" (u:filename-only front-source))
    for back-name = (u:join-paths "/" (u:filename-only back-source))
    unless (u:has existing-covers front-name)
    do (th-seed-book-cover title front-source)
    and count front-source
    unless (u:has existing-covers back-name)
    do (th-seed-book-cover title back-source)
    and count back-source))

(defun th-seed-books-model-user-ratings (books-directory)
  (loop with users = (re:split "\\n"
                         (u:slurp
                           (u:join-paths books-directory "book-users.txt")))
    for user in users do
    (loop with books = (u:choose-some
                         (mapcar
                           (lambda (b) (getf b :title))
                           (getf
                             (be-list :books "admin" :limit 1000)
                             :records))
                         (random 20))
      for book in books
      for rating = (1+ (random 5))
      do (be-insert :my-ratings
           `(:book ,book :user ,user :rating ,rating)
           "admin"
           :roles '("public" "books-user")))))

(defun th-seed-books-model (books-directory)
  (th-seed-books-model-users books-directory)
  (th-seed-books-model-authors books-directory)
  (th-seed-books-model-genres books-directory)
  (th-seed-books-model-books books-directory)
  (th-seed-books-model-covers books-directory)
  (th-seed-books-model-user-ratings books-directory))

;;
;; END Test Helpers
;;

(defun run-backend-tests (&optional collect)
  "Backend + predicates suites on test-model. The test action hooks
(:test-sync …) must be registered before the model compiles (the
fixture's buttons resolve them at compile time); loading
action-tests.lisp does that (harmless when already loaded)."
  (load (u:join-paths *package-root* "tests" "action-tests.lisp"))
  (let ((results
          (with-model "test-model" nil
            (append (run 'backend-suite)
                    (run 'predicates-suite)))))
    (explain! results)
    (when collect results)))

(defun run-phase-a-tests (&optional collect)
  "Run Phase A (id-first paging) tests only."
  (let ((results
          (with-model "test-model" nil
            (run 'backend-suite))))
    ;; Filter to just phase-a tests
    (let ((phase-a-results
            (loop for r in results
              when (re:scan "phase-a"
                     (princ-to-string (type-of r)))
              collect r)))
      (explain! results)
      (when collect results))))

(defun run-phase-b-tests (&optional collect)
  "Run Phase B (hydrate/collapse) tests.
The first three tests run under test-model (simple, has tags M2M).
The m2m fan-out test runs under m2m-test (two join tables)."
  (let ((results
          (append
            (with-model "test-model" nil
              (append
                (fiveam:run 'phase-b-hydrate-exact-id-set)
                (fiveam:run 'phase-b-no-extra-filters)
                (fiveam:run 'phase-b-preserves-phase-a-order)))
            (with-model "m2m-test" #'seed-m2m-fixture
              (fiveam:run 'phase-b-m2m-fanout-collapse)))))
    (explain! results)
    (when collect results)))

(defun run-scoping-tests (&optional collect)
  (let ((results
          (with-model "modelbank-test" nil
            (run 'scoping-suite))))
    (explain! results)
    (when collect results)))

(defun run-hook-registry-tests (&optional collect)
  "Run hook registry unit tests (no model needed) then integration
tests against both test-model and modelbank-test."
  (let ((results
          (append (run 'hook-registry-suite)
                  (with-model "test-model" nil
                    (run 'hook-registry-integration-suite))
                  (with-model "modelbank-test" nil
                    (run 'hook-registry-modelbank-suite)))))
    (explain! results)
    (when collect results)))

(defun run-lifecycle-tests (&optional collect)
  "Run lifecycle hook tests."
  (let ((results
          (with-model "test-model" nil
            (run 'hook-registry-lifecycle-suite))))
    (explain! results)
    (when collect results)))

(defun run-action-tests (&optional collect)
  "Run action hook tests.
The test action hooks (:test-sync …) must be registered before the
model compiles; loading action-tests.lisp does that (harmless when
already loaded)."
  (load (u:join-paths *package-root* "tests" "action-tests.lisp"))
  (let ((results
          (with-model "test-model" nil
            (run 'action-suite))))
    (explain! results)
    (when collect results)))

(defun run-change-password-tests (&optional collect)
  ":change-password action hook tests (base model, test-model fixture).
The hook registers at model.lisp load; the :settings type change is in
*base-model*, present in every model context."
  (let ((results
          (with-model "test-model" nil
            (run 'change-password-suite))))
    (explain! results)
    (when collect results)))

(defun run-secrets-tests (&optional collect)
  "Run secrets type tests."
  (let ((results
          (with-model "test-model" nil
            (run 'secrets-suite))))
    (explain! results)
    (when collect results)))

(defun run-saved-views-tests (&optional collect)
  "Saved list views tests: the hidden built-in :saved-views store and
the be-update row check on the non-base built-ins. The type and its
owner-stamping hook are on *base-model*, present in every model
context."
  (let ((results
          (with-model "test-model" nil
            (run 'saved-views-suite))))
    (explain! results)
    (when collect results)))

(defun run-settings-row-tests (&optional collect)
  "Per-user settings-row privacy: the ownership arm of
user-allowed-resource for base :user-setting rows. The type and its
lifecycle hooks are on *base-model*, present in every model context.
The REST legs use the th-atr harness from
api-type-roles-access-tests.lisp, which data-ui.asd loads first."
  (let ((results
          (with-model "test-model" nil
            (run 'settings-row-suite))))
    (explain! results)
    (when collect results)))

(defun run-log-severity-tests (&optional collect)
  "LOG_SEVERITY and log redaction tests (the backlog item \"Debug
logging in production\"; tests/log-severity-tests.lisp): the resolver
and the startup gate, and the redaction that keeps credentials off the
INFO / WARN / ERROR log paths. The credential rules read the compiled
model (:password fields, :secrets :value) and the HTTP legs call the
live server, so the suite runs on test-model — not database-free. The
HTTP legs use the rest-tests device (make-url, http-get), so
rest-tests.lisp is loaded first, and action-tests.lisp because the
fixture's buttons resolve their hooks at compile time (both harmless
when already loaded). The captures are sinks of the suite's own, closed
again: the process's \"data-ui\" sink is never touched."
  (load (u:join-paths *package-root* "tests" "action-tests.lisp"))
  (load (u:join-paths *package-root* "tests" "rest-tests.lisp"))
  (let ((results
          (with-model "test-model" nil
            (run 'log-severity-suite))))
    (explain! results)
    (when collect results)))

(defun run-widget-tests (&optional collect)
  "Widget allow-list and UI emission tests. action-tests.lisp is
loaded first so the test-model fixture's :button actions resolve
from the registry at compile time (harmless when already loaded)."
  (load (u:join-paths *package-root* "tests" "action-tests.lisp"))
  (let ((results
          (with-model "test-model" nil
            (run 'widget-suite))))
    (explain! results)
    (when collect results)))

(defun run-m2m-tests (&optional collect)
  "Multiple M2M joiners per type — compile and runtime tests."
  (let ((results
          (with-model "m2m-test" #'seed-m2m-fixture
            (run 'm2m-suite))))
    (explain! results)
    (when collect results)))

(defun run-generator-tests (&optional collect)
  "Generate-model hook tests.

Pure function tests run without any model.  Integration tests share a
single modelbank-test context (one reset-database + set-model) instead
of one per test.  The integration tests are self-contained: they seed
or delete the llm-config secret as needed, and th-gen-make-user is
idempotent so repeated calls for the same user are safe."
  (let ((results
          (append
            ;; Pure function tests (no model, no DB).  The three
            ;; log tests call generate-model-log-prompt, whose
            ;; filename embeds (model-name) — needs *a* compiled
            ;; model, so they run in the modelbank-test context too.
            ;; Everything else in the pure suite is model-free.
            (with-model "modelbank-test" nil
              (run 'generator-pure-suite))
            ;; Integration tests (single shared modelbank-test context)
            (with-model "modelbank-test" nil
              (run 'generator-integration-suite)))))
    (explain! results)
    (when collect results)))

(defun seed-m2m-fixture ()
  "Seed tags and verify admin user exists for M2M runtime tests."
  (be-insert :tags '(:name "red") "admin")
  (be-insert :tags '(:name "blue") "admin")
  (be-insert :tags '(:name "green") "admin")
  nil)

(defun seed-bi-m2m-fixture ()
  "Seed authors and books without join rows for bi-m2m-test."
  (be-insert :authors '(:name "A1") "admin")
  (be-insert :authors '(:name "A2") "admin")
  (be-insert :authors '(:name "A3") "admin")
  (be-insert :books '(:title "B1") "admin")
  (be-insert :books '(:title "B2") "admin")
  (be-insert :books '(:title "B3") "admin")
  nil)

(defun run-bi-m2m-tests (&optional collect)
  "Bidirectional M2M tests (models/test fixtures only)."
  (let ((results
          (append
            (with-model "bi-m2m-test" #'seed-bi-m2m-fixture
              (run 'bi-m2m-suite))
            ;; One-way / multi-joiner regression: stable test fixture
            (with-model "m2m-test" #'seed-m2m-fixture
              (run 'bi-m2m-one-way-regression-suite)))))
    (explain! results)
    (when collect results)))

(defun run-nullable-fk-tests (&optional collect)
  "Nullable foreign-key field tests."
  (let ((results
          (with-model "nullable-fk-test" nil
            (run 'nullable-fk-suite))))
    (explain! results)
    (when collect results)))

(defun run-forward-ref-tests (&optional collect)
  "Forward-reference (dependency-ordered DDL) tests."
  (let ((results
          (with-model "forward-ref-test" nil
            (run 'forward-ref-suite))))
    (explain! results)
    (when collect results)))

(defun run-static-options-tests (&optional collect)
  "Static dropdown :options tests."
  (let ((results
          (with-model "static-select-test" nil
            (run 'static-options-suite))))
    (explain! results)
    (when collect results)))

(defun run-form-fields-tests (&optional collect)
  "Compile-time form field validation tests."
  (let ((results (run 'form-fields-suite)))
    (explain! results)
    (when collect results)))

(defun run-identity-wire-tests (&optional collect)
  "The :identity wire flag tests (identity-wire-tests.lisp).
Compile-time only — like run-form-fields-tests, no model fixture
and no database: the suite binds *compiled-model* itself."
  (let ((results (run 'identity-wire-suite)))
    (explain! results)
    (when collect results)))

(defun run-hidden-by-default-tests (&optional collect)
  "The :ui :hidden-by-default tests (hidden-by-default-tests.lisp).
Compile-time and wire only — like run-identity-wire-tests, no model
fixture and no database: the suite binds *compiled-model* itself."
  (let ((results (run 'hidden-by-default-suite)))
    (explain! results)
    (when collect results)))

(defun run-scoped-hide-label-tests (&optional collect)
  "The :ui :hide-label scoped-value tests
(scoped-hide-label-tests.lisp). Compile, wire and public-renderer
probes only — like run-hidden-by-default-tests, no model fixture and
no database: the suite binds *compiled-model* itself."
  (let ((results (run 'scoped-hide-label-suite)))
    (explain! results)
    (when collect results)))

(defun run-compose-tests (&optional collect)
  "Compose-string lifecycle hook and data-effect contract tests.
Unit tests run bare (no model needed). Behavioral tests share a
single compose-test context."
  (let ((results
          (append
            ;; Pure unit tests (no model, no DB)
            (run 'compose-unit-suite)
            ;; Behavioral tests in shared context
            (with-model "compose-test" nil
              (run 'compose-suite)))))
    (explain! results)
    (when collect results)))

(defun run-compose-sugar-tests (&optional collect)
  "Field-level :compose sugar tests.
Compile-error tests run bare. Behavioral tests share a single
compose-sugar-test context."
  (let ((results
          (append
            ;; Compile-error tests (no model needed)
            (run 'compose-sugar-unit-suite)
            ;; Behavioral tests in shared context
            (with-model "compose-sugar-test" nil
              (run 'compose-sugar-suite)))))
    (explain! results)
    (when collect results)))

(defun run-sortable-tests (&optional collect)
  "Sortable field attribute and sort behavior tests."
  (let ((results
          (with-model "test-model" nil
            (run 'sortable-suite))))
    (explain! results)
    (when collect results)))

(defun run-searchable-tests (&optional collect)
  "Searchable field attribute and search behavior tests (test-model)."
  (let ((results
          (with-model "test-model" nil
            (run 'searchable-suite))))
    (explain! results)
    (when collect results)))

(defun run-search-or-tests (&optional collect)
  "OR-across-fields search tests (search-test fixture)."
  (let ((results
          (with-model "search-test" nil
            (run 'search-or-suite))))
    (explain! results)
    (when collect results)))

(defun run-rollup-tests (&optional collect)
  "08a rollup compile-surface tests (compile-only, no DB)."
  (let ((results (run 'rollup-suite)))
    (explain! results)
    (when collect results)))

(defun run-measure-rollup-tests (&optional collect)
  "08b measure Phase A SQL tests (generator parts + be-list branch).
Seeds the measure-rollup-test fixture once."
  (let ((results
          (with-model "measure-rollup-test" #'mrb-seed-fixture
            (run 'measure-rollup-suite))))
    (explain! results)
    (when collect results)))

(defun run-sort-measures-tests (&optional collect)
  "09 sort + page on measures: compile relaxation, ORDER BY aliases,
tiebreaker, NULLS LAST, default sort, :sort echo. Seeds the
rollup-sort-test fixture once."
  (let ((results
          (with-model "rollup-sort-test" #'sms-seed-fixture
            (run 'sort-measures-suite))))
    (explain! results)
    (when collect results)))

(defun run-default-sort-tests (&optional collect)
  ":default-sort type attribute: compile probes plus base and
rollup nil-sort behavior. Seeds the default-sort-test fixture
once; the suite itself is read-only."
  (let ((results
          (with-model "default-sort-test" #'dss-seed-fixture
            (run 'default-sort-suite))))
    (explain! results)
    (when collect results)))

(defun run-filtered-rollup-tests (&optional collect)
  "Run plan 10's behavioral rollup suite (generalization gate).
Test 10 opens its own unseeded context inside the suite."
  (let ((results
          (with-model "rollup-test" #'rt-seed-fixture
            (run 'filtered-rollup-suite))))
    (explain! results)
    (when collect results)))

(defun run-agg-distinct-tests (&optional collect)
  "M2M row-display :agg :distinct contract: compile-time probes
(no model needed) plus behavioral two-chain and single-chain
collapse tests, each in its own model context.

The test-model fixture has :button fields whose actions resolve
from the registry at compile time, so the test action hooks must
be registered before set-model. Loading action-tests.lisp does
that (and is harmless when already loaded)."
  (load (u:join-paths *package-root* "tests" "action-tests.lisp"))
  (let ((results
          (append
            ;; Compile-time probes only (the behavioral tests are
            ;; run by name below, inside their model contexts)
            (fiveam:run 'agg-distinct-compile-tests)
            ;; Behavioral: two joiner chains (seed tags)
            (with-model "m2m-test" #'seed-m2m-fixture
              (fiveam:run 'ad-two-chains-values-appear-once))
            ;; Behavioral: single-chain regression (seed one tag)
            (with-model "test-model"
              (lambda ()
                (be-insert :tags '(:name "red") "admin")
                nil)
              (fiveam:run 'ad-single-chain-round-trip)))))
    (explain! results)
    (when collect results)))

(defun run-update-permission-tests (&optional collect)
  "be-update permission gate suite on the modelbank-test fixture."
  (let ((results
          (with-model "modelbank-test" #'th-up-seed
            (run 'update-permission-suite))))
    (explain! results)
    (when collect results)))

(defun run-row-write-tests (&optional collect)
  "Row-only update/action gate suite on the row-write-test fixture
(notes-user is create+read only — the :new-roles declaration is the
split the fixture exists to express). The :test-sync button
resolves from the registry at compile time, so action-tests.lisp
must be loaded before set-model (harmless when already loaded)."
  (load (u:join-paths *package-root* "tests" "action-tests.lisp"))
  (let ((results
          (with-model "row-write-test" #'th-rw-seed
            (run 'row-write-suite))))
    (explain! results)
    (when collect results)))

(defun seed-spawn-fixture ()
  "Seed the spawn-test fixture for :spawn behavior tests."
  (th-make-user "worker" :roles '("item-users"))
  (be-insert :tags '(:name "home") "admin" :roles '("item-users"))
  (be-insert :tags '(:name "yard") "admin" :roles '("item-users"))
  (be-insert :items
    (list :name "mow-the-lawn"
      :points 3
      :tags '("home" "yard")
      :notes "prior-round-notes")
    "worker"
    :roles '("item-users"))
  nil)

(defun run-spawn-tests (&optional collect)
  ":spawn action hook tests: compile probes (no model needed) plus
close-and-respawn behavior on the spawn-test fixture."
  (let ((results
          (append
            ;; Compile-time probes (pure validate-model, no DB)
            (fiveam:run 'spawn-compile-probes)
            ;; Behavioral tests in shared seeded context
            (with-model "spawn-test" #'seed-spawn-fixture
              (fiveam:run 'spawn-behavior)))))
    (explain! results)
    (when collect results)))

(defun run-enabled-when-tests (&optional collect)
  ":ui :enabled-when tests: compile probes, evaluator unit tests
from the shared JSON fixture (both no model needed), plus be-action
guard behavior on the spawn-test fixture (whose :complete button
now carries the gate)."
  (let ((results
          (append
            ;; Compile probes + evaluator unit tests (no model, no DB)
            (run 'enabled-when-compile)
            (run 'enabled-when-evaluator)
            ;; Guard behavior in shared context
            (with-model "spawn-test" nil
              (run 'enabled-when-behavior)))))
    (explain! results)
    (when collect results)))

(defun run-new-roles-tests (&optional collect)
  ":new-roles top-level key tests.
Validation probes run bare (no model). DB-init tests run in a
new-roles-test context."
  (let ((results
          (append
            ;; Compile-time probes (no model, no DB)
            (run 'new-roles-validation-suite)
            ;; set-model behavior (declared roles in RBAC)
            (with-model "new-roles-test" nil
              (run 'new-roles-db-suite)))))
    (explain! results)
    (when collect results)))

(defun run-guest-tests (&optional collect)
  ":guest-allowed top-level key tests.
Validation probes run bare (no model). Login behavior runs in a
guest-allowed-test context."
  (let ((results
          (append
            ;; Compile-time probes (no model, no DB)
            (run 'guest-validation-suite)
            ;; Login behavior (fixture sets :guest-allowed t)
            (with-model "guest-allowed-test" nil
              (run 'guest-db-suite)))))
    (explain! results)
    (when collect results)))

(defun run-api-roles-tests (&optional collect)
  ":api-roles top-level key tests.
Validation probes run bare (no model). Accessor and behavior tests
run in an api-roles-test context."
  (let ((results
          (append
            ;; Compile-time probes (no model, no DB)
            (run 'api-roles-validation-suite)
            ;; Accessor + guest behavior (fixture sets
            ;; :api-roles ("logged-in" "public"))
            (with-model "api-roles-test" nil
              (run 'api-roles-db-suite)))))
    (explain! results)
    (when collect results)))

(defun run-allowed-values-tests (&optional collect)
  "allowed-values palette suppression: one field's palette denial
must not fail the parent list. Runs on the allowed-values-test
fixture (admin-only :users, :items with a :target :users field)."
  (let ((results
          (with-model "allowed-values-test" #'av-seed-fixture
            (run 'allowed-values-suite))))
    (explain! results)
    (when collect results)))

(defun run-type-roles-override-tests (&optional collect)
  ":type-roles override on base-model types: compile probes
plus behavioral RBAC checks. Compile probes run bare; behavior
runs in a type-roles-override-test context."
  (let ((results
          (append
            ;; Compile-time probes (no model, no DB)
            (fiveam:run 'type-roles-override-compile-tests)
            ;; Behavioral (fixture restricts :users / :roles /
            ;; :permissions to admin)
            (with-model "type-roles-override-test" #'tro-seed-fixture
              (fiveam:run 'type-roles-override-behavior)))))
    (explain! results)
    (when collect results)))

(defun run-visible-only-to-tests (&optional collect)
  ":visible-only-to type key: compile probes plus tab, row-access and
wire behavior. Compile probes run bare; behavior runs in a
visible-only-to-test context seeded by vot-seed (both defined in
tests/visible-only-to-tests.lisp)."
  (let ((results
          (append
            ;; Compile-time probes (no model, no DB)
            (run 'visible-only-to-compile)
            ;; Behavior (the fixture narrows :notes and :images to one
            ;; role each; the tests that read rows reset and clear
            ;; their own)
            (with-model "visible-only-to-test" #'vot-seed
              (run 'visible-only-to-behavior)))))
    (explain! results)
    (when collect results)))

(defun run-type-roles-reconcile-tests (&optional collect)
  "The :type-roles reconcile (the backlog item \":visible-only-to and
:type-roles reconcile\"): add-type-roles detaches from each type
resource, at every start or heal, a role the model no longer declares
— never admin, never a row's roles — logs one warning each and reports
them under :removed (tests/type-roles-reconcile-tests.lisp). Each test
opens a fresh with-model of the type-roles-reconcile-test fixture; the
log capture uses ia-debug-log, so id-array-tests.lisp is loaded first
(harmless when already loaded)."
  (load (u:join-paths *package-root* "tests" "id-array-tests.lisp"))
  (let ((results (run 'type-roles-reconcile-suite)))
    (explain! results)
    (when collect results)))

(defun run-domain-stg-tests (&optional collect)
  ":domain-stg top-level key tests.
Validation probes run bare (no model). Accessor tests run in a
domain-stg-test context (fixture declares :domain only; the
derived value is asserted there)."
  (let ((results
          (append
            ;; Compile-time probes (no model, no DB)
            (run 'domain-stg-validation-suite)
            ;; Accessor (fixture declares :domain only)
            (with-model "domain-stg-test" nil
              (run 'domain-stg-db-suite)))))
    (explain! results)
    (when collect results)))

(defun run-hydration-fanout-tests (&optional collect)
  (let ((results
          (append
            (with-model "hydration-fanout-test" nil (run 'hydration-fanout))
            (with-model "captions-test" #'seed-captions-fixture
              (run 'hydration-captions))
            (with-model "modelbank-test" nil (run 'hydration-modelbank)))))
    (explain! results)
    (when collect results)))

(defun run-caption-tests (&optional collect)
  "Authored image captions (:ui :caption on :image / :image-list):
  the compile rules as pure compile-model probes (no model needed)
  and the \"<field>-captions\" {name, caption} sibling on the
  captions-test fixture (seeded by seed-captions-fixture, defined in
  tests/caption-tests.lisp)."
  (let ((results
          (append
            ;; Compile probes (pure compile-model, no DB)
            (run 'caption-compile)
            ;; Values: be-list / be-rec / rec, the column dump, the
            ;; wire, fe-fields, the public projection, be-update
            (with-model "captions-test" #'seed-captions-fixture
              (run 'caption-values)))))
    (explain! results)
    (when collect results)))

(defun run-wire-null-tests (&optional collect)
  "REST wire shape of record values: nil scalars as JSON null, list
fields and envelope collections as []. Runs on the modelbank-test
fixture."
  (let ((results
          (with-model "modelbank-test" nil
            (run 'wire-null-suite))))
    (explain! results)
    (when collect results)))

(defun run-timestamp-null-tests (&optional collect)
  "Clear-to-NULL on nullable scalar columns: db-value nil→:null, the
is [not] null filter translation, and the nil-element list-filter
rejection (the 22007 fix). Runs on the spawn-test fixture (nullable
:completed-at timestamp, nullable :notes text)."
  (let ((results
          (with-model "spawn-test" nil
            (run 'timestamp-null-suite))))
    (explain! results)
    (when collect results)))

(defun run-new-directory-tests (&optional collect)
  "valid-new-directory report-ve regressions: the FORMAT separator typo
and the wrong var-spec bound to the \"Requested roles\" directive.
Runs on the modelbank-test fixture (:directories tree, root created by
add-root-fs-resources with directories-user)."
  (let ((results
          (with-model "modelbank-test" nil
            (run 'new-directory-suite))))
    (explain! results)
    (when collect results)))

(defun run-directory-update-tests (&optional collect)
  "valid-updated-directory gate: be-update rejects any change to a
:path field's value on fs-backed types (directories and leaf files);
unchanged values pass. Runs on the modelbank-test fixture."
  (let ((results
          (with-model "modelbank-test" nil
            (run 'directory-update-suite))))
    (explain! results)
    (when collect results)))

(defun run-file-path-tests (&optional collect)
  ":file-path widget tests: compile probes (no model needed) plus
fe-fields wire emission on the file-path-test fixture."
  (let ((results
          (append
            ;; Compile probes (pure compile-model, no DB)
            (run 'file-path-compile)
            ;; Wire emission (needs a live compiled model)
            (with-model "file-path-test" nil
              (run 'file-path-wire)))))
    (explain! results)
    (when collect results)))

(defun run-markdown-tests (&optional collect)
  ":markdown widget tests: compile probes (no model needed) plus
fe-fields wire emission on the markdown-test fixture."
  (let ((results
          (append
            ;; Compile probes (pure compile-model, no DB)
            (run 'markdown-compile)
            ;; Wire emission (needs a live compiled model)
            (with-model "markdown-test" nil
              (run 'markdown-wire)))))
    (explain! results)
    (when collect results)))

(defun run-markdown-blocks-tests (&optional collect)
  "Markdown image blocks (item \"Image widgets in markdown\"):
the parse suite (pure, no model), then the render suite on the seeded
media-figures-test fixture (mdb-seed), then the page suite on the
seeded public-pages-page-test fixture (pp-page-seed). The suites and
mdb-seed live in tests/markdown-blocks-tests.lisp; the seeds and
helpers it uses live in tests/public-pages-tests.lisp, loaded first."
  (load (u:join-paths *package-root* "tests" "public-pages-tests.lisp"))
  (load (u:join-paths *package-root* "tests" "markdown-blocks-tests.lisp"))
  (let ((results
          (append
            (run 'markdown-blocks-parse)
            (with-model "media-figures-test" #'mdb-seed
              (run 'markdown-blocks-render))
            (with-model "public-pages-page-test" #'pp-page-seed
              (run 'markdown-blocks-page)))))
    (explain! results)
    (when collect results)))

(defun run-markdown-video-tests (&optional collect)
  "Markdown video blocks (item \"Markdown fenced video\"): the parse
suite (pure, no model), then the render and route suites on the seeded
media-figures-test fixture (pp-media-seed) — the record page, the feed,
a private mp4, and the public file route's mp4 and byte-range answers.
The suites live in tests/markdown-video-tests.lisp; the seed and
helpers it uses live in tests/public-pages-tests.lisp, loaded first.
The app's side of the same recognition matrix and link table is
web/src/markdownImageBlock.test.mjs, which the suite cannot reach."
  (load (u:join-paths *package-root* "tests" "public-pages-tests.lisp"))
  (load (u:join-paths *package-root* "tests" "markdown-video-tests.lisp"))
  (let ((results
          (append
            (run 'markdown-video-parse)
            (with-model "media-figures-test" #'pp-media-seed
              (append (run 'markdown-video-render)
                (run 'markdown-video-route))))))
    (explain! results)
    (when collect results)))

(defun run-mp4-transfer-tests (&optional collect)
  "MP4 downloads on both routes while another visitor loads a page."
  (load (u:join-paths *package-root* "tests" "mp4-transfer-tests.lisp"))
  (let ((results (with-model "media-figures-test" nil
                   (run 'mp4-transfer-suite))))
    (explain! results)
    (when collect results)))

(defun run-markdown-icons-tests (&optional collect)
  "Markdown inline icons (item \"Fix inline icons\"): the parse suite
(pure, no model), then the render suite on the seeded
public-pages-test fixture (pp-seed). The suites live in
tests/markdown-icons-tests.lisp; the seed and helpers it uses live in
tests/public-pages-tests.lisp, loaded first. The fixture's :publish /
:moderate buttons resolve :test-sync / :test-async from the registry
at compile time, so action-tests.lisp must be loaded before set-model
(harmless when already loaded)."
  (load (u:join-paths *package-root* "tests" "action-tests.lisp"))
  (load (u:join-paths *package-root* "tests" "public-pages-tests.lisp"))
  (load (u:join-paths *package-root* "tests" "markdown-icons-tests.lisp"))
  (let ((results
          (append
            (run 'markdown-icons-parse)
            (with-model "public-pages-test" #'pp-seed
              (run 'markdown-icons-render)))))
    (explain! results)
    (when collect results)))

(defun run-page-description-tests (&optional collect)
  ":page-description tests: validator / compile-path probes (no
model needed) plus be-types / serialization wire checks on the
page-description-test fixture."
  (let ((results
          (append
            ;; Compile probes (pure compile-model, no DB)
            (run 'page-description-compile)
            ;; Wire emission (needs a live compiled model)
            (with-model "page-description-test" nil
              (run 'page-description-wire)))))
    (explain! results)
    (when collect results)))

(defun run-page-type-tests (&optional collect)
  ":page t tests. Compile probes (pure compile-model, no DB) plus
behavior / REST-harness checks on the page-type-test fixture
(seeded by th-pt-seed, defined in tests/page-type-tests.lisp — load
it first)."
  (load (u:join-paths *package-root* "tests" "page-type-tests.lisp"))
  (let ((results
          (append
            ;; Compile probes (pure compile-model, no DB)
            (run 'page-type-compile)
            ;; Behavior (needs the fixture, a live DB, and the
            ;; running web server with-model starts)
            (with-model "page-type-test" #'th-pt-seed
              (run 'page-type-behavior)))))
    (explain! results)
    (when collect results)))

(defun run-heading-tests (&optional collect)
  ":widget :heading on ordinary types. Compile probes (pure
compile-model, no DB) plus wire emission and public record page
checks on the heading-test fixture (seeded by hd-seed, defined in
tests/heading-tests.lisp — load it first)."
  (load (u:join-paths *package-root* "tests" "heading-tests.lisp"))
  (let ((results
          (append
            ;; Compile probes (pure compile-model, no DB)
            (run 'heading-compile)
            ;; Behavior (needs the fixture, a live DB, and the
            ;; running web server with-model starts)
            (with-model "heading-test" #'hd-seed
              (run 'heading-behavior)))))
    (explain! results)
    (when collect results)))

(defun run-field-help-tests (&optional collect)
  ":help tests: value / combination-rule compile probes (no model
needed) plus fe-fields / plist-to-json wire checks on the
field-help-test fixture."
  (let ((results
          (append
            ;; Compile probes (pure compile-model, no DB)
            (run 'field-help-compile)
            ;; Wire emission (needs a live compiled model)
            (with-model "field-help-test" nil
              (run 'field-help-wire)))))
    (explain! results)
    (when collect results)))

(defun run-view-form-tests (&optional collect)
  ":view-form tests: compile acceptance / rejection probes (no
model needed) plus wire emission and backend read checks on the
view-form-test fixture."
  (let ((results
          (append
            ;; Compile probes (pure compile-model, no DB)
            (run 'view-form-compile)
            ;; Wire + backend reads (needs a live compiled model)
            (with-model "view-form-test" nil
              (run 'view-form-wire)))))
    (explain! results)
    (when collect results)))

(defun run-timestamp-override-tests (&optional collect)
  "Timestamp presentation overrides: compile probes (no model needed;
the with-model phase-a probe opens its own context) plus wire /
behavior probes on the timestamp-override-test fixture."
  (let ((results
          (append
            ;; Compile probes (pure compile_model, no DB) — the
            ;; phase-a probe inside the suite opens its own
            ;; with-model context.
            (run 'timestamp-override-suite)
            ;; Wire + behavior (needs the fixture and a live DB)
            (with-model "timestamp-override-test" nil
              (run 'timestamp-override-suite-wire)))))
    (explain! results)
    (when collect results)))

(defun run-date-time-tests (&optional collect)
  ":date-time widget tests: compile probes (no model needed) plus
wire and write-path probes on the date-time-test fixture."
  (let ((results
          (append
            ;; Compile probes (pure compile-model, no DB)
            (run 'date-time-compile)
            ;; Wire + behavior (needs the fixture and a live DB)
            (with-model "date-time-test" nil
              (run 'date-time-wire)))))
    (explain! results)
    (when collect results)))

(defun run-date-range-tests (&optional collect)
  ":filter-with :date compile probes plus fixture-backed timestamp
  parsing, SQL and boundary behavior."
  (let ((results
          (append
            (run 'date-range-compile-suite)
            (with-model "date-range-test" #'dr-seed
              (run 'date-range-behavior-suite)))))
    (explain! results)
    (when collect results)))

(defun run-hide-list-tests (&optional collect)
  ":hide-list tests: compile acceptance / rejection probes (no
model needed) plus wire emission and backend read checks on the
hide-list-test fixture (seeds 21 posts / 1 draft via
hl-seed-fixture, defined in the test file — load it first)."
  (let ((results
          (append
            ;; Compile probes (pure compile-model, no DB)
            (run 'hide-list-compile)
            ;; Wire + backend reads (needs a live compiled model)
            (with-model "hide-list-test" #'hl-seed-fixture
              (run 'hide-list-wire)))))
    (explain! results)
    (when collect results)))

(defun run-reference-chip-tests (&optional collect)
  "Reference chip picker (:filter-with :reference) tests: compile
probes and the fe-fields wire-column emission (no DB model needed
beyond the fixture compile) plus behavior checks on the
reference-chip-test fixture."
  (let ((results
          (append
            ;; Compile probes + wire emission (fixture model)
            (run 'reference-chip-compile)
            (with-model "reference-chip-test" nil
              (run 'reference-chip-wire-checks))
            ;; Behavior (seeds / deletes rows; own with-model)
            (with-model "reference-chip-test" nil
              (run 'reference-chip-behavior)))))
    (explain! results)
    (when collect results)))

(defun run-record-permalink-tests (&optional collect)
  "Record permalink sibling / :target wire key / suppression /
conversion-exclusion tests on the record-permalink-test fixture
(seeded by seed-record-permalink-fixture, defined in
tests/record-permalink-tests.lisp — load it first)."
  (let ((results
          (with-model "record-permalink-test"
              #'seed-record-permalink-fixture
            (run 'record-permalink-suite))))
    (explain! results)
    (when collect results)))

(defun run-chip-navigation-tests (&optional collect)
  "Chip-to-record navigation: the fe-fields :record-lookup wire key on
join-table fields, the be-value-id resolution legs (resolve, miss,
RBAC fail-closed, ambiguity), and the /api/value-id + /api/id wire
contract (ambiguity 500, empty miss) on the m2m-test fixture
(chip-navigation-suite is defined in tests/chip-navigation-tests.lisp
— load it first; the REST legs use the atr harness from
api-type-roles-access-tests.lisp, which data-ui.asd loads first)."
  (let ((results
          (with-model "m2m-test" #'seed-m2m-fixture
            (run 'chip-navigation-suite))))
    (explain! results)
    (when collect results)))

(defun run-public-pages-tests (&optional collect)
  "Public pages renderer / route / wire / live-HTTP tests (todo
children 1-2) on the seeded public-pages-test fixture. The fixture's
:publish / :moderate buttons resolve :test-sync / :test-async from
the registry at compile time, so action-tests.lisp must be loaded
before set-model (harmless when already loaded)."
  (load (u:join-paths *package-root* "tests" "action-tests.lisp"))
  (load (u:join-paths *package-root* "tests" "public-pages-tests.lisp"))
  (let ((results
          (with-model "public-pages-test" #'pp-seed
            (append (run 'public-pages-suite)
              (run 'public-pages-route-suite)
              (run 'public-pages-wire-suite)
              (run 'public-pages-http-suite)))))
    (explain! results)
    (when collect results)))

(defun run-public-pages-empty-tests (&optional collect)
  "Public pages empty-state matrix rows (b) and (c): their own
unseeded model contexts (with-model resets and loads once and
restores nothing, so an unseeded reload inside the seeded group
would strand every later test)."
  (load (u:join-paths *package-root* "tests" "public-pages-tests.lisp"))
  (let ((results
          (with-model "public-pages-test" nil
            (run 'public-pages-empty-suite))))
    (explain! results)
    (when collect results)))

(defun run-public-pages-page-tests (&optional collect)
  "Public /p/ rendering for :page t types (C) on the seeded
public-pages-page-test fixture (pp-page-seed and public-pages-page-suite
live in tests/public-pages-tests.lisp)."
  (load (u:join-paths *package-root* "tests" "public-pages-tests.lisp"))
  (let ((results
          (with-model "public-pages-page-test" #'pp-page-seed
            (run 'public-pages-page-suite))))
    (explain! results)
    (when collect results)))

(defun run-public-code-tests (&optional collect)
  "Record pages' :code and :textarea rows in the scalar <dl> (item
\"Code does not render correctly in /p/\") on the seeded
public-code-test fixture (pp-code-seed and public-code-suite live in
tests/public-pages-tests.lisp)."
  (load (u:join-paths *package-root* "tests" "public-pages-tests.lisp"))
  (let ((results
          (with-model "public-code-test" #'pp-code-seed
            (run 'public-code-suite))))
    (explain! results)
    (when collect results)))

(defun run-app-shell-tests (&optional collect)
  "The app shell's meta tags and <noscript> link to /p/ (item \"App
shell meta tags and public-site link\") on the seeded
public-pages-page-test fixture, whose :landing-page :home admits the
model: the gate, the tag block, the splice, and the live HTTP answer
(app-shell-suite, defined in tests/app-shell-tests.lisp; relies on the
pp-route / pp-http helpers from tests/public-pages-tests.lisp)."
  (load (u:join-paths *package-root* "tests" "public-pages-tests.lisp"))
  (load (u:join-paths *package-root* "tests" "app-shell-tests.lisp"))
  (let ((results
          (with-model "public-pages-page-test" #'pp-page-seed
            (run 'app-shell-suite))))
    (explain! results)
    (when collect results)))

(defun run-public-pages-media-tests (&optional collect)
  "Media figures (E) on the seeded media-figures-test fixture:
figures with captions, gallery order, file cards, the preview
image, and pdf on the public file route, direct and live HTTP.
Seeded by pp-media-seed, defined in tests/public-pages-tests.lisp."
  (load (u:join-paths *package-root* "tests" "public-pages-tests.lisp"))
  (let ((results
          (with-model "media-figures-test" #'pp-media-seed
            (run 'public-pages-media-suite))))
    (explain! results)
    (when collect results)))

(defun run-public-metadata-tests (&optional collect)
  "Author, publisher, favicon (G) tests: compile probes (pure
top-level-settings / valid-publisher / compile-model, no DB) plus
runtime rendering, JSON-LD, RSS, /favicon.ico, and wire checks on
the seeded public-metadata-test fixture (pm-seed and pp-http live
in tests/public-metadata-tests.lisp and tests/public-pages-tests.lisp)."
  (load (u:join-paths *package-root* "tests" "public-pages-tests.lisp"))
  (load (u:join-paths *package-root* "tests" "public-metadata-tests.lisp"))
  (let ((results
          (append
            (run 'public-metadata-compile)
            (with-model "public-metadata-test" #'pm-seed
              (run 'public-metadata-suite)))))
    (explain! results)
    (when collect results)))

(defun run-fk-eq-tests (&optional collect)
  ":fk-eq filter operator tests: SQL text, raw binding,
storage-column matches, cross-type guard, and rejections on the
fk-eq-test fixture (seeded by seed-fk-eq-fixture, defined in
tests/fk-eq-tests.lisp — load it first)."
  (load (u:join-paths *package-root* "tests" "fk-eq-tests.lisp"))
  (let ((results
          (with-model "fk-eq-test" #'seed-fk-eq-fixture
            (run 'fk-eq-suite))))
    (explain! results)
    (when collect results)))

(defun run-filter-reach-tests (&optional collect)
  "Filter reachability tests: a cross-type filter row naming a type
outside the listed type's :main view :tables is a validation error
naming the spelling that stands in for it — through valid-filters,
be-list and be-id — on the filter-reach-test fixture (seeded by
seed-filter-reach-fixture, defined in tests/filter-reach-tests.lisp —
load it first)."
  (load (u:join-paths *package-root* "tests" "filter-reach-tests.lisp"))
  (let ((results
          (with-model "filter-reach-test" #'seed-filter-reach-fixture
            (run 'filter-reach-suite))))
    (explain! results)
    (when collect results)))

(defun run-children-tests (&optional collect)
  "Embedded child region tests (plan 02). Compile probes run bare
(against returned models, never set-model); the DB / RBAC / wire
probes run in one seeded blog-test context (seed-blog-fixture is
defined in tests/children-tests.lisp — load it first)."
  (load (u:join-paths *package-root* "tests" "children-tests.lisp"))
  (let ((results
          (append
            (run 'children-compile)
            (with-model "blog-test" #'seed-blog-fixture
              (run 'children-suite)))))
    (explain! results)
    (when collect results)))

(defun run-action-log-tests (&optional collect)
  "Action log (:usage) tests. action-tests.lisp is loaded first so
test-model's :button actions resolve from the registry at compile
time (harmless when already loaded). Compile probes run bare;
behavior runs on test-model; the guest login case runs in its own
guest-allowed-test context (test-model does not set
:guest-allowed, so login-user-id would demand a password there)."
  (load (u:join-paths *package-root* "tests" "action-log-tests.lisp"))
  (load (u:join-paths *package-root* "tests" "action-tests.lisp"))
  (let ((results
          (append
            (run 'action-log-compile)
            (with-model "test-model" nil
              (run 'action-log-suite))
            (with-model "guest-allowed-test" nil
              (run 'action-log-guest-suite)))))
    (explain! results)
    (when collect results)))

(defun run-api-type-roles-access-tests (&optional collect)
  "API type-roles access bug tests: existing-row endpoints authorize
on the row's own resource, not type-role membership. Ordinary-type
behavior runs on the api-type-roles-access-test fixture (guest +
row-writer vs admin-only Notes with a shared row); the rollup
negative control runs under measure-rollup-test — the relaxation is
category-gated. The fixture's :test-sync button resolves from the
registry at compile time, so action-tests.lisp must be loaded
before set-model (harmless when already loaded)."
  (load (u:join-paths *package-root* "tests" "action-tests.lisp"))
  (load (u:join-paths *package-root* "tests"
          "api-type-roles-access-tests.lisp"))
  (let ((results
          (append
            (with-model "api-type-roles-access-test" #'th-atr-seed
              (run 'api-type-roles-access-suite))
            (with-model "measure-rollup-test" nil
              (run 'api-type-roles-rollup-control-suite)))))
    (explain! results)
    (when collect results)))

(defun run-model-text-tests (&optional collect)
  "read-model-text lexical-vocabulary tests (the read-time eval
fix). Compatibility and lexical-rule tests are pure; the
read-llm-config and set-model adversarial tests need a live
:secrets type (a base type, present under test-model). The
test-model fixture's :button actions resolve from the registry at
compile time, so action-tests.lisp must be loaded before set-model
(harmless when already loaded)."
  (load (u:join-paths *package-root* "tests" "action-tests.lisp"))
  (load (u:join-paths *package-root* "tests" "model-text-tests.lisp"))
  (let ((results
          (with-model "test-model" nil
            (run 'model-text-suite))))
    (explain! results)
    (when collect results)))

(defun run-styling-tests (&optional collect)
  ":styling tests (the built-in type). Compile probes run bare
(bare compile-model, no DB); behavior runs on test-model — the
:styling type and its hooks are on *base-model*, present in
every model context. test-model's :button actions resolve from
the registry at compile time, so action-tests.lisp must be
loaded before set-model (harmless when already loaded)."
  (load (u:join-paths *package-root* "tests" "action-tests.lisp"))
  (load (u:join-paths *package-root* "tests" "styling-tests.lisp"))
  (let ((results
          (append
            (run 'styling-compile-suite)
            (with-model "test-model" nil
              (run 'styling-suite)))))
    (explain! results)
    (when collect results)))

(defun run-stylesheet-tests (&optional collect)
  "The restricted stylesheet grammar of the :styling \"stylesheet\"
slot (lisp/stylesheet.lisp): valid-stylesheet and stylesheet-text,
no database."
  (load (u:join-paths *package-root* "tests" "stylesheet-tests.lisp"))
  (let ((results (run 'stylesheet-suite)))
    (explain! results)
    (when collect results)))

(defun run-html-widget-tests (&optional collect)
  ":widget :html, the stylesheet slot's write path and the public
documents (backlog \"HTML widget, stylesheet slot, and CSS
selectors\"). The compiler matrix and the sanitizer need no database;
the slot's write path runs on test-model (:styling is on *base-model*);
the widget end to end runs on html-widget-test, seeded by hw-seed
(tests/html-widget-tests.lisp — load it first). test-model's :button
actions resolve from the registry at compile time, so
action-tests.lisp must be loaded before set-model (harmless when
already loaded)."
  (load (u:join-paths *package-root* "tests" "action-tests.lisp"))
  (load (u:join-paths *package-root* "tests" "html-widget-tests.lisp"))
  (let ((results
          (append
            (run 'html-compile-suite)
            (run 'html-sanitizer-suite)
            (with-model "test-model" nil
              (run 'html-styling-suite))
            (with-model "html-widget-test" #'hw-seed
              (run 'html-widget-suite)))))
    (explain! results)
    (when collect results)))

(defun run-css-interface-tests (&optional collect)
  "The SPA selector contract held together — the fixture
(tests/fixtures/css-interface.json), the constants (web/src/dui.ts),
the components' use of them and docs/styling.md, whose css and html
examples must be legal in their grammars. Reads files only, no
database."
  (load (u:join-paths *package-root* "tests" "css-interface-tests.lisp"))
  (let ((results (run 'css-interface-suite)))
    (explain! results)
    (when collect results)))

(defun run-deploy-incoming-tests (&optional collect)
  "Deploy handoff machinery (models/local/deploy-incoming/):
exclusive-create tokens, the <token>.registry contract, spawn without
pipe deadlock, and the startup reaper. Pure file/process tests, wrapped
in the shared model context per house convention."
  (let ((results
          (with-model "test-model" nil
            (run 'deploy-incoming))))
    (explain! results)
    (when collect results)))

(defun run-target-sort-tests (&optional collect)
  "Joined-column sort (:sortable t on :target fields): compile
probes, Phase A SQL-shape pins, and be-list behavior. Seeds the
target-sort-test fixture once; the suite itself is read-only."
  (let ((results
          (with-model "target-sort-test" #'tst-seed-fixture
            (run 'target-sort-suite))))
    (explain! results)
    (when collect results)))

(defun run-fk-dedup-tests (&optional collect)
  "Duplicate-insert dedup on FK types (id-from-data storage-column
compare). Main suite on the seeded fk-eq-test fixture (seeded by
seed-fk-eq-fixture, defined in tests/fk-eq-tests.lisp); the base-type
target suite on nullable-fk-test (seeded by
seed-fk-dedup-users-fixture, defined in tests/fk-dedup-tests.lisp —
load it first)."
  (load (u:join-paths *package-root* "tests" "fk-dedup-tests.lisp"))
  (let ((results
          (append
            (with-model "fk-eq-test" #'seed-fk-eq-fixture
              (run 'fk-dedup-suite))
            (with-model "nullable-fk-test" #'seed-fk-dedup-users-fixture
              (run 'fk-dedup-users-suite)))))
    (explain! results)
    (when collect results)))

(defun run-render-cost-tests (&optional collect)
  "Render-cost suite (item \"Optimize rendering\"): palette
characterization + fast-path tests on the render-cost-test fixture
(seeded by rc-seed-fixture, defined in
tests/render-cost-tests.lisp — load it first), and the batch
public-decoration tests on the public-pages-test fixture (same
preamble as run-public-pages-tests: the fixture's buttons resolve
hooks at compile time and pp-seed / *pp-origin* live in that
file)."
  (load (u:join-paths *package-root* "tests" "render-cost-tests.lisp"))
  (load (u:join-paths *package-root* "tests" "action-tests.lisp"))
  (load (u:join-paths *package-root* "tests" "public-pages-tests.lisp"))
  (let ((results
          (append
            (with-model "render-cost-test" #'rc-seed-fixture
              (run 'render-cost-palette-suite))
            (with-model "public-pages-test" #'pp-seed
              (run 'render-cost-public-suite)))))
    (explain! results)
    (when collect results)))

(defun run-rest-tests (&optional collect)
  "REST endpoint tests: the POST /api/login malformed-credential
matrix, its usage-row pins, and the tokenless-refresh control
(tests/rest-tests.lisp, rest-suite). test-model does not set
:guest-allowed, so the guest-name cases take the ordinary branch.
The fixture's :button actions resolve from the registry at compile
time, so action-tests.lisp must be loaded before set-model
(harmless when already loaded)."
  (load (u:join-paths *package-root* "tests" "action-tests.lisp"))
  (let ((results
          (with-model "test-model" nil
            (run 'rest-suite))))
    (explain! results)
    (when collect results)))

(defun run-reset-tables-tests (&optional collect)
  "reset-tables row-resource removal tests on the fk-eq-test
fixture. Each test seeds rows and drives its own second set-model
inside the with-model body (the new-roles-idempotent-second-set-
model precedent), so nothing truncates the evidence between seed
and reset. reset-tables-tests.lisp is loaded first (harmless when
already loaded) so in-image runs see the suite."
  (load (u:join-paths *package-root* "tests" "reset-tables-tests.lisp"))
  (let ((results
          (with-model "fk-eq-test" nil
            (run 'reset-tables-suite))))
    (explain! results)
    (when collect results)))

(defun run-cascade-delete-tests (&optional collect)
  "Cascade-delete row-resource removal tests on the
  cascade-delete-test fixture: a row taken by a foreign-key cascade
  loses its resources row in the same DELETE statement, and the
  dui_delete_row_resource trigger stands on every owner table.
  cascade-delete-tests.lisp is loaded first (harmless when already
  loaded) so in-image runs see the suite."
  (load (u:join-paths *package-root* "tests" "cascade-delete-tests.lisp"))
  (let ((results
          (with-model "cascade-delete-test" nil
            (run 'cascade-delete-suite))))
    (explain! results)
    (when collect results)))

(defun run-cascade-file-tests (&optional collect)
  "Cascade-file tests on the cascade-file-test fixture: the file of a
  row a foreign-key cascade deletes goes with it when the delete is
  made through be-delete — direct, deep, branched, diamond and self
  edge, the SET NULL survivor, the custom :users delete, the cascade
  through a non-leaf directory, what must stay, and the failure
  policy. cascade-file-tests.lisp is loaded first (harmless when
  already loaded): it registers the fixture's two delete hooks at
  load, and they must be in the registry before the model compiles."
  (load (u:join-paths *package-root* "tests" "cascade-file-tests.lisp"))
  (let ((results
          (with-model "cascade-file-test" nil
            (run 'cascade-file-suite))))
    (explain! results)
    (when collect results)))

(defun run-request-serialization-tests (&optional collect)
  "Interim request-serialization gate tests (todo \"Interim request
serialization\" in the Data UI Backlog): at most one dispatched
request at a time per process, the exact /health script name exempt,
abort-request-handler releasing the mutex, and the queue signal
being the gate's own entered-dispatch counter (never
acceptor-requests-in-progress, which counts pre-dispatch states).
request-serialization-tests.lisp is loaded first (harmless when
already loaded) — for the focused in-image run after an edit, not a
compile-order requirement: run-tests runs after the system has
compiled and loaded every test file, and the new suite only calls
with-model at runtime."
  (load (u:join-paths *package-root* "tests"
           "request-serialization-tests.lisp"))
  (let ((results
          (with-model "test-model" nil
            (run 'request-serialization-suite))))
    (explain! results)
    (when collect results)))

(defun run-id-array-tests (&optional collect)
  "Readable ids as one array parameter: SQL shape, parameter count,
placeholder numbering, debug-line size, and row parity with the
placeholder form, on test-model. id-array-tests.lisp is loaded first
(harmless when already loaded) for the focused in-image run after an
edit, and action-tests.lisp because the fixture's buttons resolve
their hooks at compile time."
  (load (u:join-paths *package-root* "tests" "action-tests.lisp"))
  (load (u:join-paths *package-root* "tests" "id-array-tests.lisp"))
  (let ((results
          (with-model "test-model" nil
            (run 'id-array-suite))))
    (explain! results)
    (when collect results)))

(defun run-insert-unknown-key-tests (&optional collect)
  "Insert's unknown-key check (item \"Role checks bug\"): be-insert
  and be-insert-internal validate the caller's data before full-data
  (tests/insert-unknown-key-tests.lisp). On test-model. The
  fixture's buttons resolve their hooks at compile time, and the
  suite's handler tests use the th-atr harness, so action-tests.lisp
  and api-type-roles-access-tests.lisp are loaded first (harmless
  when already loaded)."
  (load (u:join-paths *package-root* "tests"
          "insert-unknown-key-tests.lisp"))
  (load (u:join-paths *package-root* "tests" "action-tests.lisp"))
  (load (u:join-paths *package-root* "tests"
          "api-type-roles-access-tests.lisp"))
  (let ((results
          (with-model "test-model" nil
            (run 'insert-unknown-key-suite))))
    (explain! results)
    (when collect results)))

(defun run-backlog-files-tests (&optional collect)
  "Backlog file attachments suite (item \"Files and attachments for the
backlog model\"): fs-backed :files leaf beside :item-files M2M joiner,
captioned :image-list on :items, fan-out deduplication, guest metadata
and bytes boundary, and valid-file-meta role checks on the
backlog-files-test fixture."
  (load (u:join-paths *package-root* "tests" "backlog-files-tests.lisp"))
  (let ((results
          (with-model "backlog-files-test" nil
            (run 'backlog-files-suite))))
    (explain! results)
    (when collect results)))

(defun run-schema-evolution-tests (&optional collect)
  "Schema evolution of an existing table on the reload path: the
nullable column adds of create-tables (fresh-process set-model,
heal-model), the rows surviving them, and the drift report for the
schema left to hand SQL, on the schema-evolution-test fixture. The
suite builds richer models from that fixture file; their :test-sync
button resolves from the registry at compile time, and the log capture
uses ia-debug-log, so action-tests.lisp and id-array-tests.lisp are
loaded first (harmless when already loaded)."
  (load (u:join-paths *package-root* "tests" "action-tests.lisp"))
  (load (u:join-paths *package-root* "tests" "id-array-tests.lisp"))
  (let ((results
          (with-model "schema-evolution-test" nil
            (run 'schema-evolution-suite))))
    (explain! results)
    (when collect results)))

(defun run-index-heal-tests (&optional collect)
  "create-tables heals missing indexes on existing tables and
skips, never fails on, an index statement whose column is
missing (tests/index-heal-tests.lisp). On test-model.
index-heal-tests.lisp is loaded first (harmless when already
loaded) for the focused in-image run after an edit, and
action-tests.lisp because the fixture's buttons resolve their
hooks at compile time."
  (load (u:join-paths *package-root* "tests" "action-tests.lisp"))
  (load (u:join-paths *package-root* "tests" "index-heal-tests.lisp"))
  (let ((results
          (with-model "test-model" nil
            (run 'index-heal-suite))))
    (explain! results)
    (when collect results)))

(defun run-articles-tests (&optional collect)
  "\"New business types\" suite (tests/articles-tests.lisp): :now as
a reserved default on a :timestamp field — an absent Posted stamps
the moment of the insert through be-insert and the JSON wire —
beside search over title, summary and body, the newest-first
default sort, the summary limit, and the Pages / Help-page pair, on
the articles-test fixture seeded by th-articles-seed."
  (let ((results
          (with-model "articles-test" #'th-articles-seed
            (run 'articles-suite))))
    (explain! results)
    (when collect results)))

(defun run-people-registry-tests (&optional collect)
  "Business improvements suite (the backlog item Business
  improvements; tests/people-registry-tests.lisp): the
  people-registry block — contact tags through :contact-tags, people
  named on notes through :note-contacts and the bidirectional item
  roster through :item-contacts — on the people-registry-test fixture
  seeded by th-people-registry-seed: the roster's join lines (a
  view's :tables order is load-bearing), chip eligibility on the wire,
  writes and :has-all filters from both ends, a roster removal that
  keeps the other roster and the notes, no duplicates under fan-out
  with segmented / legacy parity, the delete cascade, and the tag
  split and rename in miniature."
  (let ((results
          (with-model "people-registry-test" #'th-people-registry-seed
            (run 'people-registry-suite))))
    (explain! results)
    (when collect results)))

(defun run-check-model-tests (&optional collect)
  ":check-model action hook tests (the backlog item \"Syntax check\").
  Pure tests run bare (the registry entry, resolve-hook-form's
  rejections, validate-model probes, the hook called directly, the
  compile of models/modelbank.lisp, plist-to-json); behavior runs on
  modelbank-test, whose :models carries the :check button; and one
  regression check, that a plain sync hook's result gains no
  :keep-open, runs on test-model, whose :test-action is the
  nil-returning :test-sync hook (modelbank-test has no such hook).
  tests/action-tests.lisp is loaded first: it registers :test-sync,
  which must be in the registry before test-model compiles (harmless
  when already loaded)."
  (load (u:join-paths *package-root* "tests" "action-tests.lisp"))
  (load (u:join-paths *package-root* "tests" "check-model-tests.lisp"))
  (let ((results
          (append
            (run 'check-model-pure-suite)
            (with-model "modelbank-test" nil
              (run 'check-model-integration-suite))
            (with-model "test-model" nil
              (run 'check-model-plain-sync-suite)))))
    (explain! results)
    (when collect results)))

(defun run-modelbank-notes-tests (&optional collect)
  "Model Bank notes and the optional image model (the backlog item
\"Model Bank improvements\"). The pure tests read models/modelbank.lisp
and the fixture through read-model-text and compile them bare (no
database is touched); the behavior tests run on modelbank-notes-test
seeded by mbn-seed-fixture (both defined in
tests/modelbank-notes-tests.lisp - load it first)."
  (load (u:join-paths *package-root* "tests" "modelbank-notes-tests.lisp"))
  (let ((results
          (append
            (run 'modelbank-notes-pure)
            (with-model "modelbank-notes-test" #'mbn-seed-fixture
              (run 'modelbank-notes-suite)))))
    (explain! results)
    (when collect results)))

(defun run-modelbank-canonical-tests (&optional collect)
  "The Canonical checkbox on a Model Bank model row
(modelbank-canonical-tests.lisp). The pure suite reads
models/modelbank.lisp — compiled bare, and the wire under a
*compiled-model* binding of that compile — so it needs no fixture and
no database; the deploy suite runs on schema-evolution-test and reuses
the se- helpers of schema-evolution-tests.lisp, loaded earlier by
data-ui.asd."
  (let ((results
          (append
            (run 'modelbank-canonical-pure)
            (with-model "schema-evolution-test" nil
              (run 'modelbank-canonical-deploy)))))
    (explain! results)
    (when collect results)))

(defun run-timestamp-format-tests (&optional collect)
  "Timestamp display format (backlog item \"Timestamp display
format\"; tests/timestamp-format-tests.lisp). The wire flag runs bare,
like run-identity-wire-tests — no fixture and no database: the suite
binds *compiled-model* itself. The :settings field, /api/css-variables
and the reload add run on test-model, whose base model carries them;
api-type-roles-access-tests.lisp, loaded first, supplies the handler
harness (th-atr-call)."
  (let ((results
          (append
            (run 'timestamp-format-wire)
            (with-model "test-model" nil
              (run 'timestamp-format-settings)))))
    (explain! results)
    (when collect results)))

(defun run-time-zone-tests (&optional collect)
  "Caller time zones (backlog item \"Time zone\"; tests/time-zone-tests.lisp).
  The conversion core runs bare, against the system zone repository the
  first set-model of the run already loaded; the REST edge, the :settings
  field and the usage_when migration run on the time-zone-test fixture
  seeded by tz-seed; the public renderers run on public-pages-test seeded
  by pp-seed. api-type-roles-access-tests.lisp is loaded first for the
  handler harness (th-atr-*), id-array-tests.lisp for the log capture
  (ia-debug-log) and action-tests.lisp for the public fixture's buttons
  (harmless when already loaded)."
  (load (u:join-paths *package-root* "tests" "action-tests.lisp"))
  (load (u:join-paths *package-root* "tests" "api-type-roles-access-tests.lisp"))
  (load (u:join-paths *package-root* "tests" "id-array-tests.lisp"))
  (let ((results
          (append
            (run 'time-zone-pure)
            (with-model "time-zone-test" #'tz-seed
              (append
                (run 'time-zone-rest)
                (run 'time-zone-database)))
            (with-model "public-pages-test" #'pp-seed
              (run 'time-zone-public)))))
    (explain! results)
    (when collect results)))

(defun run-model-fault-tests (&optional collect)
  "Model-fault line tests (the backlog item \"Model validation errors
  name the fault\"). The pure tests run bare: preliminary-model-check's
  one-line fault through validate-model, validate-deploy-model-text,
  the :check-model hook called directly and the Generate marker line
  touch no database. The behavior tests run on modelbank-test, whose
  :models carries the :check button: be-action end to end, and what
  the status companion column holds. No other test file needs loading
  first: the hook resolves from the registry."
  (load (u:join-paths *package-root* "tests" "model-fault-tests.lisp"))
  (let ((results
          (append
            (run 'model-fault-suite)
            (with-model "modelbank-test" nil
              (run 'model-fault-check-suite)))))
    (explain! results)
    (when collect results)))

(defun run-tests ()
  "Run all test suites and print a consolidated summary at the end.
Each run-* helper is called with collect t so its result objects
are collected for counting. The summary shows total wall-clock time,
total checks, failures, which groups had failures, and the 5 slowest
groups."
  (let* ((start (get-internal-real-time))
         (timings nil)
         (groups
           (loop for (name . fn) in
                 '(("backend"        . run-backend-tests)
                   ("scoping"        . run-scoping-tests)
                   ("hook-registry"  . run-hook-registry-tests)
                   ("lifecycle"      . run-lifecycle-tests)
                   ("action"         . run-action-tests)
                   ("change-password" . run-change-password-tests)
                   ("secrets"        . run-secrets-tests)
                   ("saved-views"    . run-saved-views-tests)
                   ("widget"         . run-widget-tests)
                   ("m2m"            . run-m2m-tests)
                   ("hydration"      . run-hydration-fanout-tests)
                   ("bi-m2m"         . run-bi-m2m-tests)
                   ("generator"      . run-generator-tests)
                   ("nullable-fk"    . run-nullable-fk-tests)
                   ("forward-ref"    . run-forward-ref-tests)
                   ("static-options" . run-static-options-tests)
                   ("form-fields"    . run-form-fields-tests)
                   ("compose"        . run-compose-tests)
                   ("compose-sugar"  . run-compose-sugar-tests)
                   ("sortable"       . run-sortable-tests)
                   ("searchable"     . run-searchable-tests)
                   ("search-or"      . run-search-or-tests)
                   ("rollup"         . run-rollup-tests)
                   ("measure-rollup" . run-measure-rollup-tests)
                   ("sort-measures"  . run-sort-measures-tests)
                   ("default-sort"   . run-default-sort-tests)
                   ("filtered-rollup" . run-filtered-rollup-tests)
                   ("agg-distinct"    . run-agg-distinct-tests)
                   ("caption"         . run-caption-tests)
                   ("update-permission" . run-update-permission-tests)
                   ("row-write"      . run-row-write-tests)
                   ("spawn"          . run-spawn-tests)
                   ("enabled-when"   . run-enabled-when-tests)
                   ("new-roles"      . run-new-roles-tests)
                   ("guest"          . run-guest-tests)
                   ("api-roles"      . run-api-roles-tests)
                   ("type-roles-override" . run-type-roles-override-tests)
                   ("visible-only-to" . run-visible-only-to-tests)
                   ("type-roles-reconcile" . run-type-roles-reconcile-tests)
                   ("allowed-values" . run-allowed-values-tests)
                   ("domain-stg"     . run-domain-stg-tests)
                   ("timestamp-null" . run-timestamp-null-tests)
                   ("new-directory" . run-new-directory-tests)
                   ("directory-update" . run-directory-update-tests)
                   ("file-path"     . run-file-path-tests)
                   ("markdown"      . run-markdown-tests)
                   ("page-description" . run-page-description-tests)
                   ("page-type"      . run-page-type-tests)
                   ("heading"        . run-heading-tests)
                   ("field-help"    . run-field-help-tests)
                   ("view-form"     . run-view-form-tests)
                   ("hide-list"     . run-hide-list-tests)
                   ("reference-chip" . run-reference-chip-tests)
                   ("timestamp-override" . run-timestamp-override-tests)
                   ("record-permalink" . run-record-permalink-tests)
                   ("chip-navigation" . run-chip-navigation-tests)
                   ("public-pages" . run-public-pages-tests)
                   ("public-pages-empty" . run-public-pages-empty-tests)
                   ("public-pages-page" . run-public-pages-page-tests)
                   ("public-code" . run-public-code-tests)
                   ("public-pages-media" . run-public-pages-media-tests)
                   ("markdown-blocks" . run-markdown-blocks-tests)
                   ("markdown-video" . run-markdown-video-tests)
                   ("mp4-transfer" . run-mp4-transfer-tests)
                   ("markdown-icons" . run-markdown-icons-tests)
                   ("public-metadata" . run-public-metadata-tests)
                   ("app-shell"      . run-app-shell-tests)
                   ("fk-eq"          . run-fk-eq-tests)
                   ("filter-reach"   . run-filter-reach-tests)
                   ("children"       . run-children-tests)
                   ("action-log"     . run-action-log-tests)
                   ("api-type-roles-access" . run-api-type-roles-access-tests)
                   ("model-text"    . run-model-text-tests)
                   ("styling"       . run-styling-tests)
                   ("stylesheet"    . run-stylesheet-tests)
                   ("html-widget"   . run-html-widget-tests)
                   ("css-interface" . run-css-interface-tests)
                   ("deploy-incoming" . run-deploy-incoming-tests)
                   ("target-sort"   . run-target-sort-tests)
                   ("fk-dedup"      . run-fk-dedup-tests)
                   ("wire-null"     . run-wire-null-tests)
                   ("render-cost"   . run-render-cost-tests)
                   ("rest"          . run-rest-tests)
                   ("reset-tables"  . run-reset-tables-tests)
                   ("cascade-delete" . run-cascade-delete-tests)
                   ("cascade-file"    . run-cascade-file-tests)
                   ("request-serialization" . run-request-serialization-tests)
                   ("id-array"      . run-id-array-tests)
                   ("insert-unknown-key" . run-insert-unknown-key-tests)
                   ("identity-wire"  . run-identity-wire-tests)
                   ("hidden-by-default" . run-hidden-by-default-tests)
                   ("scoped-hide-label" . run-scoped-hide-label-tests)
                   ("backlog-files" . run-backlog-files-tests)
                   ("date-time"     . run-date-time-tests)
                   ("date-range"    . run-date-range-tests)
                   ("schema-evolution" . run-schema-evolution-tests)
                   ("index-heal"    . run-index-heal-tests)
                   ("articles"      . run-articles-tests)
                   ("people-registry" . run-people-registry-tests)
                   ("check-model"   . run-check-model-tests)
                   ("modelbank-notes" . run-modelbank-notes-tests)
                   ("time-zone"     . run-time-zone-tests)
                   ("model-fault"   . run-model-fault-tests)
                   ("settings-row"  . run-settings-row-tests)
                   ("log-severity"  . run-log-severity-tests)
                   ("modelbank-canonical" . run-modelbank-canonical-tests)
                   ("timestamp-format" . run-timestamp-format-tests))
                 for t0 = (get-internal-real-time)
                 for results = (funcall fn t)
                 for elapsed = (/ (- (get-internal-real-time) t0)
                                  internal-time-units-per-second)
                 do (push (cons name elapsed) timings)
                 collect (cons name results)))
         (wall (/ (- (get-internal-real-time) start)
                  internal-time-units-per-second))
         (all-results (loop for g in groups append (cdr g)))
         (total (length all-results))
         (failed (loop for r in all-results
                    when (typep r 'fiveam::test-failure)
                    collect r))
         (failed-groups (loop for g in groups
                          unless (every #'fiveam::test-passed-p
                                   (cdr g))
                          collect (car g)))
         (slowest (subseq (sort timings #'> :key #'cdr) 0
                          (min 5 (length timings)))))
    (format t "~2&========================================~%")
    (if failed-groups
      (progn
        (format t "~d/~d checks FAILED in:~%" (length failed) total)
        (loop for name in failed-groups
          do (format t "  ~a~%" name)))
      (format t "All ~d checks passed across ~d groups.~%"
        total (length groups)))
    (format t "Time: ~,2fs~%" wall)
    (format t "Slowest groups:~%")
    (loop for (name . secs) in slowest
          do (format t "  ~a: ~,2fs~%" name secs))
    (format t "========================================~%")))
