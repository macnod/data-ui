(in-package :data-ui)

;;; ---------------------------------------------------------------------------
;;; Settings row update permission: the ownership arm of
;;; user-allowed-resource for base :user-setting rows. The built-in
;;; :settings type is a base type, so its rows carry no resources row to
;;; answer for them, and every user but guest holds the settings role —
;;; the type-level check alone let any of them at any user's row, by
;;; uuid and with no uuid at all through a :user filter. The type and
;;; its lifecycle hooks are on *base-model*, present in every model
;;; context. The REST legs use the th-atr harness from
;;; api-type-roles-access-tests.lisp, which data-ui.asd loads first.
;;; ---------------------------------------------------------------------------

(def-suite settings-row-suite
  :description
  "Per-user settings-row privacy tests (base model, test-model context)")

(in-suite settings-row-suite)

(defun th-sr-clean-users ()
  "Delete sr-alice and sr-bob as admin, when they exist (be-delete runs
remove-user-setting-rows). Safe when absent."
  (dolist (user '("sr-alice" "sr-bob"))
    (let ((id (a:get-id *rbac* "users" user)))
      (when id (be-delete :users id "admin")))))

(defmacro th-sr-with-users ((alice bob) &body body)
  "Run BODY with the two fresh ordinary users ALICE and BOB (bound to
sr-alice and sr-bob) made through th-make-user, which fires the
settings-row post-create hook, and both deleted as admin afterwards —
also when BODY signals midway (the cp-clean-user shape), so the suite
stays order-independent."
  `(let ((,alice "sr-alice")
         (,bob "sr-bob"))
     (th-sr-clean-users)
     (th-make-user ,alice)
     (th-make-user ,bob)
     (unwind-protect
         (progn ,@body)
       (th-sr-clean-users))))

(defun th-sr-settings-id (user)
  "The settings row ID for USER (made through th-make-user, or by the
system's own start): the admin lookup, which the view's :user scope
does not narrow (the cp-settings-id shape)."
  (let ((id (be-value-id :settings :user user "admin")))
    (is-true id "Precondition: settings row for ~a exists" user)
    id))

(defun th-sr-record (id user)
  "The :settings record with ID as USER reads it, or NIL when USER
cannot read the row."
  (getf (be-rec id user :type-key :settings) :record))

(defmacro th-sr-err (expr)
  "Evaluate EXPR, return its error message (or :no-error)."
  `(handler-case
       (progn ,expr :no-error)
     (error (e) (format nil "~a" e))))

(defun th-sr-refused-p (message)
  "T when MESSAGE — th-sr-err's value for a refused be-update — is the
row gate's standing refusal. A named function, never an inline (and
...) under is: FiveAM's is reads a three-element form as (predicate
expected actual) and evaluates both, so re:scan would meet :no-error."
  (and (stringp message)
    (re:scan "does not have update permission" message)
    t))

(test settings-row-type-facts
  "The controls that explain the hole: :settings compiles base,
:user-setting, with view scope :user (a list-only scope); both fresh
users hold the settings role; and the type-level grant alone answers
yes for a non-owner. True before the row gate learned ownership and
after."
  (let ((def (getf *compiled-model* :settings)))
    (is (eq t (getf def :base)))
    (is (eq t (getf def :user-setting)))
    (is (eq :user (u:tree-get def :views :main :scope))))
  (th-sr-with-users (alice bob)
    (is-true (member "settings" (a:list-user-role-names *rbac* alice)
                :test #'string=))
    (is-true (member "settings" (a:list-user-role-names *rbac* bob)
                :test #'string=))
    (is-true (a:user-allowed *rbac* bob "update"
               (type-resource-name :settings)))
    (is-true (a:user-allowed *rbac* bob "read"
               (type-resource-name :settings)))))

(test settings-row-arm-costs-other-base-types-nothing
  "The cost sentence's control: the arm asks its type test before
admin-user-p, so a row of any other base type leaves the arm with no
query. With admin-user-p wrapped in a counting stub that delegates to
the real function, an ordinary user's read of admin's own :users row —
which the type check alone allows, through logged-in — answers T and
the stub is never called. (Guest would serve as well where the model
lets it read :users; on test-model only a logged-in user passes that
type check.) True before the arm and after it; false only for an arm
that asks admin-user-p first."
  (th-sr-with-users (alice bob)
    (let* ((calls 0)
           (real (symbol-function 'data-ui::admin-user-p))
           (admin-id (be-value-id :users :name "admin" "admin")))
      (th-atr-with-stubs
          (list
            (list 'data-ui::admin-user-p
              (lambda (user) (incf calls) (funcall real user))))
        ;; The type check alone lets a logged-in user read a :users
        ;; row, so this gate reaches the arm.
        (is-true (a:user-allowed *rbac* bob "read"
                   (type-resource-name :users)))
        (is-true (user-allowed-resource bob admin-id "read"))
        (is (= 0 calls))))))

(test settings-row-cross-user-update-denied
  "bob's be-update on alice's row by uuid signals the permission error
and leaves the row unchanged, read as alice and as admin."
  (th-sr-with-users (alice bob)
    (let* ((id (th-sr-settings-id alice))
           (bio (getf (th-sr-record id alice) :bio)))
      (let ((e (th-sr-err
                 (be-update :settings id '(:bio "pwned-by-bob") bob))))
        (is-true (th-sr-refused-p e) "got: ~a" e))
      (is (equal bio (getf (th-sr-record id alice) :bio)))
      (is (equal bio (getf (th-sr-record id "admin") :bio))))))

(test settings-row-cross-user-filter-update-denied
  "The same with a :user filter and no uuid: id-from-filters-and-data
falls back to an admin-privileged be-id, which resolves alice's row
for bob — and the row gate still refuses him."
  (th-sr-with-users (alice bob)
    (let* ((id (th-sr-settings-id alice))
           (bio (getf (th-sr-record id alice) :bio)))
      (let ((e (th-sr-err
                 (be-update :settings `((:settings :user :eq ,alice))
                   '(:bio "pwned-by-filter") bob))))
        (is-true (th-sr-refused-p e) "got: ~a" e))
      (is (equal bio (getf (th-sr-record id alice) :bio))))))

(test settings-row-cross-user-action-denied
  "bob's be-action on the :change-password button of alice's row
signals a validation error before anything is stamped: alice's
companion status column stays idle and her password is unchanged.
Until the row gate refused him, be-action wrote running and then
failed: You may only change your own password to that column on her
row, the hook's own guard being all that stopped the password change."
  (th-sr-with-users (alice bob)
    (let ((id (th-sr-settings-id alice)))
      (signals validation-error
        (be-action :settings id :change-password bob
          '(:current-password "password-1"
            :new-password "hacked-99")))
      (is (equal "idle"
              (getf (th-sr-record id alice) :change-password-status)))
      (is-true (a:login *rbac* alice "password-1"))
      (is-false (a:login *rbac* alice "hacked-99")))))

(test settings-row-cross-user-read-is-private
  "The read doors share the gate: as bob, be-rec on alice's row returns
no record, be-id by the :user filter answers NIL and be-val of :bio
answers NIL — her display name and bio are not his to read. Alice
reads her own row and admin reads hers."
  (th-sr-with-users (alice bob)
    (let ((id (th-sr-settings-id alice)))
      (is-false (th-sr-record id bob))
      (is-false (be-id :settings `((:settings :user :eq ,alice)) bob))
      (is-false (be-val id :bio bob :type-key :settings))
      (is (equal alice (getf (th-sr-record id alice) :user)))
      (is (equal alice (getf (th-sr-record id "admin") :user))))))

(test settings-row-owner-and-admin-still-update
  "The arm closes nothing for those who hold the row: alice updates her
own row with a partial payload and the value lands; admin updates
alice's row; alice's be-list :settings returns that one row carrying
:update :true — the flag the Settings tab's auto-open reads — and
bob's list does not contain it. True before the arm and after it."
  (th-sr-with-users (alice bob)
    (let ((id (th-sr-settings-id alice)))
      (is (equal id (be-update :settings id '(:bio "alice-own") alice)))
      (is (equal "alice-own" (getf (th-sr-record id alice) :bio)))
      (is (equal id
            (be-update :settings id '(:display-name "Alice, Admin-Set")
              "admin")))
      (is (equal "Alice, Admin-Set"
            (getf (th-sr-record id alice) :display-name)))
      (let ((rows (getf (be-list :settings alice) :records)))
        (is (= 1 (length rows)))
        (is (equal id (getf (car rows) :id)))
        (is (eq :true (getf (car rows) :update))))
      (is-false (member id
                  (mapcar (lambda (r) (getf r :id))
                    (getf (be-list :settings bob) :records))
                  :test #'equal)))))

(test settings-row-guest-still-denied
  "The arm opens nothing: guest holds no settings role, so the type
check already refuses — guest reads no settings row and cannot update
one. True before the arm and after it."
  (let ((id (th-sr-settings-id "admin")))
    (is-false (member "settings" (a:list-user-role-names *rbac* "guest")
                :test #'string=))
    (is-false (user-allowed-resource "guest" id "read"))
    (is-false (user-allowed-resource "guest" id "update"))
    (is-false (th-sr-record id "guest"))
    (is-false (be-id :settings '((:settings :user :eq "admin")) "guest"))
    (signals validation-error
      (be-update :settings id '(:bio "guest-was-here") "guest"))
    (is-false (equal "guest-was-here"
                  (getf (th-sr-record id "admin") :bio)))))

(test settings-row-rest-cross-user-denied
  "Through the REST handlers (the th-atr harness): bob's /api/update on
alice's row aborts 400 in both spellings, the uuid and the :user
filter, with the backend's refusal as the message, and the row is
unchanged; alice's own update returns her row id; bob's /api/item and
/api/id answer a null result."
  (th-sr-with-users (alice bob)
    (let* ((id (th-sr-settings-id alice))
           (bio (getf (th-sr-record id alice) :bio))
           (*atr-token-users* (append
                                (list (cons "sr-token-alice" alice)
                                  (cons "sr-token-bob" bob))
                                *atr-token-users*)))
      (dolist (filters (list id `((:settings :user :eq ,alice))))
        (handler-case
            (progn
              (th-atr-rest-update
                :tree `(:type "settings" :filters ,filters
                        :data (:bio "pwned-via-rest"))
                :token "sr-token-bob")
              (fail "bob's /api/update on alice's settings row (~a) should have aborted 400"
                filters))
          (atr-aborted (e)
            (is (= 400 (atr-aborted-code e)) "~a" filters)
            (is-true (re:scan "does not have update permission"
                       (atr-aborted-message e))
              "~a" filters))))
      (is (equal bio (getf (th-sr-record id alice) :bio)))
      (is (equal id
            (th-atr-rest-update
              :tree `(:type "settings" :filters ,id
                      :data (:bio "alice-own"))
              :token "sr-token-alice")))
      (is (equal "alice-own" (getf (th-sr-record id alice) :bio)))
      (is (null (th-atr-rest-item :type "settings" :id id
                  :token "sr-token-bob")))
      (is (null (th-atr-rest-id :type "settings"
                  :filters (format nil "[[\"settings\",\"user\",\"eq\",\"~a\"]]"
                    alice)
                  :token "sr-token-bob"))))))
