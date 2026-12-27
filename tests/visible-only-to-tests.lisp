;; Purpose: The :visible-only-to type key (backlog item
;;   ":visible-only-to and :type-roles reconcile", Part 1). A type
;;   that declares the key is offered as a tab only to a holder of one
;;   of the listed roles — or of the admin role — while its type
;;   resource, its rows and its /p/ eligibility stay as declared.
;;   Two suites, by what they need.
;;
;;   visible-only-to-compile needs neither a model nor a database: it
;;   runs the validator and compile-model bare, on the fixture's types
;;   and on hand-built type defs.
;;
;;   visible-only-to-behavior runs on visible-only-to-test seeded by
;;   vot-seed. The tests that read rows reset and clear their own
;;   (vot-reset / vot-clear), so no test inherits another's rows and
;;   none leaves any behind, whatever the order.
;;
;;   The wire assertions reuse the th-atr harness of
;;   api-type-roles-access-tests.lisp, which data-ui.asd loads first.
;; Author: Sofia (via loop-implement-plan)
;; Created: 2026-12-24

(in-package :data-ui)

(def-suite visible-only-to-suite
  :description ":visible-only-to type key: validator and compile-path
probes, and the tab, row-access and wire behavior it leaves untouched
(visible-only-to-test fixture)")

(def-suite visible-only-to-compile
  :in visible-only-to-suite
  :description "Pure compile probes (no model, no DB)")

(def-suite visible-only-to-behavior
  :in visible-only-to-suite
  :description "be-types / be-list / REST behavior on the
visible-only-to-test fixture")

(in-suite visible-only-to-compile)

;;; ---------------------------------------------------------------------------
;;; Compile: helpers
;;; ---------------------------------------------------------------------------

(defun vot-read-model (relative-path)
  "The raw plist of the model file at RELATIVE-PATH under the package
root, read the way set-model reads a file (the mbn-read-model shape,
defined here so this file carries no load-order dependency)."
  (cadr (read-model-text
          (u:slurp (u:join-paths *package-root* relative-path)))))

(defun vot-fixture-types ()
  "The :types of the visible-only-to-test fixture, as set-model reads
them — a fresh plist per call, so a variant built from it shares no
structure with another."
  (getf (vot-read-model "models/test/visible-only-to-test.lisp") :types))

(defun vot-types-with (type-key &rest changes)
  "The fixture's :types with CHANGES (a plist) merged over TYPE-KEY's
definition — the se-model-with-type shape, on :types."
  (add-to-plist (vot-fixture-types)
    (list type-key
      (add-to-plist (getf (vot-fixture-types) type-key) changes))))

(defun vot-probe-def (&rest keys)
  "A minimal table type-def for the validator's direct probes, for the
type key :x: the fields, views and list-form compile-model asks of a
display type, plus KEYS (a plist) — no :display and no :type-roles
unless KEYS name them (the pd-base-type-def shape, with the two keys
the probes vary left to the caller)."
  (append
    '(:table t
      :views (:main (:tables (:x)))
      :fields
      (:name (:type :text :identity t
               :ui (:label "N")
               :source (:view :main :column :name :agg :first)
               :column t :not-null t))
      :list-form (:fields t))
    keys))

(defun vot-signal-text (thunk)
  "The message of the error THUNK signals, or :no-error when THUNK
returns."
  (handler-case
      (progn (funcall thunk) :no-error)
    (error (e) (format nil "~a" e))))

(defun vot-names-key-p (text)
  "T when TEXT — an error message — names :visible-only-to. ~s prints
a keyword in the reader's case, so the match ignores it."
  (search ":visible-only-to" text :test #'char-equal))

(defun vot-names-both-p (text type-name role)
  "T when TEXT — an error message — names TYPE-NAME (a string such as
\"notes\", matched after the colon) and ROLE."
  (and (search (format nil ":~a" type-name) text :test #'char-equal)
       (search role text :test #'equal)))

;;; ---------------------------------------------------------------------------
;;; Compile: the key rides the compiled definition
;;; ---------------------------------------------------------------------------

(test vot-key-rides-verbatim
  "The fixture's types compile with the key, and it rides the compiled
definition verbatim: :notes and :images each carry the one role they
declare, and :models — which declares no key — carries none."
  (let ((m (compile-model (vot-fixture-types))))
    (is (equal '("note-writers") (u:tree-get m :notes :visible-only-to)))
    (is (equal '("image-uploaders")
           (u:tree-get m :images :visible-only-to)))
    (is-false (member :visible-only-to (getf m :models)))))

(test vot-undeclared-role-signals-naming-both
  "A listed role the type does not declare is a compile error naming
the key, the type and the role — the one compile-time catch for a
misspelled role, which would otherwise hide the tab from everyone but
admin."
  (let ((text (vot-signal-text
                (lambda ()
                  (compile-model (vot-types-with :notes
                                    :visible-only-to
                                      '("note-writers" "gatekeepers")))))))
    (is-false (eq text :no-error))
    (is-true (vot-names-key-p text))
    (is-true (vot-names-both-p text "notes" "gatekeepers"))))

(test vot-permission-form-is-judged-by-name
  "The (role-name perm…) declaration form is judged by role name: a
:type-roles entry (\"note-writers\" :read) satisfies a :visible-only-to
that lists \"note-writers\"."
  (let ((m (compile-model (vot-types-with :notes
                         :type-roles '(("note-writers" :read) "public")))))
    (is (equal '("note-writers") (u:tree-get m :notes :visible-only-to)))))

(test vot-admin-alone-passes
  "A type that declares no :type-roles compiles with :visible-only-to
(\"admin\"): every type resource carries admin, so the name is in the
type's effective declaration."
  (finishes
    (compile-model
      (list :x (vot-probe-def :display t :visible-only-to '("admin"))))))

(test vot-shape-rejections
  "The value has the :api-roles shape or the model does not compile,
each rejection naming the key: an empty list, nil, a bare string, a
keyword entry, an integer entry, an empty string, and a repeated
name."
  (dolist (bad (list '() 'nil "note-writers" '(:keyword-entry) '(42)
                  '("") '("note-writers" "note-writers")))
    (let ((text (vot-signal-text
                  (lambda ()
                    (compile-model
                      (list :x (vot-probe-def :display t
                                :type-roles '("r")
                                :visible-only-to bad)))))))
      (is-false (eq text :no-error) "~s must signal" bad)
      (is-true (vot-names-key-p text)
        "~s: the message names the key" bad))))

(test vot-no-tab-rejections
  "No tab, no key: :display nil, a table type that omits :display,
and :internal t are each rejected naming the type (be-types collects
display, non-internal types only), while :display t passes. A rollup
omitting :display (it defaults to t) and a page may carry the key."
  (dolist (probe
           (list
             (cons ":display nil"
               (vot-probe-def :display nil :type-roles '("r")
                 :visible-only-to '("r")))
             (cons ":display omitted"
               (vot-probe-def :type-roles '("r")
                 :visible-only-to '("r")))
             (cons ":internal t"
               (vot-probe-def :display t :internal t
                 :type-roles '("r") :visible-only-to '("r")))))
    (let ((text (vot-signal-text
                  (lambda ()
                    (valid-visible-only-to :x (cdr probe))))))
      (is-false (eq text :no-error) "~a must signal" (car probe))
      (is (search "type :x" text :test #'char-equal)
        "~a: the message names the type" (car probe))))
  (finishes
    (valid-visible-only-to :x
      (vot-probe-def :display t :type-roles '("r")
        :visible-only-to '("r"))))
  (finishes
    (valid-visible-only-to :hot
      (list :rollup t :type-roles '("r") :visible-only-to '("r"))))
  (finishes
    (valid-visible-only-to :hot
      (list :page t :type-roles '("r") :visible-only-to '("r")))))

(test vot-builtin-redeclaration-rejected
  "A redeclaration of a built-in type may not carry the key:
valid-base-type-overrides already rejects every key but :type-roles,
naming the key (the tro-reject-extra-keys precedent)."
  (let ((text (vot-signal-text
                (lambda ()
                  (compile-model
                    (list :x (vot-probe-def :display t
                              :type-roles '("r"))
                      :users (list :type-roles '("admin")
                               :visible-only-to '("admin"))))))))
    (is-false (eq text :no-error))
    (is-true (vot-names-key-p text))))

(test vot-modelbank-declares-the-key
  "models/modelbank.lisp compiles and declares the key on Images, Tags,
Notes and Directories — Model Bank is the first user — with every
:type-roles unchanged: each of the four still declares public, so the
public rows stay readable and /p/ stays eligible."
  (let ((m (compile-model
             (getf (vot-read-model "models/modelbank.lisp") :types))))
    (dolist (type-key '(:images :tags :notes))
      (is (equal '("models-user")
             (u:tree-get m type-key :visible-only-to))
        "~a: the key lists models-user" type-key)
      (is-true (member "public" (getf (getf m type-key) :type-roles)
                  :test #'equal)
        "~a: public stays declared" type-key))
    (is (equal '("directories-user")
           (u:tree-get m :directories :visible-only-to)))
    (is-true (member "public"
                (getf (getf m :directories) :type-roles)
              :test #'equal))))

;;; ---------------------------------------------------------------------------
;;; Behavior: helpers
;;; ---------------------------------------------------------------------------

(in-suite visible-only-to-behavior)

(defun vot-type-names (user)
  "Type keys from (be-types USER), as a list of keywords (the
tro-type-names shape): be-types returns plists — search with (getf
entry :name)."
  (loop for entry in (be-types user)
    collect (getf entry :name)))

(defun vot-seed ()
  "Seed the visible-only-to-test fixture's standing state and nothing
else: one model row as admin (vot-model, the parent of every note) and
three users made with th-make-user — vot-writer, holding note-writers;
vot-plain, holding no role beyond a fresh user's; vot-admin-two,
holding admin and not note-writers. Returns the model's name, which
with-model binds to *fixture*. Inserts no note and no image: those are
made and removed by vot-reset and vot-clear."
  (be-insert :models '(:name "vot-model") "admin")
  (th-make-user "vot-writer" :roles '("note-writers"))
  (th-make-user "vot-plain")
  (th-make-user "vot-admin-two" :roles '("admin"))
  "vot-model")

(defun vot-clear ()
  "Delete every :images row and every :notes row as admin, by id over
(be-list … :limit 100). Deleting an image row removes its file
(delete-file-or-directory), so the file root is left as it was found.
Touches no :directories row: / is the fixture's."
  (dolist (type-key '(:images :notes))
    (dolist (record (getf (be-list type-key "admin" :limit 100) :records))
      (be-delete type-key (getf record :id) "admin"))))

(defun vot-image (logical-path user &key (roles nil))
  "Create an :images row the way an upload would (th-make-file, then
be-insert with the file token — the pp-image shape). Returns the row
id."
  (let ((token (th-make-file :images logical-path
                  :data-string "vot image bytes")))
    (be-insert :images
      (list (path-field :images) logical-path :user user)
      user :roles roles :file-token token)))

(defun vot-reset ()
  "Call vot-clear, then insert four rows as admin and return their ids
as a plist: :public-note (roles public), :private-note (no roles),
:public-image (roles public, its file /vot-public.txt) and
:private-image (no roles, its file /vot-private.txt)."
  (vot-clear)
  (list
    :public-note (be-insert :notes
                    '(:title "vot-public" :model "vot-model"
                      :body "public")
                    "admin" :roles '("public"))
    :private-note (be-insert :notes
                     '(:title "vot-private" :model "vot-model"
                       :body "private")
                     "admin")
    :public-image (vot-image "/vot-public.txt" "admin" :roles '("public"))
    :private-image (vot-image "/vot-private.txt" "admin")))

(defmacro vot-with-rows (ids &body body)
  "Run BODY with IDS bound to (vot-reset)'s plist, and clear the rows
on every exit — a failure included — so that no test inherits
another's rows and none leaves any behind."
  `(let ((,ids nil))
     (unwind-protect
         (progn
           (setf ,ids (vot-reset))
           ,@body)
       (vot-clear))))

;;; ---------------------------------------------------------------------------
;;; Behavior: the tab
;;; ---------------------------------------------------------------------------

(test vot-guest-and-plain-user-lose-the-tab
  "Guest and a signed-in user holding no listed role get neither the
Notes nor the Images tab, and keep Models — the control. The
precondition is asserted: vot-plain holds public, so it has read on
both type resources and would have both tabs without the key."
  (dolist (user (list *guest-user* "vot-plain"))
    (let ((names (vot-type-names user)))
      (is-false (member :notes names) "~a: no Notes tab" user)
      (is-false (member :images names) "~a: no Images tab" user)
      (is (member :models names) "~a: the Models tab stays" user)))
  (is-true (a:user-has-role *rbac* "vot-plain" "public")
    "precondition: vot-plain holds public")
  (dolist (type-key '(:notes :images))
    (is-true (a:user-allowed *rbac* "vot-plain" "read"
                (type-resource-name type-key))
      "precondition: vot-plain reads the ~a type resource" type-key)))

(test vot-holder-and-admin-keep-the-tab
  "A holder of the listed role and admin both get the Notes tab."
  (is (member :notes (vot-type-names "vot-writer")))
  (is (member :notes (vot-type-names "admin"))))

(test vot-second-admin-keeps-the-tab
  "A second admin holds neither note-writers nor any role created
after its grant, and gets the tab: the gate offers it to a holder of
the admin role."
  (is-false (a:user-has-role *rbac* "vot-admin-two" "note-writers"))
  (is (member :notes (vot-type-names "vot-admin-two"))))

(test vot-type-resource-untouched
  "The key creates no role and detaches none: each narrowed type's
resource carries exactly its declaration plus admin."
  (is (equal '("admin" "note-writers" "public")
         (u:safe-sort
           (a:list-resource-role-names *rbac*
             (type-resource-name :notes))
           :predicate #'string<)))
  (is (equal '("admin" "image-uploaders" "public")
         (u:safe-sort
           (a:list-resource-role-names *rbac*
             (type-resource-name :images))
           :predicate #'string<))))

;;; ---------------------------------------------------------------------------
;;; Behavior: the rows stay readable
;;; ---------------------------------------------------------------------------

(test vot-guest-still-reads-a-public-row
  "The tab is hidden, not the content: a public note is in guest's and
vot-plain's be-list and comes back from be-rec for both, and the
private note is in neither."
  (vot-with-rows ids
    (let ((public-id (getf ids :public-note))
          (private-id (getf ids :private-note)))
      (dolist (user (list *guest-user* "vot-plain"))
        (let ((listed (mapcar (lambda (r) (getf r :id))
                            (getf (be-list :notes user) :records))))
          (is (member public-id listed :test #'equal)
            "~a: the public note is listed" user)
          (is-false (member private-id listed :test #'equal)
            "~a: the private note is not listed" user))
        (is (equal "vot-public"
               (getf (getf (be-rec public-id user :type-key :notes)
                       :record)
                 :title))
          "~a: the public note reads" user)
        (is-false (getf (be-rec private-id user :type-key :notes)
                   :record)
          "~a: the private note does not read" user)))))

(test vot-wire
  "Through the handlers, with guest and admin behind the harness's
tokens: /api/types carries models for guest and neither notes nor
images, and all three for admin; /api/list returns guest the public
note and not the private one; /api/item returns guest the public
note's record and nothing for the private one."
  (let ((*atr-token-users*
           '(("vot-guest" . "guest") ("vot-admin" . "admin"))))
    (let ((guest-json (th-atr-call #'rest-types :token "vot-guest"
                       :render-json t))
          (admin-json (th-atr-call #'rest-types :token "vot-admin"
                       :render-json t)))
      (is (search "\"name\":\"models\"" guest-json))
      (is-false (search "\"name\":\"notes\"" guest-json))
      (is-false (search "\"name\":\"images\"" guest-json))
      (dolist (name '("models" "notes" "images"))
        (is (search (format nil "\"name\":\"~a\"" name) admin-json)
          "admin's /api/types carries ~a" name)))
    (vot-with-rows ids
      (let ((listed (mapcar (lambda (r) (getf r :id))
                          (getf (th-atr-rest-list :type "notes"
                                  :token "vot-guest")
                            :records))))
        (is (equal (list (getf ids :public-note)) listed))
        (is-false (member (getf ids :private-note) listed
                    :test #'equal)))
      (let ((result (th-atr-rest-item :type "notes"
                      :id (getf ids :public-note)
                      :form "update-form" :token "vot-guest")))
        (is (equal "vot-public" (getf (getf result :record) :title))))
      (is (null (th-atr-rest-item :type "notes"
                  :id (getf ids :private-note)
                  :form "update-form" :token "vot-guest"))))))

(test vot-wire-file
  "The /api/file half, on the narrowed file-bearing type: with only the
transfer stubbed (h:handle-static-file returns the path it is handed),
fs-path and the row lookup run for real. Guest is served the public
file of a type whose tab it is not offered, and the private file is
403."
  (vot-with-rows ids
    ;; the two rows under test stand
    (is-true (and (getf ids :public-image) (getf ids :private-image)))
    (th-atr-with-stubs (list (list 'h:handle-static-file
                               (lambda (path &optional content-type)
                                 (declare (ignore content-type))
                                 path)))
      (is (equal (fs-path :images "/vot-public.txt")
             (th-atr-rest-file :type "images" :path "/vot-public.txt"
               :token "atr-token-guest")))
      (handler-case
          (progn
            (th-atr-rest-file :type "images" :path "/vot-private.txt"
              :token "atr-token-guest")
            (fail "the private file should have been denied"))
        (atr-aborted (e) (is (= 403 (atr-aborted-code e))))))))

;;; ---------------------------------------------------------------------------
;;; Behavior: /p/ eligibility and the landing page
;;; ---------------------------------------------------------------------------

(test vot-public-eligibility-unchanged
  "/p/ eligibility reads the type's roles alone: :notes is in
(public-types) while it is absent from guest's be-types."
  (is (member :notes (public-types)))
  (is-false (member :notes (vot-type-names *guest-user*))))

(test vot-landing-page-falls-back
  "With :notes configured as the landing page, guest — who is not
offered the tab — lands on :models, the first type it can reach, and
vot-writer lands on :notes."
  (let ((*top-level-settings* (add-to-plist *top-level-settings*
                                  (list :landing-page :notes))))
    (is (eq :models (be-landing-page *guest-user*)))
    (is (eq :notes (be-landing-page "vot-writer")))))
