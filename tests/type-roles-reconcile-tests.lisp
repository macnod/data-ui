;; Purpose: The :type-roles reconcile (backlog item
;;   ":visible-only-to and :type-roles reconcile", Part 2).
;;   add-type-roles attaches each type's declared roles to its type
;;   resource and removes every role the declaration no longer names —
;;   never admin, never a row's roles — so tightening :type-roles needs
;;   no hand SQL and an older snapshot cannot bring grants back.
;;   One suite. Each test opens a fresh with-model of the fixture,
;;   because the tests change role links and swap models (the se-test
;;   shape); the log capture uses ia-debug-log, so id-array-tests.lisp
;;   is loaded first by the runner.
;; Author: Sofia (via loop-implement-plan)
;; Created: 2026-12-24

(in-package :data-ui)

(def-suite type-roles-reconcile-suite
  :description "add-type-roles as a reconcile: a converged database is
left alone, a runtime grant or a tightened role is detached from the
type resource at the next start or heal (one warning each, reported
under :removed), declared roles are re-attached, and rows and
memberships are never touched (type-roles-reconcile-test fixture)")

(in-suite type-roles-reconcile-suite)

;;; ---------------------------------------------------------------------------
;;; The test form
;;; ---------------------------------------------------------------------------

(defmacro trr-test (name docstring &body body)
  "A FiveAM test that starts from a fresh with-model of the fixture (the
se-test shape): the suite changes role links and swaps models, so one
shared context would leak from test to test."
  `(test ,name ,docstring
     (with-model "type-roles-reconcile-test" nil
       ,@body)))

;;; ---------------------------------------------------------------------------
;;; Helpers (trr-)
;;; ---------------------------------------------------------------------------

(defun trr-model ()
  "The type-roles-reconcile-test fixture as set-model reads it — a fresh
model plist per call, so variants built from it share no structure with
*compiled-model* or with each other (the se-fixture-model shape)."
  (cadr (read-model-text
          (u:slurp (resolve-model-path "type-roles-reconcile-test")))))

(defun trr-without-role (type-key role)
  "A copy of the fixture whose TYPE-KEY's :type-roles lacks ROLE (the
se-model-with-type shape): the tightened model."
  (let* ((model (trr-model))
         (roles (remove role
                   (u:tree-get model :types type-key :type-roles)
                   :test #'equal)))
    (add-to-plist model
      (list :types
        (loop for key in (getf model :types) by #'cddr
          for def in (cdr (getf model :types)) by #'cddr
          append (list key (if (eq key type-key)
                             (add-to-plist def (list :type-roles roles))
                             def)))))))

(defun trr-seed ()
  "Seed the fixture: trr-reader holds post-readers, and one post by
admin whose row carries post-readers and public. Returns the post's
id."
  (th-make-user "trr-reader" :roles '("post-readers"))
  (be-insert :posts '(:name "trr-post") "admin"
    :roles '("post-readers" "public")))

(defun trr-post-roles ()
  "The roles on type-posts, sorted."
  (u:safe-sort
    (a:list-resource-role-names *rbac* (type-resource-name :posts))
    :predicate #'string<))

(defun trr-capture (thunk)
  "Run THUNK — a heal-model pass — under the ia-debug-log device (a
temporary plain-format p-log sink on a string stream) and return
(values result log): the pass's report, and what it wrote to the log
(the se-capture-pass shape). The device returns the text alone, so the
report leaves the thunk through a closure."
  (let ((result nil))
    (let ((log (ia-debug-log (lambda () (setf result (funcall thunk))))))
      (values result log))))

(defun trr-warnings (log)
  "The lines of LOG that are p-log warnings (the se-warnings shape):
the plain log format spells the :warn severity [WARN]."
  (remove-if-not (lambda (line) (search "[warn]" line :test #'char-equal))
    (re:split "\\n" log)))

(defun trr-warnings-under (in log)
  "The [WARN] lines of LOG written under IN — the value of a p-log
entry's :in key, which the plain format spells in=<name>."
  (remove-if-not (lambda (line)
                   (search (format nil "in=~a" in) line :test #'equal))
    (trr-warnings log)))

(defun trr-removed (report)
  "The report's :removed entries, nil when the key is absent."
  (getf report :removed))

(defun trr-runtime-entry (type-key)
  "The :removed entry a pass reports for the trr-runtime grant on
TYPE-KEY."
  (list :kind :type-role :type-key type-key
    :resource-name (type-resource-name type-key)
    :role "trr-runtime"))

(defun trr-grant-runtime (type-key)
  "Attach a role no model declares to TYPE-KEY's type resource, the way
an administrator does by hand: a:add-role makes trr-runtime (linked to
admin), and be-add-type-roles attaches it."
  (a:add-role *rbac* "trr-runtime" :permissions '("read"))
  (be-add-type-roles type-key "admin" "trr-runtime"))

(defun trr-fresh-start (model)
  "The fresh-process path over the standing database: no model compiled,
then set-model on MODEL — the nil guard stands in for a fresh process and
skips reset-tables. Returns set-model's two values, its summary and its
report."
  (setf *compiled-model* nil)
  (set-model model))

;;; ---------------------------------------------------------------------------
;;; A converged database
;;; ---------------------------------------------------------------------------

(trr-test trr-converged-database-is-left-alone
  "A database that matches its model is left alone: heal-model returns
exactly (:added nil :drift nil) — no :removed key when nothing was
detached — and nothing is logged at warning level under
in=add-type-roles."
  (multiple-value-bind (report log)
      (trr-capture
        (lambda ()
          (prog1 (heal-model)
            ;; A control warning, so that "nothing was logged" below
            ;; reads the capture and not a closed sink.
            (pl:pwarn :in "trr-test-control" :note "capture is live"))))
    (is (equal report '(:added nil :drift nil)))
    (is-false (member :removed report)
      "no :removed key when nothing was detached")
    (is (= 1 (length (trr-warnings log)))
      "only the control warning was logged")
    (is (null (trr-warnings-under "add-type-roles" log))
      "the converged pass logs nothing under add-type-roles")))

;;; ---------------------------------------------------------------------------
;;; heal-model: detach, re-attach
;;; ---------------------------------------------------------------------------

(trr-test trr-heal-removes-a-runtime-grant
  "A role attached to a type by hand — trr-runtime, which no model
declares — is detached by heal-model: the report carries under
:removed exactly its entry, type-posts is back to its declaration plus
admin, the log holds one [WARN] line naming the type and the role, and
a second heal is clean. The role itself stands: the reconcile removes
a type's link, never a role."
  (trr-grant-runtime :posts)
  (is-true (member "trr-runtime" (trr-post-roles) :test #'equal)
    "precondition: the grant stands")
  (multiple-value-bind (report log)
      (trr-capture #'heal-model)
    (is (equal (list (trr-runtime-entry :posts)) (trr-removed report)))
    (is (equal '("admin" "post-readers" "post-writers" "public")
           (trr-post-roles)))
    (let ((lines (trr-warnings-under "add-type-roles" log)))
      (is (= 1 (length lines)))
      (is-true (search "type-key=posts" (first lines)
                  :test #'char-equal)
        "the warning names the type")
      (is-true (search "role=trr-runtime" (first lines))
        "the warning names the role")))
  (is-true (a:get-id *rbac* "roles" "trr-runtime")
    "the role is not deleted")
  (multiple-value-bind (report log)
      (trr-capture #'heal-model)
    (is (equal report '(:added nil :drift nil))
      "a second heal is clean")
    (is (null (trr-warnings-under "add-type-roles" log)))))

(trr-test trr-heal-still-reattaches-declared-roles
  "The add side stands: a declared role detached by hand (post-readers,
through be-remove-type-roles) is attached again by heal-model, nothing
is detached, and no warning is logged."
  (be-remove-type-roles :posts "admin" "post-readers")
  (is-false (member "post-readers" (trr-post-roles) :test #'equal)
    "precondition: the declared role is gone")
  (multiple-value-bind (report log)
      (trr-capture #'heal-model)
    (is (equal report '(:added nil :drift nil)))
    (is (null (trr-warnings log))
      "reattaching a declared role logs no warning")
    (is (equal '("admin" "post-readers" "post-writers" "public")
           (trr-post-roles)))))

(trr-test trr-built-in-type-reconciled-too
  "A built-in type resource is reconciled the same way: the same
runtime grant on type-users is detached by heal-model and reported —
the stale grant a redeclaration of a built-in used to leave behind
(gotcha 16 of docs/model-reference.md)."
  (trr-grant-runtime :users)
  (multiple-value-bind (report log)
      (trr-capture #'heal-model)
    (is (equal (list (trr-runtime-entry :users)) (trr-removed report)))
    (is-false (member "trr-runtime"
                (a:list-resource-role-names *rbac*
                  (type-resource-name :users))
                :test #'equal))
    (is (= 1 (length (trr-warnings-under "add-type-roles" log))))))

;;; ---------------------------------------------------------------------------
;;; The fresh start: a tightened declaration
;;; ---------------------------------------------------------------------------

(trr-test trr-fresh-start-removes-a-tightened-role
  "The deploy path: with post-readers tightened out of :posts's
:type-roles, a fresh start (no model compiled, then set-model — the
nil guard skips reset-tables) detaches it from type-posts and reports
it under :removed; nothing is added and nothing is drift, the summary
is still the type/table list, the seeded row survives, and one warning
is logged."
  (let ((id (trr-seed))
        (summary nil)
        (report nil))
    (let ((log (ia-debug-log
                 (lambda ()
                   (multiple-value-setq (summary report)
                     (trr-fresh-start
                       (trr-without-role :posts "post-readers")))))))
      (is (equal
            (list (list :kind :type-role :type-key :posts
                        :resource-name "type-posts"
                        :role "post-readers"))
            (trr-removed report)))
      (is (null (getf report :added)))
      (is (null (getf report :drift)))
      (is (equal (getf summary :posts)
             (u:tree-get *compiled-model* :posts :table-name))
        "set-model's first value is still its type/table summary")
      (is (equal "trr-post"
             (getf (getf (be-rec id "admin" :type-key :posts) :record)
               :name))
        "the seeded row survives")
      (is (equal '("admin" "post-writers" "public") (trr-post-roles)))
      (let ((lines (trr-warnings-under "add-type-roles" log)))
        (is (= 1 (length lines)))
        (is-true (search "role=post-readers" (first lines))
          "the warning names the role")))))

(trr-test trr-rows-and-memberships-untouched
  "The reconcile touches type resources only: after the tightened start
the seeded row's own resource still carries post-readers, trr-reader
still holds it, and trr-reader still reads the row."
  (let ((id (trr-seed)))
    (trr-fresh-start (trr-without-role :posts "post-readers"))
    (is-true (member "post-readers"
                (a:list-resource-role-names *rbac*
                  (id-to-resource-name id))
                :test #'equal)
      "the row's own resource keeps the role")
    (is-true (a:user-has-role *rbac* "trr-reader" "post-readers")
      "the membership is untouched")
    (is (equal "trr-post"
           (getf (getf (be-rec id "trr-reader" :type-key :posts) :record)
             :name))
      "trr-reader still reads the row")))

(trr-test trr-rollback-restores-the-grant
  "Rollback is symmetric: from the tightened model, the same two steps
with the fixture's own model put post-readers back on type-posts, and
nothing is detached and no warning logged."
  (trr-seed)
  (trr-fresh-start (trr-without-role :posts "post-readers"))
  (is-false (member "post-readers" (trr-post-roles) :test #'equal)
    "precondition: the tightened start detached it")
  (let ((report nil))
    (let ((log (ia-debug-log
                 (lambda ()
                   (setf report
                     (nth-value 1 (trr-fresh-start (trr-model))))))))
      (is-false (member :removed report)
        "nothing is detached on the way back")
      (is (null (trr-warnings log))
        "reattaching the declared role logs no warning")
      (is (equal '("admin" "post-readers" "post-writers" "public")
             (trr-post-roles))))))

(trr-test trr-joiner-gets-no-resource
  "An internal joiner gets no type resource and none is made for it:
no type-post-tags resource stands after set-model, and heal-model
creates none."
  (is-false (a:get-id *rbac* "resources"
                (type-resource-name :post-tags)))
  (heal-model)
  (is-false (a:get-id *rbac* "resources"
                (type-resource-name :post-tags))))
