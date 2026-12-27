;; Purpose: :ui :hide-label scoped-value tests (backlog item
;;   "Scoped :hide-label values"): the value rule (:add / :update /
;;   :view / :everywhere, legacy t, explicit nil, absent), the :help
;;   combination rule narrowed to hidden-everywhere, the one backend
;;   predicate label-hidden-on-form-p, the featured-link field's
;;   independence from :hide-label, the wire (the boolean key kept,
;;   scope keywords as lowercase strings, fe-fields verbatim), and the
;;   public renderer's view-surface matrix. Compile, wire and renderer
;;   probes run bare — no model fixture, no database: the suite binds
;;   *compiled-model* itself (the hidden-by-default-tests.lisp pattern).
;; Author: Sofia
;; Created: 2026-12-27
;; Prompt: the item's canonical plan, "Plan: Scoped :hide-label values"
;;   (kind Synthesized), via loop-implement-plan

(in-package :data-ui)

(def-suite scoped-hide-label-suite
  :description "The :ui :hide-label scoped values: the value rule, the
:help combination rule, label-hidden-on-form-p, the featured-link
independence, the wire, and the public renderer's view surface")

(in-suite scoped-hide-label-suite)

;;; --- Helpers ---
;;;
;;; scoped-hide-label-suite reuses widget-compile
;;; (widget-tests.lisp) and iw-count (identity-wire-tests.lisp), both
;;; loaded earlier by data-ui.asd.

(defun shl-probe-field (ui)
  "A (field-key . def) pair for widget-compile: the stored text field
:body carrying UI."
  (cons :body
    (list :type :text :ui ui
      :source '(:view :main :column :body :agg :first)
      :column t)))

(defun shl-field (key label widget &key (hide-label nil hide-label-p)
                                     (help nil help-p))
  "One stored text field def for shl-types: field KEY, :label LABEL,
:widget WIDGET; :hide-label HIDE-LABEL when the keyword is supplied
(an explicit nil is a legal spelling and rides as a present nil), and
:help HELP when supplied."
  (append
    (list :type :text
      :ui (append (list :label label :widget widget)
                  (when hide-label-p (list :hide-label hide-label))
                  (when help-p (list :help help)))
      :source (list :view :main :column key :agg :first)
      :column t)))

(defun shl-types ()
  "Types plist: :shl-post, an ordinary table type with all four forms,
whose fields each carry one :hide-label spelling — :summary :view and
:legacy t on :textarea, :patch :everywhere and :note :update on :code,
:draft :add with :help, :shown an explicit nil, :plain no key — and
:site, a :link field with :open-label, carrying :view. :title is the
identity."
  (list
    :shl-post
    (list :table t :create :auto :update :auto :delete :auto
      :type-roles '("shl-users")
      :views '(:main (:tables (:shl-post)))
      :fields (list
                :title (list :type :text :identity t
                          :ui '(:label "Title" :widget :textbox)
                          :source '(:view :main :column :title :agg :first)
                          :column t :not-null t)
                :summary (shl-field :summary "Summary" :textarea
                             :hide-label :view)
                :legacy (shl-field :legacy "Legacy" :textarea :hide-label t)
                :patch (shl-field :patch "Patch" :code
                           :hide-label :everywhere)
                :draft (shl-field :draft "Draft" :textarea :hide-label :add
                           :help "Shown wherever the label is.")
                :note (shl-field :note "Note" :code :hide-label :update)
                :shown (shl-field :shown "Shown" :textbox :hide-label nil)
                :plain (shl-field :plain "Plain" :textbox)
                :site (list :type :text
                         :ui '(:label "Website" :widget :link
                               :open-label "Visit site" :hide-label :view)
                         :source '(:view :main :column :site :agg :first)
                         :column t))
      :list-form (list :fields t)
      :add-form (list :fields t)
      :update-form (list :fields t)
      :view-form (list :fields t))))

(defun shl-compile ()
  "Compile (shl-types) and return the whole compiled model plist —
the shape *compiled-model* holds and fe-fields looks type keys up
in. compile-model runs no SQL."
  (compile-model (shl-types)))

(defun shl-error-string (thunk)
  "Run THUNK, return nil when it returns normally, else the error
message string. Printed under :upcase, so a keyword the message
names reads as :ADD."
  (let ((*print-case* :upcase))
    (handler-case
        (progn (funcall thunk) nil)
      (error (e) (format nil "~a" e)))))

(defun shl-featured-types (demo-ui)
  "One ordinary table type, all four forms, whose :demo field — the
stored text column carrying DEMO-UI — is its :featured-link-field
(the widget-tests.lisp widget-link-featured-field shape)."
  (list
    :shl-site
    (list :table t :create :auto :update :auto :delete :auto
      :type-roles '("shl-users")
      :views '(:main (:tables (:shl-site)))
      :fields (list
                :title (list :type :text :identity t
                          :ui '(:label "Title" :widget :textbox)
                          :source '(:view :main :column :title :agg :first)
                          :column t :not-null t)
                :demo (list :type :text :ui demo-ui
                         :source '(:view :main :column :demo :agg :first)
                         :column t))
      :list-form (list :fields t)
      :add-form (list :fields t)
      :update-form (list :fields t)
      :view-form (list :fields t)
      :featured-link-field :demo)))

(defun shl-page-types (body-hide-label)
  "A :shl-pages content type and the :shl-about page projected from
it, whose :body overlay carries BODY-HIDE-LABEL (the page-type-tests.lisp
worked shape)."
  (list
    :shl-pages
    (list :table t :create :auto :update :auto :delete :auto
      :display t
      :type-roles '("editor")
      :fields (list
                :shl-slug (list :type :text :identity t :not-null t
                             :ui '(:label "Slug" :widget :textbox)
                             :source '(:view :main :column :shl-slug
                                       :agg :first)
                             :column t)
                :shl-title (list :type :text :not-null t
                              :ui '(:label "Title" :widget :textbox)
                              :source '(:view :main :column :shl-title
                                        :agg :first)
                              :column t)
                :shl-body (list :type :text
                             :ui '(:label "Body" :widget :markdown)
                             :source '(:view :main :column :shl-body
                                       :agg :first)
                             :column t))
      :list-form (list :fields t)
      :add-form (list :fields t)
      :update-form (list :fields t)
      :view-form (list :fields '(:shl-title :shl-body)))
    :shl-about
    (list :page t :of :shl-pages
      :filter '((:shl-pages :shl-slug :eq "about"))
      :type-roles '("public")
      :view-form '(:fields (:shl-title :shl-body))
      :fields (list :shl-title '(:ui (:label "Title"))
                    :shl-body (list :ui (list :widget :markdown
                                        :hide-label body-hide-label))))))

(defun shl-rollup-types ()
  "A composite-identity fact type hanging off :users through its
:shl-owner identity target, and :shl-board, the rollup over it whose
:shl-count measure carries :hide-label :view (the page-type-tests.lisp
tcomp / board shape)."
  (list
    :shl-fact
    (list :table t :create :auto :update :auto :delete :auto
      :display t
      :type-roles '("editor")
      :fields (list
                :shl-slug (list :type :text :identity t :not-null t
                             :ui '(:label "Slug" :widget :textbox)
                             :source '(:view :main :column :shl-slug
                                       :agg :first)
                             :column t)
                :shl-owner (list :type :text :identity t :not-null t
                              :ui '(:label "Owner" :widget :textbox)
                              :target :users
                              :source '(:view :main :table :users
                                        :column :name :agg :first)
                              :column t))
      :list-form (list :fields t)
      :add-form (list :fields t)
      :update-form (list :fields t)
      :view-form (list :fields '(:shl-slug)))
    :shl-board
    (list :rollup t
      :grain :users
      :type-roles '("editor")
      :views '(:main (:tables (:users :shl-fact)))
      :list-form (list :fields t)
      :fields (list
                :shl-name (list :source '(:view :main :table :users
                                            :column :name :agg :first)
                             :ui '(:label "User"))
                :shl-count (list :type :integer
                              :source '(:view :main :table :shl-fact
                                        :column :id :agg :count)
                              :ui '(:label "Count" :hide-label :view))))))

;;; --- Compile: the value rule ---

(test shl-scopes-compile-verbatim
  "Each scoped keyword is legal and survives compilation unchanged —
never normalized to t or to :everywhere."
  (dolist (scope '(:add :update :view :everywhere))
    (let ((ui (u:tree-get (widget-compile
                            (shl-probe-field
                              (list :label "Body" :widget :textarea
                                    :hide-label scope)))
                  :fields :body :ui)))
      (is (eq scope (getf ui :hide-label)) "~a survives" scope))))

(test shl-legacy-shapes-unchanged
  "Legacy t, an explicit nil, and an absent key keep their shapes: t
stays t, nil stays a present nil (getf alone could not tell it from
absent), and absence injects nothing."
  (let ((t-ui (u:tree-get (widget-compile
                            (shl-probe-field
                              '(:label "Body" :widget :textarea
                                :hide-label t)))
                  :fields :body :ui))
        (nil-ui (u:tree-get (widget-compile
                              (shl-probe-field
                                '(:label "Body" :widget :textarea
                                  :hide-label nil)))
                    :fields :body :ui))
        (bare-ui (u:tree-get (widget-compile
                               (shl-probe-field
                                 '(:label "Body" :widget :textarea)))
                     :fields :body :ui)))
    (is (eq t (getf t-ui :hide-label)))
    (is-true (member :hide-label (u:plist-keys nil-ui)))
    (is-false (getf nil-ui :hide-label))
    (is-false (member :hide-label (u:plist-keys bare-ui)))))

(test shl-rejects-other-values
  "Strings (\"view\" included), a number, an unknown keyword and a
list all signal validation-error from the value rule, and the
message names the whole legal set and the bad value. A one-element
list is rejected even earlier, by the plist-shape check."
  (dolist (bad (list "view" "yes" 1 :true :everywhere-else '(:add :update)))
    (let ((msg (shl-error-string
                  (lambda ()
                    (widget-compile
                      (shl-probe-field
                        (list :label "Body" :widget :textarea
                              :hide-label bad)))))))
      (is-true (search ":hide-label must be" msg)
        "~a is rejected by the value rule" bad)
      (dolist (legal '(":ADD" ":UPDATE" ":VIEW" ":EVERYWHERE"))
        (is-true (search legal msg)
          "the message names ~a for the bad value ~a" legal bad)))
    (signals validation-error
      (widget-compile
        (shl-probe-field
          (list :label "Body" :widget :textarea :hide-label bad)))))
  (signals error
    (widget-compile
      (shl-probe-field
        '(:label "Body" :widget :textarea :hide-label (:view))))))

;;; --- Compile: :help beside a scoped value ---

(test shl-help-with-scoped-value-compiles
  ":help beside each scoped value compiles with both keys intact: the
icon anchors to the label on the forms where it shows, and the
frontend omits it on the one form where the label is hidden."
  (dolist (scope '(:add :update :view))
    (let ((ui (u:tree-get (widget-compile
                            (shl-probe-field
                              (list :label "Body" :widget :textarea
                                    :help "See rules." :hide-label scope)))
                  :fields :body :ui)))
      (is (equal "See rules." (getf ui :help)))
      (is (eq scope (getf ui :hide-label))))))

(test shl-help-with-hidden-everywhere-signals
  ":help beside t or :everywhere — the two spellings that hide the
label on every form — signals the anchor error from finalize-ui,
naming the field and the offending value."
  (dolist (v '(t :everywhere))
    (let ((msg (shl-error-string
                  (lambda ()
                    (widget-compile
                      (shl-probe-field
                        (list :label "Body" :widget :textarea
                              :help "See rules." :hide-label v)))))))
      (is-true (search "anchor" msg))
      (is-true (search ":BODY" msg))
      (is-true (search (format nil ":hide-label ~s hides" v) msg)))))

(test shl-help-nil-with-everywhere-reports-value-error
  "The validation order holds for the new spelling: :help nil beside
:everywhere reports the help value error (valid-help-value runs
first), not the anchor error."
  (let ((msg (shl-error-string
               (lambda ()
                 (widget-compile
                   (shl-probe-field
                     '(:label "Body" :widget :textarea
                       :help nil :hide-label :everywhere)))))))
    (is-true (search ":help must be a string" msg))
    (is-false (search "anchor" msg))))

;;; --- Compile: the other form kinds ---

(test shl-page-field-compiles-with-scoped-value
  "A page field runs finalize-ui through valid-page-field-ui:
:hide-label :view on a page body compiles and survives verbatim. :add
and :update are inert on a page (it has no Add or Edit form) and are
documented as legal, not rejected — they compile the same way."
  (dolist (v '(:view :add :update))
    (let ((ui (u:tree-get (compile-model (shl-page-types v))
                :shl-about :fields :shl-body :ui)))
      (is (eq :markdown (getf ui :widget)))
      (is (eq v (getf ui :hide-label))))))

(test shl-rollup-field-compiles-with-scoped-value
  "A rollup measure runs finalize-ui too: a scoped value is inert
there (a rollup renders only its list, whose headers never read the
key) and legal, not rejected."
  (let ((ui (u:tree-get (compile-model (shl-rollup-types))
              :shl-board :fields :shl-count :ui)))
    (is (eq :view (getf ui :hide-label)))))

;;; --- Compile: the featured link ---

(test shl-featured-link-compiles-with-hide-label
  "Both featured-link widgets compile beside :view, :everywhere and
legacy t, keeping the featured-link key and the caption source
intact: :open-label for :link, :label for :textbox."
  (dolist (v '(:view :everywhere t))
    (let* ((m (compile-model
                (shl-featured-types
                  (list :widget :link :label "Website"
                        :open-label "Visit site" :hide-label v))))
           (ui (u:tree-get m :shl-site :fields :demo :ui)))
      (is (eq :demo (u:tree-get m :shl-site :featured-link-field)))
      (is (equal "Visit site" (getf ui :open-label)))
      (is (equal "Website" (getf ui :label)))
      (is (eq v (getf ui :hide-label))))
    (let* ((m (compile-model
                (shl-featured-types
                  (list :widget :textbox :label "Open demo" :hide-label v))))
           (ui (u:tree-get m :shl-site :fields :demo :ui)))
      (is (eq :demo (u:tree-get m :shl-site :featured-link-field)))
      (is (equal "Open demo" (getf ui :label)))
      (is-false (member :open-label (u:plist-keys ui)))
      (is (eq v (getf ui :hide-label))))))

(test shl-featured-link-still-needs-non-blank-label
  "The widget and non-blank-label rules stand: a blank label signals
with and without a scoped :hide-label, and so does a :code widget."
  (dolist (ui (list '(:widget :textbox :label "   " :hide-label :view)
                    '(:widget :textbox :label "   ")
                    '(:widget :code :label "Open demo" :hide-label :view)))
    (let ((msg (shl-error-string
                 (lambda () (compile-model (shl-featured-types ui))))))
      (is-true (search ":featured-link-field :DEMO on type :SHL-SITE" msg)
        "~a is rejected" ui))))

;;; --- The predicate ---

(test shl-predicate-matrix
  "label-hidden-on-form-p over every value against every form key: t
and :everywhere hide on all three, each scope on its own form alone,
and nil, :missing and unknown values nowhere. Never truthiness — :add
and :update are non-nil on the forms that do not hide."
  (let ((forms '(:add-form :update-form :view-form)))
    (flet ((row (value)
             (loop for form in forms
               collect (label-hidden-on-form-p value form))))
      (is (equal '(t t t) (row t)))
      (is (equal '(t t t) (row :everywhere)))
      (is (equal '(t nil nil) (row :add)))
      (is (equal '(nil t nil) (row :update)))
      (is (equal '(nil nil t) (row :view)))
      (is (equal '(nil nil nil) (row nil)))
      (is (equal '(nil nil nil) (row :missing)))
      (is (equal '(nil nil nil) (row :everywhere-else)))
      (is (equal '(nil nil nil) (row "view")))
      (is (equal '(nil nil nil) (row '(:view)))))
    ;; A non-label form key hides no scoped value.
    (dolist (v '(:add :update :view))
      (is-false (label-hidden-on-form-p v :list-form)))))

;;; --- Wire ---

(test shl-boolean-key-kept
  ":hide-label stays a registered JSON boolean key — t serializes as
true and an explicit nil as false, never the [] an unregistered nil
would render (truthy in JavaScript) — while each scope keyword takes
the symbol path as a lowercase string. :everywhere is deliberately
not true: an older bundle, which hides only on a strict === true, must
show a scoped label rather than lose one."
  (is-true (json-boolean-key-p :hide-label))
  (is (equal "{\"hide-label\":true}" (plist-to-json '(:hide-label t))))
  (is (equal "{\"hide-label\":false}" (plist-to-json '(:hide-label nil))))
  (dolist (scope '(:add :update :view :everywhere))
    (is (equal (format nil "{\"hide-label\":\"~(~a~)\"}" scope)
              (plist-to-json (list :hide-label scope)))
        "~a serializes as its lowercase string" scope)))

(test shl-wire-scoped-value-rides-every-form
  "fe-fields spreads :ui into every field entry: the scoped keywords,
legacy t and an explicit nil reach the list-, add-, update- and
view-form entries verbatim, and a field without the key carries none
on any form."
  (let ((*compiled-model* (shl-compile)))
    (dolist (form '(:list-form :add-form :update-form :view-form))
      (let ((fields (getf (fe-fields :shl-post "admin") form)))
        (is (eq :view (getf (getf fields :summary) :hide-label))
            "~a: :summary carries :view" form)
        (is (eq :everywhere (getf (getf fields :patch) :hide-label)))
        (is (eq t (getf (getf fields :legacy) :hide-label)))
        (is (eq :add (getf (getf fields :draft) :hide-label)))
        (is (eq :update (getf (getf fields :note) :hide-label)))
        (is-true (member :hide-label (u:plist-keys (getf fields :shown))))
        (is-false (getf (getf fields :shown) :hide-label))
        (is-false (member :hide-label (u:plist-keys (getf fields :plain))))))))

(test shl-wire-json-mixes-booleans-and-strings
  "The serialized view form holds the scoped values as strings beside
the two booleans: \"view\" twice (:summary and :site), \"everywhere\",
\"add\" and \"update\" once each, true once (legacy) and false once
(the explicit nil)."
  (let* ((*compiled-model* (shl-compile))
         (json (plist-to-json
                 (getf (fe-fields :shl-post "admin") :view-form))))
    (is (= 2 (iw-count json "\"hide-label\":\"view\"")))
    (is (= 1 (iw-count json "\"hide-label\":\"everywhere\"")))
    (is (= 1 (iw-count json "\"hide-label\":\"add\"")))
    (is (= 1 (iw-count json "\"hide-label\":\"update\"")))
    (is (= 1 (iw-count json "\"hide-label\":true")))
    (is (= 1 (iw-count json "\"hide-label\":false")))))

;;; --- Public renderer ---

(test shl-public-rows-hide-on-view-only
  "render-field-row — the row printer of both public document bodies,
a view surface — omits the label text for :view, :everywhere and
legacy t on a :textarea and a :code row alike (the code row keeps its
Copy Code control on the empty <dt>), while :add, :update, an explicit
nil and an absent key keep it."
  (let* ((*compiled-model* (shl-compile))
         (rec (list :summary "Sum" :legacy "Old" :patch "code"
                    :draft "Draft" :note "note" :shown "Shown"
                    :plain "Plain"))
         (row (lambda (key)
                (render-field-row :shl-post key
                  (u:tree-get *compiled-model* :shl-post :fields key)
                  rec))))
    ;; Hidden on the view surface.
    (is (equal "<dt></dt><dd class=\"prewrap\">Sum</dd>"
          (funcall row :summary)))
    (is (equal "<dt></dt><dd class=\"prewrap\">Old</dd>"
          (funcall row :legacy)))
    (is (equal "<dt class=\"code-label\"><span role=\"status\"></span><button type=\"button\" hidden>Copy Code</button></dt><dd class=\"listing\"><pre><code>code</code></pre></dd>"
          (funcall row :patch)))
    ;; Shown on the view surface.
    (is (equal "<dt>Draft</dt><dd class=\"prewrap\">Draft</dd>"
          (funcall row :draft)))
    (is (equal "<dt class=\"code-label\">Note<span role=\"status\"></span><button type=\"button\" hidden>Copy Code</button></dt><dd class=\"listing\"><pre><code>note</code></pre></dd>"
          (funcall row :note)))
    (is (equal "<dt>Shown</dt><dd>Shown</dd>" (funcall row :shown)))
    (is (equal "<dt>Plain</dt><dd>Plain</dd>" (funcall row :plain)))))

(test shl-render-web-link-ignores-hide-label
  "render-web-link reads no :hide-label: a featured :link and a
featured :textbox render byte-identical markup with :view,
:everywhere and legacy t as with no :hide-label at all — the caption
is link text (:open-label, else :label), not field chrome."
  (flet ((render (demo-ui)
           (render-web-link
             (u:tree-get (compile-model (shl-featured-types demo-ui))
               :shl-site :fields :demo)
             "https://example.com/")))
    (dolist (widget-ui (list
                         (list :widget :link :label "Website"
                               :open-label "Visit site")
                         (list :widget :textbox :label "Open demo")))
      (let ((baseline (render widget-ui)))
        (is-true (search (if (eq (getf widget-ui :widget) :link)
                            "Visit site" "Open demo")
                        baseline))
        (dolist (v '(:view :everywhere t))
          (is (equal baseline
                     (render (append widget-ui (list :hide-label v))))
              "~a with :hide-label ~a" (getf widget-ui :widget) v))))))
