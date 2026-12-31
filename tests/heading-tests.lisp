(in-package :data-ui)

;;; :widget :heading on ordinary types (item "Heading widget on
;;; ordinary types"): the compile rules (pure compile-model, no DB),
;;; then the wire emission and the public record page on the
;;; heading-test fixture (models/test/heading-test.lisp — the blog's
;;; :posts shape, whose identity title is the heading, and a :notes
;;; type whose heading is not its identity). The pattern is
;;; tests/markdown-tests.lisp: compile probes first, then wire and
;;; behavior on a fixture.

(def-suite heading-compile
  :description ":widget :heading compile rules on ordinary types (pure compile-model)")

(def-suite heading-behavior
  :description ":widget :heading wire emission and public record page on heading-test")

(defun hd-signal-message (thunk)
  "Call THUNK and return the signaled error's message, or nil when
nothing signals (pt-signal-message's shape). The negative compile
probes pin the message: one that died before the heading rules
would be green whatever it said."
  (handler-case
      (progn (funcall thunk) nil)
    (error (e) (format nil "~a" e))))

(defun hd-count (needle html)
  "How many times NEEDLE occurs in HTML (non-overlapping)."
  (loop with count = 0
    for start = 0 then (+ pos (length needle))
    for pos = (search needle html :start2 start)
    while pos
    do (incf count)
    finally (return count)))

;;; ---------------------------------------------------------------------------
;;; Compile rules
;;; ---------------------------------------------------------------------------

(in-suite heading-compile)

;;; heading-compile reuses widget-compile (from widget-tests.lisp,
;;; loaded first per data-ui.asd) to probe compile-field's rules.

(test heading-on-text-field-compiles
  ":heading on an ordinary :type :text field compiles — the page-only
refusal is gone — and the finalized :ui carries the widget and the
scoped :hide-label verbatim."
  (let* ((compiled (widget-compile
                     (cons :title
                       '(:type :text
                          :ui (:label "Title" :widget :heading
                                :hide-label :view)
                          :source (:view :main :column :title :agg :first)
                          :column t))))
         (ui (u:tree-get compiled :fields :title :ui)))
    (is (eq :heading (getf ui :widget)))
    (is (eq :view (getf ui :hide-label)))))

(test heading-read-only-compiles
  ":read-only t beside :heading compiles."
  (let* ((compiled (widget-compile
                     (cons :title
                       '(:type :text
                          :ui (:widget :heading :read-only t)
                          :source (:view :main :column :title :agg :first)
                          :column t))))
         (ui (u:tree-get compiled :fields :title :ui)))
    (is (eq :heading (getf ui :widget)))
    (is (eq t (getf ui :read-only)))))

(test heading-rejects-integer
  ":heading on a :type :integer field signals the :type :text rule,
naming the field, the type and the declared type (the page arm's
content rule: a formatted number is no headline)."
  (let ((msg (hd-signal-message
               (lambda ()
                 (widget-compile
                   (cons :count
                     '(:type :integer
                        :ui (:widget :heading)
                        :source (:view :main :column :count :agg :first)
                        :column t)))))))
    (is-true (and msg
              (search ":heading is only valid on :type :text fields" msg))
      "the :type :text message: ~a" msg)
    (is (search "field :COUNT of type :WT has :type :INTEGER" msg
          :test #'char-equal)
      "the error must name the field: ~a" msg)))

(test heading-rejects-target
  ":heading on a :target field signals the :target rule, naming the
field and the type. The probe declares :type :text (an FK's display
type) so the :type :text rule does not answer first."
  (let ((msg (hd-signal-message
               (lambda ()
                 (widget-compile
                   (cons :pick
                     '(:type :text
                        :ui (:widget :heading)
                        :target :users
                        :source (:view :main :table :users
                                 :column :name :agg :first)
                        :source-all (:view :main :table :users
                                      :column :name :agg :list)
                        :column t)))))))
    (is-true (and msg
              (search ":heading is not valid on a :target (FK) field"
                msg))
      "the :target message: ~a" msg)
    (is (search "field :PICK of type :WT" msg :test #'char-equal)
      "the error must name the field and the type: ~a" msg)))

(test heading-two-fields-signals
  "Two :heading fields on one ordinary type signal naming the second
field — a type has one heading, a record's title (valid-page-fields'
rule for the page, not first-wins). The first alone compiles."
  (flet ((two-field-model (second-ui)
           (widget-compile
             (cons :a
               (list :type :text :ui '(:widget :heading)
                 :source '(:view :main :column :a :agg :first)
                 :column t))
             (cons :b
               (list :type :text :ui second-ui
                 :source '(:view :main :column :b :agg :first)
                 :column t)))))
    (finishes (two-field-model '(:widget :textbox)))
    (let ((msg (hd-signal-message
                 (lambda () (two-field-model '(:widget :heading))))))
      (is-true (and msg
                (search "declares a second :widget :heading field" msg))
        "the one-heading message: ~a" msg)
      (is (search "Type :WT declares a second :widget :heading field :B"
            msg :test #'char-equal)
        "the error must name the second field: ~a" msg))))

(test heading-rejects-join-table
  ":heading on an M2M :join-table field signals the :join-table rule,
naming the field and the type. The joiner shape of
widget-filter-with-reference-rejects-join-table, not widget-compile:
compile-field runs field-source before any widget rule, and
widget-test-model has no joiner. The M2M field declares :type :text
and :agg :distinct so neither the :type :text rule nor
valid-join-table-agg answers first. The same shape compiles with
:checkbox-list in place of :heading."
  (flet ((compile-with (widget)
           (compile-model
             `(:tags
                (:table t
                  :create :auto :update :auto :delete :auto
                  :type-roles ("wt-users")
                  :views (:main (:tables (:tags)))
                  :fields
                  (:name
                    (:type :text :identity t
                      :ui (:label "Tag" :widget :textbox)
                      :source (:view :main :column :name :agg :first)
                      :column t :not-null t :unique t))
                  :list-form (:fields t)
                  :update-form (:fields t)
                  :add-form (:fields t))
                :wt-tags
                (:table t
                  :is-joiner t
                  :internal t
                  :fields
                  (:wt (:type :uuid :target :wt :column t)
                   :roles (:type :uuid :target :tags :column t)))
                :wt
                (:table t
                  :create :auto :update :auto :delete :auto
                  :type-roles ("wt-users")
                  :views (:main (:tables (:wt :tags)))
                  :fields
                  (:name
                    (:type :text :identity t
                      :ui (:label "Wt" :widget :textbox)
                      :source (:view :main :column :name :agg :first)
                      :column t :not-null t :unique t)
                   :tags
                    (:type :text
                      :ui (:widget ,widget)
                      :join-table :wt-tags
                      :source (:view :main :table :tags :column :name
                               :agg :distinct)
                      :column t))
                  :list-form (:fields t)
                  :update-form (:fields t)
                  :add-form (:fields t))))))
    (finishes (compile-with :checkbox-list))
    (let ((msg (hd-signal-message
                 (lambda () (compile-with :heading)))))
      (is-true (and msg
                (search ":heading is not valid on a :join-table field"
                  msg))
        "the :join-table message: ~a" msg)
      (is (search "field :TAGS of type :WT" msg :test #'char-equal)
        "the error must name the field and the type: ~a" msg))))

;;; ---------------------------------------------------------------------------
;;; Wire emission and the public record page
;;; ---------------------------------------------------------------------------

(in-suite heading-behavior)

(defun hd-seed ()
  "Seed the heading-test fixture as admin, every row carrying the
public role so the guest reads it: one post, one note with its
headline, and one note whose headline is NULL (the title ladder's
identity fallback)."
  (be-insert :posts
    '(:title "Heading test post" :body "The **post** body.")
    "admin" :roles '("public"))
  (be-insert :notes
    '(:code "HD-1" :headline "Heading test headline" :body "Note body.")
    "admin" :roles '("public"))
  (be-insert :notes
    '(:code "HD-2" :body "Untitled note body.")
    "admin" :roles '("public"))
  nil)

(defun hd-post-id ()
  "The seeded post's id (a fresh query, so tests stay
order-independent)."
  (be-id :posts '((:posts :title :eq "Heading test post")) "admin"))

(defun hd-note-id (code)
  "The seeded note whose :code is CODE."
  (be-id :notes `((:notes :code :eq ,code)) "admin"))

(test heading-fe-fields-carries-widget
  "fe-fields carries :widget :heading and :hide-label :view on
:posts :title in all four forms — the widget is presentation only,
the field rides every form as before — and the entry serializes
with both keys."
  (let ((fields (fe-fields :posts "admin")))
    (dolist (form '(:list-form :add-form :update-form :view-form))
      (let ((title (u:tree-get fields form :title)))
        (is (eq :heading (getf title :widget))
          "~a carries the widget" form)
        (is (eq :view (getf title :hide-label))
          "~a carries the :hide-label scope" form)))
    (let ((json (plist-to-json (u:tree-get fields :view-form :title))))
      (is (search "\"widget\":\"heading\"" json))
      (is (search "\"hide-label\":\"view\"" json)))))

(test heading-round-trips-like-text
  ":heading is presentation only: be-insert, be-update and be-rec
round-trip :title and :headline as for any text field. The rows are
deleted after, so the seed stands for the other tests."
  (let ((post (be-insert :posts
                '(:title "Round trip" :body "Body.") "admin"))
        (note (be-insert :notes
                '(:code "HD-RT" :headline "First headline" :body "Body.")
                "admin")))
    (unwind-protect
        (progn
          (is (equal "Round trip"
                  (u:tree-get (be-rec post "admin" :type-key :posts)
                    :record :title)))
          (is (equal "First headline"
                  (u:tree-get (be-rec note "admin" :type-key :notes)
                    :record :headline)))
          (be-update :posts post '(:title "Retitled") "admin")
          (be-update :notes note '(:headline "Second headline") "admin")
          (is (equal "Retitled"
                  (u:tree-get (be-rec post "admin" :type-key :posts)
                    :record :title)))
          (is (equal "Second headline"
                  (u:tree-get (be-rec note "admin" :type-key :notes)
                    :record :headline))))
      (be-delete :posts post "admin")
      (be-delete :notes note "admin"))))

(test heading-record-document-h1
  "The record page prints the heading field once, as its <h1>, and
no <dl> row for it: public-title reads the heading first and
render-scalar-dl skips the field."
  (let ((html (render-record-document :posts (hd-post-id)
                :origin "http://heading.test"))
        (title "Heading test post"))
    (is (search (format nil "<h1>~a</h1>" title) html))
    (is (= 1 (hd-count (format nil "~a</h1>" title) html)))
    (is (null (search "<dt>Title</dt>" html)))
    (is (null (search (format nil "<dd>~a</dd>" title) html)))))

(test heading-record-document-slot-style
  "A heading styling row puts its style on the record page's <h1> —
render-record-intro reads the slot unconditionally — and deleting
the row gives back exactly the bare <h1> (pp-page-heading-slot's
shape)."
  (let ((id (be-insert :styling
              (list :name "heading"
                :value
                  "<span style=\"color: #900; font-size: 2.4rem\">X</span>")
              "admin")))
    (unwind-protect
        (let* ((html (render-record-document :posts (hd-post-id)
                       :origin "http://heading.test"))
               (pos (search "<h1 style=\"" html))
               (end (and pos (search ">" html :start2 pos))))
          (is-true pos "the <h1> carries a style attribute")
          (when end
            (let ((tag (subseq html pos (1+ end))))
              (is (search "color: #900" tag))
              (is (search "font-size: 2.4rem" tag)))))
      (be-delete :styling id "admin")))
  (is (search "<h1>Heading test post</h1>"
        (render-record-document :posts (hd-post-id)
          :origin "http://heading.test"))))

(test heading-notes-title-is-the-headline
  "On :notes the heading is not the identity field, and it is still
the record's title: the <h1>, <title>, the JSON-LD headline and the
type index entry all carry it, with no <dl> row for the field."
  (let* ((id (hd-note-id "HD-1"))
         (html (render-record-document :notes id
                 :origin "http://heading.test"))
         (index (render-type-index :notes :origin "http://heading.test")))
    (is (search "<h1>Heading test headline</h1>" html))
    (is (search "<title>Heading test headline – Heading Test</title>"
          html))
    (is (search "\"headline\":\"Heading test headline\"" html))
    (is (null (search "<dt>Headline</dt>" html)))
    (is (search
          (format nil "<li><a href=\"/p/notes/~a\">Heading test headline</a>"
            id)
          index))))

(test heading-blank-falls-back-to-identity
  "A blank heading falls back to the title ladder's next step: the
<h1> is the row's :code, and no row prints for the heading."
  (let ((html (render-record-document :notes (hd-note-id "HD-2")
                :origin "http://heading.test")))
    (is (search "<h1>HD-2</h1>" html))
    (is (null (search "<dt>Headline</dt>" html)))))
