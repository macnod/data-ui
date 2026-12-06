(in-package :data-ui)

(def-suite caption-suite
  :description "Authored image captions: the :ui :caption subkey on
:image / :image-list widgets and the \"<field>-captions\" record
sibling (a list of {name, caption} pairs).")

(def-suite caption-compile
  :in caption-suite
  :description "Pure compile-model probes (inline mini-models: no DB,
no model context): the :caption grammar, reference, rollup and
sibling-collision rules, and the :caption-alias-key resolution.")

(def-suite caption-values
  :in caption-suite
  :description "The \"<field>-captions\" sibling on be-list / be-rec /
rec records, the column dump, the wire, fe-fields and the public
projection. Runs on the captions-test fixture.")

(in-suite caption-compile)

;;; ---------------------------------------------------------------------------
;;; Compile-time helpers (inline mini-models, compile-model: no DB,
;;; no set-model, no model context)
;;; ---------------------------------------------------------------------------

(defparameter *cc-types*
  '(:albums
     (:table t
       :create :auto :update :auto :delete :auto :display t
       :type-roles ("cc-user")
       :views (:main (:tables (:albums :photos)))
       :fields
       (:title
         (:type :text :identity t
           :ui (:label "Title" :widget :textbox)
           :source (:view :main :column :title :agg :first)
           :column t :not-null t :unique t)
         :cover
         (:type :text :column t
           :source (:view :main :column :cover :agg :first)
           :ui (:label "Cover" :widget :image :caption :cover-caption))
         :cover-caption
         (:type :text :column t
           :source (:view :main :column :cover-caption :agg :first)
           :ui (:label "Cover caption" :widget :textbox))
         :gallery
         (:type :list
           :source (:view :main :table :photos :column :name
                     :agg :distinct)
           :ui (:label "Gallery" :widget :image-list
             :caption :caption)))
       :list-form (:fields t)
       :update-form (:fields t)
       :view-form (:fields t)
       :add-form (:fields t))

     :photos
     (:table t
       :create :auto :update :auto :delete :auto :display t
       :type-roles ("cc-user")
       :views (:main (:tables (:photos :albums)))
       :fields
       (:name
         (:type :text :identity t
           :ui (:label "Name" :widget :textbox)
           :source (:view :main :column :name :agg :first)
           :column t :not-null t :unique t)
         :image
         (:type :text :column nil
           :source (:view :main :column :name :agg :first)
           :ui (:label "Image" :widget :image :caption :caption))
         :caption
         (:type :text :column t
           :source (:view :main :column :caption :agg :first)
           :ui (:label "Caption" :widget :textbox))
         :album
         (:type :text :target :albums :column t
           :source (:view :main :table :albums :column :title
                    :agg :first)
           :ui (:label "Album" :widget :search-select)))))
  "The captions-test fixture shape as inline data. Three captioned
fields, one per shape: :albums :gallery (a list sourced from :photos —
the supplying type is the :source :table), :albums :cover (an own-row
image beside a sibling text column of the owning type) and :photos
:image (a :column nil own-row image reading the identity column).")

(defun cc-compile (&rest types)
  "Compile a model whose :types plist is TYPES and return the result
— stage 3 included, so :caption-alias-key is resolved (validate-model
alone stops at stage 1)."
  (apply #'compile-model types))

(defun cc-error (thunk)
  "Run THUNK; return its error message string, or NIL when it
finishes (the ad-error-message idiom)."
  (handler-case
      (progn (funcall thunk) nil)
    (error (e) (princ-to-string e))))

(defun cc-says (msg text)
  "T when the captured error message MSG contains TEXT. Messages are
matched with search, never equal: report-e suffixes a Guru Meditation
Number."
  (and msg (search text msg :test #'char-equal) t))

(defun cc-field (types type-key field-key)
  "The raw definition of field FIELD-KEY of TYPE-KEY in TYPES."
  (u:tree-get types type-key :fields field-key))

(defun cc-put (plist key value)
  "A copy of PLIST with KEY set to VALUE — the pair appended when
KEY is absent, and a nil VALUE kept (never masked the way add-to-plist
masks it)."
  (let ((copy (u:deep-copy plist)))
    (if (member key copy)
      (progn
        (setf (cadr (member key copy)) value)
        copy)
      (append copy (list key value)))))

(defun cc-with-field (types type-key field-key def)
  "A copy of TYPES with field FIELD-KEY of TYPE-KEY replaced by DEF
(appended when the type has no such field yet)."
  (let* ((copy (u:deep-copy types))
         (fields (cc-put (u:tree-get copy type-key :fields)
                   field-key def)))
    (setf (getf (getf copy type-key) :fields) fields)
    copy))

(defun cc-with-ui (types type-key field-key ui)
  "A copy of TYPES with the :ui of field FIELD-KEY of TYPE-KEY
replaced by the UI plist."
  (cc-with-field types type-key field-key
    (cc-put (cc-field types type-key field-key) :ui ui)))

(defun cc-with-ui-key (types type-key field-key key value)
  "A copy of TYPES with KEY VALUE on the :ui of field FIELD-KEY of
TYPE-KEY, replacing the key's value when it is present."
  (cc-with-ui types type-key field-key
    (cc-put (u:tree-get types type-key :fields field-key :ui)
      key value)))

(defun cc-joiner-types ()
  "Minimal M2M shape: :items with a :tags list field over the
:item-tags joiner. The field is :widget :image-list with :caption
:caption, a text column of :tags — the other side, and the supplying
type."
  (list
    :items
    (list :table t :create :auto :update :auto :delete :auto
      :type-roles '("cc-user")
      :views (list :main (list :tables '(:items :item-tags :tags)))
      :fields (list
                :name (list :type :text :identity t
                        :ui (list :label "Name" :widget :textbox)
                        :source (list :view :main :column :name
                                  :agg :first)
                        :column t :not-null t)
                :tags (list :type :list
                        :ui (list :label "Tags" :widget :image-list
                              :caption :caption)
                        :source (list :view :main :table :tags
                                  :column :name :agg :distinct)
                        :join-table :item-tags))
      :list-form (list :fields t)
      :update-form (list :fields t)
      :add-form (list :fields t))

    :tags
    (list :table t :create :auto :update :auto :delete :auto
      :type-roles '("cc-user")
      :views (list :main (list :tables '(:tags)))
      :fields (list
                :name (list :type :text :identity t
                        :ui (list :label "Tag" :widget :textbox)
                        :source (list :view :main :column :name
                                  :agg :first)
                        :column t :not-null t)
                :caption (list :type :text :column t
                           :ui (list :label "Caption"
                                 :widget :textbox)
                           :source (list :view :main :column :caption
                                     :agg :first))))

    :item-tags
    (list :table t :is-joiner t :internal t
      :fields (list :reference (list :target :items)
                :reference (list :target :tags)))))

(defun cc-rollup-types (measure-ui)
  "The smallest measure shape (models/test/measure-rollup-test.lisp):
the :chores fact type with its text :title column, and a :rollup t
board over :users whose :titles measure is a :list of the fact titles,
carrying MEASURE-UI."
  (list
    :chores
    (list :table t :create :auto :update :auto :delete :auto
      :type-roles '("cc-user")
      :views (list :main (list :tables '(:chores :users)))
      :fields (list
                :title (list :type :text :identity t
                        :ui (list :label "Title" :widget :textbox)
                        :source (list :view :main :column :title
                                  :agg :first)
                        :column t :not-null t)
                :user (list :type :text
                        :ui (list :label "User" :widget :textbox)
                        :target :users
                        :source (list :view :main :table :users
                                  :column :name :agg :first)
                        :column t :not-null t))
      :list-form (list :fields t)
      :update-form (list :fields t)
      :view-form (list :fields t)
      :add-form (list :fields t))

    :titles-board
    (list :rollup t :grain :users :type-roles '("cc-viewer")
      :views (list :main (list :tables '(:users :chores)))
      :list-form (list :fields t)
      :fields
      (list
        (list :name (list :source (list :view :main :table :users
                              :column :name :agg :first)
                        :ui (list :label "User")))
        (list :titles (list :type :text
                       :source (list :view :main :table :chores
                                 :column :title :agg :list)
                       :ui measure-ui))))))

;;; ---------------------------------------------------------------------------
;;; Grammar (valid-caption-value)
;;; ---------------------------------------------------------------------------

(test caption-must-be-keyword
  ":caption must be a keyword naming a field."
  (is-true
    (cc-says
      (cc-error
        (lambda ()
          (cc-compile (cc-with-ui-key *cc-types* :albums :cover
                       :caption "cover-caption"))))
      "must be a keyword")))

(test caption-present-nil-signals
  "A present nil is not an absent key: getf cannot tell them apart, so
valid-caption-value reads :caption through the :missing sentinel and
rejects the nil as a non-keyword."
  (is-true
    (cc-says
      (cc-error
        (lambda ()
          (cc-compile (cc-with-ui *cc-types* :albums :cover
                       '(:label "Cover" :widget :image :caption nil)))))
      "must be a keyword")))

(test caption-needs-image-widget
  ":caption on a :textbox field is a compile error naming the widget."
  (let ((msg (cc-error
               (lambda ()
                 (cc-compile (cc-with-ui-key *cc-types* :albums :title
                              :caption :cover-caption))))))
    (is-true (cc-says msg "only valid with :widget :image or"))
    (is-true (cc-says msg ":TEXTBOX"))))

;;; ---------------------------------------------------------------------------
;;; Reference (valid-caption-field): the supplying type's stored text
;;; ---------------------------------------------------------------------------

(test caption-fixture-shape-compiles
  "The three captioned shapes compile and retain :ui :caption, each
with :source :caption-alias-key resolved to the supplying type's view
alias: the gallery's caption is a :photos column (the :source :table);
the two own-row images read a column of their own type, where the
lookup's table key falls back to the owning type."
  (let ((c (cc-compile *cc-types*)))
    (dolist (spec '((:albums :gallery :photos :caption)
                    (:albums :cover :albums :cover-caption)
                    (:photos :image :photos :caption)))
      (destructuring-bind (type field table column) spec
        (let ((ui (u:tree-get c type :fields field :ui))
              (alias (u:tree-get c type :fields field :source
                        :caption-alias-key)))
          (is (eq column (getf ui :caption))
            "~a ~a: :ui :caption retained" type field)
          (is (eq (u:tree-get c type :views :main :aliases table column)
                alias)
            "~a ~a: :caption-alias-key is the ~a alias" type field
            table))))))

(test caption-uncaptioned-field-unchanged
  "Without :caption a field's compiled :source carries no
:caption-alias-key and keeps its own :agg."
  (let* ((types (cc-with-ui *cc-types* :albums :gallery
                  '(:label "Gallery" :widget :image-list)))
         (source (u:tree-get (cc-compile types) :albums :fields :gallery
                   :source)))
    (is-false (member :caption-alias-key source))
    (is (eq :distinct (getf source :agg)))))

(test caption-unknown-field-signals
  "A caption key that names no field of the supplying type is a
compile error naming the bad key and the owning type."
  (let ((msg (cc-error
               (lambda ()
                 (cc-compile (cc-with-ui-key *cc-types* :albums :cover
                              :caption :no-such))))))
    (is-true (cc-says msg "does not name a field"))
    (is-true (cc-says msg ":NO-SUCH"))
    (is-true (cc-says msg ":ALBUMS"))))

(test caption-is-base-id-signals
  ":caption :id signals. The reference check reads the raw author's
:fields — before add-default-fields injects the base fields — so :id
names no field there and the existence rule rejects it, naming the key.
(The plan's prose attributes this to the text-column rule; it is not.)"
  (let ((msg (cc-error
               (lambda ()
                 (cc-compile (cc-with-ui-key *cc-types* :albums :cover
                              :caption :id))))))
    (is-true (cc-says msg "does not name a field"))
    (is-true (cc-says msg ":ID"))))

(test caption-integer-column-signals
  "A non-text column cannot caption an image."
  (is-true
    (cc-says
      (cc-error
        (lambda ()
          (cc-compile (cc-with-field *cc-types* :albums :cover-caption
                       (cc-put (cc-field *cc-types* :albums
                                  :cover-caption)
                         :type :integer)))))
      "must be a stored text column")))

(test caption-list-column-signals
  "A :type :list column cannot caption an image, under any :agg: a
list holds many values, and the pairing reads one view column."
  (dolist (agg '(:first :list :distinct))
    (let* ((def (cc-field *cc-types* :albums :cover-caption))
           (source (cc-put (u:tree-get def :source) :agg agg))
           (msg (cc-error
                  (lambda ()
                    (cc-compile (cc-with-field *cc-types* :albums
                                 :cover-caption
                                 (cc-put (cc-put def :type :list)
                                   :source source)))))))
      (is-true (cc-says msg "must be a stored text column")
        ":agg ~a" agg))))

(test caption-target-field-signals
  "A :target field stores a UUID FK, not the caption text — even a
well-formed one (:albums :cover-caption pointing at a photo's name:
the :photos :album shape, turned around)."
  (let ((msg (cc-error
               (lambda ()
                 (cc-compile
                   (cc-with-field *cc-types* :albums :cover-caption
                     '(:type :text :target :photos :column t
                       :source (:view :main :table :photos :column :name
                                :agg :first)
                       :ui (:label "Photo" :widget :search-select))))))))
    (is-true (cc-says msg "must be a stored text column") "~a" msg)))

(test caption-virtual-field-signals
  "A :column nil field is virtual: the pairing reads a view column."
  (is-true
    (cc-says
      (cc-error
        (lambda ()
          (cc-compile (cc-with-field *cc-types* :albums :cover-caption
                       (cc-put (cc-field *cc-types* :albums
                                  :cover-caption)
                         :column nil)))))
      "must be a stored text column")))

(test caption-image-naming-itself-signals
  "The image field cannot caption itself."
  (is-true
    (cc-says
      (cc-error
        (lambda ()
          (cc-compile (cc-with-ui-key *cc-types* :albums :cover
                       :caption :cover))))
      "names the image field")))

(test caption-owning-type-column-on-source-table-signals
  "A table-sourced list's caption must be a column of the source
table. The gallery is sourced from :photos, so :albums :cover-caption
is not one of its fields — the error names :photos, the supplying
type."
  (let ((msg (cc-error
               (lambda ()
                 (cc-compile (cc-with-ui-key *cc-types* :albums :gallery
                              :caption :cover-caption))))))
    (is-true (cc-says msg "does not name a field"))
    (is-true (cc-says msg ":PHOTOS"))))

(test caption-m2m-list-compiles
  "An M2M list (a :join-table field) with a caption on the other side
compiles, its :caption-alias-key resolved to the other side's view
alias: the :source :table is a view table, so view-aliases files the
caption column under it."
  (let ((c (cc-compile (cc-joiner-types))))
    (is (eq (u:tree-get c :items :views :main :aliases :tags :caption)
          (u:tree-get c :items :fields :tags :source
            :caption-alias-key)))))

(test caption-rollup-measure-rejected
  "A rollup measure cannot carry :caption: measure values come from
SQL array_agg, where the row-aligned pairing is not implemented. The
reference itself is sound (:title is a text column of :chores, the
measure's :source :table), so only the rollup rule rejects it — and
the same measure compiles with the widget but no caption."
  (let ((msg (cc-error
               (lambda ()
                 (cc-compile (cc-rollup-types
                               '(:label "Titles" :widget :image-list
                                 :caption :title)))))))
    (is-true (cc-says msg "not valid on a rollup measure"))
    (is-true (cc-says msg ":TITLES-BOARD")))
  (finishes
    (cc-compile (cc-rollup-types
                  '(:label "Titles" :widget :image-list)))))

(test caption-sibling-key-collision
  "Every captioned field derives the \"<field>-captions\" sibling. A
declared field of that key on the type would be shadowed by it, so
that is a compile error naming the colliding key — and no error while
:gallery carries no caption (the guard does not overreach)."
  (let* ((declared
           '(:type :text :column t
             :source (:view :main :table :photos :column :caption
                      :agg :first)
             :ui (:label "First caption" :widget :textbox)))
         (types (cc-with-field *cc-types* :albums :gallery-captions
                  declared)))
    (let ((msg (cc-error (lambda () (cc-compile types)))))
      (is-true (cc-says msg "collides with a declared field"))
      (is-true (cc-says msg ":GALLERY-CAPTIONS")))
    (finishes
      (cc-compile (cc-with-ui types :albums :gallery
                  '(:label "Gallery" :widget :image-list))))))

;;; ---------------------------------------------------------------------------
;;; Values: the "<field>-captions" sibling (captions-test fixture)
;;; ---------------------------------------------------------------------------

(in-suite caption-values)

(defvar *cap-a* nil)
(defvar *cap-b* nil)

(defun seed-captions-fixture ()
  "Seed the captions-test fixture. Album A: a cover with its caption,
three photos (/a/one.png captioned \"One\", /a/two.png with a
whitespace-only caption, /a/three.png with none) and the public role.
Album B: no cover, no caption and one uncaptioned photo. Returns the
id plist bound into *fixture*."
  (setf *cap-a*
    (be-insert :albums
      '(:title "A" :cover "/a/cover.png" :cover-caption "Cover A")
      "admin" :roles '("public")))
  (be-insert :photos
    '(:name "/a/one.png" :caption "One" :album "A") "admin")
  (be-insert :photos
    '(:name "/a/two.png" :caption "   " :album "A") "admin")
  (be-insert :photos '(:name "/a/three.png" :album "A") "admin")
  (setf *cap-b* (be-insert :albums '(:title "B") "admin"))
  (be-insert :photos '(:name "/b/one.png" :album "B") "admin")
  (list :a *cap-a* :b *cap-b*))

(defun cap-find (records id)
  "The record of RECORDS whose :id is ID (UUIDs compare with equal)."
  (find id records :key (lambda (r) (getf r :id)) :test #'equal))

(defun cap-sorted (paths)
  "PATHS sorted (a fresh copy): the view row order behind an :agg
:distinct list is the database's, not the seed's."
  (sort (u:deep-copy paths) #'string<))

(defun cap-sibling-p (record field-key)
  "Member test for the caption sibling key (the rp-sibling-p idiom:
the contract omits the key entirely when the field has no pairs, so
getf cannot be used)."
  (member (u:make-keyword (format nil "~a-captions" field-key))
    record))

(defun cap-photo-id (name)
  (be-id :photos `((:photos :name :eq ,name)) "admin"))

(test caption-pairs-ride-the-list-record
  "A's be-list record: :gallery is still a list of the three names
(its shape did not change) and :gallery-captions pairs One with
/a/one.png — the regression guard for the blocker. Two independently
collapsed lists would pair the only caption with whichever name came
first. :cover-captions holds the cover's own pair: A's three photo
rows yielded the same cover pair three times, deduplicated to one."
  (let ((r (cap-find (getf (be-list :albums "admin") :records)
               *cap-a*)))
    (is (equal '("/a/one.png" "/a/three.png" "/a/two.png")
         (cap-sorted (getf r :gallery))))
    (is (equal '((:name "/a/one.png" :caption "One"))
         (getf r :gallery-captions)))
    (is (equal '((:name "/a/cover.png" :caption "Cover A"))
         (getf r :cover-captions)))))

(test caption-no-pairs-no-key
  "B has no captioned image: its records carry no -captions key at
all — never a present nil, which plist-to-json renders as [] and
JavaScript reads as truthy."
  (let ((r (cap-find (getf (be-list :albums "admin") :records)
               *cap-b*)))
    (is-false (cap-sibling-p r :gallery))
    (is-false (cap-sibling-p r :cover)))
  (dolist (form '(:view-form :update-form))
    (let ((rec (getf (be-rec *cap-b* "admin" :type-key :albums
                       :form form)
                     :record)))
      (is-false (cap-sibling-p rec :gallery) "~a: gallery" form)
      (is-false (cap-sibling-p rec :cover) "~a: cover" form))))

(test caption-be-rec-carries-both-siblings
  "be-rec decorates :record with a sibling per requested captioned
field, on both forms."
  (dolist (form '(:view-form :update-form))
    (let ((rec (getf (be-rec *cap-a* "admin" :type-key :albums
                       :form form)
                     :record)))
      (is (equal '((:name "/a/one.png" :caption "One"))
           (getf rec :gallery-captions))
        "~a: gallery" form)
      (is (equal '((:name "/a/cover.png" :caption "Cover A"))
           (getf rec :cover-captions))
        "~a: cover" form))))

(test caption-rec-stays-clean
  "rec returns the record with neither sibling: internal callers
(be-update, be-val, be-delete, actions) never see the key. The view
rows ride along as the second value."
  (multiple-value-bind (result rows)
      (rec *cap-a* "admin" :type-key :albums)
    (let ((rec (getf result :record)))
      (is-true rows)
      (is-false (cap-sibling-p rec :gallery))
      (is-false (cap-sibling-p rec :cover)))))

(test caption-column-nil-own-row-image
  "A be-list of :photos carries :image-captions for the captioned
photo — the :column nil own-row image reading the identity column —
and only for it: two.png's whitespace caption and three.png's null
both mean no caption."
  (let ((records (getf (be-list :photos "admin") :records)))
    (is (equal '((:name "/a/one.png" :caption "One"))
         (getf (cap-find records (cap-photo-id "/a/one.png"))
           :image-captions)))
    (dolist (name '("/a/two.png" "/a/three.png" "/b/one.png"))
      (is-false
        (cap-sibling-p (cap-find records (cap-photo-id name)) :image)
        "~a" name))))

(test caption-column-dump-unchanged
  "be-list-column is unchanged: the :gallery dump returns each
record's list of names and the :cover-caption dump the caption text —
same read, same order — and neither result holds a pair or a sibling
key (the field's own value keeps its shape, decision 3)."
  (let* ((records (getf (be-list :albums "admin") :records))
         (gallery (be-list-column :albums :gallery "admin"))
         (text (be-list-column :albums :cover-caption "admin")))
    (is (every #'equal (getf gallery :values)
        (mapcar (lambda (r) (getf r :gallery)) records)))
    (is (every #'equal (getf text :values)
        (mapcar (lambda (r) (getf r :cover-caption)) records)))
    (is-true
      (every (lambda (v) (and (listp v) (every #'stringp v)))
        (getf gallery :values))
      "the gallery dump holds names only, never a pair")
    (is-true
      (every (lambda (v) (or (null v) (stringp v)))
        (getf text :values)))
    (is (member "Cover A" (getf text :values) :test #'equal))
    (is-false (member :gallery-captions gallery))
    (is-false (member :cover-captions text))))

(test caption-wire-shape
  "The wire: /api/list and /api/item records carry the sibling as an
array of {name, caption} objects — plist-to-json writes symbol keys
only, so pairs are never an object keyed by path — and B's JSON has no
such key."
  (let* ((list-json (plist-to-json
                      (wire-list-result (be-list :albums "admin"))))
         (a-json (plist-to-json
                   (wire-item-result
                     (be-rec *cap-a* "admin" :type-key :albums
                       :form :view-form))))
         (b-json (plist-to-json
                   (wire-list-result
                     (be-list :albums "admin"
                       :filters '((:albums :title :eq "B"))))))
         (one (concatenate 'string
                "\"gallery-captions\":[{\"name\":\"/a/one.png\","
                "\"caption\":\"One\"}]")))
    (is (search one a-json) "~a" a-json)
    (is (search one list-json) "~a" list-json)
    (is (search (concatenate 'string
                  "\"cover-captions\":[{\"name\":\"/a/cover.png\","
                  "\"caption\":\"Cover A\"}]")
          a-json)
      "~a" a-json)
    (is-false (search "captions" b-json) "~a" b-json)))

(test caption-fe-fields-emission
  "fe-fields emits :caption on the field object (the :ui plist rides
verbatim), on every form that names the field."
  (let ((fields (fe-fields :albums "admin")))
    (dolist (form '(:list-form :add-form :update-form :view-form))
      (is (eq :cover-caption (u:tree-get fields form :cover :caption))
        "~a: cover" form)
      (is (eq :caption (u:tree-get fields form :gallery :caption))
        "~a: gallery" form))))

(test caption-public-projection
  "guest-records and guest-record carry the sibling — the pairs are
for the (E) renderer — and the body draws the (E) figures from them
and nothing else: the sibling key's name never prints."
  (let* ((wrappers (guest-records :albums))
         (a (cap-find (mapcar (lambda (w) (getf w :record)) wrappers)
               *cap-a*))
         (a-wrapper (find *cap-a* wrappers
                        :key (lambda (w)
                               (getf (getf w :record) :id))
                        :test #'equal))
         (single (getf (guest-record :albums *cap-a*) :record))
         (html (render-record-body :albums a-wrapper)))
    (is-true a)
    (is (equal '((:name "/a/one.png" :caption "One"))
         (getf a :gallery-captions)))
    (is (equal '((:name "/a/cover.png" :caption "Cover A"))
         (getf a :cover-captions)))
    (is (equal '((:name "/a/one.png" :caption "One"))
         (getf single :gallery-captions)))
    (is (equal '((:name "/a/cover.png" :caption "Cover A"))
         (getf single :cover-captions)))
    (is (search "<figcaption>One</figcaption>" html) "~a" html)
    (is (search "<figcaption>Cover A</figcaption>" html) "~a" html)
    (is (search "<img src=\"/p/files/photos/a/one.png\" alt=\"One\">"
          html)
      "~a" html)
    (is (search "<img src=\"/p/files/albums/a/cover.png\" alt=\"Cover A\">"
          html)
      "~a" html)
    (is-false (search "-captions" html) "~a" html)))

(test caption-be-update-still-succeeds
  "A be-update on A that changes the cover caption succeeds, and the
new caption is what the next read pairs. The seed value is restored:
the other tests read it."
  (unwind-protect
    (progn
      (finishes
        (be-update :albums *cap-a*
          '(:cover-caption "Cover A, revised") "admin"))
      (is (equal '((:name "/a/cover.png" :caption "Cover A, revised"))
           (getf (getf (be-rec *cap-a* "admin" :type-key :albums)
                     :record)
             :cover-captions))))
    (be-update :albums *cap-a* '(:cover-caption "Cover A") "admin")))
