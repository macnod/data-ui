;; Purpose: Model Bank notes, the optional image model and the pages
;;   (backlog item "Model Bank improvements"): models/modelbank.lisp 0.5
;;   gains a :notes type listed under a model as a child region, a
;;   nullable :model on :images, and a Home and an About page over
;;   :pages. Two suites, by what they need.
;;
;;   modelbank-notes-pure needs neither a model nor a database: it reads
;;   models/modelbank.lisp and the fixture through read-model-text and
;;   compiles them bare.
;;
;;   modelbank-notes-suite runs on modelbank-notes-test seeded by
;;   mbn-seed-fixture: the region's request, the wire, the inserts and
;;   the updates, and the two pages. The fixture is the demo's changed
;;   slice with "logged-in" in place of the house roles, so admin is the
;;   caller throughout. A suite runs its tests in no fixed order, and
;;   every test that writes undoes it, so each finds the seed as it was.
;; Author: Sofia (via loop-implement-plan)
;; Created: 2026-12-23

(in-package :data-ui)

(def-suite modelbank-notes-pure
  :description
  "Model Bank 0.5 read off models/modelbank.lisp and its fixture (no
model loaded, no database)")

(def-suite modelbank-notes-suite
  :description
  "Notes, the optional image model and the pages (modelbank-notes-test)")

;;; ---------------------------------------------------------------------------
;;; Pure: the demo model and the fixture, read and compiled bare
;;; ---------------------------------------------------------------------------

(in-suite modelbank-notes-pure)

(defun mbn-read-model (relative-path)
  "The raw plist of the model file at RELATIVE-PATH under the package
root, read the way set-model reads a file. The th-cm-read-model shape,
defined here so this file carries no load-order dependency."
  (cadr (read-model-text
          (u:slurp (u:join-paths *package-root* relative-path)))))

(defun mbn-identity-fields (compiled type-key)
  "The fields of TYPE-KEY in the COMPILED model that declare :identity
t, in declaration order."
  (loop for key in (u:plist-keys (u:tree-get compiled type-key :fields))
    when (u:tree-get compiled type-key :fields key :identity)
    collect key))

(test modelbank-carries-the-notes-region
  "models/modelbank.lisp is at 0.5 and compiles (a pure compile-model:
  no database is touched). A model's view form hides the gallery and
  carries the notes region, newest first. An image's model and a note's
  model are both nullable, and a note outlives its model. Search reads
  a note's title and summary. No note field is an identity, so a title
  may recur."
  (let* ((model (mbn-read-model "models/modelbank.lisp"))
         (compiled (compile-model (getf model :types))))
    (is (equal "0.5" (getf model :version)))
    (is (equal '(:fields t
                 :hide-list t
                 :children ((:type :notes
                             :via :model
                             :sort (:noted-at :desc))))
          (u:tree-get compiled :models :view-form)))
    (is-false (u:tree-get compiled :images :fields :model :not-null))
    (is-false (u:tree-get compiled :notes :fields :model :not-null))
    (is (eq :set-null
          (u:tree-get compiled :notes :fields :model :on-delete)))
    (is (equal '("rt_notes.note_title" "rt_notes.note_summary")
          (u:tree-get compiled :notes :searchable-fields)))
    (is (null (mbn-identity-fields compiled :notes)))))

(test notes-fixture-mirrors-modelbank
  "The fixture holds the demo's changed slice unchanged (only the roles
  differ): the notes fields, views, default sort and four forms, the
  notes joiner, the image's model field, and the region spec."
  (let ((demo (mbn-read-model "models/modelbank.lisp"))
        (fixture (mbn-read-model "models/test/modelbank-notes-test.lisp")))
    (dolist (key '(:fields :views :default-sort
                   :list-form :update-form :view-form :add-form))
      (is (equal (u:tree-get demo :types :notes key)
                 (u:tree-get fixture :types :notes key))
          "the fixture's :notes must carry the demo's ~a" key))
    (is (equal (u:tree-get demo :types :note-tags)
               (u:tree-get fixture :types :note-tags)))
    (is (equal (u:tree-get demo :types :images :fields :model)
               (u:tree-get fixture :types :images :fields :model)))
    (is (equal (u:tree-get demo :types :models :view-form :children)
               (u:tree-get fixture :types :models :view-form :children)))))

(test modelbank-carries-home-and-about-pages
  "A Home page and an About page each project one row of :pages, the
  row its slug names, and guest reads them. :pages is an Admin-view
  content type whose slug is its one identity. The Home page is the
  landing page."
  (let* ((model (mbn-read-model "models/modelbank.lisp"))
         (compiled (compile-model (getf model :types))))
    (dolist (page '(:home :about))
      (is-true (u:tree-get compiled page :page)
        "~a must be a page" page)
      (is (eq :pages (u:tree-get compiled page :of)))
      (is (equal '("public") (u:tree-get compiled page :type-roles))))
    (is (equal '((:pages :slug :eq "home"))
          (u:tree-get compiled :home :filter)))
    (is (equal '((:pages :slug :eq "about"))
          (u:tree-get compiled :about :filter)))
    (is (eq :system (u:tree-get compiled :pages :category)))
    (is (equal '(:slug) (mbn-identity-fields compiled :pages)))
    (is (eq :home (getf model :landing-page)))))

;;; ---------------------------------------------------------------------------
;;; Seeded: the seed and the read helpers
;;; ---------------------------------------------------------------------------

(in-suite modelbank-notes-suite)

(defparameter *mbn-summary-word* "gazelle"
  "The word the search test looks for in a note's summary. In the seed
it is in third's summary and nowhere else.")

(defparameter *mbn-body-token* "quizzical-sable"
  "The word the search test must never find: in the seed it is in a
note's body (first's) and nowhere else, and the body is not
searchable.")

(defun mbn-seed-fixture ()
  "Seed the modelbank-notes-test fixture as admin, every row carrying
the logged-in role. Models alpha and beta, and the tag news. alpha's
notes first, second and third are stamped 2026-12-01, -02 and -03 and
inserted out of stamp order (third, first, second), so that stamp order
and insertion order differ; third carries the tag and the summary word,
and first's body holds the token. Then beta's note and lone, a note with
no model. Returns a plist of the inserted ids."
  (let* ((alpha (be-insert :models '(:name "alpha") "admin"
                  :roles '("logged-in")))
         (beta (be-insert :models '(:name "beta") "admin"
                 :roles '("logged-in")))
         (tag (be-insert :tags '(:name "news") "admin"
                :roles '("logged-in")))
         (third (be-insert :notes
                   `(:title "third" :model "alpha" :tags ("news")
                     :summary ,(format nil "The ~a release"
                               *mbn-summary-word*)
                     :noted-at "2026-12-03T10:00:00")
                   "admin" :roles '("logged-in")))
         (first (be-insert :notes
                   `(:title "first" :model "alpha"
                     :body ,(format nil "The first change. ~a."
                             *mbn-body-token*)
                     :noted-at "2026-12-01T10:00:00")
                   "admin" :roles '("logged-in")))
         (second (be-insert :notes
                    '(:title "second" :model "alpha"
                      :noted-at "2026-12-02T10:00:00")
                    "admin" :roles '("logged-in")))
         (beta-note (be-insert :notes
                      '(:title "note" :model "beta"
                        :noted-at "2026-12-05T10:00:00")
                      "admin" :roles '("logged-in")))
         (lone (be-insert :notes
                 '(:title "lone" :noted-at "2026-12-04T10:00:00")
                 "admin" :roles '("logged-in"))))
    (list :alpha alpha :beta beta :tag tag
      :first first :second second :third third
      :beta-note beta-note :lone lone)))

(defun mbn-region (model-id)
  "The Region's request for the model row MODEL-ID, as admin: the notes
where :model :fk-eq the id, newest stamp first, which is the tuple
App.tsx's Region sends for this region. Returns the list envelope."
  (be-list :notes "admin"
    :filters `((:notes :model :fk-eq ,model-id))
    :sort '(:noted-at :desc)))

(defun mbn-region-titles (model-id)
  "The titles the Region's request for MODEL-ID returns, in order."
  (mapcar (lambda (r) (getf r :title))
    (getf (mbn-region model-id) :records)))

(defun mbn-record (type-key id)
  "The view-form record of the row ID of TYPE-KEY, as admin: nil when
the row is gone."
  (getf (be-rec id "admin" :form :view-form :type-key type-key) :record))

(defun mbn-delete (type-key id)
  "Delete the row ID of TYPE-KEY as admin, when it still stands."
  (when (and id (be-id type-key id "admin"))
    (be-delete type-key id "admin")))

;;; ---------------------------------------------------------------------------
;;; Seeded: the region and the wire
;;; ---------------------------------------------------------------------------

(test notes-region-returns-the-models-notes-newest-first
  "The Region's request for alpha returns its three notes in stamp
  order, which is neither order they could have been read in by
  insertion (third, first, second)."
  (let ((region (mbn-region (getf *fixture* :alpha))))
    (is (= 3 (getf region :total)))
    (is (equal '("third" "second" "first")
          (mapcar (lambda (r) (getf r :title)) (getf region :records))))))

(test notes-without-model-belong-to-no-region
  "A note with no model appears in no model's region, is in the
  unfiltered list, and reads back with no model."
  (let ((lone (getf *fixture* :lone)))
    (dolist (model (list (getf *fixture* :alpha) (getf *fixture* :beta)))
      (is-false (find lone (getf (mbn-region model) :records)
                  :key (lambda (r) (getf r :id)) :test #'equal)
        "lone must not be in a model's region"))
    (is (equal (list (getf *fixture* :beta-note))
          (mapcar (lambda (r) (getf r :id))
            (getf (mbn-region (getf *fixture* :beta)) :records)))
      "beta's region is its own note alone")
    (let ((record (mbn-record :notes lone)))
      (is-true record "lone is readable in the unfiltered type")
      (is (null (value-or-nil (getf record :model)))))))

(test notes-be-rec-emits-the-region-on-the-view-form-only
  "be-rec of a model carries the region spec on a :view-form fetch, as
  the wire spells it; a :update-form fetch carries no :children key at
  all. :hide-list is asserted nowhere on a be-rec result: be-rec
  attaches :children alone, and the flag rides the view-form object
  inside :fields, where notes-wire-forms-keep-body-off-the-lists reads
  it."
  (let ((alpha (getf *fixture* :alpha)))
    (is (equal '((:type "notes" :via "model" :sort ("noted-at" "desc")))
          (getf (be-rec alpha "admin" :form :view-form :type-key :models)
            :children)))
    (is-false (member :children
      (u:plist-keys
        (be-rec alpha "admin" :form :update-form :type-key :models))))))

(test notes-wire-forms-keep-body-off-the-lists
  "The wire: a note's body is Markdown on the view form and the add
  form and on no list; the owner is not on the add form, which carries
  the addable six beside the synthetic roles. A model's view form hides
  the gallery, the compiler's companion of the region, and its other
  forms do not."
  (let* ((fields (fe-fields :notes "admin"))
         (add (getf fields :add-form))
         (add-keys (u:plist-keys add)))
    (is (equal '(:title :model :user :noted-at :tags :summary)
          (u:plist-keys (getf fields :list-form))))
    (dolist (form '(:view-form :add-form))
      (is (eq :markdown (getf (getf (getf fields form) :body) :widget))
        "the ~a must carry the body as Markdown" form))
    (is-false (member :user add-keys) "the owner is not addable")
    (dolist (key '(:title :model :noted-at :tags :summary :body :roles))
      (is-true (member key add-keys) "~a must be on the add form" key)))
  (let ((fields (fe-fields :models "admin")))
    (is-true (getf (getf fields :view-form) :hide-list))
    (dolist (form '(:list-form :update-form :add-form))
      (is-false (member :hide-list (u:plist-keys (getf fields form)))
        "the ~a must not declare :hide-list" form))))

;;; ---------------------------------------------------------------------------
;;; Seeded: writes to notes
;;; ---------------------------------------------------------------------------

(test notes-timestamp-defaults-and-stays-required
  "The stamp is required and editable. A note inserted without
  :noted-at is stamped by the server and reads back as a timestamp
  string. An update that clears the stamp is refused before any SQL,
  and the stamp stands; an update to a new stamp reads back, and the
  region then orders the note by it. The inserted note is deleted and
  third's stamp restored."
  (let ((id nil)
        (third (getf *fixture* :third))
        (stamp (getf (mbn-record :notes (getf *fixture* :third))
                     :noted-at)))
    (unwind-protect
        (progn
          (setf id (be-insert :notes
                      '(:title "unstamped" :model "alpha")
                      "admin" :roles '("logged-in")))
          (is-true id "Precondition: the unstamped note inserted")
          (let ((read-back (getf (mbn-record :notes id) :noted-at)))
            (is-true (and (stringp read-back)
                          (re:scan *timestamp-regex* read-back))
              "the server's stamp reads back as a timestamp: ~s"
              read-back))
          (mbn-delete :notes id)
          (setf id nil)
          (signals validation-error
            (be-update :notes third '(:noted-at nil) "admin"))
          (is (equal stamp (getf (mbn-record :notes third) :noted-at))
            "the refused update changed nothing")
          (be-update :notes third '(:noted-at "2026-11-15T10:00:00")
            "admin")
          (is (equal "2026-11-15T10:00:00"
                (getf (mbn-record :notes third) :noted-at)))
          (is (equal '("second" "first" "third")
            (mbn-region-titles (getf *fixture* :alpha)))))
      (mbn-delete :notes id)
      (be-update :notes third `(:noted-at ,stamp) "admin"))))

(test notes-same-title-recurs-on-one-model
  "Notes carry no identity: two notes titled again on one model both
  insert as their own rows, and the region's count rises by two. The
  two differ in their stamps alone: a note identical in every local
  field to a standing one is not inserted again (be-insert answers the
  standing row's id, the engine's id-from-data dedup). Both are deleted
  afterwards."
  (let ((alpha (getf *fixture* :alpha))
        (ids nil))
    (unwind-protect
        (progn
          (setf ids
            (loop for stamp in '("2026-12-06T10:00:00"
                                 "2026-12-07T10:00:00")
              collect (be-insert :notes
                        `(:title "again" :model "alpha"
                          :noted-at ,stamp)
                        "admin" :roles '("logged-in"))))
          (is-true (every #'identity ids) "Precondition: both inserted")
          (is (string/= (first ids) (second ids))
            "the second note is a row of its own")
          (is (= 5 (getf (mbn-region alpha) :total)))
          (is (equal '("again" "again")
            (subseq (mbn-region-titles alpha) 0 2))))
      (dolist (id ids) (mbn-delete :notes id)))))

(test notes-tags-ride-their-own-joiner
  "A note's tags ride :note-tags, the notes' own joiner: third reads its
  tag while the model alpha reads none, and tagging the model leaves
  the note's tags as they were. The notes list's palette offers the
  tag. alpha is untagged again afterwards."
  (let ((alpha (getf *fixture* :alpha))
        (third (getf *fixture* :third)))
    (unwind-protect
        (progn
          (is (equal '("news") (getf (mbn-record :notes third) :tags)))
          (is (null (getf (mbn-record :models alpha) :tags)))
          (be-update :models alpha '(:tags ("news")) "admin")
          (is (equal '("news") (getf (mbn-record :models alpha) :tags))
            "alpha is tagged")
          (is (equal '("news") (getf (mbn-record :notes third) :tags))
            "the note's tags are as they were")
          (is-true (member "news"
            (getf (getf (be-list :notes "admin") :allowed-values) :tags)
            :test #'equal)
            "the notes palette offers the tag"))
      (be-update :models alpha '(:tags nil) "admin"))))

(test notes-search-reads-title-and-summary-never-body
  "Search reads a note's title and its summary, never its body: a title
  word finds the note titled with it, the summary word finds the note
  whose summary holds it, and the token that is only in a body finds
  nothing."
  (flet ((titles (word)
           (mapcar (lambda (r) (getf r :title))
             (getf (be-list :notes "admin" :search word) :records))))
    (is (equal '("second") (titles "second")))
    (is (equal '("third") (titles *mbn-summary-word*)))
    (is (null (titles *mbn-body-token*)))
    (is (= 0 (getf (be-list :notes "admin" :search *mbn-body-token*)
              :total)))))

(test notes-summary-cap-is-6000-characters
  "The summary's cap is 6000 characters: 6000 validate and 6001 do not,
  with the message naming the cap. An insert carrying 6001 is refused,
  and nothing is written."
  (let ((x6000 (make-string 6000 :initial-element #\x))
        (x6001 (make-string 6001 :initial-element #\x)))
    (is (equal '(:valid :true)
          (be-validate-field :notes :summary x6000 "admin")))
    (let ((verdict (be-validate-field :notes :summary x6001 "admin")))
      (is (eq :false (getf verdict :valid)))
      (is-true (some (lambda (e) (search "must be at most 6000 characters."
                                    e))
                  (getf verdict :errors))))
    (signals validation-error
      (be-insert :notes
        `(:title "too long" :model "alpha" :summary ,x6001)
        "admin" :roles '("logged-in")))
    (let ((leak (be-id :notes '((:notes :title :eq "too long")) "admin")))
      (is-false leak "the refused insert wrote nothing")
      (mbn-delete :notes leak))))

(test notes-outlive-their-model
  "A note's model is :on-delete :set-null: deleting a model leaves its
  note, readable, with no model. The note is deleted afterwards."
  (let ((model nil)
        (note nil))
    (unwind-protect
        (progn
          (setf model (be-insert :models '(:name "mbn-doomed") "admin"
                        :roles '("logged-in")))
          (setf note (be-insert :notes
                       '(:title "survivor" :model "mbn-doomed")
                       "admin" :roles '("logged-in")))
          (is-true (and model note) "Precondition: both rows inserted")
          (be-delete :models model "admin")
          (let ((record (mbn-record :notes note)))
            (is-true record "the note is still readable")
            (is (null (value-or-nil (getf record :model))))))
      (mbn-delete :notes note)
      (mbn-delete :models model))))

;;; ---------------------------------------------------------------------------
;;; Seeded: images and pages
;;; ---------------------------------------------------------------------------

(defun mbn-image (logical-path &key model)
  "Create an :images row the way an upload would (th-make-file +
be-insert with the file token), as admin, belonging to no model unless
MODEL names one. Returns the row id."
  (let ((token (th-make-file :images logical-path))
        (fields (append (list (path-field :images) logical-path :user "admin")
                  (when model (list :model model)))))
    (be-insert :images fields "admin" :file-token token)))

(test images-take-no-model
  "An image needs no model: one uploads without a :model and reads back
  with none, while a model's gallery shows the image that points at it
  and not the model-less one. Both rows are deleted afterwards."
  (let ((logo nil)
        (image nil)
        (alpha (getf *fixture* :alpha)))
    (unwind-protect
        (progn
          (setf logo (mbn-image "/logo.png"))
          (setf image (mbn-image "/alpha.png" :model "alpha"))
          (is-true (and logo image) "Precondition: both images inserted")
          (is (null (value-or-nil (getf (mbn-record :images logo) :model))))
          (is (equal "alpha" (getf (mbn-record :images image) :model)))
          (is (equal '("/alpha.png")
            (getf (mbn-record :models alpha) :images))))
      (mbn-delete :images image)
      (mbn-delete :images logo))))

(test images-wire-model-is-clearable
  "On the images add form the model is a search-select whose wire says
  the field is nullable, which is what switches on its clear control."
  (let* ((fields (fe-fields :images "admin"))
         (model (getf (getf fields :add-form) :model)))
    (is (eq :search-select (getf model :widget)))
    (is (search "\"not-null\":false" (plist-to-json model)
          :test #'equal))))

(defun mbn-page-title (slug)
  (format nil "The ~a page" slug))

(defun mbn-page-body (slug)
  (format nil "The body of the ~a page." slug))

(test pages-project-one-row-each
  "Each page projects one row of :pages, the row its slug names.
  Unwritten, the Home page returns no records. Once rows exist, the
  Home page and the About page each return one record, their own row's
  title and body, and neither returns the draft. The rows are deleted
  afterwards."
  (let ((home nil)
        (about nil)
        (draft nil))
    (unwind-protect
        (progn
          (let ((result (be-list :home "admin")))
            (is (= 0 (getf result :total)) "the unwritten page is empty")
            (is-false (getf result :records)))
          (flet ((insert (slug)
                   (be-insert :pages
                     (list :slug slug
                       :title (mbn-page-title slug)
                       :body (mbn-page-body slug))
                     "admin" :roles '("logged-in"))))
            (setf home (insert "home"))
            (setf about (insert "about"))
            (setf draft (insert "draft")))
          (flet ((check (page slug id)
                     (let* ((result (be-list page "admin"))
                            (record (first (getf result :records))))
                       (is (= 1 (getf result :total)))
                       (is (equal id (getf record :id))
                         "~a must return the row with the slug ~a"
                         page slug)
                       (is (equal (mbn-page-title slug)
                             (getf record :title)))
                       (is (equal (mbn-page-body slug)
                             (getf record :body))))))
            (check :home "home" home)
            (check :about "about" about)))
      (dolist (id (list home about draft))
        (mbn-delete :pages id)))))
