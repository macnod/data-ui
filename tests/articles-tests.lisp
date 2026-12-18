(in-package :data-ui)

(def-suite articles-suite
  :description "The \"New business types\" block on the articles-test
fixture: :now as a reserved default on a :timestamp field (an absent
Posted stamps the moment of the insert, an explicit value stays
verbatim, an update that omits it keeps it), solo and shared authorship,
search that reaches the body and the summary, the newest-first default
sort, the summary limit, and the Pages / Help-page pair.")

(in-suite articles-suite)

;;; ---------------------------------------------------------------------------
;;; Seed and helpers
;;; ---------------------------------------------------------------------------

(defparameter *art-author* "art-author"
  "The author common to the solo and collaborative articles.")

(defparameter *art-help-body*
  "## Using Articles - leave **Posted** empty to date an article now."
  "Body of the seeded help page row.")

(defun th-articles-seed ()
  "Seed the articles-test fixture as admin, every row private to
admin (the suite's user): ten authors to reach the picker search
threshold, two tags, two articles and the help page row.

- art-older: solo, posted 2020; its body carries the shared word.
- art-newer: three authors and two tags, posted 2021; its summary
  carries a word found nowhere else, its body another, beside the
  shared word.

The shared and the single-use words are what the search test looks
for, so nothing else in the fixture may contain them. The suite
inserts nothing it does not delete itself."
  (be-insert :authors (list :name *art-author*) "admin")
  (loop for i from 1 to 9
    do (be-insert :authors (list :name (format nil "art-coauthor-~d" i))
         "admin"))
  (dolist (name '("art-tag" "art-other"))
    (be-insert :tags (list :name name) "admin"))
  (be-insert :articles
    (list :title "art-older" :authors (list *art-author*)
      :body "art-common opens the older article's body."
      :posted "2020-01-02T03:04:05")
    "admin")
  (be-insert :articles
    (list :title "art-newer"
      :authors (list *art-author* "art-coauthor-1" "art-coauthor-2")
      :tags '("art-tag" "art-other")
      :summary "art-summaryword opens the newer article's summary."
      :body "art-common opens the newer article's body, and
art-bodyword closes it."
      :posted "2021-03-04T05:06:07")
    "admin")
  (be-insert :pages
    (list :slug "help" :title "Help" :body *art-help-body*)
    "admin")
  nil)

(defun art-rec (id)
  "The :articles record with ID, read as admin through the list form
(nil once the row is gone)."
  (first (getf (be-list :articles "admin"
                  :filters `((:articles :id :eq ,id))
                  :limit 1)
             :records)))

(defun art-posted (id)
  "Raw :posted value of the :articles record with ID."
  (getf (art-rec id) :posted))

(defun art-titles (result)
  "The :title of every record in a be-list RESULT, in returned order."
  (loop for r in (getf result :records) collect (getf r :title)))

(defun art-help-id ()
  "The id of the help row on :pages (nil once the row is gone)."
  (be-id :pages '((:pages :slug :eq "help")) "admin"))

;;; ---------------------------------------------------------------------------
;;; Compiled shape
;;; ---------------------------------------------------------------------------

(test art-compiled-shape
  "The compiled types carry the intended shape: title, summary and
body are the searchable columns; Posted's DDL defaults to now();
Pages sits under Admin with deletes refused (an authored :delete nil
survives compilation as a present, null key); Help is a Home-strip
page pinned to the help slug."
  (let ((column (lambda (field)
                  (u:tree-get *compiled-model* :articles :fields field
                    :source :column-name))))
    (is (equal (list (funcall column :title)
                     (funcall column :summary)
                     (funcall column :body))
              (u:tree-get *compiled-model* :articles :searchable-fields))
      "title, summary and body are the searchable columns"))
  (is-true (search "default now()"
             (u:tree-get *compiled-model* :articles :fields :posted
               :create-sql)
             :test #'char-equal)
    "Posted's column DDL defaults to now()")
  (is (eq :system (u:tree-get *compiled-model* :pages :category)))
  (is-false (u:tree-get *compiled-model* :pages :delete))
  (is-true (member :delete (u:tree-get *compiled-model* :pages))
    ":delete stays a present key on the compiled :pages")
  (is (equal '("help") (u:tree-get *compiled-model* :help :page-params)))
  (is (eq :user (u:tree-get *compiled-model* :help :category))))

;;; ---------------------------------------------------------------------------
;;; Authorship
;;; ---------------------------------------------------------------------------

(test art-author-filter-and-credits
  "Selecting two names finds the collaboration, not the solo article.
Both list and view retain the third credit, once per author despite
the two tags. The picker still offers authors outside the result."
  (let* ((result (be-list :articles "admin"
                   :filters `((:articles :authors :has-all
                                (,*art-author* "art-coauthor-1")))))
         (row (first (getf result :records)))
         (credits (list *art-author* "art-coauthor-1" "art-coauthor-2"))
         (choices (u:tree-get result :allowed-values :authors)))
    (is (equal '("art-newer") (art-titles result)))
    (is (equal credits (u:safe-sort (getf row :authors))))
    (is (equal '("art-other" "art-tag") (u:safe-sort (getf row :tags))))
    (let ((view (be-rec (getf row :id) "admin"
                  :type-key :articles :form :view-form)))
      (is (equal credits (u:safe-sort (u:tree-get view :record :authors)))))
    (is (= 10 (length choices)))
    (is-true (member "art-coauthor-9" choices :test #'equal))
    (dolist (form '(:add-form :update-form))
      (is (eq :checkbox-list (u:tree-get result form :authors :widget))))))

(test art-authors-required
  "A missing list or an unknown coauthor must fail before insertion."
  (signals validation-error
    (be-insert :articles '(:title "art-uncredited" :body "Nobody.")
      "admin"))
  (signals validation-error
    (be-insert :articles
      (list :title "art-unknown" :body "Unknown coauthor."
        :authors (list *art-author* "not-an-author"))
      "admin"))
  (is (equal '("art-newer" "art-older")
        (art-titles (be-list :articles "admin")))))

(test art-edit-authors
  "The writer can change the credits independently of tags but cannot
remove the last author. The empty array is the Edit form's wire value."
  (let ((id (be-insert :articles
              (list :title "art-edit" :body "A collaboration."
                :authors (list *art-author* "art-coauthor-9")
                :tags '("art-tag"))
              "admin")))
    (unwind-protect
        (progn
          (be-update :articles id '(:authors ("art-coauthor-1")) "admin")
          (signals validation-error
            (be-update :articles id (json-to-plist "{\"authors\":[]}") "admin"))
          (let ((row (art-rec id)))
            (is (equal '("art-coauthor-1") (getf row :authors)))
            (is (equal '("art-tag") (getf row :tags)))))
      (be-delete :articles id "admin"))))

;;; ---------------------------------------------------------------------------
;;; :now as a reserved default on a :timestamp field
;;; ---------------------------------------------------------------------------

(test art-insert-absent-posted-stamps-now
  "be-insert with title, authors and body and no :posted lands, and
Posted reads back as the moment of the insert: the clock strings taken
before and after bracket it (fixed-width strings compare
lexicographically)."
  (let* ((before (dt:timestamp-string))
         (id (be-insert :articles
               (list :title "art-stamp-now" :authors (list *art-author*)
                     :body "Stamped by the default.")
               "admin")))
    (unwind-protect
        (let ((posted (art-posted id))
              (after (dt:timestamp-string)))
          (is-true (timestamp-p posted)
            ":posted must read back as a timestamp string: ~a" posted)
          (is-true (and (stringp posted)
                        (string<= before posted)
                        (string<= posted after))
            ":posted ~a must fall between ~a and ~a" posted before after))
      (be-delete :articles id "admin"))))

(test art-insert-explicit-posted-is-verbatim
  "An explicit :posted is stored verbatim: backdating on insert
works beside the default."
  (let ((id (be-insert :articles
              (list :title "art-backdated" :authors (list *art-author*)
                    :body "Backdated on insert."
                    :posted "2020-01-02T03:04:05")
              "admin")))
    (unwind-protect
        (is (equal "2020-01-02T03:04:05" (art-posted id)))
      (be-delete :articles id "admin"))))

(test art-insert-json-absent-posted
  "The wire shape of the Add form with Posted left blank: the JSON
object carries no posted key at all, and the insert still lands with
Posted stamped."
  (let* ((json (format nil
               "{\"title\": \"art-json-now\", \"authors\": [\"~a\"], ~
                \"body\": \"Stamped through the wire.\"}"
               *art-author*))
         (data (json-to-plist json))
         (before (dt:timestamp-string))
         (id (be-insert :articles data "admin")))
    (unwind-protect
        (progn
          (is-false (member :posted (u:plist-keys data))
            "sanity: the decoded payload has no :posted key")
          (let ((posted (art-posted id))
                (after (dt:timestamp-string)))
            (is-true (and (stringp posted)
                          (string<= before posted)
                          (string<= posted after))
              ":posted ~a must fall after ~a" posted before)))
      (be-delete :articles id "admin"))))

(test art-validate-form-absent-posted-is-valid
  "be-validate-form on title, authors and body (Posted absent, as the
Add form sends it) is valid, and answers with the keyword: the
compiled default fills in before validation runs, and the reserved
value passes it."
  (is (equal '(:valid :true)
        (be-validate-form :articles
          (list :title "art-validate" :authors (list *art-author*)
                :body "Validated before posting.")
          "admin"))))

(test art-update-absent-posted-keeps-value
  "be-update that does not mention :posted leaves the stored value
alone: the reserved default is an insert-time fill, not a re-stamp
on every save."
  (let ((id (be-insert :articles
              (list :title "art-keep" :authors (list *art-author*)
                    :body "Keeps its posted time."
                    :posted "2019-05-06T07:08:09")
              "admin")))
    (unwind-protect
        (progn
          (be-update :articles id '(:title "art-kept") "admin")
          (is (equal "art-kept" (getf (art-rec id) :title))
            "sanity: the update landed")
          (is (equal (list *art-author*) (getf (art-rec id) :authors)))
          (is (equal "2019-05-06T07:08:09" (art-posted id))))
      (be-delete :articles id "admin"))))

(test art-update-nil-posted-rejected
  "A present nil :posted is refused on a :not-null column — the
clear-to-NULL door, distinct from the absent key the insert tests
pin — and the stored value survives."
  (let ((id (be-insert :articles
              (list :title "art-nil-posted" :authors (list *art-author*)
                    :body "Keeps its posted time."
                    :posted "2019-05-06T07:08:09")
              "admin")))
    (unwind-protect
        (progn
          (signals validation-error
            (be-update :articles id '(:posted nil) "admin"))
          (is (equal "2019-05-06T07:08:09" (art-posted id))
            "the refused update must leave :posted as it was"))
      (be-delete :articles id "admin"))))

(test art-now-reserved-only-where-declared
  ":now is reserved exactly where it is declared: the type check
admits it on :posted (a :timestamp field whose default it is) and not
on a text field, and db-value resolves it to a timestamp string."
  (is-true (value-type-p :articles :posted :now))
  (is-false (value-type-p :articles :title :now))
  (let ((stamped (db-value :articles :posted "admin" :now)))
    (is-true (timestamp-p stamped)
      "db-value must stamp :now as a timestamp string: ~a" stamped)))

;;; ---------------------------------------------------------------------------
;;; List reads: search, default sort, the summary limit
;;; ---------------------------------------------------------------------------

(test art-search-reaches-body-and-summary
  "Search is one ILIKE group over title, summary and body: a word
found only in the newer article's body returns it, a word found only
in its summary returns it, and a word both articles share returns
both."
  (flet ((hits (word)
           (art-titles (be-list :articles "admin" :search word))))
    (is (equal '("art-newer") (hits "art-bodyword")))
    (is (equal '("art-newer") (hits "art-summaryword")))
    (is (equal '("art-newer" "art-older") (hits "art-common")))))

(test art-default-sort-is-posted-desc
  "No sort sent: the list opens newest first, per the type's
:default-sort, and the :sort echo names the declaration."
  (let ((r (be-list :articles "admin")))
    (is (equal '("art-newer" "art-older") (art-titles r)))
    (is (equal '(:field :posted :dir :desc) (getf r :sort)))))

(test art-summary-max-length-boundary
  "The summary limit is inclusive: 1,000 characters insert and read
back whole, 1,001 are refused as a validation error and write no
row."
  (let ((id (be-insert :articles
              (list :title "art-summary-max" :authors (list *art-author*)
                    :body "Summary at the limit."
                    :summary (make-string 1000 :initial-element #\x))
              "admin")))
    (unwind-protect
        (is (= 1000 (length (getf (art-rec id) :summary))))
      (be-delete :articles id "admin")))
  (signals validation-error
    (be-insert :articles
      (list :title "art-summary-over" :authors (list *art-author*)
            :body "Summary over the limit."
            :summary (make-string 1001 :initial-element #\x))
      "admin"))
  (is (equal 0
        (getf (be-list :articles "admin"
                :filters '((:articles :title :eq "art-summary-over")))
          :total))
    "the refused insert must leave no row"))

;;; ---------------------------------------------------------------------------
;;; Pages and the Help page
;;; ---------------------------------------------------------------------------

(test art-help-projects-the-help-row
  "The Help page projects the one :pages row whose slug is help: a
single record carrying that row's title and body, :total 1."
  (let ((r (be-list :help "admin")))
    (is (equal 1 (getf r :total)))
    (let ((record (first (getf r :records))))
      (is (equal "Help" (getf record :title)))
      (is (equal *art-help-body* (getf record :body))))))

(test art-pages-refuse-delete
  "Pages refuses deletes: be-delete on the help row signals a
validation error and the row still stands, so the Help tab cannot be
blanked from the app."
  (let ((help-id (art-help-id)))
    (is-true help-id "sanity: the help row is seeded")
    (signals validation-error
      (be-delete :pages help-id "admin"))
    (is (equal help-id (art-help-id))
      "the help row must still stand after the refused delete")))
