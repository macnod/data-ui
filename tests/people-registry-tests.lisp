(in-package :data-ui)

(def-suite people-registry-suite
  :description "The people-registry block the Data UI Business model
gains, at fixture scale (models/test/people-registry-test.lisp):
contact tags through :contact-tags, people named on notes through
:note-contacts and the bidirectional item roster through
:item-contacts — the roster's join lines (a view's :tables order is
load-bearing), chip eligibility on the wire, writes and :has-all
filters from both ends, a roster removal that keeps the other roster
and the notes, no duplicates under fan-out with segmented / legacy
parity, the delete cascade, and the tag split and rename in
miniature.")

(in-suite people-registry-suite)

;;; ---------------------------------------------------------------------------
;;; Seed and readers
;;; ---------------------------------------------------------------------------

(defun th-people-registry-seed ()
  "Seed the people-registry-test fixture as admin, in dependency order
(each step needs the rows before it), every row private to admin (the
suite's user):

- tags blog, offer, evidence; authors pr-author, pr-author-2; note
  kind pr-kind; images pr-image and pr-image-2 (caption pr-caption);
  plans pr-plan-1, pr-plan-2.
- contacts pr-ana, pr-ben, pr-cy, names only.
- opportunity pr-opp with pr-ana on it.
- pr-club-a (tagged blog) with pr-ana and pr-ben on its roster;
  pr-club-b with pr-ana and pr-cy; pr-opp-item hanging off pr-opp
  with no roster — its foreign key is the edge a mis-ordered :tables
  list joins a roster through.
- pr-meeting on pr-club-a (2026-01-02) naming pr-ana and pr-ben and
  showing pr-image; pr-solo on pr-club-b (2026-01-03) naming nobody.
- article pr-article by pr-author, tagged blog.

A note's title, item, kind, author and date are NOT NULL here, so
every note names all five. The suite inserts nothing it does not
delete itself."
  (dolist (name '("blog" "offer" "evidence"))
    (be-insert :tags (list :name name) "admin"))
  (dolist (name '("pr-author" "pr-author-2"))
    (be-insert :authors (list :name name) "admin"))
  (be-insert :note-kinds '(:name "pr-kind") "admin")
  (dolist (name '("pr-image" "pr-image-2"))
    (be-insert :images (list :name name :caption "pr-caption") "admin"))
  (dolist (title '("pr-plan-1" "pr-plan-2"))
    (be-insert :plans (list :title title) "admin"))
  (dolist (name '("pr-ana" "pr-ben" "pr-cy"))
    (be-insert :contacts (list :name name) "admin"))
  (be-insert :opportunities '(:title "pr-opp" :contacts ("pr-ana"))
    "admin")
  (be-insert :items
    '(:title "pr-club-a" :tags ("blog") :contacts ("pr-ana" "pr-ben"))
    "admin")
  (be-insert :items '(:title "pr-club-b" :contacts ("pr-ana" "pr-cy"))
    "admin")
  (be-insert :items '(:title "pr-opp-item" :opportunity "pr-opp") "admin")
  (be-insert :notes
    (list :title "pr-meeting" :item "pr-club-a" :kind "pr-kind"
      :author "pr-author" :date "2026-01-02T03:04:05"
      :contacts '("pr-ana" "pr-ben") :images '("pr-image"))
    "admin")
  (be-insert :notes
    (list :title "pr-solo" :item "pr-club-b" :kind "pr-kind"
      :author "pr-author" :date "2026-01-03T03:04:05")
    "admin")
  (be-insert :articles
    '(:title "pr-article" :authors ("pr-author") :tags ("blog"))
    "admin")
  nil)

(defun pr-id (type-key value)
  "The id of the TYPE-KEY record whose identity field reads VALUE, as
admin — be-value-id on the type's identity-field (:title for :notes
and :items, :name for :contacts), so a note resolves by name; nil
once the row is gone."
  (be-value-id type-key (identity-field type-key) value "admin"))

(defun pr-row (type-key id &key (form :list-form))
  "The TYPE-KEY record with ID, as admin through FORM (the list form
by default)."
  (getf (be-rec id "admin" :type-key type-key :form form) :record))

(defun pr-names (type-key result)
  "The identity of every record in the be-list RESULT of TYPE-KEY, in
returned order (art-titles is the model)."
  (let ((key (identity-field type-key)))
    (loop for r in (getf result :records) collect (getf r key))))

(defun pr-list-names (type-key filters)
  "The identities, in returned order, of the TYPE-KEY rows be-list
returns as admin under FILTERS."
  (pr-names type-key (be-list type-key "admin" :filters filters)))

(defun pr-delete (type-key value)
  "Delete the TYPE-KEY record whose identity field reads VALUE, as
admin, when it stands (a nil id would signal in be-delete) — safe in
an unwind-protect cleanup whether the row was never created or the
test already deleted it."
  (let ((id (pr-id type-key value)))
    (when id (be-delete type-key id "admin"))))

(defun pr-sorted (values)
  "VALUES in ascending order, a fresh list; an empty list stays NIL —
u:safe-sort picks its predicate from the first element and signals when
there is none."
  (and values (u:safe-sort (copy-list values))))

(defun pr-same-set (expected actual)
  "T when EXPECTED and ACTUAL hold the same values the same number of
times each, order aside — the comparison for a :distinct read, whose
order is not part of the contract and whose values must come back
once each. An empty EXPECTED is compared as NIL."
  (equal (pr-sorted expected) (pr-sorted actual)))

(defparameter *pr-list-fields*
  '(:tags :contributors :plans :images :gallery :contacts :items
    :opportunities)
  "The fixture's list fields, compared as sorted sets by the suite's
parity check: the order of a :distinct read is not part of the
contract. :gallery-captions is not among them — its pairs are lists,
which u:safe-sort cannot sort — and has its own rule there.")

(defun pr-assert-hydration-records (expected actual)
  "The records of EXPECTED and ACTUAL agree: the same ids in the same
order, the same keys per record, and per field either equal or — for
the fixture's list fields — the same values as sorted sets. The shape
of assert-hydration-records (tests/hydration-fanout-tests.lisp), whose
unordered set is five fixed keys."
  (is (equal (mapcar (lambda (r) (getf r :id)) expected)
             (mapcar (lambda (r) (getf r :id)) actual)))
  (loop for old in expected for got in actual do
    (is (equal (u:plist-keys old) (u:plist-keys got)))
    (loop for (key value) on old by #'cddr
      for now = (getf got key)
      do (cond
           ((member key *pr-list-fields*)
             (is (equal (pr-sorted value) (pr-sorted now))))
           ((eq key :gallery-captions)
             (is (= (length value) (length now)))
             (is-false (set-exclusive-or value now :test #'equal)))
           (t (is (equal value now)))))))

(defun pr-assert-hydration-parity (type user form)
  "The segmented read equals the legacy flat join for every record and
every field of one page of TYPE for USER through FORM, and for one
record read through rec and through be-rec. The walk of
assert-hydration-parity (tests/hydration-fanout-tests.lisp) on the
suite's own record comparison."
  (let* ((page (be-list type user :form form :limit 20))
         (old (let ((*hydration-mode* :legacy))
                (be-list type user :form form :limit 20)))
         (records (getf page :records))
         (ids (loop for row in records collect (getf row :id)))
         (keys (form-field-keys type form)))
    (is-true ids)
    (is (equal (getf old :total) (getf page :total)))
    (pr-assert-hydration-records (getf old :records) records)
    (flet ((page-rows (mode)
             (let ((*hydration-mode* mode))
               (getf (phase-b-hydrate type (reverse ids) user :form form
                                       :field-keys keys)
                     :records))))
      (pr-assert-hydration-records (page-rows :legacy)
        (page-rows :segments)))
    (when ids
      (dolist (reader (list #'rec #'be-rec))
        (flet ((read-one (mode)
                 (let ((*hydration-mode* mode))
                   (getf (funcall reader (car ids) user :form form
                           :type-key type)
                         :record))))
          (pr-assert-hydration-records (list (read-one :legacy))
            (list (read-one :segments))))))))

(defun pr-left-join (table condition)
  "The view-SQL line that left-joins TABLE on CONDITION — the exact
text a compiled view emits, assembled here so the suite's lines stay
short."
  (format nil "left join ~a on ~a" table condition))

(defparameter *pr-through-opportunity*
  (pr-left-join "rt_items" "rt_items.item_opportunity")
  "The join a :tables list that names :items before :item-contacts
compiles for :items — the items joined through their own foreign key
into :opportunities instead of through the roster joiner.")

;;; ---------------------------------------------------------------------------
;;; Compiled shape: the fields, the joiners, the forms
;;; ---------------------------------------------------------------------------

(test pr-compiled-shape
  "The compiled fixture carries the intended shape: the three new
fields name their joiners, the roster's two ends share one
(:item-contacts), each new :source is :distinct, a note resolves by
title, the three joiners compile internal with no create, and the
forms put :tags and :items on the contacts list form and :contacts on
the notes list form, while the items list form leaves the roster off
and Add, Update and View carry it."
  (flet ((joiner-of (type-key field-key)
           (u:tree-get *compiled-model* type-key :fields field-key
             :join-table))
         (source-agg (type-key field-key)
           (u:tree-get *compiled-model* type-key :fields field-key
             :source :agg))
         (fields-of (type-key form)
           (u:tree-get *compiled-model* type-key form :fields)))
    (is (eq :contact-tags (joiner-of :contacts :tags)))
    (is (eq :note-contacts (joiner-of :notes :contacts)))
    (is (eq :item-contacts (joiner-of :items :contacts)))
    (is (eq :item-contacts (joiner-of :contacts :items)))
    (is (eq :item-images (joiner-of :items :images)))
    (dolist (spec '((:contacts :tags) (:notes :contacts)
                    (:items :contacts) (:contacts :items)))
      (destructuring-bind (type-key field-key) spec
        (is (eq :distinct (source-agg type-key field-key))
          "~s ~s reads back :distinct" type-key field-key)))
    (is-true (u:tree-get *compiled-model* :notes :fields :title :identity))
    (is (eq :title (identity-field :notes)))
    (dolist (joiner '(:contact-tags :note-contacts :item-contacts))
      (is-true (u:tree-get *compiled-model* joiner :internal)
        "~s compiles internal" joiner)
      (is-false (u:tree-get *compiled-model* joiner :create)
        "~s compiles with no create" joiner))
    (dolist (field '(:tags :items))
      (is-true (member field (fields-of :contacts :list-form))
        "~s is on the contacts list form" field))
    (is-true (member :contacts (fields-of :notes :list-form))
      ":contacts is on the notes list form")
    (is-false (member :contacts (fields-of :items :list-form))
      "the roster is on no list form")
    (dolist (form '(:add-form :update-form :view-form))
      (is-true (member :contacts (fields-of :items form))
        "~a carries the roster" form))))

;;; ---------------------------------------------------------------------------
;;; The join paths: the :tables order is load-bearing
;;; ---------------------------------------------------------------------------

(test pr-join-paths-go-through-the-joiners
  "The D4 pin, on the compiled :main view SQL of each type: the roster
joins through rt_item_contacts from both ends and the notes through
rt_note_contacts, each joiner's line before the line that joins the
type it leads to; and neither :contacts nor :notes joins rt_items
through items.opportunity — the silent wrong join a :tables list that
names :items before :item-contacts compiles."
  (flet ((sql (type-key)
           (u:tree-get *compiled-model* type-key :views :main :sql))
         (follows (haystack line-a line-b)
           "The position of LINE-B in HAYSTACK once LINE-A is found,
searched from LINE-A's end — nil when either is missing or out of
order."
           (let ((at (search line-a haystack :test #'char-equal)))
             (and at
               (search line-b haystack :start2 (+ at (length line-a))
                 :test #'char-equal)))))
    (let ((contacts (sql :contacts))
          (items (sql :items))
          (notes (sql :notes)))
      (is-true (follows contacts
                 (pr-left-join "rt_item_contacts"
                   "rt_item_contacts.contact_id = rt_contacts.id")
                 (pr-left-join "rt_items"
                   "rt_items.id = rt_item_contacts.item_id"))
        "the contacts view joins the roster through the joiner")
      (is-true (follows items
                 (pr-left-join "rt_item_contacts"
                   "rt_item_contacts.item_id = rt_items.id")
                 (pr-left-join "rt_contacts"
                   "rt_contacts.id = rt_item_contacts.contact_id"))
        "the items view joins the roster through the joiner")
      (is-true (follows notes
                 (pr-left-join "rt_note_contacts"
                   "rt_note_contacts.note_id = rt_notes.id")
                 (pr-left-join "rt_contacts"
                   "rt_contacts.id = rt_note_contacts.contact_id"))
        "the notes view joins its people through the joiner")
      (dolist (view (list contacts notes))
        (is-false (search *pr-through-opportunity* view
                      :test #'char-equal)
          "no view joins rt_items through items.opportunity")))))

(test pr-roster-joins-through-the-joiner
  "The D4 pin as behavior. pr-ana is linked to pr-opp through
opportunities and sits on two rosters; pr-opp-item hangs off pr-opp
and is on no roster. Her Items read the roster — pr-club-a and
pr-club-b — where the wrong join order would read (pr-opp-item), the
items of her opportunity; and pr-opp-item's View form shows an empty
roster."
  (let ((ana (pr-row :contacts (pr-id :contacts "pr-ana"))))
    (is (pr-same-set '("pr-opp") (getf ana :opportunities))
      "sanity: pr-ana is on pr-opp")
    (is (pr-same-set '("pr-club-a" "pr-club-b") (getf ana :items))
      "Items reads the roster, not the opportunity's items"))
  (is-false
    (getf (pr-row :items (pr-id :items "pr-opp-item")
            :form :view-form)
          :contacts)
    "pr-opp-item is on no roster"))

;;; ---------------------------------------------------------------------------
;;; Chip eligibility on the wire
;;; ---------------------------------------------------------------------------

(test pr-chip-eligibility-on-the-wire
  "fe-fields carries each new list field as a checkbox-list whose
:record-lookup names the type and the identity column a chip resolves
through — getf on the nested plist, never equal on the whole wire
entry. :tags and :items ride the contacts list form and :contacts the
notes list form (the form the frontend's chip picker is discovered
from); the items list form has no :contacts key at all, while Add,
Update and View carry it with the lookup."
  (flet ((wire (fields form field-key)
           (u:tree-get fields form field-key))
         (lookup (fields form field-key)
           (u:tree-get fields form field-key :record-lookup)))
    (let ((contacts (fe-fields :contacts "admin"))
          (notes (fe-fields :notes "admin"))
          (items (fe-fields :items "admin")))
      (dolist (spec '((:tags :tags "name") (:items :items "title")))
        (destructuring-bind (field-key type field) spec
          (is (eq :checkbox-list
                 (getf (wire contacts :list-form field-key) :widget)))
          (is (eq type (getf (lookup contacts :list-form field-key) :type)))
          (is (equal field
                 (getf (lookup contacts :list-form field-key) :field)))))
      (is (eq :checkbox-list
             (getf (wire notes :list-form :contacts) :widget)))
      (is (eq :contacts (getf (lookup notes :list-form :contacts) :type)))
      (is (equal "name" (getf (lookup notes :list-form :contacts) :field)))
      (is-false (member :contacts (u:plist-keys (u:tree-get items
                                               :list-form)))
        "the items list form carries no :contacts entry")
      (dolist (form '(:add-form :update-form :view-form))
        (is (eq :checkbox-list (getf (wire items form :contacts) :widget))
          "~(~a~) carries :contacts as a checkbox-list" form)
        (is (eq :contacts (getf (lookup items form :contacts) :type)))
        (is (equal "name" (getf (lookup items form :contacts) :field)))))))

;;; ---------------------------------------------------------------------------
;;; Contact tags: write, read, filter
;;; ---------------------------------------------------------------------------

(test pr-contact-tags-write-and-filter
  "A contact's tags write, read and filter: pr-tagged carries blog and
offer once the insert lands; :has-all is AND within a field (both
find it, blog with evidence finds nothing, offer alone finds it); the
picker offers the three seed tags; an update rewrites the list; and
an unknown tag is refused as a validation error that leaves the
stored list alone."
  (let ((id (be-insert :contacts
              '(:name "pr-tagged" :tags ("blog" "offer")) "admin")))
    (unwind-protect
        (flet ((tagged-with (names)
                 (be-list :contacts "admin"
                   :filters `((:contacts :tags :has-all ,names)))))
          (is (pr-same-set '("blog" "offer")
                 (getf (pr-row :contacts id) :tags)))
          (is (equal '("pr-tagged")
                 (pr-names :contacts (tagged-with '("blog" "offer")))))
          (is-false (pr-names :contacts (tagged-with '("blog" "evidence")))
            ":has-all is AND within the field")
          (is (equal '("pr-tagged")
                 (pr-names :contacts (tagged-with '("offer")))))
          (is (equal '("blog" "evidence" "offer")
                 (pr-sorted (u:tree-get (tagged-with '("offer"))
                             :allowed-values :tags)))
            "the picker offers the three seed tags")
          (be-update :contacts id '(:tags ("evidence")) "admin")
          (is (equal '("evidence") (getf (pr-row :contacts id) :tags)))
          (signals validation-error
            (be-update :contacts id '(:tags ("no-such-tag")) "admin"))
          (is (equal '("evidence") (getf (pr-row :contacts id) :tags))
            "the refused update leaves the stored list alone"))
      (be-delete :contacts id "admin"))))

;;; ---------------------------------------------------------------------------
;;; The roster, written from both ends
;;; ---------------------------------------------------------------------------

(test pr-roster-is-written-from-both-ends
  "One joiner, written from either end. From the contact side pr-cy
joins both clubs: pr-club-a's roster shows three and her Items show
both. From the item side pr-club-a keeps pr-ana alone: pr-ben is on
no roster and pr-cy keeps pr-club-b. The filter rides the joiner both
ways — an item chip finds exactly the roster, and a person chip finds
the items whose roster names her, through a field that is on no list
form."
  (let ((club-a (pr-id :items "pr-club-a"))
        (ben (pr-id :contacts "pr-ben"))
        (cy (pr-id :contacts "pr-cy")))
    (unwind-protect
        (progn
          (be-update :contacts cy '(:items ("pr-club-a" "pr-club-b"))
            "admin")
          (is (pr-same-set '("pr-ana" "pr-ben" "pr-cy")
                 (getf (pr-row :items club-a :form :view-form) :contacts))
            "written from the contact side")
          (is (pr-same-set '("pr-club-a" "pr-club-b")
                 (getf (pr-row :contacts cy) :items)))
          (be-update :items club-a '(:contacts ("pr-ana")) "admin")
          (is-false (getf (pr-row :contacts ben) :items)
            "pr-ben is on no roster")
          (is (pr-same-set '("pr-club-b") (getf (pr-row :contacts cy) :items))
            "written from the item side")
          (is (equal '("pr-ana")
                 (pr-list-names :contacts
                   '((:contacts :items :has-all ("pr-club-a"))))))
          (is (pr-same-set '("pr-club-a" "pr-club-b")
                 (pr-list-names :items
                   '((:items :contacts :has-all ("pr-ana")))))
            "the filter rides a field on no list form"))
      ;; Put pr-club-a's roster and pr-cy's items back.
      (be-update :items club-a '(:contacts ("pr-ana" "pr-ben")) "admin")
      (be-update :contacts cy '(:items ("pr-club-b")) "admin"))))

(test pr-roster-removal-keeps-the-other-roster-and-the-notes
  "Rosters are current, notes are history: taking pr-ana off pr-club-a
leaves her on pr-club-b, and the person filter still finds pr-meeting
— on pr-club-a — with pr-ana still named on it."
  (let ((club-a (pr-id :items "pr-club-a")))
    (unwind-protect
        (progn
          (be-update :items club-a '(:contacts ("pr-ben")) "admin")
          (is (pr-same-set '("pr-club-b")
                 (getf (pr-row :contacts (pr-id :contacts "pr-ana"))
                       :items))
            "she stays on the other roster")
          (let ((found (be-list :notes "admin"
                        :filters '((:notes :contacts :has-all
                                    ("pr-ana"))))))
            (is (equal '("pr-meeting") (pr-names :notes found))
              "the note filter still finds the meeting")
            (let ((meeting (first (getf found :records))))
              (is (equal "pr-club-a" (getf meeting :item))
                "sanity: the meeting is on the group she left")
              (is (pr-same-set '("pr-ana" "pr-ben")
                     (getf meeting :contacts))
                "the note still names her"))))
      (be-update :items club-a '(:contacts ("pr-ana" "pr-ben")) "admin"))))

;;; ---------------------------------------------------------------------------
;;; Note contacts: the filter, and what a write leaves alone
;;; ---------------------------------------------------------------------------

(test pr-note-contacts-filter
  "A person chip on the Notes list is one :has-all row, AND within the
field and with the Item filter: pr-ana finds pr-meeting, pr-ana with
pr-ben finds it, pr-ana with pr-cy finds nothing; the Item filter
narrows it to the meeting's own item and rules out pr-solo's, whose
people are none; and the picker offers the three names."
  (flet ((notes (&rest filters)
           (pr-list-names :notes filters)))
    ;; Each argument to notes is one filter tuple, as be-list takes
    ;; them: (listed type, field, operator, value).
    (is (equal '("pr-meeting")
           (notes '(:notes :contacts :has-all ("pr-ana")))))
    (is (equal '("pr-meeting")
           (notes '(:notes :contacts :has-all ("pr-ana" "pr-ben")))))
    (is-false (notes '(:notes :contacts :has-all ("pr-ana" "pr-cy")))
      ":has-all is AND within the field")
    (is (equal '("pr-meeting")
           (notes '(:notes :item :eq "pr-club-a")
                  '(:notes :contacts :has-all ("pr-ana")))))
    (is-false (notes '(:notes :item :eq "pr-club-b")
                  '(:notes :contacts :has-all ("pr-ana"))))
    (is (equal '("pr-solo") (notes '(:notes :item :eq "pr-club-b"))))
    (is-false (getf (pr-row :notes (pr-id :notes "pr-solo")) :contacts)
      "pr-solo names nobody")
    (is (equal '("pr-ana" "pr-ben" "pr-cy")
           (pr-sorted (u:tree-get (be-list :notes "admin")
                       :allowed-values :contacts)))
      "the picker offers the three names")))

(test pr-unknown-contact-rejected
  "A person who is not a contact is refused before anything is
written: an insert naming one and an update naming one each signal a
validation error, the refused insert leaves no row, and the note's
people read back as they were."
  (let ((meeting (pr-id :notes "pr-meeting")))
    (signals validation-error
      (be-insert :notes
        (list :title "pr-nobody" :item "pr-club-a" :kind "pr-kind"
          :author "pr-author" :date "2026-01-06T03:04:05"
          :contacts '("pr-ana" "nobody"))
        "admin"))
    (is-false (pr-id :notes "pr-nobody") "the refused insert wrote no row")
    (signals validation-error
      (be-update :notes meeting '(:contacts ("nobody")) "admin"))
    (is (pr-same-set '("pr-ana" "pr-ben")
           (getf (pr-row :notes meeting) :contacts))
      "the refused update leaves the note's people alone")))

(test pr-update-naming-one-list-leaves-the-others
  "An update whose payload names one list leaves the row's other lists
alone (be-update fills every absent key from the record it reads
back): trimming pr-meeting's people keeps its images and its item;
tagging pr-ana leaves her items and her opportunities as they were."
  (let ((meeting (pr-id :notes "pr-meeting"))
        (ana (pr-id :contacts "pr-ana")))
    (unwind-protect
        (progn
          (be-update :notes meeting '(:contacts ("pr-ana")) "admin")
          (let ((note (pr-row :notes meeting :form :update-form)))
            (is (equal '("pr-ana") (getf note :contacts))
              "sanity: the update landed")
            (is (equal '("pr-image") (getf note :images)))
            (is (equal "pr-club-a" (getf note :item))))
          (be-update :contacts ana '(:tags ("blog")) "admin")
          (let ((contact (pr-row :contacts ana)))
            (is (equal '("blog") (getf contact :tags))
              "sanity: the update landed")
            (is (pr-same-set '("pr-club-a" "pr-club-b")
                   (getf contact :items)))
            (is (pr-same-set '("pr-opp") (getf contact :opportunities)))))
      (be-update :notes meeting '(:contacts ("pr-ana" "pr-ben")) "admin")
      (be-update :contacts ana '(:tags nil) "admin"))))

;;; ---------------------------------------------------------------------------
;;; Fan-out: no duplicates, and segmented / legacy parity
;;; ---------------------------------------------------------------------------

(test pr-no-duplicates-under-fanout
  "Every arm of one item at once — three tags, two contributors, two
plans, two images and a three-person roster, 3 x 2 x 2 x 2 x 3 = 72
intermediate rows in the flat view — and a note on it with two images
and two people: each list reads once per value on the list row, on
View and on Edit; and the segmented read equals the legacy flat join
for every record and every field of the items, contacts and notes
lists (assert-hydration-joins first: every hydrate plan resolves to
its view's join lines)."
  (let ((fan (be-insert :items
               '(:title "pr-fan" :tags ("blog" "offer" "evidence")
                 :contributors ("pr-author" "pr-author-2")
                 :plans ("pr-plan-1" "pr-plan-2")
                 :images ("pr-image" "pr-image-2")
                 :contacts ("pr-ana" "pr-ben" "pr-cy"))
               "admin")))
    (unwind-protect
        (progn
          (be-insert :notes
            (list :title "pr-fan-note" :item "pr-fan" :kind "pr-kind"
              :author "pr-author" :date "2026-01-04T03:04:05"
              :images '("pr-image" "pr-image-2")
              :contacts '("pr-ana" "pr-ben"))
            "admin")
          (let ((row (first (getf (be-list :items "admin"
                                  :filters '((:items :title :eq "pr-fan"))
                                  :limit 1)
                                :records))))
            (is-true row "sanity: pr-fan is listed")
            (dolist (spec '((:tags "blog" "offer" "evidence")
                            (:contributors "pr-author" "pr-author-2")
                            (:plans "pr-plan-1" "pr-plan-2")
                            (:gallery "pr-image" "pr-image-2")))
              (destructuring-bind (key &rest values) spec
                (is (pr-same-set values (getf row key))
                  "the list row's ~a, once per value" key))))
          (let ((view (pr-row :items fan :form :view-form))
                (edit (pr-row :items fan :form :update-form)))
            (is (pr-same-set '("pr-image" "pr-image-2")
                   (getf view :gallery)))
            (is (pr-same-set '("pr-ana" "pr-ben" "pr-cy")
                   (getf view :contacts)))
            (is (pr-same-set '("pr-image" "pr-image-2") (getf edit :images)))
            (is (pr-same-set '("pr-image" "pr-image-2")
                   (getf edit :gallery)))
            (is (pr-same-set '("pr-ana" "pr-ben" "pr-cy")
                   (getf edit :contacts))))
          (let ((fan-note (pr-row :notes (pr-id :notes "pr-fan-note"))))
            (is (pr-same-set '("pr-image" "pr-image-2")
                   (getf fan-note :gallery)))
            (is (pr-same-set '("pr-ana" "pr-ben")
                   (getf fan-note :contacts))))
          (assert-hydration-joins)
          (dolist (spec '((:items :list-form) (:items :update-form)
                          (:contacts :list-form) (:notes :list-form)))
            (destructuring-bind (type-key form) spec
              (pr-assert-hydration-parity type-key "admin" form))))
      (pr-delete :notes "pr-fan-note")
      (pr-delete :items "pr-fan"))))

;;; ---------------------------------------------------------------------------
;;; The delete cascade
;;; ---------------------------------------------------------------------------

(test pr-delete-cascades-join-rows
  "Deleting a person cascades every link, notes included — the
destructive act a roster removal is the alternative to. pr-temp joins
pr-club-b's roster and a fresh note beside pr-cy; once the contact is
deleted the roster reads as before and the note keeps pr-cy alone. A
fresh item on pr-ana's rosters leaves them when deleted, while
pr-meeting still names her."
  (let ((club-b (pr-id :items "pr-club-b")))
    (unwind-protect
        (let ((temp (be-insert :contacts '(:name "pr-temp") "admin")))
          (be-insert :notes
            (list :title "pr-temp-note" :item "pr-club-b" :kind "pr-kind"
              :author "pr-author" :date "2026-01-05T03:04:05"
              :contacts '("pr-temp" "pr-cy"))
            "admin")
          (be-update :items club-b '(:contacts ("pr-ana" "pr-cy" "pr-temp"))
            "admin")
          (is (pr-same-set '("pr-ana" "pr-cy" "pr-temp")
                 (getf (pr-row :items club-b :form :view-form) :contacts))
            "sanity: pr-temp is on the roster")
          (be-delete :contacts temp "admin")
          (is (pr-same-set '("pr-ana" "pr-cy")
                 (getf (pr-row :items club-b :form :view-form) :contacts))
            "the roster lost only the deleted person")
          (is (equal '("pr-cy")
                 (getf (pr-row :notes (pr-id :notes "pr-temp-note"))
                       :contacts))
            "the note lost only the deleted person")
          (let ((temp-item (be-insert :items
                             '(:title "pr-temp-item" :contacts ("pr-ana"))
                             "admin")))
            (is (pr-same-set '("pr-club-a" "pr-club-b" "pr-temp-item")
                   (getf (pr-row :contacts (pr-id :contacts "pr-ana"))
                         :items))
              "sanity: the fresh item is on pr-ana's rosters")
            (be-delete :items temp-item "admin")
            (is (pr-same-set '("pr-club-a" "pr-club-b")
                   (getf (pr-row :contacts (pr-id :contacts "pr-ana"))
                         :items))
              "the deleted item left her rosters")
            (is (pr-same-set '("pr-ana" "pr-ben")
                   (getf (pr-row :notes (pr-id :notes "pr-meeting"))
                         :contacts))
              "pr-meeting still names pr-ana")))
      (pr-delete :notes "pr-temp-note")
      (pr-delete :contacts "pr-temp")
      (pr-delete :items "pr-temp-item"))))

;;; ---------------------------------------------------------------------------
;;; The tag split and the rename, in miniature
;;; ---------------------------------------------------------------------------

(test pr-tag-split-and-rename-keep-links
  "The tag migration at fixture scale. The article moves to a new a-blog
with its authors intact while the item keeps blog and offer; the
rename of blog to i-blog carries every item link along — pr-tagged's
and the seeded pr-club-a's (the row keeps its id, the old name
resolves to nothing, the i- chip finds both items and the old one
nothing, and the row's resource name follows), and the article still
reads a-blog."
  (let ((blog-id (pr-id :tags "blog"))
        (article (pr-id :articles "pr-article")))
    (unwind-protect
        (progn
          (be-insert :items '(:title "pr-tagged" :tags ("blog" "offer"))
            "admin")
          (be-insert :tags '(:name "a-blog") "admin")
          (be-update :articles article '(:tags ("a-blog")) "admin")
          (is (equal '("pr-author")
                 (getf (pr-row :articles article) :authors))
            "the retag leaves the article's authors alone")
          (is (pr-same-set '("blog" "offer")
                 (getf (pr-row :items (pr-id :items "pr-tagged")) :tags))
            "the retag leaves the item's tags alone")
          (be-update :tags blog-id '(:name "i-blog") "admin")
          (is (pr-same-set '("i-blog" "offer")
                 (getf (pr-row :items (pr-id :items "pr-tagged")) :tags))
            "the rename carries the item's link along")
          (is (equal blog-id (pr-id :tags "i-blog"))
            "the renamed row keeps its id")
          (is-false (pr-id :tags "blog") "the old name resolves to nothing")
          ;; Both links followed the one rename: pr-tagged's and the
          ;; seeded pr-club-a's, which carries blog from the seed.
          (is (pr-same-set '("pr-club-a" "pr-tagged")
                 (pr-list-names :items
                   '((:items :tags :has-all ("i-blog")))))
            "the i- chip finds pr-tagged, and pr-club-a with it")
          ;; :has-all is the operator an M2M chip sends; :in is the
          ;; reference-chip row, and on a join-table field it names a
          ;; table the list query never joins (a database error).
          (is-false (pr-list-names :items
                      '((:items :tags :has-all ("blog"))))
            "the old chip finds nothing")
          (is-true (search ":i-blog:" (find-resource-name :tags blog-id)
                      :test #'equalp)
            "the row's resource name follows the rename")
          (is (equal '("a-blog") (getf (pr-row :articles article) :tags))
            "the article still reads a-blog"))
      ;; Rename the tag back, retag the article, drop the new rows.
      (be-update :tags blog-id '(:name "blog") "admin")
      (be-update :articles article '(:tags ("blog")) "admin")
      (pr-delete :tags "a-blog")
      (pr-delete :items "pr-tagged"))))
