(in-package :data-ui)

(def-suite fk-eq-suite
  :description ":fk-eq filter operator: SQL text, raw binding,
storage-column matches, guards, rejections, predicate shape")

(in-suite fk-eq-suite)

(defun seed-fk-eq-fixture ()
  "Seed the fk-eq-test fixture. Posts A and B; the collision probe:
post B first, then post A whose :title is literally B's uuid, with
every comment attached only to A via be-set-field-value (a
uuid-looking title fed through be-insert data would take the
resolve-reference-id uuid short-circuit and attach to the row with
that uuid — the exact bug the probe pins). c3 also carries the
:crosspost leg of the two-FK probe. Returns the id plist bound to
*fixture*."
  (let* ((b-id (be-insert :posts '(:title "Post B") "admin"))
         (a-id (be-insert :posts `(:title ,b-id) "admin"))
         (flag-id (be-insert :flags '(:name "important") "admin"))
         (c1-id (be-insert :comments
                   '(:title "c1" :body "first comment on A")
                   "admin"))
         (c2-id (be-insert :comments
                   '(:title "c2" :body "second comment on A")
                   "admin"))
         (c3-id (be-insert :comments
                   '(:title "c3" :body "crosspost comment")
                   "admin")))
    ;; uuid-valued FKs are set with be-set-field-value, never
    ;; through be-insert data (record-permalink-tests precedent:
    ;; single-column update with no reference resolution).
    (be-set-field-value :comments c1-id :post a-id "admin")
    (be-set-field-value :comments c2-id :post a-id "admin")
    (be-set-field-value :comments c3-id :post a-id "admin")
    (be-set-field-value :comments c3-id :crosspost b-id "admin")
    (be-set-field-value :comments c1-id :flag flag-id "admin")
    (list :post-a a-id :post-b b-id :flag flag-id
      :c1 c1-id :c2 c2-id :c3 c3-id)))

;;; --- SQL text and binding ---

(test fk-eq-sql-text-base
  "add-where-clause on phase-a-base-sql emits the table-qualified
physical column against $1, with the raw uuid in the cdr; the row
does not force join SQL (filters-require-join-p nil)."
  (let* ((sql (u:tree-get *compiled-model* :comments
                :views :main :phase-a-base-sql))
         (a-id (getf *fixture* :post-a))
         (result (add-where-clause sql
                    `((:comments :post :fk-eq ,a-id)) "admin")))
    (is (search "where" (car result) :test #'char-equal))
    (is (search "rt_comments.comment_post = $1" (car result)
          :test #'char-equal))
    (is (equal (list a-id) (cdr result)))
    (is-false (filters-require-join-p :comments
                `((:comments :post :fk-eq ,a-id))))))

(test fk-eq-sql-text-after-in-filter
  "Two-filter placeholder alignment: an ordinary value-bearing
filter first, the :fk-eq placeholder is the next index and params
retain filter order."
  (let* ((sql (u:tree-get *compiled-model* :comments
                :views :main :phase-a-base-sql))
         (a-id (getf *fixture* :post-a))
         (result (add-where-clause sql
                    `((:comments :title :in ("c1" "c2"))
                      (:comments :post :fk-eq ,a-id))
                    "admin")))
    (is (search "rt_comments.comment_post = $3" (car result)
          :test #'char-equal))
    (is (equal (list "c1" "c2" a-id) (cdr result)))))

(test fk-eq-raw-binding-no-db-value
  "The bind is the wire value, unconverted: a known non-uuid post
title fed straight to add-where-clause stays that title in the
params (a path through db-value would resolve it to the post's
id). Valid-uuid probes cannot distinguish the two."
  (let* ((sql (u:tree-get *compiled-model* :comments
                :views :main :phase-a-base-sql))
         (result (add-where-clause sql
                    `((:comments :post :fk-eq "Post B")) "admin")))
    (is (equal (list "Post B") (cdr result)))
    ;; and the validator rejects that same title
    (signals validation-error
      (valid-filter '(:comments :post :fk-eq "Post B")))))

(test fk-eq-sql-text-join-context
  "The qualified physical column also renders when another row
forces phase-a-join-sql: beside the joined chip condition, with
params in filter order."
  (let* ((sql (u:tree-get *compiled-model* :comments
                :views :main :phase-a-join-sql))
         (a-id (getf *fixture* :post-a))
         (b-id (getf *fixture* :post-b))
         (result (add-where-clause sql
                    `((:posts :title :eq ,b-id)
                      (:comments :post :fk-eq ,a-id))
                    "admin")))
    (is (search "rt_comments.comment_post = $2" (car result)
          :test #'char-equal))
    (is (equal (list b-id a-id) (cdr result)))))

;;; --- Storage-column matches ---

(test fk-eq-be-list-matches
  "be-list returns exactly the parent's comments with the right
:total, coexisting with ordinary filters, :created-at sort
(injected :sortable t), and limit/offset."
  (let* ((a-id (getf *fixture* :post-a))
         (r (be-list :comments "admin"
               :filters `((:comments :post :fk-eq ,a-id))
               :sort '(:created-at :asc))))
    (is (= 3 (getf r :total)))
    (is (equal '("c1" "c2" "c3")
            (mapcar (lambda (x) (getf x :title))
              (getf r :records))))
    ;; limit/offset page inside the match
    (let ((page (be-list :comments "admin"
                  :filters `((:comments :post :fk-eq ,a-id))
                  :sort '(:created-at :asc)
                  :limit 1 :offset 1)))
      (is (= 3 (getf page :total)))
      (is (equal '("c2")
              (mapcar (lambda (x) (getf x :title))
                (getf page :records)))))))

(test fk-eq-view-sql-context
  "View SQL (the :views :main :sql FROM shape, used by be-id and
internally by rec): the qualified physical column resolves there
too. Seed/select exactly one match; be-id signals on many."
  (let* ((a-id (getf *fixture* :post-a))
         (sql (u:tree-get *compiled-model* :comments
                :views :main :sql))
         (result (add-where-clause sql
                    `((:comments :post :fk-eq ,a-id)
                      (:comments :title :eq "c1"))
                    "admin")))
    (is (search "rt_comments.comment_post = $1" (car result)
          :test #'char-equal))
    (is (equal (getf *fixture* :c1)
            (be-id :comments
              `((:comments :post :fk-eq ,a-id)
                (:comments :title :eq "c1"))
              "admin")))))

(test fk-eq-join-sql-execution
  "be-list pairing the listed-type :fk-eq row with an ordinary
target-keyed chip (the chip forces phase-a-join-sql — the comments
tab's post-scope-plus-author-chip combination). The chip value is
post A's display title, which is literally B's uuid, and the
storage filter still selects A's rows: display chip and storage
filter agree on A despite the collision."
  (let* ((a-id (getf *fixture* :post-a))
         (b-id (getf *fixture* :post-b))
         (r (be-list :comments "admin"
               :filters `((:posts :title :eq ,b-id)
                          (:comments :post :fk-eq ,a-id)))))
    (is (= 3 (getf r :total)))
    (is (equal '("c1" "c2" "c3")
            (sort (mapcar (lambda (x) (getf x :title))
                     (getf r :records))
              #'string<)))))

(test fk-eq-title-collision
  "Post B, then a post A whose title is literally B's uuid, with
every comment attached only to A: :fk-eq with B's uuid matches
nothing — the compare is storage, not display (a display-column
compare with B's uuid would match all of A's comments, whose post
title IS that uuid)."
  (let* ((b-id (getf *fixture* :post-b))
         (a-id (getf *fixture* :post-a))
         (r (be-list :comments "admin"
               :filters `((:comments :post :fk-eq ,b-id)))))
    (is (zerop (getf r :total)))
    (is-false (getf r :records))
    ;; and the storage filter on A's own uuid finds all three
    (is (= 3 (getf (be-list :comments "admin"
                     :filters `((:comments :post :fk-eq ,a-id)))
              :total)))))

(test fk-eq-unknown-uuid-empty
  "Unknown well-formed uuid: empty records, :total 0, no error (not
a valid-existing-uuid 400)."
  (let ((r (be-list :comments "admin"
              :filters
              '((:comments :post :fk-eq
                 "00000000-0000-0000-0000-000000000000")))))
    (is (zerop (getf r :total)))
    (is-false (getf r :records))))

(test fk-eq-two-fks-distinct-columns
  "Two FKs to one target (:post + :crosspost) are distinct physical
columns and each filters only its own rows — the suppression shape
suppresses permalink siblings, never storage columns."
  (let* ((a-id (getf *fixture* :post-a))
         (b-id (getf *fixture* :post-b))
         (by-post-a (be-list :comments "admin"
                       :filters `((:comments :post :fk-eq ,a-id))))
         (by-post-b (be-list :comments "admin"
                       :filters `((:comments :post :fk-eq ,b-id))))
         (by-cross-a (be-list :comments "admin"
                       :filters
                       `((:comments :crosspost :fk-eq ,a-id))))
         (by-cross-b (be-list :comments "admin"
                       :filters
                       `((:comments :crosspost :fk-eq ,b-id)))))
    (is (= 3 (getf by-post-a :total)))
    (is (zerop (getf by-post-b :total)))
    (is (zerop (getf by-cross-a :total)))
    (is (= 1 (getf by-cross-b :total)))
    (is (equal "c3"
            (getf (car (getf by-cross-b :records)) :title)))))

;;; --- Ordinary :eq / :ne on singular-target fields (the
;;; same-type :eq repair: storage-column compare, display/uuid
;;; resolution, both the lone 500 and the joined silent zero) ---

(test eq-storage-sql-text-base
  "A lone same-type (:comments :post :eq uuid) row: the condition
aliases the physical storage column (rt_comments.comment_post = $1),
binds the uuid, and needs no join (filters-require-join-p nil) —
the old code emitted the display column rt_posts.post_title here
and Postgres 500'd with 42P01 (missing FROM-clause entry)."
  (let* ((sql (u:tree-get *compiled-model* :comments
                :views :main :phase-a-base-sql))
         (a-id (getf *fixture* :post-a))
         (result (add-where-clause sql
                    `((:comments :post :eq ,a-id)) "admin")))
    (is (search "rt_comments.comment_post = $1" (car result)
          :test #'char-equal))
    (is (equal (list a-id) (cdr result)))
    (is-false (filters-require-join-p :comments
                `((:comments :post :eq ,a-id))))
    (is (search "rt_comments" (car result) :test #'char-equal))
    (is-false (search "rt_posts" (car result) :test #'char-equal))))

(test eq-storage-be-list-matches
  "be-list with (:comments :post :eq a-uuid) returns all three
comments (c1/c2/c3) with :total 3 — the lone-row 500 is gone."
  (let ((a-id (getf *fixture* :post-a)))
    (let ((r (be-list :comments "admin"
                :filters `((:comments :post :eq ,a-id)))))
      (is (= 3 (getf r :total)))
      (is (equal '("c1" "c2" "c3")
              (sort (mapcar (lambda (x) (getf x :title))
                       (getf r :records))
                #'string<))))))

(test eq-storage-crosspost-display-and-uuid
  "(:comments :crosspost :eq \"Post B\") and (:comments :crosspost
:eq b-uuid) both select the crosspost storage column, resolve to
B's uuid, and return only c3 — display name and uuid are
equivalent spellings, and the field-specific storage column is
selected (:post never matches, :crosspost does)."
  (let ((b-id (getf *fixture* :post-b)))
    (dolist (value (list "Post B" b-id))
      (let ((r (be-list :comments "admin"
                  :filters `((:comments :crosspost :eq ,value)))))
        (is (= 1 (getf r :total)))
        (is (equal '("c3")
                (mapcar (lambda (x) (getf x :title))
                  (getf r :records))))))
    (let* ((sql (u:tree-get *compiled-model* :comments
                   :views :main :phase-a-base-sql))
           (result (add-where-clause sql
                      `((:comments :crosspost :eq "Post B")) "admin")))
      (is (search "rt_comments.comment_crosspost = $1" (car result)
            :test #'char-equal))
      (is (equal (list b-id) (cdr result))
        "the display name resolves to the uuid before the bind"))))

(test eq-ne-storage-be-list
  ":ne with both spellings on :post: the != storage-column
condition, resolved uuid parameter, and all three comments back
(none of them has post = B)."
  (let ((b-id (getf *fixture* :post-b)))
    (dolist (value (list "Post B" b-id))
      (let* ((sql (u:tree-get *compiled-model* :comments
                     :views :main :phase-a-base-sql))
             (result (add-where-clause sql
                        `((:comments :post :ne ,value)) "admin"))
             (r (be-list :comments "admin"
                   :filters `((:comments :post :ne ,value)))))
        (is (search "rt_comments.comment_post != $1" (car result)
              :test #'char-equal))
        (is (equal (list b-id) (cdr result)))
        (is (= 3 (getf r :total)))
        (is (equal '("c1" "c2" "c3")
                (sort (mapcar (lambda (x) (getf x :title))
                         (getf r :records))
                  #'string<)))))))

(test eq-uuid-display-collision
  "The collision pin: (:comments :post :eq b-uuid) returns zero
even though post A's title IS that uuid — the compare is the
storage column (uuid), never the display column (a display-column
compare would match all of A's comments; the old joined path did
exactly that in reverse and silently matched zero)."
  (let ((b-id (getf *fixture* :post-b)))
    (let ((r (be-list :comments "admin"
                :filters `((:comments :post :eq ,b-id)))))
      (is (zerop (getf r :total)))
      (is-false (getf r :records)))))

(test eq-joined-beside-sibling
  "The joined cases: a join-forcing sibling (:posts :title :eq)
beside the same-type row — the old silent zero. The :posts join
rides :post's own FK (rt_posts joined on comment_post), so a
title sibling selects comments whose :post IS that post: A's
title (literally B's uuid, bound as a-title) selects all three,
\"Post B\" selects none. Joined :post :eq a-id beside A's title
row returns all three; joined :post :ne \"Post B\" beside A's
title row returns all three; joined :crosspost :eq \"Post B\"
beside A's title row returns only c3 (the crosspost leg never
rides the B-title row — no comment's :post is B); joined
:crosspost :ne b-id beside A's title row returns c1/c2. Each
reference condition names its qualified rt_comments FK column;
parameters remain in filter order."
  (let* ((a-id (getf *fixture* :post-a))
         (b-id (getf *fixture* :post-b))
         (a-title b-id) ; A's display title is literally B's uuid
         (sql (u:tree-get *compiled-model* :comments
                :views :main :phase-a-join-sql)))
    ;; joined :post :eq a-id beside A's title row
    (let ((result (add-where-clause sql
                    `((:posts :title :eq ,a-title)
                      (:comments :post :eq ,a-id))
                    "admin"))
          (r (be-list :comments "admin"
               :filters `((:posts :title :eq ,a-title)
                          (:comments :post :eq ,a-id)))))
      (is (search "rt_comments.comment_post = $2" (car result)
            :test #'char-equal))
      (is (equal (list a-title a-id) (cdr result)))
      (is (= 3 (getf r :total)))
      (is (equal '("c1" "c2" "c3")
              (sort (mapcar (lambda (x) (getf x :title))
                       (getf r :records))
                #'string<))))
    ;; joined :post :ne "Post B" beside A's title row
    (let ((result (add-where-clause sql
                    `((:posts :title :eq ,a-title)
                      (:comments :post :ne "Post B"))
                    "admin"))
          (r (be-list :comments "admin"
               :filters `((:posts :title :eq ,a-title)
                          (:comments :post :ne "Post B")))))
      (is (search "rt_comments.comment_post != $2" (car result)
            :test #'char-equal))
      (is (equal (list a-title b-id) (cdr result))
        "the display name resolves to B's uuid before the bind")
      (is (= 3 (getf r :total)))
      (is (equal '("c1" "c2" "c3")
              (sort (mapcar (lambda (x) (getf x :title))
                       (getf r :records))
                #'string<))))
    ;; joined :crosspost :eq "Post B" beside A's title row
    (let ((result (add-where-clause sql
                    `((:posts :title :eq ,a-title)
                      (:comments :crosspost :eq "Post B"))
                    "admin"))
          (r (be-list :comments "admin"
               :filters `((:posts :title :eq ,a-title)
                          (:comments :crosspost :eq "Post B")))))
      (is (search "rt_comments.comment_crosspost = $2" (car result)
            :test #'char-equal))
      (is (equal (list a-title b-id) (cdr result)))
      (is (= 1 (getf r :total)))
      (is (equal '("c3")
              (mapcar (lambda (x) (getf x :title))
                (getf r :records)))))
    ;; joined :crosspost :ne b-id beside A's title row: c1/c2 have
    ;; NULL crossposts, and NULL != B is UNKNOWN (three-valued
    ;; logic), not TRUE — they drop. Only c3 has a non-null
    ;; crosspost, and it equals B, so zero rows. The positive
    ;; spelling :crosspost :ne a-id keeps c3 (B ≠ A, TRUE).
    (let ((result (add-where-clause sql
                    `((:posts :title :eq ,a-title)
                      (:comments :crosspost :ne ,b-id))
                    "admin"))
          (r (be-list :comments "admin"
               :filters `((:posts :title :eq ,a-title)
                          (:comments :crosspost :ne ,b-id))))
          (r-a (be-list :comments "admin"
                 :filters `((:posts :title :eq ,a-title)
                            (:comments :crosspost :ne ,a-id)))))
      (is (search "rt_comments.comment_crosspost != $2" (car result)
            :test #'char-equal))
      (is (zerop (getf r :total))
        "NULL != B is UNKNOWN: the NULL-crosspost rows drop")
      (is (= 1 (getf r-a :total)))
      (is (equal '("c3")
              (mapcar (lambda (x) (getf x :title))
                (getf r-a :records)))))))

(test eq-joined-two-fk-fields-one-query
  ":post :eq a-id AND :crosspost :eq \"Post B\" in one query: both
distinct FK conditions present, both resolved parameters, and only
c3 (the one row matching both)."
  (let* ((a-id (getf *fixture* :post-a))
         (b-id (getf *fixture* :post-b))
         (sql (u:tree-get *compiled-model* :comments
                :views :main :phase-a-base-sql))
         (result (add-where-clause sql
                    `((:comments :post :eq ,a-id)
                      (:comments :crosspost :eq "Post B"))
                    "admin"))
         (r (be-list :comments "admin"
              :filters `((:comments :post :eq ,a-id)
                         (:comments :crosspost :eq "Post B")))))
    (is (search "rt_comments.comment_post = $1" (car result)
          :test #'char-equal))
    (is (search "rt_comments.comment_crosspost = $2" (car result)
          :test #'char-equal))
    (is (equal (list a-id b-id) (cdr result)))
    (is (= 1 (getf r :total)))
    (is (equal '("c3")
            (mapcar (lambda (x) (getf x :title))
              (getf r :records))))))

(test eq-null-storage-preserved
  "Null arms ride the same storage predicate: :crosspost :eq nil
emits IS NULL with no value parameter and returns c1/c2;
:crosspost :ne :null emits IS NOT NULL and returns c3. A
joined-sibling null assertion keeps the two-FK/null guarantee
exercised beside the broadened storage predicate."
  (let* ((sql (u:tree-get *compiled-model* :comments
                 :views :main :phase-a-base-sql))
         (eq-result (add-where-clause sql
                      `((:comments :crosspost :eq nil)) "admin"))
         (ne-result (add-where-clause sql
                      `((:comments :crosspost :ne :null)) "admin"))
         (eq-r (be-list :comments "admin"
                  :filters `((:comments :crosspost :eq nil))))
         (ne-r (be-list :comments "admin"
                  :filters `((:comments :crosspost :ne :null))))
         (join-sql (u:tree-get *compiled-model* :comments
                      :views :main :phase-a-join-sql))
         (join-result (add-where-clause join-sql
                        `((:posts :title :eq "Post B")
                          (:comments :crosspost :eq nil))
                        "admin"))
         (join-r (be-list :comments "admin"
                    :filters `((:posts :title :eq "Post B")
                               (:comments :crosspost :eq nil)))))
    (is (search "rt_comments.comment_crosspost is null" (car eq-result)
          :test #'char-equal))
    (is (null (cdr eq-result)))
    (is (= 2 (getf eq-r :total)))
    (is (equal '("c1" "c2")
            (sort (mapcar (lambda (x) (getf x :title))
                     (getf eq-r :records))
              #'string<)))
    (is (search "rt_comments.comment_crosspost is not null"
          (car ne-result) :test #'char-equal))
    (is (null (cdr ne-result)))
    (is (= 1 (getf ne-r :total)))
    (is (equal '("c3")
            (mapcar (lambda (x) (getf x :title))
              (getf ne-r :records))))
    (is (search "rt_comments.comment_crosspost is null" (car join-result)
          :test #'char-equal))
    (is (equal '("Post B") (cdr join-result)))
    (is (= 0 (getf join-r :total))
      "beside the B-title join row: no comment has both crosspost
B and crosspost null")))

(test eq-unknown-display-name-rejected
  "Unknown non-UUID display names for both :eq and :ne signal
validation-error through be-list (resolve-reference-id's unknown-
value report; rest-list maps it to the 400)."
  (signals validation-error
    (be-list :comments "admin"
      :filters '((:comments :post :eq "No Such Post"))))
  (signals validation-error
    (be-list :comments "admin"
      :filters '((:comments :crosspost :ne "No Such Post")))))

(test eq-unknown-uuid-matches-zero
  "An unknown well-formed uuid under :eq returns zero, no signal —
no existence lookup was added (mirrors fk-eq-unknown-uuid-empty)."
  (let ((r (be-list :comments "admin"
              :filters
              '((:comments :post :eq
                 "00000000-0000-0000-0000-000000000000")))))
    (is (zerop (getf r :total)))
    (is-false (getf r :records))))

(test eq-guest-rbac-composition
  "RBAC composition: guest (seeded with the public role) sees only
c1 and c3 (their resources temporarily carry public) under :post
:eq a-uuid, with :total 2, while the admin control still returns
all three — the corrected storage predicate composes with
base-be-list's readable-ID filter, not just admin-visible rows.
No fixture or seed-data change; unwind-protect restores."
  (let* ((a-id (getf *fixture* :post-a))
         (c1 (getf *fixture* :c1))
         (c3 (getf *fixture* :c3)))
    (a:add-resource-role *rbac* (id-to-resource-name c1) "public")
    (a:add-resource-role *rbac* (id-to-resource-name c3) "public")
    (unwind-protect
        (progn
          (let ((r (be-list :comments "guest"
                      :filters `((:comments :post :eq ,a-id)))))
            (is (= 2 (getf r :total)))
            (is (equal '("c1" "c3")
                    (sort (mapcar (lambda (x) (getf x :title))
                             (getf r :records))
                      #'string<))))
          (is (= 3 (getf (be-list :comments "admin"
                           :filters `((:comments :post :eq ,a-id)))
                    :total))))
      (a:remove-resource-role *rbac* (id-to-resource-name c1) "public")
      (a:remove-resource-role *rbac* (id-to-resource-name c3)
        "public"))))

;;; --- Ordinary :in / :not-in on singular-target fields (the
;;; same-type :in repair: the list operators join :eq / :ne on the
;;; storage column, binding target uuids resolved element by
;;; element — the lone 42P01 and the joined silent zero both gone;
;;; the c4 row lives inside its one test and is deleted in its
;;; cleanup) ---

(test in-storage-sql-text-base
  "A lone same-type (:comments :post :in (a b)) row: the condition
aliases the physical storage column (rt_comments.comment_post in
($1, $2)), binds both uuids in order, and needs no join
(filters-require-join-p nil) — the old code emitted the display
column rt_posts.post_title here, against base SQL whose FROM never
mentions rt_posts (Postgres 42P01, missing FROM-clause entry).
:not-in renders the same column with \"not in\"."
  (let* ((sql (u:tree-get *compiled-model* :comments
                 :views :main :phase-a-base-sql))
         (a-id (getf *fixture* :post-a))
         (b-id (getf *fixture* :post-b))
         (result (add-where-clause sql
                    `((:comments :post :in (,a-id ,b-id))) "admin"))
         (result-not (add-where-clause sql
                        `((:comments :post :not-in (,b-id))) "admin")))
    (is (search "rt_comments.comment_post in ($1, $2)" (car result)
          :test #'char-equal))
    (is (equal (list a-id b-id) (cdr result)))
    (is-false (filters-require-join-p :comments
                `((:comments :post :in (,a-id ,b-id)))))
    (is (search "rt_comments" (car result) :test #'char-equal))
    (is-false (search "rt_posts" (car result) :test #'char-equal))
    (is (search "rt_comments.comment_post not in ($1)" (car result-not)
          :test #'char-equal))
    (is (equal (list b-id) (cdr result-not)))))

(test in-storage-be-list-matches
  "be-list with (:comments :post :in (a-uuid)) returns all three
comments with :total 3 — the lone-row 500 is gone — and so does the
two-uuid row (no comment points at B; the union adds nothing). The
collision pin: (:comments :post :in (b-uuid)) returns zero although
post A's title IS that uuid — the display-column compare it
replaces would have returned all three. Both spellings on the
nullable leg: :crosspost :in (\"Post B\" b-uuid) returns only c3,
names the crosspost storage column, and binds the display name
resolved to B's uuid."
  (flet ((titles (r)
           ;; the titles of be-list result R, sorted
           (u:safe-sort
             (mapcar (lambda (x) (getf x :title)) (getf r :records))
             :predicate #'string<)))
    (let ((a-id (getf *fixture* :post-a))
          (b-id (getf *fixture* :post-b))
          (sql (u:tree-get *compiled-model* :comments
                  :views :main :phase-a-base-sql)))
      (dolist (value (list (list a-id) (list a-id b-id)))
        (let ((r (be-list :comments "admin"
                    :filters `((:comments :post :in ,value)))))
          (is (= 3 (getf r :total)))
          (is (equal '("c1" "c2" "c3") (titles r)))))
      (let ((r (be-list :comments "admin"
                  :filters `((:comments :post :in (,b-id))))))
        (is (zerop (getf r :total)))
        (is-false (getf r :records)))
      (let* ((filters `((:comments :crosspost :in ("Post B" ,b-id))))
             (result (add-where-clause sql filters "admin"))
             (r (be-list :comments "admin" :filters filters)))
        (is (= 1 (getf r :total)))
        (is (equal '("c3") (titles r)))
        (is (search "rt_comments.comment_crosspost in ($1, $2)"
              (car result) :test #'char-equal))
        (is (equal (list b-id b-id) (cdr result))
          "the display name resolves to the uuid before the bind")))))

(test in-union-second-post
  "Union, exclusion and the per-field AND need a second post with
rows: c4 points at B through :post and at A through :crosspost,
set with be-set-field-value (the fixture's own seeding idiom —
never a uuid through be-insert data). (:comments :post :in (b)) →
c4 only; :post :in (a b) → c1 c2 c3 c4 (the union), in either
spelling; :post :not-in (a) → c4 only; :post :not-in (\"Post B\")
→ c1 c2 c3. :crosspost :in (\"Post B\" a) → c3 and c4 (a real
union on the nullable leg); :crosspost :not-in (b) → c4 only (c3
excluded; c1 and c2 not matched, their FK being NULL). The
per-field AND through two same-target FKs: :post :in (b) with
:crosspost :in (a) → c4, and :post :in (a) with :crosspost :in
(\"Post B\") → c3. The contrast that defines the two row shapes:
the target-keyed (:posts :title :in (b)) returns c1 c2 c3 (A's
title is that uuid; the display compare rides the one :post join)
while the field-keyed (:comments :post :in (b)) returns c4. The
cleanup deletes c4 unconditionally — a FiveAM failure does not
unwind."
  (let* ((a-id (getf *fixture* :post-a))
         (b-id (getf *fixture* :post-b))
         (c4-id (be-insert :comments
                   '(:title "c4" :body "comment on B") "admin")))
    (flet ((rows (filters)
             ;; sorted titles of the comments be-list returns under
             ;; FILTERS
             (u:safe-sort
               (mapcar (lambda (x) (getf x :title))
                 (getf (be-list :comments "admin" :filters filters)
                   :records))
               :predicate #'string<)))
      (unwind-protect
          (progn
            (be-set-field-value :comments c4-id :post b-id "admin")
            (be-set-field-value :comments c4-id :crosspost a-id "admin")
            (is (equal '("c4") (rows `((:comments :post :in (,b-id))))))
            (is (equal '("c1" "c2" "c3" "c4")
                    (rows `((:comments :post :in (,a-id ,b-id))))))
            (is (= 4 (getf (be-list :comments "admin"
                            :filters `((:comments :post :in (,a-id ,b-id))))
                        :total)))
            (is (equal '("c1" "c2" "c3" "c4")
                    (rows `((:comments :post :in ("Post B" ,a-id)))))
              "mixed spellings resolve to the same uuids")
            (is (equal '("c4") (rows `((:comments :post :not-in (,a-id))))))
            (is (equal '("c1" "c2" "c3")
                    (rows `((:comments :post :not-in ("Post B"))))))
            (is (equal '("c3" "c4")
                    (rows `((:comments :crosspost :in ("Post B" ,a-id))))))
            (is (equal '("c4")
                    (rows `((:comments :crosspost :not-in (,b-id))))))
            (is (equal '("c4")
                    (rows `((:comments :post :in (,b-id))
                            (:comments :crosspost :in (,a-id))))))
            (is (equal '("c3")
                    (rows `((:comments :post :in (,a-id))
                            (:comments :crosspost :in ("Post B"))))))
            (is (equal '("c1" "c2" "c3")
                    (rows `((:posts :title :in (,b-id)))))
              "target-keyed: the display compare rides the :post join")
            (is (equal '("c4") (rows `((:comments :post :in (,b-id)))))
              "field-keyed: the storage compare"))
        (be-delete :comments c4-id "admin")))))

(test in-not-in-null-fk
  "SQL's NULL semantics for not-in stay: col not in (…) is not
true for a NULL FK, and no \"or col is null\" translation is
added — the rule :ne with a value already follows. On the bare
seed :crosspost :not-in (b) returns :total 0 (c3 excluded; c1 and
c2 are not matched because their FK is NULL) and renders the
crosspost storage column; :crosspost :not-in (a) returns c3. On
the always-set :post: :post :not-in (b) returns c1 c2 c3, and
:post :not-in (a) returns :total 0."
  (flet ((titles (r)
           ;; the titles of be-list result R, sorted
           (u:safe-sort
             (mapcar (lambda (x) (getf x :title)) (getf r :records))
             :predicate #'string<)))
      (let* ((a-id (getf *fixture* :post-a))
             (b-id (getf *fixture* :post-b))
             (sql (u:tree-get *compiled-model* :comments
                     :views :main :phase-a-base-sql))
             (result (add-where-clause sql
                        `((:comments :crosspost :not-in (,b-id))) "admin"))
             (none-b (be-list :comments "admin"
                        :filters `((:comments :crosspost :not-in (,b-id)))))
             (cross-a (be-list :comments "admin"
                         :filters `((:comments :crosspost :not-in (,a-id)))))
             (post-b (be-list :comments "admin"
                        :filters `((:comments :post :not-in (,b-id)))))
             (none-a (be-list :comments "admin"
                        :filters `((:comments :post :not-in (,a-id))))))
        (is (search "rt_comments.comment_crosspost not in ($1)"
              (car result) :test #'char-equal))
        (is (equal (list b-id) (cdr result)))
        (is (zerop (getf none-b :total))
          "NULL not in (B) is UNKNOWN: the NULL-crosspost rows drop")
        (is-false (getf none-b :records))
        (is (equal '("c3") (titles cross-a)))
        (is (equal '("c1" "c2" "c3") (titles post-b)))
        (is (zerop (getf none-a :total)))
        (is-false (getf none-a :records)))))

(test in-joined-beside-sibling
  "The old silent zero: beside a join-forcing row the display
column resolved — and was compared with resolved uuids: 200 and
zero rows. On phase-a-join-sql, A's title row (a-title is b-id,
A's literal title) beside :post :in (a b) renders
rt_comments.comment_post in ($2, $3) with params (a-title a b)
and returns c1 c2 c3; the same sibling beside :crosspost :in
(\"Post B\") renders the rt_comments.comment_crosspost condition
at $2 and returns c3."
  (flet ((titles (r)
           ;; the titles of be-list result R, sorted
           (u:safe-sort
             (mapcar (lambda (x) (getf x :title)) (getf r :records))
             :predicate #'string<)))
      (let* ((a-id (getf *fixture* :post-a))
             (b-id (getf *fixture* :post-b))
             (a-title b-id) ; A's display title is literally B's uuid
             (sql (u:tree-get *compiled-model* :comments
                     :views :main :phase-a-join-sql))
             (post-filters `((:posts :title :eq ,a-title)
                             (:comments :post :in (,a-id ,b-id))))
             (post-result (add-where-clause sql post-filters "admin"))
             (cross-filters `((:posts :title :eq ,a-title)
                              (:comments :crosspost :in ("Post B"))))
             (cross-result (add-where-clause sql cross-filters "admin")))
        (is (search "rt_comments.comment_post in ($2, $3)"
              (car post-result) :test #'char-equal))
        (is (equal (list a-title a-id b-id) (cdr post-result)))
        (let ((r (be-list :comments "admin" :filters post-filters)))
          (is (= 3 (getf r :total)))
          (is (equal '("c1" "c2" "c3") (titles r))))
        (is (search "rt_comments.comment_crosspost in ($2)"
              (car cross-result) :test #'char-equal))
        (is (equal (list a-title b-id) (cdr cross-result)))
        (let ((r (be-list :comments "admin" :filters cross-filters)))
          (is (= 1 (getf r :total)))
          (is (equal '("c3") (titles r)))))))

(test in-two-fk-fields-and-placeholders
  "Two same-target FKs in one join-free query: :post :in (a) and
:crosspost :in (\"Post B\") render their own storage columns at $1
and $2 with params (a b) — before the change both rows aliased the
one display column rt_posts.post_title, against base SQL that
never mentions rt_posts — and return c3, the one row matching
both. Placeholder alignment across operators: :title :in (\"c3\"),
then :post :in (a b), then :crosspost :fk-eq b render
rt_comments.comment_post in ($2, $3) and
rt_comments.comment_crosspost = $4, params (\"c3\" a b b), and
return c3."
  (flet ((titles (r)
           ;; the titles of be-list result R, sorted
           (u:safe-sort
             (mapcar (lambda (x) (getf x :title)) (getf r :records))
             :predicate #'string<)))
      (let* ((a-id (getf *fixture* :post-a))
             (b-id (getf *fixture* :post-b))
             (sql (u:tree-get *compiled-model* :comments
                     :views :main :phase-a-base-sql))
             (two-filters `((:comments :post :in (,a-id))
                            (:comments :crosspost :in ("Post B"))))
             (two-result (add-where-clause sql two-filters "admin"))
             (mix-filters `((:comments :title :in ("c3"))
                            (:comments :post :in (,a-id ,b-id))
                            (:comments :crosspost :fk-eq ,b-id)))
             (mix-result (add-where-clause sql mix-filters "admin")))
        (is (search "rt_comments.comment_post in ($1)" (car two-result)
              :test #'char-equal))
        (is (search "rt_comments.comment_crosspost in ($2)"
              (car two-result) :test #'char-equal))
        (is (equal (list a-id b-id) (cdr two-result)))
        (let ((r (be-list :comments "admin" :filters two-filters)))
          (is (equal '("c3") (titles r))))
        (is (search "rt_comments.comment_post in ($2, $3)" (car mix-result)
              :test #'char-equal))
        (is (search "rt_comments.comment_crosspost = $4" (car mix-result)
              :test #'char-equal))
        (is (equal (list "c3" a-id b-id b-id) (cdr mix-result)))
        (let ((r (be-list :comments "admin" :filters mix-filters)))
          (is (equal '("c3") (titles r)))))))

(test in-be-id-resolves-record
  "The storage column also resolves in the view SQL be-id uses (the
path of /api/id and of /api/delete by filter): :crosspost :in
(\"Post B\" a) selects exactly c3 — before the change the row
found none and be-id returned nil — and :post :in (a) selects
three, so be-id signals its many-match error rather than picking
a row."
  (let ((a-id (getf *fixture* :post-a)))
    (is (equal (getf *fixture* :c3)
             (be-id :comments
               `((:comments :crosspost :in ("Post B" ,a-id)))
               "admin")))
    (handler-case
        (progn
          (be-id :comments `((:comments :post :in (,a-id))) "admin")
          (fail "be-id over three matching comments must signal"))
      ;; validation-error is a simple-error too: name it first, so
      ;; the clause below is reached only by the many-match error
      (validation-error (e)
        (fail "be-id rejected the row instead of matching many: ~a" e))
      (simple-error (e)
        (is (search "More than one match" (format nil "~a" e))
          "the many-match error, not another one: ~a" e)))))

(test in-unknown-value-contracts
  "An unknown non-UUID display name anywhere in the list rejects
the whole row — validation-error through be-list for :post :in,
for :crosspost :not-in, and for the mixed row with a good uuid
beside it (rest-list maps it to the 400); one handler-case asserts
the message. An unknown well-formed uuid is not looked up: alone
it matches zero without signalling, and beside a known one it
keeps the known one's rows."
  (let ((a-id (getf *fixture* :post-a))
        (unknown "00000000-0000-0000-0000-000000000000"))
    (signals validation-error
      (be-list :comments "admin"
        :filters '((:comments :post :in ("No Such Post")))))
    (signals validation-error
      (be-list :comments "admin"
        :filters '((:comments :crosspost :not-in ("No Such Post")))))
    (signals validation-error
      (be-list :comments "admin"
        :filters `((:comments :post :in (,a-id "No Such Post")))))
    (handler-case
        (progn
          (be-list :comments "admin"
            :filters '((:comments :post :in ("No Such Post"))))
          (fail "an unknown display name must signal"))
      (validation-error (e)
        (is (search "Unknown value for reference field"
              (format nil "~a" e)))))
    (let ((r (be-list :comments "admin"
                :filters `((:comments :post :in (,unknown))))))
      (is (zerop (getf r :total)))
      (is-false (getf r :records)))
    (let* ((r (be-list :comments "admin"
                 :filters `((:comments :post :in (,unknown ,a-id)))))
           (titles (u:safe-sort
                     (mapcar (lambda (x) (getf x :title))
                       (getf r :records))
                     :predicate #'string<)))
      (is (= 3 (getf r :total)))
      (is (equal '("c1" "c2" "c3") titles)))))

(test in-validation-rejections
  "The validator is unchanged and opens no null arm for the list
operators: a uuid beside a display name is accepted; an empty
list, a nil element, :null, and — the pinned limit — a uuid string
on the boolean-declared :flag each signal validation-error.
filter-value-type-p checks every element against the field's
declared display type, so the list operators, like :eq / :ne,
take a uuid only on a text-declared reference field."
  (let ((a-id (getf *fixture* :post-a)))
    (is (null (valid-filter `(:comments :post :in (,a-id "Post B")))))
    (signals validation-error
      (valid-filter '(:comments :post :in ())))
    (signals validation-error
      (valid-filter '(:comments :post :in (nil "Post B"))))
    (signals validation-error
      (valid-filter '(:comments :post :in (:null))))
    (signals validation-error
      (valid-filter `(:comments :flag :in (,a-id))))))

(test in-guest-rbac-composition
  "RBAC composition: guest (the public role on c1's and c3's
resources) sees exactly c1 and c3 under :post :in (a-uuid), with
:total 2, while the admin control still returns all three — the
storage predicate composes with base-be-list's readable-id filter,
not just admin-visible rows. No fixture or seed-data change;
unwind-protect restores."
  (let* ((a-id (getf *fixture* :post-a))
         (c1 (getf *fixture* :c1))
         (c3 (getf *fixture* :c3)))
    (a:add-resource-role *rbac* (id-to-resource-name c1) "public")
    (a:add-resource-role *rbac* (id-to-resource-name c3) "public")
    (unwind-protect
        (progn
          (let* ((r (be-list :comments "guest"
                       :filters `((:comments :post :in (,a-id)))))
                 (titles (u:safe-sort
                           (mapcar (lambda (x) (getf x :title))
                             (getf r :records))
                           :predicate #'string<)))
            (is (= 2 (getf r :total)))
            (is (equal '("c1" "c3") titles)))
          (is (= 3 (getf (be-list :comments "admin"
                            :filters `((:comments :post :in (,a-id))))
                     :total))))
      (a:remove-resource-role *rbac* (id-to-resource-name c1) "public")
      (a:remove-resource-role *rbac* (id-to-resource-name c3)
        "public"))))

(test in-parse-filters-and-target-keyed-control
  "The wire parser needs no edit: the field-keyed row round-trips
as the 4-tuple. The control that the chip row is untouched: the
target-keyed (:posts :title :in (a-title)) returns c1 c2 c3 and
pulls the join (filters-require-join-p true; nil for the
field-keyed row), and its unknown name matches zero without
signalling — the picker's emission keeps its own contract
(reference-chip-unknown-value-matches-zero)."
  (let ((a-id (getf *fixture* :post-a))
        (a-title (getf *fixture* :post-b)))
    (is (equal '((:comments :post :in ("Post B")))
             (parse-filters
               "[[\"comments\",\"post\",\"in\",[\"Post B\"]]]")))
    (is-true (filters-require-join-p :comments
                `((:posts :title :in (,a-title)))))
    (is-false (filters-require-join-p :comments
                `((:comments :post :in (,a-id)))))
    (let* ((r (be-list :comments "admin"
                 :filters `((:posts :title :in (,a-title)))))
           (titles (u:safe-sort
                     (mapcar (lambda (x) (getf x :title))
                       (getf r :records))
                     :predicate #'string<)))
      (is (= 3 (getf r :total)))
      (is (equal '("c1" "c2" "c3") titles)))
    (let ((r (be-list :comments "admin"
                :filters '((:posts :title :in ("nobody"))))))
      (is (zerop (getf r :total)))
      (is-false (getf r :records)))))

;;; --- Guards and rejections ---

(test fk-eq-cross-type-rejected
  "A tuple naming another type while listing :posts is rejected by
valid-filters' :type-key guard with the message naming both types
(rejection precedes SQL selection)."
  (let ((a-id (getf *fixture* :post-a)))
    (signals validation-error
      (valid-filters `((:comments :post :fk-eq ,a-id))
        :type-key :posts))
    (handler-case
      (progn
        (be-list :posts "admin"
          :filters `((:comments :post :fk-eq ,a-id)))
        (fail "be-list :posts with cross-type :fk-eq must reject"))
      (validation-error (e)
        (is (re:scan "field-scoped to the listed type"
              (format nil "~a" e)))))))

(test fk-eq-valid-filter-rejections
  "valid-filter rejects: non-FK field (:body), nil / :null /
title-string values, the M2M :tags field, the injected :id, and the
target-keyed chip spelling (identity columns are not FK fields)."
  (let ((a-id (getf *fixture* :post-a)))
    (signals validation-error
      (valid-filter `(:comments :body :fk-eq ,a-id)))
    (signals validation-error
      (valid-filter '(:comments :post :fk-eq nil)))
    (signals validation-error
      (valid-filter '(:comments :post :fk-eq :null)))
    (signals validation-error
      (valid-filter '(:comments :post :fk-eq "Post B")))
    (signals validation-error
      (valid-filter `(:comments :tags :fk-eq ,a-id)))
    (signals validation-error
      (valid-filter `(:comments :id :fk-eq ,a-id)))
    (signals validation-error
      (valid-filter `(:posts :title :fk-eq ,a-id)))))

(test fk-eq-filter-p-shape-split
  "filter-p accepts a title string and a uuid string on the
text-declared :post AND on the boolean-declared :flag (the
string-shaped arm — shape only, uuid-p semantics in valid-filter),
so nobody later tightens the predicate either way."
  (let ((a-id (getf *fixture* :post-a)))
    (is-true (filter-p `(:comments :post :fk-eq "Post B")))
    (is-true (filter-p `(:comments :post :fk-eq ,a-id)))
    (is-true (filter-p `(:comments :flag :fk-eq "Post B")))
    (is-true (filter-p `(:comments :flag :fk-eq ,a-id)))
    ;; non-strings still fail the shape check
    (is-false (filter-p `(:comments :post :fk-eq :null)))
    (is-false (filter-p `(:comments :post :fk-eq nil)))))

(test fk-eq-parse-operator
  "The REST parser accepts the token with no rest.lisp edit."
  (is (eq :fk-eq (parse-operator "fk-eq"))))

(test fk-eq-operator-sql-inert
  "operator-sql answers the inert token (never spliced as SQL by
add-where-clause — its fk-eq arm builds the condition itself)."
  (is (equal "fk-eq" (operator-sql :fk-eq)))
  (is-true (operator-key-p :fk-eq)))
