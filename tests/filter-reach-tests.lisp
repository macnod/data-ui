(in-package :data-ui)

(def-suite filter-reach-suite
  :description "Filter reachability: a cross-type filter row naming a
type outside the listed type's :main view :tables is a validation
error naming the spelling that stands in for it — never the 42P01 the
join SQL raised")

(in-suite filter-reach-suite)

(defun seed-filter-reach-fixture ()
  "Seed the filter-reach-test fixture. Two gammas and two voids; two
betas (B1 -> G1, B2 -> G2); three alphas: A1 on stage B1 with blank
V1, A2 on B2 with blank V2, and A3 on B1 with no :blank (the nullable
FK). :lonely stays empty on purpose — its empty readable set is what
empty-readable-set-flip asserts. Returns the id plist bound to
*fixture*."
  (let* ((g1 (be-insert :gamma '(:name "G1") "admin"))
         (g2 (be-insert :gamma '(:name "G2") "admin"))
         (v1 (be-insert :voids '(:name "V1") "admin"))
         (v2 (be-insert :voids '(:name "V2") "admin"))
         (b1 (be-insert :beta '(:name "B1" :far "G1") "admin"))
         (b2 (be-insert :beta '(:name "B2" :far "G2") "admin"))
         (a1 (be-insert :alpha
                 '(:name "A1" :stage "B1" :blank "V1") "admin"))
         (a2 (be-insert :alpha
                 '(:name "A2" :stage "B2" :blank "V2") "admin"))
         (a3 (be-insert :alpha '(:name "A3" :stage "B1") "admin")))
    (list :g1 g1 :g2 g2 :v1 v1 :v2 v2 :b1 b1 :b2 b2
      :a1 a1 :a2 a2 :a3 a3)))

(defun filter-reach-rejection (fn)
  "Calls FN, which must signal a VALIDATION-ERROR, and returns that
error's message. A normal return fails the running test; any other
error propagates."
  (handler-case
      (prog1 nil
        (funcall fn)
        (fail "expected a validation error, got a normal return"))
    (validation-error (e) (format nil "~a" e))))

(defun filter-reach-names (result)
  "The :name of each record of a be-list RESULT, sorted."
  (u:safe-sort
    (mapcar (lambda (x) (getf x :name)) (getf result :records))
    :predicate #'string<))

;;; --- valid-filters: the rejection and its message ---

(test cross-type-unjoined-rejected
  "(:gamma :name ...) on an :alpha list is rejected: :gamma is outside
:alpha's view tables (:alpha :beta) — a reference of a reference
(:beta :far), the backlog's notes -> items.status -> states. The
message names both types and the supported spelling through :beta's
reference field to :gamma."
  (is-false (filter-tuple-type-joinable :alpha :gamma)
    "the precondition: :gamma is unjoined from :alpha")
  (signals validation-error
    (valid-filters '((:gamma :name :eq "G1")) :type-key :alpha))
  (let ((message (filter-reach-rejection
                   (lambda ()
                     (valid-filters '((:gamma :name :eq "G1"))
                       :type-key :alpha)))))
    (is (search ":GAMMA" message :test #'char-equal))
    (is (search ":ALPHA" message :test #'char-equal))
    (is (search "(:BETA :FAR" message :test #'char-equal))))

(test cross-type-unjoined-no-hop
  "(:lonely :name ...) on an :alpha list is rejected with no spelling
to name: no table of :alpha's view references :lonely. The message
says the filter cannot be expressed."
  (let ((message (filter-reach-rejection
                   (lambda ()
                     (valid-filters '((:lonely :name :eq "x"))
                       :type-key :alpha)))))
    (is (search ":LONELY" message :test #'char-equal))
    (is (search "cannot be expressed" message :test #'char-equal))
    (is-false (search "instead" message :test #'char-equal))
    (is-false (search "..." message :test #'char-equal))))

(test joinable-cross-type-accepted
  "(:beta ...) on an :alpha list passes: :beta is in :alpha's view
tables — the joined hop itself."
  (is-true (filter-tuple-type-joinable :alpha :beta))
  (is-false (valid-filters '((:beta :name :eq "B1")) :type-key :alpha))
  (is-false (valid-filters '((:beta :far :eq "G1")) :type-key :alpha)))

(test same-type-accepted
  "A same-type row is never rejected: the listed type is in its own
view tables by construction — on an ordinary column, on a joined
reference, and on a reference the view does not list."
  (is-true (filter-tuple-type-joinable :alpha :alpha))
  (is-false (valid-filters '((:alpha :name :eq "A1")) :type-key :alpha))
  (is-false (valid-filters `((:alpha :stage :eq ,(getf *fixture* :b1)))
              :type-key :alpha))
  (is-false (valid-filters '((:alpha :blank :eq "V1")) :type-key :alpha)))

(test same-type-hop-named
  "(:voids :name ...) on an :alpha list is rejected — :voids is in no
view — and the message names the listed type as the hop: (:alpha
:blank ...), the same-type spelling add-where-clause's storage arm
already applies (the same-type :eq repair). The named spelling works,
not only in the message: (:alpha :blank :eq \"V1\") returns A1 alone."
  (let ((message (filter-reach-rejection
                   (lambda ()
                     (valid-filters '((:voids :name :eq "V1"))
                       :type-key :alpha)))))
    (is (search "(:ALPHA :BLANK" message :test #'char-equal)))
  (let ((r (be-list :alpha "admin"
              :filters '((:alpha :blank :eq "V1")))))
    (is (= 1 (getf r :total)))
    (is (equal '("A1") (filter-reach-names r)))))

(test fk-eq-message-preserved
  "A cross-type :fk-eq row keeps its own message — the :fk-eq arm fires
first — including when the row's type is also unjoined: :alpha is
outside :beta's view tables (:beta)."
  (let ((b-id (getf *fixture* :b1)))
    (is-false (filter-tuple-type-joinable :beta :alpha)
      "the precondition: :alpha is unjoined from :beta")
    (let ((message (filter-reach-rejection
                     (lambda ()
                       (valid-filters `((:alpha :stage :fk-eq ,b-id))
                         :type-key :beta)))))
      (is (search "field-scoped to the listed type" message))
      (is-false (search "does not join" message)))
    (handler-case
        (progn
          (be-list :beta "admin"
            :filters `((:alpha :stage :fk-eq ,b-id)))
          (fail "be-list :beta with cross-type :fk-eq must reject"))
      (validation-error (e)
        (is (re:scan "field-scoped to the listed type"
              (format nil "~a" e)))))))

;;; --- the public reads ---

(test be-list-and-be-id-400
  "Through be-list and be-id alike, the unjoined row signals
validation-error — the REST layer's 400 — where both used to raise the
database's 42P01 (missing FROM-clause entry; the production analogue,
verified in the item's image, is a users listing with a :permissions
row); the joinable-hop row returns the matching records."
  (signals validation-error
    (be-list :alpha "admin" :filters '((:gamma :name :eq "G1"))))
  (signals validation-error
    (be-list :alpha "admin" :filters '((:gamma :name :in ("G1" "G2")))))
  (signals validation-error
    (be-id :alpha '((:gamma :name :eq "G1")) "admin"))
  (let ((message (filter-reach-rejection
                   (lambda ()
                     (be-list :alpha "admin"
                       :filters '((:gamma :name :eq "G1")))))))
    (is (search "(:BETA :FAR" message :test #'char-equal)))
  ;; the joinable hop, by its own name
  (let ((r (be-list :alpha "admin" :filters '((:beta :name :eq "B2")))))
    (is (= 1 (getf r :total)))
    (is (equal '("A2") (filter-reach-names r))))
  ;; the spelling the message names: :beta's reference to :gamma
  (let ((r (be-list :alpha "admin" :filters '((:beta :far :eq "G1")))))
    (is (= 2 (getf r :total)))
    (is (equal '("A1" "A3") (filter-reach-names r))))
  (is (equal (getf *fixture* :a2)
           (be-id :alpha '((:beta :name :eq "B2")) "admin"))))

(test empty-readable-set-flip
  "The stated flip: validation precedes the readable-set short-circuit
(be-list validates first; base-be-list returns without a query when the
viewer can read no row), so on the empty :lonely table this call used
to pass validation and answer total 0. The unjoined row is a
validation error now."
  ;; the precondition that made the old answer possible: the list
  ;; itself reads fine and is empty
  (let ((r (be-list :lonely "admin")))
    (is (= 0 (getf r :total)))
    (is-false (getf r :records)))
  (signals validation-error
    (be-list :lonely "admin" :filters '((:alpha :name :eq "A1")))))
