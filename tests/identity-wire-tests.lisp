(in-package :data-ui)

(def-suite identity-wire-suite
  :description "The :identity field key rides the form-field wire as a JSON boolean")

(in-suite identity-wire-suite)

;;; --- Helpers ---

(defun iw-compile ()
  "Compile a minimal model with one type :iw-thing whose :title
field declares :identity t and :done does not. Returns the whole
compiled model plist (type-key to type-def) — the shape
*compiled-model* holds and fe-fields looks type keys up in (the
th-al-compile precedent). compile-model runs no SQL (the
form-fields precedent), so this suite needs no database."
  (compile-model
    `(:iw-thing
       (:table t
         :create :auto :update :auto :delete :auto
         :type-roles ("iw-user")
         :views (:main (:tables (:iw-thing)))
         :fields
         (:title
           (:type :text
             :ui (:label "Title" :widget :textbox)
             :identity t
             :source (:view :main :column :title :agg :first)
             :column t)
          :done
           (:type :boolean
             :ui (:label "Done" :widget :checkbox)
             :source (:view :main :column :done :agg :first)
             :column t))
         :list-form (:fields (:title :done))
         :add-form (:fields (:title :done))
         :update-form (:fields (:title :done))))))

(defun iw-count (s sub)
  "Count non-overlapping occurrences of SUB in S."
  (loop with pos = 0
        with count = 0
        for j = (search sub s :start2 pos)
        while j
        do (incf count)
           (setf pos (1+ j))
        finally (return count)))

;;; --- Tests ---

(test identity-wire-key-always-present
  "Every field entry of every form carries the :identity key —
t where the field declares it, present-and-nil elsewhere, like
:not-null. The key never goes missing: the frontend's row-naming
ladder (web/src/rowLabel.ts) relies on every entry answering."
  (let* ((m (iw-compile))
         (*compiled-model* m)
         (fe (fe-fields :iw-thing "admin")))
    (dolist (form '(:list-form :add-form :update-form))
      (let ((fields (getf fe form)))
        (is-true (member :identity (u:plist-keys (getf fields :title)))
                 "~a :title entry carries the :identity key" form)
        (is-true (member :identity (u:plist-keys (getf fields :done)))
                 "~a :done entry carries the :identity key" form)
        (is (eq t (getf (getf fields :title) :identity))
            "~a :title is t (declared :identity t)" form)
        (is (null (getf (getf fields :done) :identity))
            "~a :done is nil (no declaration)" form)))))

(test identity-wire-registered-boolean-key
  ":identity is a registered JSON boolean key, so both of its
values serialize as booleans through plist-to-json's registry
branch — t as true, nil as false — never as [] (the nil trap the
registry exists for)."
  (is-true (json-boolean-key-p :identity))
  (is-true (search "\"identity\":true" (plist-to-json '(:identity t)))
           "t serializes as true")
  (is-true (search "\"identity\":false" (plist-to-json '(:identity nil)))
           "nil serializes as false"))

(test identity-wire-list-form-json
  "The serialized list-form carries the flag on every field
entry: exactly one \"identity\":true (the declaring field) and
exactly one \"identity\":false (the other) — the counts match the
field count, so no entry is missing the key."
  (let* ((m (iw-compile))
         (*compiled-model* m)
         (fe (fe-fields :iw-thing "admin"))
         (json (plist-to-json (getf fe :list-form))))
    (is (= 1 (iw-count json "\"identity\":true"))
        "exactly one field answers true")
    (is (= 1 (iw-count json "\"identity\":false"))
        "exactly one field answers false")))