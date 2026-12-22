(in-package :data-ui)

(def-suite hydration-fanout)
(def-suite hydration-captions)
(def-suite hydration-modelbank)
(in-suite hydration-fanout)

(defun assert-hydration-records (expected actual)
  (is (equal (mapcar (lambda (r) (getf r :id)) expected)
        (mapcar (lambda (r) (getf r :id)) actual)))
  (loop for old in expected for new in actual do
    (is (equal (u:plist-keys old) (u:plist-keys new)))
    (loop for (key value) on old by #'cddr for now = (getf new key) do
      (if (member key '(:tags :assignees :gallery :gallery-captions :images))
        (progn
          (is (= (length value) (length now)))
          (is-false (set-exclusive-or value now :test #'equal))
          (unless (equal value now) (format t "~&Order changed: ~s~%" key)))
        (is (equal value now))))))

(defun assert-hydration-parity (type user form)
  (let* ((page (be-list type user :form form :limit 20))
         (old (let ((*hydration-mode* :legacy))
                (be-list type user :form form :limit 20)))
         (records (getf page :records))
         (ids (loop for row in records collect (getf row :id)))
         (keys (form-field-keys type form)))
    (is-true ids)
    (is (equal (getf old :total) (getf page :total)))
    (assert-hydration-records (getf old :records) records)
    (flet ((page-rows (mode)
             (let ((*hydration-mode* mode))
               (getf (phase-b-hydrate type (reverse ids) user :form form
                       :field-keys keys) :records))))
      (assert-hydration-records (page-rows :legacy) (page-rows :segments)))
    (when ids
      (dolist (reader (list #'rec #'be-rec))
        (flet ((read-one (mode)
                 (let ((*hydration-mode* mode))
                   (getf (funcall reader (car ids) user :form form
                           :type-key type) :record))))
          (assert-hydration-records (list (read-one :legacy))
            (list (read-one :segments))))))))

(defun assert-hydration-joins ()
  (loop for (type def) on *compiled-model* by #'cddr
    for view = (u:tree-get def :views :main)
    for plan = (getf view :hydrate-plan)
    when plan do
      (is-false (getf plan :reason) "Unresolved ~s: ~s" type (getf plan :reason))
      (is (equal (loop for edge in (getf plan :edges) collect (getf edge :join))
            (loop for line in (u:split-n-trim (getf view :sql)
                                :on-regex (string #\Newline))
              when (search "left join" line) collect (u:trim line))))))

(defun hydration-counts (ids keys &optional (mode :segments))
  (let* ((*hydration-mode* mode) (h (hydrate :items ids keys)))
    (is (eq mode (hydration-mode h)))
    (loop for stat in (hydration-stats h) collect (getf stat :rows))))

(defun assert-id-paths (id tag)
  (flet ((joined (type filters)
           (search "left join" (car (id-lookup-query type filters "admin")))))
    (is-false (joined :items id))
    (is-false (joined :tags '((:tags :name :eq "red"))))
    (is (equal tag (be-value-id :tags :name "red" "admin")))
    (is (equal id (be-id :items id "admin")))
    (is-false (filters-require-join-p :items '((:items :tags :in ("red")))))
    (dolist (filters `(((:items :tags :in ("red")))
                       ((:items :tags :eq ("red")))
                       ((:items :tags :not-in ("missing")))
                       ((:tags :name :in ("red")))
                       ((:items :id :eq ,id) (:items :tags :in ("red")))))
      (is-true (joined :items filters))
      (is (equal id (be-id :items filters "admin"))))
    (is-false (be-id :items '((:items :tags :in ("missing"))) "admin"))
    (let ((other (be-insert :items '(:name "other" :tags ("red"))
                   "admin" :roles '("admin"))))
      (unwind-protect
        (progn
          (is-false (be-id :items other "guest"))
          (is-false (rec other "guest" :type-key :items))
          (is (equal "More than one match."
                (handler-case (be-id :items '((:items :tags :in ("red"))) "admin")
                  (error (e) (princ-to-string e))))))
        (be-delete :items other "admin")))))

(test record-uuid-case
  (let* ((name "Case-sensitive name")
         (id (be-insert :items (list :name name) "admin" :roles '("public"))))
    (unwind-protect
        (dolist (key (list id (string-upcase id)
                       (string-upcase id :end (floor (length id) 2))))
          (let ((row (getf (be-rec key "guest" :type-key :items
                             :form :view-form) :record)))
            (is (equal id (getf row :id)))
            (is (equal name (getf row :name))))
          (is (equal name (be-val key :name "guest" :type-key :items)))
          ;; Direct callers of rec also consume the projected rows.
          (is-true (nth-value 1 (rec key "guest" :type-key :items))))
      (be-delete :items id "admin"))))

(test projected-batches
  (assert-hydration-joins)
  (let ((created nil) (keys (form-field-keys :items :list-form)))
    (labels ((add (type data)
               (let ((id (be-insert type data "admin" :roles '("public"))))
                 (push (cons type id) created) id))
             (photo (name user caption)
               (add :photos (list :name name :item "root" :user user
                              :caption caption :score 2))))
      (unwind-protect
        (let* ((group (add :groups '(:name "one")))
               (tags (loop for name in '("red" "blue" "green")
                       collect (add :tags (list :name name))))
               (id (add :items '(:name "root" :group "one" :active :true
                                 :assignees ("admin" "guest")
                                 :tags ("red" "blue" "green"))))
               (ids (cons id (loop for n below 19 collect
                               (add :items (list :name (format nil "empty~d" n)))))))
          (photo "a" "admin" "A") (photo "b" "guest" "B")
          (photo "c" nil " ") (photo "c" nil nil)
          (assert-id-paths id (car tags))
          (is (equal '(1 3 2 4) (hydration-counts (list id) keys)))
          (is (equal '(24) (hydration-counts (list id) keys :legacy)))
          (is (equal '(20 22 21 23) (hydration-counts ids keys)))
          (is-false (hydration-counts nil keys))
          (is (equal '(1 3) (hydration-counts (list id) '(:id :tags))))
          (is (equal '(1 2) (loop for stat in (hydration-stats
                                               (hydrate :items ids '(:id :tags)))
                              collect (getf stat :width))))
          (dolist (key '(:copies :names :points :mean))
            (let* ((fields (list :id key)) (h (hydrate :items (list id) fields)))
              (is (eq :multiplicity (hydration-reason h)))
              (is (equal (ecase key (:copies 24) (:names 24) (:points 48) (:mean 2.0))
                    (let ((v (getf (car (hydration-values :items fields h "admin")) key)))
                      (if (listp v) (length v) v))))))
          (dolist (user '("admin" "guest"))
            (dolist (form '(:list-form :view-form :update-form))
              (assert-hydration-parity :items user form))
            (let ((row (getf (be-rec id user :form :list-form) :record)))
              (is (equal group (getf row :group-id)))
              (is (eq :true (getf row :active)))
              (is (stringp (getf row :created-at)))
              (is (equal (if (equal user "admin") "a" "b") (getf row :mine)))
              (is (= 2 (length (getf row :gallery-captions))))))
          (let ((empty (getf (be-rec (second ids) "admin" :form :view-form) :record)))
            (is-false (member :group-id empty))
            (is-false (member :gallery-captions empty)))
          (dotimes (n 4) (photo (format nil "more~d" n) nil nil))
          (is (equal '(1 3 2 8) (hydration-counts (list id) keys))))
        (loop for (type . id) in created do (be-delete type id "admin"))))))

(test nested-many-preflight
  (let ((plan '(:root :a :edges ((:many t :child :b) (:many t :child :c))
                :columns (:id (:segment :a) :parent (:segment :b :path (:b))
                          :leaf (:segment :c :path (:c :b))))))
    (is (eq :multiplicity (hydration-read-problem plan '(:count :parent))))
    (is-false (hydration-read-problem plan '(:list :leaf)))
    (is (eq :cross-segment (hydration-read-problem plan '(:first :leaf :parent))))))

(in-suite hydration-captions)
(test caption-parity
  (assert-hydration-joins)
  (assert-hydration-parity :albums "guest" :view-form))

(in-suite hydration-modelbank)
(test modelbank-parity
  (assert-hydration-joins)
  (let ((id (be-insert :models '(:name "parity" :description "test"
                                 :model "code" :rating 3) "admin")))
    (unwind-protect (assert-hydration-parity :models "admin" :list-form)
      (be-delete :models id "admin"))))
