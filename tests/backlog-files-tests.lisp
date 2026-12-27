(in-package :data-ui)

(def-suite backlog-files-suite
  :description "Backlog file attachments (models/test/backlog-files-test.lisp):
fs-backed :files leaf beside the :item-files M2M joiner, captioned :image-list
on :items alongside sibling :tags, item edit preserving joiner rows, guest
metadata/bytes boundary, and valid-file-meta folder/user role checks.")

(in-suite backlog-files-suite)

(defparameter *bf-origin* "http://backlog-files.test")

(defparameter *bf-team-roles* '("backlog-agents" "contributors"))
(defparameter *bf-public-roles* '("backlog-agents" "contributors" "public"))

(defun bf-test-image-path (&optional (name "image-1-1.png"))
  "Return the path to one of the repo's PNG test fixtures."
  (u:join-paths *package-root* "tests" "images" name))

(defun bf-ve-message (thunk)
  "Call THUNK, expect a validation-error, and return its rendered message."
  (handler-case
      (progn
        (funcall thunk)
        (fail "Expected a validation-error"))
    (validation-error (e) (princ-to-string e))))

(defun bf-seed-folders ()
  "Seed /attachments/ and /public/ using the production sequence: root / is
left as add-root-fs-resources birthed it (no public); /attachments/ inserts
plainly; /public/ inserts plainly and takes public by a be-update with the
path unchanged."
  (be-insert :directories '(:name "/attachments/") "admin"
    :roles *bf-team-roles*)
  (let ((pub-id (be-insert :directories '(:name "/public/") "admin"
                  :roles *bf-team-roles*)))
    (be-update :directories pub-id '(:name "/public/") "admin"
      :roles *bf-public-roles*)))

(defun bf-cleanup-folders ()
  "Delete /attachments/ and /public/ (recursive: rows, resources, and bytes)
if present."
  (dolist (path '("/attachments/" "/public/"))
    (let ((id (be-id :directories `((:directories :name :eq ,path)) "admin")))
      (when id
        (be-delete :directories id "admin")))))

(defmacro with-bf-folders (&body body)
  "Run BODY with /attachments/ and /public/ seeded and cleaned up afterward."
  `(progn
     (bf-seed-folders)
     (unwind-protect
         (progn ,@body)
       (bf-cleanup-folders))))

(defun bf-upload-file (logical-path &key caption description items
                                         (user "admin")
                                         (roles *bf-team-roles*)
                                         (roles-supplied-p t)
                                         (image "image-1-1.png"))
  "Simulate an upload + insert of a :files row using real PNG bytes from
tests/images/. Returns the inserted row UUID."
  (let* ((token (th-make-file :files logical-path
                  :source-file (bf-test-image-path image)))
         (data (append `(:name ,logical-path)
                 (when caption `(:caption ,caption))
                 (when description `(:description ,description))
                 (when items `(:items ,items)))))
    (if roles-supplied-p
      (be-insert :files data user :roles roles :file-token token)
      (be-insert :files data user :file-token token))))

(defun bf-delete-if-present (type-key id)
  "Delete TYPE-KEY record ID as admin when ID is non-nil."
  (when id
    (ignore-errors (be-delete type-key id "admin"))))

(defun bf-route (method path)
  "Call public-route and return (status headers body kind) as a list."
  (multiple-value-list
    (public-route method path :origin *bf-origin*)))

(defun bf-sorted (strings)
  "Return a sorted fresh copy of STRINGS for order-independent comparison."
  (sort (copy-list strings) #'string<))

(test bf-model-compiles-and-structure
  "Fixture compiles with the backlog attachments shape: :directories behind
Admin, :files as a Home tab with :widget :image on its :path t :name field,
captioned :image-list on :items via :item-files, and root / born without
public."
  (is-true (u:tree-get *compiled-model* :items))
  (is-true (u:tree-get *compiled-model* :files))
  (is-true (u:tree-get *compiled-model* :directories))
  (is-true (u:tree-get *compiled-model* :item-files))
  (is (eq :system (u:tree-get *compiled-model* :directories :category)))
  (is (eq :user (u:tree-get *compiled-model* :files :category)))
  (let ((name-ui (u:tree-get *compiled-model* :files :fields :name :ui)))
    (is-true (u:tree-get *compiled-model* :files :fields :name :path))
    (is (eq :image (getf name-ui :widget)))
    (is (eq :directories (getf name-ui :directory-type)))
    (is (eq :caption (getf name-ui :caption))))
  (let ((files-field (u:tree-get *compiled-model* :items :fields :files)))
    (is (eq :image-list (u:tree-get files-field :ui :widget)))
    (is (eq :caption (u:tree-get files-field :ui :caption)))
    (is-true (u:tree-get files-field :ui :read-only))
    (is (eq :item-files (getf files-field :join-table)))
    (is (eq :distinct (u:tree-get files-field :source :agg))))
  (let* ((root-rn (find-resource-name :directories
                    '((:directories :name :eq "/"))))
         (root-roles (a:list-resource-role-names *rbac* root-rn)))
    (is-true root-rn)
    (is-true (member "backlog-agents" root-roles :test #'equal))
    (is-true (member "contributors" root-roles :test #'equal))
    (is-false (member "public" root-roles :test #'equal))))

(test bf-m2m-upload-attach-and-captions
  "Fs-backed :files leaf beside :item-files: three files across two items
(one file shared by both items, one item carrying two files) read back from
both ends, and the item record carries :files-captions."
  (with-bf-folders
    (let (item-a item-b file-shared file-second file-other)
      (unwind-protect
          (progn
            (setf item-a (be-insert :items '(:title "Item A") "admin"
                           :roles *bf-public-roles*))
            (setf item-b (be-insert :items '(:title "Item B") "admin"
                           :roles *bf-public-roles*))
            (setf file-shared
              (bf-upload-file "/attachments/shared.png"
                :caption "Shared diagram"
                :description "Used on both items."
                :items '("Item A" "Item B")
                :image "image-1-1.png"))
            (setf file-second
              (bf-upload-file "/attachments/second.png"
                :caption "Second shot"
                :items '("Item A")
                :image "image-1-2.png"))
            (setf file-other
              (bf-upload-file "/attachments/other.png"
                :caption "Only B"
                :items '("Item B")
                :image "image-1-3.png"))
            (let* ((rec-a (getf (be-rec item-a "admin"
                                  :form :view-form :type-key :items)
                            :record))
                   (rec-b (getf (be-rec item-b "admin"
                                  :form :view-form :type-key :items)
                            :record))
                   (rec-shared (getf (be-rec file-shared "admin"
                                       :form :view-form :type-key :files)
                                 :record))
                   (caps-a (getf rec-a :files-captions)))
              (is (equal '("/attachments/second.png"
                           "/attachments/shared.png")
                    (bf-sorted (getf rec-a :files))))
              (is (equal '("/attachments/other.png"
                           "/attachments/shared.png")
                    (bf-sorted (getf rec-b :files))))
              (is (equal '("Item A" "Item B")
                    (bf-sorted (getf rec-shared :items))))
              (is (= 2 (length caps-a)))
              (is (equal "Shared diagram"
                    (getf (find "/attachments/shared.png" caps-a
                            :key (lambda (p) (getf p :name))
                            :test #'equal)
                      :caption)))
              (is (equal "Second shot"
                    (getf (find "/attachments/second.png" caps-a
                            :key (lambda (p) (getf p :name))
                            :test #'equal)
                      :caption)))))
        (bf-delete-if-present :files file-shared)
        (bf-delete-if-present :files file-second)
        (bf-delete-if-present :files file-other)
        (bf-delete-if-present :items item-a)
        (bf-delete-if-present :items item-b)))))

(test bf-item-edit-preserves-attachments
  "Updating an item without a :files key leaves its :item-files joiner rows
untouched on both ends."
  (with-bf-folders
    (let (item-id file-id)
      (unwind-protect
          (progn
            (setf item-id (be-insert :items
                            '(:title "Edit Preserve Item"
                              :description "Before edit")
                            "admin" :roles *bf-public-roles*))
            (setf file-id (bf-upload-file "/attachments/keep.png"
                            :caption "Keep me"
                            :items '("Edit Preserve Item")))
            (be-update :items item-id
              '(:description "After edit") "admin")
            (let ((item-rec (getf (be-rec item-id "admin"
                                    :form :view-form :type-key :items)
                              :record))
                  (file-rec (getf (be-rec file-id "admin"
                                    :form :view-form :type-key :files)
                              :record)))
              (is (equal "After edit" (getf item-rec :description)))
              (is (equal '("/attachments/keep.png")
                    (getf item-rec :files)))
              (is (equal '("Edit Preserve Item")
                    (getf file-rec :items)))))
        (bf-delete-if-present :files file-id)
        (bf-delete-if-present :items item-id)))))

(test bf-gallery-fanout-deduplicated
  "Two one-to-many arms on :items (:files and :tags, two rows each) yield
duplicate-free :files, :files-captions, and :tags."
  (with-bf-folders
    (let (tag-1 tag-2 item-id file-1 file-2)
      (unwind-protect
          (progn
            (setf tag-1 (be-insert :tags '(:name "alpha") "admin"
                          :roles *bf-public-roles*))
            (setf tag-2 (be-insert :tags '(:name "beta") "admin"
                          :roles *bf-public-roles*))
            (setf item-id (be-insert :items
                            '(:title "Fanout Item" :tags ("alpha" "beta"))
                            "admin" :roles *bf-public-roles*))
            (setf file-1 (bf-upload-file "/attachments/f1.png"
                           :caption "First cap"
                           :items '("Fanout Item")
                           :image "image-1-1.png"))
            (setf file-2 (bf-upload-file "/attachments/f2.png"
                           :caption "Second cap"
                           :items '("Fanout Item")
                           :image "image-1-2.png"))
            (let* ((rec (getf (be-rec item-id "admin"
                                :form :view-form :type-key :items)
                          :record))
                   (files (getf rec :files))
                   (caps (getf rec :files-captions))
                   (tags (getf rec :tags)))
              (is (= 2 (length files)))
              (is (equal '("/attachments/f1.png" "/attachments/f2.png")
                    (bf-sorted files)))
              (is (= 2 (length caps)))
              (is (equal "First cap"
                    (getf (find "/attachments/f1.png" caps
                            :key (lambda (p) (getf p :name))
                            :test #'equal)
                      :caption)))
              (is (equal "Second cap"
                    (getf (find "/attachments/f2.png" caps
                            :key (lambda (p) (getf p :name))
                            :test #'equal)
                      :caption)))
              (is (= 2 (length tags)))
              (is (equal '("alpha" "beta") (bf-sorted tags)))))
        (bf-delete-if-present :files file-1)
        (bf-delete-if-present :files file-2)
        (bf-delete-if-present :items item-id)
        (bf-delete-if-present :tags tag-1)
        (bf-delete-if-present :tags tag-2)))))

(test bf-guest-boundary-metadata-and-bytes
  "Public item page renders figures for both private (/attachments/) and
public (/public/) attachments with paths and captions (accepted metadata
contract), while /p/files/ returns 404 for the row lacking public and 200
for the row carrying public."
  (with-bf-folders
    (let (item-id priv-id pub-id)
      (unwind-protect
          (progn
            (setf item-id (be-insert :items
                            '(:title "Guest Boundary Item"
                              :description "Public item body.")
                            "admin" :roles *bf-public-roles*))
            (setf priv-id (bf-upload-file "/attachments/priv.png"
                            :caption "Private caption"
                            :items '("Guest Boundary Item")
                            :roles *bf-team-roles*
                            :image "image-1-1.png"))
            (setf pub-id (bf-upload-file "/public/pub.png"
                           :caption "Public caption"
                           :items '("Guest Boundary Item")
                           :roles *bf-public-roles*
                           :image "image-1-2.png"))
            (let ((html (render-record-document :items item-id
                          :origin *bf-origin*)))
              (is-true html)
              (is-true (search "/p/files/files/attachments/priv.png" html))
              (is-true (search "Private caption" html))
              (is-true (search "/p/files/files/public/pub.png" html))
              (is-true (search "Public caption" html)))
            (is (= 404 (first (bf-route :get
                                "/p/files/files/attachments/priv.png"))))
            (is (= 200 (first (bf-route :get
                                "/p/files/files/public/pub.png")))))
        (bf-delete-if-present :files priv-id)
        (bf-delete-if-present :files pub-id)
        (bf-delete-if-present :items item-id)))))

(test bf-valid-file-meta-and-omitted-roles
  "valid-file-meta enforces the parent folder cap and uploader role check,
and a file inserted with roles omitted is private (no folder inheritance)."
  (with-bf-folders
    (let (u1-dir-id priv-file-id)
      (unwind-protect
          (progn
            ;; Parent cap: /attachments/ refuses public; /public/ admits it
            ;; (proving setup's edit put public on /public/).
            (let ((msg (bf-ve-message
                         (lambda ()
                           (valid-file-meta :files "/attachments/cand.png"
                             "admin" *bf-public-roles*)))))
              (is-true (search "Can't specify roles that parent doesn't have."
                         msg)))
            (finishes
              (valid-file-meta :files "/public/cand.png"
                "admin" *bf-public-roles*))
            ;; User check with roles NIL (inheriting folder roles): creator
            ;; passes, another team user and admin fail on creator's
            ;; exclusive role; admin-created /attachments/ admits both users
            ;; (admin:exclusive is exempt). Explicit team roles pass for the
            ;; second user too (the post-upload-requested-roles path).
            (th-make-user "bf-u1" :roles *bf-team-roles*)
            (th-make-user "bf-u2" :roles *bf-team-roles*)
            (setf u1-dir-id
              (be-insert :directories '(:name "/bf-u1-dir/") "bf-u1"
                :roles *bf-team-roles*))
            (finishes
              (valid-file-meta :files "/bf-u1-dir/x.png" "bf-u1" nil))
            (let ((msg-u2 (bf-ve-message
                            (lambda ()
                              (valid-file-meta :files "/bf-u1-dir/x.png"
                                "bf-u2" nil))))
                  (msg-adm (bf-ve-message
                             (lambda ()
                               (valid-file-meta :files "/bf-u1-dir/x.png"
                                 "admin" nil)))))
              (is-true (search "Can't specify roles that user doesn't have."
                         msg-u2))
              (is-true (search "Can't specify roles that user doesn't have."
                         msg-adm)))
            (finishes
              (valid-file-meta :files "/bf-u1-dir/x.png" "bf-u2"
                *bf-team-roles*))
            (finishes
              (valid-file-meta :files "/attachments/x.png" "bf-u1" nil))
            (finishes
              (valid-file-meta :files "/attachments/x.png" "bf-u2" nil))
            ;; Row insert with roles omitted: private to creator and admin;
            ;; does not inherit /public/'s roles.
            (setf priv-file-id
              (bf-upload-file "/public/omitted-roles.png"
                :user "bf-u1"
                :roles-supplied-p nil))
            (let* ((rn (find-resource-name :files
                         '((:files :name :eq "/public/omitted-roles.png"))))
                   (roles (a:list-resource-role-names *rbac* rn)))
              (is-true (member "admin" roles :test #'equal))
              (is-true (member "bf-u1:exclusive" roles :test #'equal))
              (is-false (member "public" roles :test #'equal))
              (is-false (member "backlog-agents" roles :test #'equal))
              (is-false (member "contributors" roles :test #'equal)))
            (is (= 404 (first (bf-route :get
                                "/p/files/files/public/omitted-roles.png")))))
        (bf-delete-if-present :files priv-file-id)
        (bf-delete-if-present :directories u1-dir-id)))))

(test bf-form-seed-without-public-born-private
  "The Add form's seed — the list envelope's type-roles minus public
(the item \"Add and Reply forms pre-check the public role\") — makes a
row no guest reads: guest is refused, the list record carries no
:public-url and its public page answers 404. The wire list keeps
public (the Roles box lists it unticked), and a row inserted with the
list as it stands is public: the control."
  (let ((type-roles (getf (be-list :items "admin") :type-roles))
        private-id public-id)
    (unwind-protect
        (progn
          ;; The wire list is the type's whole role list, public
          ;; included: the Roles box needs it there to list it.
          (is-true (member "public" type-roles :test #'equal))
          (is (equal (bf-sorted *bf-public-roles*)
                  (bf-sorted type-roles)))
          (setf private-id
            (be-insert :items '(:title "Seed Without Public") "admin"
              :roles (remove "public" type-roles :test #'equal)))
          (setf public-id
            (be-insert :items '(:title "Seed With Public") "admin"
              :roles type-roles))
          (let* ((records (getf (be-list :items "admin" :limit 200)
                            :records))
                 (by-id (lambda (id)
                          (find id records
                            :key (lambda (r) (getf r :id))
                            :test #'equal)))
                 (private-rec (funcall by-id private-id))
                 (public-rec (funcall by-id public-id)))
            (is-true private-rec)
            (is-true public-rec)
            ;; The seed's row: private.
            (is-false
              (user-allowed-resource *guest-user* private-id "read"))
            (is-false (member :public-url (u:plist-keys private-rec)))
            (is (= 404 (first (bf-route :get
                                (format nil "/p/items/~a" private-id)))))
            ;; The control: the same insert with public named is public.
            (is-true
              (user-allowed-resource *guest-user* public-id "read"))
            (is-true (member :public-url (u:plist-keys public-rec)))
            (is (= 200 (first (bf-route :get
                                (format nil "/p/items/~a" public-id)))))))
      (bf-delete-if-present :items private-id)
      (bf-delete-if-present :items public-id))))

(test bf-upload-absent-roles-part-checks-nothing
  "An upload with no roles part — (upload-requested-roles nil), the
(NIL) the REST edge builds — names no roles: valid-file-meta caps
nothing for admin and for a team user, and still refuses a caller
without create on the parent. The named-role caps are pinned by
bf-valid-file-meta-and-omitted-roles."
  (with-bf-folders
    (th-make-user "bf-u3" :roles *bf-team-roles*)
    (finishes
      (valid-file-meta :files "/attachments/absent.png" "admin"
        (upload-requested-roles nil)))
    (finishes
      (valid-file-meta :files "/attachments/absent.png" "bf-u3"
        (upload-requested-roles nil)))
    (let ((msg (bf-ve-message
                 (lambda ()
                   (valid-file-meta :files "/attachments/absent.png"
                     *guest-user* (upload-requested-roles nil))))))
      (is-true (search "does not have the create permission" msg)))))
