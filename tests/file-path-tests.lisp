(in-package :data-ui)

(def-suite file-path-suite
  :description "Compile-time tests for the :file-path widget")

(def-suite file-path-compile
  :in file-path-suite
  :description "Pure compile-model probes (no DB)")

(def-suite file-path-wire
  :in file-path-suite
  :description "fe-fields wire emission (needs a live model)")

(in-suite file-path-compile)

(defun fp-compile (&rest types)
  "Compile a model whose :types plist is TYPES and return the result."
  (apply #'compile-model types))

(defun fp-file-types (&key (name-ui '(:label "File" :widget :textbox))
                        (dir-type :missing)
                        (dir-name-ui '(:label "Directory" :widget :textbox))
                        (path-key :name)
                        image-field
                        extra-fields)
  "Build a two-type model (:d directories + :f files). NAME-UI is the
:ui plist for the :f path field (key PATH-KEY, default :name). DIR-TYPE
is the :directory-type value for that field's :ui (:missing leaves the
key out entirely). DIR-NAME-UI is the :ui plist for :d :name.
IMAGE-FIELD, when given, is a field-def plist placed first on :f under
the key :image. EXTRA-FIELDS, when given, is a plist of extra fields
appended to :f."
  (flet ((with-dir-type (ui)
           (if (eq dir-type :missing)
             ui
             (add-to-plist ui (list :directory-type dir-type))))
         (mirror ()
           (when image-field (list :image image-field))))
    `(:d
       (:table t
         :create :auto :update :auto :delete :auto
         :tree t :is-leaf nil :parent-type :d :fs-backed t
         :type-roles ("fp-users")
         :views (:main (:tables (:d)))
         :fields
         (:name (:type :text :identity t :path t
                  :ui ,dir-name-ui
                  :source (:view :main :column :name :agg :first)
                  :column t :not-null t :unique t))
         :list-form (:fields t)
         :update-form (:fields t)
         :add-form (:fields t))
       :f
       (:table t
         :create :auto :update :auto :delete :auto
         :tree t :is-leaf t :parent-type :d :fs-backed t
         :type-roles ("fp-users")
         :views (:main (:tables (:f)))
         :fields
         (,@(mirror)
           ,path-key (:type :text :identity t :path t
                       :ui ,(with-dir-type name-ui)
                       :validations (:required)
                       :source (:view :main :column ,path-key :agg :first)
                       :column t :not-null t :unique t)
           :file (:type :file
                   :ui (:label "Select File" :widget :file)
                   :validations (:required))
           ,@extra-fields)
         :list-form (:fields t)
         :update-form (:fields t)
         :add-form (:fields t)))))

(test file-path-compiles
  ":widget :file-path with :directory-type :d compiles, and the
compiled :ui carries both keys."
  (let* ((compiled (fp-compile
                     (fp-file-types
                       :name-ui '(:label "File" :widget :file-path)
                       :dir-type :d)))
          (ui (u:tree-get compiled :f :fields :name :ui)))
    (is (eq :file-path (getf ui :widget)))
    (is (eq :d (getf ui :directory-type)))))

(test file-path-missing-directory-type
  ":widget :file-path without :directory-type fails compile."
  (signals error
    (fp-compile
      (fp-file-types :name-ui '(:label "File" :widget :file-path)))))

(test file-path-unknown-directory-type
  ":directory-type naming a type not in the model fails compile."
  (signals error
    (fp-compile
      (fp-file-types
        :name-ui '(:label "File" :widget :file-path)
        :dir-type :no-such-type))))

(test directory-type-on-textbox
  ":directory-type with :widget :textbox fails compile."
  (signals error
    (fp-compile
      (fp-file-types
        :name-ui '(:label "File" :widget :textbox)
        :dir-type :d))))

(test directory-type-non-keyword
  ":directory-type not a keyword fails compile."
  (signals error
    (fp-compile
      (fp-file-types
        :name-ui '(:label "File" :widget :file-path)
        :dir-type "directories"))))

(defun fp-signal-text (thunk)
  "Call THUNK and return the signaled error's text; nil when nothing
signals."
  (handler-case (funcall thunk)
    (error (e) (princ-to-string e))))

(test image-on-path-field-compiles
  ":widget :image with :directory-type :d on a :path t leaf field
compiles, retains :path t, :widget :image, :directory-type :d, and
leaves :read-only unset."
  (let* ((compiled (fp-compile
                     (fp-file-types
                       :name-ui '(:label "Image" :widget :image)
                       :dir-type :d)))
         (field (u:tree-get compiled :f :fields :name))
         (ui (getf field :ui)))
    (is (eq t (getf field :path)))
    (is (eq :image (getf ui :widget)))
    (is (eq :d (getf ui :directory-type)))
    (is-false (getf ui :read-only))))

(test image-on-path-field-non-name-key
  "An explicit :path t leaf field named :photo (not :name) beside :file
compiles with :widget :image :directory-type :d and retains :path t."
  (let* ((compiled (fp-compile
                     (fp-file-types
                       :path-key :photo
                       :name-ui '(:label "Photo" :widget :image)
                       :dir-type :d)))
         (field (u:tree-get compiled :f :fields :photo))
         (ui (getf field :ui)))
    (is (eq t (getf field :path)))
    (is (eq :image (getf ui :widget)))
    (is (eq :d (getf ui :directory-type)))
    (is-false (getf ui :read-only))
    (is-false (getf (u:tree-get compiled :f :fields :file) :path))))

(test image-on-path-field-read-only-nil-compiles
  "Explicit :read-only nil on a :path t leaf :image field compiles."
  (let* ((compiled (fp-compile
                     (fp-file-types
                       :name-ui '(:label "Image" :widget :image
                                  :read-only nil)
                       :dir-type :d)))
         (ui (u:tree-get compiled :f :fields :name :ui)))
    (is (eq :image (getf ui :widget)))
    (is-false (getf ui :read-only))))

(test image-on-path-field-read-only-t-rejected
  "Explicit :read-only t on a :path t leaf :image field fails compile."
  (signals error
    (fp-compile
      (fp-file-types
        :name-ui '(:label "Image" :widget :image :read-only t)
        :dir-type :d))))

(test image-on-path-field-missing-directory-type
  ":widget :image on a :path t leaf field without :directory-type fails
compile."
  (signals error
    (fp-compile
      (fp-file-types
        :name-ui '(:label "Image" :widget :image)))))

(test image-on-path-field-unknown-directory-type
  ":widget :image on a :path t leaf field with an unknown
:directory-type fails compile."
  (signals error
    (fp-compile
      (fp-file-types
        :name-ui '(:label "Image" :widget :image)
        :dir-type :no-such-type))))

(test directory-type-on-non-path-image-rejected
  ":widget :image with :directory-type on a non-:path field (mirror)
fails compile."
  (signals error
    (fp-compile
      (fp-file-types
        :name-ui '(:label "File" :widget :file-path)
        :dir-type :d
        :image-field '(:type :text
                        :ui (:label "Image" :widget :image
                             :directory-type :d)
                        :source (:view :main :column :name
                                :agg :first)
                        :column nil)))))

(test image-on-directory-path-field-rejected
  ":widget :image on a non-leaf (:is-leaf nil) directory :path t field
fails compile."
  (signals error
    (fp-compile
      (fp-file-types
        :dir-name-ui '(:label "Directory" :widget :image)
        :name-ui '(:label "File" :widget :file-path)
        :dir-type :d))))

(test image-list-on-path-field-rejected
  ":widget :image-list on a :path t field fails compile, naming :image
and :file-path."
  (let ((text (fp-signal-text
                (lambda ()
                  (fp-compile
                    (fp-file-types
                      :name-ui '(:label "Files" :widget :image-list)))))))
    (is-true (and text (search ":image" text)))
    (is-true (and text (search ":file-path" text)))))

(test image-on-path-field-with-caption-compiles
  ":widget :image :directory-type :d :caption :caption on a :path t
leaf field beside a stored :caption text column compiles and populates
:source :caption-alias-key."
  (let* ((compiled (fp-compile
                     (fp-file-types
                       :name-ui '(:label "Image" :widget :image
                                  :caption :caption)
                       :dir-type :d
                       :extra-fields
                       '(:caption (:type :text
                                    :ui (:label "Caption" :widget :textbox)
                                    :source (:view :main :column :caption
                                             :agg :first)
                                    :column t)))))
         (field (u:tree-get compiled :f :fields :name)))
    (is (eq :image (u:tree-get field :ui :widget)))
    (is (eq :caption (u:tree-get field :ui :caption)))
    (is-true (u:tree-get field :source :caption-alias-key))))

(in-suite file-path-wire)

(test file-path-fe-fields-emission
  "fe-fields passes :directory-type through on the wire (as part of
the verbatim :ui plist). Runs on the file-path-test fixture."
  (let* ((fields (fe-fields :files "admin"))
          (name-ui (getf (getf fields :add-form) :name)))
    (is (eq :file-path (getf name-ui :widget)))
    (is (eq :directories (getf name-ui :directory-type)))))

(test image-path-fe-fields-emission
  "fe-fields emits :widget :image, :directory-type :directories, :path
t, :table :images, and no :read-only t on all four forms of an
fs-backed leaf image type. Runs on the file-path-test fixture."
  (let ((fields (fe-fields :images "admin")))
    (dolist (form '(:add-form :update-form :view-form :list-form))
      (let ((ui (getf (getf fields form) :name)))
        (is (eq :image (getf ui :widget)))
        (is (eq :directories (getf ui :directory-type)))
        (is (eq t (getf ui :path)))
        (is (eq :images (getf ui :table)))
        (is-false (eq t (getf ui :read-only)))))))
