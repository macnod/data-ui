(in-package :data-ui)

;; Tests for Author, publisher, favicon (G):
;; - Compile-time validation for top-level :publisher and type-level
;;   :author-field / :keywords-field / :featured-link-field
;;   (public-metadata-compile, bare)
;; - Runtime rendering, JSON-LD, RSS, /favicon.ico, /api/info, and
;;   /api/public-info on the seeded public-metadata-test fixture
;;   (public-metadata-suite; relies on pp-http helpers from
;;   tests/public-pages-tests.lisp).

(defparameter *pm-origin* "http://public-metadata.test")

;;
;; BEGIN Compile-time probes (no DB)
;;

(def-suite public-metadata-compile
  :description "Compile :publisher and public record metadata")

(in-suite public-metadata-compile)

(defun pm-minimal-types (&key extra-post-keys extra-post-fields
                              (view-form '(:fields t))
                              (extra-types nil))
  "Build a minimal valid :types plist for compile probes."
  (append
    `(:directories
       (:table t
         :create :auto :update :auto :delete :auto :display t
         :tree t :is-leaf nil :parent-type :directories :fs-backed t
         :type-roles ("public")
         :views (:main (:tables (:directories)))
         :fields
         (:name (:type :text :identity t :path t
                  :ui (:label "Directory" :widget :textbox)
                  :validations (:required)
                  :source (:view :main :column :name :agg :first)
                  :column t :not-null t :unique t))
         :list-form (:fields t) :update-form (:fields t)
         :view-form (:fields t) :add-form (:fields t))
       :images
       (:table t
         :create :auto :update :auto :delete :auto :display t
         :tree t :is-leaf t :parent-type :directories :fs-backed t
         :type-roles ("public")
         :views (:main (:tables (:images)))
         :fields
         (:file (:type :file :ui (:label "File" :widget :file)
                  :validations (:required))
           :name (:type :text :identity t :path t
                   :ui (:label "Path" :widget :file-path
                         :directory-type :directories)
                   :validations (:required)
                   :source (:view :main :column :name :agg :first)
                   :column t :not-null t :unique t))
         :list-form (:fields t) :update-form (:fields t)
         :view-form (:fields t) :add-form (:fields t))
       :folders
       (:table t
         :create :auto :update :auto :delete :auto :display t
         :tree t :is-leaf t :parent-type :directories
         :type-roles ("public")
         :views (:main (:tables (:folders)))
         :fields
         (:name (:type :text :identity t
                  :ui (:label "Folder" :widget :textbox)
                  :validations (:required)
                  :source (:view :main :column :name :agg :first)
                  :column t :not-null t))
         :list-form (:fields t) :update-form (:fields t)
         :view-form (:fields t) :add-form (:fields t))
       :authors
       (:table t
         :create :auto :update :auto :delete :auto :display t
         :type-roles ("public")
         :views (:main (:tables (:authors)))
         :fields
         (:name (:type :text :identity t
                  :ui (:label "Name" :widget :textbox)
                  :validations (:required)
                  :source (:view :main :column :name :agg :first)
                  :column t :not-null t :unique t))
         :list-form (:fields t) :update-form (:fields t)
         :view-form (:fields t) :add-form (:fields t))
       :tags
       (:table t
         :create :auto :update :auto :delete :auto :display t
         :type-roles ("public")
         :views (:main (:tables (:tags)))
         :fields
         (:name (:type :text :identity t
                  :ui (:label "Tag" :widget :textbox)
                  :validations (:required)
                  :source (:view :main :column :name :agg :first)
                  :column t :not-null t :unique t))
         :list-form (:fields t) :update-form (:fields t)
         :view-form (:fields t) :add-form (:fields t))
       :post-tags
       (:table t :is-joiner t :internal t
         :fields (:reference (:target :posts) :reference (:target :tags)))
       :posts
       ,(append
          (list :table t :create :auto :update :auto :delete :auto
            :display t :type-roles '("public")
            :views '(:main (:tables (:posts :authors :users :post-tags :tags :images))
                     :authors (:tables (:authors))
                     :users (:tables (:users))
                     :tags (:tables (:tags))
                     :images (:tables (:images)))
            :fields
            (append
              '(:title (:type :text :identity t
                         :ui (:label "Title" :widget :textbox)
                         :validations (:required)
                         :source (:view :main :column :title :agg :first)
                         :column t :not-null t :unique t)
                :author (:type :text :target :authors
                          :ui (:label "Author" :widget :search-select)
                          :source (:view :main :table :authors :column :name
                                    :agg :first)
                          :source-all (:view :authors :table :authors
                                        :column :name :agg :list)
                          :column t)
                :owner (:type :text :target :users
                         :ui (:label "Owner" :widget :textbox :read-only t)
                         :source (:view :main :table :users :column :name
                                   :agg :first)
                         :source-all (:view :users :table :users
                                       :column :name :agg :list)
                         :column t)
                :byline (:type :text
                          :ui (:label "Byline" :widget :textbox)
                          :source (:view :main :column :byline :agg :first)
                          :column t)
                :tags (:type :list
                        :ui (:label "Tags" :widget :checkbox-list)
                        :validations (:join-items-exist)
                        :source (:view :main :table :tags :column :name
                                  :agg :distinct)
                        :source-all (:view :tags :table :tags :column :name
                                      :agg :list)
                        :join-table :post-tags)
                :body (:type :text
                        :ui (:label "Body" :widget :markdown)
                        :source (:view :main :column :body :agg :first)
                        :column t)
                :cover (:type :text :target :images
                         :ui (:label "Cover" :widget :image)
                         :source (:view :main :table :images :column :name
                                   :agg :first)
                         :source-all (:view :images :table :images
                                       :column :name :agg :list)
                         :column t)
                :score (:type :integer
                         :ui (:label "Score" :widget :textbox)
                         :source (:view :main :column :score :agg :first)
                         :column t)
                :secret (:type :password
                          :ui (:label "Secret" :widget :password-new)
                          :source (:view :main :column :secret :agg :first)
                          :column t)
                :hidden-note (:type :text
                               :ui (:label "Hidden" :widget :hidden)
                               :source (:view :main :column :hidden-note
                                         :agg :first)
                               :column t)
                :upload (:type :file
                          :ui (:label "Upload" :widget :file)))
              extra-post-fields)
            :list-form '(:fields (:title))
            :update-form '(:fields (:title))
            :add-form '(:fields (:title)))
          (when view-form (list :view-form view-form))
          extra-post-keys))
    extra-types))

(defun pm-minimal-model (&key (publisher nil publisher-p) (types (pm-minimal-types)))
  "Build a minimal top-level model plist for top-level-settings probes."
  (append
    (list :title "Probe" :name "probe" :version "0.1"
      :domain "probe.demo.data-ui.com")
    (when publisher-p (list :publisher publisher))
    (list :types types)))

(defun pm-assert-signals-matching (thunk pattern)
  "Assert THUNK signals an error whose message matches PATTERN
(case-insensitive)."
  (handler-case
      (progn
        (funcall thunk)
        (fail "Expected error matching ~a, but succeeded." pattern))
    (error (e)
      (let ((msg (format nil "~a" e)))
        (is-true (re:scan (format nil "(?i)~a" pattern) msg)
          "Expected error matching ~a, got: ~a" pattern msg)))))

(test pm-compile-publisher-valid
  ;; Omitted :publisher is legal
  (let ((top (top-level-settings (pm-minimal-model))))
    (is (null (getf top :publisher))))
  ;; :name only
  (let ((top (top-level-settings
               (pm-minimal-model :publisher '(:name "Sinister Code")))))
    (is (equal '(:name "Sinister Code") (getf top :publisher))))
  ;; :name + :url (http, https, mixed case, port, path, query, @ in path)
  (dolist (url '("http://example.com"
                 "https://sinistercode.com"
                 "HTTPS://Example.COM:8443/about?x=1#top"
                 "https://example.com/@donnie"))
    (finishes
      (top-level-settings
        (pm-minimal-model :publisher (list :name "Pub" :url url)))))
  ;; :name + :logo (all 5 lowercase image extensions, nested path, safe %20)
  (dolist (logo '("/p/files/images/logo.png"
                  "/p/files/images/sub/logo.jpg"
                  "/p/files/images/logo.jpeg"
                  "/p/files/images/logo.gif"
                  "/p/files/images/my%20logo.webp"))
    (finishes
      (top-level-settings
        (pm-minimal-model :publisher (list :name "Pub" :logo logo)))))
  ;; Direct valid-publisher without types arg still checks format/ext
  (is (equal '(:name "Pub" :logo "/p/files/images/a.png")
        (valid-publisher '(:name "Pub" :logo "/p/files/images/a.png")))))

(test pm-compile-publisher-invalid-shape-and-name
  ;; Explicit nil or ()
  (pm-assert-signals-matching
    (lambda () (top-level-settings (pm-minimal-model :publisher nil)))
    ":publisher")
  (pm-assert-signals-matching
    (lambda () (top-level-settings (pm-minimal-model :publisher '())))
    ":publisher")
  ;; Non-plist
  (dolist (bad '("Sinister Code" 42 (:name)))
    (pm-assert-signals-matching
      (lambda () (top-level-settings (pm-minimal-model :publisher bad)))
      ":publisher"))
  ;; Repeated keys
  (pm-assert-signals-matching
    (lambda ()
      (top-level-settings
        (pm-minimal-model :publisher '(:name "A" :name "B"))))
    "repeated")
  ;; Unknown keys
  (dolist (bad '((:name "A" :tagline "T")
                 (:name "A" :favicon "/p/files/images/logo.png")))
    (pm-assert-signals-matching
      (lambda () (top-level-settings (pm-minimal-model :publisher bad)))
      "unknown"))
  ;; Missing, blank, non-string, or control-containing :name
  (dolist (bad `((:url "https://example.com")
                 (:name nil)
                 (:name "")
                 (:name "   ")
                 (:name 123)
                 (:name ,(format nil "Bad~%Name"))
                 (:name ,(format nil "Bad~cName" (code-char 0)))
                 (:name ,(format nil "Bad~cName" (code-char 127)))))
    (pm-assert-signals-matching
      (lambda () (top-level-settings (pm-minimal-model :publisher bad)))
      ":name")))

(test pm-compile-publisher-invalid-url
  (dolist (bad `(nil "" "   " 42
                 "/relative"
                 "//example.com"
                 "ftp://example.com"
                 "javascript:alert(1)"
                 "https://"
                 "https://user:pass@example.com"
                 "https://user@example.com/path"
                 "https://example.com/a b"
                 ,(format nil "https://example.com/~c" #\Tab)
                 ,(format nil "https://example.com/~c" (code-char 127))))
    (pm-assert-signals-matching
      (lambda ()
        (top-level-settings
          (pm-minimal-model :publisher (list :name "Pub" :url bad))))
      ":url")))

(test pm-compile-publisher-invalid-logo
  ;; Bad types / formats / whitespace / query / fragment / trailing slash
  (dolist (bad `(nil "" "   " 42
                 "https://example.com/logo.png"
                 "/api/file?type=images&path=/logo.png"
                 "/images/logo.png"
                 "/p/files/images/"
                 "/p/files/images/logo.png/"
                 "/p/files/images/logo.png?v=1"
                 "/p/files/images/logo.png#top"
                 "/p/files/images/my logo.png"
                 ,(format nil "/p/files/images/logo~c.png" #\Tab)
                 ;; Path traversal / bad percent escapes / empty segments
                 "/p/files/images/../logo.png"
                 "/p/files/images/%2E%2E/logo.png"
                 "/p/files/images/a%2Fb.png"
                 "/p/files/images//logo.png"
                 "/p/files/images/%ZZ.png"
                 ;; Disallowed or uppercase extensions
                 "/p/files/images/logo.svg"
                 "/p/files/images/logo.pdf"
                 "/p/files/images/logo.html"
                 "/p/files/images/logo.PNG"
                 "/p/files/images/logo.JPG"
                 "/p/files/images/logo"))
    (pm-assert-signals-matching
      (lambda ()
        (top-level-settings
          (pm-minimal-model :publisher (list :name "Pub" :logo bad))))
      ":logo"))
  ;; Type checks against :types: unknown, non-tree, directory (non-leaf),
  ;; non-fs-backed leaf
  (dolist (bad '("/p/files/unknown/logo.png"
                 "/p/files/posts/logo.png"
                 "/p/files/directories/logo.png"
                 "/p/files/folders/logo.png"))
    (pm-assert-signals-matching
      (lambda ()
        (top-level-settings
          (pm-minimal-model :publisher (list :name "Pub" :logo bad))))
      ":fs-backed")))

(test pm-compile-author-field-valid
  (dolist (field '(:author :owner :byline))
    (let ((compiled
            (compile-model
              (pm-minimal-types :extra-post-keys (list :author-field field)))))
      (is (eq field (u:tree-get compiled :posts :author-field)))))
  ;; Explicit :view-form list containing the field
  (finishes
    (compile-model
      (pm-minimal-types
        :extra-post-keys '(:author-field :author)
        :view-form '(:fields (:title :author :body))))))

(test pm-compile-author-field-invalid
  ;; Nil / non-keyword / unknown / base fields / :roles
  (dolist (bad '(nil "author" 42 :no-such-field :id :created-at
                 :updated-at :roles))
    (pm-assert-signals-matching
      (lambda ()
        (compile-model
          (pm-minimal-types :extra-post-keys (list :author-field bad))))
      ":author-field"))
  ;; Forbidden types and widgets (:tags list/join-table, :score integer,
  ;; :secret password, :upload file, :body markdown, :cover image,
  ;; :hidden-note hidden)
  (dolist (bad '(:tags :score :secret :upload :body :cover :hidden-note))
    (pm-assert-signals-matching
      (lambda ()
        (compile-model
          (pm-minimal-types :extra-post-keys (list :author-field bad))))
      ":author-field"))
  ;; Omitted from :view-form (absent :view-form or explicit list without it)
  (pm-assert-signals-matching
    (lambda ()
      (compile-model
        (pm-minimal-types
          :extra-post-keys '(:author-field :author)
          :view-form nil)))
    ":view-form")
  (pm-assert-signals-matching
    (lambda ()
      (compile-model
        (pm-minimal-types
          :extra-post-keys '(:author-field :author)
          :view-form '(:fields (:title :body)))))
    ":view-form")
  ;; Forbidden type kinds: rollup, page, tree, user-setting, internal
  (pm-assert-signals-matching
    (lambda ()
      (compile-model
        (pm-minimal-types
          :extra-types
          '(:post-counts
             (:rollup t :grain :authors :display t :type-roles ("public")
              :author-field :name
              :views (:main (:tables (:authors :posts)))
              :fields ((:name (:type :text :source (:view :main :table :authors
                                                     :column :name :agg :first)))
                       (:total (:type :integer :sortable t
                                 :source (:view :main :table :posts :column :id
                                           :agg :count))))
              :list-form (:fields t))))))
    ":author-field")
  (pm-assert-signals-matching
    (lambda ()
      (compile-model
        (pm-minimal-types
          :extra-types
          '(:about
             (:page t :of :authors :type-roles ("public")
              :author-field :name
              :filter ((:authors :name :eq "About"))
              :view-form (:fields (:name))
              :fields (:name (:ui (:label "Name"))))))))
    ":author-field")
  (pm-assert-signals-matching
    (lambda ()
      (compile-model
        (pm-minimal-types
          :extra-types
          '(:bad-tree
             (:table t :create :auto :update :auto :delete :auto :display t
              :tree t :is-leaf t :parent-type :directories
              :type-roles ("public")
              :author-field :name
              :views (:main (:tables (:bad-tree)))
              :fields (:name (:type :text :identity t
                               :ui (:label "Name" :widget :textbox)
                               :source (:view :main :column :name :agg :first)
                               :column t :not-null t))
              :list-form (:fields t) :view-form (:fields t)
              :update-form (:fields t) :add-form (:fields t))))))
    ":author-field")
  (pm-assert-signals-matching
    (lambda ()
      (compile-model
        (pm-minimal-types
          :extra-types
          '(:prefs
             (:table t :create :auto :update :auto :delete :auto :display t
              :user-setting t :type-roles ("logged-in")
              :author-field :nick
              :views (:main (:tables (:prefs)))
              :fields (:nick (:type :text
                               :ui (:label "Nick" :widget :textbox)
                               :source (:view :main :column :nick :agg :first)
                               :column t))
              :list-form (:fields t) :view-form (:fields t)
              :update-form (:fields t) :add-form (:fields t))))))
    ":author-field")
  (pm-assert-signals-matching
    (lambda ()
      (compile-model
        (pm-minimal-types
          :extra-types
          '(:hidden-type
             (:table t :create :auto :update :auto :delete :auto
              :internal t :type-roles ("admin")
              :author-field :name
              :views (:main (:tables (:hidden-type)))
              :fields (:name (:type :text
                               :ui (:label "Name" :widget :textbox)
                               :source (:view :main :column :name :agg :first)
                               :column t))
              :list-form (:fields t) :view-form (:fields t)
              :update-form (:fields t) :add-form (:fields t))))))
    ":author-field")
  (pm-assert-signals-matching
    (lambda ()
      (compile-model
        (pm-minimal-types
          :extra-types
          '(:bad-joiner
             (:table t :is-joiner t :internal t
              :author-field :posts
              :fields (:reference (:target :posts)
                        :reference (:target :tags)))))))
    ":author-field"))

(test pm-compile-keywords-field-valid
  (dolist (field '(:tags :byline :author))
    (let ((compiled
            (compile-model
              (pm-minimal-types :extra-post-keys (list :keywords-field field)))))
      (is (eq field (u:tree-get compiled :posts :keywords-field)))))
  (finishes
    (compile-model
      (pm-minimal-types
        :extra-post-keys '(:keywords-field :tags)
        :view-form '(:fields (:title :tags :body))))))

(test pm-compile-keywords-field-invalid
  ;; Nil / non-keyword / unknown / base fields / :roles
  (dolist (bad '(nil "tags" 42 :no-such-field :id :created-at
                 :updated-at :roles))
    (pm-assert-signals-matching
      (lambda ()
        (compile-model
          (pm-minimal-types :extra-post-keys (list :keywords-field bad))))
      ":keywords-field"))
  ;; Forbidden types and widgets (:score integer, :secret password,
  ;; :upload file, :body markdown, :cover image, :hidden-note hidden)
  (dolist (bad '(:score :secret :upload :body :cover :hidden-note))
    (pm-assert-signals-matching
      (lambda ()
        (compile-model
          (pm-minimal-types :extra-post-keys (list :keywords-field bad))))
      ":keywords-field"))
  ;; Omitted from :view-form
  (pm-assert-signals-matching
    (lambda ()
      (compile-model
        (pm-minimal-types
          :extra-post-keys '(:keywords-field :tags)
          :view-form nil)))
    ":view-form")
  (pm-assert-signals-matching
    (lambda ()
      (compile-model
        (pm-minimal-types
          :extra-post-keys '(:keywords-field :tags)
          :view-form '(:fields (:title :body)))))
    ":view-form")
  ;; Rollup and page reject :keywords-field
  (pm-assert-signals-matching
    (lambda ()
      (compile-model
        (pm-minimal-types
          :extra-types
          '(:post-counts
             (:rollup t :grain :authors :display t :type-roles ("public")
              :keywords-field :name
              :views (:main (:tables (:authors :posts)))
              :fields ((:name (:type :text :source (:view :main :table :authors
                                                     :column :name :agg :first)))
                       (:total (:type :integer :sortable t
                                 :source (:view :main :table :posts :column :id
                                           :agg :count))))
              :list-form (:fields t))))))
    ":keywords-field")
  (pm-assert-signals-matching
    (lambda ()
      (compile-model
        (pm-minimal-types
          :extra-types
          '(:about
             (:page t :of :authors :type-roles ("public")
              :keywords-field :name
              :filter ((:authors :name :eq "About"))
              :view-form (:fields (:name))
              :fields (:name (:ui (:label "Name"))))))))
    ":keywords-field")
  ;; Tree, user-setting, internal, is-joiner reject :keywords-field
  (pm-assert-signals-matching
    (lambda ()
      (compile-model
        (pm-minimal-types
          :extra-types
          '(:bad-tree
             (:table t :create :auto :update :auto :delete :auto :display t
              :tree t :is-leaf t :parent-type :directories
              :type-roles ("public")
              :keywords-field :name
              :views (:main (:tables (:bad-tree)))
              :fields (:name (:type :text :identity t
                               :ui (:label "Name" :widget :textbox)
                               :source (:view :main :column :name :agg :first)
                               :column t :not-null t))
              :list-form (:fields t) :view-form (:fields t)
              :update-form (:fields t) :add-form (:fields t))))))
    ":keywords-field")
  (pm-assert-signals-matching
    (lambda ()
      (compile-model
        (pm-minimal-types
          :extra-types
          '(:prefs
             (:table t :create :auto :update :auto :delete :auto :display t
              :user-setting t :type-roles ("logged-in")
              :keywords-field :nick
              :views (:main (:tables (:prefs)))
              :fields (:nick (:type :text
                               :ui (:label "Nick" :widget :textbox)
                               :source (:view :main :column :nick :agg :first)
                               :column t))
              :list-form (:fields t) :view-form (:fields t)
              :update-form (:fields t) :add-form (:fields t))))))
    ":keywords-field")
  (pm-assert-signals-matching
    (lambda ()
      (compile-model
        (pm-minimal-types
          :extra-types
          '(:hidden-type
             (:table t :create :auto :update :auto :delete :auto
              :internal t :type-roles ("admin")
              :keywords-field :name
              :views (:main (:tables (:hidden-type)))
              :fields (:name (:type :text
                               :ui (:label "Name" :widget :textbox)
                               :source (:view :main :column :name :agg :first)
                               :column t))
              :list-form (:fields t) :view-form (:fields t)
              :update-form (:fields t) :add-form (:fields t))))))
    ":keywords-field")
  (pm-assert-signals-matching
    (lambda ()
      (compile-model
        (pm-minimal-types
          :extra-types
          '(:bad-joiner
             (:table t :is-joiner t :internal t
              :keywords-field :posts
              :fields (:reference (:target :posts)
                        :reference (:target :tags)))))))
    ":keywords-field"))

(test pm-compile-featured-link-field-projection
  (flet ((compile-link (&key (view-form '(:fields t)) (column t)
                         (ui '(:widget :textbox :label "Open demo"))
                         (source '(:view :main :column :demo :agg :first)))
           (compile-model
             (pm-minimal-types
               :extra-post-keys '(:featured-link-field :demo)
               :extra-post-fields
               `(:demo (:type :text :column ,column :ui ,ui :source ,source))
               :view-form view-form))))
    (dolist (form '((:fields t) (:fields (:title :demo :body))))
      (let* ((compiled (compile-link :view-form form))
             (key (u:tree-get compiled :posts :featured-link-field)))
        (is (eq :demo key))
        (is (equal "Open demo"
              (u:tree-get compiled :posts :fields key :ui :label)))))
    (dolist (form '(nil (:fields (:title :body))))
      (pm-assert-signals-matching
        (lambda () (compile-link :view-form form))
        ":view-form"))
    ;; The URL must come from this column and the label must be
    ;; non-blank — visible or not: the caption is link text, not
    ;; field chrome, so :hide-label is no part of the rule.
    (dolist (bad '((:column nil)
                   (:source (:column :demo :agg :first))
                   (:source (:view :main :column :body :agg :first))
                   (:source (:view :main :column :demo :agg :list))
                   (:ui nil)
                   (:ui (:widget :code :label "Open demo"))
                   (:ui (:widget :textbox :label "   "))))
      (pm-assert-signals-matching
        (lambda () (apply #'compile-link bad))
        ":featured-link-field"))
    ;; Legacy t and the scoped values alike compile on the featured
    ;; field, and the projection keeps the label and the value.
    (dolist (hide-label '(t :view :everywhere))
      (let* ((compiled (compile-link
                         :ui (list :widget :textbox :label "Open demo"
                               :hide-label hide-label)))
             (key (u:tree-get compiled :posts :featured-link-field)))
        (is (eq :demo key))
        (is (equal "Open demo"
             (u:tree-get compiled :posts :fields key :ui :label)))
        (is (eq hide-label
             (u:tree-get compiled :posts :fields key :ui :hide-label)))))))

(test pm-compile-featured-link-field-invalid
  ;; :owner is a :text :textbox but stores a foreign key.
  (dolist (bad '(nil "byline" :no-such-field :id :created-at :roles
                 :owner :tags :score :secret :body :hidden-note))
    (pm-assert-signals-matching
      (lambda ()
        (compile-model
          (pm-minimal-types :extra-post-keys (list :featured-link-field bad))))
      ":featured-link-field"))
  (dolist (flags '((:internal t) (:user-setting t) (:base t) (:built-in t)
                   (:tree t :parent-type :directories)))
    (pm-assert-signals-matching
      (lambda ()
        (compile-model
          (pm-minimal-types
            :extra-post-keys (list* :featured-link-field :byline flags))))
      ":featured-link-field")))

(test pm-compile-featured-link-field-forbidden-on-pages-and-rollups
  (dolist (extra
            '((:about
               (:page t :of :authors :type-roles ("public")
                :featured-link-field :name
                :filter ((:authors :name :eq "About"))
                :view-form (:fields (:name))
                :fields (:name (:ui (:label "Name")))))
              (:post-counts
               (:rollup t :grain :authors :type-roles ("public")
                :featured-link-field :name
                :views (:main (:tables (:authors :posts)))
                :fields (:name (:type :text
                                :source (:view :main :table :authors
                                         :column :name :agg :first))
                         :total (:type :integer :sortable t
                                 :source (:view :main :table :posts
                                          :column :id :agg :count)))
                :list-form (:fields t)))))
    (pm-assert-signals-matching
      (lambda () (compile-model (pm-minimal-types :extra-types extra)))
      ":featured-link-field")))

;;
;; END Compile-time probes
;;

;;
;; BEGIN Runtime, rendering, JSON-LD, RSS, favicon, and wire tests
;;

(def-suite public-metadata-suite
  :description "Runtime tests for :publisher, :author-field, :keywords-field, favicon, and head tags")

(in-suite public-metadata-suite)

(defun pm-image (logical-path &key (roles '("public")) caption
                  (data "fake image bytes"))
  "Create an :images row via th-make-file + be-insert."
  (let ((token (th-make-file :images logical-path :data-string data))
        (fields (append (list (path-field :images) logical-path :user "admin")
                  (when caption (list :caption caption)))))
    (if roles
      (be-insert :images fields "admin" :roles roles :file-token token)
      (be-insert :images fields "admin" :file-token token))))

(defun pm-seed ()
  "Seed public-metadata-test fixture."
  (pm-image "/logo.png" :roles '("public") :data "PNG-LOGO-BYTES")
  (pm-image "/cover-captioned.png" :roles '("public")
    :caption "A glowing circuit board" :data "PNG-COVER-1")
  (pm-image "/cover-blank-caption.png" :roles '("public")
    :caption "   " :data "PNG-COVER-2")
  (pm-image "/inline-pic.png" :roles '("public") :data "PNG-INLINE")
  (pm-image "/private-logo.png" :roles nil :data "PNG-PRIVATE-LOGO")
  (be-insert :authors '(:name "Donnie Cameron" :bio "Creator of Data UI.")
    "admin" :roles '("public"))
  (be-insert :authors '(:name "Secret Writer" :bio "Hidden bio.")
    "admin")
  (be-insert :tags '(:name "lisp") "admin" :roles '("public"))
  (be-insert :tags '(:name "seo") "admin" :roles '("public"))
  (be-insert :tags '(:name "evil</script>tag") "admin" :roles '("public"))
  (be-insert :posts
    '(:title "Full post" :author "Donnie Cameron" :owner "admin"
      :cover "/cover-captioned.png"
      :summary "Short summary." :body "Full post body."
      :tags ("lisp" "seo"))
    "admin" :roles '("public"))
  (be-insert :posts
    '(:title "Private author post" :author "Secret Writer" :owner "admin"
      :cover "/cover-blank-caption.png"
      :body "Private author body.")
    "admin" :roles '("public"))
  (be-insert :posts
    '(:title "No author post" :owner "admin"
      :body "See ![Diagram of a compiler](/p/files/images/inline-pic.png) here.")
    "admin" :roles '("public"))
  (be-insert :posts
    '(:title "Blank alt inline post"
      :body "See ![   ](/p/files/images/inline-pic.png) here.")
    "admin" :roles '("public"))
  (be-insert :posts
    '(:title "Plain text only post"
      :body "No images anywhere here.")
    "admin" :roles '("public"))
  (be-insert :posts
    '(:title "Escaped tag post" :author "Donnie Cameron"
      :body "Checking script escape."
      :tags ("evil</script>tag"))
    "admin" :roles '("public"))
  (be-insert :notes
    '(:title "Byline note" :byline "Guest Columnist"
      :topics " lisp , web,  lisp , ,  ai  "
      :body "Note body.")
    "admin" :roles '("public"))
  (be-insert :notes
    '(:title "Empty topics note" :byline "   " :topics " ,  , "
      :body "Blank metadata note.")
    "admin" :roles '("public"))
  (be-insert :untagged
    '(:title "Untagged item" :body "Has M2M tags but no :keywords-field."
      :tags ("lisp" "seo"))
    "admin" :roles '("public"))
  nil)

(defun pm-id (type-key field value)
  (be-id type-key `((,type-key ,field :eq ,value)) "admin"))

(defun pm-parse-json-ld (html)
  "Extract and parse the JSON-LD object from a rendered HTML document."
  (let* ((marker "<script type=\"application/ld+json\">")
         (start (search marker html))
         (end (and start (search "</script>" html :start2 start))))
    (when (and start end)
      (y:parse (subseq html (+ start (length marker)) end)))))

(defun pm-settings-with (&rest overrides)
  "Return a copy of *top-level-settings* with OVERRIDES applied in place
(no duplicate plist keys, so remf removes the sole entry)."
  (let ((copy (copy-list *top-level-settings*)))
    (loop for (k v) on overrides by #'cddr
      do (setf (getf copy k) v))
    copy))

(defun pm-http-json (path)
  "GET PATH via pp-http and return (values code parsed-json)."
  (let* ((r (pp-http path))
         (body (getf r :body))
         (text (if (stringp body) body (pp-http-text r))))
    (values (getf r :code) (y:parse text))))

(test pm-publisher-chrome-footer-jsonld-and-info
  (let* ((chrome (site-chrome))
         (footer-linked (render-site-footer chrome "/#/app" (public-types)))
         (footer-name-only
           (render-site-footer
             (list :title "Public Metadata Test"
               :publisher-name "Sinister & Code")
             "/#/app" (public-types)))
         (post-id (pm-id :posts :title "Full post"))
         (html (render-record-document :posts post-id :origin *pm-origin*))
         (ld (pm-parse-json-ld html))
         (pub (and ld (gethash "publisher" ld))))
    ;; site-chrome
    (is (equal "Sinister Code" (getf chrome :publisher-name)))
    (is (equal "https://sinistercode.com" (getf chrome :publisher-url)))
    (is (equal "/p/files/images/logo.png" (getf chrome :publisher-logo)))
    ;; Footer with URL
    (is (search " &middot; <a href=\"https://sinistercode.com\">Sinister Code</a>"
          footer-linked))
    ;; Footer name-only (escaped text, no publisher anchor)
    (is (search " &middot; Sinister &amp; Code" footer-name-only))
    (is (null (search "sinistercode.com" footer-name-only)))
    ;; JSON-LD Organization + absolute ImageObject logo
    (is-true pub)
    (is (equal "Organization" (gethash "@type" pub)))
    (is (equal "Sinister Code" (gethash "name" pub)))
    (is (equal "https://sinistercode.com" (gethash "url" pub)))
    (is (equal "ImageObject" (gethash "@type" (gethash "logo" pub))))
    (is (equal "http://public-metadata.test/p/files/images/logo.png"
          (gethash "url" (gethash "logo" pub))))
    ;; info-settings: present :publisher vs omitted when absent
    (let* ((settings (info-settings "admin"))
           (json (plist-to-json settings)))
      (is (equal '(:name "Sinister Code"
                   :url "https://sinistercode.com"
                   :logo "/p/files/images/logo.png")
            (getf settings :publisher)))
      (is (search "\"publisher\":{\"name\":\"Sinister Code\"" json)))
    (let ((*top-level-settings* (pm-settings-with :publisher nil)))
      (let* ((settings (info-settings "admin"))
             (json (plist-to-json settings)))
        (is (null (member :publisher (u:plist-keys settings))))
        (is (null (search "\"publisher\"" json)))))))

(test pm-public-info-favicon-wire
  ;; Guest on + logo declared -> favicon string present
  (multiple-value-bind (code obj) (pm-http-json "/api/public-info")
    (let ((res (gethash "result" obj)))
      (is (equal 200 code))
      (is (equal "/p/files/images/logo.png" (gethash "favicon" res)))))
  ;; Guest off -> favicon key omitted
  (let ((saved *top-level-settings*))
    (unwind-protect
        (progn
          (setf *top-level-settings* (pm-settings-with :guest-allowed nil))
          (multiple-value-bind (code obj) (pm-http-json "/api/public-info")
            (let ((res (gethash "result" obj)))
              (is (equal 200 code))
              (is (null (nth-value 1 (gethash "favicon" res)))))))
      (setf *top-level-settings* saved)))
  ;; No logo -> favicon key omitted
  (let ((saved *top-level-settings*))
    (unwind-protect
        (progn
          (setf *top-level-settings*
            (pm-settings-with :publisher '(:name "Sinister Code")))
          (multiple-value-bind (code obj) (pm-http-json "/api/public-info")
            (let ((res (gethash "result" obj)))
              (is (equal 200 code))
              (is (null (nth-value 1 (gethash "favicon" res)))))))
      (setf *top-level-settings* saved))))

(test pm-author-public-private-null-text-and-nil-time
  (let* ((author-id (pm-id :authors :name "Donnie Cameron"))
         (priv-author-id (pm-id :authors :name "Secret Writer"))
         (author-path (format nil "/p/authors/~a" author-id))
         (priv-author-path (format nil "/p/authors/~a" priv-author-id))
         (author-url (format nil "~a~a" *pm-origin* author-path))
         (full-id (pm-id :posts :title "Full post"))
         (priv-id (pm-id :posts :title "Private author post"))
         (null-id (pm-id :posts :title "No author post"))
         (note-id (pm-id :notes :title "Byline note"))
         (blank-note-id (pm-id :notes :title "Empty topics note"))
         (full-html (render-record-document :posts full-id :origin *pm-origin*))
         (priv-html (render-record-document :posts priv-id :origin *pm-origin*))
         (null-html (render-record-document :posts null-id :origin *pm-origin*))
         (note-html (render-record-document :notes note-id :origin *pm-origin*))
         (blank-note-html (render-record-document :notes blank-note-id
                            :origin *pm-origin*))
         (full-ld (pm-parse-json-ld full-html))
         (priv-ld (pm-parse-json-ld priv-html))
         (null-ld (pm-parse-json-ld null-html))
         (note-ld (pm-parse-json-ld note-html))
         (posts-rss (render-feed :posts :origin *pm-origin*))
         (notes-rss (render-feed :notes :origin *pm-origin*)))
    ;; Public author: linked byline, excluded from <dl>, JSON-LD Person + url,
    ;; article:author, RSS dc:creator; unrelated :owner still in <dl>
    (is (search (format nil "<span class=\"author\"><a href=\"~a\">Donnie Cameron</a></span>"
                  author-path)
          full-html))
    (is (null (search "<dt>Author</dt>" full-html)))
    (is (search "<dt>Owner</dt><dd>admin</dd>" full-html))
    (is (equal "Person" (gethash "@type" (gethash "author" full-ld))))
    (is (equal "Donnie Cameron" (gethash "name" (gethash "author" full-ld))))
    (is (equal author-url (gethash "url" (gethash "author" full-ld))))
    (is (search (format nil "<meta property=\"article:author\" content=\"~a\">"
                  author-url)
          full-html))
    (is (search "xmlns:dc=\"http://purl.org/dc/elements/1.1/\"" posts-rss))
    (is (search "<dc:creator>Donnie Cameron</dc:creator>" posts-rss))
    ;; Private author: unlinked span, no link to private author's row,
    ;; no url in JSON-LD, no article:author
    (is (search "<span class=\"author\">Secret Writer</span>" priv-html))
    (is (null (search priv-author-path priv-html)))
    (is (equal "Secret Writer" (gethash "name" (gethash "author" priv-ld))))
    (is (null (nth-value 1 (gethash "url" (gethash "author" priv-ld)))))
    (is (null (search "article:author" priv-html)))
    (is (search "<dc:creator>Secret Writer</dc:creator>" posts-rss))
    ;; NULL declared :author with populated :owner (:users): NO fallback
    (is (null (search "<span class=\"author\">" null-html)))
    (is (null (nth-value 1 (gethash "author" null-ld))))
    (is (null (search "article:author" null-html)))
    (is (null (search "<dc:creator>admin</dc:creator>" posts-rss)))
    ;; Plain-text :byline on :notes: unlinked span, excluded from scalar <dl>,
    ;; JSON-LD name only, RSS dc:creator
    (is (search "<span class=\"author\">Guest Columnist</span>" note-html))
    (is (null (search "<dt>Byline</dt>" note-html)))
    (is (equal "Guest Columnist" (gethash "name" (gethash "author" note-ld))))
    (is (null (nth-value 1 (gethash "url" (gethash "author" note-ld)))))
    (is (null (search "article:author" note-html)))
    (is (search "<dc:creator>Guest Columnist</dc:creator>" notes-rss))
    ;; Blank :byline: no author
    (is (null (search "<span class=\"author\">" blank-note-html)))
    ;; Latent render-meta-line nil-timestamp regression
    (is (equal "<p class=\"meta\"><span class=\"author\">Solo Author</span></p>"
          (render-meta-line :notes
            (list :record '(:byline "Solo Author") :created-at nil))))))

(test pm-keywords-m2m-csv-empty-negative-and-escape
  (let* ((full-id (pm-id :posts :title "Full post"))
         (null-id (pm-id :posts :title "No author post"))
         (esc-id (pm-id :posts :title "Escaped tag post"))
         (note-id (pm-id :notes :title "Byline note"))
         (blank-note-id (pm-id :notes :title "Empty topics note"))
         (untagged-id (pm-id :untagged :title "Untagged item"))
         (full-html (render-record-document :posts full-id :origin *pm-origin*))
         (null-html (render-record-document :posts null-id :origin *pm-origin*))
         (esc-html (render-record-document :posts esc-id :origin *pm-origin*))
         (note-html (render-record-document :notes note-id :origin *pm-origin*))
         (blank-note-html (render-record-document :notes blank-note-id
                            :origin *pm-origin*))
         (untagged-html (render-record-document :untagged untagged-id
                          :origin *pm-origin*))
         (full-ld (pm-parse-json-ld full-html))
         (null-ld (pm-parse-json-ld null-html))
         (note-ld (pm-parse-json-ld note-html))
         (blank-note-ld (pm-parse-json-ld blank-note-html))
         (untagged-ld (pm-parse-json-ld untagged-html))
         (posts-rss (render-feed :posts :origin *pm-origin*))
         (notes-rss (render-feed :notes :origin *pm-origin*))
         (untagged-rss (render-feed :untagged :origin *pm-origin*)))
    ;; M2M :tags on :posts
    (is (equal '("lisp" "seo") (gethash "keywords" full-ld)))
    (is (search "<meta property=\"article:tag\" content=\"lisp\">" full-html))
    (is (search "<meta property=\"article:tag\" content=\"seo\">" full-html))
    (is (null (search "name=\"keywords\"" full-html)))
    (is (search "<dt>Tags</dt><dd>lisp, seo</dd>" full-html))
    (is (search "<category>lisp</category>" posts-rss))
    (is (search "<category>seo</category>" posts-rss))
    ;; Comma-separated :topics on :notes (trimmed, blanks dropped, deduped)
    (is (equal '("lisp" "web" "ai") (gethash "keywords" note-ld)))
    (is (search "<meta property=\"article:tag\" content=\"lisp\">" note-html))
    (is (search "<meta property=\"article:tag\" content=\"web\">" note-html))
    (is (search "<meta property=\"article:tag\" content=\"ai\">" note-html))
    (is (null (search "name=\"keywords\"" note-html)))
    (is (search "<category>lisp</category><category>web</category><category>ai</category>"
          notes-rss))
    ;; Empty / NULL keywords omitted
    (is (null (nth-value 1 (gethash "keywords" null-ld))))
    (is (null (search "article:tag" null-html)))
    (is (null (nth-value 1 (gethash "keywords" blank-note-ld))))
    (is (null (search "article:tag" blank-note-html)))
    ;; Negative control: :untagged has M2M :tags but NO :keywords-field
    (is (null (nth-value 1 (gethash "keywords" untagged-ld))))
    (is (null (search "article:tag" untagged-html)))
    (is (null (search "<category>" untagged-rss)))
    (is (search "<dt>Tags</dt><dd>lisp, seo</dd>" untagged-html))
    ;; Script-closing escape in keyword
    (is (= 1 (length (re:all-matches-as-strings "</script>" esc-html))))
    (is (search "evil\\u003c/script>tag" esc-html))
    (is (search "<meta property=\"article:tag\" content=\"evil&lt;/script&gt;tag\">"
          esc-html))
    (is (search "<category>evil&lt;/script&gt;tag</category>" posts-rss))))

(test pm-head-tags-viewport-favicon-twitter-and-og-image-alt
  (let* ((root-html (render-root-index :origin *pm-origin*))
         (index-html (render-type-index :posts :origin *pm-origin*))
         (full-html (render-record-document :posts
                      (pm-id :posts :title "Full post") :origin *pm-origin*))
         (blank-cap-html (render-record-document :posts
                           (pm-id :posts :title "Private author post")
                           :origin *pm-origin*))
         (inline-alt-html (render-record-document :posts
                            (pm-id :posts :title "No author post")
                            :origin *pm-origin*))
         (inline-blank-html (render-record-document :posts
                              (pm-id :posts :title "Blank alt inline post")
                              :origin *pm-origin*))
         (plain-html (render-record-document :posts
                       (pm-id :posts :title "Plain text only post")
                       :origin *pm-origin*))
         (viewport "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">")
         (icon "<link rel=\"icon\" type=\"image/png\" href=\"/p/files/images/logo.png\">"))
    ;; viewport and favicon on root, type index, and record pages
    (dolist (doc (list root-html index-html full-html))
      (is (search viewport doc))
      (is (search icon doc)))
    ;; twitter:card: summary_large_image with image, summary without
    (is (search "<meta name=\"twitter:card\" content=\"summary_large_image\">"
          full-html))
    (is (search "<meta name=\"twitter:card\" content=\"summary_large_image\">"
          inline-alt-html))
    (is (search "<meta name=\"twitter:card\" content=\"summary\">" plain-html))
    (is (search "<meta name=\"twitter:card\" content=\"summary\">" root-html))
    (is (search "<meta name=\"twitter:card\" content=\"summary\">" index-html))
    ;; og:image:alt: figure caption, blank figure caption, inline alt, blank inline alt
    (is (search "<meta property=\"og:image:alt\" content=\"A glowing circuit board\">"
          full-html))
    (is (null (search "og:image:alt" blank-cap-html)))
    (is (search "<meta property=\"og:image:alt\" content=\"Diagram of a compiler\">"
          inline-alt-html))
    (is (null (search "og:image:alt" inline-blank-html)))
    (is (null (search "og:image:alt" plain-html)))))

(test pm-favicon-route-and-live-http
  ;; Claimed path
  (is-true (public-claimed-path-p "/favicon.ico"))
  ;; Direct public-route GET / HEAD / POST / 503
  (multiple-value-bind (status headers body kind)
    (public-route :get "/favicon.ico" :origin *pm-origin*)
    (is (equal 200 status))
    (is (eq :file kind))
    (is (equal "image/png" (getf body :content-type)))
    (is (equal "public, max-age=3600"
          (cdr (assoc "Cache-Control" headers :test #'equal))))
    (is (equal "nosniff"
          (cdr (assoc "X-Content-Type-Options" headers :test #'equal)))))
  (multiple-value-bind (status headers body kind)
    (public-route :head "/favicon.ico" :origin *pm-origin*)
    (declare (ignore headers body kind))
    (is (equal 200 status)))
  (multiple-value-bind (status headers body kind)
    (public-route :post "/favicon.ico" :origin *pm-origin*)
    (declare (ignore body kind))
    (is (equal 405 status))
    (is (equal "GET, HEAD" (cdr (assoc "Allow" headers :test #'equal)))))
  (let ((*compiled-model* nil))
    (multiple-value-bind (status headers body kind)
      (public-route :get "/favicon.ico" :origin *pm-origin*)
      (declare (ignore body kind))
      (is (equal 503 status))
      (is (equal "5" (cdr (assoc "Retry-After" headers :test #'equal))))))
  ;; Live HTTP GET / HEAD / POST on public logo
  (let* ((stored (pp-file-bytes (fs-path :images "/logo.png")))
         (r (pp-http "/favicon.ico"))
         (h (pp-http "/favicon.ico" :method :head))
         (p (pp-http "/favicon.ico" :method :post)))
    (is (equal 200 (getf r :code)))
    (is (equal "image/png" (pp-http-header r "Content-Type")))
    (is (equal "public, max-age=3600" (pp-http-header r "Cache-Control")))
    (is (equal "nosniff" (pp-http-header r "X-Content-Type-Options")))
    (is (equalp stored (getf r :body)))
    (is (equal 200 (getf h :code)))
    (is (equal "image/png" (pp-http-header h "Content-Type")))
    (is (zerop (length (getf h :body))))
    (is (equal 405 (getf p :code)))
    (is (equal "GET, HEAD" (pp-http-header p "Allow"))))
  ;; Live HTTP 404 cases: private logo, missing logo file, no logo, guest off
  (let ((saved *top-level-settings*))
    (unwind-protect
        (dolist (override
                  (list
                    (list :publisher
                      '(:name "P" :logo "/p/files/images/private-logo.png"))
                    (list :publisher
                      '(:name "P" :logo "/p/files/images/missing-logo.png"))
                    (list :publisher '(:name "P"))
                    (list :guest-allowed nil)))
          (setf *top-level-settings* saved)
          (setf *top-level-settings* (apply #'pm-settings-with override))
          (let ((r (pp-http "/favicon.ico")))
            (is (equal 404 (getf r :code)))
            (is (equal "no-store" (pp-http-header r "Cache-Control")))
            (is (equal "Not found" (pp-http-text r)))))
      (setf *top-level-settings* saved))))

;;
;; END Runtime, rendering, JSON-LD, RSS, favicon, and wire tests
;;
