;; Test fixture for the :html widget, the stylesheet slot and the
;; selector contract (backlog item "HTML widget, stylesheet slot, and
;; CSS selectors"). Built beside public-pages-test.lisp, whose public
;; :directories / :images pair it copies so a fragment's media goes
;; through the real public file route.
;;
;; - :pages is private content (the editor role writes it). :body is
;;   an HTML source column (:widget :html); :intro is a plain text
;;   column; :notes is Markdown.
;; - :home is the landing page: a public, body-only view — no
;;   :heading widget, the fragment's own <h1> is the headline — pinned
;;   by slug over :pages.
;; - :welcome is the plain-source overlay variant: the page overlay
;;   declares :widget :html on :intro, whose own column is plain text
;;   (a projection may read as HTML; the write policy never follows
;;   the overlay).
;; - :manual is the Markdown-only page with no :heading widget: it
;;   keeps the type label as its headline.
;; - :examples are the public, mixed Markdown / HTML records with M2M
;;   tags (the :post-tags shape), searchable and sortable.
;; - :snippets have an HTML identity field.
;; - :drafts are the private controls: a required HTML field on a
;;   type that publishes nothing; :memos :draft is a plain textarea
;;   that writes through into it (the one write path into an HTML
;;   column that bypasses the type's hooks).
;; The same fixture serves tests/html-widget-tests.lisp (compiled
;; under "html-widget-test"); the sanitizer and CSS grammars have no
;; database and run on test-model.
'(:title "HTML Widget Test"
  :name "html-widget-test"
  :version "0.1"
  :domain "hw-test.demo.data-ui.com"
  :repl nil
  :guest-allowed t
  :guest-auto t
  :api-roles ("logged-in" "public")
  :landing-page :home
  :types
  (:directories
    (:table t
      :create :auto :update :auto :delete :auto :display t
      :tree t :is-leaf nil :parent-type :directories :fs-backed t
      :type-roles ("public")
      :views (:main (:tables (:directories)))
      :fields
      (:name
        (:type :text :identity t :path t
          :ui (:label "Directory" :widget :textbox)
          :validations (:required)
          :source (:view :main :column :name :agg :first)
          :column t :not-null t :unique t))
      :list-form (:fields t)
      :update-form (:fields t)
      :view-form (:fields t)
      :add-form (:fields t))

   :images
    (:table t
      :create :auto :update :auto :delete :auto :display t
      :tree t :is-leaf t :parent-type :directories :fs-backed t
      :type-roles ("public")
      :views (:main (:tables (:images :users))
              :users (:tables (:users)))
      :fields
      (:file
        (:type :file
          :ui (:label "Select File" :widget :file)
          :validations (:required))
        :name
        (:type :text :identity t :path t
          :ui (:label "Image" :widget :image
               :directory-type :directories)
          :validations (:required)
          :source (:view :main :column :name :agg :first)
          :column t :not-null t :unique t)
        :user
        (:type :text
          :autofill :user
          :force-sql-name "image_user"
          :ui (:label "Owner" :widget :textbox :read-only t)
          :target :users
          :source (:view :main :table :users :column :name :agg :first)
          :source-all (:view :users :table :users :column :name
                       :agg :list)
          :column t :not-null t))
      :list-form (:fields t)
      :update-form (:fields t)
      :view-form (:fields t)
      :add-form (:fields t))

   :pages
    (:table t
      :create :auto :update :auto :delete :auto :display t
      :category :system
      :type-roles ("hw-editor")
      :views (:main (:tables (:pages)))
      :fields
      (:slug
        (:type :text :identity t :not-null t :unique t
          :ui (:label "Slug" :widget :textbox)
          :validations (:required)
          :source (:view :main :column :slug :agg :first)
          :column t :not-null t :unique t)
       :title
        (:type :text :not-null t
          :ui (:label "Title" :widget :textbox)
          :validations (:required)
          :source (:view :main :column :title :agg :first)
          :column t :not-null t)
       ;; the HTML source column
       :body
        (:type :text
          :ui (:label "Body" :widget :html)
          :source (:view :main :column :body :agg :first)
          :column t)
       ;; a plain text column the :welcome overlay projects as HTML
       :intro
        (:type :text
          :ui (:label "Intro" :widget :textarea)
          :source (:view :main :column :intro :agg :first)
          :column t)
       :notes
        (:type :text
          :ui (:label "Notes" :widget :markdown)
          :source (:view :main :column :notes :agg :first)
          :column t))
      :list-form (:fields (:slug :title))
      :add-form (:fields t)
      :update-form (:fields t)
      :view-form (:fields (:title :body :intro :notes)))

   ;; The landing page: body only, the label hidden, no :heading
   ;; widget — the fragment supplies its own headline.
   :home
    (:page t
      :of :pages
      :filter ((:pages :slug :eq "home"))
      :type-roles ("public")
      :view-form (:fields (:body))
      :fields (:body (:ui (:widget :html :hide-label t))))

   ;; The plain-source overlay variant: the overlay's widget makes a
   ;; plain text column read as HTML.
   :welcome
    (:page t
      :hide-tab t
      :of :pages
      :filter ((:pages :slug :eq "welcome"))
      :type-roles ("public")
      :view-form (:fields (:intro))
      :fields (:intro (:ui (:widget :html :hide-label t))))

   ;; The Markdown-only page with no :heading widget.
   :manual
    (:page t
      :hide-tab t
      :of :pages
      :filter ((:pages :slug :eq "manual"))
      :type-roles ("public")
      :view-form (:fields (:notes))
      :fields (:notes (:ui (:widget :markdown :hide-label t))))

   :examples
    (:table t
      :create :auto :update :auto :delete :auto :display t
      :type-roles ("public")
      :views (:main (:tables (:examples :users :example-tags :tags)))
      :fields
      (:title
        (:type :text :identity t
          :ui (:label "Title" :widget :textbox)
          :validations (:required)
          :source (:view :main :column :title :agg :first)
          :column t :not-null t :unique t :sortable t :searchable t)
       :summary
        (:type :text
          :ui (:label "Summary" :widget :markdown)
          :searchable t
          :source (:view :main :column :summary :agg :first)
          :column t)
       :detail
        (:type :text
          :ui (:label "Detail" :widget :html)
          :source (:view :main :column :detail :agg :first)
          :column t)
       :tags
        (:type :list
          :ui (:label "Tags" :widget :checkbox-list)
          :validations (:join-items-exist)
          :source (:view :main :table :tags :column :name :agg :distinct)
          :source-all (:view :tags :table :tags :column :name :agg :list)
          :join-table :example-tags)
       :author
        (:type :text :target :users
          :ui (:label "Author" :widget :textbox :read-only t)
          :source (:view :main :table :users :column :name :agg :first)
          :source-all (:view :users :table :users :column :name
                       :agg :list)
          :column t :not-null nil
          :autofill :user))
      :list-form (:fields (:title :summary :detail :tags))
      :view-form (:fields (:title :summary :detail :tags :author))
      :update-form (:fields (:title :summary :detail :tags))
      :add-form (:fields (:title :summary :detail :tags)))

   :tags
    (:table t
      :create :auto :update :auto :delete :auto :display t
      :type-roles ("public")
      :views (:main (:tables (:tags)))
      :fields
      (:name
        (:type :text :identity t
          :ui (:label "Tag" :widget :textbox)
          :validations (:required)
          :source (:view :main :table :tags :column :name :agg :first)
          :column t :not-null t :unique t))
      :list-form (:fields (:name))
      :view-form (:fields (:name))
      :update-form (:fields (:name))
      :add-form (:fields (:name)))

   :example-tags
    (:table t :is-joiner t :internal t
      :fields
      (:reference (:target :examples)
        :reference (:target :tags)))

   ;; The private controls: an HTML field on a type no guest reads,
   ;; required, so a value that cleans to nothing fails :required.
   ;; Its identity is the memo it belongs to — the write-through
   ;; destination of :memos :draft.
   :drafts
    (:table t
      :create :auto :update :auto :delete :auto :display t
      :type-roles ("hw-editor")
      :views (:main (:tables (:drafts :memos)))
      :fields
      (:memo
        (:type :text :target :memos
          :ui (:label "Memo" :widget :search-select)
          :source (:view :main :table :memos :column :name :agg :first)
          :source-all (:view :memos :table :memos :column :name
                       :agg :list)
          :column t :not-null t :identity t)
       :body
        (:type :text
          :ui (:label "Body" :widget :html)
          :validations (:required)
          :source (:view :main :column :body :agg :first)
          :column t))
      :list-form (:fields (:memo :body))
      :view-form (:fields (:memo :body))
      :update-form (:fields (:memo :body))
      :add-form (:fields (:memo :body)))

   ;; A plain textarea that writes through into the HTML field above:
   ;; the upsert bypasses :drafts' lifecycle hooks, so it is the one
   ;; write path into an HTML column the appended sanitizer never
   ;; sees (execute-write-to cleans the value itself).
   :memos
    (:table t
      :create :auto :update :auto :delete :auto :display t
      :type-roles ("hw-editor")
      :views (:main (:tables (:memos :drafts)))
      :fields
      (:name
        (:type :text :identity t
          :ui (:label "Name" :widget :textbox)
          :validations (:required)
          :source (:view :main :column :name :agg :first)
          :column t :not-null t :unique t)
       :draft
        (:type :text
          :ui (:label "Draft" :widget :textarea)
          :source (:view :main :table :drafts :column :body :agg :first)
          :write-to (:table :drafts :memo :this :body :value)))
      :list-form (:fields (:name))
      :view-form (:fields (:name :draft))
      :update-form (:fields (:name :draft))
      :add-form (:fields (:name :draft)))

       ;; An HTML field that is the type's identity and required: two
    ;; sources with one canonical form are one row (be-insert's identity
    ;; match reads the sanitized value), and a source that cleans to
    ;; nothing fails :required on insert.
   :snippets
    (:table t
      :create :auto :update :auto :delete :auto :display t
      :type-roles ("hw-editor")
      :views (:main (:tables (:snippets)))
      :fields
      (        :body
        (:type :text :identity t :unique t
          :ui (:label "Body" :widget :html)
          :validations (:required)
          :source (:view :main :column :body :agg :first)
          :column t :not-null t))
      :list-form (:fields (:body))
      :view-form (:fields (:body))
      :update-form (:fields (:body))
      :add-form (:fields (:body)))))
