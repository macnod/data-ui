;; Test fixture for Author, publisher, favicon (G): top-level :publisher,
;; type-level :author-field (singular FK to :authors on :posts, plain
;; :type :text on :notes), type-level :keywords-field (M2M :tags on :posts,
;; comma-separated :type :text on :notes), :untagged negative control (has
;; M2M :tags with no :keywords-field and no :author-field), and :images
;; with :caption for og:image:alt and /favicon.ico. Uses only built-in
;; hooks (no test-only :button actions) so corpus-wide fixture tests
;; compile it cleanly.
'(:title "Public Metadata Test"
  :publisher (:name "Sinister Code"
              :url "https://sinistercode.com"
              :logo "/p/files/images/logo.png")
  :name "public-metadata-test"
  :version "0.1"
  :domain "pm-test.demo.data-ui.com"
  :repl nil
  :guest-allowed t
  :guest-auto nil
  :api-roles ("logged-in" "public")
  :landing-page :posts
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
      (:image
        (:type :text
          :ui (:label "Image" :widget :image)
          :source (:view :main :column :name :agg :first)
          :column nil)
        :file
        (:type :file
          :ui (:label "Select File" :widget :file)
          :validations (:required))
        :name
        (:type :text :identity t :path t
          :ui (:label "File" :widget :file-path
               :directory-type :directories)
          :validations (:required)
          :source (:view :main :column :name :agg :first)
          :column t :not-null t :unique t)
        :caption
        (:type :text
          :ui (:label "Caption" :widget :textbox)
          :source (:view :main :column :caption :agg :first)
          :column t)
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

   :authors
    (:table t
      :create :auto :update :auto :delete :auto :display t
      :type-roles ("public")
      :views (:main (:tables (:authors)))
      :fields
      (:name
        (:type :text :identity t
          :ui (:label "Name" :widget :textbox)
          :validations (:required)
          :source (:view :main :column :name :agg :first)
          :column t :not-null t :unique t)
        :bio
        (:type :text
          :ui (:label "Bio" :widget :markdown)
          :source (:view :main :column :bio :agg :first)
          :column t))
      :list-form (:fields (:name))
      :view-form (:fields (:name :bio))
      :update-form (:fields (:name :bio))
      :add-form (:fields (:name :bio)))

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

   :post-tags
    (:table t :is-joiner t :internal t
      :fields
      (:reference (:target :posts)
        :reference (:target :tags)))

   :posts
    (:table t
      :create :auto :update :auto :delete :auto :display t
      :type-roles ("public")
      :author-field :author
      :keywords-field :tags
      :views (:main (:tables (:posts :authors :users :post-tags :tags :images))
               :authors (:tables (:authors))
               :users (:tables (:users))
               :tags (:tables (:tags))
               :images (:tables (:images)))
      :fields
      (:title
        (:type :text :identity t
          :ui (:label "Title" :widget :textbox)
          :validations (:required)
          :source (:view :main :column :title :agg :first)
          :column t :not-null t :unique t :sortable t)
        :author
        (:type :text :target :authors
          :ui (:label "Author" :widget :search-select)
          :source (:view :main :table :authors :column :name :agg :first)
          :source-all (:view :authors :table :authors :column :name
                       :agg :list)
          :column t :not-null nil)
        :owner
        (:type :text :target :users
          :ui (:label "Owner" :widget :textbox :read-only t)
          :source (:view :main :table :users :column :name :agg :first)
          :source-all (:view :users :table :users :column :name
                       :agg :list)
          :column t :not-null nil)
        :cover
        (:type :text :target :images
          :ui (:label "Cover" :widget :image :caption :caption)
          :source (:view :main :table :images :column :name :agg :first)
          :source-all (:view :images :table :images :column :name
                       :agg :list)
          :column t :not-null nil)
        :summary
        (:type :text
          :ui (:label "Summary" :widget :markdown)
          :source (:view :main :column :summary :agg :first)
          :column t)
        :body
        (:type :text
          :ui (:label "Body" :widget :markdown)
          :validations (:required)
          :source (:view :main :column :body :agg :first)
          :column t :not-null t)
        :tags
        (:type :list
          :ui (:label "Tags" :widget :checkbox-list)
          :validations (:join-items-exist)
          :source (:view :main :table :tags :column :name :agg :distinct)
          :source-all (:view :tags :table :tags :column :name :agg :list)
          :join-table :post-tags))
      :list-form (:fields (:title :author :created-at))
      :view-form (:fields (:title :author :owner :cover :summary :body :tags)
                  :hide-list t)
      :update-form (:fields (:title :author :owner :cover :summary :body :tags))
      :add-form (:fields (:title :author :owner :cover :summary :body :tags)))

   :notes
    (:table t
      :create :auto :update :auto :delete :auto :display t
      :type-roles ("public")
      :author-field :byline
      :keywords-field :topics
      :views (:main (:tables (:notes)))
      :fields
      (:title
        (:type :text :identity t
          :ui (:label "Title" :widget :textbox)
          :validations (:required)
          :source (:view :main :column :title :agg :first)
          :column t :not-null t :unique t)
        :byline
        (:type :text
          :ui (:label "Byline" :widget :textbox)
          :source (:view :main :column :byline :agg :first)
          :column t)
        :topics
        (:type :text
          :ui (:label "Topics" :widget :textbox)
          :source (:view :main :column :topics :agg :first)
          :column t)
        :body
        (:type :text
          :ui (:label "Body" :widget :markdown)
          :validations (:required)
          :source (:view :main :column :body :agg :first)
          :column t :not-null t))
      :list-form (:fields (:title :byline :topics))
      :view-form (:fields (:title :byline :topics :body))
      :update-form (:fields (:title :byline :topics :body))
      :add-form (:fields (:title :byline :topics :body)))

   :untagged-tags
    (:table t :is-joiner t :internal t
      :fields
      (:reference (:target :untagged)
        :reference (:target :tags)))

   :untagged
    (:table t
      :create :auto :update :auto :delete :auto :display t
      :type-roles ("public")
      :views (:main (:tables (:untagged :untagged-tags :tags))
               :tags (:tables (:tags)))
      :fields
      (:title
        (:type :text :identity t
          :ui (:label "Title" :widget :textbox)
          :validations (:required)
          :source (:view :main :column :title :agg :first)
          :column t :not-null t :unique t)
        :body
        (:type :text
          :ui (:label "Body" :widget :markdown)
          :validations (:required)
          :source (:view :main :column :body :agg :first)
          :column t :not-null t)
        :tags
        (:type :list
          :ui (:label "Tags" :widget :checkbox-list)
          :validations (:join-items-exist)
          :source (:view :main :table :tags :column :name :agg :distinct)
          :source-all (:view :tags :table :tags :column :name :agg :list)
          :join-table :untagged-tags))
      :list-form (:fields (:title :tags))
      :view-form (:fields (:title :body :tags))
      :update-form (:fields (:title :body :tags))
      :add-form (:fields (:title :body :tags)))))
