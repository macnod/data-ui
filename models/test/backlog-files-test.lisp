;; Test fixture for backlog file attachments (item "Files and
;; attachments for the backlog model"). Mirrors models/backlog.lisp at
;; fixture scale: guest-enabled, production role names, private root
;; :directories behind :category :system, fs-backed leaf :files with
;; :widget :image on its :path t :name field (post-"Upload on an image
;; path field", no mirror field), :caption + :description + :items
;; bidirectional M2M through :item-files, and :items carrying the
;; captioned :image-list :files field beside a sibling M2M arm (:tags
;; through :item-tags) to exercise fan-out deduplication.
'(:title "Backlog Files Test"
  :name "backlog-files-test"
  :version "0.1"
  :domain "backlog-files-test.demo.data-ui.com"
  :repl nil
  :guest-allowed t
  :guest-auto nil
  :api-roles ("logged-in" "public")
  :landing-page :items
  :new-roles (:backlog-agents ("create" "read" "update")
              :contributors ("read"))
  :types
  (:items
    (:table t
      :create :auto :update :auto :delete :auto :display t
      :type-roles ("backlog-agents" "contributors" "public")
      :default-sort (:title :asc)
      :views (:main (:tables (:items :item-tags :tags
                             :item-files :files))
              :tags (:tables (:tags)))
      :fields
      (:title
        (:type :text :identity t :sortable t :searchable t
          :ui (:label "Title" :widget :textbox)
          :validations (:required)
          :source (:view :main :column :title :agg :first)
          :column t :not-null t :unique t)
       :description
        (:type :text
          :ui (:label "Description" :widget :markdown)
          :source (:view :main :column :description :agg :first)
          :column t)
       :tags
        (:type :list :validations (:join-items-exist)
          :ui (:label "Tags" :widget :checkbox-list)
          :source (:view :main :table :tags :column :name :agg :distinct)
          :source-all (:view :tags :table :tags :column :name :agg :list)
          :join-table :item-tags)
       :files
        (:type :list :validations (:join-items-exist)
          :ui (:label "Files" :widget :image-list :caption :caption)
          :source (:view :main :table :files :column :name :agg :distinct)
          :join-table :item-files))
      :list-form (:fields (:title :tags))
      :update-form (:fields t)
      :view-form (:fields t :hide-list t)
      :add-form (:fields (:title :description :tags)))

   :tags
    (:table t
      :create :auto :update :auto :delete :auto :display t
      :type-roles ("backlog-agents" "contributors" "public")
      :default-sort (:name :asc)
      :views (:main (:tables (:tags)))
      :fields
      (:name
        (:type :text :identity t :sortable t :searchable t
          :ui (:label "Tag" :widget :textbox)
          :validations (:required)
          :source (:view :main :column :name :agg :first)
          :column t :not-null t :unique t))
      :list-form (:fields t) :update-form (:fields t)
      :view-form (:fields t) :add-form (:fields t))

   :files
    (:table t
      :create :auto :update :auto :delete :auto :display t
      :tree t :is-leaf t :parent-type :directories :fs-backed t
      :type-roles ("backlog-agents" "contributors")
      :default-sort (:name :asc)
      :views (:main (:tables (:files :item-files :items)))
      :fields
      (:file
        (:type :file
          :ui (:label "Select File" :widget :file)
          :validations (:required))
       :name
        (:type :text :identity t :path t :sortable t :searchable t
          :ui (:label "File" :widget :image
               :directory-type :directories
               :caption :caption)
          :validations (:required)
          :source (:view :main :column :name :agg :first)
          :column t :not-null t :unique t)
       :caption
        (:type :text :sortable t :searchable t
          :ui (:label "Caption" :widget :textbox)
          :source (:view :main :column :caption :agg :first)
          :column t)
       :description
        (:type :text
          :ui (:label "Description" :widget :markdown)
          :source (:view :main :column :description :agg :first)
          :column t)
       :items
        (:type :list
          :validations (:join-items-exist)
          :ui (:label "Items" :widget :checkbox-list)
          :source (:view :main :table :items :column :title :agg :distinct)
          :source-all (:table :items :column :title :agg :list)
          :join-table :item-files))
      :list-form (:fields (:name :caption :items :created-at :updated-at))
      :update-form (:fields (:file :name :caption :description :items))
      :view-form (:fields t)
      :add-form (:fields (:file :name :caption :description :items)))

   :directories
    (:table t
      :create :auto :update :auto :delete :auto :display t
      :category :system
      :tree t :is-leaf nil :parent-type :directories :fs-backed t
      :type-roles ("backlog-agents" "contributors")
      :default-sort (:name :asc)
      :views (:main (:tables (:directories)))
      :fields
      (:name
        (:type :text :identity t :path t :searchable t :sortable t
          :ui (:label "Directory" :widget :textbox)
          :validations (:required)
          :source (:view :main :column :name :agg :first)
          :column t :not-null t :unique t))
      :list-form (:fields t) :update-form (:fields t)
      :view-form (:fields t) :add-form (:fields t))

   :item-tags
    (:table t :is-joiner t :internal t
      :fields
      (:reference (:target :items)
        :reference (:target :tags)))

   :item-files
    (:table t :is-joiner t :internal t
      :fields
      (:reference (:target :items)
        :reference (:target :files)))))
