'(:title "Hydration Fanout" :name "hydration-fanout-test" :version "0.1"
  :domain "hydration-fanout-test.demo.data-ui.com" :repl nil
  :guest-allowed t :api-roles ("logged-in" "public")
  :types
  (:items
    (:table t :create :auto :update :auto :delete :auto :display t
     :type-roles ("logged-in" "public")
     :views (:main (:tables (:items :item-tags :tags :item-users :users
                              :photos :groups)))
     :fields
     (:name (:type :text :identity t :column t :not-null t :unique t
             :source (:view :main :column :name :agg :first)
             :sortable t :ui (:widget :textbox))
      :active (:type :boolean :column t :ui (:widget :checkbox)
               :source (:view :main :column :active :agg :first))
      :group (:type :text :target :groups :column t
              :source (:view :main :table :groups :column :name :agg :first)
              :ui (:widget :search-select))
      :tags (:type :list :ui (:widget :checkbox-list)
             :source (:view :main :table :tags :column :name :agg :distinct)
             :source-all (:view :tags :table :tags :column :name :agg :list)
             :join-table :item-tags)
      :assignees (:type :list :ui (:widget :checkbox-list)
                  :source (:view :main :table :users :column :name :agg :distinct)
                  :source-all (:view :users :table :users :column :name :agg :list)
                  :join-table :item-users)
      :gallery (:type :list :ui (:widget :image-list :caption :caption)
                :source (:view :main :table :photos :column :name :agg :distinct))
      :mine (:type :text :ui (:widget :textbox :read-only t)
             :source (:view :main :table :photos :column :name
                      :scope :user :agg :first))
      :copies (:type :integer :ui (:widget :textbox :read-only t)
               :source (:view :main :column :id :agg :count))
      :names (:type :list :ui (:widget :image-list)
              :source (:view :main :table :photos :column :name :agg :list))
      :points (:type :integer :ui (:widget :textbox :read-only t)
               :source (:view :main :table :photos :column :score :agg :sum))
      :mean (:type :real :ui (:widget :textbox :read-only t)
             :source (:view :main :table :photos :column :score :agg :avg)))
     :list-form (:fields (:name :active :group :tags :assignees :gallery
                          :mine :created-at :updated-at))
     :view-form (:fields (:name :group :gallery :mine :tags :assignees))
     :update-form (:fields (:name :group :tags :assignees :active))
     :add-form (:fields (:name :group :tags :assignees :active)))
   :tags (:table t :create :auto :update :auto :delete :auto :display t
          :type-roles ("logged-in" "public")
          :fields (:name (:type :text :column t :identity t :unique t
                          :source (:view :main :column :name :agg :first)
                          :not-null t :ui (:widget :textbox)))
          :add-form (:fields t) :update-form (:fields t)
          :list-form (:fields t) :view-form (:fields t))
   :groups (:table t :create :auto :update :auto :delete :auto :display t
            :type-roles ("logged-in" "public")
            :fields (:name (:type :text :column t :identity t :unique t
                            :source (:view :main :column :name :agg :first)
                            :not-null t :ui (:widget :textbox)))
            :add-form (:fields t) :update-form (:fields t)
            :list-form (:fields t) :view-form (:fields t))
   :photos (:table t :create :auto :update :auto :delete :auto :display t
            :type-roles ("logged-in" "public")
            :views (:main (:tables (:photos :items :users)))
            :fields (:name (:type :text :column t :ui (:widget :textbox)
                            :source (:view :main :column :name :agg :first))
                     :caption (:type :text :column t :ui (:widget :textbox)
                               :source (:view :main :column :caption :agg :first))
                     :score (:type :integer :column t :ui (:widget :textbox)
                             :source (:view :main :column :score :agg :first))
                     :item (:type :text :column t :target :items
                            :source (:view :main :table :items :column :name :agg :first)
                            :ui (:widget :search-select))
                     :user (:type :text :column t :target :users
                            :source (:view :main :table :users :column :name :agg :first)
                            :ui (:widget :search-select)))
            :add-form (:fields t) :update-form (:fields t)
            :list-form (:fields t) :view-form (:fields t))
   :item-tags (:table t :internal t :is-joiner t
               :fields (:reference (:target :items) :reference (:target :tags)))
   :item-users (:table t :internal t :is-joiner t
                :fields (:reference (:target :items) :reference (:target :users)))))
