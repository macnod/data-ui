;; Fixture for the :type-roles reconcile tests
;; (tests/type-roles-reconcile-tests.lisp). :posts declares three roles
;; so one can be tightened away while two remain; :post-tags is an
;; internal joiner, which never gets a type resource.
'(:title "Type Roles Reconcile Test"
  :name "type-roles-reconcile-test"
  :version "0.1"
  :domain "type-roles-reconcile-test.demo.data-ui.com"
  ;; WARNING: :repl must be nil in production
  :repl t
  :landing-page :posts
  :types
  (:posts
   (:table t
     :create :auto :update :auto :delete :auto :display t
     :type-roles ("post-writers" "post-readers" "public")
     :fields
     (:name
       (:type :text :identity t
         :ui (:label "Post" :widget :textbox)
         :validations (:required)
         :source (:view :main :column :name :agg :first)
         :column t :not-null t :unique t)
      :tags
      (:type :list
        :ui (:label "Tags" :widget :checkbox-list)
        :source (:view :main :table :tags :column :name :agg :distinct)
        :source-all (:view :tags :table :tags :column :name :agg :list)
        :join-table :post-tags))
     :views (:main (:tables (:posts :post-tags :tags))
             :tags (:tables (:tags)))
     :list-form (:fields (:name :tags))
     :update-form (:fields (:name :tags))
     :add-form (:fields (:name :tags))
     :view-form (:fields (:name :tags)))
   :tags
   (:table t
     :create :auto :update :auto :delete :auto :display t
     :type-roles ("post-writers")
     :fields
     (:name
       (:type :text :identity t
         :ui (:label "Tag" :widget :textbox)
         :validations (:required)
         :source (:view :main :column :name :agg :first)
         :column t :not-null t :unique t))
     :views (:main (:tables (:tags)))
     :list-form (:fields (:name))
     :update-form (:fields (:name))
     :add-form (:fields (:name))
     :view-form (:fields (:name)))
   :post-tags
   (:table t :is-joiner t :internal t
     :fields
     (:reference (:target :posts)
       :reference (:target :tags)))))
