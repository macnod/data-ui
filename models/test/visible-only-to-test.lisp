;; Fixture for the :visible-only-to tests (tests/visible-only-to-tests.lisp).
;; Guest login is on so the seeded guest is an authenticated caller of
;; /api/types (:api-roles admits public) and a reader of public note and
;; image rows.
'(:title "Visible Only To Test"
  :name "visible-only-to-test"
  :version "0.1"
  :domain "visible-only-to-test.demo.data-ui.com"
  ;; WARNING: :repl must be nil in production
  :repl t
  :guest-allowed t
  :api-roles ("logged-in" "public")
  :landing-page :models
  :types
  (:models
   (:table t
     :create :auto :update :auto :delete :auto :display t
     :type-roles ("public")
     :fields
     (:name
       (:type :text :identity t
         :ui (:label "Model" :widget :textbox)
         :validations (:required)
         :source (:view :main :column :name :agg :first)
         :column t :not-null t :unique t))
     :views (:main (:tables (:models)))
     :list-form (:fields (:name))
     :update-form (:fields (:name))
     :add-form (:fields (:name))
     :view-form (:fields (:name)))
   :notes
   (:table t
     :create :auto :update :auto :delete :auto :display t
     :type-roles ("note-writers" "public")
     :visible-only-to ("note-writers")
     :fields
     (:title
       (:type :text :identity t
         :ui (:label "Title" :widget :textbox)
         :validations (:required)
         :source (:view :main :column :title :agg :first)
         :column t :not-null t)
      :model
      (:type :text
        :ui (:label "Model" :widget :search-select)
        :target :models
        :source (:view :main :table :models :column :name :agg :first)
        :source-all (:view :models :table :models :column :name :agg :list)
        :column t :not-null t)
      :user
      (:type :text
        :autofill :user
        :force-sql-name "note_user"
        :ui (:label "Owner" :widget :textbox :read-only t)
        :target :users
        :source (:view :main :table :users :column :name :agg :first)
        :column t :not-null t)
      :body
      (:type :text
        :ui (:label "Body" :widget :textarea)
        :source (:view :main :column :body :agg :first)
        :column t))
     :views (:main (:tables (:notes :users :models))
             :models (:tables (:models)))
     :list-form (:fields (:title :model :user :body))
     :update-form (:fields t)
     :add-form (:fields (:title :model :body))
     :view-form (:fields (:title :body)))
   :directories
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
     :type-roles ("image-uploaders" "public")
     :visible-only-to ("image-uploaders")
     :views (:main (:tables (:images :users)))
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
        :source-all (:view :users :table :users :column :name :agg :list)
        :column t :not-null t))
     :list-form (:fields t)
     :update-form (:fields t)
     :view-form (:fields t)
     :add-form (:fields t))))
