;; Test fixture: a populated type whose table outlives the model's
;; edits.  Used by tests/schema-evolution-tests.lisp to verify that the
;; reload path (create-tables, on a fresh-process set-model and on
;; heal-model) adds the nullable columns a changed model declares and
;; reports the schema it leaves for hand SQL, without dropping a row.
;; The suite builds its richer models from this file: it reads it, adds
;; fields and types, compiles the result and installs it.
'(:title "Schema Evolution Test"
  :name "schema-evolution-test"
  :version "0.1"
  :domain "schema-evolution-test.demo.data-ui.com"
  :repl nil
  :types
  (:notes
    (:table t
      :create :auto :update :auto :delete :auto :display t
      :type-roles ("logged-in")
      :views (:main (:tables (:notes :authors)))
      :fields
      (:title
        (:type :text :identity t
          :ui (:label "Title" :widget :textbox)
          :source (:view :main :column :title :agg :first)
          :column t :not-null t :unique t)
        ;; Every SQL type a column can carry, each nullable with no
        ;; default: the shapes the add must leave NULL on existing rows.
        :body
        (:type :text
          :ui (:label "Body" :widget :textbox)
          :source (:view :main :column :body :agg :first)
          :column t)
        :secret
        (:type :password
          :ui (:label "Secret" :widget :textbox)
          :source (:view :main :column :secret :agg :first)
          :column t)
        :count
        (:type :integer
          :ui (:label "Count" :widget :textbox)
          :source (:view :main :column :count :agg :first)
          :column t)
        :weight
        (:type :real
          :ui (:label "Weight" :widget :textbox)
          :source (:view :main :column :weight :agg :first)
          :column t)
        :done
        (:type :boolean
          :ui (:label "Done" :widget :checkbox)
          :source (:view :main :column :done :agg :first)
          :column t)
        :token
        (:type :uuid
          :ui (:label "Token" :widget :textbox)
          :source (:view :main :column :token :agg :first)
          :column t)
        :due
        (:type :timestamp
          :ui (:label "Due" :widget :textbox)
          :source (:view :main :column :due :agg :first)
          :column t)
        :author
        (:type :text :target :authors
          :ui (:label "Author" :widget :search-select)
          :source (:view :main :table :authors :column :name
                   :agg :first)
          :source-all (:view :main :table :authors :column :name
                       :agg :list)
          :column t))
      :list-form (:fields t)
      :update-form (:fields t)
      :view-form (:fields t)
      :add-form (:fields t))

    :authors
    (:table t
      :create :auto :update :auto :delete :auto :display t
      :type-roles ("logged-in")
      :fields
      (:name
        (:type :text :identity t
          :ui (:label "Author" :widget :textbox)
          :source (:view :main :column :name :agg :first)
          :column t :not-null t :unique t))
      :list-form (:fields t)
      :update-form (:fields t)
      :view-form (:fields t)
      :add-form (:fields t))))
