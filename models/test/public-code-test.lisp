;; Test fixture for "Code does not render correctly in /p/": one
;; public ordinary type whose View form puts the two
;; whitespace-preserving widgets beside a plain control, after a
;; markdown body — :model (:widget :code), :patch (:widget :code
;; with :hide-label t), :notes (:widget :textarea), and :level
;; (:widget :textbox) — so the record document's scalar <dl> can be
;; pinned row by row. Only the manual link is a scalar row: the demo
;; URL appears beside the title.
'(:title "Public Code Test"
  :name "public-code-test"
  :version "0.3"
  :domain "pp-code-test.demo.data-ui.com"
  :repl nil
  :guest-allowed t
  :guest-auto nil
  :api-roles ("logged-in" "public")
  :types
  (:snippets
    (:table t
      :create :auto :update :auto :delete :auto :display t
      :type-roles ("public")
      :featured-link-field :demo-url
      :views (:main (:tables (:snippets)))
      :fields
      (:name
        (:type :text :identity t :not-null t
          :ui (:label "Name" :widget :textbox)
          :validations (:required)
          :source (:view :main :column :name :agg :first)
          :column t)
       :body
        (:type :text
          :ui (:label "Body" :widget :markdown)
          :source (:view :main :column :body :agg :first)
          :column t)
       :demo-url
        (:type :text
          :ui (:label "Application" :widget :link :open-label "Try & explore")
          :source (:view :main :column :demo-url :agg :first)
          :column t)
       :manual
        (:type :text
          :ui (:label "Manual" :widget :link)
          :source (:view :main :column :manual :agg :first)
          :column t)
       :model
        (:type :text
          :ui (:label "Model Code" :widget :code)
          :source (:view :main :column :model :agg :first)
          :column t)
       :patch
        (:type :text
          :ui (:label "Patch" :widget :code :hide-label t)
          :source (:view :main :column :patch :agg :first)
          :column t)
       :notes
        (:type :text
          :ui (:label "Notes" :widget :textarea)
          :source (:view :main :column :notes :agg :first)
          :column t)
       :level
        (:type :text
          :ui (:label "Level" :widget :textbox)
          :source (:view :main :column :level :agg :first)
          :column t))
      :list-form (:fields (:name :demo-url))
      :view-form (:fields (:name :body :demo-url :manual :model :patch
                           :notes :level))
      :update-form (:fields t)
      :add-form (:fields t))))
