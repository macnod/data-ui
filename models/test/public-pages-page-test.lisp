;; Test fixture for Public p rendering for page types (C):
;; one public ordinary type (:posts), one private content type
;; (:pages), and five page types covering the landing page (:home),
;; a second written public page (:about), an all-widgets page with no
;; :heading widget and markdown between two scalar runs (:colophon),
;; an unwritten public page (:contact), and a non-public page
;; (:script).
'(:title "Public Pages Page Test"
  :name "public-pages-page-test"
  :version "0.1"
  :domain "pp-page-test.demo.data-ui.com"
  :repl nil
  :guest-allowed t
  :guest-auto nil
  :api-roles ("logged-in" "public")
  :landing-page :home
  :types
  (:posts
    (:table t
      :create :auto :update :auto :delete :auto :display t
      :type-roles ("public")
      :views (:main (:tables (:posts)))
      :fields
      (:title
        (:type :text :identity t :not-null t
          :ui (:label "Title" :widget :textbox)
          :validations (:required)
          :source (:view :main :column :title :agg :first)
          :column t)
       :body
        (:type :text
          :ui (:label "Body" :widget :markdown)
          :source (:view :main :column :body :agg :first)
          :column t))
      :list-form (:fields (:title))
      :view-form (:fields (:title :body))
      :update-form (:fields t)
      :add-form (:fields t))

   :pages
    (:table t
      :create :auto :update :auto :delete :auto :display t
      :category :system
      :type-roles ("editor")
      :views (:main (:tables (:pages)))
      :fields
      (:slug
        (:type :text :identity t :not-null t
          :ui (:label "Slug" :widget :textbox)
          :validations (:required)
          :source (:view :main :column :slug :agg :first)
          :column t)
       :title
        (:type :text
          :ui (:label "Title" :widget :textbox)
          :source (:view :main :column :title :agg :first)
          :column t)
       :body
        (:type :text
          :ui (:label "Body" :widget :textarea)
          :source (:view :main :column :body :agg :first)
          :column t)
       :notes
        (:type :text
          :ui (:label "Notes" :widget :textarea)
          :source (:view :main :column :notes :agg :first)
          :column t)
       :snippet
        (:type :text
          :ui (:label "Snippet" :widget :code)
          :source (:view :main :column :snippet :agg :first)
          :column t)
       :level
        (:type :text
          :ui (:label "Level" :widget :textbox)
          :source (:view :main :column :level :agg :first)
          :column t)
       :rating
        (:type :integer
          :ui (:label "Rating" :widget :stars)
          :source (:view :main :column :rating :agg :first)
          :column t)
       :published
        (:type :boolean
          :ui (:label "Published" :widget :checkbox)
          :source (:view :main :column :published :agg :first)
          :column t))
      :list-form (:fields t)
      :add-form (:fields t)
      :update-form (:fields t)
      :view-form (:fields t))

   :home
    (:page t
      :of :pages
      :filter ((:pages :slug :eq "home"))
      :type-roles ("public")
      :view-form (:fields (:title :body))
      :fields (:title (:ui (:label "Title" :widget :heading
                           :hide-label t))
               :body (:ui (:widget :markdown :hide-label t))))

   :about
    (:page t
      :of :pages
      :filter ((:pages :slug :eq "about"))
      :type-roles ("public")
      :view-form (:fields (:title :body))
      :fields (:title (:ui (:label "Title" :widget :heading
                           :hide-label t))
               :body (:ui (:widget :markdown :hide-label t))))

   :colophon
    (:page t
      :hide-tab t
      :of :pages
      :filter ((:pages :slug :eq "colophon")
               (:pages :published :eq t))
      :type-roles ("public")
      :view-form (:fields (:title :rating :notes :body :snippet :level
                           :published))
      :fields (:title (:ui (:label "Title" :widget :textbox))
               :rating (:ui (:label "Rating" :widget :stars))
               :notes (:ui (:label "Notes" :widget :textarea))
               :body (:ui (:widget :markdown :hide-label t))
               :snippet (:ui (:label "Snippet" :widget :code
                             :hide-label t))
               :level (:ui (:label "Level" :widget :select
                             :options ("basic" "advanced")))
               :published (:ui (:label "Published" :widget :checkbox))))

   :contact
    (:page t
      :of :pages
      :filter ((:pages :slug :eq "contact"))
      :type-roles ("public")
      :view-form (:fields (:title :body))
      :fields (:title (:ui (:label "Title" :widget :heading
                           :hide-label t))
               :body (:ui (:widget :markdown :hide-label t))))

   :script
    (:page t
      :of :pages
      :filter ((:pages :slug :eq "script"))
      :type-roles ("editor")
      :view-form (:fields (:title :body))
      :fields (:title (:ui (:label "Title" :widget :heading
                           :hide-label t))
               :body (:ui (:widget :markdown :hide-label t))))))
