;; Purpose: Fixture for the "New business types" suite
;;   (tests/articles-tests.lisp): the Articles / Pages / Help-page
;;   block the Data UI Business model gains, at fixture scale.
;;   :articles carries a :type :timestamp :default :now field
;;   (:posted) — the reserved default that stamps the moment of the
;;   insert when the Add form sends no value — beside a required
;;   authors list, tags and a captioned gallery; :pages is an
;;   Admin-category content type that refuses deletes; :help projects
;;   the help row. :authors, :tags, :directories and :images are
;;   stand-ins for the app's own types. Every type is granted to
;;   "logged-in" in place of the app's "business-team".
;; Author: Sofia (via loop-implement-plan)
;; Created: 2026-12-17
;; Prompt: (see the backlog item "New business types" and its plan,
;;   "Plan: New business types")
'(:title "Articles Test"
  :name "articles-test"
  :version "0.1"
  :domain "articles-test.demo.data-ui.com"
  :repl nil
  :types
  (:authors
    (:table t
      :create :auto :update :auto :delete :auto :display t
      :type-roles ("logged-in")
      :fields
      (:name
        (:type :text :identity t
          :ui (:label "Name" :widget :textbox)
          :validations (:required)
          :source (:view :main :column :name :agg :first)
          :column t :not-null t :unique t))
      :list-form (:fields (:name))
      :add-form (:fields (:name))
      :update-form (:fields (:name))
      :view-form (:fields (:name)))

   :tags
    (:table t
      :create :auto :update :auto :delete :auto :display t
      :type-roles ("logged-in")
      :fields
      (:name
        (:type :text :identity t
          :ui (:label "Tag" :widget :textbox)
          :validations (:required)
          :source (:view :main :column :name :agg :first)
          :column t :not-null t :unique t))
      :list-form (:fields (:name))
      :add-form (:fields (:name))
      :update-form (:fields (:name))
      :view-form (:fields (:name)))

   :directories
    (:table t
      :create :auto :update :auto :delete :auto :display t
      :tree t :is-leaf nil :parent-type :directories :fs-backed t
      :type-roles ("logged-in")
      :views (:main (:tables (:directories)))
      :fields
      (:name
        (:type :text :identity t :path t
          :ui (:label "Directory" :widget :textbox)
          :validations (:required)
          :source (:view :main :column :name :agg :first)
          :column t :not-null t :unique t))
      :list-form (:fields (:name))
      :add-form (:fields (:name))
      :update-form (:fields (:name))
      :view-form (:fields (:name)))

   :images
    (:table t
      :create :auto :update :auto :delete :auto :display t
      :tree t :is-leaf t :parent-type :directories :fs-backed t
      :type-roles ("logged-in")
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
       :caption
        (:type :text
          :ui (:label "Caption" :widget :textbox)
          :source (:view :main :column :caption :agg :first)
          :column t))
      :list-form (:fields (:name :caption))
      :add-form (:fields (:file :name :caption))
      :update-form (:fields (:file :name :caption))
      :view-form (:fields (:name :caption)))

   :articles
    (:table t
      :create :auto :update :auto :delete :auto :display t
      :type-roles ("logged-in")
      :default-sort (:posted :desc)
      :page-description "
Post what worked: how-tos, lessons, and AI conversations worth reusing.
Give an article a title someone would search for. Leave the summary blank
until one is written, and leave Posted empty to date it now."
      :views (:main (:tables (:articles :article-authors :article-tags
                              :article-images :authors :tags :images)))
      :fields
      (:title
        (:type :text :identity t :sortable t :searchable t
          :ui (:label "Title" :widget :textbox)
          :validations (:required (:max-length :max 200))
          :source (:view :main :column :title :agg :first)
          :column t :not-null t :unique t)
       :authors
        (:type :list :validations (:required :join-items-exist)
          :ui (:label "Authors" :widget :checkbox-list
               :help "Select everyone, human or AI, who made a significant
contribution to this article.")
          :source (:view :main :table :authors :column :name :agg :distinct)
          :source-all (:table :authors :column :name :agg :list)
          :join-table :article-authors)
       :summary
        (:type :text :searchable t
          :ui (:label "Summary" :widget :textarea
               :help "Optional. At most 1,000 characters.")
          :validations ((:max-length :max 1000))
          :source (:view :main :column :summary :agg :first)
          :column t)
       :body
        (:type :text :not-null t :searchable t
          :ui (:label "Body" :widget :markdown)
          :validations (:required)
          :source (:view :main :column :body :agg :first)
          :column t)
       :posted
        (:type :timestamp :default :now :not-null t :sortable t
          :ui (:label "Posted" :widget :date-time
               :help "Defaults to now; change it to backdate.")
          :source (:view :main :column :posted :agg :first)
          :column t)
       :images
        (:type :list :validations (:join-items-exist)
          :ui (:label "Attach images" :widget :checkbox-list)
          :source (:view :main :table :images :column :name :agg :distinct)
          :source-all (:table :images :column :name :agg :list)
          :join-table :article-images)
       :gallery
        (:type :list
          :ui (:label "Images" :widget :image-list :caption :caption)
          :source (:view :main :table :images :column :name :agg :distinct))
       :tags
        (:type :list :validations (:join-items-exist)
          :ui (:label "Tags" :widget :checkbox-list)
          :source (:view :main :table :tags :column :name :agg :distinct)
          :source-all (:table :tags :column :name :agg :list)
          :join-table :article-tags))
      :list-form (:fields (:title :authors :summary :gallery :tags :posted))
      :add-form (:fields (:title :authors :summary :body :images
                         :tags :posted))
      :update-form (:fields (:title :authors :summary :body :images :gallery
                            :tags :posted))
      :view-form (:fields (:title :authors :posted :gallery :summary :body
                           :tags)
                  :hide-list t))

   :article-authors
    (:table t :is-joiner t :internal t
      :fields (:reference (:target :articles)
               :reference (:target :authors)))
   :article-tags
    (:table t :is-joiner t :internal t
      :fields (:reference (:target :articles)
               :reference (:target :tags)))
   :article-images
    (:table t :is-joiner t :internal t
      :fields (:reference (:target :articles)
               :reference (:target :images)))

   :pages
    (:table t
      :create :auto :update :auto :delete nil :display t
      :category :system
      :type-roles ("logged-in")
      :default-sort (:slug :asc)
      :fields
      (:slug (:type :text :identity t :sortable t :searchable t
              :ui (:label "Slug" :widget :textbox)
              :validations (:required)
              :source (:view :main :column :slug :agg :first)
              :column t :not-null t :unique t)
       :title (:type :text :sortable t
               :ui (:label "Title" :widget :textbox)
               :validations (:required)
               :source (:view :main :column :title :agg :first)
               :column t :not-null t)
       :body (:type :text
              :ui (:label "Body" :widget :markdown)
              :source (:view :main :column :body :agg :first)
              :column t))
      :list-form (:fields (:slug :title))
      :add-form (:fields (:slug :title :body))
      :update-form (:fields (:title :body))
      :view-form (:fields (:title :body)))

   :help
    (:page t
      :of :pages
      :filter ((:pages :slug :eq "help"))
      :type-roles ("logged-in")
      :view-form (:fields (:title :body))
      :fields (:title (:ui (:label "Title" :widget :heading :hide-label t))
               :body (:ui (:widget :markdown :hide-label t))))))
