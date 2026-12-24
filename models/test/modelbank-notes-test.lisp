;; Purpose: Model Bank notes fixture (backlog item "Model Bank
;;   improvements"): the changed slice of models/modelbank.lisp (0.5),
;;   a :models type cut down to what the region and the gallery need
;;   and carrying the region on its view form; :images, :tags,
;;   :model-tags, :notes and :note-tags copied from the demo; and the
;;   Home and About pages over :pages. The demo's house roles are
;;   replaced by "logged-in" so the suite runs as admin. The seeder
;;   (mbn-seed-fixture) lives in tests/modelbank-notes-tests.lisp and
;;   must run after set-model (set-model seeds nothing).
;; Author: Sofia (via loop-implement-plan)
;; Created: 2026-12-23
;; Prompt: (see the backlog item "Model Bank improvements" and its plan,
;;   "Plan: Model Bank improvements")
'(:title "Model Bank Notes Test"
  :name "modelbank-notes-test"
  :version "0.1"
  :domain "modelbank-notes-test.demo.data-ui.com"
  :repl t
  :landing-page :home
  :types
  (:home
    (:page t
      :of :pages
      :filter ((:pages :slug :eq "home"))
      :type-roles ("logged-in")
      :view-form (:fields (:title :body))
      :fields (:title (:ui (:label "Title" :widget :heading
                           :hide-label t))
               :body (:ui (:widget :markdown :hide-label t))
               :slug (:ui (:label "Slug"))))

  :models
    (:table t
      :create :auto :update :auto :delete :auto :display t
      :type-roles ("logged-in")
      :default-sort (:name :asc)
      :views (:main (:tables (:models :images :users :model-tags :tags)))
      :fields
      (:name
        (:type :text :identity t :searchable t :sortable t
          :ui (:label "Model Name" :widget :textbox)
          :validations (:required)
          :source (:view :main :column :name :agg :first)
          :column t :not-null t :unique t)
       :user
        (:type :text
          :autofill :user
          :force-sql-name "model_user"
          :ui (:label "Owner" :widget :textbox :read-only t
               :filter-with :reference)
          :target :users
          :sortable t
          :source (:view :main :table :users :column :name :agg :first)
          :source-all (:table :users :column :name :agg :list)
          :column t :not-null t)
       :images
        (:type :list
          :ui (:label "Images" :widget :image-list)
          :source (:view :main :table :images :column :name :agg :distinct))
       :tags
        (:type :list
          :ui (:label "Tags" :widget :checkbox-list)
          :validations (:join-items-exist)
          :source (:view :main :table :tags :column :name :agg :distinct)
          :source-all (:view :tags :table :tags :column :name :agg :list)
          :join-table :model-tags))
      :list-form (:fields (:name :user :images :tags))
      :update-form (:fields t)
      :view-form (:fields t
                  :hide-list t
                  :children ((:type :notes
                              :via :model
                              :sort (:noted-at :desc))))
      :add-form (:fields (:name :tags)))

  :images
    (:table t
      :create :auto :update :auto :delete :auto :display t
      :tree t :is-leaf t :parent-type :directories :fs-backed t
      :type-roles ("logged-in")
      :default-sort (:name :asc)
      :views (:main (:tables (:images :users :models))
              :users (:tables (:users) :scope :user)
              :models (:tables (:models) :scope :user))
      :fields
      (:file
        ;; TODO: For :type :file, the validation :valid-file should exist
        ;;       The validation should allow for NIL, but should otherwise
        ;;       check that the file path is correct, that the directory
        ;;       exists, and that the file does not already exist.
        (:type :file
          :ui (:label "Select File" :widget :file)
          :validations (:required))
       :name
        (:type :text :identity t :path t :sortable t :searchable t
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
          :column t :not-null t)
       :model
        ;; Optional since 0.5: an image may belong to no model (the Model
        ;; Bank logo, an image a note embeds).
        (:type :text
          :force-sql-name "image_model"
          :ui (:label "Model" :widget :search-select)
          :target :models
          :source (:view :main :table :models :column :name :agg :first)
          :source-all (:view :models :table :models :column :name :agg :list)
          :column t :not-null nil))
      :list-form (:fields t)
      :update-form (:fields t)
      :view-form (:fields t)
      :add-form (:fields t))

  :tags
    (:table t
      :create :auto :update :auto :delete :auto :display t
      :type-roles ("logged-in")
      :default-sort (:name :asc)
      :views (:main (:tables (:tags)))
      :fields
      (:name
        (:type :text :identity t :sortable t :searchable t
          :ui (:label "Tag" :widget :textbox)
          :validations (:required)
          :source (:view :main :column :name :agg :first)
          :column t :not-null t :unique t)
       :description
        (:type :text
          :ui (:label "Description" :widget :markdown)
          :source (:view :main :column :description :agg :first)
          :column t))
      :list-form (:fields t)
      :update-form (:fields t)
      :view-form (:fields t)
      :add-form (:fields t))

  :model-tags
    (:table t :is-joiner t :internal t
      :fields
      (:reference (:target :models)
        :reference (:target :tags)))

  :notes
    (:table t
      :create :auto :update :auto :delete :auto :display t
      :type-roles ("logged-in")
      :default-sort (:noted-at :desc)
      :title-field :title
      :views (:main (:tables (:notes :users :models :note-tags :tags))
              :models (:tables (:models))
              :users (:tables (:users))
              :tags (:tables (:tags)))
      :fields
      (:title
        (:type :text :sortable t :searchable t
          :ui (:label "Title" :widget :textbox)
          :validations (:required (:max-length :max 120))
          :source (:view :main :column :title :agg :first)
          :column t :not-null t)
       :model
        (:type :text
          :force-sql-name "note_model"
          :ui (:label "Model" :widget :search-select
               :filter-with :reference)
          :target :models
          :on-delete :set-null
          :sortable t
          :source (:view :main :table :models :column :name :agg :first)
          :source-all (:view :models :table :models :column :name :agg :list)
          :column t :not-null nil)
       :user
        (:type :text
          :autofill :user
          :force-sql-name "note_user"
          :ui (:label "Owner" :widget :textbox :read-only t
               :filter-with :reference)
          :target :users
          :source (:view :main :table :users :column :name :agg :first)
          :source-all (:table :users :column :name :agg :list)
          :column t :not-null t)
       :noted-at
        (:type :timestamp :sortable t :default :now
          :ui (:label "Noted" :widget :date-time)
          :validations (:required)
          :source (:view :main :column :noted-at :agg :first)
          :column t :not-null t)
       :tags
        (:type :list
          :ui (:label "Tags" :widget :checkbox-list)
          :validations (:join-items-exist)
          :source (:view :main :table :tags :column :name :agg :distinct)
          :source-all (:view :tags :table :tags :column :name :agg :list)
          :join-table :note-tags)
       :summary
        (:type :text :searchable t
          :ui (:label "Summary" :widget :markdown)
          :validations ((:max-length :max 6000))
          :source (:view :main :column :summary :agg :first)
          :column t)
       :body
        (:type :text
          :ui (:label "Body" :widget :markdown)
          :source (:view :main :column :body :agg :first)
          :column t))
      :list-form (:fields (:title :model :user :tags :noted-at :summary))
      :update-form (:fields t)
      :view-form (:fields t)
      :add-form (:fields (:title :model :noted-at :tags :summary :body)))

  :note-tags
    (:table t :is-joiner t :internal t
      :fields
      (:reference (:target :notes)
        :reference (:target :tags)))

  :directories
    (:table t
      :create :auto :update :auto :delete :auto :display t
      :tree t :is-leaf nil :parent-type :directories :fs-backed t
      :type-roles ("logged-in")
      :default-sort (:name :asc)
      :views (:main (:tables (:directories)))
      :fields
      (:name
        (:type :text :identity t :path t :sortable t :searchable t
          :ui (:label "Directory" :widget :textbox)
          :validations (:required)
          :source (:view :main :column :name :agg :first)
          :column t :not-null t :unique t))
      :list-form (:fields t)
      :update-form (:fields t)
      :view-form (:fields t)
      :add-form (:fields t))

  :about
    (:page t
      :of :pages
      :filter ((:pages :slug :eq "about"))
      :type-roles ("logged-in")
      :view-form (:fields (:title :body))
      :fields (:title (:ui (:label "Title" :widget :heading
                           :hide-label t))
               :body (:ui (:widget :markdown :hide-label t))
               :slug (:ui (:label "Slug"))))

  ;; Admin view.

  :pages
    (:table t
      :create :auto :update :auto :delete :auto :display t
      :category :system
      :type-roles ("logged-in")
      :default-sort (:slug :asc)
      :fields
      (:slug
        (:type :text :identity t :sortable t :searchable t
          :ui (:label "Slug" :widget :textbox)
          :validations (:required)
          :source (:view :main :column :slug :agg :first)
          :column t :not-null t :unique t)
       :title
        (:type :text :sortable t
          :ui (:label "Title" :widget :textbox)
          :validations (:required)
          :source (:view :main :column :title :agg :first)
          :column t :not-null t)
       :body
        (:type :text
          :ui (:label "Body" :widget :markdown)
          :source (:view :main :column :body :agg :first)
          :column t))
      :list-form (:fields t)
      :update-form (:fields t)
      :view-form (:fields (:title :body))
      :add-form (:fields t))))
