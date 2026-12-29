;;
;; Model Bank
;;
;; Track, share, copy, rate, create, and deploy models to production.
;;
;; - Create: Enter the code for a model.
;;
;; - Generate: Enter a short, plain-English description of the model, and use
;;   the Generate button to have an AI generate the model code for you.
;;
;; - Check: Press the Check button to compile the model code in the form
;;   without deploying it. The verdict appears beside the button; nothing is
;;   saved.
;;
;; - Application: Enter the public demo URL for the Try the application
;;   link in View and on the public page. Leave it blank for a private app.
;;
;; - Canonical: Tick Canonical on a model whose code is committed in
;;   the repository as models/<name>.lisp. The repository is the source
;;   of that code, and the row is a mirror brought back to it after
;;   every deploy. Leave it unticked for a regular model, whose row is
;;   the code's only home. The field's help text says the same.
;;
;; - Deploy: Press the Deploy button to compile your model and put it into
;;   production.
;;
;; - Rate: Rate models and sort them by average rating.
;;
;; - Tags: Tag models with a topic or a kind of app, and narrow the gallery
;;   by a tag. Any models-user can create, rename and delete tags, and can
;;   tag a model they can edit; guest reads them.
;;
;; - Notes: Attach a note to a model to record each change to it. A model's
;;   notes are listed under the model (open a model to read them), and a
;;   note's model is optional: a note about several models, or none, stands
;;   on its own in the Notes tab. A note carries images through the image
;;   syntax of its Markdown body; upload the image on the Images tab first,
;;   with or without a model, and paste the file URL the Images list copies.
;;
;; - Pages: A Home page (the landing tab) and an About page, each a page
;;   type projecting one row of :pages (Admin view), chosen by its slug.
;;   Write the page on the Pages tab; until its row exists the tab says so.
;;
;; For Deploy, you must be a member of the deployer role (granted by
;; admin only). Being a member of models-user does not allow deploying.
;;
;; For Generate, you must be a member of the ai-user role.
;;
;; Check needs no special role: any user who is allowed to edit a model can
;; check it.
;;
;; For Generate to work, you must provide a secret ("secrets" tab in the
;; Settings section) with the name llm-config and a value that looks like this:
;;     :url "https://api.z.ai/api/coding/paas/v4/chat/completions"
;;     :model "glm-5.3"
;;     :api-key "XXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXX"
;;
'(:title "Model Bank"
   :name "modelbank"
   :version "0.9"
   :domain "modelbank-p.demo.data-ui.com"
   :domain-stg "modelbank.demo.data-ui.com"
   ;; WARNING: :repl must be nil in production
   :repl t
   ;; Petting-zoo guest surface (D1): passwordless guest login; guest
   ;; reaches the app-level endpoints via "public" in :api-roles, and
   ;; the built-in type-roles overlays below open :users / :roles /
   ;; :permissions to guest reads; "public" on every user-defined type
   ;; opens the gallery itself (row visibility stays per-record).
   :guest-allowed t
  :guest-auto nil
   :api-roles ("logged-in" "public")
   :landing-page :home
   :new-roles (:ai-user ("read") :deployer ("read"))
   :types
   (;; Home strip, declaration order = tab order.

     :home
     (:page t
       :of :pages
       :filter ((:pages :slug :eq "home"))
       :type-roles ("public")
       :view-form (:fields (:title :body))
       :fields (:title (:ui (:label "Title" :widget :heading
                             :hide-label t))
                :body (:ui (:widget :markdown :hide-label t))
                :slug (:ui (:label "Slug"))))

     :models
     (:table t
       :create :auto :update :auto :delete :auto :display t
       :type-roles ("models-user" "public")
       :default-sort (:name :asc)
       :featured-link-field :app-url
       :views (:main (:tables (:models :images :ratings :users
                               :model-tags :tags))
               :tags (:tables (:tags)))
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
         :description
         (:type :text :searchable t
           :ui (:label "Model Description" :widget :markdown)
           :source (:view :main :column :description :agg :first)
           :column t :not-null nil :unique nil)
         :app-url
         (:type :text
           :ui (:label "Application" :widget :link
                :open-label "Try the application"
                :help "Full public demo URL. Leave blank for private apps.")
           :source (:view :main :column :app-url :agg :first)
           :column t :not-null nil)
         :canonical
         (:type :boolean :default :false
           :ui (:label "Canonical" :widget :checkbox
                :help "Tick this for a **canonical model**: one whose code
is committed in the Data UI repository as `models/<name>.lisp`. The
repository is the source of that code, and the row here is only a
mirror of it, brought back to the repository's code after every deploy.
So editing the code of a canonical row achieves nothing: the next
deployment overwrites it. Leave it unticked for a **regular model**,
which lives only here. Its row is the code's only home, and Deploy Model
ships exactly what the row holds.")
           :source (:view :main :column :canonical :agg :first)
           :column t)
         :model
         (:type :text :searchable t
           :ui (:label "Model Code" :widget :code)
           :source (:view :main :column :model :agg :first)
           :column t :not-null nil :unique nil)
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
           :join-table :model-tags)
         :rating
         (:type :integer
           :ui (:label "My Rating" :widget :stars)
           :validations ((:in-range :min 1 :max 5))
           :source (:view :main :table :ratings :column :rating
                    :scope :user :agg :first)
           :write-to (:table :ratings
                       :model :this
                       :user :user
                       :rating :value))
         :average-rating
         (:type :real
           :ui (:label "Rating" :widget :stars :read-only t :precision 1)
           :source (:view :main :table :ratings :column :rating
                    :agg :avg))
         :check
         (:type :button
           :ui (:label "Check" :widget :button)
           :action (:check-model :field :model))
         :deploy
         (:type :button
           :ui (:label "Deploy Model" :widget :button)
           :action (:deploy-model :field :model))
         :generate
         (:type :button
           :ui (:label "Generate Model" :widget :button)
           :action (:generate-model :description-field :description
                                    :model-field :model)))
       :list-form (:fields (:name :user :description :canonical :model
                             :images :tags :average-rating))
       :update-form (:fields t)
       :view-form (:fields t
                   :hide-list t
                   :children ((:type :notes
                               :via :model
                               :sort (:noted-at :desc))))
       :add-form (:fields (:name :description :app-url :canonical :model
                            :images :tags :rating)))

     :images
     (:table t
       :create :auto :update :auto :delete :auto :display t
       :tree t :is-leaf t :parent-type :directories :fs-backed t
       :type-roles ("models-user" "public")
       :visible-only-to ("models-user")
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

     :ratings
     (:table t
       :create :auto :update :auto :delete :auto :display t
       :type-roles ("models-user" "public")
       :views (:main (:tables (:ratings :models :users))
                :models (:tables (:models))
                :users (:tables (:users) :scope :user))
       :fields
       (:model
         (:type :text :identity t
           :force-sql-name "rating_model"
           :ui (:label "Model" :widget :search-select)
           :target :models
           :source (:view :main :table :models :column :name :agg :first)
           :source-all (:view :models :table :models :column :name :agg :list)
           :column t :not-null t)
         :user
         (:type :text :identity t
           :autofill :user
           :force-sql-name "rating_user"
           :ui (:label "User" :widget :textbox :read-only t)
           :target :users
           :source (:view :main :table :users :column :name :agg :first)
           :source-all (:view :users :table :users :column :name :agg :list)
           :column t :not-null t)
         :rating
         (:type :integer
           :ui (:label "Rating" :widget :stars)
           :validations ((:in-range :min 1 :max 5))
           :source (:view :main :table :ratings :column :rating :agg :first)
           :column t))
       :list-form (:fields t)
       :update-form (:fields t)
       :view-form (:fields t)
       :add-form (:fields t))

     :tags
     (:table t
       :create :auto :update :auto :delete :auto :display t
       :type-roles ("models-user" "public")
       :visible-only-to ("models-user")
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
       :type-roles ("models-user" "public")
       :visible-only-to ("models-user")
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

     :hot-models
     (:rollup t
       :grain :models
       :type-roles ("models-user" "public")
       :filter ((:ratings :created-at :last-days 30))
       :views (:main (:tables (:models :ratings)))
       :list-form (:fields t)
       :fields
       (:name
         (:source (:view :main :table :models :column :name :agg :first)
           :sortable t
           :ui (:label "Model"))
         :recent-ratings
         (:type :integer
           :source (:view :main :table :ratings :column :id :agg :count)
           :sortable t
           :ui (:label "Ratings (Last 30 Days)"))
         :recent-avg
         (:type :real
           :source (:view :main :table :ratings :column :rating :agg :avg)
           :sortable t
           :ui (:label "Ratings Average (Last 30 Days)"
             :widget :stars))))

     :top-contributors
     (:rollup t
       :grain :users
       :type-roles ("models-user" "public")
       :views (:main (:tables (:users :models)))
       :list-form (:fields t)
       :fields
       (:name
         (:source (:view :main :table :users :column :name :agg :first)
           :sortable t
           :ui (:label "User"))
         :model-count
         (:type :integer
           :source (:view :main :table :models :column :id :agg :count)
           :sortable t
           :ui (:label "Models"))))

     :directories
     (:table t
       :create :auto :update :auto :delete :auto :display t
       :tree t :is-leaf nil :parent-type :directories :fs-backed t
       :type-roles ("directories-user" "public")
       :visible-only-to ("directories-user")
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
       :type-roles ("public")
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
       :type-roles ("models-user")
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
       :add-form (:fields t))

     ;; Petting-zoo D1 overlays: guest reads the built-in account /
     ;; role / permission lists (tier identity stays visible; :settings
     ;; stays structurally unreachable — guest is never granted the
     ;; settings role). add-type-roles reconciles each type resource to
     ;; the model at every start, so the overlays attach whenever they
     ;; are declared.
     :users (:type-roles ("logged-in" "public" "user-creator"))
     :roles (:type-roles ("logged-in" "public" "role-creator"))
     :permissions (:type-roles ("logged-in" "public" "permission-creator"))))
