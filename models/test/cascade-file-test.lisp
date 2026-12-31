;; Test fixture for the cascade-file suite (backlog item "Delete the
;; files of cascade-deleted file rows"): a filesystem under the
;; cascade-delete shape. The plain rows are :cf-parents → :cf-items (:parent
;; and :item are :target fields, cascade by default), and the files hang
;; off them: :directories is the non-leaf tree parenting itself (the
;; literal name add-root-fs-resources inserts the root under), and
;; :cf-photos and :cf-storyboards are fs-backed tree leaves sharing that
;; parent, so both store under the same scope, <doc-root>/directories/.
;;
;; The edges a database cascade follows to a file:
;;
;; - :cf-parents → :cf-items (item.parent) and :directories
;;   (directory.parent): a file can sit below a non-leaf that owns a
;;   path. A cascaded directory row never takes its folder — only the
;;   files of rows the cascade takes with it.
;; - :cf-parents, :cf-items, :users, :cf-photos and :directories →
;;   :cf-photos: a photo may point at a parent, an item, a user, another
;;   photo (a self edge, for the recursive-entry case) and a directory.
;;   The item target is forced to cf_photo_of_item, which is neither its
;;   field key (item) nor the column-name rule's default for it
;;   (cf_photo_item), so a collector that spells that column any way but
;;   the compiled :name-sql finds nothing there.
;; - :cf-storyboards points at :cf-parents with :on-delete :set-null: the
;;   file row that must survive its parent, beside the photos that go.
;;
;; Every FK field is nullable so a test seeds a row by its identity alone
;; and attaches the FK uuid afterwards with be-set-field-value (the
;; cascade-delete-test precedent). :cf-parents carries the suite's two
;; registered lifecycle hooks (tests/cascade-file-tests.lisp registers
;; them at load, so that file must be loaded before this model compiles):
;; :cft-refuse-delete, which signals for the one record named by
;; *cft-refuse*, and :cft-note-delete, which records its call.
'(:title "Cascade File Test"
  :name "cascade-file-test"
  :version "0.1"
  :domain "cascade-file-test.demo.data-ui.com"
  :repl nil
  :types
  (:cf-parents
    (:table t
      :create :auto :update :auto :delete :auto :display t
      :type-roles ("logged-in")
      :pre-delete (:cft-refuse-delete)
      :post-delete (:cft-note-delete)
      :views (:main (:tables (:cf-parents)))
      :fields
      (:name
        (:type :text :identity t
          :ui (:label "Name" :widget :textbox)
          :validations (:required)
          :source (:view :main :column :name :agg :first)
          :column t :not-null t :unique t))
      :list-form (:fields t)
      :update-form (:fields t)
      :view-form (:fields t)
      :add-form (:fields t))

    :cf-items
    (:table t
      :create :auto :update :auto :delete :auto :display t
      :type-roles ("logged-in")
      :views (:main (:tables (:cf-items :cf-parents)))
      :fields
      (:name
        (:type :text :identity t
          :ui (:label "Name" :widget :textbox)
          :validations (:required)
          :source (:view :main :column :name :agg :first)
          :column t :not-null t :unique t)
        :parent
        (:type :text :target :cf-parents
          :ui (:label "Parent" :widget :search-select)
          :source (:view :main :table :cf-parents :column :name
                    :agg :first)
          :column t))
      :list-form (:fields t)
      :update-form (:fields t)
      :view-form (:fields t)
      :add-form (:fields t))

    :directories
    (:table t
      :create :auto :update :auto :delete :auto :display t
      :tree t :is-leaf nil :parent-type :directories :fs-backed t
      :type-roles ("logged-in")
      :views (:main (:tables (:directories :cf-parents)))
      :fields
      (:name
        (:type :text :identity t :path t :sortable t
          :ui (:label "Directory" :widget :textbox)
          :validations (:required)
          :source (:view :main :column :name :agg :first)
          :column t :not-null t :unique t)
        :parent
        (:type :text :target :cf-parents
          :ui (:label "Parent" :widget :search-select)
          :source (:view :main :table :cf-parents :column :name
                    :agg :first)
          :column t))
      :list-form (:fields t)
      :update-form (:fields t)
      :view-form (:fields t)
      :add-form (:fields t))

    :cf-photos
    (:table t
      :create :auto :update :auto :delete :auto :display t
      :tree t :is-leaf t :parent-type :directories :fs-backed t
      :type-roles ("logged-in")
      :views (:main (:tables (:cf-photos :directories :cf-parents
                            :cf-items :users)))
      :fields
      (:file
        (:type :file
          :ui (:label "Select File" :widget :file)
          :validations (:required))
        :name
        (:type :text :identity t :path t :sortable t :searchable t
          :ui (:label "File" :widget :file-path
                :directory-type :directories)
          :validations (:required)
          :source (:view :main :column :name :agg :first)
          :column t :not-null t :unique t)
        :parent
        (:type :text :target :cf-parents
          :ui (:label "Parent" :widget :search-select)
          :source (:view :main :table :cf-parents :column :name
                    :agg :first)
          :column t)
        :item
        (:type :text :force-sql-name "cf_photo_of_item"
          :ui (:label "Item" :widget :search-select)
          :target :cf-items
          :source (:view :main :table :cf-items :column :name
                    :agg :first)
          :column t)
        :user
        (:type :text :target :users
          :ui (:label "User" :widget :search-select)
          :source (:view :main :table :users :column :name
                    :agg :first)
          :column t)
        :photo
        (:type :text :target :cf-photos
          :ui (:label "Photo" :widget :search-select)
          :source (:view :main :table :cf-photos :column :name
                    :agg :first)
          :column t)
        :directory
        (:type :text :target :directories
          :ui (:label "Directory" :widget :search-select)
          :source (:view :main :table :directories :column :name
                    :agg :first)
          :column t))
      :list-form (:fields t)
      :update-form (:fields t)
      :view-form (:fields t)
      :add-form (:fields t))

    :cf-storyboards
    (:table t
      :create :auto :update :auto :delete :auto :display t
      :tree t :is-leaf t :parent-type :directories :fs-backed t
      :type-roles ("logged-in")
      :views (:main (:tables (:cf-storyboards :cf-parents)))
      :fields
      (:file
        (:type :file
          :ui (:label "Select File" :widget :file)
          :validations (:required))
        :name
        (:type :text :identity t :path t :sortable t
          :ui (:label "Storyboard" :widget :file-path
                :directory-type :directories)
          :validations (:required)
          :source (:view :main :column :name :agg :first)
          :column t :not-null t :unique t)
        :parent
        (:type :text :target :cf-parents :on-delete :set-null
          :ui (:label "Parent" :widget :search-select)
          :source (:view :main :table :cf-parents :column :name
                    :agg :first)
          :column t))
      :list-form (:fields t)
      :update-form (:fields t)
      :view-form (:fields t)
      :add-form (:fields t))))
