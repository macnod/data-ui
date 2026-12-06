;; Test fixture for Media figures (E): images and files on a public
;; page. A miniature of the blog's agreed shape: an fs-backed :images
;; type whose name is the path and whose caption column captions a
;; post's gallery, and a :posts type whose gallery is the images that
;; reference the post (a one-to-many list), two markdown fields for
;; inline images, and an M2M tags list to prove the other list rows
;; still print. A second owner type, :articles, holds a :target cover
;; with a caption. Used by tests/public-pages-tests.lisp
;; (run-public-pages-media-tests).
;;
;; Each owner type holds one edge to :images (images.post,
;; articles.cover): ordered-xrefs joins a table through exactly one
;; relationship, so a :target image field on :posts beside the
;; gallery would leave one of them reading the other's join.
;;
;; :images takes uploads the way every demo image type does
;; (modelbank, books, parts, scenebook): :file holds the picked file,
;; :name is the :path t field behind the :file-path widget, and
;; :image is a mirror of the name column (:column nil) that draws
;; the thumbnail. The compiler rejects :widget :image on a :path t
;; field (valid-path-field-widget): that form can send no path, so
;; /api/upload fails.
'(:title "Media Figures Test"
  :name "media-figures-test"
  :version "0.1"
  :domain "media-figures-test.demo.data-ui.com"
  :repl nil
  :guest-allowed t
  :guest-auto nil
  :api-roles ("logged-in" "public")
  :landing-page :posts
  :types
  (:directories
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
      :type-roles ("public")
      :views (:main (:tables (:images :users :posts))
              :users (:tables (:users)))
      :fields
      (:image
        (:type :text
          :ui (:label "Image" :widget :image)
          :source (:view :main :column :name :agg :first)
          :column nil)
        :file
        (:type :file
          :ui (:label "Select File" :widget :file)
          :validations (:required))
        :name
        (:type :text :identity t :path t
          :ui (:label "File" :widget :file-path
               :directory-type :directories)
          :validations (:required)
          :source (:view :main :column :name :agg :first)
          :column t :not-null t :unique t)
        :caption
        (:type :text
          :ui (:label "Caption" :widget :textbox)
          :source (:view :main :column :caption :agg :first)
          :column t)
        :post
        (:type :text :target :posts
          :ui (:label "Post" :widget :search-select)
          :source (:view :main :table :posts :column :title :agg :first)
          :column t :not-null nil)
        :user
        (:type :text
          :autofill :user
          :force-sql-name "image_user"
          :ui (:label "Owner" :widget :textbox :read-only t)
          :target :users
          :source (:view :main :table :users :column :name :agg :first)
          :source-all (:view :users :table :users :column :name
                        :agg :list)
          :column t :not-null t))
      :list-form (:fields t)
      :update-form (:fields t)
      :view-form (:fields t)
      :add-form (:fields t))

    :posts
    (:table t
      :create :auto :update :auto :delete :auto :display t
      :type-roles ("public")
      :views (:main (:tables (:posts :images :post-tags :tags)))
      :fields
      (:title
        (:type :text :identity t
          :ui (:label "Title" :widget :textbox)
          :validations (:required)
          :source (:view :main :column :title :agg :first)
          :column t :not-null t :unique t)
        :summary
        (:type :text
          :ui (:label "Summary" :widget :markdown)
          :source (:view :main :column :summary :agg :first)
          :column t)
        :body
        (:type :text
          :ui (:label "Body" :widget :markdown)
          :validations (:required)
          :source (:view :main :column :body :agg :first)
          :column t :not-null t)
        :gallery
        (:type :list
          :source (:view :main :table :images :column :name
                    :agg :distinct)
          :ui (:label "Gallery" :widget :image-list
            :caption :caption))
        :tags
        (:type :list
          :ui (:label "Tags" :widget :checkbox-list)
          :validations (:join-items-exist)
          :source (:view :main :table :tags :column :name :agg :distinct)
          :source-all (:view :tags :table :tags :column :name :agg :list)
          :join-table :post-tags))
      :list-form (:fields (:title))
      :view-form (:fields (:title :summary :body :gallery :tags)
                  :hide-list t)
      :update-form (:fields (:title :summary :body :tags))
      :add-form (:fields (:title :summary :body :tags)))

    :articles
    (:table t
      :create :auto :update :auto :delete :auto :display t
      :type-roles ("public")
      :views (:main (:tables (:articles :images)))
      :fields
      (:title
        (:type :text :identity t
          :ui (:label "Title" :widget :textbox)
          :validations (:required)
          :source (:view :main :column :title :agg :first)
          :column t :not-null t :unique t)
        :cover
        (:type :text :target :images
          :ui (:label "Cover" :widget :image :caption :caption)
          :source (:view :main :table :images :column :name :agg :first)
          :source-all (:view :images :table :images :column :name
                        :agg :list)
          :column t :not-null nil)
        :body
        (:type :text
          :ui (:label "Body" :widget :markdown)
          :validations (:required)
          :source (:view :main :column :body :agg :first)
          :column t :not-null t))
      :list-form (:fields (:title))
      :view-form (:fields (:title :cover :body) :hide-list t)
      :update-form (:fields (:title :body :cover))
      :add-form (:fields (:title :body :cover)))

    :tags
    (:table t
      :create :auto :update :auto :delete :auto :display t
      :type-roles ("public")
      :views (:main (:tables (:tags)))
      :fields
      (:name
        (:type :text :identity t
          :ui (:label "Tag" :widget :textbox)
          :validations (:required)
          :source (:view :main :table :tags :column :name :agg :first)
          :column t :not-null t :unique t))
      :list-form (:fields (:name))
      :view-form (:fields (:name))
      :update-form (:fields (:name))
      :add-form (:fields (:name)))

    :post-tags
    (:table t :is-joiner t :internal t
      :fields
      (:reference (:target :posts)
        :reference (:target :tags)))))
