;; Test fixture for authored image captions: the :ui :caption subkey
;; on :image / :image-list widgets and the "<field>-captions" record
;; sibling (a list of {name, caption} pairs). Used by
;; tests/caption-tests.lisp.
;;
;; :albums / :photos is the Model Bank :models / :images pair
;; (models/modelbank.lisp) without the file system: the image values
;; are plain strings (no uploads, no test serves a file), so a test
;; reads the captions straight off be-list / be-rec records.
;;
;; Three captioned fields, one per shape:
;;   :albums :gallery  — a one-to-many gallery sourced from :photos
;;                       (the supplying type is the :source :table)
;;   :albums :cover    — an own-row image (the caption is a sibling
;;                       text column of the owning type)
;;   :photos :image    — an own-row image on a :column nil field that
;;                       reads the identity column (the Model Bank
;;                       :images :name shape)
;;
;; Public-eligible (:guest-allowed t, the public role on both types,
;; no :tree, no view scope) so the guest reads and the public record
;; body can be exercised. Every :column t field spells out its
;; :source, as every fixture does.
'(:title "Captions Test"
  :name "captions-test"
  :version "0.1"
  :domain "captions-test.demo.data-ui.com"
  :repl nil
  :guest-allowed t
  :api-roles ("logged-in" "public")
  :types
  (:albums
    (:table t
      :create :auto :update :auto :delete :auto :display t
      :type-roles ("logged-in" "public")
      :views (:main (:tables (:albums :photos)))
      :fields
      (:title
        (:type :text :identity t
          :ui (:label "Title" :widget :textbox)
          :source (:view :main :column :title :agg :first)
          :column t :not-null t :unique t)
        :cover
        (:type :text :column t
          :source (:view :main :column :cover :agg :first)
          :ui (:label "Cover" :widget :image :caption :cover-caption))
        :cover-caption
        (:type :text :column t
          :source (:view :main :column :cover-caption :agg :first)
          :ui (:label "Cover caption" :widget :textbox))
        :gallery
        (:type :list
          :source (:view :main :table :photos :column :name
                    :agg :distinct)
          :ui (:label "Gallery" :widget :image-list
            :caption :caption)))
      :list-form (:fields t)
      :update-form (:fields t)
      :view-form (:fields t)
      :add-form (:fields t))

   :photos
    (:table t
      :create :auto :update :auto :delete :auto :display t
      :type-roles ("logged-in" "public")
      :views (:main (:tables (:photos :albums)))
      :fields
      (:name
        (:type :text :identity t
          :ui (:label "Name" :widget :textbox)
          :source (:view :main :column :name :agg :first)
          :column t :not-null t :unique t)
        :image
        (:type :text :column nil
          :source (:view :main :column :name :agg :first)
          :ui (:label "Image" :widget :image :caption :caption))
        :caption
        (:type :text :column t
          :source (:view :main :column :caption :agg :first)
          :ui (:label "Caption" :widget :textbox))
        :album
        (:type :text :target :albums :column t
          :source (:view :main :table :albums :column :title
                   :agg :first)
          :ui (:label "Album" :widget :search-select)))
       :list-form (:fields t)
       :update-form (:fields t)
       :view-form (:fields t)
       :add-form (:fields t))))