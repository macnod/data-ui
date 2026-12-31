;; Purpose: Heading widget fixture — :widget :heading on two ordinary
;;   types (item "Heading widget on ordinary types"): :posts, the
;;   blog's shape, whose identity title is the heading, and :notes,
;;   a heading that is not identity, beside a :code identity field
;;   (the public-title ladder reads the heading first either way).
;;   Top level carries :guest-allowed t and the widened :api-roles so
;;   the public record page renders for the guest.
;; Author: Sofia (via loop-implement-plan)
;; Created: [2026-12-29 Tue]
;; Prompt: N/A (the item's canonical plan)
'(:title "Heading Test"
  :name "heading-test"
  :version "0.1"
  :domain "heading-test.demo.data-ui.com"
  ;; WARNING: :repl must be nil in production
  :repl nil
  :guest-allowed t
  :guest-auto nil
  :api-roles ("logged-in" "public")
  :landing-page :posts
  :types
  (:posts
    (:table t
      :create :auto :update :auto :delete :auto :display t
      :type-roles ("public")
      :views (:main (:tables (:posts)))
      :fields
      (:title
        (:type :text :identity t :not-null t
          :ui (:label "Title" :widget :heading :hide-label :view)
          :source (:view :main :column :title :agg :first)
          :column t)
       :body
        (:type :text
          :ui (:label "Body" :widget :markdown :hide-label t)
          :source (:view :main :column :body :agg :first)
          :column t))
      :list-form (:fields t)
      :update-form (:fields t)
      :add-form (:fields t)
      :view-form (:fields (:title :body)))

  ;; The heading is nullable here and is not the identity: a row
  ;; with a blank headline falls back to its :code on the public
  ;; record page's title ladder.
  :notes
    (:table t
      :create :auto :update :auto :delete :auto :display t
      :type-roles ("public")
      :views (:main (:tables (:notes)))
      :fields
      (:code
        (:type :text :identity t :not-null t
          :ui (:label "Code" :widget :textbox)
          :source (:view :main :column :code :agg :first)
          :column t)
       :headline
        (:type :text
          :ui (:label "Headline" :widget :heading)
          :source (:view :main :column :headline :agg :first)
          :column t)
       :body
        (:type :text
          :ui (:label "Body" :widget :markdown)
          :source (:view :main :column :body :agg :first)
          :column t))
      :list-form (:fields t)
      :update-form (:fields t)
      :add-form (:fields t)
      :view-form (:fields (:headline :body :code)))))
