;; Purpose: Fixture for the "Business improvements" suite
;;   (tests/people-registry-tests.lisp): the people-registry block the
;;   Data UI Business model gains, at fixture scale — contact tags
;;   (:contact-tags), people named on notes (:note-contacts) and the
;;   bidirectional item roster (:item-contacts, written from the item
;;   and from the contact). :authors, :tags, :note-kinds, :images,
;;   :plans, :opportunities and :articles are stand-ins for the app's
;;   own types. :items :opportunity is kept on purpose: its foreign key
;;   is the edge a mis-ordered :tables list joins a roster through.
;;   :items carries the :images / :gallery pair the app's items
;;   carry, so one item fans out on every arm at once. Every type is
;;   granted to "logged-in" in place of the app's "business-team".
;;   notes.title is :identity t here alone, so the suite resolves a
;;   note by name; the app's own notes title carries no :identity.
;; Author: Sofia (via loop-implement-plan)
;; Created: 2026-12-23
;; Prompt: (see the backlog item "Business improvements" and its plan,
;;   "Plan: Business improvements")
'(:title "People Registry Test"
  :name "people-registry-test"
  :version "0.1"
  :domain "people-registry-test.demo.data-ui.com"
  :repl nil
  :types
  (:authors
    (:table t :create :auto :update :auto :delete :auto :display t
     :type-roles ("logged-in")
     :fields
     (:name (:type :text :identity t :column t :not-null t :unique t
             :ui (:label "Name" :widget :textbox)
             :source (:view :main :column :name :agg :first)))
     :list-form (:fields (:name))
     :add-form (:fields (:name))
     :update-form (:fields (:name))
     :view-form (:fields (:name)))

   :tags
    (:table t :create :auto :update :auto :delete :auto :display t
     :type-roles ("logged-in")
     :fields
     (:name (:type :text :identity t :column t :not-null t :unique t
             :ui (:label "Tag" :widget :textbox)
             :source (:view :main :column :name :agg :first)))
     :list-form (:fields (:name))
     :add-form (:fields (:name))
     :update-form (:fields (:name))
     :view-form (:fields (:name)))

   :note-kinds
    (:table t :create :auto :update :auto :delete :auto :display t
     :type-roles ("logged-in")
     :fields
     (:name (:type :text :identity t :column t :not-null t :unique t
             :ui (:label "Kind" :widget :textbox)
             :source (:view :main :column :name :agg :first)))
     :list-form (:fields (:name))
     :add-form (:fields (:name))
     :update-form (:fields (:name))
     :view-form (:fields (:name)))

   :images
    (:table t :create :auto :update :auto :delete :auto :display t
     :type-roles ("logged-in")
     :fields
     (:name (:type :text :identity t :column t :not-null t :unique t
             :ui (:label "Image" :widget :textbox)
             :source (:view :main :column :name :agg :first))
      :caption (:type :text :column t
                :ui (:label "Caption" :widget :textbox)
                :source (:view :main :column :caption :agg :first)))
     :list-form (:fields (:name :caption))
     :add-form (:fields (:name :caption))
     :update-form (:fields (:name :caption))
     :view-form (:fields (:name :caption)))

   :opportunities
    (:table t :create :auto :update :auto :delete :auto :display t
     :type-roles ("logged-in")
     :views (:main (:tables (:opportunities :opportunity-contacts :contacts)))
     :fields
     (:title (:type :text :identity t :column t :not-null t :unique t
              :ui (:label "Title" :widget :textbox)
              :source (:view :main :column :title :agg :first))
      :contacts (:type :list :validations (:join-items-exist)
                 :ui (:label "Contacts" :widget :checkbox-list)
                 :source (:view :main :table :contacts :column :name
                          :agg :distinct)
                 :source-all (:table :contacts :column :name :agg :list)
                 :join-table :opportunity-contacts))
     :list-form (:fields (:title :contacts))
     :add-form (:fields (:title :contacts))
     :update-form (:fields (:title :contacts))
     :view-form (:fields (:title :contacts)))

   :plans
    (:table t :create :auto :update :auto :delete :auto :display t
     :type-roles ("logged-in")
     :views (:main (:tables (:plans :item-plans :items)))
     :fields
     (:title (:type :text :identity t :column t :not-null t :unique t
              :ui (:label "Title" :widget :textbox)
              :source (:view :main :column :title :agg :first))
      :items (:type :list :validations (:join-items-exist)
              :ui (:label "Items" :widget :checkbox-list)
              :source (:view :main :table :items :column :title
                       :agg :distinct)
              :source-all (:table :items :column :title :agg :list)
              :join-table :item-plans))
     :list-form (:fields (:title :items))
     :add-form (:fields (:title :items))
     :update-form (:fields (:title :items))
     :view-form (:fields (:title :items)))

   :items
    (:table t :create :auto :update :auto :delete :auto :display t
     :type-roles ("logged-in")
     :views (:main (:tables (:items :item-tags :tags :item-authors :authors
                              :item-plans :plans :opportunities
                              :item-contacts :contacts :item-images :images)))
     :fields
     (:title (:type :text :identity t :column t :not-null t :unique t
              :ui (:label "Title" :widget :textbox)
              :source (:view :main :column :title :agg :first))
      :opportunity (:type :text :target :opportunities :column t :sortable t
                    :ui (:label "Opportunity" :widget :select)
                    :source (:view :main :table :opportunities :column
                             :title :agg :first)
                    :source-all (:table :opportunities :column :title
                                 :agg :list))
      :tags (:type :list :validations (:join-items-exist)
             :ui (:label "Tags" :widget :checkbox-list)
             :source (:view :main :table :tags :column :name :agg :distinct)
             :source-all (:table :tags :column :name :agg :list)
             :join-table :item-tags)
      :contributors (:type :list :validations (:join-items-exist)
                     :ui (:label "Contributors" :widget :checkbox-list)
                     :source (:view :main :table :authors :column :name
                              :agg :distinct)
                     :source-all (:table :authors :column :name :agg :list)
                     :join-table :item-authors)
      :plans (:type :list :validations (:join-items-exist)
              :ui (:label "Plans" :widget :checkbox-list)
              :source (:view :main :table :plans :column :title
                       :agg :distinct)
              :source-all (:table :plans :column :title :agg :list)
              :join-table :item-plans)
      :images (:type :list :validations (:join-items-exist)
              :ui (:label "Attach images" :widget :checkbox-list)
              :source (:view :main :table :images :column :name
                       :agg :distinct)
              :source-all (:table :images :column :name :agg :list)
              :join-table :item-images)
      :gallery (:type :list
             :ui (:label "Images" :widget :image-list :caption :caption)
             :source (:view :main :table :images :column :name :agg :distinct))
      :contacts (:type :list :validations (:join-items-exist)
                 :ui (:label "Roster" :widget :checkbox-list)
                 :source (:view :main :table :contacts :column :name
                          :agg :distinct)
                 :source-all (:table :contacts :column :name :agg :list)
                 :join-table :item-contacts))
     :list-form (:fields (:title :opportunity :tags :contributors :plans
                           :gallery))
     :add-form (:fields (:title :opportunity :tags :contributors :plans :images
                           :contacts))
     :update-form (:fields (:title :opportunity :tags :contributors :plans
                              :images :gallery :contacts))
     :view-form (:fields (:title :opportunity :tags :contributors :plans
                           :gallery :contacts)))

   :contacts
    (:table t :create :auto :update :auto :delete :auto :display t
     :type-roles ("logged-in")
     :views (:main (:tables (:contacts :opportunity-contacts :opportunities
                              :contact-tags :tags :item-contacts :items)))
     :fields
     (:name (:type :text :identity t :column t :not-null t :unique t
             :ui (:label "Contact" :widget :textbox)
             :source (:view :main :column :name :agg :first))
      :opportunities (:type :list :validations (:join-items-exist)
                      :ui (:label "Opportunities" :widget :checkbox-list)
                      :source (:view :main :table :opportunities :column
                               :title :agg :distinct)
                      :source-all (:table :opportunities :column :title
                                  :agg :list)
                      :join-table :opportunity-contacts)
      :tags (:type :list :validations (:join-items-exist)
             :ui (:label "Tags" :widget :checkbox-list)
             :source (:view :main :table :tags :column :name :agg :distinct)
             :source-all (:table :tags :column :name :agg :list)
             :join-table :contact-tags)
      :items (:type :list :validations (:join-items-exist)
              :ui (:label "Items" :widget :checkbox-list)
              :source (:view :main :table :items :column :title
                       :agg :distinct)
              :source-all (:table :items :column :title :agg :list)
              :join-table :item-contacts))
     :list-form (:fields (:name :opportunities :tags :items))
     :add-form (:fields (:name :opportunities :tags :items))
     :update-form (:fields (:name :opportunities :tags :items))
     :view-form (:fields (:name :opportunities :tags :items)))

   :notes
    (:table t :create :auto :update :auto :delete :auto :display t
     :type-roles ("logged-in")
     :views (:main (:tables (:notes :items :note-kinds :authors :note-images
                              :images :note-contacts :contacts)))
     :fields
     (:title (:type :text :identity t :column t :not-null t :unique t
              :ui (:label "Title" :widget :textbox)
              :source (:view :main :column :title :agg :first))
      :item (:type :text :target :items :column t :not-null t
            :ui (:label "Item" :widget :select)
            :source (:view :main :table :items :column :title :agg :first)
            :source-all (:table :items :column :title :agg :list))
      :kind (:type :text :target :note-kinds :column t :not-null t
            :ui (:label "Kind" :widget :select)
            :source (:view :main :table :note-kinds :column :name
                     :agg :first)
            :source-all (:table :note-kinds :column :name :agg :list))
      :author (:type :text :target :authors :column t :not-null t
            :ui (:label "Author" :widget :select)
            :source (:view :main :table :authors :column :name :agg :first)
            :source-all (:table :authors :column :name :agg :list))
      :date (:type :timestamp :column t :not-null t
            :ui (:label "Date" :widget :date-time)
            :source (:view :main :column :date :agg :first))
      :summary (:type :text :column t
            :ui (:label "Summary" :widget :markdown)
            :source (:view :main :column :summary :agg :first))
      :images (:type :list :validations (:join-items-exist)
            :ui (:label "Attach images" :widget :checkbox-list)
            :source (:view :main :table :images :column :name :agg :distinct)
            :source-all (:table :images :column :name :agg :list)
            :join-table :note-images)
      :gallery (:type :list
            :ui (:label "Images" :widget :image-list :caption :caption)
            :source (:view :main :table :images :column :name :agg :distinct))
      :contacts (:type :list :validations (:join-items-exist)
            :ui (:label "Contacts" :widget :checkbox-list)
            :source (:view :main :table :contacts :column :name
                     :agg :distinct)
            :source-all (:table :contacts :column :name :agg :list)
            :join-table :note-contacts))
     :list-form (:fields (:title :item :kind :author :date :summary :gallery
                           :contacts))
     :add-form (:fields (:title :item :kind :author :date :summary :images
                           :contacts))
     :update-form (:fields (:title :item :kind :author :date :summary :images
                              :gallery :contacts))
     :view-form (:fields (:title :item :kind :author :date :gallery :summary
                           :contacts)))

   :articles
    (:table t :create :auto :update :auto :delete :auto :display t
     :type-roles ("logged-in")
     :views (:main (:tables (:articles :article-tags :tags :article-authors
                              :authors)))
     :fields
     (:title (:type :text :identity t :column t :not-null t :unique t
              :ui (:label "Title" :widget :textbox)
              :source (:view :main :column :title :agg :first))
      :authors (:type :list :validations (:join-items-exist)
               :ui (:label "Authors" :widget :checkbox-list)
               :source (:view :main :table :authors :column :name
                        :agg :distinct)
               :source-all (:table :authors :column :name :agg :list)
               :join-table :article-authors)
      :tags (:type :list :validations (:join-items-exist)
            :ui (:label "Tags" :widget :checkbox-list)
            :source (:view :main :table :tags :column :name :agg :distinct)
            :source-all (:table :tags :column :name :agg :list)
            :join-table :article-tags))
     :list-form (:fields (:title :authors :tags))
     :add-form (:fields (:title :authors :tags))
     :update-form (:fields (:title :authors :tags))
     :view-form (:fields (:title :authors :tags)))

   :opportunity-contacts
    (:table t :is-joiner t :internal t
     :fields (:reference (:target :opportunities)
              :reference (:target :contacts)))
   :item-tags
    (:table t :is-joiner t :internal t
     :fields (:reference (:target :items)
              :reference (:target :tags)))
   :item-authors
    (:table t :is-joiner t :internal t
     :fields (:reference (:target :items)
              :reference (:target :authors)))
   :item-plans
    (:table t :is-joiner t :internal t
     :fields (:reference (:target :items)
              :reference (:target :plans)))
   :note-images
    (:table t :is-joiner t :internal t
     :fields (:reference (:target :notes)
              :reference (:target :images)))
   :contact-tags
    (:table t :is-joiner t :internal t
     :fields (:reference (:target :contacts)
              :reference (:target :tags)))
   :note-contacts
    (:table t :is-joiner t :internal t
     :fields (:reference (:target :notes)
              :reference (:target :contacts)))
   :item-contacts
    (:table t :is-joiner t :internal t
     :fields (:reference (:target :items)
              :reference (:target :contacts)))
   :item-images
    (:table t :is-joiner t :internal t
     :fields (:reference (:target :items)
              :reference (:target :images)))
   :article-tags
    (:table t :is-joiner t :internal t
     :fields (:reference (:target :articles)
              :reference (:target :tags)))
   :article-authors
    (:table t :is-joiner t :internal t
     :fields (:reference (:target :articles)
              :reference (:target :authors)))))
