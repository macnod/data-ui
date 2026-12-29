;; Test fixture for the cascade-delete suite (backlog item "Fix
;; cascade deletes leaving orphan resources"): the backlog's delete
;; shape in miniature. Ordinary resourced rows — every type here is
;; :create :auto / :delete :auto, so each row owns a resources row
;; through its id — chained in the delete direction: :cd-parents →
;; :cd-items → both :cd-notes and :cd-plans (:parent, :item and the
;; plan's :item are :target fields, cascade by default). :cd-reminders
;; points at :cd-items with :on-delete :set-null, the row that must
;; survive its item. Every FK field is nullable so a test seeds a row
;; by its identity alone and attaches the FK uuid afterwards with
;; be-set-field-value (the reset-tables-tests precedent: a uuid passed
;; through be-insert data takes the resolve-reference-id short-circuit).
;; :cd-item-plans is the resource-less joiner of the :plans list field,
;; following the item-plans shape in models/backlog.lisp: an internal
;; joiner's injected :id has no :resources target, so it owns no
;; resource and gets no delete trigger.
'(:title "Cascade Delete Test"
  :name "cascade-delete-test"
  :version "0.1"
  :domain "cascade-delete-test.demo.data-ui.com"
  :repl nil
  :types
  (:cd-parents
    (:table t
      :create :auto :update :auto :delete :auto :display t
      :type-roles ("logged-in")
      :views (:main (:tables (:cd-parents)))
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

    :cd-items
    (:table t
      :create :auto :update :auto :delete :auto :display t
      :type-roles ("logged-in")
      :views
      (:main (:tables (:cd-items :cd-parents :cd-item-plans :cd-plans)))
      :fields
      (:name
        (:type :text :identity t
          :ui (:label "Name" :widget :textbox)
          :validations (:required)
          :source (:view :main :column :name :agg :first)
          :column t :not-null t :unique t)
        :parent
        (:type :text :target :cd-parents
          :ui (:label "Parent" :widget :search-select)
          :source (:view :main :table :cd-parents :column :name
                    :agg :first)
          :column t)
        :plans
        (:type :list
          :ui (:label "Plans" :widget :checkbox-list)
          :source (:view :main :table :cd-plans :column :title
                    :agg :distinct)
          :join-table :cd-item-plans))
      :list-form (:fields t)
      :update-form (:fields t)
      :view-form (:fields t)
      :add-form (:fields t))

    :cd-notes
    (:table t
      :create :auto :update :auto :delete :auto :display t
      :type-roles ("logged-in")
      :views
      (:main (:tables (:cd-notes :cd-items)))
      :fields
      (:title
        (:type :text :identity t
          :ui (:label "Title" :widget :textbox)
          :validations (:required)
          :source (:view :main :column :title :agg :first)
          :column t :not-null t :unique t)
        :item
        (:type :text :target :cd-items
          :ui (:label "Item" :widget :search-select)
          :source (:view :main :table :cd-items :column :name
                    :agg :first)
          :column t))
      :list-form (:fields t)
      :update-form (:fields t)
      :view-form (:fields t)
      :add-form (:fields t))

    :cd-plans
    (:table t
      :create :auto :update :auto :delete :auto :display t
      :type-roles ("logged-in")
      :views
      (:main (:tables (:cd-plans :cd-items)))
      :fields
      (:title
        (:type :text :identity t
          :ui (:label "Title" :widget :textbox)
          :validations (:required)
          :source (:view :main :column :title :agg :first)
          :column t :not-null t :unique t)
        :item
        (:type :text :target :cd-items
          :ui (:label "Item" :widget :search-select)
          :source (:view :main :table :cd-items :column :name
                    :agg :first)
          :column t))
      :list-form (:fields t)
      :update-form (:fields t)
      :view-form (:fields t)
      :add-form (:fields t))

    :cd-reminders
    (:table t
      :create :auto :update :auto :delete :auto :display t
      :type-roles ("logged-in")
      :views
      (:main (:tables (:cd-reminders :cd-items)))
      :fields
      (:name
        (:type :text :identity t
          :ui (:label "Name" :widget :textbox)
          :validations (:required)
          :source (:view :main :column :name :agg :first)
          :column t :not-null t :unique t)
        :item
        (:type :text :target :cd-items :on-delete :set-null
          :ui (:label "Item" :widget :search-select)
          :source (:view :main :table :cd-items :column :name
                    :agg :first)
          :column t))
      :list-form (:fields t)
      :update-form (:fields t)
      :view-form (:fields t)
      :add-form (:fields t))

    :cd-item-plans
    (:table t :is-joiner t :internal t
      :fields
      (:reference (:target :cd-items)
        :reference (:target :cd-plans)))))
