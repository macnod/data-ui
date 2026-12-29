;; Test fixture for the filter reachability check: valid-filters' second
;; cross-type arm (lisp/backend.lisp). A filter row whose tuple type is
;; not in the listed type's :main view :tables used to reach SQL, where
;; the join SQL never selects from that table, and die with 42P01
;; (missing FROM-clause entry). It is a validation error now, and the
;; message names the row that stands in for it.
;;
;; - :alpha joins :beta only, and :beta's own :far references :gamma: a
;;   reference of a reference. The row (:gamma :name ...) on an :alpha
;;   list is the item's shape (the backlog's notes -> items.status ->
;;   states), and (:beta :far ...) is the spelling the message names.
;; - :alpha's own :blank references :voids, a type no view lists: the
;;   listed type itself is the hop, and (:alpha :blank ...) is the
;;   same-type spelling add-where-clause's storage arm already applies.
;; - :lonely is referenced by no field and lists no table; the seed
;;   leaves it empty on purpose (the empty-readable-set flip: validation
;;   now fires before the short-circuit that answered total 0).
;;
;; Every type carries a :name, so the filter rows have a column to
;; compare.
'(:title "Filter Reach Test"
  :name "filter-reach-test"
  :version "0.1"
  :domain "filter-reach-test.demo.data-ui.com"
  :repl nil
  :types
  (:alpha
    (:table t
      :create :auto :update :auto :delete :auto :display t
      :type-roles ("logged-in")
      :views (:main (:tables (:alpha :beta)))
      :fields
      (:name
        (:type :text :identity t
          :ui (:label "Name" :widget :textbox)
          :validations (:required)
          :source (:view :main :column :name :agg :first)
          :column t :not-null t :unique t)
        :stage
        (:type :text :target :beta
          :ui (:label "Stage" :widget :search-select)
          :source (:view :main :table :beta :column :name :agg :first)
          :column t :not-null t)
        :blank
        (:type :text :target :voids
          :ui (:label "Blank" :widget :search-select)
          :source (:view :main :table :voids :column :name :agg :first)
          :column t))
      :list-form (:fields t)
      :update-form (:fields t)
      :view-form (:fields t)
      :add-form (:fields t))

    :beta
    (:table t
      :create :auto :update :auto :delete :auto :display t
      :type-roles ("logged-in")
      :views (:main (:tables (:beta)))
      :fields
      (:name
        (:type :text :identity t
          :ui (:label "Name" :widget :textbox)
          :validations (:required)
          :source (:view :main :column :name :agg :first)
          :column t :not-null t :unique t)
        :far
        (:type :text :target :gamma
          :ui (:label "Far" :widget :search-select)
          :source (:view :main :table :gamma :column :name :agg :first)
          :column t :not-null t))
      :list-form (:fields t)
      :update-form (:fields t)
      :view-form (:fields t)
      :add-form (:fields t))

    :gamma
    (:table t
      :create :auto :update :auto :delete :auto :display t
      :type-roles ("logged-in")
      :views (:main (:tables (:gamma)))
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

    :voids
    (:table t
      :create :auto :update :auto :delete :auto :display t
      :type-roles ("logged-in")
      :views (:main (:tables (:voids)))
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

    :lonely
    (:table t
      :create :auto :update :auto :delete :auto :display t
      :type-roles ("logged-in")
      :views (:main (:tables (:lonely)))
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
      :add-form (:fields t))))
