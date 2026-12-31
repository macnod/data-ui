;; Purpose: stable fixture for :filter-with :date. The events type
;; carries a bare-keyword range, a plist range, and an injected timestamp
;; presentation override; negative declarations are built by the tests so
;; this fixture itself always compiles.
;; Author: Nemo
;; Created: 2026-12-30
'(:title "Date Range Test"
  :name "date-range-test"
  :version "0.1"
  :domain "date-range-test.demo.data-ui.com"
  :repl t
  :landing-page :events
  :types
  (:events
    (:table t
      :create :auto :update :auto :delete :auto :display t
      :type-roles ("logged-in")
      :views (:main (:tables (:events)))
      :fields
      (:name
        (:type :text :identity t
          :ui (:label "Name" :widget :textbox)
          :validations (:required)
          :source (:view :main :column :name :agg :first)
          :column t :not-null t)
       :starts-at
        (:type :timestamp
          :ui (:label "Starts At" :widget :date-time :filter-with :date)
          :source (:view :main :column :starts-at :agg :first)
          :column t)
       :ends-at
        (:type :timestamp
          :ui (:label "Ends At" :widget :date-time
                :filter-with (:kind :date))
          :source (:view :main :column :ends-at :agg :first)
          :column t)
       :created-at
        (:ui (:label "Created" :widget :date-time :read-only t
              :filter-with :date)))
      :list-form (:fields (:name :starts-at :ends-at :created-at))
      :add-form (:fields (:name :starts-at :ends-at))
      :update-form (:fields (:name :starts-at :ends-at))
      :view-form (:fields (:name :starts-at :ends-at :created-at)))))
