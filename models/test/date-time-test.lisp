;; Purpose: :date-time widget fixture — :events carries the picker
;;   (:starts-at), today's textbox control (:ends-at), and the
;;   injected-timestamp override (:created-at as a read-only
;;   :date-time); :reminders is a region child whose add-form also
;;   carries the picker, for the Add/Reply panel surface.
;; Author: Sofia (via implement-plan)
;; Created: 2026-12-13
'(:title "Date-Time Test"
  :name "date-time-test"
  :version "0.1"
  :domain "date-time-test.demo.data-ui.com"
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
          :ui (:label "Starts At" :widget :date-time)
          :source (:view :main :column :starts-at :agg :first)
          :column t)
       :ends-at
        (:type :timestamp
          :ui (:label "Ends At" :widget :textbox)
          :source (:view :main :column :ends-at :agg :first)
          :column t)
       :created-at
        (:ui (:label "Created" :widget :date-time :read-only t)))
      :list-form (:fields (:name :starts-at :ends-at :created-at))
      :add-form (:fields (:name :starts-at :ends-at))
      :update-form (:fields (:name :starts-at :ends-at))
      :view-form (:fields (:name :starts-at :ends-at :created-at)
                  :hide-list t
                  :children ((:type :reminders
                              :via :event))))
   :reminders
    (:table t
      :create :auto :update :auto :delete :auto :display t
      :type-roles ("logged-in")
      :views (:main (:tables (:reminders :events))
        :events (:tables (:events)))
      :fields
      (:event
        (:type :text :target :events
          :ui (:label "Event" :widget :search-select)
          :source (:view :main :table :events :column :name :agg :first)
          :source-all (:view :events :table :events :column :name
                       :agg :list)
          :column t :not-null t)
       :note
        (:type :text
          :ui (:label "Note" :widget :textbox)
          :validations (:required)
          :source (:view :main :column :note :agg :first)
          :column t :not-null t)
       :remind-at
        (:type :timestamp
          :ui (:label "Remind At" :widget :date-time)
          :source (:view :main :column :remind-at :agg :first)
          :column t))
      :list-form (:fields (:event :note :remind-at))
      :add-form (:fields (:event :note :remind-at))
      :update-form (:fields (:note :remind-at))
      :view-form (:fields (:event :note :remind-at)))))
