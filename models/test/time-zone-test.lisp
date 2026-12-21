;; Purpose: time-zone fixture (backlog item "Time zone") — every shape a
;;   :type :timestamp value takes on the REST wire, so the edge's
;;   caller-zone conversion can be asserted where each holds. Derived
;;   from the date-time-test shapes, never from a demo model:
;;   :events — ordinary timestamp fields (:starts-at, :ends-at, a
;;     :default :now column :posted-at) and the :capture test action,
;;     which records the :data /api/actions hands its hook. The view
;;     form carries created-at and updated-at, so a test can read the
;;     server-made timestamps beside the typed ones.
;;   :created-visits — a singular :target (:event) displaying the
;;     target's :created-at. Every type declares :created-at as a
;;     :timestamp, so view-result formats the cell to a UTC wire string
;;     (the string shape). Also a text :target palette (:place) and a
;;     static :ui :options palette (:kind), the byte-identity controls.
;;   :starts-visits — a singular :target (:event) displaying :starts-at,
;;     which only the target declares: view-result leaves the cell as
;;     the driver's universal-time integer (the integer shape).
;;   No type carries two singular targets to one type.
;;   :int-owners / :int-slots — a join-table list (:slots) displaying
;;     the related type's single :identity field :at, a timestamp. The
;;     owner does not declare :at, so its elements reach the wire as
;;     universal-time integers (the integer shape); once this list
;;     holds an element its owner row cannot be updated.
;;   :str-owners / :str-slots — the same list on another owner, whose
;;     related type's :identity field :stamp the owner also declares as
;;     an ordinary :timestamp: its elements reach the wire as UTC wire
;;     strings (the string shape), the one whose update round trip
;;     holds.
;;   :event-summary — a minimal rollup: one :agg :first timestamp
;;     measure beside a count.
;;   :shifts — the :spawn :close :now button, a server-made timestamp.
;;   Every table type but the rollup declares tz-writers, a full-CRUD
;;   role the tests' zoned users hold: the base logged-in role is read
;;   only, and these tests write as zoned callers. The rollup declares
;;   tz-viewers.
;; Author: Sofia (via implement-plan)
;; Created: 2026-12-21
'(:title "Time Zone Test"
  :name "time-zone-test"
  :version "0.1"
  :domain "time-zone-test.demo.data-ui.com"
  :repl nil
  :types
  (:events
    (:table t
      :create :auto :update :auto :delete :auto :display t
      :type-roles ("tz-writers")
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
       :posted-at
        (:type :timestamp :default :now
          :ui (:label "Posted" :widget :textbox :read-only t)
          :source (:view :main :column :posted-at :agg :first)
          :column t :not-null t)
       :capture
        (:type :button
          :ui (:label "Capture" :widget :button)
          :action (:tz-capture)))
      :list-form (:fields (:name :starts-at :ends-at :posted-at :created-at))
      :add-form (:fields (:name :starts-at :ends-at))
      :update-form (:fields (:name :starts-at :ends-at :capture))
      :view-form (:fields (:name :starts-at :ends-at :posted-at :created-at
                          :updated-at)))

   :created-visits
    (:table t
      :create :auto :update :auto :delete :auto :display t
      :type-roles ("tz-writers")
      :views (:main (:tables (:created-visits :events :places)))
      :fields
      (:name
        (:type :text :identity t
          :ui (:label "Name" :widget :textbox)
          :source (:view :main :column :name :agg :first)
          :column t :not-null t)
       :event
        (:type :text :target :events
          :ui (:label "Event (created)" :widget :search-select)
          :source (:view :main :table :events :column :created-at :agg :first)
          :column t)
       :place
        (:type :text :target :places
          :ui (:label "Place" :widget :search-select)
          :source (:view :main :table :places :column :name :agg :first)
          :column t)
       :kind
        (:type :text
          :ui (:label "Kind" :widget :select :options ("first" "again"))
          :source (:view :main :column :kind :agg :first)
          :column t))
      :list-form (:fields (:name :event :place :kind))
      :add-form (:fields (:name :event :place :kind))
      :update-form (:fields (:name :event :place :kind))
      :view-form (:fields (:name :event :place :kind)))

   :starts-visits
    (:table t
      :create :auto :update :auto :delete :auto :display t
      :type-roles ("tz-writers")
      :views (:main (:tables (:starts-visits :events)))
      :fields
      (:name
        (:type :text :identity t
          :ui (:label "Name" :widget :textbox)
          :source (:view :main :column :name :agg :first)
          :column t :not-null t)
       :event
        (:type :text :target :events
          :ui (:label "Event (starts)" :widget :search-select)
          :source (:view :main :table :events :column :starts-at :agg :first)
          :column t))
      :list-form (:fields (:name :event))
      :add-form (:fields (:name :event))
      :update-form (:fields (:name :event))
      :view-form (:fields (:name :event)))

   :places
    (:table t
      :create :auto :update :auto :delete :auto :display t
      :type-roles ("tz-writers")
      :views (:main (:tables (:places)))
      :fields
      (:name
        (:type :text :identity t
          :ui (:label "Place" :widget :textbox)
          :source (:view :main :column :name :agg :first)
          :column t :not-null t :unique t))
      :list-form (:fields (:name))
      :add-form (:fields (:name))
      :update-form (:fields (:name))
      :view-form (:fields (:name)))

   :int-slots
    (:table t
      :create :auto :update :auto :delete :auto :display t
      :type-roles ("tz-writers")
      :views (:main (:tables (:int-slots)))
      :fields
      (:at
        (:type :timestamp :identity t
          :ui (:label "At" :widget :textbox)
          :source (:view :main :column :at :agg :first)
          :column t :not-null t :unique t)
       :label
        (:type :text
          :ui (:label "Label" :widget :textbox)
          :source (:view :main :column :label :agg :first)
          :column t))
      :list-form (:fields (:at :label))
      :add-form (:fields (:at :label))
      :update-form (:fields (:label))
      :view-form (:fields (:at :label)))

   :str-slots
    (:table t
      :create :auto :update :auto :delete :auto :display t
      :type-roles ("tz-writers")
      :views (:main (:tables (:str-slots)))
      :fields
      (:stamp
        (:type :timestamp :identity t
          :ui (:label "Stamp" :widget :textbox)
          :source (:view :main :column :stamp :agg :first)
          :column t :not-null t :unique t)
       :label
        (:type :text
          :ui (:label "Label" :widget :textbox)
          :source (:view :main :column :label :agg :first)
          :column t))
      :list-form (:fields (:stamp :label))
      :add-form (:fields (:stamp :label))
      :update-form (:fields (:label))
      :view-form (:fields (:stamp :label)))

   :int-owners
    (:table t
      :create :auto :update :auto :delete :auto :display t
      :type-roles ("tz-writers")
      :views (:main (:tables (:int-owners :int-owner-slots :int-slots)))
      :fields
      (:name
        (:type :text :identity t
          :ui (:label "Name" :widget :textbox)
          :source (:view :main :column :name :agg :first)
          :column t :not-null t)
       :slots
        (:type :list
          :ui (:label "Slots" :widget :checkbox-list)
          :validations (:join-items-exist)
          :source (:view :main :table :int-slots :column :at :agg :distinct)
          :source-all (:view :int-slots :table :int-slots :column :at
                       :agg :list)
          :join-table :int-owner-slots))
      :list-form (:fields (:name :slots))
      :add-form (:fields (:name :slots))
      :update-form (:fields (:name :slots))
      :view-form (:fields (:name :slots)))

   :int-owner-slots
    (:table t :is-joiner t :internal t
      :fields
      (:reference (:target :int-owners)
        :reference (:target :int-slots)))

   :str-owners
    (:table t
      :create :auto :update :auto :delete :auto :display t
      :type-roles ("tz-writers")
      :views (:main (:tables (:str-owners :str-owner-slots :str-slots)))
      :fields
      (:name
        (:type :text :identity t
          :ui (:label "Name" :widget :textbox)
          :source (:view :main :column :name :agg :first)
          :column t :not-null t)
       ;; The key the related type's identity field uses, declared here
       ;; as an ordinary timestamp: view-result then formats this
       ;; owner's list elements to UTC wire strings.
       :stamp
        (:type :timestamp
          :ui (:label "Stamp" :widget :textbox)
          :source (:view :main :column :stamp :agg :first)
          :column t)
       :slots
        (:type :list
          :ui (:label "Slots" :widget :checkbox-list)
          :validations (:join-items-exist)
          :source (:view :main :table :str-slots :column :stamp :agg :distinct)
          :source-all (:view :str-slots :table :str-slots :column :stamp
                       :agg :list)
          :join-table :str-owner-slots))
      :list-form (:fields (:name :stamp :slots))
      :add-form (:fields (:name :stamp :slots))
      :update-form (:fields (:name :stamp :slots))
      :view-form (:fields (:name :stamp :slots)))

   :str-owner-slots
    (:table t :is-joiner t :internal t
      :fields
      (:reference (:target :str-owners)
        :reference (:target :str-slots)))

   :event-summary
    (:rollup t
      :grain :events
      :type-roles ("tz-viewers")
      :views (:main (:tables (:events :created-visits)))
      :list-form (:fields t)
      :fields
      ((:name (:source (:view :main :table :events :column :name :agg :first)
                 :ui (:label "Event")))
        (:last-start (:type :timestamp
                      :source (:view :main :table :events :column :starts-at
                                :agg :first)
                      :ui (:label "Last Start")))
        (:visit-count (:type :integer
                       :source (:view :main :table :created-visits
                                 :column :id :agg :count)
                       :ui (:label "Visits")))))

   :shifts
    (:table t
      :create :auto :update :auto :delete :auto :display t
      :type-roles ("tz-writers")
      :views (:main (:tables (:shifts)))
      :fields
      (:slug
        (:type :uuid :identity t :default :generate-uuid
          :ui (:label "Slug" :widget :textbox :read-only t)
          :source (:view :main :column :slug :agg :first)
          :column t :not-null t)
       :label
        (:type :text
          :ui (:label "Label" :widget :textbox)
          :source (:view :main :column :label :agg :first)
          :column t)
       :ended-at
        (:type :timestamp
          :ui (:label "Ended At" :widget :textbox)
          :source (:view :main :column :ended-at :agg :first)
          :column t)
       :end
        (:type :button
          :ui (:label "End" :widget :button)
          :action (:spawn :close (:ended-at :now) :clear (:label :slug))))
      ;; The view form carries created-at and updated-at, so a test can
      ;; read the successor rows' server-made timestamps beside :ended-at.
      :list-form (:fields (:label :ended-at))
      :add-form (:fields (:label))
      :update-form (:fields (:label :end))
      :view-form (:fields (:label :ended-at :created-at :updated-at)))))
