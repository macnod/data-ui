(in-package :data-ui)

;; Tests for the model-fault line (the backlog item "Model validation
;; errors name the fault"): two suites, by what they need.
;;
;; model-fault-suite needs no model and no database: the walker
;; (preliminary-model-check), validate-model, validate-deploy-model-text,
;; the :check-model hook called directly and the Generate marker line
;; are all pure.
;;
;; model-fault-check-suite runs on modelbank-test, whose :models
;; carries the :check button: be-action end to end, and the status
;; companion column.

(def-suite model-fault-suite
  :description "preliminary-model-check's one-line fault (no model, no
DB)")

(def-suite model-fault-check-suite
  :description "the one-line fault through Check (modelbank-test)")

;;; ---------------------------------------------------------------------------
;;; Fixtures
;;; ---------------------------------------------------------------------------

(defparameter *mf-todos-head*
  '(:table t :page-description "A deliberately tiny to-do list."
    :page-description-open nil :create :auto :update :auto :delete :auto
    :display t :type-roles ("todo-users" "public"))
  "The first sixteen elements of the :todos type of models/todos.lisp,
its description string shortened. The item's two slips break it: the t
after :table (element 2) and the t after :display (element 14). The
walker stops at it before anything else is compiled, so the stand-in
description is never printed and the type need not be complete.")

(defparameter *mf-line-1*
  (concatenate 'string
    "Invalid value in model definition at :todos: a string where a key is "
    "expected (3rd element); the pair before it is :table :page-description")
  "The item's first wanted line: the t after :table dropped, so the
description string stands where a key belongs.")

(defparameter *mf-line-2*
  (concatenate 'string
    "Invalid value in model definition at :todos: a list where a key is "
    "expected (15th element); the pair before it is :display :type-roles")
  "The item's second wanted line: the t after :display dropped, so the
:type-roles list stands where a key belongs, seven keys in.")

(defparameter *mf-line-odd*
  (concatenate 'string
    "Invalid value in model definition at :todos: odd length (15 "
    "elements), so the last key has no value: :type-roles; the pair "
    "before it is :display t")
  "The last value of the head dropped: an odd length with every key
position holding a keyword, so the length is the fault that is named.")

(defparameter *mf-good-notes*
  '(:table t
     :create :auto :update :auto :delete :auto :display t
     :fields (:name (:type :text :identity t
                    :ui (:label "Name" :widget :textbox)
                    :source (:view :main :column :name :agg :first)
                    :column t :not-null t :unique t))
     :list-form (:fields t)
     :update-form (:fields t)
     :add-form (:fields t))
  "A well-formed table type — the one check-model-tests' th-cm-valid-text
writes — that must keep raising nothing from the walker.")

;;; ---------------------------------------------------------------------------
;;; Helpers
;;; ---------------------------------------------------------------------------

(defun th-mf-drop (list n)
  "LIST without its Nth element, 1-based: a slip that deleted one thing."
  (append (subseq list 0 (1- n)) (nthcdr n list)))

(defun th-mf-message (types)
  "validate-model's message for TYPES — the :types plist
validate-deploy-model-text hands it — or nil when it raises none."
  (handler-case
      (progn (validate-model types) nil)
    (error (e) (format nil "~a" e))))

(defun th-mf-text (type-def)
  "Model text whose one type, under :todos, is TYPE-DEF."
  (format nil "'(:title \"Fault\" :name \"mf-fault\" :version \"0.1\"~%
  :types (:todos ~s))"
    type-def))

(defun th-mf-hook ()
  "The :check-model hook function, as compile-field resolves it."
  (resolve-hook-form '(:check-model :field :model)
    :kind :action :type-key :models :field-key :check))

(defun th-mf-ordinal-list (n)
  "A list whose Nth element, 1-based, is a string at a key position:
the elements before it alternate :key-name and t."
  (append (loop for i from 0 below (1- n)
            collect (if (evenp i) :key-name t))
    (list "x")))

;;; ---------------------------------------------------------------------------
;;; Pure tests (no model, no DB)
;;; ---------------------------------------------------------------------------

(in-suite model-fault-suite)

(test model-fault-names-a-value-lost-after-the-first-key
  "The item's first slip — the t after :table dropped, so the
description string stands where a key belongs — is named in one line:
what was found, where, and the pair that lost its value."
  (is (equal (th-mf-message (list :todos (th-mf-drop *mf-todos-head* 2)))
        *mf-line-1*)))

(test model-fault-names-a-value-lost-seven-keys-in
  "The item's second slip — the t after :display dropped, seven keys
in — is named the same way, and the line still starts at the fault
rather than at the top of the type."
  (is (equal (th-mf-message (list :todos (th-mf-drop *mf-todos-head* 14)))
        *mf-line-2*)))

(test model-fault-reports-odd-length-only-when-every-key-holds-a-keyword
  "An odd length is named only when every key position holds a
keyword: the last key then has no value, and the pair before the
dangling key is named. A key position that holds no keyword is
reported first, whatever the length. The last two lists here are odd
as well — three and five elements — but carry a string at the third
element, so both give the first wanted line: the bad key, not the
length."
  (is (equal (th-mf-message (list :todos (th-mf-drop *mf-todos-head* 16)))
        *mf-line-odd*))
  (is (equal (th-mf-message (list :notes '(:display)))
        (concatenate 'string
          "Invalid value in model definition at :notes: odd length (1 "
          "element), so the last key has no value: :display")))
  (dolist (def (list '(:table :page-description "x")
                 '(:table :page-description "x" y :extra)))
    (is (equal (th-mf-message (list :todos def)) *mf-line-1*)
        "~s" def)))

(test model-fault-first-element-has-no-pair-before-it
  "A fault in the first element has no pair before it, and that
clause is left out; the path still ends at the key."
  (is (equal (th-mf-message (list :notes '(:table t :ui ("Name" "To Do"))))
        (concatenate 'string
          "Invalid value in model definition at :notes -> :ui: a string "
          "where a key is expected (1st element)"))))

(test model-fault-names-an-atom-as-itself
  "t, nil and a number found where a key belongs are printed as
themselves — only a string or a list is named by kind — and the pair
before is named as for any other fault."
  (dolist (case
            (list
              (list '(:table t t :display t)
                (concatenate 'string
                  "Invalid value in model definition at :notes: t where a "
                  "key is expected (3rd element); the pair before it is "
                  ":table t"))
              (list '(:table t nil :display t)
                (concatenate 'string
                  "Invalid value in model definition at :notes: nil where "
                  "a key is expected (3rd element); the pair before it is "
                  ":table t"))
              (list '(:type :integer 80 :ui (:label "N"))
                (concatenate 'string
                  "Invalid value in model definition at :notes: 80 where a "
                  "key is expected (3rd element); the pair before it is "
                  ":type :integer"))))
    (is (equal (th-mf-message (list :notes (first case))) (second case))
        "~s" (first case))))

(test model-fault-keeps-the-path-exact
  "A slip inside a field keeps today's exact path, with the fault on
the field's own list."
  (is (equal (th-mf-message
               (list :notes
                 '(:table t :fields (:name (:type :text :identity t
                                     :sortable)))))
        (concatenate 'string
          "Invalid value in model definition at :notes -> :fields -> "
          ":name: odd length (5 elements), so the last key has no value: "
          ":sortable; the pair before it is :identity t"))))

(test model-fault-keeps-the-pair-value-on-one-line
  "The pair's value is shown on one line whatever it holds: each run
of whitespace becomes one space, and past 40 characters it is cut and
ends in ... — the same string under either printer setting. A short
value is shown whole."
  (let* ((long (concatenate 'string "Paragraph one." (string #\Newline)
                   (string #\Tab)
                   "Paragraph two, long enough to run past the cap."
                   (string #\Newline) (string #\Newline) "Third."))
         (expected
           (concatenate 'string
             "Invalid value in model definition at :notes: a string where "
             "a key is expected (5th element); the pair before it is "
             ":page-description \"Paragraph one. Paragraph two, long "
             "enou..."))
         (broken (list :table t :page-description long "stray"
                   :default-sort '(:done :asc))))
    (dolist (pretty '(t nil))
      (let ((*print-pretty* pretty))
        (is (equal (th-mf-message (list :notes broken)) expected)
            "*print-pretty* ~a" pretty)))
    (let ((message (th-mf-message (list :notes broken))))
      (is-false (find #\Newline message))
      (is-false (find #\Tab message))))
  (is (equal (th-mf-message
               (list :notes '(:table t :default-sort (:done :asc) "x"
                            "y")))
        (concatenate 'string
          "Invalid value in model definition at :notes: a string where a "
          "key is expected (5th element); the pair before it is "
          ":default-sort (:DONE :ASC)")))
  (is (equal (th-mf-message
               (list :notes '(:table t :label "To Do" "To Do" :display
                            t)))
        (concatenate 'string
          "Invalid value in model definition at :notes: a string where a "
          "key is expected (5th element); the pair before it is :label "
          "\"To Do\""))))

(test model-fault-spells-english-ordinals
  "The element's position is an English ordinal — st, nd, rd or th,
with the -teens and the same last two digits always th — from the
helper and through the walker."
  (loop for n in '(1 2 3 4 11 12 13 21 22 23 101 111)
    for expected in '("1st" "2nd" "3rd" "4th" "11th" "12th" "13th" "21st"
                      "22nd" "23rd" "101st" "111th")
    do (is (equal (format nil "~d~a" n (ordinal-suffix n)) expected)
           "~d" n))
  (loop for n in '(11 21 101 111)
    for ordinal in '("11th" "21st" "101st" "111th")
    do (is (equal (th-mf-message (list :notes (th-mf-ordinal-list n)))
          (format nil "Invalid value in model definition at :notes: a ~
                       string where a key is expected (~a element); the ~
                       pair before it is :key-name t"
            ordinal))
        "~d" n)))

(test model-fault-reaches-every-validator-boundary
  "One broken def gives the same line everywhere: the walker called
as stage-1 calls it, validate-model, validate-deploy-model-text (what
Check, Deploy and Generate call), and the :check-model hook."
  (let* ((def (th-mf-drop *mf-todos-head* 2))
         (raised (handler-case
                     (progn (preliminary-model-check (list :todos def)) nil)
                   (error (e) (format nil "~a" e)))))
    (is (equal raised *mf-line-1*))
    (is (equal (th-mf-message (list :todos def)) *mf-line-1*))
    (is (equal (validate-deploy-model-text (th-mf-text def))
          (list :error *mf-line-1*)))
    (is (equal (funcall (th-mf-hook) :models :check nil "someone"
                  :data (list :model (th-mf-text def)))
          (list :status "failed" :message *mf-line-1* :keep-open t)))))

(test model-fault-fits-the-generate-status
  "The Generate status column keeps the whole line: the marker-line
helper has nothing to collapse, and each wanted line fits the 180
characters generate-model-async keeps before it adds the failed:
prefix."
  (is (equal (generate-model-error-line *mf-line-1*) *mf-line-1*))
  (is (equal (generate-model-error-line *mf-line-2*) *mf-line-2*))
  (is (equal (length *mf-line-1*) 139))
  (is (equal (length *mf-line-2*) 134))
  (dolist (line (list *mf-line-1* *mf-line-2*))
    (is (<= (length line) 180))))

(test model-fault-leaves-good-models-and-the-quoted-list-message-alone
  "A well-formed type still raises nothing, and the walker's other
messages are untouched: a quoted list keeps today's message."
  (is (null (th-mf-message (list :notes *mf-good-notes*))))
  (is (equal (th-mf-message
               (list :notes '(:table t :fields (:name (:type 'text)))))
        (concatenate 'string
          "Quoted list in model definition at :notes -> :fields -> :name -> "
          ":type."))))

;;; ---------------------------------------------------------------------------
;;; Integration (with-model "modelbank-test")
;;; ---------------------------------------------------------------------------

(in-suite model-fault-check-suite)

(defun th-mf-make-user (name)
  "Create NAME as a plain models-user — neither deployer nor ai-user —
through the ordinary insert path. Returns NAME."
  (th-make-user name :roles '("models-user"))
  name)

(defun th-mf-drop-user (name)
  "Delete USER when an earlier run left them behind. Safe when absent."
  (let ((id (a:get-id *rbac* "users" name)))
    (when id (be-delete :users id "admin"))))

(defun th-mf-drop-row (name)
  "Delete the :models row named NAME through be-delete (its resource
goes with it), when one is left over. Safe when absent."
  (let ((id (be-value-id :models :name name "admin")))
    (when id (be-delete :models id "admin"))))

(defun th-mf-insert-row (user name model-text)
  "Insert a :models row named NAME for USER with MODEL-TEXT stored —
private to USER and admin. Returns the record ID."
  (be-insert :models
    (list :name name
      :description "model-fault test"
      :model model-text)
    user))

(defmacro th-mf-with-row ((id user name model-text) &body body)
  "Make USER (a plain models-user), insert a :models row named NAME
holding MODEL-TEXT for them, bind its id to ID, run BODY, then delete
the row and the user — however BODY ends. A row or user of the same
name left by an earlier run is dropped first, so tests need no order."
  `(progn
     (th-mf-drop-row ,name)
     (th-mf-drop-user ,user)
     (th-mf-make-user ,user)
     (unwind-protect
       (let ((,id (th-mf-insert-row ,user ,name ,model-text)))
         (unwind-protect
           (progn ,@body)
           (th-mf-drop-row ,name)))
       (th-mf-drop-row ,name)
       (th-mf-drop-user ,user))))

(defun th-mf-record (id)
  "The :models record ID as admin reads it (admin reaches every row)."
  (getf (rec id "admin" :type-key :models) :record))

(defun th-mf-status (id)
  "The row's check-status companion."
  (getf (th-mf-record id) :check-status))

(defun th-mf-stored-model (id)
  "The row's stored :model."
  (getf (th-mf-record id) :model))

(defun th-mf-check (id user text)
  "Press Check on the row ID as USER with TEXT typed in the form."
  (be-action :models id :check user (list :model text)))

(test check-status-column-holds-the-one-line-fault
  "Each of the item's two slips, typed as model text and checked,
fails with :keep-open t and the wanted line as its message; the
status column reads \"failed: <line>\" on one line; the stored :model
is not written."
  (dolist (case (list (list 2 *mf-line-1*) (list 14 *mf-line-2*)))
    (let ((dropped (first case))
          (line (second case)))
      (th-mf-with-row (id "mf-own" "mf-own-row"
                        (th-mf-text *mf-good-notes*))
        (let* ((text (th-mf-text (th-mf-drop *mf-todos-head* dropped)))
               (result (th-mf-check id "mf-own" text)))
          (is (equal (getf result :status) "failed") "element ~d" dropped)
          (is-true (getf result :keep-open) "element ~d" dropped)
          (is (equal (getf result :message) line)
              "element ~d" dropped)
          (is (equal (th-mf-status id) (format nil "failed: ~a" line))
              "element ~d" dropped)
          (is-false (find #\Newline (th-mf-status id))
              "element ~d" dropped)
          (is (equal (th-mf-stored-model id)
                (th-mf-text *mf-good-notes*))
              "the saved :model is never written, element ~d" dropped))))))

(test check-status-column-holds-an-odd-length-fault
  "The last value dropped: an odd length with every key position
holding a keyword, and the column holds that line whole."
  (th-mf-with-row (id "mf-odd" "mf-odd-row" (th-mf-text *mf-good-notes*))
    (let* ((text (th-mf-text (th-mf-drop *mf-todos-head* 16)))
           (result (th-mf-check id "mf-odd" text)))
      (is (equal (getf result :status) "failed"))
      (is-true (getf result :keep-open))
      (is (equal (getf result :message) *mf-line-odd*))
      (is (equal (th-mf-status id) (format nil "failed: ~a" *mf-line-odd*)))
      (is (equal (th-mf-stored-model id)
            (th-mf-text *mf-good-notes*))
          "the saved :model is never written"))))
