;;; ---------------------------------------------------------------------------
;;; The files of cascade-deleted file rows (backlog item "Delete the files
;;; of cascade-deleted file rows").
;;;
;;; A row with a path field that a foreign-key cascade deletes used to
;;; keep its file: be-delete removed the file of the record it was
;;; given, and a row a cascade took never passed through it. The
;;; row-resource trigger (dui_delete_row_resource) takes the row's
;;; resources row; nothing could reach the filesystem. Now be-delete
;;; collects, before its delete, the files of the rows its cascades will
;;; take, and after the database has removed them removes each file that
;;; no surviving row names.
;;;
;;; Fixture: models/test/cascade-file-test.lisp. The raw SQL and the
;;; row / resource / role-link readers are the cascade-delete suite's
;;; (cdt-*), which data-ui.asd loads first.
;;;
;;; Every test leaves the fixture as it found it, a failed assertion
;;; included: cft-with-cleanups removes the rows by raw SQL (never by
;;; be-delete, the path under test), the folders of this run from disk,
;;; and the scratch users. The failures are injected by replacing a
;;; private helper of the cleanup (cft-with-replacement, cft-with-spy,
;;; cft-with-failing-unlink), the original restored on every exit — never
;;; by chmod, which binds nobody when the suite runs as root. A spy binds
;;; the log its body reads, so what it recorded is asserted inside the
;;; spy's own scope.
;;;
;;; A removal is checked at two levels. Through be-delete, which returns
;;; only the deleted id: the rows, the bytes on disk, the hooks and the
;;; log line the cleanup writes. And at the helper, remove-cascade-files
;;; handed the rows directly: its counts. The helper level is always
;;; taken on rows that are already gone — a cleanup handed the files of
;;; rows that still stand keeps them, as it must.
;;; ---------------------------------------------------------------------------

(in-package :data-ui)

;; The fixture's :cf-parents delete hooks resolve from the registry at
;; compile time, so both are registered here, at load, before the model
;; compiles (the action-tests.lisp :test-sync precedent). One refuses the
;; delete of a single named record; the other only records its call. Each
;; notes, when a test names a path to watch, whether that file was still
;; on disk at the moment it ran.

(defparameter *cft-hook-log* nil
  "Every call the fixture's two delete hooks made, newest first:
  (:hook :pre-delete | :post-delete :type-key <key> :id <uuid>
  :watch T | NIL | :absent).")

(defparameter *cft-refuse* nil
  "The :name of the one :cf-parents record whose delete the
  :cft-refuse-delete hook refuses: the hook signals when the record
  being deleted carries this name. NIL refuses nobody.")

(defparameter *cft-watch* nil
  "A logical path the delete hooks find on disk, or not, when they run:
  each log entry carries the answer under :watch, so a test can tell
  what was already removed before the delete and what only after it.
  NIL watches nothing.")

(defun cft-watch ()
  "What *cft-watch* answers now: T when the watched file is on disk, NIL
  when it is not, :absent when no path is watched."
  (if *cft-watch* (and (cft-on-disk-p *cft-watch*) t) :absent))

(register-hook :cft-refuse-delete :lifecycle nil
  (lambda ()
    (lambda (type-key data user &key id roles record)
      (declare (ignore data user roles))
      (push (list :hook :pre-delete :type-key type-key :id id
              :watch (cft-watch))
        *cft-hook-log*)
      (when (and *cft-refuse* record
                 (equal (getf record :name) *cft-refuse*))
        (error "cft: delete refused by :pre-delete")))))

(register-hook :cft-note-delete :lifecycle nil
  (lambda ()
    (lambda (type-key data user &key id roles record)
      (declare (ignore data user roles record))
      (push (list :hook :post-delete :type-key type-key :id id
              :watch (cft-watch))
        *cft-hook-log*)
      nil)))

(def-suite cascade-file-suite
  :description "A row a foreign-key cascade deletes takes its file with
  it when the delete is made through be-delete: direct, deep and
  branched victims, a diamond, a self edge, the SET NULL survivor, the
  custom :users delete, the cascade through a non-leaf directory, the
  files that must stay — unrelated rows, staged bytes, a live name in
  another leaf table — and the failure policy: a collection error before
  the delete, never a finished delete failed on account of a file.")

(in-suite cascade-file-suite)

;;; ---------------------------------------------------------------------------
;;; Helpers: rows, files, cleanup, injected failures, the log
;;; ---------------------------------------------------------------------------

(defparameter *cft-token* (u:uuid)
  "A token unique to this run of the suite: every folder a test makes is
  named /cft-<token>-<something>/ under the root, so a folder an earlier
  run left on disk — its rows reset away, its bytes still there — is
  never mistaken for one of ours, and the cleanup removes ours alone.")

(defparameter *cft-users* nil
  "The scratch users the tests made, for cft-cleanup to delete.")

(defun cft-folder-name (label)
  "The name of this run's folder LABEL: cft-<token>-<label>/."
  (format nil "cft-~a-~a/" *cft-token* label))

(defun cft-folder (name &optional (parent "/"))
  "Insert the directory NAME — it ends with a slash — under the
  directory PARENT as admin, carrying \"logged-in\" like the root, and
  return its logical path. store-directory made the folder on disk."
  (let ((path (u:join-paths parent name)))
    (be-insert :directories (list :name path) "admin"
      :roles '("logged-in"))
    path))

(defun cft-folder-id (path)
  "The id of the directory row at logical PATH."
  (be-id :directories `((:directories :name :eq ,path)) "admin"))

(defun cft-file (type-key path &key (user "admin") roles (data "cft bytes"))
  "Create a file row the way an upload would — th-make-file, then
  be-insert with the file token — of the leaf TYPE-KEY (:cf-photos or
  :cf-storyboards) at PATH. Returns the row id."
  (let ((token (th-make-file type-key path :data-string data)))
    (be-insert type-key (list :name path) user :roles roles
      :file-token token)))

(defun cft-photo (path)
  "A :cf-photos row with its file at PATH. Returns the row id."
  (cft-file :cf-photos path))

(defun cft-on-disk-p (path)
  "T when bytes stand at PATH in the tree both leaf types store under:
  the scope is the parent type they share, so one path is one file
  whichever leaf's row names it."
  (u:file-exists-p (fs-path :cf-photos path)))

(defun cft-folder-on-disk-p (path)
  "T when the directory PATH has its folder on disk."
  (u:directory-exists-p (fs-path :cf-photos path)))

(defun cft-link (type-key id field-key target-id)
  "Point FIELD-KEY of the row ID at TARGET-ID. The fixture's targets are
  nullable, so a row is seeded by its identity and attached afterwards
  (the cascade-delete-test precedent)."
  (be-set-field-value type-key id field-key target-id "admin"))

(defun cft-user (name)
  "Make the scratch user NAME, remembered for cft-cleanup. Returns its
  users row id."
  (th-make-user name)
  (pushnew name *cft-users* :test #'equal)
  (a:get-id *rbac* "users" name))

(defun cft-collected (type-key uuid)
  "The rows a delete of the TYPE-KEY row UUID would take by cascade, read
  before any delete runs: cascade-file-paths, its ids sorted."
  (cdt-sorted
    (mapcar (lambda (entry) (getf entry :id))
      (cascade-file-paths type-key uuid))))

(defun cft-entry (id path)
  "One row of cascade-file-paths' shape for a photo, to hand
  remove-cascade-files directly."
  (list :type :cf-photos :id id :path path))

(defun cft-gone-rows (type-key table ids)
  "Delete the rows IDS of TYPE-KEY by raw SQL, resources and role links
  following through the trigger, leaving their files on disk — the state
  the cleanup runs in, once the database has taken the rows."
  (declare (ignore type-key))
  (dolist (id ids)
    (cdt-rows (format nil "delete from ~a where id = $1" table) id)))

(defun cft-remove-folders ()
  "Remove from disk every folder this run made at the root of the tree
  the fixture's files are stored in — bytes no row names any more
  included, which are the bug's own leavings and the failure tests'.
  Each goes with everything under it. Folders of other runs and of other
  suites stand."
  (let* ((scope (u:path-parent (fs-path :cf-photos "/x")))
         (pattern (u:join-paths scope
                    (format nil "cft-~a-*/" *cft-token*))))
    (dolist (folder (directory pattern))
      (ignore-errors
        (uiop:delete-directory-tree (truename folder) :validate t
          :if-does-not-exist :ignore)))))

(defun cft-cleanup ()
  "Leave the fixture as it was found. The rows go by raw SQL — never by
  be-delete, the path under test — from every table of the fixture but
  the root directory row (each resources row and its role links follow
  its row through the trigger); then the folders this run made; then the
  scratch users."
  (dolist (statement
           '("delete from rt_cf_photos"
             "delete from rt_cf_storyboards"
             "delete from rt_cf_items"
             "delete from rt_cf_parents"
             "delete from rt_directories where directory_name <> '/'"))
    (cdt-rows statement))
  (cft-remove-folders)
  (dolist (name (shiftf *cft-users* nil))
    (cdt-remove-user name)))

(defmacro cft-with-cleanups (&body body)
  "Run BODY with the suite's three specials reset, and, on every exit —
  a failed assertion included — leave the fixture as it was found: no
  row of its types but the root directory, no scratch user, and no
  folder of this run's under the file root."
  `(let ((*cft-refuse* nil)
         (*cft-watch* nil)
         (*cft-hook-log* nil))
     (unwind-protect
         (progn ,@body)
       (cft-cleanup))))

(defmacro cft-with-replacement ((function replacement) &body body)
  "Run BODY with FUNCTION — a private helper of the cascade cleanup —
  replaced by REPLACEMENT, a function of the same arguments. REPLACEMENT
  is evaluated inside a binding of ORIGINAL to the function it replaces,
  so it can call it. The original is put back on every exit."
  `(let ((original (symbol-function ',function)))
     (unwind-protect
         (progn
           (setf (symbol-function ',function) ,replacement)
           ,@body)
       (setf (symbol-function ',function) original))))

(defmacro cft-with-spy ((function log) &body body)
  "Run BODY with LOG — a binding of this macro's own, nil at first —
  receiving every call of FUNCTION, a private helper of the cascade
  cleanup, as its argument list, newest first; each call goes on to the
  function unchanged. The function is restored on every exit, and what
  the spy recorded is read inside BODY, its own scope."
  `(let ((,log nil))
     (declare (ignorable ,log))
     (cft-with-replacement (,function
                             (lambda (&rest arguments)
                               (push arguments ,log)
                               (apply original arguments)))
       ,@body)))

(defmacro cft-with-failing-unlink ((path) &body body)
  "Run BODY with cascade-unlink-file signaling for the one file PATH and
  being itself for any other. The original is put back on every exit."
  `(cft-with-replacement (cascade-unlink-file
                           (let ((unlink original))
                             (lambda (type-key path)
                               (if (equal path ,path)
                                 (error "cft: unlink failed")
                                 (funcall unlink type-key path)))))
     ,@body))

(defun cft-spy-values (spy)
  "The second argument of each call in a cft-with-spy LOG — for the
  helpers whose first is the type and whose second is the row, the path
  or the edge."
  (mapcar #'second spy))

(defun cft-log (thunk)
  "Run THUNK and return what it wrote to the log, through a temporary
  plain-format p-log sink on a string stream (the id-array-tests
  device): the error and summary lines of the cleanup are read here."
  (let ((stream (make-string-output-stream)))
    (pl:make-log-stream "cft-test" stream
      :log-format :plain :severity-threshold :debug)
    (unwind-protect
        (progn
          (funcall thunk)
          (force-output stream)
          (get-output-stream-string stream))
      (pl:close-log-stream "cft-test"))))

(defun cft-log-lines (text needle)
  "The lines of TEXT — a captured p-log — that hold NEEDLE."
  (remove-if-not (lambda (line) (search needle line))
    (u:split-n-trim text :on-regex "\\n")))

(defun cft-counts (text)
  "The counts of the first summary line remove-cascade-files wrote to
  log TEXT — it writes one when it removed, kept or failed anything:
  (:removed n :kept k :failed m). NIL when TEXT holds no summary."
  (let ((line (first (cft-log-lines text "status=cascade files;"))))
    (and line
      (loop for key in '(:removed :kept :failed)
            for marker = (format nil "~(~a~)=" key)
            for start = (+ (search marker line) (length marker))
            for end = (position-if
                        (lambda (ch) (not (digit-char-p ch 10)))
                        line :start start)
            append (list key
                     (parse-integer line :start start :end end))))))

;;; ---------------------------------------------------------------------------
;;; The reproduction
;;; ---------------------------------------------------------------------------

(test cft-parent-delete-removes-the-files-of-every-cascaded-row
  "The reproduction, and the headline. One parent, one photo attached to
  it and one unrelated photo beside it: deleting the parent through
  be-delete takes the parent row and the photo row, their resources and
  every role link of theirs, and the photo's file goes with its row.
  The unrelated photo keeps its row, its resource, its role links and
  its file, and no orphan is new. The hooks bracket the work: the
  pre-delete hook still finds the file, the post-delete hook no longer
  does. Before the fix the row, the resource and the links went and the
  file stayed on disk."
  (cft-with-cleanups
    (let ((before (cdt-orphan-ids)))
      (is (null before) "clean baseline: no orphan stands — ~a" before)
      (let* ((folder (cft-folder (cft-folder-name "head")))
             (parent (be-insert :cf-parents
                        (list :name "cft-parent-head") "admin"))
             (path (u:join-paths folder "a.png"))
             (photo (cft-photo path))
             (kept-path (u:join-paths folder "kept.png"))
             (kept (cft-photo kept-path)))
        (cft-link :cf-photos photo :parent parent)
        ;; Both rows stand, each with its resource and role links on it,
        ;; and both files are on disk.
        (is-true (cdt-stands-p "rt_cf_parents" parent)
          "the parent row stands")
        (is-true (cdt-stands-p "rt_cf_photos" photo)
          "the photo row stands")
        (is-true (cdt-stands-p "rt_cf_photos" kept)
          "the unrelated photo row stands")
        (is-true (cft-on-disk-p path) "the photo's file is on disk")
        (is-true (cft-on-disk-p kept-path)
          "the unrelated photo's file is on disk")
        (is (= 1 (cdt-count "rt_cf_photos" "cf_photo_parent" parent))
          "the photo points at the parent")
        (setf *cft-watch* path)
        (is (equal parent (be-delete :cf-parents parent "admin"))
          "be-delete returns the deleted record's id")
        (is-true (cdt-gone-p "rt_cf_parents" parent)
          "the parent is gone whole")
        (is-true (cdt-gone-p "rt_cf_photos" photo)
          "the cascaded photo is gone whole: row, resource, role links")
        (is-false (cft-on-disk-p path)
          "and its file went with it")
        (is-true (cdt-stands-p "rt_cf_photos" kept)
          "the unrelated photo stands whole")
        (is-true (cft-on-disk-p kept-path)
          "and its file is still on disk")
        (is (equal (list
                     (list :hook :post-delete :type-key :cf-parents
                       :id parent :watch nil)
                     (list :hook :pre-delete :type-key :cf-parents
                       :id parent :watch t))
                   *cft-hook-log*)
          "pre-delete ran with the file still there, post-delete after ~
           it was removed")
        (is (equal before (cdt-orphan-ids))
          "no orphan is new: ~a" (cdt-orphan-ids))))))

;;; ---------------------------------------------------------------------------
;;; The graph: depth, branches, a diamond, a self edge
;;; ---------------------------------------------------------------------------

(test cft-deep-and-branched-victims-lose-their-files
  "Depth and branching, and the forced column. One parent with a photo of
  its own, two items under it, a photo under the first and two under the
  second: the walk collects all six rows once each — the item → photo
  hop reads the compiled column, cf_photo_of_item, which is neither the
  field key nor the rule's default — and the delete takes their rows,
  resources and role links and every file."
  (cft-with-cleanups
    (let ((before (cdt-orphan-ids)))
      (is (null before) "clean baseline: no orphan stands — ~a" before)
      (let* ((folder (cft-folder (cft-folder-name "deep")))
             (parent (be-insert :cf-parents
                        (list :name "cft-parent-deep") "admin"))
             (item-1 (be-insert :cf-items
                        (list :name "cft-item-deep-1") "admin"))
             (item-2 (be-insert :cf-items
                        (list :name "cft-item-deep-2") "admin"))
             (on-parent-path (u:join-paths folder "on-parent.png"))
             (under-1-path (u:join-paths folder "under-1.png"))
             (under-2a-path (u:join-paths folder "under-2a.png"))
             (under-2b-path (u:join-paths folder "under-2b.png"))
             (on-parent (cft-photo on-parent-path))
             (under-1 (cft-photo under-1-path))
             (under-2a (cft-photo under-2a-path))
             (under-2b (cft-photo under-2b-path))
             (photos (list on-parent under-1 under-2a under-2b))
             (items (list item-1 item-2))
             (paths (list on-parent-path under-1-path under-2a-path
                          under-2b-path)))
        (cft-link :cf-items item-1 :parent parent)
        (cft-link :cf-items item-2 :parent parent)
        (cft-link :cf-photos on-parent :parent parent)
        (cft-link :cf-photos under-1 :item item-1)
        (cft-link :cf-photos under-2a :item item-2)
        (cft-link :cf-photos under-2b :item item-2)
        (is (equal "cf_photo_of_item"
                   (u:tree-get *compiled-model* :cf-photos :fields :item
                     :name-sql))
          "precondition: the item reference is stored under its forced ~
           name")
        (is-true (every #'cft-on-disk-p paths)
          "every file is on disk before the delete")
        (is (equal (cdt-sorted (append items photos))
                   (cft-collected :cf-parents parent))
          "the walk collects every victim once, items and photos")
        (is (equal parent (be-delete :cf-parents parent "admin"))
          "be-delete returns the deleted record's id")
        (is-true (every (lambda (id) (cdt-gone-p "rt_cf_photos" id)) photos)
          "every photo is gone whole")
        (is-true (every (lambda (id) (cdt-gone-p "rt_cf_items" id)) items)
          "and every item")
        (is-false (some #'cft-on-disk-p paths)
          "and every file went with its row")
        (is (equal before (cdt-orphan-ids))
          "no orphan is new: ~a" (cdt-orphan-ids))))))

(test cft-a-row-reached-by-two-paths-loses-its-file-once
  "A diamond, and one unlink per distinct path. A photo points at the
  parent through both its parent and its item references: the walk takes
  it once, and its file is removed once — counted at the helper that is
  the one place a cascade cleanup touches the file system."
  (cft-with-cleanups
    (let* ((folder (cft-folder (cft-folder-name "diamond")))
           (parent (be-insert :cf-parents
                      (list :name "cft-parent-diamond") "admin"))
           (item (be-insert :cf-items
                    (list :name "cft-item-diamond") "admin"))
           (both-path (u:join-paths folder "both.png"))
           (direct-path (u:join-paths folder "direct.png"))
           (both (cft-photo both-path))
           (direct (cft-photo direct-path)))
      (cft-link :cf-items item :parent parent)
      (cft-link :cf-photos both :parent parent)
      (cft-link :cf-photos both :item item)
      (cft-link :cf-photos direct :item item)
      (is (equal (cdt-sorted (list item both direct))
                 (cft-collected :cf-parents parent))
        "the walk takes each row once, the photo under both the parent ~
         and the item included")
      (cft-with-spy (cascade-unlink-file unlinked)
        (is (equal parent (be-delete :cf-parents parent "admin"))
          "be-delete returns the deleted record's id")
        (is (equal (cdt-sorted (list both-path direct-path))
                   (cdt-sorted (cft-spy-values unlinked)))
          "one unlink per distinct path: ~a" unlinked))
      (is-true (cdt-gone-p "rt_cf_photos" both))
      (is-true (cdt-gone-p "rt_cf_photos" direct))
      (is-false (cft-on-disk-p both-path))
      (is-false (cft-on-disk-p direct-path)))))

(test cft-a-chain-of-photos-terminates-and-loses-every-file
  "A self edge and a cycle. One photo under the parent, a second pointing
  at it, a third pointing at the second and at the parent both, and the
  first pointing back at the third: the walk ends — a row already taken
  is not taken again — with the three once each, and the delete takes
  all three files. An unrelated photo in the same folder keeps its own."
  (cft-with-cleanups
    (let* ((folder (cft-folder (cft-folder-name "chain")))
           (parent (be-insert :cf-parents
                      (list :name "cft-parent-chain") "admin"))
           (a-path (u:join-paths folder "a.png"))
           (b-path (u:join-paths folder "b.png"))
           (c-path (u:join-paths folder "c.png"))
           (other-path (u:join-paths folder "other.png"))
           (a (cft-photo a-path))
           (b (cft-photo b-path))
           (c (cft-photo c-path))
           (other (cft-photo other-path)))
      (cft-link :cf-photos a :parent parent)
      (cft-link :cf-photos b :photo a)
      (cft-link :cf-photos c :photo b)
      (cft-link :cf-photos c :parent parent)
      (cft-link :cf-photos a :photo c)
      (is (equal (cdt-sorted (list a b c))
                 (cft-collected :cf-parents parent))
        "the walk terminates on the cycle and takes each photo once")
      (cft-with-spy (cascade-unlink-file unlinked)
        (is (equal parent (be-delete :cf-parents parent "admin"))
          "be-delete returns the deleted record's id")
        (is (= 3 (length unlinked)) "three unlinks, one per file"))
      (is-true (every (lambda (id) (cdt-gone-p "rt_cf_photos" id))
                  (list a b c)))
      (is-false (some #'cft-on-disk-p (list a-path b-path c-path)))
      (is-true (cdt-stands-p "rt_cf_photos" other))
      (is-true (cft-on-disk-p other-path)))))

(test cft-the-walked-edges-are-the-compiled-foreign-keys-to-files
  "The graph, read from the compiled model. cascade-edges-to-files is
  exactly the seven foreign keys a delete follows to a photo: through
  the items and the directories from the parent, from a user, and the
  self edge. The storyboard reference is not among them (set null keeps
  its row), nor is any reference to a row type that leads to no file —
  the built-in :users children included — nor the injected :id, and each
  column is the compiled :name-sql, the forced name honored."
  (let ((edges (cascade-edges-to-files)))
    (is (equal
          (cdt-sorted
            '("cf-items cf-photos cf_photo_of_item"
              "cf-parents cf-items cf_item_parent"
              "cf-parents cf-photos cf_photo_parent"
              "cf-parents directories directory_parent"
              "cf-photos cf-photos cf_photo_photo"
              "directories cf-photos cf_photo_directory"
              "users cf-photos cf_photo_user"))
          (cdt-sorted
            (mapcar (lambda (edge)
                      (format nil "~(~a ~a~) ~a"
                        (first edge) (second edge) (third edge)))
              edges)))
      "the edges to files, with their compiled columns: ~a" edges)
    (is-true (every (lambda (edge)
                      (or (fs-file-type-p (second edge))
                        (some (lambda (other)
                                (eq (first other) (second edge)))
                          edges)))
                    edges)
      "every edge's child is a file leaf, or a row type an edge of its ~
       own leads from to one")
    (is-true (every (lambda (edge) (cascade-reaches-files-p (first edge)))
                edges)
      "and every edge leaves a type a delete of which reaches a file")
    (is-false (find :cf-storyboards edges :key #'first))
    (is-false (find :cf-storyboards edges :key #'second))
    (is-false (find "id" edges :key #'third :test #'string=)
      "the injected :id is no edge: it is every row's resource link")
    (is-true (every
               (lambda (edge)
                 (equal (third edge)
                   (u:tree-get *compiled-model* (second edge) :fields
                     ;; the one field whose compiled column this is
                     (loop with fields = (u:tree-get *compiled-model*
                                         (second edge) :fields)
                           for field-key in fields by #'cddr
                           for field-def in (cdr fields) by #'cddr
                           when (and (equal (getf field-def :target)
                                            (first edge))
                                     (equal (getf field-def :name-sql)
                                            (third edge)))
                             do (return field-key))
                     :name-sql)))
              edges)
      "every column is the compiled :name-sql of the field that targets ~
       the edge's parent"))
  (is-false (cascade-fk-column-p
              (u:tree-get *compiled-model* :cf-storyboards :fields
                :parent))
    ":on-delete :set-null is no edge: the row survives")
  (is-false (cascade-fk-column-p
              (u:tree-get *compiled-model* :cf-photos :fields :id))
    "the injected :id is no edge")
  (is-false (cascade-fk-column-p
              (list :type :list :join-table :cf-item-photos
                :source '(:view :main :table :cf-photos :column :name
                          :agg :distinct)))
    "an M2M list field is no edge: a joiner links rows, it never makes ~
     one die with the other")
  (is-false (cascade-fk-column-p
              (list :target :users :column nil :name-sql "cf_photo_user"))
    "a reference with no stored column is no edge")
  (is-true (cascade-fk-column-p
             (u:tree-get *compiled-model* :cf-photos :fields :item))
    "and the forced item reference is one"))

;;; ---------------------------------------------------------------------------
;;; What must stay
;;; ---------------------------------------------------------------------------

(test cft-unrelated-files-and-staged-bytes-stay
  "A delete takes only its own tree. A photo linked to nothing in the
  same folder keeps its row and its file, and so do bytes that no row
  names — the second phase of an upload, stored before its insert: this
  is no sweep."
  (cft-with-cleanups
    (let* ((folder (cft-folder (cft-folder-name "stay")))
           (parent (be-insert :cf-parents
                      (list :name "cft-parent-stay") "admin"))
           (photo-path (u:join-paths folder "photo.png"))
           (unrelated-path (u:join-paths folder "unrelated.png"))
           (staged-path (u:join-paths folder "staged.png"))
           (photo (cft-photo photo-path))
           (unrelated (cft-photo unrelated-path)))
      (cft-link :cf-photos photo :parent parent)
      (u:spew "staged bytes" (fs-path :cf-photos staged-path))
      (is-true (cft-on-disk-p staged-path)
        "precondition: the staged bytes are on disk, with no row")
      (is (equal (list photo) (cft-collected :cf-parents parent))
        "only the attached photo is a victim")
      (is (equal parent (be-delete :cf-parents parent "admin"))
        "be-delete returns the deleted record's id")
      (is-true (cdt-gone-p "rt_cf_photos" photo))
      (is-false (cft-on-disk-p photo-path) "its file went with it")
      (is-true (cdt-stands-p "rt_cf_photos" unrelated)
        "the unrelated photo stands whole")
      (is-true (cft-on-disk-p unrelated-path) "with its file")
      (is-true (cft-on-disk-p staged-path)
        "and the staged bytes stay: a file no row names is not an ~
         orphan to this"))))

(test cft-set-null-storyboard-outlives-its-parent
  ":on-delete :set-null is not a cascade. A storyboard pointing at the
  deleted parent survives it — its row with a NULL reference, its
  resource, its role links exactly as they were, and its file — while
  the photo beside it, attached to the same parent, goes whole with its
  file. No orphan is new."
  (cft-with-cleanups
    (let ((before (cdt-orphan-ids)))
      (is (null before) "clean baseline: no orphan stands — ~a" before)
      (let* ((folder (cft-folder (cft-folder-name "survivor")))
             (parent (be-insert :cf-parents
                        (list :name "cft-parent-survivor") "admin"))
             (board-path (u:join-paths folder "board.png"))
             (photo-path (u:join-paths folder "photo.png"))
             (board (cft-file :cf-storyboards board-path))
             (photo (cft-photo photo-path)))
        (cft-link :cf-storyboards board :parent parent)
        (cft-link :cf-photos photo :parent parent)
        (let ((links (cdt-links board)))
          (is-true links "the storyboard's resource has role links")
          (is (= 1 (cdt-count "rt_cf_storyboards" "cf_storyboard_parent"
                      parent))
            "the storyboard points at the parent")
          (is-false (member board (cft-collected :cf-parents parent)
                       :test #'equal)
            "and is no victim")
          (is (equal parent (be-delete :cf-parents parent "admin"))
            "be-delete returns the deleted record's id")
          (is-true (cdt-gone-p "rt_cf_parents" parent)
            "the parent is gone whole")
          (is-true (cdt-gone-p "rt_cf_photos" photo)
            "the photo is gone whole")
          (is-false (cft-on-disk-p photo-path) "with its file")
          (is (= 1 (cdt-count "rt_cf_storyboards" "id" board))
            "the storyboard row stands")
          (is-true (cdt-single
                     (format nil "select cf_storyboard_parent is null ~
                                  from rt_cf_storyboards where id = $1")
                     board)
            "its parent reference reads NULL")
          (is-true (cdt-resource-p board) "its resource stands")
          (is (equal links (cdt-links board))
            "with identical role links")
          (is-true (cft-on-disk-p board-path)
            "and its file is still on disk"))
        (is (equal before (cdt-orphan-ids))
          "no orphan is new: ~a" (cdt-orphan-ids))))))

(test cft-a-live-name-in-another-leaf-table-vetoes-removal
  "The guard, fed by hand. The two leaf types store under one tree, so
  one path is one file: a candidate path that a row of the other leaf —
  or of the same leaf — still names is kept, and its file stays, and the
  guard only reads. The live names of a whole tree are read before any
  file in it is touched: a doomed candidate beside a live one is
  removed, and the live one kept."
  (cft-with-cleanups
    (let* ((folder (cft-folder (cft-folder-name "veto")))
           (board-path (u:join-paths folder "board.png"))
           (alive-path (u:join-paths folder "alive.png"))
           (doomed-path (u:join-paths folder "doomed.png"))
           (board (cft-file :cf-storyboards board-path))
           (alive (cft-photo alive-path))
           (doomed (cft-photo doomed-path)))
      (is (eq (parent-type :cf-photos) (parent-type :cf-storyboards))
        "precondition: the two leaves store under one tree")
      (is (equal (fs-path :cf-photos board-path)
                 (fs-path :cf-storyboards board-path))
        "precondition: one path is one file")
      (is (equal (list :removed 0 :kept 1 :failed 0)
                 (remove-cascade-files
                   (list (cft-entry (u:uuid) board-path))))
        "a path a storyboard row still names is kept")
      (is-true (cft-on-disk-p board-path)
        "the storyboard's file is still on disk")
      (is-true (cdt-stands-p "rt_cf_storyboards" board)
        "and its row stands whole: the guard only reads")
      (is (equal (list :removed 0 :kept 1 :failed 0)
                 (remove-cascade-files
                   (list (list :type :cf-storyboards :id (u:uuid)
                         :path alive-path))))
        "and so is one a live photo names")
      (is-true (cft-on-disk-p alive-path)
        "the live photo's file is still on disk")
      ;; the state the cleanup really runs in: the doomed row is gone
      (cft-gone-rows :cf-photos "rt_cf_photos" (list doomed))
      (is (equal (list :removed 1 :kept 1 :failed 0)
                 (remove-cascade-files
                   (list (cft-entry doomed doomed-path)
                     (cft-entry (u:uuid) board-path))))
        "beside a live name, a doomed file goes and the live one stays")
      (is-false (cft-on-disk-p doomed-path))
      (is-true (cft-on-disk-p board-path)))))

(test cft-unremovable-paths-are-reported-and-never-resolved
  "A victim whose stored path is no path a file may be removed by is
  left alone and counted failed — and so is an entry of a type that is
  no file leaf — each with its own error line. None is ever resolved
  against the file system: no live name is looked up, no file is
  touched. The root, a directory, a relative path, a path with an empty,
  `.` or `..` segment, and one holding a backslash or a control
  character are all refused; a valid path is returned as it is."
  (let* ((control (format nil "/a/b~c.png" (code-char 10)))
         (entries
           (list
             (list :type :cf-photos :id "root" :path "/")
             (list :type :cf-photos :id "directory" :path "/a/")
             (list :type :cf-photos :id "relative" :path "a.png")
             (list :type :cf-photos :id "dot-dot" :path "/a/../b.png")
             (list :type :cf-photos :id "dot" :path "/a/./b.png")
             (list :type :cf-photos :id "empty" :path "/a//b.png")
             (list :type :cf-photos :id "backslash" :path "/a\\b.png")
             (list :type :cf-photos :id "control" :path control)
             (list :type :cf-items :id "plain" :path "/a/b.png"))))
    (cft-with-spy (cascade-live-paths guarded)
      (cft-with-spy (cascade-unlink-file unlinked)
        (let ((text (cft-log
                      (lambda () (remove-cascade-files entries)))))
          (is-false guarded "no live name was looked up")
          (is-false unlinked "and no file was touched")
          (is (equal (list :removed 0 :kept 0 :failed 9) (cft-counts text))
            "every entry is counted failed")
          (is (= 9 (length (cft-log-lines text "not a removable path")))
            "with an error line each")
          (dolist (entry entries)
            (is (search (format nil "id=~a" (getf entry :id)) text)
              "the line names the row: ~a" (getf entry :id)))))))
  (is-false (valid-cascade-file-path ""))
  (is-false (valid-cascade-file-path nil))
  (is-false (valid-cascade-file-path 42))
  (is (equal "/dir with space/f,ile.png"
             (valid-cascade-file-path "/dir with space/f,ile.png"))))

;;; ---------------------------------------------------------------------------
;;; The custom delete, and the cascade through a non-leaf
;;; ---------------------------------------------------------------------------

(test cft-user-delete-removes-the-files-of-the-users-photos
  "The custom :delete path. :users deletes through rbac-remove-user,
  not the :auto arm, and the walk is not confined to :auto: a photo
  attached to a scratch user by its user reference is taken by the
  user's delete — row, resource, role links and file — while a photo of
  nobody in the same folder stands. be-delete returns the user's id."
  (cft-with-cleanups
    (let* ((folder (cft-folder (cft-folder-name "user")))
           (user-id (cft-user "cft-user-photos"))
           (mine-path (u:join-paths folder "mine.png"))
           (theirs-path (u:join-paths folder "theirs.png"))
           (mine (cft-photo mine-path))
           (theirs (cft-photo theirs-path))
           (before (cdt-orphan-ids)))
      (cft-link :cf-photos mine :user user-id)
      (is (= 1 (cdt-count "rt_cf_photos" "cf_photo_user" user-id))
        "the photo points at the user")
      (is (equal (list mine) (cft-collected :users user-id))
        "the walk from a user row reaches the photo")
      (is (equal user-id (be-delete :users user-id "admin"))
        "be-delete returns the deleted user's id")
      (is-false (a:get-id *rbac* "users" "cft-user-photos")
        "the user is gone")
      (is-true (cdt-gone-p "rt_cf_photos" mine)
        "the user's photo is gone whole")
      (is-false (cft-on-disk-p mine-path) "and its file went with it")
      (is-true (cdt-stands-p "rt_cf_photos" theirs)
        "the unattached photo stands whole")
      (is-true (cft-on-disk-p theirs-path) "with its file")
      (is (equal before (cdt-orphan-ids))
        "no orphan is new: ~a" (cdt-orphan-ids)))))

(test cft-cascade-through-a-directory-takes-the-photo-not-the-folder
  "Through a non-leaf that owns a path. A directory row points at the
  parent and a photo points at that directory: deleting the parent takes
  the directory row and the photo row by the cascade, and the photo's
  file — collected through the directory. The directory's own path is
  nobody's to take: its folder stays on disk, and a photo stored under
  it by path alone, linked to no row the cascade takes, keeps its row
  and its file. No orphan is new."
  (cft-with-cleanups
    (let ((before (cdt-orphan-ids)))
      (is (null before) "clean baseline: no orphan stands — ~a" before)
      (let* ((folder (cft-folder (cft-folder-name "through")))
             (parent (be-insert :cf-parents
                        (list :name "cft-parent-through") "admin"))
             (shoot (cft-folder "shoot/" folder))
             (shoot-id (cft-folder-id shoot))
             (attached-path (u:join-paths shoot "attached.png"))
             (loose-path (u:join-paths shoot "loose.png"))
             (attached (cft-photo attached-path))
             (loose (cft-photo loose-path)))
        (cft-link :directories shoot-id :parent parent)
        (cft-link :cf-photos attached :directory shoot-id)
        (is-true (cft-folder-on-disk-p shoot)
          "precondition: the folder is on disk")
        (let ((entries (cascade-file-paths :cf-parents parent)))
          (is (equal (cdt-sorted (list shoot-id attached))
                     (cdt-sorted (mapcar (lambda (entry)
                                           (getf entry :id))
                                  entries)))
            "the walk passes through the directory row to the photo")
          (is-false (getf (find shoot-id entries
                            :key (lambda (entry) (getf entry :id)))
                            :path)
            "and collects no path for the directory: its folder is not ~
             a file to take"))
        (is (equal parent (be-delete :cf-parents parent "admin"))
          "be-delete returns the deleted record's id")
        (is-true (cdt-gone-p "rt_directories" shoot-id)
          "the directory row went by the cascade")
        (is-true (cdt-gone-p "rt_cf_photos" attached)
          "the photo pointing at it is gone whole")
        (is-false (cft-on-disk-p attached-path)
          "and its file went with it")
        (is-true (cft-folder-on-disk-p shoot)
          "the folder stays on disk")
        (is-true (cdt-stands-p "rt_cf_photos" loose)
          "the photo under it by path alone stands whole")
        (is-true (cft-on-disk-p loose-path) "and its file")
        (is (equal before (cdt-orphan-ids))
          "no orphan is new: ~a" (cdt-orphan-ids))))))

;;; ---------------------------------------------------------------------------
;;; A direct delete: its own, and the listing under a directory
;;; ---------------------------------------------------------------------------

(test cft-leaf-delete-removes-only-its-own-file
  "The control for existing behavior: deleting one photo through
  be-delete takes its row, its resource, its role links and its file;
  the sibling beside it, linked to nothing, keeps its row, its
  resource, identical role links and its file. A photo nothing points
  at collects nothing, and its own file goes the way it always did —
  not through the cascade cleanup."
  (cft-with-cleanups
    (let* ((folder (cft-folder (cft-folder-name "leaf")))
           (a-path (u:join-paths folder "a.png"))
           (b-path (u:join-paths folder "b.png"))
           (a (cft-photo a-path))
           (b (cft-photo b-path))
           (b-links (cdt-links b)))
      (is-true (cft-on-disk-p a-path) "the first file is on disk")
      (is-true (cft-on-disk-p b-path) "the second file is on disk")
      (is-true b-links "the sibling's resource has role links")
      (is-false (cascade-file-paths :cf-photos a)
        "a photo nothing points at collects nothing")
      (cft-with-spy (cascade-unlink-file unlinked)
        (is (equal a (be-delete :cf-photos a "admin"))
          "be-delete returns the deleted record's id")
        (is-false unlinked
          "the record's own file was not removed by the cascade ~
           cleanup"))
      (is-true (cdt-gone-p "rt_cf_photos" a)
        "the deleted leaf is gone whole")
      (is-false (cft-on-disk-p a-path) "and its file went with it")
      (is-true (cdt-stands-p "rt_cf_photos" b)
        "the sibling stands whole")
      (is (equal b-links (cdt-links b))
        "with identical role links")
      (is-true (cft-on-disk-p b-path)
        "and its file is still on disk"))))

(test cft-directory-delete-takes-the-file-of-a-photo-outside-it
  "The recursive listing goes by path prefix, not by foreign key, and
  each entry it deletes is a root of its own cascade. A directory holds
  one photo; a photo outside the directory points at it; a third,
  linked to nothing, sits beside that one. Deleting the directory takes
  its listing and the folder, the outside photo by its reference to a
  listed one, and both files — while the third photo keeps its row and
  its file."
  (cft-with-cleanups
    (let* ((folder (cft-folder (cft-folder-name "listing")))
           (inner (cft-folder "inner/" folder))
           (inner-id (cft-folder-id inner))
           (inside-path (u:join-paths inner "inside.png"))
           (outside-path (u:join-paths folder "outside.png"))
           (unrelated-path (u:join-paths folder "unrelated.png"))
           (inside (cft-photo inside-path))
           (outside (cft-photo outside-path))
           (unrelated (cft-photo unrelated-path)))
      (cft-link :cf-photos outside :photo inside)
      (is-true (cft-folder-on-disk-p inner)
        "precondition: the folder is on disk")
      (is-true (every #'cft-on-disk-p
                  (list inside-path outside-path unrelated-path))
        "precondition: all three files are on disk")
      (is (equal inner-id (be-delete :directories inner-id "admin"))
        "be-delete returns the deleted record's id")
      (is-true (cdt-gone-p "rt_directories" inner-id)
        "the directory row is gone whole")
      (is-true (cdt-gone-p "rt_cf_photos" inside)
        "the photo inside it is gone whole")
      (is-true (cdt-gone-p "rt_cf_photos" outside)
        "and the photo outside it that pointed at that one")
      (is-false (cft-on-disk-p inside-path)
        "the inside file went")
      (is-false (cft-on-disk-p outside-path)
        "and the outside file with it")
      (is-false (cft-folder-on-disk-p inner)
        "the folder is gone: its listing was deleted, and it was empty")
      (is-true (cdt-stands-p "rt_cf_photos" unrelated)
        "the unrelated photo stands whole")
      (is-true (cft-on-disk-p unrelated-path)
        "and its file is still on disk"))))

(test cft-missing-bytes-do-not-block-the-delete
  "A victim whose file is already gone — the row stood, its bytes did
  not — is no error: the delete returns the parent's id, the rows go
  whole, the sibling victim's file is still removed, and the summary
  counts the absent file as removed, nothing as failed."
  (cft-with-cleanups
    (let* ((folder (cft-folder (cft-folder-name "missing")))
           (parent (be-insert :cf-parents
                      (list :name "cft-parent-missing") "admin"))
           (gone-path (u:join-paths folder "gone.png"))
           (present-path (u:join-paths folder "present.png"))
           (gone (cft-photo gone-path))
           (present (cft-photo present-path))
           text)
      (cft-link :cf-photos gone :parent parent)
      (cft-link :cf-photos present :parent parent)
      (delete-file (fs-path :cf-photos gone-path))
      (is-false (cft-on-disk-p gone-path)
        "precondition: one victim's file is already gone")
      (is-true (cft-on-disk-p present-path)
        "precondition: the other's is still there")
      (setf text
        (cft-log
          (lambda ()
            (is (equal parent (be-delete :cf-parents parent "admin"))
              "be-delete returns the deleted record's id"))))
      (is-true (cdt-gone-p "rt_cf_photos" gone))
      (is-true (cdt-gone-p "rt_cf_photos" present))
      (is-false (cft-on-disk-p present-path)
        "the sibling's file went with its row")
      (is (equal (list :removed 2 :kept 0 :failed 0) (cft-counts text))
        "and the cleanup counted no failure"))))

(test cft-denied-and-unmatched-deletes-touch-nothing
  "Authorization is decided once, on the record asked for, and ahead of
  the work. The rows are the admin's own, by the exclusive role every
  insert gives a row; a scratch user with no such right, and an admin
  naming a record that does not exist: each delete returns nil, collects
  nothing, removes nothing, runs no hook, and every row and file stands
  as it did."
  (cft-with-cleanups
    (let* ((folder (cft-folder (cft-folder-name "denied")))
           (parent (be-insert :cf-parents
                      (list :name "cft-parent-denied") "admin"))
           (path (u:join-paths folder "a.png"))
           (photo (cft-photo path))
           (parent-links (cdt-links parent)))
      (cft-link :cf-photos photo :parent parent)
      (cft-user "cft-plain")
      (is-true (cft-on-disk-p path) "precondition: the file is on disk")
      (cft-with-spy (cascade-child-rows collected)
        (cft-with-spy (cascade-unlink-file unlinked)
          (is (null (be-delete :cf-parents parent "cft-plain"))
            "a delete the caller is not allowed returns nil")
          (is (null (be-delete :cf-parents (u:uuid) "admin"))
            "a delete matching no record returns nil")
          (is-false collected "no descendant statement ran")
          (is-false unlinked "and no file was touched")))
      (is (null *cft-hook-log*) "and no hook ran")
      (is-true (cdt-stands-p "rt_cf_parents" parent)
        "the parent stands whole")
      (is (equal parent-links (cdt-links parent))
        "with identical role links")
      (is-true (cdt-stands-p "rt_cf_photos" photo)
        "the photo stands whole")
      (is-true (cft-on-disk-p path) "and its file is still on disk"))))

(test cft-no-descendant-query-for-an-unreachable-type
  "With no edge leaving the type, nothing below its deletion runs. A
  storyboard — nothing points at it on delete cascade — collects
  nothing, and when a directory's listing takes one, no descendant
  statement is read for it and its row is not looked up for a root; the
  photo and the subdirectory beside it in the same listing — types an
  edge does leave — get both, as the control. Nothing below either file
  is removed by the cascade cleanup: no row pointed at them."
  (cft-with-cleanups
    (let* ((folder (cft-folder (cft-folder-name "unreachable")))
           (inner (cft-folder "inner/" folder))
           (inner-id (cft-folder-id inner))
           (board-path (u:join-paths inner "board.png"))
           (photo-path (u:join-paths inner "photo.png"))
           (board (cft-file :cf-storyboards board-path))
           (photo (cft-photo photo-path)))
      (is-false (cascade-reaches-files-p :cf-storyboards)
        "no edge leaves a storyboard: its target points at it, on set ~
         null")
      (is-true (cascade-reaches-files-p :cf-photos)
        "control: the self edge leaves a photo")
      (cft-with-spy (cascade-child-rows collected)
        (cft-with-spy (fs-row-id looked-up)
          (cft-with-spy (cascade-unlink-file unlinked)
            (is (null (cascade-file-paths :cf-storyboards board))
              "collecting from a storyboard finds nothing")
            (is-false collected "with no descendant statement")
            (is-false looked-up "and no row looked up for a root")
            (is (equal inner-id (be-delete :directories inner-id "admin"))
              "the directory's own delete returns its id")
            (is (equal (cdt-sorted (list photo-path inner))
                       (cdt-sorted (cft-spy-values looked-up)))
              "in the listing, the photo's row and the directory's own ~
               were looked up as roots — the storyboard's was not")
            (is (= 2 (length collected))
              "one statement for each of the two roots an edge leaves")
            (is-false (find :cf-storyboards collected
                        :key (lambda (arguments)
                               (second (first arguments))))
              "and no statement was read for a storyboard")
            (is-true (every
                        (lambda (arguments)
                          (eq (second (first arguments)) :cf-photos))
                        collected)
              "every statement read was about photos: ~a" collected)
            (is-false unlinked
              "nothing below either file was removed by the cascade ~
               cleanup"))))
      (is-true (cdt-gone-p "rt_cf_storyboards" board))
      (is-true (cdt-gone-p "rt_cf_photos" photo))
      (is-true (cdt-gone-p "rt_directories" inner-id))
      (is-false (cft-on-disk-p board-path))
      (is-false (cft-on-disk-p photo-path))
      (is-false (cft-folder-on-disk-p inner)))))

;;; ---------------------------------------------------------------------------
;;; The failure policy
;;; ---------------------------------------------------------------------------

(test cft-failing-pre-hook-leaves-everything-standing
  "The pre-delete hook runs ahead of the work. When it signals, nothing
  below it happens: no descendant statement, no unlink, no post-delete
  hook, and the parent, the photo, its resource, its role links and both
  files stand as they did."
  (cft-with-cleanups
    (let* ((folder (cft-folder (cft-folder-name "refuse")))
           (parent (be-insert :cf-parents
                      (list :name "cft-parent-refuse") "admin"))
           (path (u:join-paths folder "a.png"))
           (photo (cft-photo path)))
      (cft-link :cf-photos photo :parent parent)
      (setf *cft-refuse* "cft-parent-refuse")
      (cft-with-spy (cascade-child-rows collected)
        (cft-with-spy (cascade-unlink-file unlinked)
          (signals error (be-delete :cf-parents parent "admin"))
          (is-false collected "a refused delete collects nothing")
          (is-false unlinked "and removes nothing")))
      (is (equal (list (list :hook :pre-delete :type-key :cf-parents
                         :id parent :watch :absent))
                 *cft-hook-log*)
        "the pre-delete hook ran, and nothing after it")
      (is-true (cdt-stands-p "rt_cf_parents" parent)
        "the parent stands whole")
      (is-true (cdt-stands-p "rt_cf_photos" photo)
        "the photo stands whole")
      (is-true (cft-on-disk-p path) "and its file is still on disk"))))

(test cft-collection-failure-leaves-the-root-and-its-files-intact
  "A collection that fails signals before the delete. The descendant
  statement replaced by one that signals: be-delete signals, and the
  root keeps everything — the parent, the photo, its resource, its role
  links and both files stand, a delete refused, not a file lost. The
  pre-delete hook has run, as it does ahead of the delete arm; no
  post-delete hook does."
  (cft-with-cleanups
    (let* ((folder (cft-folder (cft-folder-name "collect")))
           (parent (be-insert :cf-parents
                      (list :name "cft-parent-collect") "admin"))
           (path (u:join-paths folder "a.png"))
           (photo (cft-photo path)))
      (cft-link :cf-photos photo :parent parent)
      (cft-with-replacement (cascade-child-rows
                              (lambda (&rest arguments)
                                (declare (ignore arguments))
                                (error "cft: collection failed")))
        (cft-with-spy (cascade-unlink-file unlinked)
          (signals error (be-delete :cf-parents parent "admin"))
          (is-false unlinked "no file was touched")))
      (is (equal (list (list :hook :pre-delete :type-key :cf-parents
                         :id parent :watch :absent))
                 *cft-hook-log*)
        "the pre-delete hook ran, and the post-delete hook did not")
      (is-true (cdt-stands-p "rt_cf_parents" parent)
        "the parent stands whole")
      (is-true (cdt-stands-p "rt_cf_photos" photo)
        "the photo stands whole")
      (is-true (cft-on-disk-p path) "and its file is still on disk"))))

(test cft-a-delete-that-removes-nothing-leaves-live-names-protected
  "The guard, as the wrapper uses it. A delete thunk that removes
  nothing — and one that signals — leaves every file where it was: the
  rows still stand and still name them. The wrapper returns the thunk's
  own values, and passes a signaling thunk's condition through
  untouched."
  (cft-with-cleanups
    (let* ((folder (cft-folder (cft-folder-name "noop")))
           (parent (be-insert :cf-parents
                      (list :name "cft-parent-noop") "admin"))
           (a-path (u:join-paths folder "a.png"))
           (b-path (u:join-paths folder "b.png"))
           (a (cft-photo a-path))
           (b (cft-photo b-path)))
      (cft-link :cf-photos a :parent parent)
      (cft-link :cf-photos b :parent parent)
      (is (equal (list :removed 0 :kept 2 :failed 0)
                 (remove-cascade-files
                   (cascade-file-paths :cf-parents parent)))
        "at the helper: the files of rows still standing are kept")
      (cft-with-spy (cascade-unlink-file unlinked)
        (is (equal '(:done 7)
                   (multiple-value-list
                     (delete-with-cascade-files :cf-parents parent
                       (lambda () (values :done 7)))))
          "the wrapper returns the thunk's own values")
        (let ((condition
                (handler-case
                    (delete-with-cascade-files :cf-parents parent
                      (lambda () (error "cft: the delete itself failed")))
                  (error (e) e))))
          (is-true (and condition
                     (search "the delete itself failed"
                       (princ-to-string condition)))
            "and passes a signaling thunk's condition through untouched"))
        (is-false unlinked "no file was touched by either"))
      (is-true (every (lambda (id) (cdt-stands-p "rt_cf_photos" id))
                  (list a b)))
      (is-true (every #'cft-on-disk-p (list a-path b-path))
        "and both files are still on disk")
      (is-true (cdt-stands-p "rt_cf_parents" parent)))))

(test cft-guard-failure-skips-the-tree-and-never-the-delete
  "When the live-name check fails, the whole tree is skipped — no unlink
  is attempted — the files are left, counted failed and logged. At
  be-delete: a delete that has happened is never failed on account of
  its files — it returns the id, the rows are gone, the post-delete hook
  ran, and the files stay behind, logged."
  (cft-with-cleanups
    (let* ((folder (cft-folder (cft-folder-name "guard")))
           (parent (be-insert :cf-parents
                      (list :name "cft-parent-guard") "admin"))
           (a-path (u:join-paths folder "a.png"))
           (b-path (u:join-paths folder "b.png"))
           (d-path (u:join-paths folder "d.png"))
           (e-path (u:join-paths folder "e.png"))
           (a (cft-photo a-path))
           (b (cft-photo b-path))
           (d (cft-photo d-path))
           (e (cft-photo e-path))
           (fails (lambda (&rest arguments)
                    (declare (ignore arguments))
                    (error "cft: the live-name check failed")))
           counts helper-log delete-log)
      (cft-link :cf-photos a :parent parent)
      (cft-link :cf-photos b :parent parent)
      (cft-with-spy (cascade-unlink-file unlinked)
        (cft-with-replacement (cascade-live-paths fails)
          ;; the helper, on rows already gone
          (cft-gone-rows :cf-photos "rt_cf_photos" (list d e))
          (setf helper-log
            (cft-log
              (lambda ()
                (setf counts (remove-cascade-files
                               (list (cft-entry d d-path)
                                 (cft-entry e e-path)))))))
          ;; the same failure behind a real delete, whose victims the
          ;; thunk takes
          (setf delete-log
            (cft-log
              (lambda ()
                (is (equal parent (be-delete :cf-parents parent "admin"))
                  "the finished delete returns the record's id")))))
        (is-false unlinked "no unlink was attempted by either"))
      (is (equal (list :removed 0 :kept 0 :failed 2) counts)
        "at the helper: both files are left and counted failed")
      (is (= 1 (length (cft-log-lines helper-log
                           "the live-name check failed")))
        "one error line, naming the failure")
      (is (equal (list :removed 0 :kept 0 :failed 2)
                 (cft-counts delete-log))
        "at be-delete the same summary")
      (is (= 1 (length (cft-log-lines delete-log
                           "the live-name check failed"))))
      (is-true (cdt-gone-p "rt_cf_parents" parent)
        "the parent is gone whole")
      (is-true (every (lambda (id) (cdt-gone-p "rt_cf_photos" id))
                  (list a b)))
      (is (equal (list (list :hook :post-delete :type-key :cf-parents
                         :id parent :watch :absent)
                       (list :hook :pre-delete :type-key :cf-parents
                         :id parent :watch :absent))
                 *cft-hook-log*)
        "the post-delete hook ran after the failed cleanup")
      (is-true (every #'cft-on-disk-p (list a-path b-path d-path e-path))
        "and every file is still on disk"))))

(test cft-failing-unlink-leaves-its-file-not-its-sibling
  "A removal that fails leaves its file and fails nothing else: its
  sibling's file is removed, the error is logged with the row and its
  path, the summary counts it, and the delete that already happened
  stands — the rows gone whole, the id returned, the post-delete hook
  run. At the helper, on rows already gone, the counts are the same."
  (cft-with-cleanups
    (let* ((folder (cft-folder (cft-folder-name "unlink")))
           (parent (be-insert :cf-parents
                      (list :name "cft-parent-unlink") "admin"))
           (a-path (u:join-paths folder "a.png"))
           (b-path (u:join-paths folder "b.png"))
           (d-path (u:join-paths folder "d.png"))
           (e-path (u:join-paths folder "e.png"))
           (a (cft-photo a-path))
           (b (cft-photo b-path))
           (d (cft-photo d-path))
           (e (cft-photo e-path))
           counts helper-log delete-log)
      (cft-link :cf-photos a :parent parent)
      (cft-link :cf-photos b :parent parent)
      ;; the helper, on rows already gone: e's removal signals, d's is
      ;; the helper itself
      (cft-gone-rows :cf-photos "rt_cf_photos" (list d e))
      (cft-with-failing-unlink (e-path)
        (setf helper-log
          (cft-log
            (lambda ()
              (setf counts (remove-cascade-files
                             (list (cft-entry d d-path)
                               (cft-entry e e-path))))))))
      (is (equal (list :removed 1 :kept 0 :failed 1) counts)
        "at the helper: one removed, one failed")
      (is (equal (list :removed 1 :kept 0 :failed 1)
                 (cft-counts helper-log))
        "and its summary says so")
      ;; the same failure behind a real delete: b's removal signals
      (setf *cft-watch* b-path)
      (cft-with-failing-unlink (b-path)
        (setf delete-log
          (cft-log
            (lambda ()
              (is (equal parent (be-delete :cf-parents parent "admin"))
                "the finished delete returns the record's id")))))
      (dolist (capture (list (list helper-log e e-path)
                             (list delete-log b b-path)))
        (let* ((text (first capture))
               (row (second capture))
               (path (third capture))
               (line (first (cft-log-lines text
                             "cascade file not removed"))))
          (is-true (and line
                     (search (format nil "id=~a" row) line)
                     (search (format nil "path=~a" path) line))
            "one error line, naming the row ~a and its path ~a"
            row path)))
      (is (equal (list :removed 1 :kept 0 :failed 1)
                 (cft-counts delete-log))
        "at be-delete the same summary")
      (is-true (cdt-gone-p "rt_cf_parents" parent)
        "the parent is gone whole")
      (is-true (every (lambda (id) (cdt-gone-p "rt_cf_photos" id))
                  (list a b)))
      (is (equal (list (list :hook :post-delete :type-key :cf-parents
                         :id parent :watch t)
                       (list :hook :pre-delete :type-key :cf-parents
                         :id parent :watch t))
                 *cft-hook-log*)
        "the post-delete hook ran, after the cleanup that left the file")
      (is-false (cft-on-disk-p a-path) "the sibling's file went")
      (is-false (cft-on-disk-p d-path) "the helper's other file went")
      (is-true (cft-on-disk-p b-path)
        "the file whose removal failed stays on disk")
      (is-true (cft-on-disk-p e-path)
        "and the helper's"))))
