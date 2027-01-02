(in-package :data-ui)

;;; ---------------------------------------------------------------------------
;;; The SPA selector contract, held together (no DB)
;;; ---------------------------------------------------------------------------
;;;
;;; The contract of backlog item "HTML widget, stylesheet slot, and CSS
;;; selectors" is spelled three times — as data (tests/fixtures/
;;; css-interface.json), as the constants the components render with
;;; (web/src/dui.ts) and as the designer's reference (docs/styling.md).
;;; A name in one and not another is a typo waiting for a stylesheet to
;;; depend on it, so this suite reads the three files and holds them
;;; together, and checks that every constant is used by a component and
;;; that the documentation's executable examples are legal — its CSS in
;;; the restricted grammar, its HTML a fixed point of the sanitizer.

(def-suite css-interface-suite
  :description "the selector contract: fixture, constants, docs, use (no DB)")

(in-suite css-interface-suite)

(defparameter *ci-fixture*
  (u:join-paths *package-root* "tests" "fixtures" "css-interface.json"))
(defparameter *ci-dui* (u:join-paths *package-root* "web" "src" "dui.ts"))
(defparameter *ci-doc* (u:join-paths *package-root* "docs" "styling.md"))
(defparameter *ci-web-dir* (u:join-paths *package-root* "web" "src"))

(defun ci-read ()
  "The contract fixture as string-keyed hash tables, arrays as vectors."
  (let ((yason:*parse-json-booleans-as-symbols* t))
    (y:parse (u:slurp *ci-fixture*) :json-arrays-as-vectors t
      :object-as :hash-table)))

(defun ci-entries (table key)
  "The vector under KEY of the fixture TABLE, as a list."
  (coerce (gethash key table) 'list))

(defun ci-constant-names (table)
  "The names of the contract that are constants in dui.ts: every
  attribute and class name, and the values that have a constant table
  of their own (the views, the sections, the controls, the forms, the
  sort directions)."
  (append
    (loop for group in '("bodyAttributes" "structuralAttributes")
      append (loop for entry in (ci-entries table group)
               collect (gethash "name" entry)
               when (gethash "constTable" entry)
               append (coerce (gethash "values" entry) 'list)))
    (mapcar (lambda (entry) (gethash "name" entry))
      (ci-entries table "classes"))
    (list (gethash "stylesheetId" table))))

(defun ci-names (table)
  "Every name of the contract in TABLE: the attribute, class and value
  names, the stylesheet element's id and the safe-mode spellings —
  what docs/styling.md has to name."
  (append
    (loop for group in '("bodyAttributes" "structuralAttributes")
      append (loop for entry in (ci-entries table group)
               collect (gethash "name" entry)
               append (coerce (gethash "values" entry) 'list)))
    (mapcar (lambda (entry) (gethash "name" entry))
      (ci-entries table "classes"))
    (list (gethash "stylesheetId" table))
    (loop for key in '("queryParameter" "on" "off" "storageKey")
      collect (gethash key (gethash "safeMode" table)))))

(defun ci-camel (value)
  "VALUE with every hyphen removed and the letter after it uppercased:
  saved-views is savedViews, as dui.ts spells its constant."
  (with-output-to-string (out)
    (loop for c across value
      with up = nil
      if (char= c #\-) do (setf up t)
      else do (write-char (if up (char-upcase c) c) out)
               (setf up nil))))

(defun ci-dui-literals ()
  "Every single-quoted literal of dui.ts that spells a contract name —
  data-dui-… or dui-… — or a value of one."
  (loop for match in (re:all-matches-as-strings "'([^']+)'"
          (u:slurp *ci-dui*))
    ;; cl-ppcre answers each match as its register vector, or as the
    ;; whole match's string
    for text = (if (stringp match)
                 (string-trim "'" match)
                 (aref match 0))
    when (or (u:starts-with text "data-dui-")
             (u:starts-with text "dui-"))
    collect text))

(defun ci-source-files ()
  "The TypeScript sources that render the contract, dui.ts excepted."
  (loop for file in (directory (u:join-paths *ci-web-dir* "*.ts*"))
    unless (member (file-namestring file) '("dui.ts")
                    :test #'string=)
    collect file))

(defun ci-used-outside-dui (token)
  "T when TOKEN — `DUI_CLASS.shell`, `DUI_CONTROL.add` — appears in a
  TypeScript source other than dui.ts."
  (loop for file in (ci-source-files)
    thereis (search token (u:slurp file))))

(defun ci-fenced (text language)
  "The fenced blocks of TEXT opened as ```LANGUAGE — each block's lines
  joined with newlines, in order."
  (loop with lines = (re:split "\\n" text)
    with open = nil and block = nil and blocks = nil
    for line in lines
    if (and (not open) (string= line (concatenate 'string "```" language)))
      do (setf open t block nil)
    else if (and open (string= line "```"))
      do (setf open nil)
         (push (format nil "~{~a~^~%~}" (nreverse block)) blocks)
    else if open
      do (push line block)
    finally (return (nreverse blocks))))

(test ci-fixture-shape
  "The fixture is version 1 with the four groups, the stylesheet id and
  the safe-mode spellings; the values are the ones the plan names."
  (let ((table (ci-read)))
    (is (= 1 (gethash "version" table)))
    (is (= 7 (length (ci-entries table "bodyAttributes"))))
    (is (= 6 (length (ci-entries table "structuralAttributes"))))
    (is (= 28 (length (ci-entries table "classes"))))
    (is (string= "dui-site-stylesheet" (gethash "stylesheetId" table)))
    (is (string= "nostyle"
          (gethash "queryParameter" (gethash "safeMode" table))))
    (is (string= "dui-nostyle"
          (gethash "storageKey" (gethash "safeMode" table))))))

(test ci-names-in-constants
  "Every name of the fixture is a literal of dui.ts, and every
  contract literal of dui.ts is in the fixture: neither list has a
  name the other lacks."
  (let* ((table (ci-read))
         (names (ci-constant-names table))
         (literals (remove-duplicates (ci-dui-literals) :test #'string=))
         (source (u:slurp *ci-dui*)))
    (loop for name in names
      do (is (search (format nil "'~a'" name) source)
          "constant missing for ~s" name))
    (loop for literal in literals
      do (is (member literal names :test #'string=)
          "constant ~s is not in the fixture" literal))))

(test ci-names-in-docs
  "docs/styling.md names every attribute, class, value, the stylesheet
  element's id and the safe-mode spellings."
  (let ((doc (u:slurp *ci-doc*)))
    (loop for name in (ci-names (ci-read))
      do (is (search name doc) "docs/styling.md does not name ~s" name))))

(test ci-constants-used
  "Every constant of the contract is read by a component: no name is
  defined and documented but rendered by nothing."
  (let ((table (ci-read)))
    ;; the context attributes go on <body> through DUI_ATTR alone
    (loop for entry in (ci-entries table "bodyAttributes")
      for token = (format nil "DUI_ATTR.~a" (gethash "const" entry))
      do (is (ci-used-outside-dui token)
           "~a is used by no component" token))
    ;; a structural attribute may also be spelled as itself in JSX
    ;; (data-dui-tab={…}): the literal attribute followed by = counts
    (loop for entry in (ci-entries table "structuralAttributes")
      for name = (gethash "name" entry)
      do (is (or (ci-used-outside-dui
                   (format nil "DUI_ATTR.~a" (gethash "const" entry)))
                 (ci-used-outside-dui (format nil "~a=" name)))
          "~a is rendered by no component" name))
    (loop for entry in (ci-entries table "classes")
      for token = (format nil "DUI_CLASS.~a" (gethash "const" entry))
      do (is (ci-used-outside-dui token)
          "~a is used by no component" token))
    ;; the generated-action values: one constant each, used where the
    ;; action is rendered
    (loop for entry in (ci-entries table "structuralAttributes")
      when (string= "control" (gethash "const" entry))
      do (loop for value in (coerce (gethash "values" entry) 'list)
               for token = (format nil "DUI_CONTROL.~a" (ci-camel value))
               do (is (ci-used-outside-dui token)
                    "~a is used by no component" token)))))

(test ci-docs-css-is-legal
  "Every css block of docs/styling.md is a stylesheet the restricted
  grammar accepts, byte for byte as the reader would paste it."
  (let ((blocks (ci-fenced (u:slurp *ci-doc*) "css")))
    (is (>= (length blocks) 1))
    (loop for block in blocks
      do (is (eq t (valid-stylesheet block)) "block: ~s" block))))

(test ci-docs-html-is-a-fixed-point
  "Every html block of docs/styling.md survives a save unchanged: the
  documentation shows fragments as the sanitizer stores them."
  (let ((blocks (ci-fenced (u:slurp *ci-doc*) "html")))
    (is (>= (length blocks) 1))
    (loop for block in blocks
      do (is (string= block (sanitize-html-field block))
          "block: ~s" block))))

(test ci-docs-landing-scope
  "The documentation's worked example is scoped as the contract asks:
  the landing scope prefix is spelled out, and author classes live
  under .dui-html."
  (let ((doc (u:slurp *ci-doc*)))
    (is (search "body[data-dui-guest=\"true\"][data-dui-landing=\"true\"][data-dui-type=\"home\"][data-dui-view=\"page\"]"
          doc))
    (is (search ".dui-html .lp-" doc))
    (is (search "/?nostyle=1" doc))
    (is (search "/?nostyle=0" doc))))

(test ci-styling-page-description-css
  "The css example on the built-in Styling page's description is legal
  in the grammar it describes."
  (loop for block in (ci-fenced *styling-page-description* "css")
    do (is (eq t (valid-stylesheet block)) "block: ~s" block)))

(test ci-safe-mode-spellings
  "The safe-mode spellings the fixture names are the ones the app
  reads: siteStylesheet.ts carries the query parameter, the storage
  key and both values."
  (let* ((table (ci-read))
         (source (u:slurp (u:join-paths *ci-web-dir*
                             "siteStylesheet.ts")))
         (safe (gethash "safeMode" table)))
    (is (search (format nil "'~a'" (gethash "queryParameter" safe))
          source))
    (is (search (format nil "'~a'" (gethash "storageKey" safe)) source))
    (is (search (format nil "'~a'" (gethash "on" safe)) source))
    (is (search (format nil "'~a'" (gethash "off" safe)) source))))
