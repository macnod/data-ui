(in-package :data-ui)

;;; ---------------------------------------------------------------------------
;;; HTML widget, stylesheet slot and selector contract tests
;;; ---------------------------------------------------------------------------
;;;
;;; Backlog item "HTML widget, stylesheet slot, and CSS selectors".
;;; Four suites over two models:
;;;
;;; - html-compile-suite and html-sanitizer-suite need no database:
;;;   the compiler matrix of :widget :html, the sanitizer's grammar
;;;   and its plain-text projections (lisp/html-field.lisp).
;;; - html-styling-suite runs on test-model (the :styling type is on
;;;   *base-model*): the stylesheet slot through the real write path
;;;   — sanitize-styling-value, styling-slot and info-settings.
;;; - html-widget-suite runs on the html-widget-test fixture
;;;   (models/test/html-widget-test.lisp, seeded by hw-seed): the write
;;;   path, the read belt, write-through, permissions and the public
;;;   documents.
;;;
;;; The restricted CSS grammar itself is tests/stylesheet-tests.lisp;
;;; the selector contract (fixture, constants, docs, markup) is
;;; tests/css-interface-tests.lisp.

(def-suite html-compile-suite
  :description ":widget :html compiler matrix (bare compile-model, no DB)")

(def-suite html-sanitizer-suite
  :description "the HTML field sanitizer and its projections (no DB)")

(def-suite html-styling-suite
  :description "the :styling stylesheet slot through the write path (test-model)")

(def-suite html-widget-suite
  :description ":widget :html end to end on html-widget-test")

;; ---------------------------------------------------------------------------
;; Compile helpers
;; ---------------------------------------------------------------------------

(defun hw-model (field-plists &key (type-plist '()) (more-types '())
                             (tables '(:wt :users)))
  "A minimal model with one type :wt whose fields are FIELD-PLISTS —
(key . def) pairs — reading the tables TABLES in its :main view,
TYPE-PLIST a plist of extra type-level keys, and MORE-TYPES appended
after it."
  `(:wt
     (:table t
       :create :auto :update :auto :delete :auto
       :type-roles ("hw-users")
       :views (:main (:tables ,tables))
       :fields
       ,(loop
          for (key . def) in field-plists
          appending (list key def))
       :list-form (:fields t)
       :view-form (:fields t)
       :update-form (:fields t)
       :add-form (:fields t)
       ,@type-plist)
     ,@more-types))

(defun hw-html-field (key &key (type :text) (column t) extra source)
  "A field KEY declaring :widget :html on its own text column, one
rule varied at a time: TYPE, COLUMN, EXTRA keys appended, or SOURCE
in place of the own-column :source."
  `(,key :type ,type
         :ui (:widget :html)
         :source ,(or source `(:view :main :column ,key :agg :first))
         :column ,column
         ,@extra))

(defun hw-compile (field-plists &key type-plist more-types
                     (tables '(:wt :users)))
  (getf (compile-model (hw-model field-plists :type-plist type-plist
                         :more-types more-types :tables tables))
    :wt))

(defun hw-compile-error (field-plists &key type-plist more-types
                          (tables '(:wt :users)))
  "The text of the error compiling the model, or :compiled. Any error:
  the compiler reports some rules as validation errors and others as
  plain ones."
  (handler-case
      (progn
        (hw-compile field-plists :type-plist type-plist
          :more-types more-types :tables tables)
        :compiled)
    (error (e) (format nil "~a" e))))

(defun hw-widget-of (compiled key)
  (u:tree-get (getf compiled :fields) key :ui :widget))

(defun hw-title-field ()
  "A stored text title beside the field under test."
  (cons :title
    '(:type :text
      :ui (:widget :textbox)
      :source (:view :main :column :title :agg :first)
      :column t :not-null t :unique t)))

(defun hw-fixture-types ()
  "The :types plist of the html-widget-test fixture, as read from
models/test/html-widget-test.lisp."
  (getf (cadr (read-model-text
                (u:slurp (resolve-model-path "html-widget-test"))))
    :types))

(defun hw-other-type ()
  "A second stored type with a text :body column, in :wt's :main view."
  '(:others (:table t :create :auto :update :auto :delete :auto
             :type-roles ("hw-users")
             :views (:main (:tables (:others)))
             :fields (:body (:type :text
                                 :ui (:widget :textarea)
                                 :source (:view :main :column :body :agg :first)
                                 :column t :not-null t :identity t))
             :list-form (:fields t) :view-form (:fields t)
             :update-form (:fields t) :add-form (:fields t))))

(defun hw-anchor (href)
  "The canonical anchor HW-SANITIZE-HREFS expects: HREF kept, or none."
  (format nil "<a~@[ href=\"~a\"~]>x</a>" href))

(in-suite html-compile-suite)

(test hw-compile-on-text-column
  ":html on a :type :text :column t field reading its own column
compiles, and the compiled :ui carries the widget verbatim; the
engine's sanitizer is appended last on :pre-create and :pre-update of
that type alone."
  (let ((compiled (hw-compile (list (hw-html-field :body)))))
    (is (eq :html (hw-widget-of compiled :body)))
    (let ((pre-create (getf compiled :pre-create))
          (pre-update (getf compiled :pre-update)))
      (is (and (= 1 (length pre-create))
            (eq (car pre-create) #'sanitize-html-fields-hook)))
      (is (and (= 1 (length pre-update))
            (eq (car pre-update) #'sanitize-html-fields-hook))))))

(test hw-compile-without-html-no-hook
  "A type without an :html field gets no sanitizer: nothing appended
to an empty hook list. With an author's function hooks beside the
widget, the sanitizer is appended last on both lists."
  (let ((plain (hw-compile
                (list (cons :body
                        '(:type :text
                          :ui (:widget :textarea)
                          :source (:view :main :column :body :agg :first)
                          :column t))))))
    (is (null (getf plain :pre-create)))
    (is (null (getf plain :pre-update))))
  (let* ((authored (hw-compile
                     (list (hw-html-field :body) (hw-title-field))
                     :type-plist (list :pre-create (list #'identity)
                                       :pre-update (list #'identity))))
         (create (getf authored :pre-create))
         (update (getf authored :pre-update)))
    (is (= 2 (length create)))
    (is (eq #'identity (first create)))
    (is (eq #'sanitize-html-fields-hook (second create)))
    (is (= 2 (length update)))
    (is (eq #'identity (first update)))
    (is (eq #'sanitize-html-fields-hook (second update)))))

(test hw-compile-in-vocabulary
  ":html is in both widget allowlists — *widgets* and *page-widgets*."
  (is (member :html *widgets*))
  (is (member :html *page-widgets*)))

(test hw-compile-rejects-non-text
  ":html on an integer field signals, naming the field, the type and
the widget."
  (let ((text (hw-compile-error
                (list (hw-html-field :count :type :integer)))))
    (is (and (stringp text) (search ":html" text)
          (search "COUNT" text :test #'char-equal)
          (search "integer" text :test #'char-equal)))))

(test hw-compile-requires-column
  ":html without :column t signals: a rollup-style computed source
has no stored column to clean."
  (let ((text (hw-compile-error (list (hw-html-field :body :column nil)))))
    (is (and (stringp text) (search ":column t" text)))))

(test hw-compile-rejects-path
  ":html on a :path field signals."
  (let ((text (hw-compile-error
                (list (hw-html-field :body :extra '(:path t))))))
    (is (and (stringp text) (search ":path field" text)))))

(test hw-compile-rejects-target
  ":html on a :target (FK) field signals."
  (let ((text (hw-compile-error
                (list (hw-html-field :owner
                        :source '(:view :main :table :users :column :name
                                  :agg :first)
                        :extra '(:target :users
                                 :source-all (:view :users :table :users
                                              :column :name :agg :list)))))))
    (is (and (stringp text) (search ":target" text)))))

(test hw-compile-rejects-join-table
  ":html on a :join-table field signals. Probed on the fixture's own
M2M shape: the html-widget-test :examples :tags field, compiled with
the widget swapped for :html."
  (let* ((types (copy-tree (hw-fixture-types)))
         (fields (getf (getf types :examples) :fields))
         (tags (copy-list (getf fields :tags))))
    (setf (getf tags :ui) (list :widget :html))
    (setf (getf fields :tags) tags)
    (let ((text (handler-case
                    (progn (compile-model types) :compiled)
                  (error (e) (format nil "~a" e)))))
      (is (and (stringp text) (search ":join-table field" text))))))

(test hw-compile-rejects-foreign-source
  ":html must read its own column: a :source naming another column of
the type, another table's column of the same name, or the right column
with another aggregate, signals."
  (dolist (source (list '(:view :main :column :title :agg :first)
                        '(:view :main :table :others :column :body :agg :first)
                        '(:view :main :column :body :agg :list)))
    (let ((text (hw-compile-error
                  (list (hw-html-field :body :source source)
                        (hw-title-field))
                  :more-types (hw-other-type)
                  :tables '(:wt :users :others))))
      (is (and (stringp text) (search "must read its own column" text))
        "source: ~s -> ~s" source text))))

(test hw-compile-rejects-author-field
  "An :author-field cannot be an :html field."
  (let ((text (hw-compile-error
                (list (hw-html-field :by) (hw-title-field))
                :type-plist (list :author-field :by))))
    (is (and (stringp text) (search "cannot use widget" text)
             (search "HTML" text :test #'char-equal)))))

(test hw-compile-rejects-rollup
  ":html on a rollup field signals (the rollup has no column)."
  (signals error
    (compile-model
      (hw-model
        (list (hw-html-field :body) (hw-title-field))
        :more-types
        '(:wt-stats (:rollup t :grain :wt :type-roles ("hw-users")
                     :views (:main (:tables (:wt :wt)))
                     :fields ((:body (:type :text :ui (:widget :html)
                                      :source (:view :main :table :wt :column :body :agg :first))))))))))

(test hw-compile-page-overlay
  "A page field may declare :html over a stored :type :text content
column (the fixture's :welcome shape); over a non-text column it
signals. Page types themselves get no sanitizer: a page's writer is
the content type's."
  (let* ((content '(:pages (:table t :create :auto :update :auto :delete :auto
                           :category :system :type-roles ("hw-users")
                           :views (:main (:tables (:pages)))
                           :fields (:slug (:type :text :identity t :not-null t :unique t
                                             :ui (:widget :textbox)
                                             :source (:view :main :column :slug :agg :first)
                                             :column t)
                                    :intro (:type :text :ui (:widget :textarea)
                                            :source (:view :main :column :intro :agg :first)
                                            :column t)
                                    :count (:type :integer :ui (:widget :textbox)
                                            :source (:view :main :column :count :agg :first)
                                            :column t))
                           :list-form (:fields (:slug))
                           :add-form (:fields t) :update-form (:fields t)
                           :view-form (:fields t))))
         (page (lambda (field)
                 `(:p (:page t :hide-tab t :of :pages
                       :filter ((:pages :slug :eq "p"))
                       :type-roles ("public")
                       :view-form (:fields (,(first field)))
                        :fields ,field)))))
    (let* ((m (compile-model (hw-model
                               (list (hw-html-field :body))
                               :more-types (append content
                                            (funcall page '(:intro (:ui (:widget :html :hide-label t))))))))
           (overlay (getf m :p)))
      (is (eq :html (u:tree-get overlay :fields :intro :ui :widget)))
      (is (null (getf overlay :pre-create)))
      (is (null (getf overlay :pre-update))))
    (let ((text (hw-compile-error
                  (list (hw-html-field :body))
                  :more-types (append content
                               (funcall page '(:count (:ui (:widget :html))))))))
      (is (and (stringp text) (search ":type :text content column" text))))))

(in-suite html-sanitizer-suite)

(defparameter *hw-clean-cases*
  '(;; tags: lowercase, the grammar's set; unknown tags unwrap to children
    ("<P CLASS=\"lp-x other\">Hi <B>there</B></P>"
     "<p class=\"lp-x\">Hi <b>there</b></p>")
    ("<H1 CLASS=\"LP-UP\">Up</H1>" "<h1>Up</h1>")
    ("<unknown><b>kept</b></unknown>" "<b>kept</b>")
    ("<del>d</del><ins>i</ins><mark>m</mark>" "dim")
    ("text only" "text only")
    ("   " "   ")
    ;; dropped subtrees, text included
    ("<script>alert(1)</script>after" "after")
    ("<style>p{}</style>x" "x")
    ("<form><input value='a'><p>in form</p></form>out" "out")
    ("<svg><script>x</script></svg>ok" "ok")
    ("<template><b>t</b></template>after" "<b>t</b>after")
    ("<math><mi>x</mi></math>y" "xy")
    ("<iframe src=\"https://x\">f</iframe>z" "fz")
    ("<textarea><b>x</b></textarea>y" "y")
    ("<button><img src=\"/p/files/images/one.png\" alt=\"in button\"></button>z" "z")
    ("<!-- comment -->c" "c")
    ("<!DOCTYPE html><p>x</p>" "<p>x</p>")
    ("<?php echo 1; ?><b>after</b>" "<b>after</b>")
    ("<![CDATA[<b>raw</b>]]>" "&lt;b&gt;raw&lt;/b&gt;")
    ;; attributes: class (lp- tokens only), title, aria-label; nothing else
    ("<p id=\"x\" name=\"y\" style=\"color:red\" data-z=\"1\" onclick=\"x()\" tabindex=\"1\">a</p>"
     "<p>a</p>")
    ("<p title=\"T\" aria-label=\"L\">x</p>" "<p aria-label=\"L\" title=\"T\">x</p>")
    ("<div class=\"lp-a lp-a lp-b other\">dup</div>" "<div class=\"lp-a lp-b\">dup</div>")
    ("<div class=\"LP-a lp-\">x</div>" "<div>x</div>")
    ("<span aria-hidden=\"true\">h</span>" "<span>h</span>")
    ("<table><caption>C</caption><thead><tr><th scope=\"col\">H</th></tr></thead><tbody><tr><td colspan=\"2\">D</td></tr></tbody></table>"
     "<table><caption>C</caption><thead><tr><th>H</th></tr></thead><tbody><tr><td>D</td></tr></tbody></table>")
    ;; structure is closed, never repaired beyond what a parse implies
    ("<p>a<p>b<p>c" "<p>a<p>b<p>c</p></p></p>")
    ("<b>x" "<b>x</b>")
    ("<ul><li>1<li>2</ul>" "<ul><li>1<li>2</li></li></ul>")
    ("<hr><br><pre><code>(defun f () 1)</code></pre>"
     "<hr><br><pre><code>(defun f () 1)</code></pre>")
    ;; text: entities canonical, a stray < escaped
    ("a &amp; &lt; &gt; &quot; b < c" "a &amp; &lt; &gt; \" b &lt; c"))
  "Cases for sanitize-html-field: (source . canonical result).")

(defparameter *hw-href-cases*
  '(;; kept
    ("#/app?type=examples" "#/app?type=examples")
    ("#/app?" "#/app?")
    ("#/app" "#/app")
    ("https://example.com/a?b=1" "https://example.com/a?b=1")
    ("https://EXAMPLE.example:8080/Path?x=1#f" "https://EXAMPLE.example:8080/Path?x=1#f")
    ("https://example.com/" "https://example.com/")
    ("/p/posts/" "/p/posts/")
    ("/p/" "/p/")
    ("mailto:a@b.example" "mailto:a@b.example")
    ("TEL:+1-555-0100" "tel:+1-555-0100")
    ;; dropped: schemes, protocol-relative, credentials, traversal, controls
    ("javascript:alert(1)" nil)
    ("jAvAsCrIpT:alert(1)" nil)
    ("http://example.com" nil)
    ("//example.com" nil)
    ("https://user:pw@example.com/" nil)
    ("/p/../x" nil)
    ("#/app?type=examples&q=a b" nil)
    ("mailto:a@b@example" nil)
    ("tel:555-0100;ext=1" nil)
    ("#" nil)
    ("/p" nil)
    ("data:text/html,x" nil))
  "Anchor hrefs: (as written . href kept, nil when dropped).")

(test hw-sanitize-cases
  "Every case of *hw-clean-cases* sanitizes to exactly its canonical
form, and that form is a fixed point of the sanitizer."
  (loop for (source clean) in *hw-clean-cases*
    do (is (string= clean (sanitize-html-field source)) "case: ~s" source)
       (is (string= clean (sanitize-html-field clean))
         "not a fixed point: ~s" clean)))

(test hw-sanitize-hrefs
  "An anchor keeps only an href of the allowed shapes, as written (a
tel: one lowercased); every other href is dropped and the anchor
keeps its text."
  (loop for (href kept) in *hw-href-cases*
    do (let ((anchor (sanitize-html-field
                       (format nil "<a href=\"~a\">x</a>" href))))
         (is (string= (hw-anchor kept) anchor) "href: ~s" href))))

(test hw-sanitize-targeting-attributes
  "target, rel, download and every other anchor attribute but href,
class, title and aria-label are removed."
  (is (string= "<a href=\"https://example.com/x\">t</a>"
        (sanitize-html-field
          "<a href=\"https://example.com/x\" target=\"_blank\" rel=\"x\" download=\"d\" hreflang=\"en\">t</a>")))
  (is (string= "<a>no href</a>" (sanitize-html-field "<a>no href</a>"))))

(test hw-sanitize-image
  "An image keeps a /p/files/<type>/<path> source the public file
route serves as an image, its alt and bounded dimensions; one whose
source fails becomes its alt text, or nothing."
  (is (string= "<img alt=\"One\" src=\"/p/files/images/one.png\" width=\"100\">"
        (sanitize-html-field
          "<img src=\"/p/files/images/one.png\" alt=\"One\" width=\"100\" height=\"99999\" onerror=\"x\">")))
  (is (string= "remote"
        (sanitize-html-field "<img src=\"https://evil.example/x.png\" alt=\"remote\">")))
  (is (string= "trav"
        (sanitize-html-field "<img src=\"/p/files/images/../secret.png\" alt=\"trav\">")))
  (is (string= "no src" (sanitize-html-field "<img alt=\"no src\">")))
  (is (string= "" (sanitize-html-field "<img src=\"https://evil.example/x.png\">")))
  ;; the route decides the kind, by extension and case
  (is (string= "wrong kind"
        (sanitize-html-field "<img src=\"/p/files/images/clip.mp4\" alt=\"wrong kind\">")))
  (is (string= "upper"
        (sanitize-html-field "<img src=\"/p/files/images/one.PNG\" alt=\"upper\">")))
  (is (string= "query"
        (sanitize-html-field "<img src=\"/p/files/images/one.png?x=1\" alt=\"query\">")))
  (is (string= "data"
        (sanitize-html-field "<img src=\"data:image/png;base64,AAAA\" alt=\"data\">")))
  ;; a style and a srcset go; the source itself is a served image and stays
  (is (string= "<img alt=\"L\" src=\"/p/files/images/logo.png\">"
        (sanitize-html-field "<img src=\"/p/files/images/logo.png\" alt=\"L\" style=\"height:2em\" srcset=\"a 1x\">"))))

(test hw-sanitize-video
  "A video keeps an MP4 source the route serves, with controls,
playsinline and preload=metadata forced on and no autoplay, loop,
muted or poster; any other source — none, another kind — removes
the element whole."
  (is (string= "<video controls=\"\" playsinline=\"\" preload=\"metadata\" src=\"/p/files/images/clip.mp4\"></video>"
        (sanitize-html-field
          "<video src=\"/p/files/images/clip.mp4\" autoplay loop poster=\"/p/files/images/p.png\"><track kind=\"caps\"></video>")))
  (is (string= "<video controls=\"\" playsinline=\"\" preload=\"metadata\" src=\"/p/files/images/clip.mp4\" width=\"320\"></video>"
        (sanitize-html-field "<video src=\"/p/files/images/clip.mp4\" width=\"320\"></video>")))
  (is (string= "<video controls=\"\" playsinline=\"\" preload=\"metadata\" src=\"/p/files/images/clip.mp4\"></video>"
        (sanitize-html-field
          "<video src=\"/p/files/images/clip.mp4\" controls=\"\" playsinline preload=\"none\"></video>")))
  (is (string= "" (sanitize-html-field "<video src=\"/p/files/images/one.png\"></video>")))
  (is (string= "" (sanitize-html-field "<video src=\"/p/files/images/clip.webm\"></video>")))
  (is (string= "" (sanitize-html-field "<video>no src</video>"))))

(test hw-sanitize-fixed-point
  "The canonical form is a fixed point: sanitizing it again changes
nothing, on every case and on a fragment exercising the whole
grammar."
  (let* ((fragment (concatenate 'string
                    "<nav class=\"lp-nav\"><a href=\"#/app?type=examples\" title=\"T\">Examples</a></nav>"
                    "<section class=\"lp-hero\"><h1>Head &amp; tail</h1>"
                    "<p class=\"lp-lede\">A <em>lede</em> with &lt;marks&gt;.</p>"
                    "<img alt=\"pic\" src=\"/p/files/images/one.png\" width=\"10\">"
                    "<video controls=\"\" playsinline=\"\" preload=\"metadata\" src=\"/p/files/images/clip.mp4\"></video></section>"))
         (once (sanitize-html-field fragment)))
    (is (string= once fragment))
    (is (string= once (sanitize-html-field once)))))

(test hw-sanitize-nil-and-blank
  "nil and :null pass through (an absent value); a non-string signals;
a blank string is stored as written."
  (is (null (sanitize-html-field nil)))
  (is (eq :null (sanitize-html-field :null)))
  (is (string= "  " (sanitize-html-field "  ")))
  (dolist (value '(42 :some-keyword ("a" "b")))
    (let ((text (hw-err (sanitize-html-field value))))
      (is (and (stringp text) (search "must be a string" text))))))

(test hw-sanitize-length-cap
  "The source and the sanitized form share the 65,536-character cap:
one at the cap passes, one over signals with the limit named, and
nothing is truncated."
  (let ((at-cap (format nil "<p>~a</p>"
                  (make-string (- +html-field-max-length+ 7)
                    :initial-element #\a))))
    (is (= +html-field-max-length+ (length at-cap)))
    (is (string= at-cap (sanitize-html-field at-cap))))
  (let ((over (format nil "<p>~a</p>"
                (make-string (- +html-field-max-length+ 6)
                  :initial-element #\a))))
    (is (> (length over) +html-field-max-length+))
    (let ((text (hw-err (sanitize-html-field over))))
      (is (and (stringp text) (search "65,536" text))))))

(test hw-sanitize-depth-bound
  "Nesting is bounded at +html-field-max-depth+ levels of the walk —
the text inside that many elements is the last node allowed: a chain
one shorter than the bound passes and one at it signals, because
Plump nests an unclosed block inside its predecessor. The parser
closes what the source left open, so a chain's canonical form is the
chain with every element closed. The bound itself can be lowered."
  (let ((chain (lambda (n)
                 (concatenate 'string
                   (with-output-to-string (s)
                     (loop repeat n do (format s "<div>")))
                   "x")))
        (closes (lambda (n)
                  (with-output-to-string (s)
                    (loop repeat n do (format s "</div>")))))
        (fits (1- +html-field-max-depth+)))
    (is (string= (concatenate 'string (funcall chain fits)
                      (funcall closes fits))
          (sanitize-html-field (funcall chain fits))))
    (let ((text (hw-err
                  (sanitize-html-field
                    (funcall chain +html-field-max-depth+)))))
      (is (and (stringp text) (search "nested too deeply" text)))))
  (let ((+html-field-max-depth+ 5))
    (is (string= "<div><div><div><div>x</div></div></div></div>"
          (sanitize-html-field "<div><div><div><div>x</div></div></div></div>")))
    (let ((text (hw-err (sanitize-html-field "<div><div><div><div><div>x</div></div></div></div></div>"))))
      (is (and (stringp text) (search "nested too deeply" text))))
    ;; the walk bounds the depth of a node: five unclosed elements are
    ;; five levels, and a sixth is one too many
    (let ((text (hw-err
                  (sanitize-html-field "<div><div><div><div><div><div>"))))
      (is (and (stringp text) (search "nested too deeply" text))))))

(test hw-sanitize-work-bound
  "The walk is bounded in nodes too (+html-field-max-nodes+): past
the bound the value signals, it is never half-cleaned."
  (let ((+html-field-max-nodes+ 10))
    (let ((text (hw-err (sanitize-html-field "<p>a<br>b<br>c<br>d<br>e<br>f<br>g</p>"))))
      (is (and (stringp text) (search "too many nodes" text)))))
  (is (string= "<p>a<br>b</p>" (sanitize-html-field "<p>a<br>b</p>"))))

(test hw-sanitize-names-the-field
  "The error names the field and the type it was given."
  (let ((text (hw-err (sanitize-html-field 42 :type-key :pages :field-key :body))))
    (is (and (stringp text) (search "for BODY of PAGES" text :test #'char-equal)))))

(test hw-read-value-belt
  "html-field-read-value is the read belt: a stored value is reduced
again, nil / :null / blank come back as they are, and a value that
cannot be processed is omitted — nil, never a signal, never a
truncation."
  (is (null (html-field-read-value nil)))
  (is (eq :null (html-field-read-value :null)))
  (is (string= "  " (html-field-read-value "  ")))
  (is (string= "<b>x</b>" (html-field-read-value "<b onclick=\"x()\">x</b>")))
  (is (null (html-field-read-value (make-string (1+ +html-field-max-length+)
                                  :initial-element #\a))))
  (is (null (html-field-read-value
              (with-output-to-string (s)
                (loop repeat (1+ +html-field-max-depth+) do (format s "<div>"))
                (format s "x")))))
  (is (null (html-field-read-value 42))))

(test hw-clean-fields
  "clean-html-fields copies the record, passing each :html field's
value through the belt and leaving every other value — and a type
without an HTML field's record — the same object."
  (let* ((*compiled-model*
           (compile-model
             (hw-model (list (hw-html-field :body) (hw-title-field)))))
         (record (list :id "abc" :title "T"
                       :body "<b onclick=\"x()\">x</b>"))
         (clean (clean-html-fields :wt record)))
    (is (string= "<b>x</b>" (getf clean :body)))
    (is (string= "T" (getf clean :title)))
    (is (string= "abc" (getf clean :id)))
    ;; the original is untouched
    (is (string= "<b onclick=\"x()\">x</b>" (getf record :body)))
    (is (eq record (clean-html-fields :users record)))
    (is (null (clean-html-fields :wt nil)))))

(test hw-plain-text
  "html-field-plain-text is the fragment's text — no source tag, an
image its alt, block boundaries as spaces — and nil for a fragment
without text."
  (is (string= "Head A & B x" (html-field-plain-text "<h1>Head</h1><p>A &amp; B</p>x")))
  (is (string= "alt words" (html-field-plain-text "<p><img alt=\"alt\"> <span>words</span></p>")))
  (is (string= "a b" (html-field-plain-text "<ul><li>a<li>b</ul>")))
  (is (null (html-field-plain-text "<hr>")))
  (is (null (html-field-plain-text "")))
  (is (null (html-field-plain-text nil))))

(test hw-first-line
  "html-field-first-line is the first non-blank line of the text."
  (is (string= "Skip" (html-field-first-line "<p>  Skip  </p><h1>Head</h1>")))
  (is (string= "x" (html-field-first-line "<section><h2>x</h2></section><h1>Head</h1>")))
  (is (null (html-field-first-line "<p>   </p>"))))
(test hw-first-h1
  "html-field-first-h1 is the plain text of the first <h1>, wherever
it stands, or nil."
  (is (string= "Yes & more" (html-field-first-h1 "<section><h2>no</h2><h1>Yes &amp; more</h1><h1>second</h1></section>")))
  (is (null (html-field-first-h1 "<h2>only</h2><p>x</p>"))))

(test hw-first-image
  "html-field-first-image is the first <img> the file route serves as
an image, with its alt; a video poster or another kind does not
count."
  (is (equal '(:url "/p/files/images/one.png" :alt "x")
          (html-field-first-image "<p><img alt=\"x\" src=\"/p/files/images/one.png\"></p>")))
  (is (equal '(:url "/p/files/images/two.png" :alt nil)
          (html-field-first-image "<img src=\"/p/files/images/clip.mp4\"><img src=\"/p/files/images/two.png\">")))
  (is (null (html-field-first-image "<video src=\"/p/files/images/clip.mp4\"></video>"))))

(test hw-document
  "html-field-document wraps the fragment under <div class=\"html-body\">
and rewrites an app anchor to the root-relative form the public
documents link with; an external https anchor opens a new tab; media
paths stay; a blank or nil value renders nothing."
  (is (string= (concatenate 'string
                  "<div class=\"html-body\">"
                  "<a href=\"/#/app?type=examples\">E</a>"
                  "<a href=\"https://x.example/\" rel=\"noopener noreferrer\" target=\"_blank\">X</a>"
                  "<img alt=\"pic\" src=\"/p/files/images/one.png\">"
                  "</div>")
        (html-field-document
          "<a href=\"#/app?type=examples\">E</a><a href=\"https://x.example/\">X</a><img src=\"/p/files/images/one.png\" alt=\"pic\">")))
  (is (string= "" (html-field-document "")))
  (is (string= "" (html-field-document nil))))

(defmacro hw-err (&body body)
  "The text of the validation error BODY raises, or :no-error when it
raises none. A macro: the form is evaluated inside the handler."
  `(handler-case
       (progn ,@body :no-error)
     (validation-error (e) (format nil "~a" e))))

(defun hw-null-p (value)
  "T when VALUE is a stored SQL NULL as a query returns it — nil, or
the :null keyword the rbac driver hands back for one."
  (or (null value) (eq value :null)))
;; ---------------------------------------------------------------------------
;; The stylesheet slot through the write path (test-model)

;; ---------------------------------------------------------------------------

(in-suite html-styling-suite)

(defparameter *hw-css*
  (concatenate 'string
    "/* the landing page skin */" (string #\Newline)
    "body[data-dui-landing=\"true\"][data-dui-view=\"page\"] { padding: 0; }"
    (string #\Newline)
    "@media (max-width: 720px) { .dui-html .lp-hero { grid-template-columns: 1fr } }")
  "A stylesheet valid-stylesheet accepts: a comment, a rule over the
contract's body attributes, and a media block.")

(defun hw-styling-clear ()
  "Delete every :styling row (admin)."
  (loop for r in (getf (be-list :styling "admin" :limit 100) :records)
    do (ignore-errors (be-delete :styling (getf r :id) "admin"))))

(defmacro hw-with-styling (&body body)
  "Run BODY with :styling rows cleared before and after, so a leftover
row cannot break the next test's unique slot constraint."
  `(unwind-protect
       (progn (hw-styling-clear) ,@body)
     (hw-styling-clear)))

(defun hw-styling-value (id)
  "The stored :value of the :styling row ID, as be-rec reads it."
  (getf (getf (be-rec id "admin" :type-key :styling) :record) :value))

(defun hw-poison-styling (id value)
  "Write VALUE into the :styling row ID's value column with raw SQL —
around sanitize-styling-value, the way a restored snapshot would."
  (let* ((def (u:tree-get *compiled-model* :styling))
         (table (getf def :table-name))
         (value-col (u:tree-get def :fields :value :name-sql))
         (id-col (u:tree-get def :fields :id :name-sql)))
    (a:with-rbac (*rbac*)
      (a:rbac-query
        (list (format nil "update ~a set ~a = $1 where ~a = $2"
                table value-col id-col)
          value id)))))

(test hws-valid-stored-as-typed
  "A valid stylesheet is stored byte for byte: be-rec, styling-slot and
info-settings all return the author's text, through insert and
through update."
  (hw-with-styling
    (let ((id (be-insert :styling
                (list :name "stylesheet" :value *hw-css*) "admin")))
      (is-true (uuid-p id))
      (is (string= *hw-css* (hw-styling-value id)))
      (is (string= *hw-css* (styling-slot "stylesheet")))
      (is (string= *hw-css* (getf (info-settings "admin") :stylesheet)))
      (let ((next ".dui-html .lp-hero { display: grid }"))
        (is (eq id (be-update :styling id (list :value next) "admin")))
        (is (string= next (hw-styling-value id)))
        (is (string= next (styling-slot "stylesheet")))))))

(test hws-invalid-refused-whole
  "CSS outside the grammar fails the write with line, column and
reason; nothing is stored, and an update that fails leaves the stored
value exactly as it was."
  (hw-with-styling
    (let ((e (hw-err (be-insert :styling
                    (list :name "stylesheet" :value "a { position: fixed }")
                    "admin"))))
      (is (and (stringp e) (search "line 1, column 5" e)
            (search "position is not in the allowed set" e))))
    (is (null (getf (be-list :styling "admin") :records)))
    (let ((id (be-insert :styling
                (list :name "stylesheet" :value *hw-css*) "admin")))
      (let ((e (hw-err (be-update :styling id
                      (list :value "a { color: url(x.png) }") "admin"))))
        (is (and (stringp e) (search "url(" e))))
      (is (string= *hw-css* (hw-styling-value id))))))

(test hws-blank-and-clear
  "A blank stylesheet is a legal clear: stored as typed, read as no
stylesheet by styling-slot and absent from info-settings. So is an
explicit nil."
  (hw-with-styling
    (let ((id (be-insert :styling
                (list :name "stylesheet" :value "   ") "admin")))
      (is (string= "   " (hw-styling-value id)))
      (is (null (styling-slot "stylesheet")))
      (is-false (getf (info-settings "admin") :stylesheet))
      (is (eq id (be-update :styling id (list :value nil) "admin")))
      (is (null (styling-slot "stylesheet")))
      (is-false (getf (info-settings "admin") :stylesheet)))))

(test hws-rename-into-and-out-of-slot
  "A rename into the slot is a stylesheet write and a rename out of it
is one too: both validate what lands, and the slot's readers follow
the row."
  (hw-with-styling
    ;; into the slot, with valid CSS
    (let ((id (be-insert :styling
                (list :name "banner" :value "<b>x</b>") "admin")))
      (is (eq id (be-update :styling id
                  (list :name "stylesheet" :value *hw-css*) "admin")))
      (is (string= *hw-css* (styling-slot "stylesheet")))
      (is (null (styling-slot "banner"))))
    ;; into the slot with invalid CSS: refused, the row unchanged
    (let ((id (be-insert :styling
                (list :name "footer" :value "<em>f</em>") "admin")))
      (let ((e (hw-err (be-update :styling id
                      (list :name "stylesheet" :value "a { left: 0 }")
                      "admin"))))
        (is (and (stringp e) (search "left is not in the allowed set" e))))
      (is (equal "footer"
            (getf (getf (be-rec id "admin" :type-key :styling) :record)
              :name)))
      (is (string= "<em>f</em>" (hw-styling-value id))))
    ;; out of the slot: the new value is the banner's, sanitized as HTML
    (let ((id (be-insert :styling
                (list :name "stylesheet" :value *hw-css*) "admin")))
      (is (eq id (be-update :styling id
                                     (list :name "banner" :value "<em onclick=\"x()\">b</em>")
                   "admin")))
      (is (string= "<em>b</em>" (styling-slot "banner")))
      (is (null (styling-slot "stylesheet"))))))

(test hws-needs-styling-role
  "A user without the styling role cannot write the slot at all (the
type's create gate); a holder of the role — full CRUD on the type —
can."
  (hw-with-styling
    (th-make-user "hws-plain")
    (let ((e (hw-err (be-insert :styling
                    (list :name "stylesheet" :value *hw-css*)
                    "hws-plain"))))
      (is (and (stringp e) (search "create permission" e))))
    (th-make-user "hws-styler" :roles '("styling"))
    (is-true (uuid-p (be-insert :styling
                    (list :name "stylesheet" :value *hw-css*)
                    "hws-styler")))
    (is (string= *hw-css* (styling-slot "stylesheet")))))

(test hws-row-role-alone-cannot-publish
  "Row access is not the right to publish CSS. A user whose only grant
is a role carried by the rows — an overbroad row role — may update an
HTML slot's value, and is refused every write that touches the
stylesheet slot: a changed value, a clear, a rename away from it, a
rename into it, and a new row."
  (hw-with-styling
    (th-make-user "hws-row-holder" :roles '("hws-row"))
    (let ((sheet (be-insert :styling
                  (list :name "stylesheet" :value *hw-css*)
                  "admin" :roles '("hws-row")))
          (banner (be-insert :styling
                     (list :name "banner" :value "<b>b</b>")
                     "admin" :roles '("hws-row"))))
      ;; the HTML slot: the row's own update permission is enough
            (is (eq banner (be-update :styling banner
                       (list :value "<em onclick=\"x()\">moved</em>")
                       "hws-row-holder")))
      (is (string= "<em>moved</em>" (hw-styling-value banner)))
      ;; the stylesheet slot: create on the type is required as well
      (dolist (data (list (list :value "a { color: red }")
                          (list :value nil)
                          (list :name "banner" :value "<b>moved</b>")))
        (let ((e (hw-err (be-update :styling sheet data
                        "hws-row-holder"))))
          (is (and (stringp e) (search "create permission" e)
                  (search "styling" e :test #'char-equal))
            "data: ~s" data)))
      (let ((e (hw-err (be-insert :styling
                      (list :name "banner" :value "<b>no</b>")
                      "hws-row-holder"))))
        (is (and (stringp e) (search "create permission" e))))
      ;; and nothing moved
      (is (string= *hw-css* (hw-styling-value sheet)))
      (is (string= "<em>moved</em>" (styling-slot "banner"))))))

(test hws-read-belt
  "styling-slot revalidates what is stored: CSS written around the gate
that fails the grammar, or is over the cap, is omitted — never served
— and CSS written around the gate that passes is served."
  (hw-with-styling
    (let ((id (be-insert :styling
                (list :name "stylesheet" :value *hw-css*) "admin")))
      (hw-poison-styling id "a { position: fixed }")
      (is (null (styling-slot "stylesheet")))
      (is-false (getf (info-settings "admin") :stylesheet))
      (hw-poison-styling id
        (concatenate 'string "a { color: red }"
          (make-string +stylesheet-max-length+ :initial-element #\Space)))
      (is (null (styling-slot "stylesheet")))
      (let ((sound "a { color: red } /* written around the gate */"))
        (hw-poison-styling id sound)
        (is (string= sound (styling-slot "stylesheet")))))))

(test hws-html-slots-unchanged
  "The three HTML slots keep their grammar: the stylesheet slot is CSS
and nothing else moved — a value with a style attribute is sanitized
in the banner slot and untouched, as text, in the stylesheet slot."
  (hw-with-styling
    (let ((banner (be-insert :styling
                   '(:name "banner" :value "<b onclick=\"x()\">b</b>")
                   "admin"))
          (sheet (be-insert :styling
                    (list :name "stylesheet"
                      :value ".a { color: red !important }")
                    "admin")))
      ;; <b> is not in the chrome grammar: it unwraps to its text and
      ;; the handler is gone
      (is (string= "b" (hw-styling-value banner)))
      (is (string= ".a { color: red !important }"
            (hw-styling-value sheet)))
      (is (equal *styling-slots* '("banner" "footer" "heading"
                                   "stylesheet"))))))

;; ---------------------------------------------------------------------------
;; The widget end to end (html-widget-test)

;; ---------------------------------------------------------------------------

(in-suite html-widget-suite)

(defparameter *hw-origin* "http://html-widget.test")

(defparameter *hw-home-body*
  (concatenate 'string
    "<nav class=\"lp-nav\">"
    "<a href=\"#/app?type=examples\" title=\"Examples\">Examples</a>"
    " <a href=\"/p/examples/\">Public index</a></nav>"
    "<section class=\"lp-hero\">"
    "<h1>Notes from the widget test site</h1>"
    "<p class=\"lp-lede\">A <em>sanitized</em> lede with an &amp; an entity.</p>"
    "<img alt=\"The first image\" src=\"/p/files/images/hw-one.png\" width=\"120\">"
    "</section>")
  "The home page's source, already in canonical form.")

(defparameter *hw-welcome-source*
  "<H1 CLASS=\"lp-welcome\">Welcome &amp; stay awhile</H1><p>Plain <b>source</b>, projected as HTML.</p>"
  "The welcome page's plain text column, as typed: uppercase tags and
attributes out of order, so the projection's cleaning is visible.")

(defparameter *hw-welcome-clean*
  "<h1 class=\"lp-welcome\">Welcome &amp; stay awhile</h1><p>Plain <b>source</b>, projected as HTML.</p>")

(defparameter *hw-manual-notes*
  (concatenate 'string "## Using the site" (string #\Newline) (string #\Newline)
    "Read the **examples** first.")
  "The Markdown-only page's body.")

(defparameter *hw-detail-one*
  (concatenate 'string
    "<h2>Heading in the fragment</h2>"
    "<p>First detail with an <a href=\"https://data-ui.com/\">outbound</a>."
    "</p>"))

(defparameter *hw-detail-two*
  (concatenate 'string
    "<p>Second detail with an image.</p>"
    "<figure class=\"lp-figure\"><img alt=\"Second image\" src=\"/p/files/images/hw-two.png\">"
    "<figcaption>The second image</figcaption></figure>"))

(defun hw-image (logical-path &key (roles '("public")))
  "An :images row the way an upload would make it. Returns the row id."
  (let ((token (th-make-file :images logical-path
                 :data-string "fake image bytes")))
    (be-insert :images
      (list (path-field :images) logical-path :user "admin")
      "admin" :roles roles :file-token token)))

(defun hw-page (slug title &key body intro notes)
  "A :pages content row: the HTML source column BODY, the plain text
column INTRO and the Markdown NOTES as given."
  (be-insert :pages
    (append (list :slug slug :title title)
      (when body (list :body body))
      (when intro (list :intro intro))
      (when notes (list :notes notes)))
    "admin"))

(defun hw-example (title &key (summary "A summary.") detail tags)
  "A public :examples row. DETAIL and TAGS are omitted when nil."
  (be-insert :examples
    (append (list :title title :summary summary)
      (when detail (list :detail detail))
      (when tags (list :tags tags)))
    "admin" :roles '("public")))

(defun hw-seed ()
  "Seed the html-widget-test fixture: tags, three images (one private),
the three pages, three distinct examples, a footer and a stylesheet."
  (be-insert :tags '(:name "lisp") "admin" :roles '("public"))
  (be-insert :tags '(:name "web") "admin" :roles '("public"))
  (hw-image "/hw-one.png")
  (hw-image "/hw-two.png")
  (hw-image "/hw-private.png" :roles '("hw-editor"))
  (hw-page "home" "Home" :body *hw-home-body*)
  (hw-page "welcome" "Welcome" :intro *hw-welcome-source*)
  (hw-page "manual" "Manual" :notes *hw-manual-notes*)
  (hw-example "Landing page"
    :summary "A **markdown** summary."
    :detail *hw-detail-one* :tags '("lisp" "web"))
  (hw-example "Record body"
    :summary "Second summary."
    :detail *hw-detail-two* :tags '("web"))
  (hw-example "No detail" :summary "Third summary.")
  (be-insert :styling '(:name "footer" :value "<em>HW footer</em>")
    "admin")
  (be-insert :styling (list :name "stylesheet" :value *hw-css*)
    "admin")
  nil)

(defun hw-rec (type-key id)
  "The record ID of TYPE-KEY as be-rec returns it (the read belt's
copy)."
  (getf (be-rec id "admin" :type-key type-key) :record))

(defun hw-raw (type-key field-key id)
  "The stored bytes of FIELD-KEY on the row ID of TYPE-KEY, by raw SQL."
  (let* ((table (u:tree-get *compiled-model* type-key :table-name))
         (column (u:tree-get *compiled-model* type-key :fields field-key
                    :name-sql)))
    (a:with-rbac (*rbac*)
      (a:rbac-query
        (list (format nil "select ~a from ~a where id = $1" column table)
          id)
        :single))))

(defun hw-raw-set (type-key field-key id value)
  "Write VALUE into FIELD-KEY of the row ID of TYPE-KEY with raw SQL —
around the type's hooks."
  (let* ((table (u:tree-get *compiled-model* type-key :table-name))
         (column (u:tree-get *compiled-model* type-key :fields field-key
                    :name-sql)))
    (a:with-rbac (*rbac*)
      (a:rbac-query
        (list (format nil "update ~a set ~a = $1 where id = $2"
                table column)
          value id)))))

(defun hw-deep-string (&optional (n 120))
  "A fragment nested N divs deep: past the walk's bound."
  (concatenate 'string
    (with-output-to-string (s)
      (loop repeat n do (format s "<div>")))
    "x"))

(defun hw-count (needle haystack)
  "How many times NEEDLE occurs in HAYSTACK, non-overlapping."
  (loop with n = 0 and start = 0
    for at = (and haystack (search needle haystack :start2 start))
    while at
    do (incf n) (setf start (+ at (length needle)))
    finally (return n)))

(defun hw-article (html)
  "The <article> onward of a rendered document, or nil."
  (let ((at (search "<article" html)))
    (and at (subseq html at))))

(defun hw-ids (type-key)
  "Every row id of TYPE-KEY, as admin lists them."
  (mapcar (lambda (r) (getf r :id))
    (getf (be-list type-key "admin" :limit 200) :records)))

(defun hw-restore-pages ()
  "Put the three seeded pages back to the seed's stored bytes with raw
SQL — a test may have overwritten or poisoned one."
  (let ((home (be-id :pages '((:pages :slug :eq "home")) "admin"))
        (welcome (be-id :pages '((:pages :slug :eq "welcome")) "admin"))
        (manual (be-id :pages '((:pages :slug :eq "manual")) "admin")))
    (hw-raw-set :pages :body home *hw-home-body*)
    (hw-raw-set :pages :intro welcome *hw-welcome-source*)
    (hw-raw-set :pages :notes manual *hw-manual-notes*)))

(defmacro hw-with-cleanup (&body body)
  "Run BODY with the fixture's rows of the types the tests write
recorded first; afterwards delete every row the body added (children
before parents) and restore the seeded pages, so no test leaves a row
or a stored byte for the next one to read."
  (let ((before (gensym "BEFORE-")))
    `(let ((,before (list :drafts (hw-ids :drafts) :memos (hw-ids :memos)
                          :examples (hw-ids :examples)
                          :snippets (hw-ids :snippets))))
       (unwind-protect
           (progn ,@body)
         (dolist (type '(:drafts :memos :examples :snippets))
           (dolist (id (set-difference (hw-ids type) (getf ,before type)
                          :test #'string=))
             (ignore-errors (be-delete type id "admin"))))
         (hw-restore-pages)))))

(test hw-write-sanitizes
  "The engine's hook cleans an HTML value on insert and on update: the
stored bytes are the canonical form, and the reopened record shows
them."
  (hw-with-cleanup
    (let ((id (hw-example "Sanitized write"
                :detail "<P CLASS=\"lp-x\" onclick=\"x()\">Hi <script>bad()</script><B>there</B></P>")))
      (is (string= "<p class=\"lp-x\">Hi <b>there</b></p>"
            (hw-raw :examples :detail id)))
      (is (string= "<p class=\"lp-x\">Hi <b>there</b></p>"
            (getf (hw-rec :examples id) :detail)))
      (is (eq id (be-update :examples id
                  (list :detail "<b onclick=\"x()\">again</b>") "admin")))
      (is (string= "<b>again</b>" (hw-raw :examples :detail id))))))

(test hw-required-after-cleaning
  "validate-fields checks the hook's output — the sanitized value — on
insert and on update alike: a required HTML field whose source cleans
to nothing fails :required, the row is not inserted, and a refused
update leaves the stored value standing."
  (hw-with-cleanup
    ;; insert: :snippets' body is the HTML field and the identity
    (let ((e (hw-err (be-insert :snippets '(:body "<script>x</script>")
                    "admin"))))
      (is (and (stringp e) (search "required" e :test #'char-equal))))
    (is (null (getf (be-list :snippets "admin") :records)))
    (is-true (uuid-p (be-insert :snippets '(:body "<p>fine</p>") "admin")))
    ;; update: :drafts' required body, on the row its memo's write-through
    ;; made
    (let* ((memo (be-insert :memos
                    (list :name "hw-required" :draft "<p>seed</p>")
                    "admin"))
           (draft (getf (first (getf (be-list :drafts "admin") :records))
                        :id)))
      (is-true (and (uuid-p memo) (uuid-p draft)))
      (let ((e (hw-err (be-update :drafts draft
                      (list :body "<script>x</script>") "admin"))))
        (is (and (stringp e) (search "required" e :test #'char-equal))))
      (is (string= "<p>seed</p>" (hw-raw :drafts :body draft))))))

(test hw-clear
  "A cleared HTML field stores NULL; an empty string is stored as the
empty string."
  (hw-with-cleanup
    (let ((id (hw-example "Cleared" :detail "<p>x</p>")))
      (is (eq id (be-update :examples id (list :detail nil) "admin")))
      (is (hw-null-p (hw-raw :examples :detail id)))
      (is (eq id (be-update :examples id (list :detail "") "admin")))
      (is (string= "" (hw-raw :examples :detail id))))))

(test hw-write-through-cleans
  "A write-through into an HTML field binds the sanitized value — the
one write path that bypasses the type's hooks — and a value that
cannot be processed binds nothing: the stored value stands."
  (hw-with-cleanup
    (let* ((memo (be-insert :memos
                    (list :name "hw-write-through"
                      :draft "<p class=\"lp-wt\">w</p><script>x</script>")
                    "admin"))
           (row (first (getf (be-list :drafts "admin") :records))))
      (is-true (and (uuid-p memo) row (uuid-p (getf row :id))))
      (is (string= "<p class=\"lp-wt\">w</p>" (getf row :body)))
      (is (string= "<p class=\"lp-wt\">w</p>"
            (hw-raw :drafts :body (getf row :id))))
      (is (eq memo (be-update :memos memo
                  (list :draft
                    (make-string (1+ +html-field-max-length+)
                      :initial-element #\a))
                  "admin")))
      (is (string= "<p class=\"lp-wt\">w</p>"
            (hw-raw :drafts :body (getf row :id)))))))

(test hw-plain-source-overlay
  "A page overlay may project a plain text column as HTML. The
projection is cleaned on read; the column keeps its bytes, and a
write to the content type never follows the overlay's widget."
  (hw-with-cleanup
    (let* ((id (be-id :pages '((:pages :slug :eq "welcome")) "admin"))
           (row (getf (be-list :welcome "admin") :records)))
      (is (string= *hw-welcome-source* (hw-raw :pages :intro id)))
      (is (string= *hw-welcome-clean* (getf (first row) :intro)))
      (is (eq id (be-update :pages id (list :intro "<i>typed</i>") "admin")))
      (is (string= "<i>typed</i>" (hw-raw :pages :intro id))))))

(test hw-filter-binds-stored-text
  "A filter on an HTML field is compared with the stored text, as
sent: the canonical form matches and the author's original spelling
does not."
  (hw-with-cleanup
    (let ((id (hw-example "Filter bind"
                :detail "<P CLASS=\"lp-f\">folded</P>")))
      (is (string= "<p class=\"lp-f\">folded</p>"
            (hw-raw :examples :detail id)))
      (is (equal (list id)
            (mapcar (lambda (r) (getf r :id))
              (getf (be-list :examples "admin" :limit 50
                      :filters '((:examples :detail :eq
                                  "<p class=\"lp-f\">folded</p>"))
                      :search "Filter bind")
                :records))))
      (is (null (getf (be-list :examples "admin" :limit 50
                      :filters '((:examples :detail :eq
                                  "<P CLASS=\"lp-f\">folded</P>"))
                      :search "Filter bind")
                :records))))))

(test hw-poisoned-reads-omit
  "A stored value that cannot be processed is omitted on every read —
record, list, value, column, the public document — never truncated
and never a signal."
  (hw-with-cleanup
    (let ((big (hw-example "Oversized" :detail "<p>ok</p>"))
          (deep (hw-example "Too deep" :detail "<p>ok</p>"))
          (fine (hw-example "Readable" :detail "<p class=\"lp-r\">readable</p>")))
      (hw-raw-set :examples :detail big
        (make-string (1+ +html-field-max-length+) :initial-element #\x))
      (hw-raw-set :examples :detail deep (hw-deep-string))
      (is (null (getf (hw-rec :examples big) :detail)))
      (is (null (getf (hw-rec :examples deep) :detail)))
      (is (string= "<p class=\"lp-r\">readable</p>"
            (getf (hw-rec :examples fine) :detail)))
      (let ((rows (getf (be-list :examples "admin" :limit 100
                          :search "e") :records)))
        (is (null (getf (find big rows :key (lambda (r) (getf r :id))
                              :test #'equal)
                        :detail)))
        (is (string= "<p class=\"lp-r\">readable</p>"
              (getf (find fine rows :key (lambda (r) (getf r :id))
                    :test #'equal)
                :detail))))
      (is (null (be-val big :detail "admin" :type-key :examples)))
      (let ((values (getf (be-list-column :examples :detail "admin"
                          :limit 100 :search "e")
                    :values)))
        (is-true (member nil values :test #'eq))
        (is-true (member "<p class=\"lp-r\">readable</p>" values
                    :test #'string=)))
      (let ((html (render-record-document :examples big :origin *hw-origin*)))
        (is (stringp html))
        (is (null (search "<div class=\"html-body\"" html)))))
    ;; a page whose stored source is poisoned renders without it
    (let ((home (be-id :pages '((:pages :slug :eq "home")) "admin")))
      (hw-raw-set :pages :body home (hw-deep-string))
      (let ((html (render-page-document :home :origin *hw-origin*)))
        (is (stringp html))
        (is (null (search "<div class=\"html-body\"" html)))
        ;; and with its type label for a headline, as a page with no
        ;; fragment has
        (is (search "<article><h1>Home</h1></article>" html))))))

(test hw-update-keeps-stored-bytes
  "be-update rewrites every column of its row. An untouched HTML column
is rewritten with its stored bytes, so an oversized or malformed
neighbor neither is rewritten nor blocks an update of another field; a
changed one is cleaned; one that cannot be processed is refused."
  (hw-with-cleanup
    (let ((poisoned (hw-example "Poisoned" :detail "<p>p</p>"))
          (neighbour (hw-example "Neighbour"
                      :detail "<p class=\"lp-n\">neighbour</p>"))
          (oversized (make-string (1+ +html-field-max-length+)
                        :initial-element #\x))
          (malformed (hw-deep-string)))
      (hw-raw-set :examples :detail poisoned oversized)
      (hw-raw-set :examples :detail neighbour malformed)
      (is (eq poisoned (be-update :examples poisoned
                    (list :summary "changed") "admin")))
      (is (string= oversized (hw-raw :examples :detail poisoned)))
      (is (string= malformed (hw-raw :examples :detail neighbour)))
      (is (eq poisoned (be-update :examples poisoned
                    (list :detail "<b onclick=\"x()\">fixed</b>")
                    "admin")))
      (is (string= "<b>fixed</b>" (hw-raw :examples :detail poisoned)))
      (is (string= malformed (hw-raw :examples :detail neighbour)))
      (let ((e (hw-err (be-update :examples poisoned
                      (list :detail
                        (make-string (1+ +html-field-max-length+)
                          :initial-element #\y))
                      "admin"))))
        (is (and (stringp e) (search "65,536" e))))
      (is (string= "<b>fixed</b>" (hw-raw :examples :detail poisoned))))))

(test hw-update-addressed-by-html-filter
  "An update addressed by a filter on an HTML field resolves its row
from the stored text and is authorized on that row before any hook
runs: a user without access to the row is refused and the row is
untouched; admin's update lands."
  (hw-with-cleanup
    (let ((id (hw-example "By filter"
                :detail "<p class=\"lp-by\">addressed</p>")))
      (th-make-user "hw-outsider")
      (let ((e (hw-err (be-update :examples
                      '((:examples :detail :eq
                          "<p class=\"lp-by\">addressed</p>"))
                      (list :summary "no") "hw-outsider"))))
        (is (and (stringp e) (search "update permission" e))))
      (is (string= "A summary." (getf (hw-rec :examples id) :summary)))
      (is (string= id (be-update :examples
                     '((:examples :detail :eq
                         "<p class=\"lp-by\">addressed</p>"))
                     (list :summary "yes") "admin")))
      (is (string= "yes" (getf (hw-rec :examples id) :summary))))))

(test hw-identity-matches-canonical-html
  "be-insert's identity match reads the sanitized value: two different
sources with one canonical form are one row."
  (hw-with-cleanup
    (multiple-value-bind (id inserted)
        (be-insert :snippets '(:body "<P>a</P>") "admin")
      (is-true (uuid-p id))
      (is-true inserted)
      (is (string= "<p>a</p>" (hw-raw :snippets :body id)))
      (multiple-value-bind (again inserted-again)
          (be-insert :snippets '(:body "<p onclick=\"x()\">a</p>")
            "admin")
        (is (string= id again))
        (is-false inserted-again)))))

(test hw-row-writer-needs-no-styling-permission
  "Writing an HTML field needs no Styling permission: an editor with
only the content role writes one — through a write-through and through
the type's own update — and never sees the Styling tab."
  (hw-with-cleanup
    (th-make-user "hw-editor-1" :roles '("hw-editor"))
    (is-false (find :styling (be-types "hw-editor-1")
                :key (lambda (e) (getf e :name))))
    (be-insert :memos
      (list :name "hw-editor-memo" :draft "<P CLASS=\"lp-e\">typed</P>")
      "hw-editor-1")
    (let ((draft (getf (first (getf (be-list :drafts "hw-editor-1") :records))
                       :id)))
      (is-true (uuid-p draft))
      ;; the write-through bound the sanitized value
      (is (string= "<p class=\"lp-e\">typed</p>"
            (hw-raw :drafts :body draft)))
      ;; and so does the editor's own update, through the type's hooks
      (is (eq draft (be-update :drafts draft
                  (list :body "<P CLASS=\"lp-e\">edited</P>")
                  "hw-editor-1")))
      (is (string= "<p class=\"lp-e\">edited</p>"
            (hw-raw :drafts :body draft))))))

(test hw-media-authorization
  "Media in a fragment is a path, not a grant: the file route still
authorizes each request. A private image's path survives the save —
the sanitizer judges the path's shape, not the reader — and the
route then refuses it to a guest exactly as it refuses a missing
file, while a public one is served."
  (hw-with-cleanup
    (let ((id (hw-example "Private media"
                :detail "<p><img alt=\"private\" src=\"/p/files/images/hw-private.png\"></p>")))
      (is (string= "<p><img alt=\"private\" src=\"/p/files/images/hw-private.png\"></p>"
            (hw-raw :examples :detail id)))
      (multiple-value-bind (path reason)
          (authorized-file-path :images "/hw-private.png" "guest")
        (is (null path))
        (is (eq :forbidden reason)))
      (multiple-value-bind (path reason)
          (authorized-file-path :images "/hw-one.png" "guest")
        (is-true path)
        (is (null reason)))
      (multiple-value-bind (path reason)
          (authorized-file-path :images "/hw-missing.png" "guest")
        (is (null path))
        (is (eq :missing reason))))))

(test hwp-home-document
  "The body-only Home document on /p/ carries exactly one <h1> inside
its <article> — the fragment's own — with no type-label fallback
beside it; the site header keeps its own <h1 class=\"site\"> ahead of
<main>, so the whole document holds two; <title> opens on the
headline's text and the WebPage JSON-LD name equals it."
  (let* ((html (render-page-document :home :origin *hw-origin*))
         (article (hw-article html)))
    (is (stringp html))
    (is-true article)
    (is (= 1 (hw-count "<h1" article)))
    (is (search "<h1>Notes from the widget test site</h1>" article))
    (is (null (search "<h1>Home</h1>" article)))
    (let ((site (search "<h1 class=\"site\">" html))
          (main (search "<main" html)))
      (is-true (and site main (< site main))))
    (is (= 2 (hw-count "<h1" html)))
    (is (search "<title>Notes from the widget test site " html))
    (is (search "\"name\":\"Notes from the widget test site\"" html))
    (is (search "<meta property=\"og:title\" content=\"Notes from the widget test site" html))
    ;; the body is the sanitized fragment, app links root-relative
    (is (search "<div class=\"html-body\"><nav class=\"lp-nav\">"
          article))
    (is (search "<a href=\"/#/app?type=examples\" title=\"Examples\">Examples</a>"
          article))
    (is (search "<a href=\"/p/examples/\">Public index</a>" article))
    (is (search "<img alt=\"The first image\" src=\"/p/files/images/hw-one.png\" width=\"120\">"
          article))
    ;; no source tag survived, none was added
    (is (null (search "<script" article :test #'char-equal)))
    (is (= 1 (hw-count "<div class=\"html-body\"" html)))))

(test hwp-home-title-and-description
  "page-heading and page-description for the body-only page are the
fragment's: the first <h1>'s text, and the fragment's plain text —
every text node, an image its alt — with no source tag."
  (let ((rec (guest-page-record :home)))
    (is-true rec)
    (is (string= "Notes from the widget test site"
          (page-heading :home rec)))
    (is (string= (concatenate 'string
                    "Examples Public index "
                    "Notes from the widget test site "
                    "A sanitized lede with an & an entity. "
                    "The first image")
          (page-description :home rec)))
    (is (null (search "<" (page-description :home rec))))))

(test hwp-markdown-only-page-keeps-type-label
  "A Markdown-only page with no :heading widget still opens
<article><h1>Manual</h1> — the type label is its headline for the
body, the title and the JSON-LD name alike."
  (let* ((html (render-page-document :manual :origin *hw-origin*))
         (article (hw-article html)))
    (is (stringp html))
    (is (search "<article><h1>Manual</h1>" html))
    (is (search "<title>Manual " html))
    (is (search "\"name\":\"Manual\"" html))
    (is (null (search "<div class=\"html-body\"" html)))
    (is (search "<p>Read the <strong>examples</strong> first.</p>" article))))

(test hwp-plain-source-overlay-document
  "The overlay variant publishes its projected fragment with the same
rules: the fragment's <h1> is the headline and the body is the
cleaned projection of the plain column."
  (let* ((html (render-page-document :welcome :origin *hw-origin*))
         (article (hw-article html)))
    (is (stringp html))
    (is (= 1 (hw-count "<h1" article)))
    (is (search "<div class=\"html-body\"><h1 class=\"lp-welcome\">Welcome &amp; stay awhile</h1><p>Plain <b>source</b>, projected as HTML.</p></div>"
          article))
    (is (search "<title>Welcome &amp; stay awhile " html))
    (is (null (search "<h1>Welcome</h1>" article)))))

(test hwp-record-body-mixed-prose
  "A record's body renders its prose in View-form order — the Markdown
summary, then the HTML fragment under .html-body — and the HTML field
takes no scalar <dl> row."
  (let* ((id (be-id :examples
              '((:examples :title :eq "Landing page")) "admin"))
         (html (render-record-document :examples id
                 :origin *hw-origin*))
         (article (hw-article html)))
    (is (stringp html))
    (let ((md (search "<p>A <strong>markdown</strong> summary.</p>" article))
          (frag (search "<div class=\"html-body\"><h2>Heading in the fragment</h2>" article)))
      (is-true (and md frag (< md frag))))
    (is (search "<a href=\"https://data-ui.com/\" rel=\"noopener noreferrer\" target=\"_blank\">outbound</a>"
          article))
    (is (null (search "<dt>Detail</dt>" article)))
    (is (null (search "<dt>Summary</dt>" article)))))

(test hwp-markdown-only-record-unchanged
  "A record with no HTML field renders exactly as before: Markdown
prose, no fragment wrapper."
  (let* ((id (be-id :examples '((:examples :title :eq "No detail"))
                "admin"))
         (html (render-record-document :examples id
                 :origin *hw-origin*)))
    (is (stringp html))
    (is (search "<p>Third summary.</p>" html))
    (is (null (search "<div class=\"html-body\"" html)))))

(test hwp-prose-fallback-titles
  "Where HTML contributes to a title or description it is plain text:
no source tag survives, entities are decoded, and an image leaves its
alt. The Markdown field still comes first when it has a value."
  (hw-with-cleanup
    (let ((rec (guest-record :examples
                (be-id :examples '((:examples :title :eq "Record body"))
                  "admin"))))
      (is-true rec)
      (is (string= "Record body" (public-title :examples rec)))
      (is (string= "Second summary." (public-description :examples rec))))
    ;; no Markdown value: the HTML field is the description's source
    (let* ((id (hw-example "Prose fallback"
                :summary nil :detail *hw-detail-two*))
           (rec (guest-record :examples id)))
      (is (string= "Prose fallback" (public-title :examples rec)))
      (is (string= "Second detail with an image. Second image The second image"
            (public-description :examples rec)))
      (is (null (search "<" (public-description :examples rec)))))))

(test hwp-preview-image-from-html
  "preview-image falls back to the first image of the prose in prose
order — the Markdown images first, then an HTML fragment's — with its
alt; the figures come before either."
  (hw-with-cleanup
    (let* ((rec (guest-record :examples
                  (be-id :examples
                    '((:examples :title :eq "Record body")) "admin")))
           (image (preview-image :examples (getf rec :record))))
      (is (equal '(:url "/p/files/images/hw-two.png" :alt "Second image")
            image)))
    (let ((id (hw-example "Preview image"
                :detail "<p><img alt=\"pic\" src=\"/p/files/images/hw-one.png\"></p>")))
      (is (equal '(:url "/p/files/images/hw-one.png" :alt "pic")
            (preview-image :examples
              (getf (guest-record :examples id) :record)))))))

(test hwp-feed-uses-text
  "The feed's description is plain text; its content carries the
sanitized fragment inside CDATA; nothing unsanitized is emitted."
  (let ((xml (render-feed :examples :origin *hw-origin*)))
    (is (stringp xml))
    (is (search "<description>Second summary.</description>" xml))
    (is (search "<div class=\"html-body\"><h2>Heading in the fragment</h2>" xml))
    (is (null (search "onclick" xml)))))

(test hwp-page-feed-and-index-unchanged
  "Pages stay out of the record indexes and the feed, the private
drafts publish nothing, and guest-off publishes nothing at all."
  (is (null (public-type-p :home)))
  (is (null (public-type-p :drafts)))
  (is-true (public-type-p :examples))
  (let ((index (render-type-index :examples :origin *hw-origin*)))
    (is (null (search "hw-private" index)))
    (is (search "Landing page" index)))
  (let ((*top-level-settings*
          (list* :guest-allowed nil *top-level-settings*)))
    (is (null (render-page-document :home :origin *hw-origin*)))
    (is (null (render-record-document :examples
              (be-id :examples '((:examples :title :eq "Landing page"))
                "admin")
              :origin *hw-origin*)))
    (is (null (render-feed :examples :origin *hw-origin*)))))

(test hwp-site-chrome-unchanged
  "The stylesheet slot changes nothing in the public chrome: the footer
slot renders as before and the stylesheet is never in a public
document."
  (let ((html (render-page-document :home :origin *hw-origin*)))
    (is (search "<div class=\"slot\"><em>HW footer</em></div>" html))
    (is (null (search "data-dui-landing" html)))
    (is (null (search "dui-site-stylesheet" html)))))


;; ---------------------------------------------------------------------------
;; The REST edge as the guest walks it — the th-pt-call pattern of
;; tests/page-type-tests.lisp, with the guest's token
;; ---------------------------------------------------------------------------

;; An aborted request under hw-rest-call, with its status.
(define-condition hw-aborted (error)
  ((code :initarg :code :reader hw-aborted-code)
   (message :initarg :message :reader hw-aborted-message)))

(defun hw-with-stubs (stubs thunk)
  "Install symbol-function STUBS for the duration of THUNK, restoring
on every exit including a signal."
  (let ((saved nil))
    (unwind-protect
        (progn
          (dolist (binding stubs)
            (push (cons (first binding) (symbol-function (first binding)))
              saved)
            (setf (symbol-function (first binding)) (second binding)))
          (funcall thunk))
      (dolist (pair saved)
        (setf (symbol-function (car pair)) (cdr pair))))))

(defun hw-rest-call (fn &rest args &key tree render-json
                                    &allow-other-keys)
  "Call REST easy-handler FN with ARGS as the guest, under a
transport-only stub harness (the th-pt-call pattern): the token is the
guest's, the posted tree is TREE, an aborted request signals hw-aborted
with its status, and without RENDER-JSON render-output is the identity,
so the handler's result plist comes back — with it, the real JSON wire
output. Everything authorization-shaped runs for real."
  (let* ((handler-args (loop for (key val) on args by #'cddr
                         unless (member key '(:tree :render-json))
                         append (list key val)))
         (stubs (list
                  (list 'get-bearer-token (lambda () "hw-token-guest"))
                  (list 'get-access-token (lambda () "hw-token-guest"))
                  (list 'validate-access-token
                    (lambda (token) (declare (ignore token)) "guest"))
                  (list 'record-usage
                    (lambda (&rest rest) (declare (ignore rest)) nil))
                  (list 'parse-posted-json (lambda () tree))
                  (list 'abort-request
                    (lambda (error-code message &optional details)
                      (declare (ignore details))
                      (error 'hw-aborted :code error-code
                        :message message)))))
         (stubs (if render-json stubs
                  (append stubs
                    (list (list 'render-output (lambda (result) result)))))))
    (hw-with-stubs stubs
      (lambda ()
        ;; a bare request carrying no parameters, so every handler's
        ;; :init-form default applies
        (let ((h:*session* nil)
              (h:*acceptor* *http-server*))
          (declare (dynamic-extent h:*session* h:*acceptor*))
          (let ((h:*request*
                  (make-instance 'h:request
                    :headers-in (list (cons :x-forwarded-for
                                            "203.0.113.7"))
                    :method :get :uri "/api/test"
                    :server-protocol :http/1.1 :local-addr "127.0.0.1"
                    :local-port 8081 :remote-addr "127.0.0.1"
                    :remote-port 12345))
                (h:*reply* (make-instance 'h:reply)))
            (declare (dynamic-extent h:*request* h:*reply*))
            (apply fn handler-args)))))))

(defun hw-json-order (json &rest needles)
  "The offsets of NEEDLES in JSON, each after the one before it, or
nil when one is missing or out of order."
  (loop with at = 0
    for needle in needles
    for found = (search needle json :start2 at)
    unless found do (return nil)
    collect found
    do (setf at (1+ found))))

(test hwp-guest-wire-flow
  "The guest's walk through the REST edge: info carries the stylesheet
and the landing page, the Home page lists one record with its cleaned
fragment, the examples sort descending and a chip filter narrows them,
and a record's item is the read belt's copy."
  (let ((info (hw-rest-call #'rest-info)))
    (is (string= *hw-css* (getf info :stylesheet)))
    (is (search "home" (format nil "~a" (getf info :landing-page))
          :test #'char-equal)))
  (let ((home (hw-rest-call #'rest-list :type "home")))
    (is (= 1 (getf home :total)))
    (is (string= *hw-home-body*
          (getf (first (getf home :records)) :body))))
  ;; the wire's sort grammar is "field:direction"
  (let ((json (hw-rest-call #'rest-list :type "examples" :sort "title:desc"
                :render-json t)))
    (is-true (hw-json-order json
              "\"title\":\"Record body\"" "\"title\":\"No detail\""
              "\"title\":\"Landing page\"")
      json))
  (let ((json (hw-rest-call #'rest-list :type "examples"
                :filters
                "[[\"examples\",\"tags\",\"has-all\",[\"web\"]]]"
                :render-json t)))
    (is (and (search "\"title\":\"Record body\"" json)
          (search "\"title\":\"Landing page\"" json)
          (null (search "No detail" json)))
      json))
  (let* ((id (be-id :examples '((:examples :title :eq "Record body"))
              "admin"))
         (item (hw-rest-call #'rest-item :type "examples" :id id))
         (json (hw-rest-call #'rest-item :type "examples" :id id
                 :render-json t)))
    (is (string= *hw-detail-two* (getf (getf item :record) :detail)))
    (is (search "Second detail with an image." json))
    (is (null (search "html-body" json)))))
