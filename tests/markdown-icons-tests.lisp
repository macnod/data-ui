(in-package :data-ui)

;; Markdown inline icons tests (item "Fix inline icons"): the rule on
;; /p/ (lisp/public-pages.lisp, the Markdown inline icons section), the
;; ICON flag the walker threads, and the stylesheet. Two children of
;; markdown-icons-suite, run one at a time by run-markdown-icons-tests
;; (helpers.lisp): markdown-icons-parse is pure and needs no model;
;; markdown-icons-render runs on the seeded public-pages-test fixture
;; (pp-seed). The matrix is the same list of cases, by name, that
;; web/src/markdownInlineIcon.test.mjs runs against the app's parser,
;; so the two surfaces are held to one rule. pp-post, pp-http,
;; pp-media-article and pp-media-count live in
;; tests/public-pages-tests.lisp, loaded first.

(def-suite markdown-icons-suite
  :description "Markdown inline icons: the rule on /p/, the walker's
ICON flag, and the stylesheet")

(def-suite markdown-icons-parse
  :in markdown-icons-suite
  :description "Pure, with no model: what counts as whitespace, the
picture count, the pinned shapes, the matrix through markdown-html,
and the walkers the rule leaves alone")

(def-suite markdown-icons-render
  :in markdown-icons-suite
  :description "On the seeded public-pages-test fixture: the record
document, the feed, and live HTTP")

(in-suite markdown-icons-parse)

;; ---------------------------------------------------------------------------
;; Sources and helpers
;; ---------------------------------------------------------------------------

(defparameter *mdi-picture* "![alt](/p/files/images/a.png)"
  "One inline picture of a /p/files/ source.")

(defparameter *mdi-call-to-action*
  "[![Email icon](/p/files/images/email-icon-2.png) Let's talk about your application.](mailto:hi@example.com)"
  "The blog's contact call to action: the icon this item is for.")

(defparameter *mdi-pinned-cta*
  "<p><a href=\"mailto:hi@example.com\"><img src=\"/p/files/images/email-icon-2.png\" alt=\"Email icon\" class=\"md-icon\"> Let&#39;s talk about your application.</a></p>"
  "The first pinned shape: the call to action, its image an icon.")

(defparameter *mdi-picture-tag*
  "<img src=\"/p/files/images/a.png\" alt=\"alt\">"
  "A picture's <img>: today's, with no class.")

(defparameter *mdi-icon-tag*
  "<img src=\"/p/files/images/a.png\" alt=\"alt\" class=\"md-icon\">"
  "An icon's <img>: the same, with the class after the alt — after the
  title, when there is one.")

(defun mdi-image (&key (label (list "alt"))
                       (source "/p/files/images/a.png"))
  "One :image node as 3bmd builds it: the image wraps its link plist
one level deeper than :explicit-link does."
  (list :image
    (list :explicit-link :label label :source source :title nil)))

(defun mdi-img-tags (html)
  "Every <img …> tag of HTML, in document order."
  (re:all-matches-as-strings "<img\\b[^>]*>" html))

(defun mdi-icon-tag-p (tag)
  "T when TAG, an <img …> tag, carries the icon class."
  (u:ends-with tag " class=\"md-icon\">"))

(defun mdi-kind (name)
  "The kind a matrix row's name declares: the word before the colon."
  (cond
    ((u:starts-with name "Picture: ") :picture)
    ((u:starts-with name "Icon: ") :icon)
    ((u:starts-with name "Differs: ") :differs)
    (t nil)))

;; The matrix: (name kind source), the same cases, by name, as
;; web/src/markdownInlineIcon.test.mjs. :picture — no <img> carries
;; the class, today's rendering byte for byte; :icon — every <img>
;; carries it; :differs — the rows the two surfaces part on, where
;; /p/ reads an icon (a line ending with a carriage return alone
;; makes one paragraph of the body, and a thematic break directly
;; followed by the picture's line makes those two lines one paragraph
;; for 3bmd) and the app, where the picture is alone in its
;; paragraph, keeps it a picture.
(defparameter *mdi-matrix*
  (let* ((pic *mdi-picture*)
         (cta *mdi-call-to-action*)
         (cr (string #\Return))
         (crlf (format nil "~c~c" #\Return #\Newline))
         (tab (string #\Tab))
         (ff (string #\Page))
         (nbsp (string (code-char #xa0)))
         (vt (string (code-char #xb))))
    `(
      ;; 30 picture rows
      ("Picture: alone in a paragraph" :picture ,pic)
      ("Picture: alone in a paragraph, in a link" :picture
        "[![alt](/p/files/images/a.png)](mailto:hi@example.com)")
      ("Picture: alone in a paragraph, in emphasis" :picture
        "*![alt](/p/files/images/a.png)*")
      ("Picture: alone in a paragraph, in strong inside a link" :picture
        "[**![alt](/p/files/images/a.png)**](/p/about/)")
      ("Picture: alone in a paragraph, in emphasis inside strong inside a link"
        :picture "[***![alt](/p/files/images/a.png)***](/p/about/)")
      ("Picture: alone, spaces around it" :picture
        "   ![alt](/p/files/images/a.png)   ")
      ("Picture: with spaces inside its link" :picture
        "[ ![alt](/p/files/images/a.png) ](/p/about/)")
      ("Picture: a paragraph of its own between two paragraphs" :picture
        ,(format nil "Before.~%~%~a~%~%After." pic))
      ("Picture: blank lines of spaces and tabs around it" :picture
        ,(format nil "Before.~% ~a~%~a~%~a ~%After." tab pic tab))
      ("Picture: a CRLF body" :picture
        ,(format nil "Before.~a~a~a~a~aAfter." crlf crlf pic crlf crlf))
      ("Picture: alone, with a title" :picture
        "![alt](/p/files/images/a.png \"Email us\")")
      ("Picture: alone in a heading" :picture "# ![alt](/p/files/images/a.png)")
      ("Picture: alone in a heading in a block quote" :picture
        "> # ![alt](/p/files/images/a.png)")
      ("Picture: alone in a tight list item" :picture
        ,(format nil "- ~a~%- b" pic))
      ("Picture: alone in an ordered list item" :picture
        ,(format nil "1. ~a" pic))
      ("Picture: alone in a loose list item" :picture
        ,(format nil "- ~a~%~%- b" pic))
      ("Picture: alone in a block quote" :picture ,(format nil "> ~a" pic))
      ("Picture: alone in a table cell" :picture
        ,(format nil "| a | b |~%|---|---|~%| ~a | x |" pic))
      ("Picture: alone in a table head cell" :picture
        ,(format nil "| ~a |~%|---|~%| x |" pic))
      ("Picture: two pictures, each alone in its paragraph" :picture
        ,(format nil "![a](/p/files/images/a.png)~%~%![b](/p/files/images/b.png)"))
      ("Picture: the first paragraph of a loose list item" :picture
        ,(format nil "- ~a~%~%  text~%~%- b" pic))
      ("Picture: a link label with a line end after the picture" :picture
        ,(format nil "[~a~%](/p/about/)" pic))
      ("Picture: a reference-style picture, alone" :picture
        ,(format nil "![alt][r]~%~%[r]: /p/files/images/a.png"))
      ("Picture: a reference-style link, alone" :picture
        ,(format nil "[~a][r]~%~%[r]: /p/about/" pic))
      ("Picture: a space character reference after it" :picture
        ,(format nil "~a&#32;" pic))
      ("Picture: a tab character reference in hex after it" :picture
        ,(format nil "~a&#x9;" pic))
      ("Picture: a named Tab reference after it" :picture
        ,(format nil "~a&Tab;" pic))
      ("Picture: after a setext heading" :picture
        ,(format nil "Text~%---~%~a" pic))
      ("Picture: after a thematic break" :picture
        ,(format nil "Text~%~%---~%~%~a" pic))
      ("Picture: a form feed after it" :picture ,(format nil "~a~a" pic ff))
      ;; 36 icon rows
      ("Icon: the blog's call to action" :icon ,cta)
      ("Icon: the call to action across a soft line break" :icon
        ,(format nil "[![Email icon](/p/files/images/email-icon-2.png)~%Let's talk about your application.](mailto:hi@example.com)"))
      ("Icon: the call to action, text around the link" :icon
        "Hi [![Email icon](/p/files/images/email-icon-2.png) Let's talk](mailto:hi@example.com) bye")
      ("Icon: between words" :icon ,(format nil "Before ~a after" pic))
      ("Icon: at the start of a paragraph" :icon
        ,(format nil "~a Text" pic))
      ("Icon: at the end of a paragraph" :icon ,(format nil "Text ~a" pic))
      ("Icon: a line of its own in a paragraph with text" :icon
        ,(format nil "Line one~%~a~%Line three" pic))
      ("Icon: in a CRLF paragraph with text" :icon
        ,(format nil "Line one~a~a~aLine three" crlf pic crlf))
      ("Icon: after a hard line break" :icon
        ,(format nil "Line  ~%~a" pic))
      ("Icon: before a hard line break and text" :icon
        ,(format nil "~a  ~%Text" pic))
      ("Icon: in a heading with text" :icon
        ,(format nil "# ~a Heading" pic))
      ("Icon: in a tight list item with text" :icon
        ,(format nil "- Text ~a" pic))
      ("Icon: an image line then a text line in a tight list item" :icon
        ,(format nil "- ~a~%  text" pic))
      ("Icon: in a task list item" :icon ,(format nil "- [ ] ~a" pic))
      ("Icon: in a table cell with text" :icon
        ,(format nil "| a | b |~%|---|---|~%| y ~a | x |" pic))
      ("Icon: in a block quote with text" :icon
        ,(format nil "> Text ~a" pic))
      ("Icon: two pictures in one paragraph" :icon
        "![a](/p/files/images/a.png) ![b](/p/files/images/b.png)")
      ("Icon: two pictures in one link" :icon
        "[![a](/p/files/images/a.png) ![b](/p/files/images/b.png)](/p/about/)")
      ("Icon: two pictures with a hard line break between them" :icon
        ,(format nil "![a](/p/files/images/a.png)  ~%![b](/p/files/images/b.png)"))
      ("Icon: in emphasis with text" :icon ,(format nil "*Text ~a*" pic))
      ("Icon: in a link, text around the picture inside it" :icon
        ,(format nil "[x ~a y](/p/about/)" pic))
      ("Icon: a link label with a hard line break after the picture" :icon
        ,(format nil "[~a  ~%text](/p/about/)" pic))
      ("Icon: beside a link" :icon ,(format nil "~a [site](/p/about/)" pic))
      ("Icon: beside inline code" :icon ,(format nil "~a `x`" pic))
      ("Icon: beside an email autolink" :icon
        ,(format nil "~a <hi@example.com>" pic))
      ("Icon: beside a bare address" :icon
        ,(format nil "~a hi@example.com" pic))
      ("Icon: under strikethrough, alone" :icon ,(format nil "~~~~~a~~~~" pic))
      ("Icon: a non-breaking space after it" :icon
        ,(format nil "~a~a" pic nbsp))
      ("Icon: a non-breaking-space reference after it" :icon
        ,(format nil "~a&nbsp;" pic))
      ("Icon: an entity after it" :icon ,(format nil "~a&amp;" pic))
      ("Icon: raw HTML after it" :icon ,(format nil "~a <b>x</b>" pic))
      ("Icon: an unresolved reference link's label" :icon
        ,(format nil "[x ~a][nope]" pic))
      ("Icon: an unresolved reference link around an alone picture" :icon
        ,(format nil "[~a][nope]" pic))
      ("Icon: a reference-style picture, with text" :icon
        ,(format nil "Text ![alt][r]~%~%[r]: /p/files/images/a.png"))
      ("Icon: beside a picture the route drops" :icon
        "![a](https://example.com/x.png) ![b](/p/files/images/b.png)")
      ("Icon: a vertical tab after it" :icon ,(format nil "~a~a" pic vt))
      ;; the two rows the surfaces differ on
      ("Differs: a body whose lines end with a carriage return alone"
        :differs ,(format nil "Before.~a~a~a~a~aAfter." cr cr pic cr cr))
      ("Differs: a thematic break directly followed by the picture's line"
        :differs ,(format nil "Text~%~%---~%~a" pic)))))

;; ---------------------------------------------------------------------------
;; What counts as whitespace, and what is company
;; ---------------------------------------------------------------------------

(test mdi-inline-space-p
  ;; nil; the empty string; each of the five characters, and runs
  (is-true (md-inline-space-p nil))
  (dolist (string (list "" " " (string #\Tab) (string #\Newline)
                    (string #\Return) (string #\Page)
                    (format nil " ~a~a ~a~a" #\Tab #\Newline #\Page
                      #\Return)))
    (is-true (md-inline-space-p string) "~s" string))
  ;; a character reference for one of the five: decimal or hex, leading
  ;; zeros allowed, and the two named ones
  (dolist (entity (list "&#32;" "&#9;" "&#10;" "&#12;" "&#13;"
                    "&#x9;" "&#X9;" "&#xA;" "&#xC;" "&#xD;" "&#x20;"
                    "&#032;" "&#x09;" "&#00013;" "&Tab;" "&NewLine;"))
    (is-true (md-inline-space-p (list :entity entity)) "~a" entity))
  ;; anything else is company: a non-breaking space and every other
  ;; character, the other entities, and any other node
  (dolist (node (list (string (code-char #xa0)) (string (code-char #xb))
                  "a" " a " (list :entity "&nbsp;")
                  (list :entity "&amp;") (list :entity "&#160;")
                  (list :entity "&#xA0;") (list :entity "&#11;")
                  (list :entity "&#32") (list :entity "&bogus;")
                  (list :entity "") (list :code " ")
                  (list :line-break) (list :emph " ") :plain t))
    (is-false (md-inline-space-p node) "~s" node)))

(test mdi-picture-content
  ;; whitespace counts 0, an image 1, two images 2, company nil
  (is (eql 0 (md-picture-content nil nil)))
  (is (eql 0 (md-picture-content (list "" " " (list :entity "&#32;")) nil)))
  (is (eql 1 (md-picture-content (list (mdi-image)) nil)))
  (is (eql 2 (md-picture-content
               (list (mdi-image) " " (mdi-image)) nil)))
  (is (null (md-picture-content (list (mdi-image) "x") nil)))
  ;; an image inside emphasis, inside a link: still counted
  (is (eql 1 (md-picture-content
               (list (list :emph (mdi-image) " ")) nil)))
  (is (eql 2 (md-picture-content
               (list (list :explicit-link :label (list (mdi-image)
                                            (mdi-image))
                           :source "/p/about/" :title nil))
                 nil)))
  ;; a container with no image at all: the flag is T and there is
  ;; nothing to mark
  (is-true (md-inline-icon-p (list "just words") nil))
  (is-false (md-inline-icon-p (list (mdi-image)) nil)))

(test mdi-single-picture-p
  (let ((refs (list (list "r" "/p/about/" nil)
                    (list "alt" "/p/about/" nil))))
    ;; the picture shapes: one image and nothing else that shows
    (dolist (nodes
              (list
                (list (mdi-image))
                ;; whitespace around one: each of the five characters,
                ;; the empty string, and nil
                (list "" " " (mdi-image) (string #\Tab) "")
                (list (string #\Newline) (mdi-image) (string #\Return))
                (list (string #\Page) (mdi-image))
                (list nil (mdi-image) nil)
                ;; a character reference for one of the five
                (list (mdi-image) (list :entity "&#32;"))
                (list (list :entity "&Tab;") (mdi-image)
                  (list :entity "&#x9;"))
                (list (mdi-image) (list :entity "&#12;")
                  (list :entity "&NewLine;"))
                ;; a link, emphasis, and strong, and the three nested
                (list (list :emph (mdi-image)))
                (list (list :strong " " (mdi-image)))
                (list (list :explicit-link :label (list (mdi-image))
                             :source "/p/about/" :title nil))
                (list (list :explicit-link
                             :label (list (list :emph (list :strong
                                                (mdi-image))))
                             :source "https://y.example" :title "T"))
                ;; a reference link that resolves is looked through
                (list (list :reference-link :label (list (mdi-image))
                             :definition (list "r")))
                ;; a collapsed one resolves by its own label
                (list (list :reference-link :label (list (mdi-image))
                             :definition nil))))
      (is-true (md-single-picture-p nodes refs) "~s" nodes)
      (is-false (md-inline-icon-p nodes refs) "~s" nodes))
    ;; the company shapes
    (dolist (nodes
              (list
                ;; a second image
                (list (mdi-image) (mdi-image))
                (list (mdi-image) " " (mdi-image))
                (list (list :explicit-link :label (list (mdi-image)
                                             (mdi-image))
                             :source "/p/about/" :title nil))
                ;; text with any other character
                (list (mdi-image) "x")
                (list "x" (mdi-image))
                (list (mdi-image) (string (code-char #xa0)))
                (list (mdi-image) (string (code-char #xb)))
                (list (mdi-image) (list :entity "&nbsp;"))
                (list (mdi-image) (list :entity "&amp;"))
                ;; nodes that are not looked through
                (list (mdi-image) (list :line-break))
                (list (mdi-image) (list :code "x"))
                (list (mdi-image) (list :raw-html "<b>"))
                (list (mdi-image) (list :mailto "mailto:hi@example.com"))
                (list (mdi-image) (list :link "https://x.example"))
                (list (mdi-image) (list :reference-link :label (list "x")
                                         :definition (list "nope")))
                ;; the keyword of a :PLAIN form is company
                (list :plain (mdi-image))
                ;; no image at all
                nil
                (list " ")
                (list (list :emph "x"))))
      (is-false (md-single-picture-p nodes refs) "~s" nodes)
      (is-true (md-inline-icon-p nodes refs) "~s" nodes))
    ;; an unresolved reference link is company: it prints its brackets
    (is-false (md-single-picture-p
                (list (list :reference-link :label (list (mdi-image))
                             :definition (list "nope")))
                refs))
    (is-false (md-single-picture-p
                (list (list :reference-link :label (list "x" (mdi-image))
                             :definition (list "nope")))
                refs))))

(test mdi-cell-plain-form
  ;; The fact the table cell's call site rests on: a cell is
  ;; (TD (:PLAIN …) align), and its walk reads the :PLAIN form as a
  ;; list, where the keyword counts as company — so the cell decides
  ;; on the form's children, as the walker's own :plain case would.
  (let ((plain (list :plain (mdi-image))))
    (is-false (md-single-picture-p plain nil))
    (is-true (md-single-picture-p (cdr plain) nil)))
  (let ((plain (list :plain "x" (mdi-image))))
    (is-true (md-inline-icon-p (cdr plain) nil))))

;; ---------------------------------------------------------------------------
;; The walker: md-image-html, the pinned shapes, the flag's paths
;; ---------------------------------------------------------------------------

(test mdi-image-html
  (let ((rest (list :label (list "alt") :source "/p/files/images/a.png"
                :title nil))
        (titled (list :label (list "alt") :source "/p/files/images/a.png"
                      :title "Email us"))
        (external (list :label (list "alt")
                        :source "https://example.com/x.png"
                        :title nil)))
    ;; with no flag: exactly the image before the icons
    (is (equal *mdi-picture-tag* (md-image-html rest nil)))
    (is (equal "<img src=\"/p/files/images/a.png\" alt=\"alt\" title=\"Email us\">"
            (md-image-html titled nil)))
    ;; the flag adds the class after the title
    (is (equal *mdi-icon-tag* (md-image-html rest nil :icon t)))
    (is (equal "<img src=\"/p/files/images/a.png\" alt=\"alt\" title=\"Email us\" class=\"md-icon\">"
            (md-image-html titled nil :icon t)))
    ;; a dropped source is the alt text, flag or not
    (is (equal "alt" (md-image-html external nil :icon t)))))

(test mdi-html-pinned-shapes
  ;; the call to action is an icon: the first pinned shape
  (is (equal *mdi-pinned-cta* (markdown-html *mdi-call-to-action*)))
  ;; alone, with a title, and alone in a link: pictures, today's
  (is (equal "<p><img src=\"/p/files/images/a.png\" alt=\"alt\"></p>"
          (markdown-html *mdi-picture*)))
  (is (equal "<p><img src=\"/p/files/images/a.png\" alt=\"alt\" title=\"Email us\"></p>"
          (markdown-html "![alt](/p/files/images/a.png \"Email us\")")))
  (is (equal "<p><a href=\"mailto:hi@example.com\"><img src=\"/p/files/images/a.png\" alt=\"alt\"></a></p>"
          (markdown-html "[![alt](/p/files/images/a.png)](mailto:hi@example.com)")))
  ;; in a heading with text: an icon — the fifth pinned shape
  (is (equal "<h1><img src=\"/p/files/images/a.png\" alt=\"alt\" class=\"md-icon\"> Heading</h1>"
          (markdown-html "# ![alt](/p/files/images/a.png) Heading"))))

(test mdi-html-table-rows
  ;; the matrix's three table rows: a cell decides on its plain's
  ;; children, so an alone picture in a cell, a head cell included,
  ;; stays a picture
  (is (equal "<div class=\"table-scroll\"><table><thead><tr><th>a</th><th>b</th></tr></thead><tbody><tr><td><img src=\"/p/files/images/a.png\" alt=\"alt\"></td><td>x</td></tr></tbody></table></div>"
          (markdown-html (format nil "| a | b |~%|---|---|~%| ~a | x |"
                            *mdi-picture*))))
  (is (equal "<div class=\"table-scroll\"><table><thead><tr><th><img src=\"/p/files/images/a.png\" alt=\"alt\"></th></tr></thead><tbody><tr><td>x</td></tr></tbody></table></div>"
          (markdown-html (format nil "| ~a |~%|---|~%| x |" *mdi-picture*))))
  (is (equal "<div class=\"table-scroll\"><table><thead><tr><th>a</th><th>b</th></tr></thead><tbody><tr><td>y <img src=\"/p/files/images/a.png\" alt=\"alt\" class=\"md-icon\"></td><td>x</td></tr></tbody></table></div>"
          (markdown-html (format nil "| a | b |~%|---|---|~%| y ~a | x |"
                            *mdi-picture*)))))

(test mdi-html-flag-reaches-the-image
  ;; From a container that decided "icon", every path down to an
  ;; image carries the flag; a picture keeps today's tag on them all.
  (let ((pic *mdi-picture*)
        (icon *mdi-icon-tag*)
        (picture *mdi-picture-tag*))
    (dolist (pair
              (list
                ;; a dropped source: the label as text, the flag kept
                (cons (format nil "[x ~a](javascript:alert(1))" pic)
                  (format nil "<p>x ~a</p>" icon))
                ;; emphasis and strong
                (cons (format nil "*~a Text*" pic)
                  (format nil "<p><em>~a Text</em></p>" icon))
                (cons (format nil "**~a** x" pic)
                  (format nil "<p><strong>~a</strong> x</p>" icon))
                ;; a live link, with and without a title
                (cons (format nil "[**~a** x](/p/about/ \"T\")" pic)
                  (format nil "<p><a href=\"/p/about/\" title=\"T\"><strong>~a</strong> x</a></p>"
                    icon))
                (cons (format nil "[x ~a][r]~%~%[r]: https://y.example \"T\"" pic)
                  (format nil "<a href=\"https://y.example\" title=\"T\" target=\"_blank\" rel=\"noopener noreferrer\">x ~a</a>"
                    icon))
                ;; an unresolved reference: its brackets are printed,
                ;; and the flag is kept
                (cons (format nil "[~a][nope]" pic)
                  (format nil "<p>[~a]</p>" icon))
                (cons (format nil "[x ~a][nope]" pic)
                  (format nil "<p>[x ~a]</p>" icon))
                ;; the other containers
                (cons (format nil "## ~a Heading" pic)
                  (format nil "<h2>~a Heading</h2>" icon))
                (cons (format nil "> - ~a Text" pic)
                  (format nil "<blockquote><ul><li>~a Text</li></ul></blockquote>"
                    icon))
                (cons (format nil "| a |~%|---|~%| x ~a |" pic)
                  (format nil "<td>x ~a</td>" icon))
                (cons (format nil "| ~a x |~%|---|~%| y |" pic)
                  (format nil "<th>~a x</th>" icon))
                ;; a hard line break, and strikethrough (text to 3bmd)
                (cons (format nil "~a  ~%Text" pic)
                  (format nil "<p>~a<br/>Text</p>" icon))
                (cons (format nil "~~~~~a~~~~" pic)
                  (format nil "<p>~~~~~a~~~~</p>" icon))
                ;; the class follows a title
                (cons "![alt](/p/files/images/a.png \"Email us\") Text"
                  "<p><img src=\"/p/files/images/a.png\" alt=\"alt\" title=\"Email us\" class=\"md-icon\"> Text</p>")
                ;; a picture keeps today's tag on every path
                (cons (format nil "[~a](/p/about/ \"T\")" pic)
                  (format nil "<p><a href=\"/p/about/\" title=\"T\">~a</a></p>"
                    picture))
                (cons (format nil "[~a][r]~%~%[r]: /p/about/" pic)
                  (format nil "<a href=\"/p/about/\">~a</a>" picture))
                (cons (format nil "> - ~a" pic)
                  (format nil "<blockquote><ul><li>~a</li></ul></blockquote>"
                    picture))
                (cons (format nil "| a |~%|---|~%| ~a |" pic)
                  (format nil "<td>~a</td>" picture))))
      (let ((html (markdown-html (car pair))))
        (is-true (search (cdr pair) html) "~a: ~a" (car pair) html)))))

;; ---------------------------------------------------------------------------
;; The matrix, and the stylesheet
;; ---------------------------------------------------------------------------

(test mdi-matrix-shape
  ;; 68 rows — 30 picture, 36 icon, 2 differ — and no name twice
  (let ((kinds (mapcar #'second *mdi-matrix*))
        (names (mapcar #'first *mdi-matrix*)))
    (is (= 68 (length *mdi-matrix*)))
    (is (= 30 (count :picture kinds)))
    (is (= 36 (count :icon kinds)))
    (is (= 2 (count :differs kinds)))
    (is (= 68 (length (remove-duplicates names :test #'string=))))
    ;; each row's kind is the one its name declares
    (dolist (row *mdi-matrix*)
      (is (eq (second row) (mdi-kind (first row))) "~a" (first row)))
    ;; every row prints at least one <img>, so no "none carries the
    ;; class" holds without an image, but in the two the plan names: 3bmd
    ;; prints no <img> for a reference-style picture (the walker prints
    ;; its alt), so there the /p/ assertion holds without one, and the
    ;; app's is the real one
    (is (equal '("Picture: a reference-style picture, alone"
                 "Icon: a reference-style picture, with text")
            (mapcar #'first
              (remove-if-not
                (lambda (row)
                  (null (mdi-img-tags (markdown-html (third row)))))
                *mdi-matrix*))))))

(test mdi-matrix
  (dolist (row *mdi-matrix*)
    (destructuring-bind (name kind source) row
      (let* ((html (markdown-html source))
             (tags (mdi-img-tags html))
             (tagged (count-if #'mdi-icon-tag-p tags)))
        (ecase kind
          ;; a picture: no class on any image
          (:picture
            (is (= 0 tagged) "~a: ~a" name html))
          ;; an icon: every <img> carries the class. 3bmd prints no
          ;; <img> for a reference-style picture, so in that one row
          ;; the assertion holds without an image.
          (:icon
            (is (= tagged (length tags)) "~a: ~a" name html))
          ;; the rows the surfaces part on: on /p/ the picture is an
          ;; icon, on both of them
          (:differs
            (is (= 1 (length tags)) "~a: ~a" name html)
            (is (= 1 tagged) "~a: ~a" name html)))))))

(test mdi-stylesheet
  (is (search "img.md-icon{width:1.5em;height:1.5em;object-fit:contain;vertical-align:middle}"
            +public-style+))
  ;; the rule follows the one it narrows
  (let ((img (search "img{max-width:100%;height:auto}" +public-style+))
        (icon (search "img.md-icon{" +public-style+)))
    (is-true (and img icon (< img icon)))))

;; ---------------------------------------------------------------------------
;; The walkers the rule leaves alone
;; ---------------------------------------------------------------------------

(test mdi-plain-and-preview
  ;; the plain-text walkers print an image's alt; no class reaches them
  (is (equal "Email icon Let's talk about your application."
          (plain-markdown-text *mdi-call-to-action*)))
  (is (equal "The home page"
          (plain-markdown-text "![The home page](/p/files/images/home-demo.png)")))
  ;; the preview image is still the first image in document order, an
  ;; icon included
  (is (equal "/p/files/images/email-icon-2.png"
          (md-first-image-url (markdown-doc *mdi-call-to-action*)))))

;; ---------------------------------------------------------------------------
;; On the public-pages-test fixture
;; ---------------------------------------------------------------------------

(in-suite markdown-icons-render)

(defparameter *mdi-post-title* "Icon post"
  "The title of the post whose body is the call to action.")

(defun mdi-feed-item (xml title)
  "The <item> of the feed entry titled TITLE, or nil when the feed
  has none."
  (let ((start (search (format nil "<title>~a</title>" title) xml)))
    (and start
      (subseq xml start (search "</item>" xml :start2 start)))))

(test mdi-record-page
  (let ((id (pp-post *mdi-post-title* :roles '("public")
              :body *mdi-call-to-action*)))
    (unwind-protect
        (let* ((page (render-record-document :posts id
                       :origin *pp-origin*))
               (article (pp-media-article page)))
          ;; the call to action, inside the <article>: the first
          ;; pinned shape
          (is-true (search *mdi-pinned-cta* article) article)
          ;; the class is on the image once on the page; the
          ;; stylesheet, which sizes it, is the page's other mention
          (is (= 1 (pp-media-count "class=\"md-icon\"" page)))
          (is (search "img.md-icon{width:1.5em;height:1.5em;object-fit:contain;vertical-align:middle}"
                    page))
          ;; the description is the plain text — the alt and the
          ;; words — with the attribute's escaping of the apostrophe
          (is (search "<meta name=\"description\" content=\"Email icon Let&#39;s talk about your application.\">"
                    page)))
      (be-delete :posts id "admin"))))

(test mdi-record-page-picture
  (let ((id (pp-post "Picture post" :roles '("public")
              :body "![The home page](/p/files/images/home-demo.png)")))
    (unwind-protect
        (let ((page (render-record-document :posts id
                       :origin *pp-origin*)))
          ;; alone in its paragraph: today's rendering, no class
          (is-true (search "<p><img src=\"/p/files/images/home-demo.png\" alt=\"The home page\"></p>"
                       (pp-media-article page)))
          (is (null (search "class=\"md-icon\"" page))))
      (be-delete :posts id "admin"))))

(test mdi-feed
  (let ((id (pp-post *mdi-post-title* :roles '("public")
              :body *mdi-call-to-action*)))
    (unwind-protect
        (let ((item (mdi-feed-item
                      (render-feed :posts :origin *pp-origin*)
                      *mdi-post-title*)))
          (is-true item)
          ;; the shape rides <content:encoded>
          (is-true (search (format nil "<content:encoded><![CDATA[~a]]>"
                             *mdi-pinned-cta*)
                     item))
          ;; the description is the plain text — the alt and the
          ;; words, no class — with the feed's XML escaping of the
          ;; apostrophe
          (is-true (search "<description>Email icon Let&apos;s talk about your application.</description>"
                      item))
          ;; the class is in the item once, and nowhere but its content
          (is (= 1 (pp-media-count "md-icon" item))))
      (be-delete :posts id "admin"))))

(test mdi-http
  (let ((id (pp-post *mdi-post-title* :roles '("public")
              :body *mdi-call-to-action*)))
    (unwind-protect
        (let ((r (pp-http (format nil "/p/posts/~a" id))))
          (is (equal 200 (getf r :code)))
          (is-true (search *mdi-pinned-cta* (pp-http-text r))))
      (be-delete :posts id "admin"))))
