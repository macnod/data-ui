(in-package :data-ui)

;; Markdown image blocks tests (item "Image widgets in markdown"): the
;; block grammar on /p/ (lisp/public-pages.lisp, the Markdown image
;; blocks section), the lift in markdown-doc, and the three walkers that
;; start from it. Three children of markdown-blocks-suite, run one at a
;; time by run-markdown-blocks-tests (helpers.lisp):
;; markdown-blocks-parse is pure and needs no model; the other two run
;; on the seeded media-figures-test (mdb-seed, here) and
;; public-pages-page-test (pp-page-seed) fixtures. The recognition
;; matrix is the same list of cases, by name, that
;; web/src/markdownImageBlock.test.mjs runs against the app's parser,
;; so the two surfaces are held to one spelling. pp-media-seed,
;; pp-media-post, pp-route, pp-http and the extraction helpers live in
;; tests/public-pages-tests.lisp, loaded first.

(def-suite markdown-blocks-suite
  :description "Markdown image blocks: the grammar on /p/, the lift in
markdown-doc, and the three walkers")

(def-suite markdown-blocks-parse
  :in markdown-blocks-suite
  :description "Pure, with no model: the info line, each step of the
picture line, the block rules, the recognition matrix through
markdown-doc, and the three walkers' output")

(def-suite markdown-blocks-render
  :in markdown-blocks-suite
  :description "On the seeded media-figures-test fixture: record
documents, the feed, the preview image, a private picture, and live
HTTP")

(def-suite markdown-blocks-page
  :in markdown-blocks-suite
  :description "On the seeded public-pages-page-test fixture: a block
in a :page t document's body")

(in-suite markdown-blocks-parse)

;; ---------------------------------------------------------------------------
;; Sources and helpers
;; ---------------------------------------------------------------------------

(defparameter *mdb-line*
  "/p/files/images/a.png \"Cap\" https://x.example"
  "One picture line of every shape: a path, a caption, a link.")

(defun mdb-fence (info lines)
  "The source of one fenced block: three backticks and INFO on the
first line, each of LINES on its own line, a closing line of three
backticks."
  (format nil "```~a~%~{~a~%~}```~%" info lines))

(defun mdb-crlf (text)
  "TEXT with every line ending spelled as a carriage return and a
newline."
  (with-output-to-string (s)
    (loop for ch across text
      do (if (char= ch #\Newline)
           (format s "~c~c" #\Return #\Newline)
           (write-char ch s)))))

(defun mdb-tags (doc)
  "The tag of each top-level node of DOC — a node's car, :text for a
string — :IMAGE-BLOCK standing for a lifted block."
  (mapcar (lambda (node) (if (consp node) (car node) :text)) doc))

(defun mdb-draws (source)
  "T when markdown-doc lifts an :IMAGE-BLOCK node out of SOURCE: /p/
draws a figure for it."
  (member :image-block (mdb-tags (markdown-doc source))))

;; The recognition matrix: (name surface source). :both is a figure on
;; /p/ and a picture in the app; :neither is a code block on both; :p-
;; only is a figure on /p/ — 3bmd parses a fence glued to a heading, a
;; table, or a closing fence with no blank line — and a code block in
;; the app, whose gate insists on the blank line.
(defparameter *mdb-matrix*
  (let* ((pic *mdb-line*)
         (block (mdb-fence "image 320" (list pic)))
         (list-block (mdb-fence "image-list 160" (list pic pic)))
         (cr (string #\Return))
         (tilde "~~~"))
    `(("Both: the first line of a body" :both ,block)
      ("Both: after a blank line that follows a paragraph" :both
        ,(format nil "Para.~%~%~a" block))
      ("Both: after a blank line that follows a heading" :both
        ,(format nil "# H~%~%~a" block))
      ("Both: after a blank line that follows a list" :both
        ,(format nil "- a~%- b~%~%~a" block))
      ("Both: after a blank line that follows a blockquote" :both
        ,(format nil "> q~%~%~a" block))
      ("Both: after a blank line that follows a table" :both
        ,(format nil "| a |~%|---|~%| 1 |~%~%~a" block))
      ("Both: after a blank line that follows another fence" :both
        ,(format nil "~a~%~a" (mdb-fence "" '("x")) block))
      ("Both: after a blank line that follows a thematic break" :both
        ,(format nil "---~%~%~a" block))
      ("Both: a one-line block in a body with CRLF line endings" :both
        ,(mdb-crlf (format nil "Para.~%~%~a" block)))
      ("Both: a block of two or more lines in a body with CRLF line endings"
        :both ,(mdb-crlf (format nil "Para.~%~%~a" list-block)))
      ("Both: a block in a body that mixes LF and CRLF line endings"
        :both
        ,(format nil "Para.~c~c~c~c```image 320~c~c~a~%```~%"
           #\Return #\Newline #\Return #\Newline #\Return #\Newline pic))
      ("Neither: a tilde fence" :neither
        ,(format nil "~aimage 320~%~a~%~a~%" tilde pic tilde))
      ("Neither: one space before the fence" :neither
        ,(format nil " ```image 320~%~a~% ```~%" pic))
      ("Neither: two spaces before the fence" :neither
        ,(format nil "  ```image 320~%~a~%  ```~%" pic))
      ("Neither: three spaces before the fence" :neither
        ,(format nil "   ```image 320~%~a~%   ```~%" pic))
      ("Neither: four backticks" :neither
        ,(format nil "````image 320~%~a~%````~%" pic))
      ("Neither: inside a list item" :neither
        ,(format nil "- item~%~%~%  ```image 320~%  ~a~%  ```~%" pic))
      ("Neither: inside a blockquote" :neither
        ,(format nil "> ```image 320~%> ~a~%> ```~%" pic))
      ("Neither: unclosed" :neither
        ,(format nil "```image 320~%~a~%" pic))
      ("Neither: a closing line with trailing spaces" :neither
        ,(format nil "```image 320~%~a~%```   ~%" pic))
      ("Neither: a closing line with indentation" :neither
        ,(format nil "```image 320~%~a~% ```~%" pic))
      ("Neither: a closing line with four backticks" :neither
        ,(format nil "```image 320~%~a~%````~%" pic))
      ("Neither: an empty body" :neither "")
      ("Neither: the info line px" :neither
        ,(mdb-fence "image px" (list pic)))
      ("Neither: the info line 0" :neither
        ,(mdb-fence "image 0" (list pic)))
      ("Neither: the info line 0320" :neither
        ,(mdb-fence "image 0320" (list pic)))
      ("Neither: the info line +320" :neither
        ,(mdb-fence "image +320" (list pic)))
      ("Neither: the info line 320 400" :neither
        ,(mdb-fence "image 320 400" (list pic)))
      ("Neither: the info line with a |params tail" :neither
        ,(mdb-fence "image |params" (list pic)))
      ("Neither: the info line Image" :neither
        ,(mdb-fence "Image" (list pic)))
      ("Neither: the info line image_list" :neither
        ,(mdb-fence "image_list" (list pic)))
      ("Neither: a malformed line" :neither
        ,(mdb-fence "image 320"
           '("/api/file?type=images&path=/a.png")))
      ("Neither: a body whose lines end with a carriage return alone"
        :neither
        ,(format nil "```image 320~a~a~a```~a" cr pic cr cr))
      ("Neither: a carriage return inside a caption" :neither
        ,(mdb-fence "image 320"
           (list (format nil "/p/files/images/a.png \"a~ab\"" #\Return))))
      ("Neither: two carriage returns before the newline at the end of a line"
        :neither
        ,(format nil "```image 320~%~a~a~a~%```~%" pic cr cr))
      ("/p/ only: a fence glued to the preceding heading with no blank line"
        :p-only ,(format nil "# H~%~a" block))
      ("/p/ only: a fence glued to the preceding table with no blank line"
        :p-only ,(format nil "| a |~%|---|~%| 1 |~%~a" block))
      ("/p/ only: a fence glued to the preceding closing fence with no blank line"
        :p-only ,(format nil "```~%x~%```~%~a" block)))))

;; ---------------------------------------------------------------------------
;; The info line
;; ---------------------------------------------------------------------------

(test mdb-info-accepted
  (is (equal '(:kind :image :width nil) (md-image-block-info "image" nil)))
  (is (equal '(:kind :image :width 320)
         (md-image-block-info "image 320" nil)))
  (is (equal '(:kind :image-list :width 160)
         (md-image-block-info "image-list 160" nil)))
  (is (equal '(:kind :image-list :width nil)
         (md-image-block-info "image-list" nil)))
  ;; tabs and trailing spaces between the keyword and the width
  (is (equal '(:kind :image :width 320)
         (md-image-block-info (format nil "image~a320" #\Tab) nil)))
  (is (equal '(:kind :image :width 320)
         (md-image-block-info "image 320   " nil)))
  (is (equal '(:kind :image-list :width 160)
         (md-image-block-info
           (format nil "image-list ~a 160 ~a " #\Tab #\Tab) nil))))

(test mdb-info-rejected
  (dolist (lang '("image px" "image 0" "image 0320" "image +320"
                   "image 320 400" "image 320px" "image -320" "Image"
                   "image_list" "images" "IMAGE" "lisp" ""))
    (is (null (md-image-block-info lang nil)) "~a" lang))
  (is (null (md-image-block-info nil nil)))
  ;; a |params tail: 3bmd keeps it apart, micromark folds it into the
  ;; meta, and the grammar has none
  (is (null (md-image-block-info "image 320" "params")))
  (is (null (md-image-block-info "image" "320"))))

(test mdb-info-carriage-return
  ;; the words of a lang that holds a carriage return not followed by
  ;; a newline read as an info line...
  (is (equal '(:kind :image :width 320)
         (md-image-block-info (format nil "image~a320" #\Return) nil)))
  ;; ...but the carriage-return test takes the block first
  (is (null (md-image-block (format nil "image~a320" #\Return) nil
             "/p/files/images/a.png")))
  (is (null (mdb-draws
              (format nil "```im~aage 320~%/p/files/images/a.png~%```~%"
                #\Return)))))

;; ---------------------------------------------------------------------------
;; The picture line
;; ---------------------------------------------------------------------------

(defparameter *mdb-picture*
  '(:url "/p/files/images/a.png" :type "images" :path "/a.png"
    :name "a.png" :kind :image)
  "The located part of a picture line, before :caption and :link.")

(test mdb-line-path-alone
  (is (equal (append *mdb-picture* '(:caption nil :link nil))
         (md-image-block-line "/p/files/images/a.png")))
  ;; spaces, tabs, and carriage returns trim from both ends
  (dolist (line (list "  /p/files/images/a.png"
                  (format nil "~a/p/files/images/a.png~a " #\Tab #\Tab)
                  (format nil "/p/files/images/a.png~a" #\Return)
                  (format nil " ~a/p/files/images/a.png ~a~a" #\Tab #\Tab
                    #\Return)))
    (is (equal (append *mdb-picture* '(:caption nil :link nil))
           (md-image-block-line line)) "~s" line)))

(test mdb-line-blank
  (dolist (line (list "" " " (format nil " ~a " #\Tab)
                  (string #\Return) (format nil " ~a~a " #\Tab #\Return)))
    (is (eq :blank (md-image-block-line line)) "~s" line)))

(test mdb-line-caption
  (is (equal (append *mdb-picture* '(:caption "The cast board" :link nil))
         (md-image-block-line
           "/p/files/images/a.png \"The cast board\"")))
  (is (equal (append *mdb-picture* '(:caption "The cast board" :link nil))
         (md-image-block-line
           (format nil "/p/files/images/a.png~a  \"The cast board\""
             #\Tab))))
  ;; runs of spaces and tabs collapse to one space, both ends trimmed
  (is (equal (append *mdb-picture* '(:caption "A cast board" :link nil))
         (md-image-block-line
           (format nil "/p/files/images/a.png \"  A~a cast   board ~a\" "
             #\Tab #\Tab))))
  ;; an empty caption is no caption
  (is (equal (append *mdb-picture* '(:caption nil :link nil))
         (md-image-block-line "/p/files/images/a.png \"\"")))
  (is (equal (append *mdb-picture* '(:caption nil :link nil))
         (md-image-block-line
           (format nil "/p/files/images/a.png \" ~a \"" #\Tab)))))

(test mdb-line-caption-with-quotes
  ;; the caption runs to the last double quote on the line
  (is (equal (append *mdb-picture* '(:caption "Says \"hi\"" :link nil))
         (md-image-block-line "/p/files/images/a.png \"Says \"hi\"\"")))
  ;; an unclosed quote is malformed
  (is (null (md-image-block-line "/p/files/images/a.png \"Cap")))
  ;; the path ends at the first double quote, with or without a
  ;; space before it
  (is (equal (append *mdb-picture* '(:caption "Cap" :link nil))
         (md-image-block-line "/p/files/images/a.png\"Cap\""))))

(test mdb-line-link
  (is (equal (append *mdb-picture* '(:caption nil :link "https://demo.example"))
         (md-image-block-line
           "/p/files/images/a.png https://demo.example")))
  (is (equal (append *mdb-picture* '(:caption nil :link "/p/about/"))
         (md-image-block-line "/p/files/images/a.png   /p/about/")))
  (is (equal (append *mdb-picture* '(:caption nil :link "#top"))
         (md-image-block-line "/p/files/images/a.png #top")))
  ;; both
  (is (equal (append *mdb-picture* '(:caption "Cap" :link "https://x.example"))
         (md-image-block-line *mdb-line*)))
  ;; a link is one run: a space, a tab, or a quote in it is malformed
  (dolist (line (list "/p/files/images/a.png https://x.example more"
                  (format nil "/p/files/images/a.png https://x.example~amore"
                    #\Tab)
                  "/p/files/images/a.png https://x.example\"more"
                  "/p/files/images/a.png \"Cap\" https://x.example more"))
    (is (null (md-image-block-line line)) "~s" line)))

(test mdb-line-not-a-path
  (dolist (line '("home-demo.png" "/home-demo.png"
                   "/p/file/images/a.png" "/p/files" "/p/files/"
                   "/p/files/images" "/p/files/images/"
                   "/api/file?type=images&path=/a.png"
                   "https://example.com/p/files/images/a.png"
                   "p/files/images/a.png"
                   "Cap"))
    (is (null (md-image-block-line line)) "~s" line)))

(test mdb-line-type-and-path
  ;; the type segment is [A-Za-z0-9-]+, kept as written
  (is (equal (list :url "/p/files/IM-Ages9/A.PNG" :type "IM-Ages9"
             :path "/A.PNG" :name "A.PNG" :kind nil
             :caption nil :link nil)
         (md-image-block-line "/p/files/IM-Ages9/A.PNG")))
  (dolist (line '("/p/files/im_ages/a.png" "/p/files/im.ages/a.png"
                   "/p/files//a.png" "/p/files/images//a.png"))
    (is (null (md-image-block-line line)) "~s" line)))

(test mdb-line-segments
  ;; .., ., an empty segment, a bad escape, an encoded slash
  (dolist (line '("/p/files/images/../a.png" "/p/files/images/a/../b.png"
                   "/p/files/images/./a.png" "/p/files/images/a.png/."
                   "/p/files/images/a//b.png" "/p/files/images/a.png/"
                   "/p/files/images/%ZZ.png" "/p/files/images/a%.png"
                   "/p/files/images/a%2.png" "/p/files/images/a%2Fb.png"
                   "/p/files/images/a%2fb.png" "/p/files/images/a%5Cb.png"
                   "/p/files/images/a%00b.png" "/p/files/images/%FF.png"
                   "/p/files/images/%C3.png" "/p/files/images/%2e%2e"))
    (is (null (md-image-block-line line)) "~s" line))
  ;; a raw control character or a raw non-ASCII character in the path:
  ;; not printable ASCII
  (is (null (md-image-block-line
              (format nil "/p/files/images/a~ab.png" (code-char 1)))))
  (is (null (md-image-block-line "/p/files/images/é.png"))))

(test mdb-line-cut-and-decoded
  ;; everything from the first ? or # is dropped, as the route drops both
  (is (equal (append *mdb-picture* '(:caption nil :link nil))
         (md-image-block-line "/p/files/images/a.png?v=2#top")))
  (is (equal (append *mdb-picture* '(:caption "Cap" :link nil))
         (md-image-block-line "/p/files/images/a.png?# \"Cap\"")))
  (is (null (md-image-block-line "/p/files/images/?v=2")))
  ;; a decoded name: the stored path and the file name, the URL as
  ;; written; + is never a space
  (is (equal
         (list :url "/p/files/images/photos/caf%C3%A9%20a.b.png"
           :type "images" :path "/photos/café a.b.png"
           :name "café a.b.png" :kind :image :caption nil :link nil)
         (md-image-block-line
           "/p/files/images/photos/caf%C3%A9%20a.b.png")))
  (is (equal "a+b+é.png"
         (getf (md-image-block-line "/p/files/images/a+b%2b%c3%a9.png")
           :name))))

(test mdb-line-kind
  ;; public-file-kind of the stored path: the route's own classification
  (is (eq :file (getf (md-image-block-line "/p/files/images/report.pdf")
             :kind)))
  (is (null (getf (md-image-block-line "/p/files/images/logo.svg") :kind)))
  ;; the route's extension match is lowercase-only
  (is (null (getf (md-image-block-line "/p/files/images/Report.PNG") :kind))))

;; ---------------------------------------------------------------------------
;; The block rules
;; ---------------------------------------------------------------------------

(test mdb-block-no-line
  (is (null (md-image-block "image" nil "")))
  (is (null (md-image-block "image-list" nil
             (format nil "~%  ~a~%" #\Tab)))))

(test mdb-block-malformed-line
  (is (null (md-image-block "image-list" nil
             (format nil "/p/files/images/a.png~%not a path"))))
  (is (null (md-image-block "image-list" nil
             (format nil "/p/files/images/a.png~%\"Cap only\"")))))

(test mdb-block-image-one-picture
  (let ((one "/p/files/images/a.png"))
    (is (= 1 (length (getf (md-image-block "image" nil one) :entries))))
    (is (null (md-image-block "image" nil (format nil "~a~%~a" one one))))
    (is (null (md-image-block "image" nil
               (format nil "~a~%~%~a" one one))))
    ;; image-list takes one or more
    (is (= 1 (length (getf (md-image-block "image-list" nil one) :entries))))))

(test mdb-block-one-type
  (is (= 2 (length (getf (md-image-block "image-list" nil
                   (format nil "/p/files/images/a.png~%/p/files/IMAGES/b.png"))
             :entries))))
  (is (null (md-image-block "image-list" nil
             (format nil "/p/files/images/a.png~%/p/files/photos/b.png")))))

(test mdb-block-carriage-return
  (let ((cr (string #\Return)))
    ;; a carriage return not followed by a newline: alone in a caption,
    ;; doubled at a line's end, at a line's end
    (is (null (md-image-block "image-list" nil
               (format nil "/p/files/images/a.png \"a~ab\"" cr))))
    (is (null (md-image-block "image-list" nil
               (format nil "/p/files/images/a.png~a~a~%/p/files/images/b.png"
                 cr cr))))
    (is (null (md-image-block "image-list" nil
               (format nil "/p/files/images/a.png~a" cr)))))
  ;; lines that end with a carriage return and a newline: accepted,
  ;; the carriage return trimmed from each line's end
  (let ((entries
          (getf (md-image-block "image-list 160" nil
                  (format nil
                    "/p/files/images/a.png~c~c/p/files/images/b.png~c~c"
                    #\Return #\Newline #\Return #\Newline))
            :entries)))
    (is (equal '("a.png" "b.png")
           (mapcar (lambda (entry) (getf entry :name)) entries)))))

(test mdb-block-blank-lines
  ;; blank lines between pictures are ignored, the written order kept
  (let ((entries
          (getf (md-image-block "image-list" nil
                  (format nil "~%/p/files/images/b.png~%~%  ~a~%/p/files/images/a.png~%"
                    #\Tab))
            :entries)))
    (is (equal '("b.png" "a.png")
           (mapcar (lambda (entry) (getf entry :name)) entries)))))

;; ---------------------------------------------------------------------------
;; The lift and the recognition matrix
;; ---------------------------------------------------------------------------

(test mdb-matrix
  (dolist (row *mdb-matrix*)
    (destructuring-bind (name surface source) row
      (let ((draws (mdb-draws source)))
        (is (eq (not (null draws)) (not (eq surface :neither)))
          "~a: ~s" name (markdown-doc source))))))

(test mdb-lift-node
  (let* ((source (format nil "Para.~%~%~a~%~%~%More.~%"
                  (mdb-fence "image 320" (list *mdb-line*))))
         (doc (markdown-doc source)))
    (is (equal '(:paragraph :image-block :paragraph) (mdb-tags doc)))
    (is (equal
           '(:image-block :kind :image :width 320 :entries
             ((:url "/p/files/images/a.png" :type "images" :path "/a.png"
                :name "a.png" :kind :image :caption "Cap"
                :link "https://x.example" :width 320)))
           (second doc)))))

(test mdb-lift-list-node
  ;; the list carries its pictures in written order, each with the
  ;; block's width (nil here, when the block gives none)
  (let* ((node (first (markdown-doc
                        (mdb-fence "image-list"
                          '("/p/files/images/b.png"
                            "/p/files/images/a.png \"A\"")))))
         (block (cdr node)))
    ;; the node is :IMAGE-BLOCK and the block; the walkers read the
    ;; block (md-image-block-html, md-image-block-plain, and
    ;; md-image-block-preview all take (cdr node))
    (is (eq :image-block (first node)))
    (is (eq :image-list (getf block :kind)))
    (is (null (getf block :width)))
    (is (equal '("b.png" "a.png")
           (mapcar (lambda (entry) (getf entry :name))
             (getf block :entries))))
    (is (equal '(nil nil)
           (mapcar (lambda (entry) (getf entry :width))
             (getf block :entries))))
    (is (equal '(nil "A")
           (mapcar (lambda (entry) (getf entry :caption))
             (getf block :entries))))))

(test mdb-lift-other-spellings-stay
  ;; every other spelling is left as 3bmd made of it: an ordinary
  ;; code block is still a code-block node
  (dolist (source (list (mdb-fence "lisp" '("(foo)"))
                        (mdb-fence "" '("x"))
                        (mdb-fence "image px" (list *mdb-line*))
                        (mdb-fence "image 320" '("not a path"))))
    (let ((doc (markdown-doc source)))
      (is (equal '(3bmd-code-blocks::code-block) (mdb-tags doc)) "~s" doc))))

;; ---------------------------------------------------------------------------
;; The walkers: HTML, plain text, the preview image, the stylesheet
;; ---------------------------------------------------------------------------

(defparameter *mdb-source-image*
  (mdb-fence "image 320"
    '("/p/files/images/home-demo.png \"The home page as a visitor first sees it\""))
  "The source of the first pinned shape.")

(defparameter *mdb-pinned-image*
  "<figure style=\"width:320px;max-width:100%\"><img src=\"/p/files/images/home-demo.png\" alt=\"The home page as a visitor first sees it\" width=\"320\"><figcaption>The home page as a visitor first sees it</figcaption></figure>")

(defparameter *mdb-pinned-link*
  "<figure style=\"width:320px;max-width:100%\"><a href=\"https://demo.example\" target=\"_blank\" rel=\"noopener noreferrer\"><img src=\"/p/files/images/home-demo.png\" alt=\"home-demo.png\" width=\"320\"></a></figure>")

(defparameter *mdb-pinned-list*
  "<div class=\"gallery\"><figure style=\"width:160px;max-width:100%\"><img src=\"/p/files/images/scenebook-cast.png\" alt=\"The cast board, sorted by scene\" width=\"160\"><figcaption>The cast board, sorted by scene</figcaption></figure><figure style=\"width:160px;max-width:100%\"><img src=\"/p/files/images/scenebook-schedule.png\" alt=\"A shooting day\" width=\"160\"><figcaption>A shooting day</figcaption></figure></div>")

(test mdb-html-pinned-shapes
  (is (equal *mdb-pinned-image* (markdown-html *mdb-source-image*)))
  (is (equal *mdb-pinned-link*
         (markdown-html
           (mdb-fence "image 320"
             '("/p/files/images/home-demo.png https://demo.example")))))
  (is (equal *mdb-pinned-list*
         (markdown-html
           (mdb-fence "image-list 160"
             '("/p/files/images/scenebook-cast.png \"The cast board, sorted by scene\""
               ""
               "/p/files/images/scenebook-schedule.png \"A shooting day\"")))))
  ;; the same from a body with CRLF line endings
  (is (equal *mdb-pinned-image*
         (markdown-html (mdb-crlf *mdb-source-image*))))
  ;; and in a document, between its paragraphs
  (is (equal
         (format nil "<p>Before.</p>~%~a~%<p>After.</p>"
           *mdb-pinned-image*)
         (markdown-html
           (format nil "Before.~%~%~a~%~%After." *mdb-source-image*)))))

(test mdb-html-caption-escapes
  ;; HTML in a caption is escaped in the alt attribute and in the
  ;; <figcaption> alike
  (is (equal
         (concatenate 'string
           "<figure style=\"width:320px;max-width:100%\">"
           "<img src=\"/p/files/images/a.png\""
           " alt=\"Says &quot;quoted&quot;, &lt;tag&gt; &amp; more\" width=\"320\">"
           "<figcaption>Says &quot;quoted&quot;, &lt;tag&gt; &amp; more</figcaption></figure>")
         (markdown-html
           (mdb-fence "image 320"
             '("/p/files/images/a.png \"Says \"quoted\", <tag> & more\""))))))

(test mdb-html-dropped-link
  ;; the walker's one link policy: a dropped link leaves the picture
  ;; with no anchor, as a dropped Markdown link prints its label
  (dolist (link '("javascript:alert(1)" "data:text/html,x"
                   "//x.example/a" "https://user:pw@x.example/"
                   "ftp://x.example/"))
    (is (equal
           "<figure style=\"width:320px;max-width:100%\"><img src=\"/p/files/images/a.png\" alt=\"Cap\" width=\"320\"><figcaption>Cap</figcaption></figure>"
           (markdown-html
             (mdb-fence "image 320"
               (list (format nil "/p/files/images/a.png \"Cap\" ~a"
                       link)))))
      "~a" link)))

(test mdb-html-kept-links
  ;; a /p/ path is an anchor without target / rel, and so is a tel:
  ;; number — kept wherever mailto: is; an absolute http(s) URL
  ;; carries them, as every Markdown link's does
  (is (equal
         "<figure style=\"width:320px;max-width:100%\"><a href=\"/p/about/\"><img src=\"/p/files/images/a.png\" alt=\"Cap\" width=\"320\"></a><figcaption>Cap</figcaption></figure>"
         (markdown-html
           (mdb-fence "image 320"
             '("/p/files/images/a.png \"Cap\" /p/about/")))))
  (is (equal
         (concatenate 'string
           "<figure style=\"width:320px;max-width:100%\">"
           "<a href=\"tel:+19194299377\">"
           "<img src=\"/p/files/images/a.png\" alt=\"Cap\" width=\"320\">"
           "</a><figcaption>Cap</figcaption></figure>")
         (markdown-html
           (mdb-fence "image 320"
             '("/p/files/images/a.png \"Cap\" tel:+19194299377")))))
  (is (equal
         "<figure style=\"width:320px;max-width:100%\"><a href=\"https://x.example/a\" target=\"_blank\" rel=\"noopener noreferrer\"><img src=\"/p/files/images/a.png\" alt=\"Cap\" width=\"320\"></a><figcaption>Cap</figcaption></figure>"
         (markdown-html
           (mdb-fence "image 320"
             '("/p/files/images/a.png \"Cap\" https://x.example/a"))))))

(test mdb-html-no-width
  ;; no width and no link: a widget's figure, byte for byte
  (is (equal
         "<figure><img src=\"/p/files/images/a.png\" alt=\"Cap\"><figcaption>Cap</figcaption></figure>"
         (markdown-html
           (mdb-fence "image" '("/p/files/images/a.png \"Cap\"")))))
  (is (equal (render-figure (media-entry :images nil "/x.png"))
         (markdown-html (mdb-fence "image" '("/p/files/images/x.png")))))
  (is (equal
         (render-figure
           (media-entry :images (list (list :name "/x.png" :caption "Cap"))
             "/x.png"))
         (markdown-html
           (mdb-fence "image" '("/p/files/images/x.png \"Cap\"")))))
  (is (equal
         "<div class=\"gallery\"><figure><img src=\"/p/files/images/a.png\" alt=\"a.png\"></figure><figure><img src=\"/p/files/images/b.png\" alt=\"b.png\"></figure></div>"
         (markdown-html
           (mdb-fence "image-list"
             '("/p/files/images/a.png" "/p/files/images/b.png"))))))

(test mdb-html-file-cards
  ;; a pdf is the card: no width from the block, and its anchor is the
  ;; card's own (a block link changes nothing); an svg is the card
  ;; with no anchor
  (is (equal
         "<figure class=\"file\"><span class=\"badge\">PDF</span> <a href=\"/p/files/images/report.pdf\" target=\"_blank\" rel=\"noopener noreferrer\">report.pdf</a><figcaption>The report</figcaption></figure>"
         (markdown-html
           (mdb-fence "image 200"
             '("/p/files/images/report.pdf \"The report\" https://x.example")))))
  (is (equal
         "<figure class=\"file\"><span class=\"badge\">SVG</span> logo.svg<figcaption>The logo</figcaption></figure>"
         (markdown-html
           (mdb-fence "image 200"
             '("/p/files/images/logo.svg \"The logo\" https://x.example")))))
  ;; the URL is printed as written, the name is the decoded one
  (is (equal
         "<figure class=\"file\"><span class=\"badge\">PDF</span> <a href=\"/p/files/images/photos/the%20report.pdf\" target=\"_blank\" rel=\"noopener noreferrer\">the report.pdf</a></figure>"
         (markdown-html
           (mdb-fence "image" '("/p/files/images/photos/the%20report.pdf"))))))

(test mdb-html-malformed-is-code
  ;; a block that is not one is an ordinary code block: its lines stay
  ;; visible, the class as md-code-block-class gives it
  (is (equal "<pre><code>not a path</code></pre>"
         (markdown-html (mdb-fence "image 320" '("not a path")))))
  ;; no class: md-code-block-class gives one only to a bare word,
  ;; and these info lines are two words
  (is (equal
         (concatenate 'string "<pre><code>/p/files/images/a.png"
           (string #\Newline) "/p/files/images/b.png</code></pre>")
         (markdown-html
           (mdb-fence "image 320"
             '("/p/files/images/a.png" "/p/files/images/b.png")))))
  (is (equal
         "<pre><code>/p/files/images/a.png &quot;Cap&quot; https://x.example</code></pre>"
         (markdown-html (mdb-fence "image px" (list *mdb-line*)))))
  (is (equal
         (concatenate 'string "<pre><code>/p/files/images/a.png"
           (string #\Newline) "/p/files/photos/b.png</code></pre>")
         (markdown-html
           (mdb-fence "image-list 160"
             '("/p/files/images/a.png" "/p/files/photos/b.png")))))
  (is (equal "<pre><code>/p/files/images/a.png</code></pre>"
         (markdown-html (mdb-fence "" '("/p/files/images/a.png")))))
  ;; a bare-word info line keeps its class, as any language's does
  (is (equal "<pre><code class=\"language-image\">not a path</code></pre>"
         (markdown-html (mdb-fence "image" '("not a path")))))
  ;; glued to a paragraph: 3bmd takes the fence into the paragraph,
  ;; and the walker prints the code span
  (is (equal
         (concatenate 'string "<p>Para." (string #\Newline) "<code>image 320"
           (string #\Newline)
           "/p/files/images/a.png &quot;Cap&quot; https://x.example"
           (string #\Newline) "</code></p>")
         (markdown-html
           (format nil "Para.~%~a"
             (mdb-fence "image 320" (list *mdb-line*)))))))

(test mdb-plain-captions-only
  ;; the plain-text walkers print captions, never paths
  (is (equal "The home page as a visitor first sees it"
         (plain-markdown-text *mdb-source-image*)))
  (is (equal "The cast board, sorted by scene A shooting day"
         (plain-markdown-text
           (mdb-fence "image-list"
             '("/p/files/images/scenebook-cast.png \"The cast board, sorted by scene\""
               "/p/files/images/scenebook-schedule.png \"A shooting day\"")))))
  ;; an uncaptioned picture contributes nothing
  (is (equal ""
         (plain-markdown-text
           (mdb-fence "image-list"
             '("/p/files/images/a.png" "/p/files/images/b.png")))))
  ;; in a body the node is one space from its neighbours, as every
  ;; block node is
  (is (equal "Para. The home page as a visitor first sees it More."
         (plain-markdown-text
           (format nil "Para.~%~%~a~%More." *mdb-source-image*))))
  ;; a block that is not one keeps its lines, as any code block does
  (is (equal "not a path"
         (plain-markdown-text (mdb-fence "image 320" '("not a path")))))
  ;; a path ending in a slash is no picture: an empty segment
  (is (equal "/p/files/images/a.png/"
         (plain-markdown-text (mdb-fence "image 320" '("/p/files/images/a.png/"))))))

(test mdb-preview-image
  ;; the first picture the route serves as an image, with its caption
  (is (equal "/p/files/images/a.png"
         (md-first-image-url
           (markdown-doc
             (mdb-fence "image-list 320"
               '("/p/files/images/report.pdf \"The report\""
                 "/p/files/images/a.png \"Cap\""))))))
  (is (equal '(:url "/p/files/images/a.png" :alt "Cap")
         (md-first-preview-image
           (markdown-doc
             (mdb-fence "image 320" '("/p/files/images/a.png \"Cap\""))))))
  ;; no caption: the alt is nil, as a widget figure's would be
  (is (equal '(:url "/p/files/images/a.png" :alt nil)
         (md-first-preview-image
           (markdown-doc
             (mdb-fence "image 320" '("/p/files/images/a.png"))))))
  ;; in a body, in document order
  (is (equal "/p/files/images/b.png"
         (md-first-image-url
           (markdown-doc
             (mdb-fence "image-list"
               '("/p/files/images/report.pdf"
                 "/p/files/images/b.png"))))))
  ;; files only: nothing to preview
  (is (null (md-first-image-url
              (markdown-doc
                (mdb-fence "image-list 160"
                  '("/p/files/images/report.pdf"
                    "/p/files/images/logo.svg")))))))

(test mdb-stylesheet
  (is (search
         ".gallery{display:flex;flex-wrap:wrap;gap:1rem;align-items:flex-start;margin:1rem 0}"
         +public-style+))
  (is (search ".gallery figure{margin:0;min-width:0}" +public-style+)))

;; ---------------------------------------------------------------------------
;; On the media-figures-test fixture
;; ---------------------------------------------------------------------------

(in-suite markdown-blocks-render)

(defparameter *mdb-block-body*
  "Before the pictures.

```image 320
/p/files/images/mf-01-hero.png \"The hero shot, in a block\" https://demo.example
```

Between the blocks.

```image-list 160
/p/files/images/mf-09-detached.png \"The detached shot\"

/p/files/images/mf-03-diagram.png
```

```image-list
/p/files/images/mf-08-private.png \"A private picture\"
/p/files/images/mf-05-report.pdf \"The full report\"
```

After the pictures."
  "A body whose blocks sit between its paragraphs: a linked picture,
a list written out of stored order, and a list of a private picture
and a pdf.")

(defparameter *mdb-only-body*
  "One picture, and only in a block.

```image 240
/p/files/images/mf-09-detached.png \"The only picture\"
```"
  "A body whose block holds the post's only picture.")

(defparameter *mdb-code-body*
  "A block that breaks the grammar.

```image 320
not a path
```"
  "A body whose block is an ordinary code block.")

(defun mdb-seed ()
  "Seed the media-figures-test fixture for the image blocks: the media
seed (pp-media-seed), then the posts whose bodies carry image
blocks — Block post, with a gallery picture of its own so the widget
figure block follows its blocks; Block only post, whose one picture
is a block's; Code block post, whose malformed block stays code.
Returns pp-media-seed's id plist with the three under :block, :only,
and :code."
  (let ((fixture (pp-media-seed))
        (block (pp-media-post "Block post" :body *mdb-block-body*
                 :tags '("lisp"))))
    (pp-media "/mb-gallery.png" :post "Block post"
      :caption "The gallery shot")
    (append fixture
      (list :block block
        :only (pp-media-post "Block only post" :body *mdb-only-body*)
        :code (pp-media-post "Code block post" :body *mdb-code-body*)))))

(defparameter *mdb-hero-figure*
  "<figure style=\"width:320px;max-width:100%\"><a href=\"https://demo.example\" target=\"_blank\" rel=\"noopener noreferrer\"><img src=\"/p/files/images/mf-01-hero.png\" alt=\"The hero shot, in a block\" width=\"320\"></a><figcaption>The hero shot, in a block</figcaption></figure>")

(defparameter *mdb-list-figure*
  "<div class=\"gallery\"><figure style=\"width:160px;max-width:100%\"><img src=\"/p/files/images/mf-09-detached.png\" alt=\"The detached shot\" width=\"160\"><figcaption>The detached shot</figcaption></figure><figure style=\"width:160px;max-width:100%\"><img src=\"/p/files/images/mf-03-diagram.png\" alt=\"mf-03-diagram.png\" width=\"160\"></figure></div>")

(defparameter *mdb-private-figure*
  "<div class=\"gallery\"><figure><img src=\"/p/files/images/mf-08-private.png\" alt=\"A private picture\"><figcaption>A private picture</figcaption></figure><figure class=\"file\"><span class=\"badge\">PDF</span> <a href=\"/p/files/images/mf-05-report.pdf\" target=\"_blank\" rel=\"noopener noreferrer\">mf-05-report.pdf</a><figcaption>The full report</figcaption></figure></div>")

(defparameter *mdb-widget-figure*
  "<figure><img src=\"/p/files/images/mb-gallery.png\" alt=\"The gallery shot\"><figcaption>The gallery shot</figcaption></figure>")

(test mdb-record-figures
  (let* ((article (pp-media-article (pp-media-page "Block post")))
         (positions
           (loop for needle in
             (list "<p>Before the pictures.</p>" *mdb-hero-figure*
               "<p>Between the blocks.</p>" *mdb-list-figure*
               *mdb-private-figure* "<p>After the pictures.</p>"
               *mdb-widget-figure* "<dl class=\"fields\">")
             collect (search needle article))))
    ;; the three blocks are the figures, between the paragraphs, and
    ;; before the widget figure block and the <dl>; the list is in
    ;; written order (09 before 03), where the widget gallery sorts
    (dolist (pos positions)
      (is-true (and pos (plusp pos)) "~a" positions))
    (is (equal positions (sort (copy-list positions) #'<)) "~a" positions)
    ;; each block figure is on the page once
    (is (= 1 (pp-media-count "/p/files/images/mf-01-hero.png" article)))
    (is (= 1 (pp-media-count "/p/files/images/mf-09-detached.png" article)))))

(test mdb-record-block-only
  ;; a post whose pictures are all blocks: no figure block of its own
  (let ((article (pp-media-article (pp-media-page "Block only post"))))
    (is (search
           "<figure style=\"width:240px;max-width:100%\"><img src=\"/p/files/images/mf-09-detached.png\" alt=\"The only picture\" width=\"240\"><figcaption>The only picture</figcaption></figure>"
           article)
      article)
    (is (= 1 (pp-media-count "<figure" article)))))

(test mdb-record-code-block
  ;; a malformed block is an ordinary code block on the page
  (let ((article (pp-media-article (pp-media-page "Code block post"))))
    (is (search "<pre><code>not a path</code></pre>" article))
    (is (null (search "<figure" article)))))

(test mdb-feed
  (let ((xml (render-feed :posts :origin *pp-origin*)))
    ;; the figures ride <content:encoded>
    (is (search *mdb-hero-figure* xml))
    (is (search *mdb-list-figure* xml))
    ;; the description is the captions, never a path: no
    ;; <description> on the feed carries one
    (is (search
           "<description>Before the pictures. The hero shot, in a block Between the blocks. The detached shot A private picture The full report After the pictures.</description>"
           xml))
    (let ((start (search "<description>" xml))
          (leaks nil))
      (loop while start
        do (let ((end (search "</description>" xml :start2 start)))
             (when (search "/p/files/" xml :start2 start :end2 end)
               (push (subseq xml start end) leaks))
             (setf start (search "<description>" xml :start2 end))))
      (is (null leaks) "~a" leaks))))

(test mdb-preview-from-block
  ;; a post whose only picture is a block's: og:image and the JSON-LD
  ;; image come from the block
  (let ((html (pp-media-page "Block only post")))
    (is (equal "http://public-pages.test/p/files/images/mf-09-detached.png"
           (pp-media-og-image html)))
    (is (equal (pp-media-og-image html)
           (gethash "image" (pp-media-json-ld html)))))
  ;; the record's own figure still wins on a post that has one
  (is (equal "http://public-pages.test/p/files/images/mb-gallery.png"
         (pp-media-og-image (pp-media-page "Block post"))))
  ;; a block of files only is never the preview
  (let ((id (pp-media-post "Files block post"
              :body (format nil "~%```image-list~%/p/files/images/mf-05-report.pdf~%```~%"))))
    (unwind-protect
        (let ((html (pp-media-page "Files block post")))
          (is (search "<figure class=\"file\">" html))
          (is (null (pp-media-og-image html)))
          (is (null (gethash "image" (pp-media-json-ld html)))))
      (be-delete :posts id "admin"))))

(test mdb-private-picture
  ;; the renderer does not authorize: the private picture's path is on
  ;; the page, and is a 404 at the route
  (is (search "/p/files/images/mf-08-private.png" (pp-media-page "Block post")))
  (is (equal 404 (first (pp-route :get "/p/files/images/mf-08-private.png")))))

(test mdb-http
  (let* ((id (getf *fixture* :block))
         (r (pp-http (format nil "/p/posts/~a" id))))
    (is (equal 200 (getf r :code)))
    (is (search "<figure style=\"width:320px;max-width:100%\">"
           (pp-http-text r)))))

;; ---------------------------------------------------------------------------
;; On the public-pages-page-test fixture
;; ---------------------------------------------------------------------------

(in-suite markdown-blocks-page)

(defparameter *mdb-page-body*
  "About the site.

```image 320
/p/files/images/about-shot.png \"The about shot\"
```

After."
  "The about page's body with a block. The fixture has no image type,
so the path names no row: the renderer prints the figure all the same
— it never authorizes — and the route answers 404 at fetch.")

(test mdb-page-figure
  (let* ((id (getf *fixture* :about))
         (old
           (loop for rec in (getf (be-list :pages "admin") :records)
             when (string= (format nil "~a" (getf rec :id))
                       (format nil "~a" id))
             do (return (getf rec :body)))))
    (unwind-protect
        (progn
          ;; a :page t type is a read-only projection of a :pages row:
          ;; the content row is the one to update
          (be-update :pages id (list :body *mdb-page-body*) "admin")
          (let ((html (render-page-document :about :origin *pp-origin*)))
            (is (search "<p>About the site.</p>" html) html)
            (is (search
                   (concatenate 'string
                     "<figure style=\"width:320px;max-width:100%\">"
                     "<img src=\"/p/files/images/about-shot.png\""
                     " alt=\"The about shot\" width=\"320\">"
                     "<figcaption>The about shot</figcaption></figure>")
                   html)
              html)
            (is (search "</figcaption></figure>
<p>After.</p>" html) html)
            ;; the description is the captions
            (is (search
                   "<meta name=\"description\" content=\"About the site. The about shot After.\">"
                   html)
              html)
            ;; the path is the figure's src, and is nothing in the head:
            ;; a page head carries no image, from a block or anywhere
            (is (null (search "about-shot.png"
                       (subseq html 0 (search "</head>" html)))))
            (is (null (search "og:image" html))))
          ;; and over HTTP
          (let ((r (pp-http "/p/about/")))
            (is (equal 200 (getf r :code)))
            (is (search "<figcaption>The about shot</figcaption>"
                   (pp-http-text r)))))
      (be-update :pages id (list :body old) "admin"))))
