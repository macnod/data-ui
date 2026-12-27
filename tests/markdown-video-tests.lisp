(in-package :data-ui)

;; Markdown video blocks tests (item "Markdown fenced video"): the
;; `video` fence — the single-`image` grammar under a third keyword — in
;; 3bmd, the public renderer's video figure and its caption link rule,
;; and the public file route's mp4 and byte-range answers. Three
;; children of markdown-video-suite, run one at a time by
;; run-markdown-video-tests (helpers.lisp): markdown-video-parse is pure
;; and needs no model; the other two run on the seeded
;; media-figures-test fixture (pp-media-seed). The recognition matrix and
;; the link table are the same cases, by name, that
;; web/src/markdownImageBlock.test.mjs runs against the app's parser and
;; link policy (VIDEO_MATRIX and VIDEO_LINKS), so the two surfaces are
;; held to one spelling and to one link rule. pp-media, pp-media-post,
;; pp-media-page, pp-route, pp-header, pp-http, pp-http-header,
;; pp-http-text, pp-file-bytes and login-and-get-token live in
;; tests/public-pages-tests.lisp, loaded first.

(def-suite markdown-video-suite
  :description "Markdown video blocks: the `video` fence on /p/, the
video figure, and the public file route's mp4 and byte ranges")

(def-suite markdown-video-parse
  :in markdown-video-suite
  :description "Pure, with no model: the info line, the block rules,
the recognition matrix through markdown-doc, the HTML walker's video
figure and its link rule, and the plain-text and preview walkers")

(def-suite markdown-video-render
  :in markdown-video-suite
  :description "On the seeded media-figures-test fixture: a record
document, the feed, a private mp4, and an mp4 under `image`")

(def-suite markdown-video-route
  :in markdown-video-suite
  :description "On the seeded media-figures-test fixture: the file
kinds, the pure byte-range resolver, and the public file route's
answers, direct and live HTTP")

(in-suite markdown-video-parse)

;; ---------------------------------------------------------------------------
;; Sources and helpers
;; ---------------------------------------------------------------------------

(defparameter *mdv-line*
  "/p/files/files/demos/introduction.mp4 \"Data UI in 30 seconds\""
  "The item's fence line: a path, a caption, and no link.")

(defparameter *mdv-fence*
  (format nil "```video 640~%~a~%```" *mdv-line*)
  "The item's fence, exactly as the item spells it.")

(defun mdv-fence (info lines)
  "The source of one fenced block: three backticks and INFO on the
first line, each of LINES on its own line, a closing line of three
backticks."
  (format nil "```~a~%~{~a~%~}```~%" info lines))

(defun mdv-crlf (text)
  "TEXT with every line ending spelled as a carriage return and a
newline."
  (with-output-to-string (s)
    (loop for ch across text
      do (if (char= ch #\Newline)
           (format s "~c~c" #\Return #\Newline)
           (write-char ch s)))))

(defun mdv-tags (doc)
  "The tag of each top-level node of DOC — a node's car, :text for a
string — :IMAGE-BLOCK standing for a lifted block."
  (mapcar (lambda (node) (if (consp node) (car node) :text)) doc))

(defun mdv-draws (source)
  "T when markdown-doc lifts an :IMAGE-BLOCK node out of SOURCE: /p/
draws a figure for it."
  (member :image-block (mdv-tags (markdown-doc source))))

(defun mdv-entry ()
  "The item's fence line as the one entry of its block, as 3bmd hands
the line over and md-image-block-line reads it."
  (md-image-block-line *mdv-line*))

(defparameter *mdv-clip* "/p/files/images/mv-01-intro.mp4"
  "The first clip on the fixture's spelling: pp-media inserts into
:images, so a fixture post's fence names /p/files/images/<path>.")

(defun mdv-linked (link &key caption)
  "A `video` fence on the fixture's clip with the LINK and — with
CAPTION — the caption \"Cap\" after the path: the very fence
web/src/markdownImageBlock.test.mjs reads the link cases from."
  (mdv-fence "video"
    (list (format nil "~a~@[ \"~a\"~] ~a" *mdv-clip* caption link))))

(defun mdv-figure (source label &optional caption-row)
  "The video figure the HTML walker draws for a `video` fence with no
width on SOURCE: its aria-label is LABEL, and CAPTION-ROW is the
<figcaption> element, or nothing."
  (format nil
    "<figure class=\"md-video\"><video src=\"~a\" controls preload=\"metadata\" playsinline aria-label=\"~a\"></video>~a</figure>"
    source label (or caption-row "")))

;; ---------------------------------------------------------------------------
;; The info line
;; ---------------------------------------------------------------------------

(test mdv-info-accepted
  (is (equal '(:kind :video :width nil) (md-image-block-info "video" nil)))
  (is (equal '(:kind :video :width 640)
         (md-image-block-info "video 640" nil))))

(test mdv-info-rejected
  (dolist (lang '("Video" "VIDEO" "video-list" "videos" "video px"
                  "video 0640" "video 640 480" "video 640px"))
    (is (null (md-image-block-info lang nil)) "~a" lang))
  ;; a |params tail: 3bmd keeps it apart, micromark folds it into the
  ;; meta, and the grammar has none
  (is (null (md-image-block-info "video 640" "params")))
  (is (null (md-image-block-info "video" "640"))))

;; ---------------------------------------------------------------------------
;; The block rules
;; ---------------------------------------------------------------------------

(test mdv-block-one-source
  (let ((entry (mdv-entry)))
    (is (equal '(:url "/p/files/files/demos/introduction.mp4" :type "files"
                 :path "/demos/introduction.mp4" :name "introduction.mp4"
                 :kind :file :caption "Data UI in 30 seconds" :link nil)
          entry))
    (is (equal (list :kind :video :width 640 :entries (list entry))
          (md-image-block "video 640" nil *mdv-line*)))
    ;; two sources: `video` names exactly one
    (is (null (md-image-block "video 640" nil
               (format nil "~a~%~a" *mdv-line* *mdv-line*))))
    ;; a malformed line
    (is (null (md-image-block "video 640" nil "not a path")))
    ;; an empty body
    (is (null (md-image-block "video 640" nil "")))
    ;; a blank line beside its one source
    (is (equal (list :kind :video :width 640 :entries (list entry))
          (md-image-block "video 640" nil
            (format nil "~%~a~%" *mdv-line*))))
    ;; a source that is not an .mp4 is a block the same: recognition is
    ;; the grammar's, and what a source is the renderer decides
    (let ((block (md-image-block "video" nil "/p/files/images/a.png")))
      (is (eq :video (getf block :kind)))
      (is (equal '(:url "/p/files/images/a.png" :type "images"
                   :path "/a.png" :name "a.png" :kind :image
                   :caption nil :link nil)
            (first (getf block :entries)))))))

;; ---------------------------------------------------------------------------
;; The lift and the recognition matrix
;; ---------------------------------------------------------------------------

;; The recognition matrix: (name surface source). :both is a figure on
;; /p/ and a player in the app; :neither is a code block on both — the
;; same cases, by name, as VIDEO_MATRIX in
;; web/src/markdownImageBlock.test.mjs.
(defparameter *mdv-matrix*
  (let ((block (mdv-fence "video 640" (list *mdv-line*))))
    `(("Both: the first line of a body" :both ,block)
      ("Both: after a blank line that follows a paragraph" :both
        ,(format nil "Para.~%~%~a" block))
      ("Both: a body with CRLF line endings" :both ,(mdv-crlf block))
      ("Neither: the info line Video" :neither
        ,(mdv-fence "Video 640" (list *mdv-line*)))
      ("Neither: the info line video-list" :neither
        ,(mdv-fence "video-list 640" (list *mdv-line*)))
      ("Neither: two sources" :neither
        ,(mdv-fence "video 640" (list *mdv-line* *mdv-line*)))
      ("Neither: a tilde fence" :neither
        ,(format nil "~~~~~~video 640~%~a~%~~~~~~~%" *mdv-line*))
      ("Neither: an indented fence" :neither
        ,(format nil " ```video 640~%~a~% ```~%" *mdv-line*))
      ("Neither: unclosed" :neither
        ,(format nil "```video 640~%~a~%" *mdv-line*)))))

(test mdv-matrix
  (dolist (row *mdv-matrix*)
    (destructuring-bind (name surface source) row
      (let ((draws (mdv-draws source)))
        (is (eq (not (null draws)) (not (eq surface :neither)))
          "~a: ~s" name (markdown-doc source))))))

(test mdv-lift-node
  (let* ((source (format nil "Para.~%~%~a~%~%~%More.~%" *mdv-fence*))
         (doc (markdown-doc source)))
    (is (equal '(:paragraph :image-block :paragraph) (mdv-tags doc)))
    ;; each entry carries the block's width
    (is (equal
           '(:image-block :kind :video :width 640 :entries
             ((:url "/p/files/files/demos/introduction.mp4"
                :type "files" :path "/demos/introduction.mp4"
                :name "introduction.mp4" :kind :file
                :caption "Data UI in 30 seconds" :link nil :width 640)))
          (second doc)))))

;; ---------------------------------------------------------------------------
;; The HTML walker: the video figure
;; ---------------------------------------------------------------------------

(defparameter *mdv-pinned*
  "<figure class=\"md-video\" style=\"width:640px;max-width:100%\"><video src=\"/p/files/files/demos/introduction.mp4\" controls preload=\"metadata\" playsinline width=\"640\" aria-label=\"Data UI in 30 seconds\"></video><figcaption>Data UI in 30 seconds</figcaption></figure>"
  "The item's fence as the public renderer draws it: a native player
  with no script, at the fence's width, its caption under it.")

(test mdv-html-pinned-shapes
  (is (equal *mdv-pinned* (markdown-html *mdv-fence*)))
  ;; the same from a body with CRLF line endings
  (is (equal *mdv-pinned* (markdown-html (mdv-crlf *mdv-fence*))))
  ;; and in a document, between its paragraphs
  (is (equal (format nil "<p>Before.</p>~%~a~%<p>After.</p>" *mdv-pinned*)
         (markdown-html
           (format nil "Before.~%~%~a~%~%After." *mdv-fence*))))
  ;; neither a link nor a caption: no figcaption, and the file name is
  ;; the aria-label
  (is (equal (mdv-figure "/p/files/images/a.mp4" "a.mp4")
         (markdown-html (mdv-fence "video" '("/p/files/images/a.mp4")))))
  ;; no width: no style and no width attribute
  (is (equal (mdv-figure "/p/files/images/a.mp4" "Cap"
               "<figcaption>Cap</figcaption>")
         (markdown-html (mdv-fence "video"
                         '("/p/files/images/a.mp4 \"Cap\""))))))

(test mdv-html-caption-escapes
  ;; HTML in a caption is escaped in the aria-label and in the caption
  ;; row alike — plain, and inside the caption's anchor
  (let ((caption "Says \"quoted\", <tag> & more")
        (escaped "Says &quot;quoted&quot;, &lt;tag&gt; &amp; more")
        (source "/p/files/images/a.mp4"))
    (is (equal (mdv-figure source escaped
                 (format nil "<figcaption>~a</figcaption>" escaped))
           (markdown-html
             (mdv-fence "video"
               (list (format nil "~a \"~a\"" source caption))))))
    (is (equal (mdv-figure source escaped
                 (format nil
                   "<figcaption><a href=\"/p/about/\">~a</a></figcaption>"
                   escaped))
           (markdown-html
             (mdv-fence "video"
               (list (format nil "~a \"~a\" /p/about/" source caption))))))))

(test mdv-html-fallback-card
  ;; a `video` fence naming a file the route does not serve as video —
  ;; a picture, a .mov, an uppercase .MP4 the route refuses, a name with
  ;; no extension — is the file card, exactly render-file-card's string,
  ;; whatever width or link its line gives
  (dolist (source '("/p/files/images/a.png" "/p/files/images/a.mov"
                    "/p/files/images/demos/INTRO.MP4" "/p/files/images/noext"))
    (let ((entry (md-image-block-line source))
          (linked (md-image-block-line
                    (format nil "~a \"Cap\" https://x.example" source))))
      (is (null (getf entry :width)))
      (is (equal (render-file-card entry)
              (markdown-html (mdv-fence "video 320" (list source))))
        "~a" source)
      ;; a block link changes nothing: the card's anchor is the card's
      ;; own, or none
      (is (equal (render-file-card linked)
              (markdown-html (mdv-fence "video 320"
                              (list (format nil "~a \"Cap\" https://x.example"
                                      source)))))
        "~a" source)))
  (is (equal
         "<figure class=\"file\"><span class=\"badge\">PNG</span> a.png<figcaption>Cap</figcaption></figure>"
         (markdown-html
           (mdv-fence "video 200"
             '("/p/files/images/a.png \"Cap\" https://x.example"))))))

;; ---------------------------------------------------------------------------
;; The link rule: the caption row
;; ---------------------------------------------------------------------------

;; (name link kept): the same cases, by name, as VIDEO_LINKS in
;; web/src/markdownImageBlock.test.mjs — every arm of
;; public-url-policy, the walker's one URL policy, which the app's
;; publicLinkPolicy writes once more for a video caption's link.
(defparameter *mdv-links*
  '(("a /p/ path" "/p/about/" t)
    ("a fragment" "#frag" t)
    ("an absolute https URL" "https://x.example/a" t)
    ("an absolute http URL with no path" "http://x.example" t)
    ("an absolute URL in upper case" "HTTP://X.EXAMPLE/a" t)
    ("a mailto address" "mailto:a@b.example" t)
    ("a tel number" "tel:+19194299377" t)
    ("a tel number with separators" "tel:+1-919-429-9377" t)
    ("a tel number with no +" "tel:415.555.0123" t)
    ("a tel number with nothing after the scheme" "tel:" nil)
    ("a tel number with a + alone" "tel:+" nil)
    ("a tel number with a letter in it" "tel:call-me" nil)
    ("a tel number with an extension" "tel:+1;ext=123" nil)
    ("a tel number with the scheme in upper case" "TEL:+19194299377" nil)
    ("a protocol-relative URL" "//x.example/a" nil)
    ("an absolute URL with userinfo" "https://user@x.example/a" nil)
    ("a mailto address with two @" "mailto:a@b@example" nil)
    ("a mailto address with nothing before the @" "mailto:@b.example" nil)
    ("a mailto address with the scheme in upper case" "MAILTO:a@b.example" nil)
    ("a javascript URL" "javascript:alert(1)" nil)
    ("a data URL" "data:text/plain,x" nil)
    ("an ftp URL" "ftp://x.example/" nil)
    ("a file URL" "file:///etc/passwd" nil)
    ("the API's own file URL" "/api/file?type=images&path=/a.png" nil)
    ("the /p prefix alone" "/p" nil)))

;; The kept links that are absolute http(s) URLs: the only ones whose
;; anchor carries target / rel.
(defparameter *mdv-external*
  '("an absolute https URL" "an absolute http URL with no path"
    "an absolute URL in upper case"))

(test mdv-links
  (dolist (row *mdv-links*)
    (destructuring-bind (name link kept) row
      (let* ((external (member name *mdv-external* :test #'string=))
             (target (if external
                       " target=\"_blank\" rel=\"noopener noreferrer\""
                       ""))
             ;; the link sits in the caption row, never around the
             ;; player: with a caption the caption is the anchor's text
             (with-caption (markdown-html (mdv-linked link :caption "Cap")))
             ;; without one the file name is
             (without-caption (markdown-html (mdv-linked link)))
             (expected
               (lambda (text)
                 (if kept
                   (mdv-figure *mdv-clip* text
                     (format nil
                       "<figcaption><a href=\"~a\"~a>~a</a></figcaption>"
                       link target text))
                   (if (string= text "Cap")
                     (mdv-figure *mdv-clip* "Cap"
                       "<figcaption>Cap</figcaption>")
                     (mdv-figure *mdv-clip* text))))))
        (is (equal (funcall expected "Cap") with-caption)
          "~a: ~a" name link)
        (is (equal (funcall expected "mv-01-intro.mp4") without-caption)
          "~a: ~a" name link)
        ;; target / rel exactly when external-link-p holds — the three
        ;; absolute http(s) links and no other (re:scan answers 0 for a
        ;; match at the start, so each side is read as a boolean)
        (is (equal (if external 1 0)
                 (pp-media-count "target=\"_blank\"" with-caption))
          "~a: ~a" name link)
        (is (eq (not (null external))
               (not (null (and kept (external-link-p link)))))
          "~a: ~a" name link)))))

;; ---------------------------------------------------------------------------
;; The plain-text walker, the preview image, the stylesheet
;; ---------------------------------------------------------------------------

(test mdv-plain-captions-only
  ;; the plain-text walkers print a video block's caption, never its path
  (is (equal "Data UI in 30 seconds" (plain-markdown-text *mdv-fence*)))
  ;; an uncaptioned block contributes nothing
  (is (equal ""
         (plain-markdown-text (mdv-fence "video" '("/p/files/images/a.mp4")))))
  ;; in a body the node is one space from its neighbours, as every
  ;; block node is
  (is (equal "Para. Data UI in 30 seconds More."
         (plain-markdown-text
           (format nil "Para.~%~%~a~%More." *mdv-fence*))))
  ;; a block that is not one keeps its lines, as any code block does —
  ;; the path included, because it is code
  (is (equal *mdv-line*
         (plain-markdown-text (mdv-fence "video-list 640" (list *mdv-line*))))))

(test mdv-preview-image
  ;; a video block is never the preview image: an mp4 is not one the
  ;; route serves as an image
  (is (null (md-first-image-url (markdown-doc *mdv-fence*))))
  (is (null (md-first-image-url
              (markdown-doc (mdv-fence "video" '("/p/files/images/a.mp4"))))))
  ;; and not when it names a picture: the page draws that as the file
  ;; card, so it is no picture to preview — where the same picture
  ;; under `image` is the preview, as before
  (is (null (md-first-image-url
              (markdown-doc (mdv-fence "video 320"
                              '("/p/files/images/a.png \"Cap\""))))))
  (is (equal "/p/files/images/a.png"
         (md-first-image-url
           (markdown-doc (mdv-fence "image 320"
                           '("/p/files/images/a.png \"Cap\""))))))
  ;; the picture's URL when an image block follows it
  (is (equal "/p/files/images/a.png"
         (md-first-image-url
           (markdown-doc
             (format nil "~a~%~%~a" *mdv-fence*
               (mdv-fence "image" '("/p/files/images/a.png \"Cap\""))))))))

(test mdv-stylesheet
  (is (search "video{display:block;max-width:100%;height:auto}" +public-style+)))

;; ---------------------------------------------------------------------------
;; On the media-figures-test fixture
;; ---------------------------------------------------------------------------

(in-suite markdown-video-render)

(defparameter *mdv-fixture-figure*
  "<figure class=\"md-video\" style=\"width:640px;max-width:100%\"><video src=\"/p/files/images/mv-01-intro.mp4\" controls preload=\"metadata\" playsinline width=\"640\" aria-label=\"Data UI in 30 seconds\"></video><figcaption>Data UI in 30 seconds</figcaption></figure>"
  "The item's figure with the fixture's spelling — the rows are made
  with pp-media, which inserts into :images — and the item's caption.")

(defun mdv-video-src (html)
  "The src of the first <video> in HTML — read back out of the figure
the page drew, as a browser would read it."
  (let* ((marker "<video src=\"")
         (start (search marker html)))
    (when start
      (let ((from (+ start (length marker))))
        (subseq html from (position #\" html :start from))))))

(test mdv-record-page
  (let ((image (pp-media "/mv-01-intro.mp4"))
        (post (pp-media-post "Video post"
                :body (format nil "Before the film.~%~%~a~%~%~%After the film."
                        (mdv-fence "video 640"
                          (list "/p/files/images/mv-01-intro.mp4 \"Data UI in 30 seconds\""))))))
    (unwind-protect
        (let* ((html (pp-media-page "Video post"))
               (head (subseq html 0 (search "</head>" html)))
               (src (mdv-video-src html))
               (stored (pp-file-bytes (fs-path :images "/mv-01-intro.mp4"))))
          ;; the figure — the item's, at the fixture's path — between
          ;; the paragraphs
          (is (search
                (format nil "<p>Before the film.</p>~%~a~%<p>After the film.</p>"
                  *mdv-fixture-figure*)
                html)
            "the figure is not between the paragraphs: ~a" html)
          (is (= 1 (pp-media-count "<video" html)))
          ;; the description is the captions, never the path
          (is (search "<meta name=\"description\" content=\"Before the film. Data UI in 30 seconds After the film.\">"
                html)
            "description: ~a" html)
          ;; the head names neither the block's file nor an image from it
          (is (null (search "mv-01-intro.mp4" head)))
          (is (null (search "og:image" html)))
          (is (null (gethash "image" (pp-media-json-ld html))))
          ;; over HTTP: 200, under the policy that admits same-origin media
          (let ((r (pp-http (format nil "/p/posts/~a" post))))
            (is (equal 200 (getf r :code)))
            (is (equal
                   "default-src 'none'; img-src 'self'; media-src 'self'; style-src 'unsafe-inline'; base-uri 'none'; form-action 'none'"
                   (pp-http-header r "Content-Security-Policy")))
            (is (search "<video " (pp-http-text r))))
          ;; the src the page rendered, fetched with a Range: the public
          ;; row answers 206 and the first four bytes
          (is (equal "/p/files/images/mv-01-intro.mp4" src))
          (let ((r (pp-http src :headers '(("Range" . "bytes=0-3")))))
            (is (equal 206 (getf r :code)))
            (is (equal (format nil "bytes 0-3/~a" (length stored))
                   (pp-http-header r "Content-Range")))
            (is (equalp (subseq stored 0 4) (getf r :body)))))
      (be-delete :posts post "admin")
      (be-delete :images image "admin"))))

(test mdv-feed
  (let ((post (pp-media-post "Feed video post"
               :body (mdv-fence "video"
                       (list "/p/files/images/mv-01-intro.mp4 \"Data UI in 30 seconds\"")))))
    (unwind-protect
        (let ((xml (render-feed :posts :origin *pp-origin*))
              (descriptions nil))
          ;; the player rides <content:encoded>
          (is (search "<video src=\"/p/files/images/mv-01-intro.mp4\" controls preload=\"metadata\" playsinline aria-label=\"Data UI in 30 seconds\"></video>"
                xml)
            "no player in the feed: ~a" xml)
          ;; and the description is the caption, never the path
          (loop with start = 0
            for s = (search "<description>" xml :start2 start)
            while s
            do (let ((e (search "</description>" xml :start2 s)))
                 (push (subseq xml (+ s (length "<description>")) e)
                   descriptions)
                 (setf start e)))
          (is (member "Data UI in 30 seconds" descriptions :test #'string=)
            "~a" descriptions)
          (is (null (some (lambda (d) (search "mv-01-intro.mp4" d))
                       descriptions))
            "~a" descriptions))
      (be-delete :posts post "admin"))))

(test mdv-private-video
  ;; the renderer never authorizes: a private mp4 is a player on the
  ;; public page and a 404 at fetch. The private row exists and differs
  ;; from the public one by its roles alone, so its 404 is the privacy
  ;; check's answer and not a missing type's.
  (let ((public (pp-media "/mv-01-intro.mp4"))
        (private (pp-media "/mv-02-private.mp4" :roles nil))
        (post (pp-media-post "Private video post"
                :body (mdv-fence "video"
                        (list "/p/files/images/mv-02-private.mp4 \"A private film\"")))))
    (unwind-protect
        (let* ((html (pp-media-page "Private video post"))
               (src (mdv-video-src html)))
          (is (equal "/p/files/images/mv-02-private.mp4" src))
          (is (search "aria-label=\"A private film\"" html))
          ;; the two rows are the same file to the reader the route
          ;; serves, and differ only in who may read them
          (multiple-value-bind (path reason)
              (authorized-file-path :images "/mv-02-private.mp4" "admin")
            (is-true (and path (null reason))))
          (multiple-value-bind (path reason)
              (authorized-file-path :images "/mv-02-private.mp4" *guest-user*)
            (is (null path))
            (is (eq :forbidden reason)))
          ;; a 404 over HTTP, plain and with a Range, and at the route
          (is (equal 404 (getf (pp-http src) :code)))
          (is (equal 404
                 (getf (pp-http src :headers '(("Range" . "bytes=0-3"))) :code)))
          (is (equal 404 (first (pp-route :get src))))
          ;; the public row's src beside it is 200 at the route, and a
          ;; path with no row is 404
          (is (equal 200
                 (first (pp-route :get "/p/files/images/mv-01-intro.mp4"))))
          (is (equal 404 (first (pp-route :get "/p/files/images/mv-none.mp4")))))
      (be-delete :posts post "admin")
      (be-delete :images private "admin")
      (be-delete :images public "admin"))))

(test mdv-mp4-in-image-block
  ;; the whitelist's consequence, pinned: an mp4 under `image` is a file
  ;; the route does not serve as an image — the file card with its
  ;; anchor, exactly the PDF's treatment — and never a player
  (let ((post (pp-media-post "Image block mp4 post"
               :body (mdv-fence "image"
                       (list "/p/files/images/mv-01-intro.mp4 \"Cap\"")))))
    (unwind-protect
        (let ((html (pp-media-page "Image block mp4 post")))
          (is (search "<figure class=\"file\"><span class=\"badge\">MP4</span> <a href=\"/p/files/images/mv-01-intro.mp4\" target=\"_blank\" rel=\"noopener noreferrer\">mv-01-intro.mp4</a><figcaption>Cap</figcaption></figure>"
                html)
            "no file card: ~a" html)
          (is (null (search "<video" html))))
      (be-delete :posts post "admin"))))

;; ---------------------------------------------------------------------------
;; The public file route: mp4 and byte ranges
;; ---------------------------------------------------------------------------

(in-suite markdown-video-route)

(test mdv-file-kind
  (is (equal "video/mp4" (public-file-content-type "/a.mp4")))
  (is (eq :file (public-file-kind "/a.mp4")))
  (is-true (public-video-p "/a.mp4"))
  (dolist (path '("/a.MP4" "/a.mov" "/a.png" "/noext"))
    (is (null (public-video-p path)) "~a" path))
  ;; an mp4 is still :file: the file card's kind, never an image's
  (is (eq :image (public-file-kind "/a.png")))
  (is (null (public-file-kind "/a.mov"))))

(test mdv-byte-range
  (labels ((range (header &optional (length 20001))
             (multiple-value-list (public-byte-range header length))))
    ;; nothing to serve: the full 200
    (dolist (header (list nil "items=0-1" "bytes=0-1,3-4" "bytes=-"
                          "bytes=0-3 " (format nil "bytes=0-3~a" #\Newline)
                          "bytes=0-3-4" "bytes==0-3" 42 :bytes))
      (is (equal '(nil nil) (range header)) "~s" header))
    ;; a length that is not a positive integer
    (is (equal '(nil nil) (range "bytes=0-3" 0)))
    (is (equal '(nil nil) (range "bytes=0-3" -1)))
    (is (equal '(nil nil) (range "bytes=0-3" nil)))
    (is (equal '(nil nil) (range "bytes=0-3" 10.0)))
    ;; the three served shapes
    (is (equal '(0 3) (range "bytes=0-3")))
    (is (equal '(19999 20000) (range "bytes=19999-")))
    (is (equal '(19951 20000) (range "bytes=-50")))
    ;; the unit in either case
    (is (equal '(0 3) (range "BYTES=0-3")))
    (is (equal '(0 3) (range "Bytes=0-3")))
    ;; a last position past the end is clamped
    (is (equal '(19999 20000) (range "bytes=19999-99999")))
    (is (equal '(0 20000) (range "bytes=0-99999")))
    ;; a suffix longer than the file is the whole file
    (is (equal '(0 20000) (range "bytes=-99999")))
    ;; a range across the streaming loop's buffer boundary
    (is (equal '(8190 8200) (range "bytes=8190-8200")))
    ;; the first byte, the last byte, one byte
    (is (equal '(0 0) (range "bytes=0-0")))
    (is (equal '(20000 20000) (range "bytes=20000-20000")))
    ;; unsatisfiable: a first position at the length, a last position
    ;; below the first, a suffix of 0
    (dolist (header '("bytes=20001-" "bytes=20001-20001" "bytes=3-0"
                      "bytes=-0" "bytes=20000-19999"))
      (is (equal '(:unsatisfiable nil) (range header)) "~a" header))))

(defparameter *mdv-long-size* 20000
  "The characters of the long clip's data string. th-make-file adds a
newline, so the file is one byte longer and every length is read from
the file.")

(defun mdv-long-data ()
  "20,000 printable characters whose position each byte tells: the
last decimal digit of its offset."
  (with-output-to-string (s)
    (loop for i from 0 below *mdv-long-size*
      do (write-char (digit-char (mod i 10)) s))))

(defun mdv-long-bytes (start end)
  "The bytes the long clip's data string puts from START to END,
inclusive, by position."
  (coerce (loop for i from start to end collect (+ 48 (mod i 10)))
    '(vector (unsigned-byte 8))))

(defun mdv-with-files (fn)
  "Make the video files the route tests read — the long public clip,
  a private clip, and two the route refuses — run FN, and delete them:
  each test leaves the fixture as it found it."
  (let ((ids (list (pp-media "/mv-03-long.mp4" :data (mdv-long-data))
                   (pp-media "/mv-02-private.mp4" :roles nil)
                   (pp-media "/mv-04-clip.mov" :data "mov bytes")
                   (pp-media "/mv-05-upper.MP4" :data "upper bytes"))))
    (unwind-protect
        (funcall fn)
      (dolist (id ids)
        (be-delete :images id "admin")))))

(defparameter *mdv-long-url* "/p/files/images/mv-03-long.mp4")

(test mdv-route-file
  (mdv-with-files
    (lambda ()
      (let ((r (pp-route :get *mdv-long-url*)))
        (is (equal 200 (first r)))
        (is (equal "bytes" (pp-header (second r) "Accept-Ranges")))
        (is (equal "public, max-age=3600"
               (pp-header (second r) "Cache-Control")))
        (is (equal "nosniff"
               (pp-header (second r) "X-Content-Type-Options")))
        (is (equal "video/mp4" (getf (third r) :content-type)))
        (is (eq :file (fourth r))))
      ;; HEAD runs the GET path
      (let ((r (pp-route :head *mdv-long-url*)))
        (is (equal 200 (first r)))
        (is (equal "bytes" (pp-header (second r) "Accept-Ranges")))
        (is (equal "video/mp4" (getf (third r) :content-type))))
      ;; a private row, a missing path, a .mov and an uppercase .MP4
      (dolist (path '("/p/files/images/mv-02-private.mp4"
                      "/p/files/images/mv-none.mp4"
                      "/p/files/images/mv-04-clip.mov"
                      "/p/files/images/mv-05-upper.MP4"))
        (is (equal 404 (first (pp-route :get path))) "~a" path)))))

(test mdv-http-file
  (mdv-with-files
    (lambda ()
      (let* ((stored (pp-file-bytes (fs-path :images "/mv-03-long.mp4")))
             (length (length stored))
             (slice (lambda (start end) (subseq stored start (1+ end)))))
        ;; th-make-file adds its newline: one byte more than the string,
        ;; and it is the file's
        (is (= (1+ *mdv-long-size*) length))
        (is (equal 10 (aref stored (- length 1))))
        (is (equalp (mdv-long-bytes 0 99) (subseq stored 0 100)))
        ;; no Range: the full 200
        (let ((r (pp-http *mdv-long-url*)))
          (is (equal 200 (getf r :code)))
          (is (equal "video/mp4" (pp-http-header r "Content-Type")))
          (is (equal "bytes" (pp-http-header r "Accept-Ranges")))
          (is (equal "nosniff" (pp-http-header r "X-Content-Type-Options")))
          (is (equal "public, max-age=3600"
                 (pp-http-header r "Cache-Control")))
          (is (null (pp-http-header r "Last-Modified")))
          (is (equal (write-to-string length)
                 (pp-http-header r "Content-Length")))
          (is (null (pp-http-header r "Content-Range")))
          (is (equalp stored (getf r :body))))
        (flet ((ranged (header)
                 (pp-http *mdv-long-url* :headers `(("Range" . ,header)))))
          (let ((r (ranged "bytes=0-3")))
            (is (equal 206 (getf r :code)))
            (is (equalp (funcall slice 0 3) (getf r :body)))
            (is (= 4 (length (getf r :body))))
            (is (equal (format nil "bytes 0-3/~a" length)
                   (pp-http-header r "Content-Range")))
            (is (equal "4" (pp-http-header r "Content-Length")))
            (is (equal "video/mp4" (pp-http-header r "Content-Type")))
            (is (equal "bytes" (pp-http-header r "Accept-Ranges")))
            (is (equal "public, max-age=3600"
                   (pp-http-header r "Cache-Control")))
            (is (equal "nosniff"
                   (pp-http-header r "X-Content-Type-Options"))))
          ;; to the end of the file, and from it
          (let ((r (ranged "bytes=100-")))
            (is (equal 206 (getf r :code)))
            (is (= (- length 100) (length (getf r :body))))
            (is (equalp (funcall slice 100 (1- length)) (getf r :body)))
            (is (equal (format nil "bytes 100-~a/~a" (1- length) length)
                   (pp-http-header r "Content-Range"))))
          (let ((r (ranged "bytes=-50")))
            (is (equal 206 (getf r :code)))
            (is (equalp (funcall slice (- length 50) (1- length))
                   (getf r :body)))
            (is (equal (format nil "bytes ~a-~a/~a" (- length 50) (1- length) length)
                   (pp-http-header r "Content-Range"))))
          ;; across the streaming loop's 8192-byte buffer boundary:
          ;; eleven bytes, the eleventh of them the newline
          (let ((r (ranged "bytes=8190-8200")))
            (is (equal 206 (getf r :code)))
            (is (= 11 (length (getf r :body))))
            (is (equalp (funcall slice 8190 8200) (getf r :body)))
            (is (equal "bytes 8190-8200/20001"
                   (pp-http-header r "Content-Range"))))
          ;; a clamped end, and a suffix longer than the file
          (let ((r (ranged "bytes=19990-99999")))
            (is (equal 206 (getf r :code)))
            (is (equalp (funcall slice 19990 20000) (getf r :body))))
          (let ((r (ranged "bytes=-99999")))
            (is (equal 206 (getf r :code)))
            (is (equalp stored (getf r :body)))
            (is (equal "bytes 0-20000/20001"
                   (pp-http-header r "Content-Range"))))
          ;; unsatisfiable: the first position at the length, and a
          ;; last position below the first
          (dolist (header '("bytes=20001-" "bytes=3-0"))
            (let ((r (ranged header)))
              (is (equal 416 (getf r :code)) "~a" header)
              (is (equal "bytes */20001" (pp-http-header r "Content-Range"))
                "~a" header)
              (is (equal "no-store" (pp-http-header r "Cache-Control"))
                "~a" header)
              (is (equal "Range not satisfiable" (pp-http-text r))
                "~a" header)))
          ;; a multi-range and an empty range: the full 200
          (dolist (header '("bytes=0-1,3-4" "bytes=-"))
            (let ((r (ranged header)))
              (is (equal 200 (getf r :code)) "~a" header)
              (is (null (pp-http-header r "Content-Range")) "~a" header)
              (is (equalp stored (getf r :body)) "~a" header)))
          ;; HEAD with a Range is the full 200's headers — RFC 9110
          ;; §14.2 — and no body
          (let ((r (pp-http *mdv-long-url* :method :head
                       :headers '(("Range" . "bytes=0-3")))))
            (is (equal 200 (getf r :code)))
            (is (equal "video/mp4" (pp-http-header r "Content-Type")))
            (is (equal (write-to-string length)
                   (pp-http-header r "Content-Length")))
            (is (equal "bytes" (pp-http-header r "Accept-Ranges")))
            (is (null (pp-http-header r "Content-Range")))
            (is (zerop (length (getf r :body))))))))))

(test mdv-http-api-file
  ;; the app surface's bytes contract: /api/file is Hunchentoot's
  ;; static-file handler, untouched by this item and here only pinned
  (mdv-with-files
    (lambda ()
      (let* ((token (login-and-get-token "admin" *admin-password*))
             (url (format nil "/api/file?type=images&path=/mv-03-long.mp4&token=~a"
                    token))
             (r (pp-http url)))
        (is (equal 200 (getf r :code)))
        (is (equal "video/mp4" (pp-http-header r "Content-Type")))
        (is (equal "bytes" (pp-http-header r "Accept-Ranges")))
        (is (= (1+ *mdv-long-size*) (length (getf r :body))))
        (let ((r (pp-http url :headers '(("Range" . "bytes=0-3")))))
          (is (equal 206 (getf r :code)))
          (is (= 4 (length (getf r :body)))))))))
