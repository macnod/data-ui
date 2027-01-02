(in-package :data-ui)

;; Public pages tests (todo "Bot-crawlable public pages", children
;; 1-2). Child 1: the renderer pins, called directly against the
;; seeded public-pages-test fixture. Child 2 adds the public-route
;; and live HTTP tests below. The fixture's buttons resolve :test-sync
;; / :test-async from the registry, so action-tests.lisp must load
;; before set-model (run-public-pages-tests does that).

(defparameter *pp-origin* "http://public-pages.test")

(defun pp-image (logical-path &key (roles '("public"))
                  (data "fake image bytes"))
  "Create an images row the way an upload would (th-make-file +
be-insert with the file token). Returns the row id."
  (let ((token (th-make-file :images logical-path
                 :data-string data)))
    (be-insert :images
      (list (path-field :images) logical-path :user "admin")
      "admin" :roles roles :file-token token)))

(defun pp-post (title &key roles (body "Post body.")
                        (featured :true) (rating 3)
                        (tags nil) (cover nil)
                        (api-key "SECRET-API-KEY-7f3a")
                        (internal-note "HIDDEN-NOTE-do-not-publish"))
  "Insert a post with the secret-looking excluded values by default,
so the exclusion tests cannot pass vacuously. Returns the row id."
  (let ((data (append `(:title ,title :body ,body)
                  (when cover `(:cover ,cover))
                  (when featured `(:featured ,featured))
                  `(:rating ,rating)
                  (when tags `(:tags ,tags))
                  `(:author "admin" :api-key ,api-key
                    :internal-note ,internal-note))))
    (if roles
      (be-insert :posts data "admin" :roles roles)
      (be-insert :posts data "admin"))))

(defun pp-comment (body post-title &key (roles nil)
                                    (note "visible note"))
  (let ((data `(:user "admin" :body ,body :post ,post-title
                :secret "COMMENT-SECRET" :note ,note)))
    (if roles
      (be-insert :comments data "admin" :roles roles)
      (be-insert :comments data "admin"))))

(defun pp-seed ()
  "Seed the public-pages-test fixture. Public rows carry the public
role; one post is a draft (no roles); one post has 25 public comments
plus 1 private one; one post has no comments and a NULL :featured;
one image row is private; a :mine row and a :links row carry the
public role. Returns a plist of ids."
  (be-insert :tags '(:name "lisp") "admin" :roles '("public"))
  (be-insert :tags '(:name "web") "admin" :roles '("public"))
  (pp-image "/pp-cover-one.png")
  (pp-image "/pp-cover-two.png")
  (pp-image "/pp-cover-private.png" :roles '("comments-user"))
  (let* ((body "# The first post

Some *markdown* with a table:

| a | b |
|---|:-:|
| 1 | 2 |

> a quote

A [link](https://example.com/x) and an image.")
         (commented (pp-post "Post with comments" :roles '("public")
                      :body body
                      :cover "/pp-cover-one.png"
                      :featured :true :rating 4
                      :tags '("lisp" "web")))
         (lonely (pp-post "Post with no comments" :roles '("public")
                    :body "A quiet post."
                    :cover "/pp-cover-two.png"
                    :featured nil
                    :rating 2 :tags '("web")))
         (false-post (pp-post "Post with false featured"
                        :roles '("public")
                        :body "Third post."
                        :featured :false)))
    ;; 25 public comments + 1 private on the commented post
    (loop for i from 1 to 25
      do (pp-comment (format nil "Public comment ~d *body*" i)
           "Post with comments" :roles '("public")))
    (pp-comment "Private comment" "Post with comments")
    ;; the draft
    (pp-post "Draft post" :body "Draft body.")
    ;; :mine and :links rows with the public role
    (be-insert :mine '(:note "mine note") "admin"
      :roles '("public"))
    (be-insert :links
      `(:first "Post with comments" :second "Post with no comments")
      "admin" :roles '("public"))
    (list :commented commented
      :lonely lonely
      :false-post false-post)))

(defun pp-ids ()
  "Convenient id lookups for tests: fresh queries, so tests stay
order-independent."
  (list
    :commented (be-id :posts
                  '((:posts :title :eq "Post with comments")) "admin")
    :lonely (be-id :posts
                '((:posts :title :eq "Post with no comments")) "admin")
    :false-post (be-id :posts
                   '((:posts :title :eq "Post with false featured"))
                   "admin")
    :draft (be-id :posts '((:posts :title :eq "Draft post")) "admin")
    :comment (be-id :comments
                '((:comments :body :eq "Public comment 1 *body*"))
                "admin")
    ;; :links: both fields read the same posts.title display alias
    ;; (the two-targets-one-type suppression case), so a display
    ;; filter cannot address the row — take the only row's id.
    :links (getf (car (getf (be-list :links "admin") :records)) :id)
    :mine (be-id :mine '((:mine :note :eq "mine note")) "admin")))

(def-suite public-pages-suite
  :description "Public pages renderer tests (child 1)")

(in-suite public-pages-suite)

(test pp-guest-off-publishes-nothing
  (let ((*top-level-settings*
          (list* :guest-allowed nil *top-level-settings*)))
    (is (null (public-types)))
    (is (null (render-root-index :origin *pp-origin*)))
    (is (null (render-type-index :posts :origin *pp-origin*)))
    (is (null (render-record-document :posts (getf (pp-ids) :commented)
                  :origin *pp-origin*)))
    (is (null (render-feed :posts :origin *pp-origin*)))
    (is (null (render-sitemap :origin *pp-origin*)))))

(test pp-root-index-shape
  (let ((html (render-root-index :origin *pp-origin*)))
    (is (stringp html))
    (is (search "Public Pages Test" html))
    (is (null (search "Nothing is published yet" html)))
    (is (search "/p/posts/" html))
    (is (search "/p/comments/" html))
    (is (search "/p/tags/" html))
    (is (search "Open in app" html))
    ;; no entries for ineligible types
    (is (null (search "/p/notes/" html)))
    (is (null (search "/p/private/" html)))
    (is (null (search "/p/mine/" html)))
    (is (null (search "/p/images/" html)))
    (is (null (search "/p/directories/" html)))))

(test pp-styling-chrome
  "Styling slots reach the public pages end to end: the banner
markup in the site header's h1, the footer markup in the site
footer's slot div. Rows are deleted after — the suite's other
tests assert the default chrome."
  (let ((bid (be-insert :styling
                '(:name "banner" :value "<strong>PP Banner</strong>")
                "admin"))
        (fid (be-insert :styling
                '(:name "footer" :value "<em>PP Footer</em>")
                "admin")))
    (unwind-protect
        (let ((html (render-root-index :origin *pp-origin*)))
          (is (search "<h1 class=\"site\"><strong>PP Banner</strong></h1>"
                html))
          (is (search "<div class=\"slot\"><em>PP Footer</em></div>" html)))
      (be-delete :styling bid "admin")
      (be-delete :styling fid "admin"))))

(test pp-type-index-shape
  (let ((html (render-type-index :posts :origin *pp-origin*))
         (ids (pp-ids)))
    (is (stringp html))
    (is (search "Posts" html))
    ;; page description rendered
    (is (search "Everything the" html))
    ;; public posts listed, draft not
    (is (search "Post with comments" html))
    (is (search "Post with no comments" html))
    (is (null (search "Draft post" html)))
    ;; the record URLs point at uuids
    (is (search (getf ids :commented) html))
    ;; feed autodiscovery
    (is (search "<link rel=\"alternate\" type=\"application/rss+xml\""
                 html))
    (is (search "http://public-pages.test/p/posts/rss.xml" html))))

(test pp-record-document-shape
  (let* ((ids (pp-ids))
         (html (render-record-document :posts (getf ids :commented)
                   :origin *pp-origin*)))
    (is (stringp html))
    ;; h1 title, meta line with date and author
    (is (search "<h1>Post with comments</h1>" html))
    (is (search "<span class=\"author\">admin</span>" html))
    (is (search "<time datetime=" html))
    ;; markdown body: table with alignment, blockquote, link
    (is (search "<th align=\"center\">b</th>" html))
    (is (search "<blockquote>" html))
    (is (search "<a href=\"https://example.com/x\" target=\"_blank\"" html))
    ;; dl: Yes, precision number; tags run
    (is (search "<dt>Featured</dt><dd>Yes</dd>" html))
    (is (search "<dt>Rating</dt><dd>4.0</dd>" html))
    (is (search "<dt>Tags</dt><dd>lisp, web</dd>" html))
    ;; head: canonical, og tags, article times, feed, style
    (is (search "<link rel=\"canonical\" href=\"http://public-pages.test/p/posts/"
                 html))
    (is (search "property=\"og:type\" content=\"article\"" html))
    (is (search "property=\"og:site_name\" content=\"Public Pages Test\""
                 html))
    (is (search "property=\"og:image\" content=\"http://public-pages.test/p/files/"
                 html))
    (is (search "article:published_time\" content=" html))
    ;; the article times are the row's own: the year is today's, read
    ;; from the clock (a hardcoded one fails on New Year's Day)
    (is (search (multiple-value-bind (sec min hour date month year)
                    (decode-universal-time (get-universal-time) 0)
                  (declare (ignore sec min hour date month))
                  (format nil "~d-" year))
          html))
    (is (search "<style>" html))
    ;; Open in app href with the record grammar
    (is (search (format nil "/#/app?type=posts&amp;id=~a"
                  (getf ids :commented))
                 html))
    ;; no script other than the JSON-LD block
    (is (= 1 (length (re:all-matches-as-strings "<script" html))))
    (is (search "<script type=\"application/ld+json\">" html))))

(test pp-json-ld-block
  (let* ((ids (pp-ids))
         (html (render-record-document :posts (getf ids :commented)
                   :origin *pp-origin*))
         (start (search "<script type=\"application/ld+json\">" html))
         (json (and start
                 (subseq html
                   (+ start (length
                              "<script type=\"application/ld+json\">"))
                   (search "</script>" html :from-end t))))
         (obj (and json (y:parse json))))
    (is-true json)
    (is (null (search "<" json)))
    (is (equal "BlogPosting" (gethash "@type" obj)))
    (is (equal "Post with comments" (gethash "headline" obj)))
    (is (search (getf ids :commented) (gethash "url" obj)))
    (is (search "datePublished" json))
    (is (equal "admin"
            (gethash "name" (gethash "author" obj))))))

(test pp-json-ld-escapes-script-closer
  ;; a headline containing </script> survives as \u003c/script> inside
  ;; the JSON-LD block; the block's own closing tag is the page's
  ;; only </script>
  (let* ((id (be-insert :posts
                `(:title "Before</script>After" :body "b"
                   :featured :true :rating 1 :author "admin"
                   :api-key "k" :internal-note "n")
                "admin" :roles '("public")))
         (html (render-record-document :posts id
                  :origin *pp-origin*))
         (start (search "<script type=\"application/ld+json\">" html))
         (json (and start
                 (subseq html
                   (+ start (length
                              "<script type=\"application/ld+json\">"))
                   (search "</script>" html :from-end t))))
         (close-count
           (length (re:all-matches-as-strings "</script>" html))))
    (unwind-protect
        (progn
          (is (search "Before" json))
          (is (search "\\u003c/script>After" json))
          ;; one </script> total: the block's own closer
          (is (= 1 close-count)))
      (be-delete :posts id "admin"))))

(test pp-draft-and-missing-rows
  (let ((ids (pp-ids)))
    (is (null (render-record-document :posts (getf ids :draft)
                  :origin *pp-origin*)))
    (is (null (render-record-document :posts
                  (u:uuid) :origin *pp-origin*)))))

(test pp-comment-page
  (let* ((ids (pp-ids))
         (html (render-record-document :comments (getf ids :comment)
                   :origin *pp-origin*))
         (post-id (getf ids :commented)))
    (is (stringp html))
    ;; no identity: title is the first line of the body, plain
    (is (search "Public comment 1" html))
    (is (null (search "*body*" html)))
    ;; the post FK renders as an anchor containing the post uuid
    (is (search
          (format nil "<a href=\"/p/posts/~a\">" post-id) html))
    ;; the :user FK renders as text, not a link to a /p/users page
    (is (search "<dt>Author</dt><dd>admin</dd>" html))
    (is (null (search "/p/users/" html)))
    ;; :note projects; :secret does not
    (is (search "visible note" html))
    (is (null (search "COMMENT-SECRET" html)))))

(test pp-child-region
  (let* ((ids (pp-ids))
         (html (render-record-document :posts (getf ids :commented)
                   :origin *pp-origin*))
         (lonely (render-record-document :posts (getf ids :lonely)
                    :origin *pp-origin*)))
    ;; all 25 public comments, oldest first, private excluded
    (is (search "Comments" html))
    (is (search "Public comment 1" html))
    (is (search "Public comment 25" html))
    (is (null (search "Private comment" html)))
    (let ((p1 (search "Public comment 1" html))
           (p25 (search "Public comment 25" html)))
      (is (< p1 p25)))
    ;; the user-read-type-ids fix: still 25 with a tiny page size
    (let ((a:*default-page-size* 5))
      (is (= 25
              (length (guest-records :comments
                         :filters `((:comments :post :fk-eq
                                      ,(getf ids :commented)))
                         :sort '(:created-at :asc)))))) 
    ;; a post with no comments has no region
    (is (null (search "class=\"children\"" lonely)))))

(test pp-public-view-field-keys
  ;; :posts — the second filter drops :id, the password, the hidden
  ;; widget, the file, the button, and the timestamps, in View-form
  ;; order
  (is (equal '(:title :body :cover :featured :rating :tags :author)
          (public-view-field-keys :posts)))
  ;; :comments — the View-form list minus :id
  (is (equal '(:user :body :post :note :moderate-status)
          (public-view-field-keys :comments))))

(test pp-secrets-never-render
  (let* ((ids (pp-ids))
         (record (render-record-document :posts (getf ids :commented)
                    :origin *pp-origin*))
         (index (render-type-index :posts :origin *pp-origin*))
         (feed (render-feed :posts :origin *pp-origin*))
         (sitemap (render-sitemap :origin *pp-origin*)))
    (dolist (doc (list record index feed sitemap))
      (is (null (search "SECRET-API-KEY-7f3a" doc)))
      (is (null (search "HIDDEN-NOTE-do-not-publish" doc)))
      (is (null (search "COMMENT-SECRET" doc)))
      ;; the button and its status companion never render as fields
      ;; ("Publish" alone would match datePublished in the JSON-LD)
      (is (null (search "<dt>Publish" doc)))
      (is (null (search "publish-status" doc))))))

(test pp-nullable-boolean-rows
  (let* ((ids (pp-ids))
         (lonely-html (render-record-document :posts (getf ids :lonely)
                         :origin *pp-origin*))
         (true-html (render-record-document :posts (getf ids :commented)
                        :origin *pp-origin*))
         (false-html (render-record-document :posts (getf ids :false-post)
                         :origin *pp-origin*)))
    ;; NULL renders no row (the view-result fix keeps :null as :null)
    (is (null (search "<dt>Featured</dt>" lonely-html)))
    (is (search "<dt>Featured</dt><dd>Yes</dd>" true-html))
    (is (search "<dt>Featured</dt><dd>No</dd>" false-html))))

(test pp-view-result-null-boolean
  ;; Plan 01 step 4b pin, amended: a NULL boolean no longer reads as
  ;; :true (the old (if value :true :false) turned SQL NULL true).
  ;; It reads as nil — the same :null-collapse (aggregate-values'
  ;; value-or-nil) every other nullable column type goes through —
  ;; and the renderer's no-row promise holds on that nil.
  (let* ((ids (pp-ids))
         (null-rec (getf (be-rec (getf ids :lonely) "admin"
                            :form :view-form :type-key :posts)
                      :record))
         (true-rec (getf (be-rec (getf ids :commented) "admin"
                            :form :view-form :type-key :posts)
                      :record))
         (false-rec (getf (be-rec (getf ids :false-post) "admin"
                             :form :view-form :type-key :posts)
                       :record)))
    (is (null (getf null-rec :featured)))
    (is (equal :true (getf true-rec :featured)))
    (is (equal :false (getf false-rec :featured)))))

(test pp-direct-call-eligibility
  (let ((ids (pp-ids)))
    ;; :mine is scoped: nil even though the row carries the role
    (is (null (render-record-document :mine (getf ids :mine)
                  :origin *pp-origin*)))
    (is (null (guest-records :mine)))
    (is (null (render-type-index :mine :origin *pp-origin*)))
    ;; :private has no public type role: nil even after a row-level
    ;; public grant (removed in cleanup)
    (let ((id (be-insert :private '(:note "p") "admin")))
      (a:add-resource-role *rbac* (id-to-resource-name id) "public")
      (unwind-protect
          (progn
            (is (null (render-record-document :private id
                           :origin *pp-origin*)))
            (is (null (guest-records :private)))
            (is (null (render-type-index :private
                           :origin *pp-origin*))))
        (a:remove-resource-role *rbac*
          (id-to-resource-name id) "public")
        (be-delete :private id "admin")))))

(test pp-links-render-text
  (let* ((ids (pp-ids))
         (html (render-record-document :links (getf ids :links)
                   :origin *pp-origin*)))
    (is (stringp html))
    ;; two singular targets to one type: suppression keeps them text
    ;; (the display value itself is ambiguous — both fields read the
    ;; same posts.title alias — which is the point of the fixture)
    (is (search "<dt>First</dt><dd>" html))
    (is (search "<dt>Second</dt><dd>" html))
    ;; no FK anchors in the relations dl (the footer's own type
    ;; index links are not FK links)
    (is (null (search "<dd><a href=\"/p/posts/" html)))))

(test pp-cover-image-url
  ;; bind *doc-root* to a nonexistent directory: the renderer never
  ;; touches the filesystem
  (let* ((ids (pp-ids))
         (*doc-root* "/nonexistent-doc-root/"))
    (declare (ignorable *doc-root*))
    (let ((html (render-record-document :posts (getf ids :commented)
                   :origin *pp-origin*)))
      (is (search "<img src=\"/p/files/images/pp-cover-one.png\""
                   html))
      (is (null (search "/api/file" html)))
      (is (search "og:image\" content=\"http://public-pages.test/p/files/images/pp-cover-one.png\""
                   html)))))

(test pp-private-image-path-still-emitted
  ;; the renderer does not authorize files; a private image's path
  ;; appears when the author put it on a public record (the route is
  ;; the gate)
  (let* ((id (pp-post "Private cover post" :roles '("public")
                 :body "b" :cover "/pp-cover-private.png")))
    (unwind-protect
        (let ((html (render-record-document :posts id
                       :origin *pp-origin*)))
          (is (search "/p/files/images/pp-cover-private.png" html)))
      (be-delete :posts id "admin"))))

(test pp-timestamps-match-admin-read
  (let* ((ids (pp-ids))
         (id (getf ids :commented))
         (wrappers (guest-records :posts :sort '(:created-at :desc)))
         (wrapper (find id wrappers
                     :key (lambda (w) (getf (getf w :record) :id))
                     :test #'equal))
         (admin (getf (be-rec id "admin"
                        :form :update-form :type-key :posts)
                   :record)))
    (is-true wrapper)
    (is (re:scan *timestamp-regex* (getf wrapper :created-at)))
    (is (equal (getf admin :created-at) (getf wrapper :created-at)))
    (is (equal (getf admin :updated-at) (getf wrapper :updated-at)))))

(test pp-sitemap-shape
  (let* ((ids (pp-ids))
         (xml (render-sitemap :origin *pp-origin*)))
    (is (search "xmlns=\"http://www.sitemaps.org/schemas/sitemap/0.9\""
                 xml))
    (is (search "<loc>http://public-pages.test/p/</loc>" xml))
    (is (search "<loc>http://public-pages.test/p/posts/</loc>" xml))
    (is (search (format nil "<loc>http://public-pages.test/p/posts/~a"
                  (getf ids :commented))
                 xml))
    ;; lastmod is the YYYY-MM-DD part on records
    (is (re:scan "<lastmod>\\d{4}-\\d{2}-\\d{2}</lastmod>" xml))
    ;; the draft is absent
    (is (null (search "Draft post" xml)))
    (is (null (search (getf ids :draft) xml)))))

(test pp-feed-shape
  (let* ((ids (pp-ids))
         (xml (render-feed :posts :origin *pp-origin*)))
    (is (search "xmlns:atom=\"http://www.w3.org/2005/Atom\"" xml))
    (is (search
          "xmlns:content=\"http://purl.org/rss/1.0/modules/content/\""
          xml))
    (is (search "<atom:link href=\"http://public-pages.test/p/posts/rss.xml\" rel=\"self\" type=\"application/rss+xml\"/>"
                 xml))
    (is (search "<title>Posts – Public Pages Test</title>" xml))
    (is (search "<link>http://public-pages.test/p/posts/</link>" xml))
    ;; items newest-first with permalink guids and RFC 822 dates
    (is (search "isPermaLink=\"true\"" xml))
    (is (re:scan "<pubDate>[A-Z][a-z][a-z], \\d{2} [A-Z][a-z][a-z] \\d{4} \\d{2}:\\d{2}:\\d{2} \\+0000</pubDate>"
           xml))
    (is (search "<content:encoded><![CDATA[" xml))
    ;; the draft is absent
    (is (null (search "Draft post" xml)))
    ;; newest first: the newest public post appears before an older
    ;; one (Post with comments seeded before Post with no comments)
    (let ((a (search "Post with comments" xml))
           (b (search "Post with no comments" xml)))
      (is (and a b (< b a))))))

(test pp-feed-cdata-split
  ;; The walker escapes every bare > in text, so a body containing
  ;; ]]> reaches the feed as entities or &gt; — well-formed by
  ;; construction. cdata-wrap's split is defense-in-depth for a
  ;; literal ]]>; pinned directly.
  (let ((id (pp-post "CDATA post" :roles '("public")
                 :body "before ]]> after")))
    (unwind-protect
        (let ((xml (render-feed :posts :origin *pp-origin*)))
          (is (search "CDATA post" xml))
          ;; the body's ]]> never ends the CDATA section early
          (is (null (search "]]> after" xml))))
      (be-delete :posts id "admin")))
  (is (equal "<![CDATA[before ]]]]><![CDATA[> after]]>"
          (cdata-wrap "before ]]> after"))))

(test pp-feed-limit-50
  ;; 60 public posts -> 50 items; cleanup removes them
  (let ((ids (loop for i from 1 to 60
               collect (pp-post (format nil "Feed limit post ~d" i)
                          :roles '("public")
                          :body "b"))))
    (unwind-protect
        (let ((xml (render-feed :posts :origin *pp-origin*)))
          (is (= 50 (length (re:all-matches-as-strings "<item>" xml))))
          (is (= 50 (length (guest-records :posts
                            :sort '(:created-at :desc)
                            :limit 50)))))
      (dolist (id ids) (be-delete :posts id "admin")))))

(test pp-valid-public-origin
  (is (equal "http://public-pages.test"
          (valid-public-origin "http://public-pages.test/")))
  (is (equal "http://public-pages.test"
          (valid-public-origin "http://public-pages.test")))
  (is (equal "http://public-pages.test"
          (valid-public-origin *pp-origin*)))
  (signals error (valid-public-origin "http://x.test/path"))
  (signals error (valid-public-origin "//x.test"))
  (signals error (valid-public-origin "https://u:p@x.test"))
  (signals error (valid-public-origin "x.test")))

(test pp-xml-safe-string
  (let ((input (concatenate 'string
                  "a" (string #\tab) "b" (string #\newline)
                  "c" (string (code-char #x01)) "d"
                  (string (code-char #x1f)) "e"
                  (string (code-char #xfffe)) "f"
                  (string (code-char #x10ffff)))))
    (is (equal (concatenate 'string
                  "a" (string #\tab) "b" (string #\newline)
                  "cdef" (string (code-char #x10ffff)))
            (xml-safe-string input))))
  ;; a post body containing #x1 renders without it in the feed
  (let ((id (pp-post "Control char post" :roles '("public")
                 :body (format nil "bad ~c char" (code-char #x01)))))
    (unwind-protect
        (let ((xml (render-feed :posts :origin *pp-origin*)))
          (is (search "Control char post" xml))
          (is (null (search (string (code-char #x01)) xml))))
      (be-delete :posts id "admin"))))

;;
;; Markdown walker pins (plan 01 step 16)
;;

(defun pp-md (source)
  (markdown-html source))

(defun pp-anchor-count (html)
  "How many anchors HTML holds — a link inside a link label leaves
one."
  (pp-media-count "<a " html))

(test pp-md-tables-and-structure
  (let ((html (pp-md "| a | b |
|---|:-:|
| 1 | 2 |")))
    (is (search "<table><thead><tr><th>a</th><th align=\"center\">b</th></tr></thead><tbody><tr><td>1</td><td align=\"center\">2</td></tr></tbody></table>"
                 html)))
  (let ((html (pp-md "- a
  - b
- c")))
    (is (search "<ul>" html))
    (is (search "<li>a" html))
    (is (search "<ul>" html :start2 0)))
  (let ((html (pp-md "> quoted

plain")))
    (is (search "<blockquote>" html))
    (is (search "quoted" html)))
  (let ((html (pp-md "## Heading two")))
    (is (search "<h2>Heading two</h2>" html)))
  (let ((html (pp-md "inline `code` here")))
    (is (search "<code>code</code>" html))))

(test pp-md-fenced-blocks
  (let ((html (pp-md "```lisp
(let ((x <y>))
  x)
```")))
    (is (search "<pre><code class=\"language-lisp\">" html))
    (is (search "&lt;y&gt;" html)))
  (let ((html (pp-md "```
plain
```")))
    (is (search "<pre><code>" html))
    (is (null (search "class=" html)))))

(test pp-md-raw-html-as-text
  (let ((html (pp-md "<script>alert(1)</script>

<iframe src=\"https://x.example\"></iframe>

<span onclick=\"evil()\">text</span>")))
    ;; visible source, never markup
    (is (search "&lt;script&gt;alert(1)&lt;/script&gt;" html))
    (is (search "&lt;iframe" html))
    (is (search "&lt;span onclick=&quot;evil()&quot;&gt;" html))
    (is (null (search "<script>" html)))
    (is (null (search "<iframe" html)))
    (is (null (search "<span" html)))
    (is (null (search "onclick=\"" html)))))

(test pp-md-autolink-and-external-link
  (let ((html (pp-md "<https://example.com/auto>")))
    (is (search "<a href=\"https://example.com/auto\"" html))
    (is (search "target=\"_blank\" rel=\"noopener noreferrer\"" html)))
  (let ((html (pp-md "[label](https://example.com/x \"T\")")))
    (is (search
          "<a href=\"https://example.com/x\" title=\"T\" target=\"_blank\" rel=\"noopener noreferrer\">label</a>"
          html))))

(test pp-md-email-autolink
  ;; 3bmd's :mailto node already carries the scheme: one scheme, in
  ;; the href; the text is the address — the anchor the SPA renders
  (let ((html (pp-md "<a@b.example>")))
    (is (search "<a href=\"mailto:a@b.example\">a@b.example</a>" html))
    (is (= 1 (length (re:all-matches-as-strings "mailto:" html)))))
  ;; in running text, a heading, and emphasis
  (let ((html (pp-md "Write to <a@b.example> today.")))
    (is (search (concatenate 'string
                  "<p>Write to <a href=\"mailto:a@b.example\">"
                  "a@b.example</a> today.</p>")
                html)))
  (let ((html (pp-md "## Write to <a@b.example>")))
    (is (search (concatenate 'string
                  "<h2>Write to <a href=\"mailto:a@b.example\">"
                  "a@b.example</a></h2>")
                html)))
  (let ((html (pp-md "**<a@b.example>** and *<x@y.example>*")))
    (is (search (concatenate 'string
                  "<strong><a href=\"mailto:a@b.example\">"
                  "a@b.example</a></strong> and "
                  "<em><a href=\"mailto:x@y.example\">x@y.example</a></em>")
                html)))
  ;; an explicit mailto link renders the same anchor
  (let ((html (pp-md "[a@b.example](mailto:a@b.example)")))
    (is (search "<a href=\"mailto:a@b.example\">a@b.example</a>" html)))
  ;; the URL policy drops a second @: the address as text, no anchor
  (let ((html (pp-md "<a@b@c>")))
    (is (search "a@b@c" html))
    (is (null (search "<a " html)))
    (is (null (search "mailto:" html))))
  ;; accepted absence: a bare address is text on the page (the SPA's
  ;; remark-gfm links it), as strikethrough renders literally
  (let ((html (pp-md "mail me at a@b.example")))
    (is (search "<p>mail me at a@b.example</p>" html))
    (is (null (search "<a " html)))))

(test pp-md-email-autolink-plain-text
  ;; the plain-text walker feeds titles, descriptions, image alt text
  ;; and the feed <description>: the address, never the scheme
  (is (equal "a@b.example" (plain-markdown-text "<a@b.example>")))
  (is (equal "Write to a@b.example today."
             (plain-markdown-text "Write to <a@b.example> today.")))
  (is (equal "Write to a@b.example"
             (plain-markdown-text "## Write to <a@b.example>")))
  (is (equal "a@b.example and a@b.example"
             (plain-markdown-text
               "**<a@b.example>** and *<a@b.example>*")))
  ;; the URL policy drops a second @: the address just the same
  (is (equal "a@b@c" (plain-markdown-text "<a@b@c>")))
  ;; an image's alt text comes from the same walker
  (let ((html (pp-md "![<a@b.example>](/p/files/images/x.png)")))
    (is (search " alt=\"a@b.example\"" html))))

(test pp-md-plain-text-blocks-apart
  ;; neighbouring blocks are one space apart in the plain text, at
  ;; every level, so a title, a description or the feed <description>
  ;; never runs two of them together
  (is (equal "One. Two. Three."
             (plain-markdown-text (format nil "One.~%~%**Two.**~%~%Three."))))
  (is (equal "Title Body text."
             (plain-markdown-text (format nil "# Title~%~%Body text."))))
  (is (equal "one two three"
             (plain-markdown-text (format nil "- one~%- two~%- three"))))
  (is (equal "first second"
             (plain-markdown-text (format nil "1. first~%2. second"))))
  (is (equal "a b c d"
             (plain-markdown-text
               (format nil "- a~%~%    - b~%    - c~%~%- d"))))
  (is (equal "quote one quote two"
             (plain-markdown-text (format nil "> quote one~%>~%> quote two"))))
  (is (equal "Before ls -l After"
             (plain-markdown-text
               (format nil "Before~%~%```sh~%ls -l~%```~%~%After"))))
  (is (equal "Above Below"
             (plain-markdown-text (format nil "Above~%~%---~%~%Below"))))
  ;; so are the two lines of a hard break
  (is (equal "line one line two"
             (plain-markdown-text (format nil "line one  ~%line two"))))
  ;; inline neighbours still join with nothing between
  (is (equal "boldtext emlinktail"
             (plain-markdown-text "**bold**text *em*[link](/x)tail"))))

(test pp-email-autolink-page-and-feed
  ;; the record page and the feed render the body through the same
  ;; walker and the description through the plain-text one: the
  ;; scheme appears once in each, in the href
  (let* ((id (pp-post "Email autolink post" :roles '("public")
                :body "Write to <a@b.example>."))
         (anchor "<a href=\"mailto:a@b.example\">a@b.example</a>"))
    (unwind-protect
        (progn
          (let ((page (render-record-document :posts id
                        :origin *pp-origin*)))
            (is (search anchor page))
            (is (search "content=\"Write to a@b.example.\"" page))
            (is (= 1 (length (re:all-matches-as-strings "mailto:"
                            page)))))
          (let* ((xml (render-feed :posts :origin *pp-origin*))
                 (start (search "<title>Email autolink post</title>"
                         xml))
                 (item (and start
                            (subseq xml start
                              (search "</item>" xml :start2 start)))))
            (is-true item)
            (is (search "<description>Write to a@b.example.</description>"
                        item))
            (is (search anchor item))
            (is (= 1 (length (re:all-matches-as-strings "mailto:"
                            item))))))
      (be-delete :posts id "admin"))))

(test pp-email-autolink-title
  ;; a record with no identity takes its title from its first
  ;; markdown field, as plain text: the address, never the scheme
  (let ((id (pp-comment "Write to <a@b.example>." "Post with comments"
              :roles '("public"))))
    (unwind-protect
        (let ((page (render-record-document :comments id
                       :origin *pp-origin*)))
          (is (search (concatenate 'string
                        "<title>Write to a@b.example."
                        " – Public Pages Test</title>")
                      page))
          (is (search "<h1>Write to a@b.example.</h1>" page))
          (is (= 1 (length (re:all-matches-as-strings "mailto:" page)))))
      (be-delete :comments id "admin"))))

(test pp-md-reference-link
  (let ((html (pp-md "see [text][r1] here

[r1]: https://ref.example \"Title\"")))
    (is (search
          "<a href=\"https://ref.example\" title=\"Title\" target=\"_blank\" rel=\"noopener noreferrer\">text</a>"
          html))))

(test pp-md-dropped-schemes
  ;; javascript: prints its label with no anchor
  (let ((html (pp-md "[click](javascript:alert(1))")))
    (is (search "click" html))
    (is (null (search "<a " html))))
  (let ((html (pp-md "[x](JaVaScRiPt:alert(1))")))
    (is (null (search "<a " html))))
  (let ((html (pp-md "[x](java&#9;script:alert(1))")))
    (is (null (search "<a " html))))
  (let ((html (pp-md "[x](https://user:pass@example.com)")))
    (is (null (search "<a " html))))
  (let ((html (pp-md "[x](//example.com)")))
    (is (null (search "<a " html))))
  (let ((html (pp-md "[x](data:text/html,hi)")))
    (is (null (search "<a " html)))))

(test pp-md-tel-links
  ;; tel: is kept wherever mailto: is. An explicit link renders an
  ;; anchor with no target / rel — not an http(s) URL — through the
  ;; walker's one URL policy (3bmd autolinks no tel: address: <tel:…>
  ;; stays text)
  (let ((html (pp-md "[call](tel:+19194299377)")))
    (is (search "<p><a href=\"tel:+19194299377\">call</a></p>" html))
    (is-false (search "target=" html)))
  ;; the rule, value by value (clean-tel-url): the lowercase scheme,
  ;; an optional +, and a digit-led run of digits and the - . ( )
  ;; separators, emitted as cleaned — whitespace inside is removed
  (dolist (case '(("tel:+19194299377" "tel:+19194299377")
                  ("tel:+1-919-429-9377" "tel:+1-919-429-9377")
                  ("tel:+1 (919) 429-9377" "tel:+1(919)429-9377")
                  ("tel:415.555.0123" "tel:415.555.0123")))
    (destructuring-bind (url kept) case
      (is (equal kept (public-url-policy url)) "~a" url)))
  ;; nothing else after the scheme survives
  (dolist (url '("tel:" "tel:+" "tel:call-me" "tel:+1;ext=123"
                 "tel:+1a2" "TEL:+19194299377"))
    (is (null (public-url-policy url)) "~a" url))
  ;; a dropped one prints its label as text, as any dropped link does
  (let ((html (pp-md "[call](tel:call-me)")))
    (is (search "<p>call</p>" html))
    (is-false (search "<a " html))))

(test pp-md-images
  ;; alt containing emphasis and a quote is plain, properly quoted
  (let ((html (pp-md "![alt *em* and \"> seq](/p/files/images/x.png)")))
    (is (search "<img src=\"/p/files/images/x.png\" alt=\"alt em and &quot;&gt; seq\""
                 html)))
  ;; external image reduced to alt text, no external <img>
  (let ((html (pp-md "![pic](https://example.com/x.png)")))
    (is (search "pic" html))
    (is (null (search "<img" html))))
  ;; /api/file and data: images reduced to alt text
  (let ((html (pp-md "![a](/api/file?type=images&path=/x.png)")))
    (is (null (search "<img" html))))
  (let ((html (pp-md "![a](data:image/png;base64,AAAA)")))
    (is (null (search "<img" html)))))

(test pp-md-entities
  (let ((html (pp-md "a &amp; b &bogus c")))
    (is (search "a &amp; b" html))
    (is (search "&amp;bogus" html))))

(test pp-md-no-strikethrough
  ;; accepted absence: ~~x~~ renders literally
  (let ((html (pp-md "~~struck~~")))
    (is (search "~~struck~~" html))
    (is (null (search "<del>" html)))))

(test pp-md-link-label-markup
  ;; markup inside a link label renders inside the anchor
  (let* ((md "[**bold** and *em* and `code`](https://example.com/x)")
         (html (pp-md md)))
    (is (search (concatenate 'string
                  "<a href=\"https://example.com/x\""
                  " target=\"_blank\" rel=\"noopener noreferrer\">"
                  "<strong>bold</strong> and <em>em</em> and"
                  " <code>code</code></a>")
                html)))
  ;; an internal link: the same, and no target / rel
  (let ((html (pp-md "[see **this**](/p/posts/abc \"T\")")))
    (is (search
          "<a href=\"/p/posts/abc\" title=\"T\">see <strong>this</strong></a>"
          html)))
  ;; a reference-style label
  (let* ((md "see [ref **bold**][r1] here

[r1]: https://ref.example \"Title\"")
         (html (pp-md md)))
    (is (search (concatenate 'string
                  "<a href=\"https://ref.example\" title=\"Title\""
                  " target=\"_blank\" rel=\"noopener noreferrer\">"
                  "ref <strong>bold</strong></a>")
                html)))
  ;; an image inside a label is an <img> inside the anchor
  (let* ((md "[![alt *x*](/p/files/images/x.png)](https://example.com)")
         (html (pp-md md)))
    (is (search (concatenate 'string
                  "<a href=\"https://example.com\""
                  " target=\"_blank\" rel=\"noopener noreferrer\">"
                  "<img src=\"/p/files/images/x.png\" alt=\"alt x\"></a>")
                html)))
  ;; an external image inside a label is still only its alt text
  (let* ((md "[![pic](https://example.com/x.png)](https://example.com)")
         (html (pp-md md)))
    (is (search (concatenate 'string
                  "<a href=\"https://example.com\""
                  " target=\"_blank\" rel=\"noopener noreferrer\">"
                  "pic</a>")
                html))
    (is (null (search "<img" html))))
  ;; a link nested in a label is demoted: one anchor, the outer one
  (let ((html (pp-md "[**[b](https://x.example)**](https://y.example)")))
    (is (search (concatenate 'string
                  "<a href=\"https://y.example\""
                  " target=\"_blank\" rel=\"noopener noreferrer\">"
                  "<strong>b</strong></a>")
                html))
    (is (= 1 (pp-anchor-count html)))))

(test pp-md-link-label-stays-escaped
  ;; raw HTML in a label is visible source, escaped once
  (let* ((md "[<script>alert(1)</script>](https://example.com)")
         (html (pp-md md)))
    (is (search (concatenate 'string
                  "<a href=\"https://example.com\""
                  " target=\"_blank\" rel=\"noopener noreferrer\">"
                  "&lt;script&gt;alert(1)&lt;/script&gt;</a>")
                html))
    (is (null (search "<script" html))))
  ;; quotes, a tag and an entity: escaped once, like text outside a
  ;; link; the title is still an escaped attribute
  (let ((html (pp-md "[a \"q\" <y> &amp; z](https://example.com \"T <i>\")")))
    (is (search (concatenate 'string
                  "<a href=\"https://example.com\" title=\"T &lt;i&gt;\""
                  " target=\"_blank\" rel=\"noopener noreferrer\">"
                  "a &quot;q&quot; &lt;y&gt; &amp; z</a>")
                html)))
  ;; a dropped source still prints the label as text, markup intact
  (let ((html (pp-md "[**bold** x](javascript:alert(1))")))
    (is (search "<strong>bold</strong> x" html))
    (is (null (search "<a " html)))))

(test pp-link-label-markup-page-and-feed
  ;; the record page and the feed render the body through the same
  ;; walker: both carry the anchor with its emphasis
  (let* ((id (pp-post "Link label post" :roles '("public")
                :body "A [**bold** label](https://example.com/x)."))
         (anchor (concatenate 'string
                   "<a href=\"https://example.com/x\""
                   " target=\"_blank\" rel=\"noopener noreferrer\">"
                   "<strong>bold</strong> label</a>")))
    (unwind-protect
        (progn
          (is (search anchor
                      (render-record-document :posts id
                        :origin *pp-origin*)))
          (is (search anchor
                      (render-feed :posts :origin *pp-origin*))))
      (be-delete :posts id "admin"))))

(test pp-md-nested-link-demoted
  ;; The label of a link holds no second anchor: a link written inside
  ;; it prints as one does when its own URL is dropped.
  ;; an autolink in a label: its URL as text, one anchor
  (let ((html (pp-md "[see <https://x.example>](https://y.example)")))
    (is (search (concatenate 'string
                  "<a href=\"https://y.example\""
                  " target=\"_blank\" rel=\"noopener noreferrer\">"
                  "see https://x.example</a>")
                html))
    (is (= 1 (pp-anchor-count html))))
  ;; an email autolink in a label: one anchor, the address as text.
  ;; Whatever the :mailto arm prints before the address for a dropped
  ;; URL is that arm's business, so the checks start at the address
  (let ((html (pp-md "[mail <a@b.example>](https://y.example)")))
    (is (search (concatenate 'string
                  "<a href=\"https://y.example\""
                  " target=\"_blank\" rel=\"noopener noreferrer\">mail ")
                html))
    (is (search "a@b.example</a>" html))
    (is (null (search "href=\"mailto:" html)))
    (is (= 1 (pp-anchor-count html))))
  ;; emphasis
  (let ((html (pp-md "[*[b](https://x.example)*](https://y.example)")))
    (is (search (concatenate 'string
                  "<a href=\"https://y.example\""
                  " target=\"_blank\" rel=\"noopener noreferrer\">"
                  "<em>b</em></a>")
                html))
    (is (= 1 (pp-anchor-count html))))
  ;; a reference link in emphasis: demoted, its title gone with it
  (let* ((md "[*[b][r1]*](https://y.example)

[r1]: https://x.example \"Title\"")
         (html (pp-md md)))
    (is (search (concatenate 'string
                  "<a href=\"https://y.example\""
                  " target=\"_blank\" rel=\"noopener noreferrer\">"
                  "<em>b</em></a>")
                html))
    (is (= 1 (pp-anchor-count html))))
  ;; an unresolved reference is no link: its brackets stay
  (let ((html (pp-md "[**[b][nope]**](https://y.example)")))
    (is (search (concatenate 'string
                  "<a href=\"https://y.example\""
                  " target=\"_blank\" rel=\"noopener noreferrer\">"
                  "<strong>[b]</strong></a>")
                html))
    (is (= 1 (pp-anchor-count html))))
  ;; the outer link as a reference with a title
  (let* ((md "[**[b](https://x.example)**][r1]

[r1]: https://y.example \"Title\"")
         (html (pp-md md)))
    (is (search (concatenate 'string
                  "<a href=\"https://y.example\" title=\"Title\""
                  " target=\"_blank\" rel=\"noopener noreferrer\">"
                  "<strong>b</strong></a>")
                html))
    (is (= 1 (pp-anchor-count html))))
  ;; strong and emphasis in one label
  (let ((html (pp-md "[***[b](https://x.example)***](https://y.example)")))
    (is (search (concatenate 'string
                  "<a href=\"https://y.example\""
                  " target=\"_blank\" rel=\"noopener noreferrer\">"
                  "<strong><em>b</em></strong></a>")
                html))
    (is (= 1 (pp-anchor-count html))))
  ;; the demoted link's own label keeps its markup
  (let ((html (pp-md "[**[b *c*](https://x.example)**](https://y.example)")))
    (is (search (concatenate 'string
                  "<a href=\"https://y.example\""
                  " target=\"_blank\" rel=\"noopener noreferrer\">"
                  "<strong>b <em>c</em></strong></a>")
                html)))
  ;; two autolinks in one label: still one anchor
  (let* ((md "[<https://a.example> and <https://b.example>](https://y.example)")
         (html (pp-md md)))
    (is (search (concatenate 'string
                  "<a href=\"https://y.example\""
                  " target=\"_blank\" rel=\"noopener noreferrer\">"
                  "https://a.example and https://b.example</a>")
                html))
    (is (= 1 (pp-anchor-count html))))
  ;; an image inside a demoted link keeps its <img>, and is an icon
  ;; (Markdown inline icons): "b " is its company
  (let* ((md (concatenate 'string
                "[**[b ![i](/p/files/images/x.png)](https://x.example)**"
                "](https://y.example)"))
         (html (pp-md md)))
    (is (search (concatenate 'string
                  "<a href=\"https://y.example\""
                  " target=\"_blank\" rel=\"noopener noreferrer\">"
                  "<strong>b <img src=\"/p/files/images/x.png\" alt=\"i\" class=\"md-icon\">"
                  "</strong></a>")
                html))
    (is (= 1 (pp-anchor-count html)))))

(test pp-md-nested-link-leaves-the-rest
  ;; an unresolved reference outside a link is not nested: the link in
  ;; its label stays live
  (let ((html (pp-md "[*[b](https://x.example)*][nope]")))
    (is (search (concatenate 'string
                  "[<em><a href=\"https://x.example\""
                  " target=\"_blank\" rel=\"noopener noreferrer\">"
                  "b</a></em>]")
                html))
    (is (= 1 (pp-anchor-count html))))
  ;; brackets the parser keeps literal: an ordinary link, unchanged
  (let ((html (pp-md "[see [b](https://x.example)](https://y.example)")))
    (is (search (concatenate 'string
                  "[see <a href=\"https://x.example\""
                  " target=\"_blank\" rel=\"noopener noreferrer\">"
                  "b</a>](https://y.example)")
                html))
    (is (= 1 (pp-anchor-count html))))
  ;; a dropped outer source prints its label as text: no anchor
  ;; outside, so nothing nests and the inner link stays live
  (let ((html (pp-md "[**[b](https://x.example)**](javascript:alert(1))")))
    (is (search (concatenate 'string
                  "<strong><a href=\"https://x.example\""
                  " target=\"_blank\" rel=\"noopener noreferrer\">"
                  "b</a></strong>")
                html))
    (is (= 1 (pp-anchor-count html))))
  ;; the same for an outer reference that resolves to nothing
  (let ((html (pp-md "[**[b](https://x.example)**][nope]")))
    (is (search (concatenate 'string
                  "[<strong><a href=\"https://x.example\""
                  " target=\"_blank\" rel=\"noopener noreferrer\">"
                  "b</a></strong>]")
                html))
    (is (= 1 (pp-anchor-count html))))
  ;; a link inside an image's alt is plain alt text
  (let* ((md (concatenate 'string
                "[![a **[b](https://x.example)** c](/p/files/images/x.png)]"
                "(https://y.example)"))
         (html (pp-md md)))
    (is (search (concatenate 'string
                  "<a href=\"https://y.example\""
                  " target=\"_blank\" rel=\"noopener noreferrer\">"
                  "<img src=\"/p/files/images/x.png\" alt=\"a b c\"></a>")
                html))
    (is (= 1 (pp-anchor-count html)))))

(test pp-nested-link-page-and-feed
  ;; the record page and the feed render the body through the same
  ;; walker: one anchor, the outer one, and the inner URL on neither
  (let* ((id (pp-post "Nested link post" :roles '("public")
                 :body (concatenate 'string
                         "A [**[b](https://x.example)**]"
                         "(https://y.example) label.")))
         (anchor (concatenate 'string
                   "<a href=\"https://y.example\""
                   " target=\"_blank\" rel=\"noopener noreferrer\">"
                   "<strong>b</strong></a>")))
    (unwind-protect
        (progn
          (let ((html (render-record-document :posts id
                        :origin *pp-origin*)))
            (is (search anchor html))
            (is (null (search "https://x.example" html))))
          (let ((xml (render-feed :posts :origin *pp-origin*)))
            (is (search anchor xml))
            (is (null (search "https://x.example" xml)))))
      (be-delete :posts id "admin"))))

;;
;; Empty-state matrix rows (b) and (c) run in their own model
;; contexts: run-public-pages-empty-tests (helpers.lisp).
;;

(def-suite public-pages-empty-suite
  :description "Public pages empty-state matrix (rows b and c)")

(in-suite public-pages-empty-suite)

(test pp-empty-zero-eligible-types
  ;; guest on, every public type's roles stripped: the root renders
  ;; "Nothing is published yet", everything else is nil, the sitemap
  ;; lists the root only
  (let ((saved
          (loop for key in '(:posts :comments :tags :links)
            collect (list key
                     (a:list-resource-role-names *rbac*
                       (type-resource-name key))))))
    (unwind-protect
        (progn
          (dolist (key '(:posts :comments :tags :links))
            (be-remove-type-roles key "admin" "public"))
          (is (null (public-types)))
          (let ((root (render-root-index :origin *pp-origin*)))
            (is (stringp root))
            (is (search "Nothing is published yet" root)))
          (is (null (render-type-index :posts :origin *pp-origin*)))
          ;; any uuid: eligibility fails before the row lookup, and
          ;; this unseeded context has no rows to name anyway
          (is (null (render-record-document :posts (u:uuid)
                      :origin *pp-origin*)))
          (is (null (render-feed :posts :origin *pp-origin*)))
          (let ((xml (render-sitemap :origin *pp-origin*)))
            (is (search "<loc>http://public-pages.test/p/</loc>" xml))
            (is (null (search "/p/posts/" xml)))))
      (dolist (entry saved)
        (let ((current (a:list-resource-role-names *rbac*
                          (type-resource-name (first entry)))))
          (dolist (role (second entry))
            (unless (member role current :test #'equal)
              (a:add-resource-role *rbac*
                (type-resource-name (first entry)) role))))))))

(test pp-empty-zero-readable-rows
  ;; guest on, eligible types, zero readable rows (the unseeded
  ;; fixture has none): root lists the types; the type index renders
  ;; with "No entries yet"; the feed renders with zero items; a
  ;; record is nil; the sitemap lists root and indexes only
  (is (equal '(:posts :comments :tags :links) (public-types)))
  (let ((root (render-root-index :origin *pp-origin*)))
    (is (search "/p/posts/" root)))
  (let ((index (render-type-index :posts :origin *pp-origin*)))
    (is (stringp index))
    (is (search "Posts" index))
    (is (search "No entries yet" index)))
  (let ((feed (render-feed :posts :origin *pp-origin*)))
    (is (stringp feed))
    (is (search "<channel>" feed))
    (is (null (search "<item>" feed))))
  (is (null (render-record-document :posts (u:uuid)
              :origin *pp-origin*)))
  (let ((xml (render-sitemap :origin *pp-origin*)))
    (is (search "<loc>http://public-pages.test/p/posts/</loc>" xml))
    (is (null (search "<lastmod>" xml)))))

;;
;; Public route tests (todo child 2) — public-route called directly,
;; plus the wire-record decoration tests. The live HTTP suite below
;; pins what the adapter and Hunchentoot actually send.
;;

(def-suite public-pages-route-suite
  :description "Public route tests (child 2, direct calls)")

(in-suite public-pages-route-suite)

(defun pp-route (method path &key (origin *pp-origin*))
  "Call public-route and return (status headers body kind) as a list."
  (multiple-value-list
    (public-route method path :origin origin)))

(defun pp-header (headers name)
  (cdr (assoc name headers :test #'equalp)))

(test route-redirects
  (let ((r (pp-route :get "/p")))
    (is (equal 301 (first r)))
    (is (equal "/p/" (pp-header (second r) "Location")))
    (is (equal "public, max-age=3600"
          (pp-header (second r) "Cache-Control")))
    (is (plusp (length (third r)))))
  (let ((r (pp-route :get "/p/posts")))
    (is (equal 301 (first r)))
    (is (equal "/p/posts/" (pp-header (second r) "Location"))))
  (let* ((ids (pp-ids))
         (r (pp-route :get
               (format nil "/p/posts/~a/" (getf ids :commented)))))
    (is (equal 301 (first r)))
    (is (equal (format nil "/p/posts/~a" (getf ids :commented))
          (pp-header (second r) "Location")))))

(test route-documents
  (let ((r (pp-route :get "/p/")))
    (is (equal 200 (first r)))
    (is (equal (render-root-index :origin *pp-origin*) (third r)))
    (is (equal :html (fourth r))))
  (let ((r (pp-route :get "/p/posts/")))
    (is (equal 200 (first r)))
    (is (equal (render-type-index :posts :origin *pp-origin*) (third r))))
  (let* ((ids (pp-ids))
         (r (pp-route :get (format nil "/p/posts/~a" (getf ids :commented)))))
    (is (equal 200 (first r)))
    (is (equal (render-record-document :posts (getf ids :commented)
                  :origin *pp-origin*)
          (third r))))
  (let ((r (pp-route :get "/p/posts/rss.xml")))
    (is (equal 200 (first r)))
    (is (equal (render-feed :posts :origin *pp-origin*) (third r)))
    (is (equal :feed (fourth r))))
  (let ((r (pp-route :get "/sitemap.xml")))
    (is (equal 200 (first r)))
    (is (equal (render-sitemap :origin *pp-origin*) (third r))))
  (let ((r (pp-route :get "/robots.txt")))
    (is (equal 200 (first r)))
    (is (equal
          (format nil "User-agent: *~%Allow: /~%Sitemap: ~a/sitemap.xml~%"
            *pp-origin*)
          (third r)))))

(test route-404s
  (let* ((ids (pp-ids))
         (paths
           (list
             (format nil "/p/posts/~a" (getf ids :draft))
             (format nil "/p/posts/~a" (u:uuid))
             "/p/notes/"
             "/p/notes/x"
             "/p/private/"
             "/p/mine/"
             "/p/images/"
             "/p/posts/not-a-uuid"
             "/p/manifest.json"
             (format nil "/p/posts/~a/extra" (getf ids :commented))
             "/p/unknown-type/"
             "/p/x/y/z")))
    (dolist (path paths)
      (let ((r (pp-route :get path)))
        (is (equal 404 (first r)))
        (is (equal "no-store" (pp-header (second r) "Cache-Control")))
        (is (equal :text (fourth r)))
        (is (null (search "<!DOCTYPE" (third r))))))))

(test route-guest-off
  (let ((*top-level-settings*
          (list* :guest-allowed nil *top-level-settings*))
        (*public-origin* *pp-origin*))
    (let ((r (pp-route :get "/p/")))
      (is (equal 404 (first r))))
    (let ((r (pp-route :get "/p/posts/")))
      (is (equal 404 (first r))))
    (let ((r (pp-route :get "/sitemap.xml")))
      (is (equal 404 (first r))))
    (let ((r (pp-route :get "/p/files/images/pp-cover-one.png")))
      (is (equal 404 (first r))))
    ;; robots.txt still serves, with the Sitemap line
    (let ((r (pp-route :get "/robots.txt")))
      (is (equal 200 (first r)))
      (is (search "Sitemap: " (third r))))))

(test route-dispatch-claims
  (is (null (public-claimed-path-p "/posts")))
  (is (null (public-claimed-path-p "/piano")))
  (is (null (public-claimed-path-p "/")))
  (is (null (public-claimed-path-p "/api/list")))
  (is (public-claimed-path-p "/p"))
  (is (public-claimed-path-p "/p/"))
  (is (public-claimed-path-p "/p/x"))
  (is (public-claimed-path-p "/p/files/images/x"))
  (is (public-claimed-path-p "/sitemap.xml"))
  (is (public-claimed-path-p "/robots.txt")))

(test route-path-safety
  ;; bind *doc-root* to a nonexistent directory: any accidental
  ;; filesystem access errors (500), not a silent 200
  (let ((*doc-root* "/nonexistent-doc-root/")
        (paths
          '("/p/files/images/../secrets"
            "/p/files/images/..%2Fsecrets"
            "/p/files/images/%2E%2E/secrets"
            "/p/files/images/a%2Fb.png"
            "/p/files/images//x.png"
            "/p/files/images/."
            "/p/files/images/a\\b.png")))
    (dolist (path paths)
      (let ((r (pp-route :get path)))
        (is (equal 404 (first r))))))
  ;; a path segment containing + is looked up with the literal +
  (let ((r (pp-route :get "/p/files/images/a+b.png")))
    (is (equal 404 (first r))))
  ;; query strings are ignored
  (let ((r (pp-route :get "/p/posts/?x=1")))
    (is (equal 200 (first r)))))

(test route-file-route
  (let ((r (pp-route :get "/p/files/images/pp-cover-one.png")))
    (is (equal 200 (first r)))
    (is (equal "public, max-age=3600"
          (pp-header (second r) "Cache-Control")))
    (is (equal "image/png" (getf (third r) :content-type)))
    (is (search "pp-cover-one.png"
          (format nil "~a" (getf (third r) :file)))))
  ;; private image: 404, not 403
  (let ((r (pp-route :get "/p/files/images/pp-cover-private.png")))
    (is (equal 404 (first r))))
  ;; nonexistent path
  (let ((r (pp-route :get "/p/files/images/no-such.png")))
    (is (equal 404 (first r))))
  ;; posts is not a tree type
  (let ((r (pp-route :get "/p/files/posts/x")))
    (is (equal 404 (first r))))
  ;; folders is a tree leaf that is not fs-backed
  (let ((r (pp-route :get "/p/files/folders/x")))
    (is (equal 404 (first r))))
  ;; directories is a tree, not a leaf
  (let ((r (pp-route :get "/p/files/directories/x")))
    (is (equal 404 (first r)))))

(test route-authorized-file-path-direct
  (multiple-value-bind (path reason)
    (authorized-file-path :images "/pp-cover-one.png" "admin")
    (is (search "pp-cover-one.png" (format nil "~a" path)))
    (is (null reason)))
  (multiple-value-bind (path reason)
    (authorized-file-path :images "/pp-cover-private.png" *guest-user*)
    (is (null path))
    (is (equal :forbidden reason)))
  (multiple-value-bind (path reason)
    (authorized-file-path :images "/no-such.png" "admin")
    (is (null path))
    (is (equal :missing reason))))

(test route-method-and-unavailable
  (let ((r (pp-route :post "/p/")))
    (is (equal 405 (first r)))
    (is (equal "GET, HEAD" (pp-header (second r) "Allow")))
    (is (equal "no-store" (pp-header (second r) "Cache-Control"))))
  (let ((*compiled-model* nil))
    (let ((r (pp-route :get "/p/")))
      (is (equal 503 (first r)))
      (is (equal "5" (pp-header (second r) "Retry-After")))))
  (let ((*rbac* nil))
    (let ((r (pp-route :get "/p/")))
      (is (equal 503 (first r)))))
  ;; HEAD runs the GET path
  (let ((r (pp-route :head "/p/")))
    (is (equal 200 (first r)))))

(test route-headers
  (let ((r (pp-route :get "/p/posts/")))
    (is (equal "public, max-age=60"
          (pp-header (second r) "Cache-Control")))
    (is (equal "nosniff" (pp-header (second r) "X-Content-Type-Options")))
    (is (equal
          "default-src 'none'; img-src 'self'; media-src 'self'; style-src 'unsafe-inline'; base-uri 'none'; form-action 'none'"
          (pp-header (second r) "Content-Security-Policy")))
    (is (null (pp-header (second r) "Access-Control-Allow-Origin"))))
  ;; files and errors carry nosniff and no CSP
  (let ((r (pp-route :get "/p/files/images/pp-cover-one.png")))
    (is (equal "nosniff"
          (pp-header (second r) "X-Content-Type-Options")))
    (is (null (pp-header (second r) "Content-Security-Policy"))))
  (let ((r (pp-route :get "/p/nope")))
    (is (equal "nosniff"
          (pp-header (second r) "X-Content-Type-Options")))))

;;
;; :public-url on the wire records
;;

(def-suite public-pages-wire-suite
  :description "The :public-url wire key (child 2)")

(in-suite public-pages-wire-suite)

(test wire-public-url-present-and-absent
  ;; the wire key is built from *public-origin* (the configured
  ;; origin), so bind it for a deterministic expectation
  (let ((*public-origin* *pp-origin*))
  (let* ((ids (pp-ids))
         (item (getf (be-rec (getf ids :commented) "admin"
                         :form :view-form :type-key :posts)
                   :record))
         (draft-item (getf (be-rec (getf ids :draft) "admin"
                              :form :view-form :type-key :posts)
                       :record))
         (listing (getf (be-list :posts "admin" :form :list-form
                          :limit 100)
                     :records)))
    (is (member :public-url (u:plist-keys item)))
    (is (equal (format nil "~a/p/posts/~a" *pp-origin*
                  (getf ids :commented))
          (getf item :public-url)))
    ;; key membership, never getf (which cannot tell absent from
    ;; present-nil)
    (is (null (member :public-url (u:plist-keys draft-item))))
    ;; list and item agree
    (let ((listed (find (getf ids :commented) listing
                     :key (lambda (r) (getf r :id)) :test #'equal)))
      (is (equal (getf item :public-url)
            (getf listed :public-url))))
    ;; rec's :record does not carry it (be-update stays clean)
    (let ((raw (getf (rec (getf ids :commented) "admin"
                      :form :update-form :type-key :posts)
                  :record)))
      (is (null (member :public-url (u:plist-keys raw))))))))

(test wire-row-level-revocation
  (let* ((ids (pp-ids))
         (resource (id-to-resource-name (getf ids :commented))))
    (unwind-protect
        (progn
          (a:remove-resource-role *rbac* resource "public")
          (let ((item (getf (be-rec (getf ids :commented) "admin"
                             :form :view-form :type-key :posts)
                       :record)))
            (is (null (member :public-url (u:plist-keys item)))))
          ;; another public post keeps it
          (let ((other (getf (be-rec (getf ids :lonely) "admin"
                              :form :view-form :type-key :posts)
                        :record)))
            (is (member :public-url (u:plist-keys other)))))
      (a:add-resource-role *rbac* resource "public"))))

(test wire-type-level-revocation
  (unwind-protect
      (progn
        (be-remove-type-roles :posts "admin" "public")
        (let* ((ids (pp-ids))
               (item (getf (be-rec (getf ids :commented) "admin"
                              :form :view-form :type-key :posts)
                        :record)))
          (is (null (member :public-url (u:plist-keys item))))))
    (a:add-resource-role *rbac* (type-resource-name :posts) "public")))

(test wire-be-update-still-succeeds
  ;; the rec path is clean: updating a public post works
  (let* ((ids (pp-ids))
         (record (getf (rec (getf ids :commented) "admin"
                        :form :update-form :type-key :posts)
                   :record)))
    (is (be-update :posts (getf ids :commented)
          (list :rating (getf record :rating)) "admin"))))

(test wire-invalid-origin-keeps-api-working
  (let ((*public-origin* "not-an-origin"))
    (let* ((ids (pp-ids))
           (listing (be-list :posts "admin" :form :list-form :limit 100))
           (item (getf (be-rec (getf ids :commented) "admin"
                          :form :view-form :type-key :posts)
                    :record)))
      (is (plusp (length (getf listing :records))))
      (is (null (member :public-url (u:plist-keys item))))
      ;; the public routes are what report the bad origin
      (signals error (public-route :get "/p/")))))

(test wire-public-url-field-name-reserved
  ;; a model that declares a :public-url field fails to compile and
  ;; the error names the collision
  (signals error
    (compile-model
      `(:things
         (:table t
           :create :auto :update :auto :delete :auto :display t
           :type-roles ("public")
           :views (:main (:tables (:things)))
           :fields
           (:name (:type :text :identity t
                   :ui (:label "Name" :widget :textbox)
                   :validations (:required)
                   :source (:view :main :column :name :agg :first)
                   :column t :not-null t)
             :public-url (:type :text
                     :ui (:label "URL" :widget :textbox)
                     :source (:view :main :column :url :agg :first)
                     :column t))
           :list-form (:fields (:name))
           :view-form (:fields (:name :public-url))
           :update-form (:fields (:name :public-url))
           :add-form (:fields (:name :public-url)))))))

;;
;; Live HTTP tests (child 2) — what the adapter and Hunchentoot
;; actually send. with-model started the server on *http-host* /
;; *http-port*.
;;

(def-suite public-pages-http-suite
  :description "Public pages live HTTP tests (child 2)")

(in-suite public-pages-http-suite)

(defun pp-http (path &key (method :get) (headers '()))
  "One raw HTTP request against the live server. Returns a plist
(:body :code :headers); the body is an octet vector (decode with
pp-http-text when a string is needed)."
  (multiple-value-bind (body code response-headers)
    (dr:http-request
      (format nil "http://~a:~a~a" *http-host* *http-port* path)
      :method method
      :additional-headers headers
      :decode-content nil
      :preserve-uri t)
    (list :body body :code code
      :headers (loop for h in response-headers
                 collect (cons (car h) (cdr h))))))

(defun pp-http-text (response)
  (b:octets-to-string (getf response :body) :encoding :utf-8))

(defun pp-assert-spa-shell (path)
  "Assert PATH reaches the SPA (serve-frontend), never the public
namespace. When the web dist exists the answer is the 200 index.html
shell; in environments without it (the test host has no /app/web)
serve-frontend's own 404 is still the SPA's answer — what is pinned
is that it is not the public route's plain text 404."
  (let ((r (pp-http path)))
    (let ((index
            (probe-file
              (merge-pathnames "index.html"
                (uiop:ensure-directory-pathname *web-directory*)))))
      (if index
        (progn
          (is (equal 200 (getf r :code)))
          (is (search "text/html" (pp-http-header r "Content-Type"))))
        (is (not (and (equal 404 (getf r :code))
                   (equal "Not found" (pp-http-text r)))))))))

(defun pp-http-header (response name)
  ;; drakma converts response header names to keywords
  (cdr (assoc name (getf response :headers) :test #'string-equal)))

(defun pp-file-bytes (path)
  (with-open-file (s path :element-type '(unsigned-byte 8))
    (let ((buf (make-array (file-length s)
                 :element-type '(unsigned-byte 8))))
      (read-sequence buf s)
      buf)))

(test http-document
  (let ((r (pp-http "/p/")))
    (is (equal 200 (getf r :code)))
    (is (equal "text/html; charset=utf-8"
          (pp-http-header r "Content-Type")))
    (is (equal "public, max-age=60"
          (pp-http-header r "Cache-Control")))
    (is (equal "nosniff" (pp-http-header r "X-Content-Type-Options")))
    (is (equal
          "default-src 'none'; img-src 'self'; media-src 'self'; style-src 'unsafe-inline'; base-uri 'none'; form-action 'none'"
          (pp-http-header r "Content-Security-Policy")))
    (is (equal (render-root-index) (pp-http-text r)))))

(test http-head-record
  (let* ((ids (pp-ids))
         (r (pp-http (format nil "/p/posts/~a" (getf ids :commented))
               :method :head))
         (g (pp-http (format nil "/p/posts/~a" (getf ids :commented)))))
    (is (equal 200 (getf r :code)))
    (is (equal (pp-http-header g "Content-Type")
          (pp-http-header r "Content-Type")))
    (is (equal (pp-http-header g "Cache-Control")
          (pp-http-header r "Cache-Control")))
    (is (equal (pp-http-header g "X-Content-Type-Options")
          (pp-http-header r "X-Content-Type-Options")))
    (is (equal (pp-http-header g "Content-Security-Policy")
          (pp-http-header r "Content-Security-Policy")))
    (is (equal (pp-http-header g "Content-Length")
          (pp-http-header r "Content-Length")))
    (is (zerop (length (getf r :body))))))

(test http-file-served-as-full-200
  (let* ((r (pp-http "/p/files/images/pp-cover-one.png"))
         (stored
           (pp-file-bytes
             (fs-path :images "/pp-cover-one.png"))))
    (is (equal 200 (getf r :code)))
    (is (equal "image/png" (pp-http-header r "Content-Type")))
    (is (equal "public, max-age=3600"
          (pp-http-header r "Cache-Control")))
    (is (equal "nosniff" (pp-http-header r "X-Content-Type-Options")))
    (is (equal (write-to-string (length stored))
          (pp-http-header r "Content-Length")))
    ;; The route answers byte ranges since "Markdown fenced video" (a
    ;; player seeks): one `bytes=` range on a GET is a 206 — pinned,
    ;; with the 416 and HEAD's 200, by mdv-http-file in
    ;; markdown-video-tests.lisp. Here: the route says so, and a request
    ;; with no Range is the full 200.
    (is (equal "bytes" (pp-http-header r "Accept-Ranges")))
    (is (null (pp-http-header r "Last-Modified")))
    (is (null (pp-http-header r "Content-Range")))
    (is (equalp stored (getf r :body)))
    ;; HEAD: same selected headers, no bytes
    (let ((h (pp-http "/p/files/images/pp-cover-one.png"
               :method :head)))
      (is (equal 200 (getf h :code)))
      (is (equal "image/png" (pp-http-header h "Content-Type")))
      (is (zerop (length (getf h :body)))))
    ;; If-Modified-Since is ignored: 200, never 304
    (let ((rr (pp-http "/p/files/images/pp-cover-one.png"
                 :headers
                   `(("If-Modified-Since" .
                       ,(h:rfc-1123-date
                          (file-write-date
                            (fs-path :images
                              "/pp-cover-one.png"))))))))
      (is (equal 200 (getf rr :code)))
      (is (equalp stored (getf rr :body))))))

(test http-file-error-boundary
  ;; a file deleted before the request: the authorization says
  ;; :missing, and the public route collapses it to 404 (a private
  ;; file and a missing file are indistinguishable from outside)
  (let* ((stored (fs-path :images "/pp-cover-one.png"))
         (backup (format nil "/tmp/pp-cover-one-~a.png.bak" (u:uuid))))
    (unwind-protect
        (progn
          (u:copy-file stored backup)
          (delete-file stored)
          (let ((r (pp-http "/p/files/images/pp-cover-one.png")))
            (is (equal 404 (getf r :code)))
            (is (equal "no-store" (pp-http-header r "Cache-Control")))
            (is (equal "Not found" (pp-http-text r)))))
      (when (probe-file backup)
        (u:copy-file backup stored)
        (delete-file backup))))
  ;; the open failing after the authorization passed (the race, or a
  ;; permission error): the plain 500, built from nothing
  (let ((old (fdefinition 'open-public-file)))
    (unwind-protect
        (progn
          (setf (fdefinition 'open-public-file)
            (lambda (path)
              (declare (ignore path))
              (error "vanished")))
          (let ((r (pp-http "/p/files/images/pp-cover-one.png")))
            (is (equal 500 (getf r :code)))
            (is (equal "text/plain; charset=utf-8"
                  (pp-http-header r "Content-Type")))
            (is (equal "no-store" (pp-http-header r "Cache-Control")))
            (is (equal "nosniff"
                  (pp-http-header r "X-Content-Type-Options")))
            (is (null (pp-http-header r "Content-Security-Policy")))
            (is (equal "Internal error" (pp-http-text r)))))
      (setf (fdefinition 'open-public-file) old))))

(defun pp-raw-http-status (path)
  "Send one raw request line over a socket and return the status
code as an integer (drakma itself refuses malformed escapes, so the
server's 400 needs a raw client)."
  (let ((stream
          (usocket:socket-stream
            (usocket:socket-connect *http-host* *http-port*
              :element-type 'character))))
    (unwind-protect
        (progn
          (format stream
            "GET ~a HTTP/1.1~c~cHost: x~c~cConnection: close~c~c~c~c"
            path #\return #\linefeed #\return #\linefeed
            #\return #\linefeed #\return #\linefeed)
          (finish-output stream)
          (let ((status-line (read-line stream)))
            (parse-integer
              (subseq status-line
                (1+ (position #\space status-line))
                (position #\space status-line :start
                  (1+ (position #\space status-line)))))))
      (close stream))))

(test http-malformed-escapes-are-hunchentoots-400
  (dolist (path '("/p/posts/%G1" "/p/%" "/p/posts/%FF%FE"))
    (is (equal 400 (pp-raw-http-status path))))
  ;; %2F in the first segment: one segment named p/posts — not
  ;; claimed; the SPA answers
  (pp-assert-spa-shell "/p%2Fposts")
  ;; encoded .. in a file path: 404
  (let ((r (pp-http "/p/posts/%2E%2E/x")))
    (is (equal 404 (getf r :code)))))

(test http-post-and-spa-paths
  (let ((r (pp-http "/p/" :method :post)))
    (is (equal 405 (getf r :code)))
    (is (equal "GET, HEAD" (pp-http-header r "Allow"))))
  ;; /posts is not claimed: the SPA answers
  (pp-assert-spa-shell "/posts"))

(test http-unavailable-and-guest-off
  ;; setf (not let): the server handler runs in another thread and
  ;; must see it
  (let ((saved-model *compiled-model*)
        (saved-settings *top-level-settings*))
    (unwind-protect
        (progn
          (setf *compiled-model* nil)
          (let ((r (pp-http "/p/")))
            (is (equal 503 (getf r :code)))
            (is (equal "5" (pp-http-header r "Retry-After")))))
      (setf *compiled-model* saved-model)))
  (let ((saved-settings *top-level-settings*))
    (unwind-protect
        (progn
          (setf *top-level-settings*
            (list* :guest-allowed nil *top-level-settings*))
          (let ((r (pp-http "/sitemap.xml")))
            (is (equal 404 (getf r :code)))
            (is (equal "no-store" (pp-http-header r "Cache-Control"))))
          (let ((r (pp-http "/robots.txt")))
            (is (equal 200 (getf r :code)))))
      (setf *top-level-settings* saved-settings))))

(test http-error-boundary-hides-condition
  ;; an invalid origin: the plain 500, no condition text, no
  ;; PUBLIC_ORIGIN in the body. setf, not let — the server handler
  ;; runs in another thread and must see it.
  (let ((saved *public-origin*))
    (unwind-protect
        (progn
          (setf *public-origin* "https://bad origin")
          (let ((r (pp-http "/p/")))
            (is (equal 500 (getf r :code)))
            (is (equal "text/plain; charset=utf-8"
                  (pp-http-header r "Content-Type")))
            (is (equal "Internal error" (pp-http-text r)))
            (is (null (search "PUBLIC_ORIGIN" (pp-http-text r))))))
      (setf *public-origin* saved))))

(test http-render-error-boundary
  ;; a render that signals: the same plain 500 without the condition
  (let ((old (fdefinition 'render-root-index)))
    (unwind-protect
        (progn
          (setf (fdefinition 'render-root-index)
            (lambda (&key origin)
              (declare (ignore origin))
              (error "boom")))
          (let ((r (pp-http "/p/")))
            (is (equal 500 (getf r :code)))
            (is (equal "Internal error" (pp-http-text r)))
            (is (null (search "boom" (pp-http-text r))))))
      (setf (fdefinition 'render-root-index) old))))

(test http-api-file-regressions
  ;; the factoring kept /api/file's behavior: these go through the
  ;; real endpoints with tokens
  (let ((r (pp-http "/api/file?type=images&path=/pp-cover-one.png")))
    (is (equal 401 (getf r :code))))
  ;; admin via query token: 200 with bytes
  (let* ((token (login-and-get-token "admin" *admin-password*))
         (r (pp-http
              (format nil "/api/file?type=images&path=/pp-cover-one.png&token=~a"
                token))))
    (is (equal 200 (getf r :code)))))

(test http-api-file-guest-off
  "With guest login off /p/files/ shuts and /api/file still
serves: the :styling slots on a private site load their images
through /api/file (the SPA's slotHtmlWithSources), so this half
of that premise is pinned beside the /p/files/ 404 that
route-guest-off pins."
  ;; setf, not let: the server handler runs in another thread
  ;; and must see it (http-unavailable-and-guest-off).
  (let ((saved-settings *top-level-settings*)
        (public "/p/files/images/pp-cover-one.png")
        (api "/api/file?type=images&path=/pp-cover-one.png"))
    (unwind-protect
        (progn
          (setf *top-level-settings*
            (list* :guest-allowed nil *top-level-settings*))
          (is (equal 404 (getf (pp-http public) :code)))
          (let ((token (login-and-get-token "admin" *admin-password*)))
            (let ((r (pp-http (format nil "~a&token=~a" api token))))
              (is (equal 200 (getf r :code)))
              (is (plusp (length (getf r :body)))))))
      (setf *top-level-settings* saved-settings))))

(defun login-and-get-token (user password)
  "POST /api/login and return the access token."
  (multiple-value-bind (body code)
    (dr:http-request
      (format nil "http://~a:~a/api/login" *http-host* *http-port*)
      :method :post
      :content
        (y:with-output-to-string* ()
          (y:encode
            (json-ld-hash
              (list "username" user "password" password))))
      :content-type "application/json"
      :decode-content nil)
    (declare (ignore code))
    (let ((text (if (stringp body) body
                  (b:octets-to-string body :encoding :utf-8))))
      (getf (getf (json-to-plist text) :result) :access-token))))

;;
;; Media figures (E) — figures with captions, gallery order, file
;; cards, the preview image, and pdf on the public file route, on
;; the media-figures-test fixture (run-public-pages-media-tests).
;;

(defun pp-media (path &key caption post (roles '("public"))
                 (data "fake media bytes"))
  "An images row the way an upload would make it (pp-image's shape),
with its caption and the post it belongs to, and public like
pp-image's unless ROLES says otherwise: an explicit :roles nil
makes it private. Returns the row id."
  (let ((token (th-make-file :images path :data-string data))
        (row (append (list (path-field :images) path :user "admin")
                   (when caption `(:caption ,caption))
                   (when post `(:post ,post)))))
    (if roles
      (be-insert :images row "admin" :roles roles :file-token token)
      (be-insert :images row "admin" :file-token token))))

(defun pp-media-post (title &key summary (body "Body.") tags)
  "A public post. Returns the row id."
  (be-insert :posts
    (append `(:title ,title :body ,body)
      (when summary `(:summary ,summary))
      (when tags `(:tags ,tags)))
    "admin" :roles '("public")))

(defun pp-media-id (type-key title)
  (be-id type-key `((,type-key :title :eq ,title)) "admin"))

(defun pp-media-count (needle html)
  "How many times NEEDLE occurs in HTML, non-overlapping."
  (loop with start = 0
    for pos = (search needle html :start2 start)
    while pos
    sum 1
    do (setf start (+ pos (length needle)))))

(defun pp-media-seed ()
  "Seed the media-figures-test fixture. Posts first: an image's :post
is the post's title; the articles last: a cover is an image's path.
One gallery post holds every kind the renderer sorts — two
captioned images, an uncaptioned one, a blank caption, a pdf, an svg
and an html the route refuses, and a private image — inserted out of
order. Returns the id plist the tests re-query with pp-media-id."
  (be-insert :tags '(:name "lisp") "admin" :roles '("public"))
  (be-insert :tags '(:name "web") "admin" :roles '("public"))
  (pp-media-post "Gallery post" :body "Gallery body text."
    :tags '("lisp" "web"))
  (pp-media-post "Inline image post"
    :body (concatenate 'string "Before "
             "![The detached shot](/p/files/images/mf-09-detached.png"
             " \"A title\") after"))
  (pp-media-post "Report post"
    :body (concatenate 'string
             "![Off-site](https://example.com/x.png) then "
             "![The chart](/p/files/images/mf-09-detached.png)"))
  (pp-media-post "Two-field post"
    :summary "![In summary](/p/files/images/mf-09-detached.png)"
    :body "![In body](/p/files/images/mf-01-hero.png)")
  (pp-media-post "Plain post" :body "No pictures here.")
  (dolist (spec
            '(("/mf-03-diagram.png"
                :caption "Says \"quoted\", <tag> & more")
              ("/mf-01-hero.png" :caption "The hero shot")
              ("/mf-04-blank.png" :caption "   ")
              ("/mf-02-data.png")
              ("/mf-07-page.html")
              ("/mf-05-report.pdf" :caption "The full report")
              ("/mf-08-private.png" :roles nil)
              ("/mf-06-logo.svg")))
    (apply #'pp-media (first spec) :post "Gallery post" (rest spec)))
  (pp-media "/mf-09-detached.png")
  (pp-media "/mf-10-only.pdf" :post "Report post")
  (be-insert :articles
    '(:title "Article with a cover" :cover "/mf-01-hero.png"
      :body "Article body.")
    "admin" :roles '("public"))
  (be-insert :articles
    '(:title "Article without a cover"
      :body "![The fallback](/p/files/images/mf-09-detached.png)")
    "admin" :roles '("public"))
  (list
    :gallery (pp-media-id :posts "Gallery post")
    :inline (pp-media-id :posts "Inline image post")
    :report (pp-media-id :posts "Report post")
    :two-field (pp-media-id :posts "Two-field post")
    :plain (pp-media-id :posts "Plain post")
    :article (pp-media-id :articles "Article with a cover")
    :bare-article (pp-media-id :articles "Article without a cover")))

(defun pp-media-page (title)
  "The record document of the public post titled TITLE."
  (render-record-document :posts (pp-media-id :posts title)
    :origin *pp-origin*))

(defun pp-media-article (html)
  "The <article> of HTML — the body, without the head, where the
preview image repeats the first figure's URL."
  (subseq html (search "<article>" html)))

(defun pp-media-og-image (html)
  "The og:image content of HTML, or nil when the page has none."
  (let ((start (search "property=\"og:image\" content=\"" html)))
    (when start
      (let* ((from (+ start (length "property=\"og:image\" content=\"")))
             (to (position #\" html :start from)))
        (subseq html from to)))))

(defun pp-media-json-ld (html)
  "The page's JSON-LD object, parsed (the pp-json-ld-block
extraction), or nil."
  (let* ((marker "<script type=\"application/ld+json\">")
         (start (search marker html)))
    (when start
      (y:parse (subseq html (+ start (length marker))
               (search "</script>" html :from-end t))))))

(def-suite public-pages-media-suite
  :description "Media figures (E): captioned figures, gallery order,
file cards, the preview image, and pdf on the public file route")

(in-suite public-pages-media-suite)

(test media-figure-caption-and-alt
  ;; a caption is the alt text and the <figcaption>; no caption leaves
  ;; the file name as alt, with nothing under the figure; a blank
  ;; caption is no caption; the record title is no longer alt text
  (let ((html (pp-media-page "Gallery post")))
    (is (search (concatenate 'string
                  "<figure><img src=\"/p/files/images/mf-01-hero.png\""
                  " alt=\"The hero shot\">"
                  "<figcaption>The hero shot</figcaption></figure>")
          html)
      "~a" html)
    (is (search (concatenate 'string
                  "<figure><img src=\"/p/files/images/mf-02-data.png\""
                  " alt=\"mf-02-data.png\"></figure>")
          html)
      "~a" html)
    (is (search (concatenate 'string
                  "<figure><img src=\"/p/files/images/mf-04-blank.png\""
                  " alt=\"mf-04-blank.png\"></figure>")
          html)
      "~a" html)
    (is (null (search "alt=\"Gallery post\"" html)))))

(test media-figure-caption-escapes
  ;; HTML in a caption is escaped in the alt attribute and in the
  ;; <figcaption> alike
  (let ((html (pp-media-page "Gallery post")))
    (is (search (concatenate 'string
                  "<figure><img src=\"/p/files/images/mf-03-diagram.png\""
                  " alt=\"Says &quot;quoted&quot;, &lt;tag&gt; "
                  "&amp; more\">"
                  "<figcaption>Says &quot;quoted&quot;, &lt;tag&gt; "
                  "&amp; more</figcaption></figure>")
          html)
      "~a" html))
  ;; a caption is one line: a newline and a run of spaces collapse
  (let* ((post (pp-media-post "Lines post"))
         (id (pp-media "/mf-lines.png" :post "Lines post"
               :caption (format nil "First~%line   second"))))
    (unwind-protect
        (let ((html (pp-media-page "Lines post")))
          (is (search (concatenate 'string
                        "<figure><img src=\"/p/files/images/mf-lines.png\""
                        " alt=\"First line second\">"
                        "<figcaption>First line second</figcaption>"
                        "</figure>")
                html)
            "~a" html))
      (be-delete :images id "admin")
      (be-delete :posts post "admin"))))

(test media-target-image-caption
  ;; the :target shape with a caption: one captioned figure, and no
  ;; relations row for it (the other producer of the <dl>)
  (let* ((html (render-record-document :articles (getf *fixture* :article)
                  :origin *pp-origin*))
         (article (pp-media-article html)))
    (is (search (concatenate 'string
                  "<figure><img src=\"/p/files/images/mf-01-hero.png\""
                  " alt=\"The hero shot\">"
                  "<figcaption>The hero shot</figcaption></figure>")
          html)
      "~a" html)
    (is (equal "http://public-pages.test/p/files/images/mf-01-hero.png"
          (pp-media-og-image html)))
    (is (null (search "<dt>Cover</dt>" html)))
    (is (null (search "<dd>/mf-01-hero.png</dd>" html)))
    (is (= 1 (pp-media-count "/p/files/images/mf-01-hero.png" article))))
  ;; a NULL cover: no figure and no row (the row printed NIL)
  (let ((html (render-record-document :articles
                  (getf *fixture* :bare-article) :origin *pp-origin*)))
    (is (null (search "<figure" html)))
    (is (null (search "<dt>Cover</dt>" html)))
    (is (equal "http://public-pages.test/p/files/images/mf-09-detached.png"
          (pp-media-og-image html)))))

(test media-gallery-order
  ;; the figures follow the stored path, whatever the insertion order
  ;; (03, 01, 04, 02, 07, 05, 08, 06). The names are searched, not the
  ;; URLs: a refused card carries no URL
  (let* ((article (pp-media-article (pp-media-page "Gallery post")))
         (positions
           (loop for i from 1 to 8
             for prefix = (format nil "mf-~2,'0d-" i)
             collect (search prefix article))))
    (dolist (pos positions)
      (is-true (and pos (plusp pos)) "~a" positions))
    (is (equal positions (sort (copy-list positions) #'<))
      "~a" positions))
  ;; the sort is the renderer's: the record's own value is untouched
  (let ((fields (list :gallery (list "/b.png" "/a.png"))))
    (media-entries :posts fields)
    (is (equal '("/b.png" "/a.png") (getf fields :gallery)))
    (is (equal '("/p/files/images/a.png" "/p/files/images/b.png")
          (mapcar (lambda (entry) (getf entry :url))
            (media-entries :posts fields))))))

(test media-figures-one-block
  ;; every figure after the Markdown fields, and before the <dl>
  (let ((article (pp-media-article (pp-media-page "Gallery post"))))
    (is (< (search "Gallery body text." article)
         (search "<figure" article)))
    (is (< (search "</figure>" article :from-end t)
         (search "<dl class=\"fields\">" article)))))

(test media-no-second-printing
  ;; an :image-list is a list field too: its raw paths print no second
  ;; time as a run, while the M2M tags row still does
  (let ((html (pp-media-page "Gallery post")))
    (is (null (search "<dt>Gallery</dt>" html)))
    (is (null (search "<dd>/mf-" html)))
    (is (search "<dt>Tags</dt><dd>lisp, web</dd>" html))
    ;; neither captioned nor the preview, and its alt is the bare
    ;; file name: the URL is on the page exactly once
    (is (= 1 (pp-media-count "/p/files/images/mf-02-data.png" html)))))

(test media-list-run-field-p
  ;; no model needed for the predicate
  (is-false (list-run-field-p '(:type :list :ui (:widget :image-list))))
  (is-false (list-run-field-p '(:join-table :x :ui (:widget :image-list))))
  (is-true (list-run-field-p '(:join-table :x :ui (:widget :checkbox-list))))
  (is-true (list-run-field-p '(:type :list :ui (:widget :checkbox-list))))
  (is-true (list-run-field-p '(:type :list))))

(test media-file-card-pdf
  ;; a PDF is a card — badge, the file name linked in a new tab, its
  ;; caption — never an <img>
  (let ((html (pp-media-page "Gallery post")))
    (is (search (concatenate 'string
                  "<figure class=\"file\">"
                  "<span class=\"badge\">PDF</span> "
                  "<a href=\"/p/files/images/mf-05-report.pdf\""
                  " target=\"_blank\" rel=\"noopener noreferrer\">"
                  "mf-05-report.pdf</a>"
                  "<figcaption>The full report</figcaption></figure>")
          html)
      "~a" html)
    (is (null (search "<img src=\"/p/files/images/mf-05-report.pdf\""
                html)))))

(test media-file-card-refused
  ;; svg and html stay off the route: the card, with no anchor
  (let ((html (pp-media-page "Gallery post")))
    (is (search (concatenate 'string
                  "<figure class=\"file\">"
                  "<span class=\"badge\">SVG</span> mf-06-logo.svg"
                  "</figure>")
          html)
      "~a" html)
    (is (search (concatenate 'string
                  "<figure class=\"file\">"
                  "<span class=\"badge\">HTML</span> mf-07-page.html"
                  "</figure>")
          html)
      "~a" html)
    (is (null (search "href=\"/p/files/images/mf-06-logo.svg\"" html)))
    (is (null (search "href=\"/p/files/images/mf-07-page.html\"" html))))
  ;; a name with no extension wears FILE
  (let* ((post (pp-media-post "No-extension post"))
         (id (pp-media "/mf-noext" :post "No-extension post")))
    (unwind-protect
        (let ((html (pp-media-page "No-extension post")))
          (is (search (concatenate 'string
                        "<figure class=\"file\">"
                        "<span class=\"badge\">FILE</span> mf-noext"
                        "</figure>")
                html)
            "~a" html))
      (be-delete :images id "admin")
      (be-delete :posts post "admin"))))

(test media-file-kind
  (dolist (path '("/a.png" "/a.jpg" "/a.jpeg" "/a.gif" "/a.webp"))
    (is (eq :image (public-file-kind path)) "~a" path))
  (is (eq :file (public-file-kind "/a.pdf")))
  ;; the route's extension match is lowercase-only
  (dolist (path '("/a.svg" "/a.html" "/noext" "/Report.PDF"))
    (is (null (public-file-kind path)) "~a" path))
  ;; the invariant: the kind is non-nil exactly when the route serves
  ;; the file at all
  (dolist (path '("/a.png" "/a.jpg" "/a.jpeg" "/a.gif" "/a.webp"
                  "/a.pdf" "/a.svg" "/a.html" "/noext" "/Report.PDF"))
    (is (eq (and (public-file-content-type path) t)
          (and (public-file-kind path) t))
      "~a" path)))

(test media-preview-image
  ;; the first image figure
  (let ((html (pp-media-page "Gallery post")))
    (is (equal "http://public-pages.test/p/files/images/mf-01-hero.png"
          (pp-media-og-image html)))
    (is (equal (pp-media-og-image html)
          (gethash "image" (pp-media-json-ld html)))))
  ;; no image widget: the first inline Markdown image
  (let ((html (pp-media-page "Inline image post")))
    (is (equal "http://public-pages.test/p/files/images/mf-09-detached.png"
          (pp-media-og-image html))))
  ;; a PDF-only gallery: a file card is never the preview. The body's
  ;; own inline image is, though an off-site image precedes it
  (let* ((html (pp-media-page "Report post"))
         (article (pp-media-article html)))
    (is (= 1 (pp-media-count "<figure" article)))
    (is (search "<figure class=\"file\">" article))
    (is (null (search "<figure><img" article)))
    (is (= 1 (pp-media-count "<img" article)))
    (is (search "<img src=\"/p/files/images/mf-09-detached.png\""
          article))
    (is (equal "http://public-pages.test/p/files/images/mf-09-detached.png"
          (pp-media-og-image html))))
  ;; Markdown-field order: the summary's image, not the body's
  (let ((html (pp-media-page "Two-field post")))
    (is (equal "http://public-pages.test/p/files/images/mf-09-detached.png"
          (pp-media-og-image html))))
  ;; nothing to preview
  (let ((html (pp-media-page "Plain post")))
    (is (null (pp-media-og-image html)))
    (is (null (gethash "image" (pp-media-json-ld html))))))

(test media-md-first-image-url
  (flet ((first-image (source)
           (md-first-image-url (markdown-doc source))))
    ;; depth-first, in document order — wherever the image sits
    (is (equal "/p/files/images/x.png"
          (first-image "## ![h](/p/files/images/x.png)")))
    (is (equal "/p/files/images/x.png"
          (first-image "- ![i](/p/files/images/x.png)")))
    (is (equal "/p/files/images/x.png"
          (first-image (concatenate 'string
                        "| a | b |~%|---|---|~%"
                        "| ![c](/p/files/images/x.png) | d |"))))
    (is (equal "/p/files/images/x.png"
          (first-image (concatenate 'string
                        "First paragraph.~%~%"
                        "![i](/p/files/images/x.png)"))))
    ;; the query and the fragment are cut before the kind is asked,
    ;; as the route cuts them: the URL comes back as written
    (is (equal "/p/files/images/x.png?v=2#top"
          (first-image "![i](/p/files/images/x.png?v=2#top)")))
    ;; inside a link label
    (is (equal "/p/files/images/x.png"
          (first-image
            "[![alt](/p/files/images/x.png)](https://example.com)")))
    ;; a reference-style image carries no :source
    (is (null (first-image (concatenate 'string
                        "![a][r]~%~%[r]: /p/files/images/x.png"))))
    ;; the walker's rule first: a dropped source is skipped
    (is (equal "/p/files/images/y.png"
          (first-image (concatenate 'string
                        "![e](https://example.com/x.png) "
                        "![d](data:image/png;base64,AAAA) "
                        "![a](/api/file?type=images&path=/x.png) "
                        "![k](/p/files/images/y.png)"))))
    ;; then the route's: a /p/files/ source that is not an image file
    (dolist (source '("/p/files/images/report.pdf"
                      "/p/files/images/logo.svg"
                      "/p/files/images/Photo.JPG"
                      "/p/files/images/noext"))
      (is (null (first-image (format nil "![x](~a)" source)))
        "~a" source))
    (is (equal "/p/files/images/b.png"
          (first-image (concatenate 'string
                        "![p](/p/files/images/report.pdf) "
                        "![b](/p/files/images/b.png)"))))
    (is (equal "/p/files/images/i.png"
          (first-image (concatenate 'string
                        "# ![h](/p/files/images/h.pdf)~%~%"
                        "- ![i](/p/files/images/i.png)"))))
    (is (null (first-image (concatenate 'string
                        "![p](/p/files/images/report.pdf) "
                        "![s](/p/files/images/logo.svg)"))))
    ;; no image at all: every source dropped, an image inside a
    ;; fenced code block, plain text with entities and raw HTML
    (is (null (first-image (concatenate 'string
                        "![e](https://example.com/x.png) "
                        "![d](data:image/png;base64,AAAA)"))))
    (is (null (first-image (concatenate 'string
                        "```~%![i](/p/files/images/x.png)~%```"))))
    (is (null (first-image "Text &amp; more <b>raw</b>")))))

(test media-route-pdf
  (let ((r (pp-route :get "/p/files/images/mf-05-report.pdf")))
    (is (equal 200 (first r)))
    (is (equal "application/pdf" (getf (third r) :content-type)))
    (is (equal "public, max-age=3600"
          (pp-header (second r) "Cache-Control")))
    (is (equal "nosniff"
          (pp-header (second r) "X-Content-Type-Options")))
    (is (null (pp-header (second r) "Content-Security-Policy")))
    (is (eq :file (fourth r))))
  (let ((r (pp-route :head "/p/files/images/mf-05-report.pdf")))
    (is (equal 200 (first r)))
    (is (equal "application/pdf" (getf (third r) :content-type))))
  ;; svg and html stay off the route
  (dolist (path '("/p/files/images/mf-06-logo.svg"
                  "/p/files/images/mf-07-page.html"))
    (is (equal 404 (first (pp-route :get path))) "~a" path))
  ;; the renderer does not authorize: the private image's path is on
  ;; the page, and is a 404 at the route
  (is (equal 404 (first (pp-route :get "/p/files/images/mf-08-private.png"))))
  (is (search "/p/files/images/mf-08-private.png"
        (pp-media-page "Gallery post"))))

(test media-http-pdf
  (let* ((r (pp-http "/p/files/images/mf-05-report.pdf"))
         (stored (pp-file-bytes (fs-path :images "/mf-05-report.pdf"))))
    (is (equal 200 (getf r :code)))
    (is (equal "application/pdf" (pp-http-header r "Content-Type")))
    (is (equal (write-to-string (length stored))
          (pp-http-header r "Content-Length")))
    (is (equalp stored (getf r :body)))
    (is (equal "public, max-age=3600"
          (pp-http-header r "Cache-Control")))
    (is (equal "nosniff"
          (pp-http-header r "X-Content-Type-Options")))
    (let ((h (pp-http "/p/files/images/mf-05-report.pdf" :method :head)))
      (is (equal 200 (getf h :code)))
      (is (equal "application/pdf" (pp-http-header h "Content-Type")))
      (is (zerop (length (getf h :body)))))))

;;
;; Page types under /p/ (item C) — on the seeded
;; public-pages-page-test fixture (run-public-pages-page-tests).
;;

(defparameter *pp-page-long-url*
  (concatenate 'string
    "https://example.test/"
    (make-string 159 :initial-element #\a))
  "A 180-character unbroken URL for the wide-content tests.")

(defun pp-page-seed ()
  "Seed the public-pages-page-test fixture with four :pages rows
(home, about, colophon, script — leaving contact unwritten) and one
public :posts row carrying wide content (a 180-character URL, a
five-column table of unbroken 20-character tokens, a two-column short
table, and a two-column table inside a bullet list item). Returns a
plist of inserted ids."
  (let* ((home
           (be-insert :pages
             (list :slug "home"
               :title "Welcome to the test site"
               :body (format nil
                       "Read [link](/p/about/).~%~%<script>alert(1)</script>"))
             "admin"))
         (about
           (be-insert :pages
             (list :slug "about"
               :title "About us"
               :body "We **build** apps.")
             "admin"))
         (colophon
           (be-insert :pages
             (list :slug "colophon"
               :title "How this site is made"
               :rating 4
               :notes (format nil "line one~%line two")
               :body "Built with *Data UI*."
               :snippet "(defun f () 1)"
               :level "advanced"
               :published :true)
             "admin"))
         (script
           (be-insert :pages
             (list :slug "script"
               :title "Script"
               :body "SECRET-SCRIPT-BODY")
             "admin"))
         (tok (lambda (c) (make-string 20 :initial-element c)))
         (post-body
           (format nil
             "Long link: ~a~%~%~
| ~a | ~a | ~a | ~a | ~a |~%~
|---|---|---|---|---|~%~
| ~a | ~a | ~a | ~a | ~a |~%~%~
| A | B |~%~
|---|---|~%~
| 1 | 2 |~%~%~
- List item with a table:~%~%    | X | Y |~%    |---|---|~%    | 3 | 4 |"
             *pp-page-long-url*
             (funcall tok #\A) (funcall tok #\B) (funcall tok #\C)
             (funcall tok #\D) (funcall tok #\E)
             (funcall tok #\f) (funcall tok #\g) (funcall tok #\h)
             (funcall tok #\i) (funcall tok #\j)))
         (post
           (be-insert :posts
             (list :title "Wide post" :body post-body)
             "admin" :roles '("public"))))
    (list :home home :about about :colophon colophon
      :script script :post post)))

(def-suite public-pages-page-suite
  :description "Public /p/ rendering for :page t types (C)")

(in-suite public-pages-page-suite)

(test pp-page-eligibility
  (is-false (public-type-p :about))
  (is-true (public-type-p :posts))
  (is-true (public-page-type-p :about))
  (is-true (public-page-type-p :contact))
  (is-false (public-page-type-p :posts))
  (is-false (public-page-type-p :script))
  (let ((*top-level-settings*
          (list* :guest-allowed nil *top-level-settings*)))
    (is (null (public-page-types)))
    (is (null (render-page-document :about :origin *pp-origin*))))
  (unwind-protect
      (progn
        (a:remove-resource-role *rbac* (type-resource-name :about) "public")
        (is (null (render-page-document :about :origin *pp-origin*)))
        (is (equal 404 (first (pp-route :get "/p/about/")))))
    (a:add-resource-role *rbac* (type-resource-name :about) "public")))

(test pp-page-read
  (let ((home (guest-page-record :home)))
    (is-true home)
    (is (equal "Welcome to the test site"
          (getf (getf home :record) :title)))
    (is (search "[link](/p/about/)" (getf (getf home :record) :body))))
  (is (null (guest-page-record :contact)))
  (is (null (guest-page-record :script)))
  (is (null (guest-page-record :posts))))

(test pp-page-hidden-tab-published
  "The hidden Colophon has a guest projection and a public permalink."
  (is-true (public-page-type-p :colophon))
  (is (equal '(:home :about :colophon) (written-public-pages)))
  (let* ((*public-origin* *pp-origin*)
         (page (be-list :colophon *guest-user*))
         (record (first (getf page :records))))
    (is (= 1 (getf page :total)))
    (is (equal (getf *fixture* :colophon) (getf record :id)))
    (is (equal "How this site is made" (getf record :title)))
    (is (equal "http://public-pages.test/p/colophon/"
          (getf record :public-url)))
    (is (equal "Built with *Data UI*."
          (u:tree-get (guest-page-record :colophon) :record :body))))
  (let ((response (pp-route :get "/p/colophon/")))
    (is (= 200 (first response)))
    (is (search "<a href=\"/#/app?type=colophon\">Open in app</a>"
          (third response))))
  (is (search "<li><a href=\"/p/colophon/\">Colophon</a></li>"
        (render-root-index :origin *pp-origin*))))

(test pp-page-hidden-tab-unpublished
  "Unpublishing removes the document and its links. The app can
still open the authorized page in its empty state."
  (let ((id (getf *fixture* :colophon)))
    (unwind-protect
        (progn
          (be-update :pages id '(:published :false) "admin")
          (let ((entry (find :colophon (be-types *guest-user*)
                         :key (lambda (e) (getf e :name))))
                (page (be-list :colophon *guest-user*)))
            (is (eq t (getf entry :hide-tab)))
            (is (eq t (getf entry :page-type)))
            (is (eq :true (getf page :page-type)))
            (is (= 0 (getf page :total)))
            (is (null (getf page :records))))
          (is-true (public-page-type-p :colophon))
          (is (null (guest-page-record :colophon)))
          (is (= 404 (first (pp-route :get "/p/colophon/"))))
          (is (equal '(:home :about) (written-public-pages)))
          (dolist (doc (list (render-root-index :origin *pp-origin*)
                         (render-type-index :posts :origin *pp-origin*)
                         (render-sitemap :origin *pp-origin*)))
            (is (search "/p/about/" doc))
            (is (null (search "/p/colophon/" doc)))))
      (be-update :pages id '(:published :true) "admin")))
  (is (= 200 (first (pp-route :get "/p/colophon/")))))

(defun pp-assert-code-module (response)
  "The one executable script must match the sole CSP script source,
  computed from the actual bytes between the delivered tags."
  (let* ((html (third response))
         (csp (pp-header (second response) "Content-Security-Policy"))
         (tag "<script type=\"module\">")
         (pos (search tag html))
         (end (and pos (search "</script>" html :start2 pos))))
    (is (= 1 (pp-media-count tag html)))
    (is (= 2 (pp-media-count "<script" html)))
    (is-true (pp-media-json-ld html))
    (is-true end)
    (when end
      (let* ((js (subseq html (+ pos (length tag)) end))
             (hash (ironclad:digest-sequence :sha256
                     (b:string-to-octets js :encoding :utf-8))))
        (is (equal (format nil "script-src 'sha256-~a'"
                     (cl-base64:usb8-array-to-base64-string hash))
              (find-if (lambda (s) (u:starts-with s "script-src"))
                (re:split "; " csp))))))))

(test pp-page-code-policy
  (pp-assert-code-module (pp-route :get "/p/colophon/"))
  (let ((*top-level-settings*
          (list* :landing-page :colophon *top-level-settings*)))
    (pp-assert-code-module (pp-route :get "/p/")))
  (let ((root (pp-route :get "/p/")))
    (is (= 1 (pp-media-count "<script" (third root))))
    (is (null (search "script-src"
                (pp-header (second root) "Content-Security-Policy"))))))

(test pp-page-body
  (let ((home (render-root-document :origin *pp-origin*)))
    (is (search "<h1>Welcome to the test site</h1>" home))
    (is (search "<a href=\"/p/about/\">link</a>" home))
    (is (search "&lt;script&gt;alert(1)&lt;/script&gt;" home))
    (is (null (search "class=\"meta\"" home))))
  (let* ((col (render-page-document :colophon :origin *pp-origin*))
         (dl1 (search "<dl class=\"fields\">" col))
         (md (search "<p>Built with <em>Data UI</em>.</p>" col))
         (dl2 (and md (search "<dl class=\"fields\">" col :start2 md))))
    (is (search "<article><h1>Colophon</h1>" col))
    (is (search "<dt>Title</dt><dd>How this site is made</dd>" col))
    (is (search "<dt>Rating</dt><dd>4</dd>" col))
    (is (search (format nil "<dt>Notes</dt><dd class=\"prewrap\">line one~%line two</dd>")
          col))
    (is (search "<pre><code>(defun f () 1)</code></pre>" col))
    (is (search "Copy Code</button>" col))
    (is (null (search ">Snippet<" col)))
    (is (search "<dt>Level</dt><dd>advanced</dd>" col))
    (is (search "<dt>Published</dt><dd>Yes</dd>" col))
    (is-true (and dl1 md dl2 (< dl1 md dl2))))
  (is (search "dl.fields dd{margin:0;min-width:0;overflow-wrap:anywhere}"
        +public-style+))
  (is (search "dl.fields dd.prewrap{white-space:pre-wrap}" +public-style+))
  (is (search "dl.fields pre{margin:0}" +public-style+))
  (is (search "pre{background:#f5f5f5;border:1px solid #eee;padding:.75rem;overflow-x:auto}"
        +public-style+))
  (let ((col-id (getf *fixture* :colophon)))
    (unwind-protect
        (progn
          (be-update :pages col-id (list :notes "") "admin")
          (let ((col (render-page-document :colophon :origin *pp-origin*)))
            (is (null (search "<dt>Notes</dt>" col)))
            (is (null (search "class=\"prewrap\"" col)))))
      (be-update :pages col-id
        (list :notes (format nil "line one~%line two")) "admin"))))

(test pp-page-heading-slot
  (let ((id (be-insert :styling
              (list :name "heading"
                :value "<span style=\"color: #900; font-size: 2.4rem\">X</span>")
              "admin")))
    (unwind-protect
        (let* ((html (render-page-document :about :origin *pp-origin*))
               (pos (search "<h1 style=\"" html)))
          (is-true pos)
          (when pos
            (let ((end (search "</h1>" html :start2 pos)))
              (is-true end)
              (when end
                (let ((tag (subseq html pos end)))
                  (is (search "color: #900" tag))
                  (is (search "font-size: 2.4rem" tag)))))))
      (be-delete :styling id "admin")))
  (is (null (styling-first-style nil)))
  (is (null (styling-first-style "")))
  (is (null (styling-first-style "<span>X</span>")))
  (is (null (styling-first-style "<span style=\"  \">X</span>")))
  (is (null (styling-first-style "<script>")))
  (is (equal "color: #900"
        (styling-first-style
          "<span style=\"color: #900\">X</span><span style=\"color: #009\">Y</span>"))))

(test pp-record-heading-slot
  "The heading styling slot styles a record page's <h1> too:
render-record-intro reads the slot unconditionally, so a type with
no heading field at all (this fixture's :posts title is a
:textbox) takes the style, and deleting the row gives back exactly
the bare <h1> — pp-page-wide-content renders the same record
with no styling row."
  (let ((id (be-insert :styling
              (list :name "heading"
                :value
                  "<span style=\"color: #900; font-size: 2.4rem\">X</span>")
              "admin")))
    (unwind-protect
        (let* ((html (render-record-document :posts
                      (getf *fixture* :post)
                      :origin *pp-origin*))
               (pos (search "<h1 style=\"" html))
               (end (and pos (search ">" html :start2 pos))))
          (is-true pos)
          (when end
            (let ((tag (subseq html pos (1+ end))))
              (is (search "color: #900" tag))
              (is (search "font-size: 2.4rem" tag)))))
      (be-delete :styling id "admin")))
  (is (search "<h1>Wide post</h1>"
        (render-record-document :posts (getf *fixture* :post)
          :origin *pp-origin*))))

(test pp-page-head
  (let* ((html (render-page-document :about :origin *pp-origin*))
         (ld (pp-media-json-ld html)))
    (is (search "<title>About us – Public Pages Page Test</title>" html))
    (is (search "<link rel=\"canonical\" href=\"http://public-pages.test/p/about/\">"
          html))
    (is (search "property=\"og:type\" content=\"website\"" html))
    (is (search "<meta name=\"description\" content=\"We build apps.\">" html))
    (is (search "property=\"og:site_name\" content=\"Public Pages Page Test\""
          html))
    (is (= 1 (pp-media-count "<script" html)))
    (is (search "<script type=\"application/ld+json\">" html))
    (is-true ld)
    (when ld
      (is (equal "WebPage" (gethash "@type" ld)))
      (is (equal "About us" (gethash "name" ld)))
      (is (equal "http://public-pages.test/p/about/" (gethash "url" ld)))
      (is (equal "We build apps." (gethash "description" ld))))
    (is (null (search "article:" html)))
    (is (null (search "rel=\"alternate\"" html)))
    (is (null (search "og:image" html)))))

(test pp-page-viewport
  (let* ((post-id (getf *fixture* :post))
         (docs (list (render-root-document :origin *pp-origin*)
                 (render-page-document :about :origin *pp-origin*)
                 (render-type-index :posts :origin *pp-origin*)
                 (render-record-document :posts post-id :origin *pp-origin*)))
         (prefix "<head><meta name=\"viewport\" content=\"width=device-width, initial-scale=1\"><title>"))
    (dolist (doc docs)
      (is (search prefix doc))
      (is (= 1 (pp-media-count "<meta name=\"viewport\"" doc))))
    (let ((r (pp-route :get "/p/contact/")))
      (is (equal 404 (first r)))
      (is (null (search "name=\"viewport\"" (third r)))))))

(test pp-page-wide-content
  (is (search "body{margin:0;font-family:system-ui,-apple-system,sans-serif;background:#ffffff;color:#1a1a1a;line-height:1.6;overflow-wrap:anywhere}"
        +public-style+))
  (is (search ".table-scroll{overflow-x:auto;overflow-wrap:normal}"
        +public-style+))
  (is (search "table{border-collapse:collapse;width:100%;margin-top:1rem}"
        +public-style+))
  (is (search ":is(main,article)>.table-scroll{display:flex;width:calc(100vw - 2rem);margin-left:calc(50% - 50vw + 1rem)}"
        +public-style+))
  (is (search ":is(main,article)>.table-scroll>table{flex:0 0 44rem;width:auto;max-width:100%;margin-left:auto;margin-right:auto}"
        +public-style+))
  (let ((tbl (markdown-html "| a | b |
|---|:-:|
| 1 | 2 |")))
    (is (u:starts-with tbl "<div class=\"table-scroll\"><table>"))
    (is (u:ends-with tbl "</table></div>")))
  (let ((html (render-record-document :posts (getf *fixture* :post)
                :origin *pp-origin*)))
    (is (= 3 (pp-media-count "<div class=\"table-scroll\"><table>" html)))
    (is (= 3 (pp-media-count "</table></div>" html)))
    (is (search (format nil "<p>Long link: ~a</p>" *pp-page-long-url*) html))))

(test pp-page-root
  (is (equal (render-root-document :origin *pp-origin*)
        (render-page-document :home :origin *pp-origin*)))
  (let ((*top-level-settings*
          (list* :landing-page :contact *top-level-settings*)))
    (let ((root (render-root-document :origin *pp-origin*)))
      (is (equal root (render-root-index :origin *pp-origin*)))
      (is (null (search "Contact" root))))
    (dolist (path '("/p/contact" "/p/contact/"))
      (let ((r (pp-route :get path)))
        (is (equal 301 (first r)))
        (is (equal "/p/" (pp-header (second r) "Location")))))
    (let ((r (pp-route :get "/p/")))
      (is (equal 200 (first r)))
      (is (eq :html (fourth r)))
      (is (equal (third r) (render-root-index :origin *pp-origin*))))
    (let ((r (pp-route :get "/p/home")))
      (is (equal 301 (first r)))
      (is (equal "/p/home/" (pp-header (second r) "Location")))))
  (let ((*top-level-settings*
          (list* :landing-page :posts *top-level-settings*)))
    (let* ((root (render-root-document :origin *pp-origin*))
           (p-posts (search "/p/posts/" root))
           (p-home (search "/p/home/" root))
           (p-about (search "/p/about/" root))
           (p-col (search "/p/colophon/" root)))
      (is (equal root (render-root-index :origin *pp-origin*)))
      (is-true (and p-posts p-home p-about p-col
                 (< p-posts p-home p-about p-col))))))

(test pp-page-footer-and-sitemap
  (let* ((posts-html (render-type-index :posts :origin *pp-origin*))
         (footer-pos (search "<footer class=\"site\">" posts-html))
         (footer (and footer-pos (subseq posts-html footer-pos))))
    (is-true footer)
    (when footer
      (is (search "<a href=\"/p/\">Home</a>" footer))
      (is (search "<a href=\"/p/about/\">About</a>" footer))
      (is (search "<a href=\"/p/colophon/\">Colophon</a>" footer))
      (is (null (search "Contact" footer)))
      (is (null (search "Script" footer)))))
  (let ((sm (render-sitemap :origin *pp-origin*)))
    (is (= 1 (pp-media-count
               "<loc>http://public-pages.test/p/</loc>" sm)))
    (is (search "<url><loc>http://public-pages.test/p/about/</loc></url>"
          sm))
    (is (search "<url><loc>http://public-pages.test/p/colophon/</loc></url>"
          sm))
    (is (null (search "/p/contact/" sm)))
    (is (null (search "/p/home/" sm)))
    (is (null (search "/p/script/" sm)))))

(test pp-page-routes
  (let ((r (pp-route :get "/p/about/")))
    (is (equal 200 (first r)))
    (is (eq :html (fourth r)))
    (is (equal (render-page-document :about :origin *pp-origin*)
          (third r)))
    (is (equal "public, max-age=60"
          (pp-header (second r) "Cache-Control")))
    (is-true (pp-header (second r) "Content-Security-Policy")))
  (let ((r (pp-route :get "/p/about")))
    (is (equal 301 (first r)))
    (is (equal "/p/about/" (pp-header (second r) "Location"))))
  (dolist (path '("/p/home" "/p/home/"))
    (let ((r (pp-route :get path)))
      (is (equal 301 (first r)))
      (is (equal "/p/" (pp-header (second r) "Location")))))
  (let ((r (pp-route :get "/p/contact")))
    (is (equal 301 (first r)))
    (is (equal "/p/contact/" (pp-header (second r) "Location"))))
  (let ((r (pp-route :get "/p/contact/")))
    (is (equal 404 (first r)))
    (is (equal "no-store" (pp-header (second r) "Cache-Control")))
    (is (eq :text (fourth r)))
    (is (null (search "<!DOCTYPE" (third r)))))
  (let ((about-id (getf *fixture* :about)))
    (dolist (path (list "/p/script" "/p/script/"
                    (format nil "/p/about/~a" about-id)
                    (format nil "/p/about/~a/" about-id)
                    "/p/about/rss.xml" "/p/nope/"))
      (let ((r (pp-route :get path)))
        (is (equal 404 (first r)) "~a" path)
        (is (null (search "SECRET-SCRIPT-BODY" (third r))) "~a" path))))
  (is (null (search "SECRET-SCRIPT-BODY"
              (render-root-document :origin *pp-origin*))))
  (is (null (search "SECRET-SCRIPT-BODY"
              (render-sitemap :origin *pp-origin*)))))

(test pp-page-wire
  (let ((*public-origin* *pp-origin*))
    (let* ((about-rec (first (getf (be-list :about "admin") :records)))
           (home-rec (first (getf (be-list :home "admin") :records)))
           (script-rec (first (getf (be-list :script "admin") :records)))
           (contact-recs (getf (be-list :contact "admin") :records))
           (post-rec (first (getf (be-list :posts "admin") :records))))
      (is (equal "http://public-pages.test/p/about/"
            (getf about-rec :public-url)))
      (is (equal "http://public-pages.test/p/"
            (getf home-rec :public-url)))
      (is (not (member :public-url (u:plist-keys script-rec))))
      (is (null contact-recs))
      (is (equal (format nil "http://public-pages.test/p/posts/~a"
                   (getf *fixture* :post))
            (getf post-rec :public-url))))
    (let ((*top-level-settings*
            (list* :guest-allowed nil *top-level-settings*)))
      (let ((about-rec (first (getf (be-list :about "admin") :records)))
            (home-rec (first (getf (be-list :home "admin") :records))))
        (is (not (member :public-url (u:plist-keys about-rec))))
        (is (not (member :public-url (u:plist-keys home-rec))))))))

(defun pp-http-no-redirect (path)
  "Like pp-http, with :redirect nil so a 301 response is inspected
directly rather than followed by drakma."
  (multiple-value-bind (body code response-headers)
    (dr:http-request
      (format nil "http://~a:~a~a" *http-host* *http-port* path)
      :method :get
      :redirect nil
      :decode-content nil
      :preserve-uri t)
    (list :body body :code code
      :headers (loop for h in response-headers
                 collect (cons (car h) (cdr h))))))

(test pp-page-http
  (let ((r (pp-http "/p/")))
    (is (equal 200 (getf r :code)))
    (is (equal "text/html; charset=utf-8"
          (pp-http-header r "Content-Type")))
    (is-true (pp-http-header r "Content-Security-Policy"))
    (is (equal (render-root-document) (pp-http-text r))))
  (let ((r (pp-http-no-redirect "/p/about")))
    (is (equal 301 (getf r :code)))
    (is (equal "/p/about/" (pp-http-header r "Location"))))
  (let ((r (pp-http "/p/about/")))
    (is (equal 200 (getf r :code))))
  (let ((r (pp-http "/p/contact/")))
    (is (equal 404 (getf r :code)))
    (is (equal "no-store" (pp-http-header r "Cache-Control")))))

;;
;; Record pages: :code and :textarea rows in the scalar <dl> (item
;; "Code does not render correctly in /p/")
;;

(defparameter *pp-code-source* (format nil "(defun f (x))~%  (+ x 1))"))
(defparameter *pp-code-notes* (format nil "line one~%line two"))

(defun pp-code-seed ()
  "Seed two public listings and one record with Markdown code only."
  (flet ((snippet (name &rest data)
            (be-insert :snippets (list* :name name data)
              "admin" :roles '("public"))))
    (list
      :lisp (snippet "Lisp snippet"
              :body "A *small* function."
              :demo-url "https://demo.example/test?a=1&b=2"
              :model *pp-code-source*
              :patch "(defvar *n* 1)"
              :notes *pp-code-notes*
              :level "advanced")
      :markup (snippet "Markup snippet"
                :body "Angles and quotes."
                :model (format nil "<b> & \"q\" it's~c~%</code><script>"
                         #\Return)
                :level "basic")
      :plain (snippet "Markdown only"
               :body (format nil "```lisp~%(+ 1 2)~%```")
               :manual "https://example.org/reference#start"
               :model "   "))))

(def-suite public-code-suite
  :description
  "Public record pages: :code and :textarea rows in the scalar <dl>")

(in-suite public-code-suite)

(defun pp-code-article (key)
  "The <article> onward of the seeded snippet KEY's record document."
  (pp-media-article
    (render-record-document :snippets (getf *fixture* key)
      :origin *pp-origin*)))

(test pp-code-rows
  (let* ((article (pp-code-article :lisp))
         (dl (search "<dl class=\"fields\">" article))
         (md (search "<p>A <em>small</em> function.</p>" article))
         (model (search ">Model Code<" article))
         (patch (search "<pre><code>(defvar *n* 1)" article))
         (notes (search "<dt>Notes</dt>" article))
         (level (search "<dt>Level</dt>" article)))
    ;; The full source is present without executing the module. Each
    ;; listing gets a button, even when its field label is hidden.
    (is (search
          (format nil "<pre><code>~a</code></pre>" *pp-code-source*)
          article))
    (is (= 2 (pp-media-count "hidden>Copy Code</button>" article)))
    (is (= 2 (pp-media-count "<dd class=\"listing\">" article)))
    ;; :textarea — the page document's prewrap cell
    (is (search
          (format nil "<dt>Notes</dt><dd class=\"prewrap\">~a</dd>"
            *pp-code-notes*)
          article))
    (is (null (search "Patch" article)))
    ;; every other widget: the plain row it had before
    (is (search "<dt>Level</dt><dd>advanced</dd>" article))
    ;; one <dl>, after the markdown body, rows in View-form order
    (is (= 1 (pp-media-count "<dl class=\"fields\">" article)))
    (is-true (and md dl model patch notes level
               (< md dl) (< dl model) (< model patch) (< patch notes)
               (< notes level)))))

(test pp-code-escapes
  (let* ((html (render-record-document :snippets (getf *fixture* :markup)
                  :origin *pp-origin*))
         (article (pp-media-article html)))
    ;; the value is text, never markup
    (is (search
          (concatenate 'string
            "<pre><code>&lt;b&gt; &amp; &quot;q&quot; it&#39;s&#13;"
            (string #\Newline) "&lt;/code&gt;&lt;script&gt;</code></pre>")
          article))
    (is (null (search "<script" article)))
    (is (= 2 (pp-media-count "<script" html)))
    ;; NULL :patch / :notes contribute no row
    (is (= 1 (pp-media-count "<pre><code>" article)))
    (is (= 1 (pp-media-count "Copy Code</button>" article)))
    (is (null (search "<dt>Notes</dt>" article)))))

(test pp-code-scalar-field-row-p
  (let ((code-row (lambda (value)
                    (scalar-field-row-p :snippets :model
                      (list :model value)))))
    (is-true (funcall code-row *pp-code-source*))
    (is-false (funcall code-row nil))
    (is-false (funcall code-row :null))
    ;; blank text of a :code widget: no <pre> box for nothing
    (is-false (funcall code-row ""))
    (is-false (funcall code-row (format nil " ~%  ")))
    ;; the rule is the :code widget's alone — a blank text of any
    ;; other widget keeps its row, as before
    (is-true (scalar-field-row-p :snippets :level (list :level "")))
    (is-true (scalar-field-row-p :snippets :notes (list :notes "")))))

(test pp-code-row-printer
  ;; the one row printer both document bodies call
  (let ((fields (list :model *pp-code-source* :patch "x"
                  :notes *pp-code-notes* :level "advanced"))
        (def (lambda (key)
               (u:tree-get *compiled-model* :snippets :fields key))))
    (let ((model (render-field-row :snippets :model (funcall def :model)
                   fields))
          (patch (render-field-row :snippets :patch (funcall def :patch)
                   fields)))
      (is (search ">Model Code<" model))
      (is (search "<pre><code>x</code></pre>" patch))
      (is (null (search "Patch" patch))))
    (is (equal
          (format nil "<dt>Notes</dt><dd class=\"prewrap\">~a</dd>"
            *pp-code-notes*)
          (render-field-row :snippets :notes (funcall def :notes) fields)))
    (is (equal "<dt>Level</dt><dd>advanced</dd>"
          (render-field-row :snippets :level (funcall def :level) fields)))))

(test pp-code-null-code
  (let ((id (getf *fixture* :lisp)))
    (unwind-protect
        (progn
          ;; clear-to-NULL: no row, no label, no box
          (be-update :snippets id (list :model nil) "admin")
          (let ((article (pp-code-article :lisp)))
            (is (null (search "Model Code" article)))
            (is (= 1 (pp-media-count "<pre><code>" article)))))
      (be-update :snippets id (list :model *pp-code-source*) "admin"))))

(test pp-code-route
  (let* ((path (format nil "/p/snippets/~a" (getf *fixture* :lisp)))
         (r (pp-route :get path)))
    (is (equal 200 (first r)))
    (is (equal :html (fourth r)))
    (pp-assert-code-module r)
    (is (equal (second r) (second (pp-route :head path)))))
  ;; Neither a Markdown fence nor an empty :code field opts a page in.
  (let* ((path (format nil "/p/snippets/~a" (getf *fixture* :plain)))
         (r (pp-route :get path)))
    (is (search "<code class=\"language-lisp\">" (third r)))
    (is (= 1 (pp-media-count "<script" (third r))))
    (is (null (search "Copy Code" (third r))))
    (is (null (search "script-src"
                (pp-header (second r) "Content-Security-Policy"))))))

(test pp-featured-link
  (let* ((article (pp-code-article :lisp))
         (link (search "href=\"https://demo.example/test?a=1&amp;b=2\""
                 article)))
    (is-true (and link (< link (search "A <em>small" article))))
    (is (= 1 (pp-media-count "demo.example" article)))
    (is (= 1 (pp-media-count "Try &amp; explore" article)))
    (is (null (search "<dt>Application</dt>" article)))
    (is (search "target=\"_blank\" rel=\"noopener noreferrer\"" article)))
  (dolist (url '(nil :null " " "//example.org/" "javascript:alert(1)"
                 "https://user@example.org" "https:///missing-host"
                 "https://example.org/x y" "/p/not-an-external-link"
                 "https://example.org\\other"))
    (let ((article (render-record-body :snippets
                     (list :record (list :name "No link" :demo-url url
                                     :manual url)))))
      (is (null (search "<a " article)))
      (is (null (search "<dl" article)))
      (is (null (search "Try &amp; explore" article))))))

(test pp-link-widget
  ;; The same caption reaches the app; no special Model Bank field names.
  (let ((forms (fe-fields :snippets "guest")))
    (dolist (form '(:list-form :view-form :add-form :update-form))
      (is (eq :link (u:tree-get forms form :demo-url :widget)))
      (is (equal "Try & explore" (u:tree-get forms form :demo-url :open-label))))
    (is (equal "Open" (u:tree-get forms :view-form :manual :open-label))))
  (let ((article (pp-code-article :plain)))
    (is (search "<dt>Manual</dt>" article))
    (is (search "href=\"https://example.org/reference#start\"" article))
    (is (search ">Open <span" article))
    (is (null (search "<button" article))))
  ;; A pre-:link featured textbox still uses its own field label.
  (is (search ">Visit &amp; read <span"
        (render-web-link '(:ui (:widget :textbox :label "Visit & read"))
          "https://example.org/"))))
