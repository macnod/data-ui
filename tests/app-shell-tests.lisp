(in-package :data-ui)

;; The app shell's meta block and <noscript> link (item "App shell meta
;; tags and public-site link") on the seeded public-pages-page-test
;; fixture — :guest-allowed t, :title "Public Pages Page Test",
;; :landing-page :home — so the gate admits the model and /p/ serves
;; the landing page's document. Direct tests may let-bind
;; *top-level-settings* and *compiled-model*; the live tests setf what
;; the server's thread must see, and each installs a throwaway web
;; root. pp-route, pp-http, pp-http-text, pp-http-header,
;; pp-assert-spa-shell and pp-file-bytes come from
;; tests/public-pages-tests.lisp, which run-app-shell-tests loads first.

(def-suite app-shell-suite
  :description "The SPA shell's meta block and <noscript> link to /p/")

(in-suite app-shell-suite)

(defparameter *as-title* "Public Pages Page Test"
  "The fixture's site title — site-chrome's :title.")

(defparameter *as-raw-description* "Read link.<script>alert(1)</script>"
  "The landing page's description as page-description returns it for
the :home body pp-page-seed writes — the raw HTML kept as text.")

(defparameter *as-description* "Read link.&lt;script&gt;alert(1)&lt;/script&gt;"
  "The raw description after html-attribute: the raw HTML is escaped,
never markup.")

(defparameter *as-sample-shell*
  (format nil "<!DOCTYPE html>
<html lang=\"en\">
  <head>
    <meta charset=\"UTF-8\" />
    <title>Data UI</title>
    <link rel=\"stylesheet\" href=\"/assets/app.css\">
  </head>
  <body>
    <div id=\"root\"></div>
  </body>
</html>~%")
  "A fixed sample shell in the built shell's shape: the </head> and
<body> lines carry two spaces, as web/dist/index.html's do.")

(defparameter *as-expected-block*
  (format nil "<meta name=\"description\" content=\"~a\">
<meta property=\"og:type\" content=\"website\">
<meta property=\"og:title\" content=\"~a\">
<meta property=\"og:description\" content=\"~a\">
<meta property=\"og:site_name\" content=\"~a\">
<meta name=\"twitter:card\" content=\"summary\">"
    *as-description* *as-title* *as-description* *as-title*)
  "render-shell-block's six lines on the fixture's values, in order.")

(defparameter *as-expected-shell*
  (format nil "<!DOCTYPE html>
<html lang=\"en\">
  <head>
    <meta charset=\"UTF-8\" />
    <title>Data UI</title>
    <link rel=\"stylesheet\" href=\"/assets/app.css\">
    <meta name=\"description\" content=\"~a\">
    <meta property=\"og:type\" content=\"website\">
    <meta property=\"og:title\" content=\"~a\">
    <meta property=\"og:description\" content=\"~a\">
    <meta property=\"og:site_name\" content=\"~a\">
    <meta name=\"twitter:card\" content=\"summary\">
  </head>
  <body>
    ~a
    <div id=\"root\"></div>
  </body>
</html>~%"
    *as-description* *as-title* *as-description* *as-title*
    +shell-noscript+)
  "The sample shell described: the six tags at four spaces before
</head>, the <noscript> link at four between <body> and
<div id=\"root\"> — two past the indentation of the line each joins.")

(defun as-subsequence-p (part whole)
  "T when every character of PART appears in WHOLE in order — a splice
that only inserts keeps all of PART's bytes."
  (loop with at = 0
    for ch across part
    do (setf at (position ch whole :start at))
    unless at
    return nil
    do (incf at)
    finally (return t)))

(defun as-web-root ()
  "A fresh throwaway web root for one live test, under the temporary
directory and unique per call (so runs are order-independent):
index.html in the built shell's shape and one real file, asset.txt.
Returns (:root <namestring> :index <pathname>)."
  (let* ((root (merge-pathnames
                 (format nil "data-ui-app-shell-test-~d-~d/"
                   (get-universal-time) (random 1000000))
                 (uiop:temporary-directory)))
         (index (merge-pathnames "index.html" root)))
    (ensure-directories-exist root)
    (u:spew *as-sample-shell* index)
    (u:spew "asset bytes" (merge-pathnames "asset.txt" root))
    (list :root (namestring root) :index index)))

(defun as-cleanup (root)
  "Best-effort removal of a throwaway web root."
  (ignore-errors
    (uiop:delete-directory-tree (truename root)
      :validate t :if-does-not-exist :ignore)))

(defmacro with-as-web-root ((root index) &body body)
  "Install a throwaway web root as *web-directory* while BODY runs,
then remove it and restore the previous web directory. setf, not let:
the server's handler runs on another thread and must see it. ROOT and
INDEX are ignorable — a test that needs neither still installs both."
  (let ((files (gensym "FILES"))
        (saved (gensym "SAVED")))
    `(let* ((,files (as-web-root))
            (,root (getf ,files :root))
            (,index (getf ,files :index))
            (,saved *web-directory*))
       (declare (ignorable ,root ,index))
       (unwind-protect
           (progn
             (setf *web-directory* ,root)
             ,@body)
         (setf *web-directory* ,saved)
         (as-cleanup ,root)))))

(defun as-asset (root)
  "The throwaway web root's one real file."
  (merge-pathnames "asset.txt" (pathname root)))

(defun as-static-answer (index)
  "Assert the static shell's answer on GET / for the index.html at
INDEX: today's answer, pinned — the file's bytes with Last-Modified
and Accept-Ranges: bytes, no Cache-Control, a 304 on If-Modified-Since,
and 206 on Range."
  (let* ((bytes (pp-file-bytes index))
         (r (pp-http "/")))
    (is (equal 200 (getf r :code)))
    (is (equalp bytes (getf r :body)))
    (is-true (pp-http-header r "Last-Modified"))
    (is (equal "bytes" (pp-http-header r "Accept-Ranges")))
    (is (null (pp-http-header r "Cache-Control")))
    (is (equal 304
          (getf (pp-http "/"
                  :headers
                    `(("If-Modified-Since" .
                        ,(pp-http-header r "Last-Modified"))))
            :code)))
    (let ((rr (pp-http "/" :headers '(("Range" . "bytes=0-9")))))
      (is (equal 206 (getf rr :code)))
      (is (equalp (subseq bytes 0 10) (getf rr :body))))))

(test shell-meta-gate
  (let ((meta (shell-meta)))
    (is-true meta)
    (is (equal (getf (site-chrome) :title) (getf meta :title)))
    (is (equal *as-title* (getf meta :title)))
    (is (equal (page-description :home (guest-page-record :home))
          (getf meta :description)))
    ;; the current value, quirks included: plain-markdown-text joins
    ;; the document's blocks with no separator
    (is (equal *as-raw-description* (getf meta :description))))
  ;; guest login off
  (let ((*top-level-settings*
          (list* :guest-allowed nil *top-level-settings*)))
    (is (null (shell-meta))))
  ;; :landing-page names a row type — /p/ is the root index, still 200:
  ;; the todos and Backlog shape, and why "/p/ is 200" is not the gate
  (let ((*top-level-settings*
          (list* :landing-page :posts *top-level-settings*)))
    (is (equal 200 (first (pp-route :get "/p/"))))
    (is (null (shell-meta))))
  ;; :landing-page names a public page type with no content row — /p/
  ;; falls back to the root index
  (let ((*top-level-settings*
          (list* :landing-page :contact *top-level-settings*)))
    (is (null (shell-meta))))
  (let ((*compiled-model* nil))
    (is (null (shell-meta)))))

(test shell-block-tags
  (let ((meta (shell-meta)))
    (is (equal *as-expected-block*
          (render-shell-block (getf meta :title)
            (getf meta :description)))))
  ;; a blank description omits its two tags
  (is (equal (format nil "<meta property=\"og:type\" content=\"website\">
<meta property=\"og:title\" content=\"~a\">
<meta property=\"og:site_name\" content=\"~a\">
<meta name=\"twitter:card\" content=\"summary\">"
              *as-title* *as-title*)
        (render-shell-block *as-title* nil)))
  ;; so does one html-attribute drops (a C0 control)
  (is (equal (format nil "<meta property=\"og:type\" content=\"website\">
<meta property=\"og:title\" content=\"~a\">
<meta property=\"og:site_name\" content=\"~a\">
<meta name=\"twitter:card\" content=\"summary\">"
              *as-title* *as-title*)
        (render-shell-block *as-title*
          (format nil "x~ay" (code-char 1)))))
  ;; a blank title omits its two tags
  (is (equal (format nil "<meta name=\"description\" content=\"~a\">
<meta property=\"og:type\" content=\"website\">
<meta property=\"og:description\" content=\"~a\">
<meta name=\"twitter:card\" content=\"summary\">"
              *as-description* *as-description*)
        (render-shell-block "" *as-raw-description*)))
  ;; " & < > ' come out escaped — through html-attribute, as
  ;; render-head's tags do
  (let ((escaped "&quot;&lt;&amp;&#39;&gt;"))
    (is (equal (format nil "<meta name=\"description\" content=\"~a\">
<meta property=\"og:type\" content=\"website\">
<meta property=\"og:title\" content=\"~a\">
<meta property=\"og:description\" content=\"~a\">
<meta property=\"og:site_name\" content=\"~a\">
<meta name=\"twitter:card\" content=\"summary\">"
                  escaped escaped escaped escaped)
          (render-shell-block "\"<&'>" "\"<&'>"))))
  ;; nothing the item rules out
  (dolist (absent '("og:url" "canonical" "og:image" "<title>" "<link"))
    (is (null (search absent *as-expected-block*)) "~a" absent)))

(test shell-splice
  (let ((spliced (shell-with-block *as-sample-shell*
                    *as-expected-block* +shell-noscript+)))
    ;; this pins the formatting
    (is (equal *as-expected-shell* spliced))
    ;; every original byte is still there, in order
    (is-true (as-subsequence-p *as-sample-shell* spliced))
    (let* ((last-head (search "<link rel=\"stylesheet\"" spliced))
           (first-tag (search "<meta name=\"description\"" spliced))
           (last-tag (search "<meta name=\"twitter:card\"" spliced))
           (close-head (search "</head>" spliced))
           (body (search "<body>" spliced))
           (noscript (search +shell-noscript+ spliced))
           (root (search "<div id=\"root\">" spliced)))
      ;; the tags stand after the last existing head element and
      ;; before </head>
      (is-true (and last-head first-tag last-tag close-head
                (< last-head first-tag last-tag close-head)))
      ;; the <noscript> stands between <body> and <div id="root">
      (is-true (and close-head body noscript root
                (< close-head body noscript root)))
      ;; two spaces past the line each joins — four, on this sample; the
      ;; last tag ends its line and </head> keeps its own
      (is (search (format nil "~%    <meta name=\"description\"") spliced))
      (is (search (format nil "summary\">~%  </head>") spliced))
      (is (search (format nil "~%  <body>~%    <noscript>") spliced))))
  ;; uppercase </HEAD> is found
  (is (equal (format nil "<html>~%  <HEAD>~%    A~%  </HEAD>~%  <BODY>")
        (shell-with-block
          (format nil "<html>~%  <HEAD>~%  </HEAD>~%  <BODY>") "A" nil)))
  ;; </head > is tolerated
  (is (equal (format nil "  <head>~%    A~%  </head >~%")
        (shell-with-block (format nil "  <head>~%  </head >~%") "A" nil)))
  ;; only the first occurrence is used
  (is (equal (format nil "    A~%  </head>~%  </head>")
        (shell-with-block (format nil "  </head>~%  </head>") "A" nil)))
  ;; a start tag with attributes ends where its > is
  (is (equal (format nil "  <body class=\"x\">~%    ~a~%  </body>"
              +shell-noscript+)
        (shell-with-block
          (format nil "  <body class=\"x\">~%  </body>") nil
          +shell-noscript+)))
  ;; a shell with no </head> still gets the <noscript>
  (is (equal (format nil "  <body>~%    ~a~%  </body>" +shell-noscript+)
        (shell-with-block (format nil "  <body>~%  </body>") nil
          +shell-noscript+)))
  ;; a shell with no <body> still gets the tags
  (is (equal (format nil "  <head>~%    A~%  </head>")
        (shell-with-block (format nil "  <head>~%  </head>") "A" nil)))
  ;; neither anchor: back equal; an empty block inserts nothing
  (let ((bare "<html></html>"))
    (is (eq bare (shell-with-block bare "A" +shell-noscript+))))
  (is (equal *as-sample-shell*
        (shell-with-block *as-sample-shell* "" "")))
  ;; an anchor mid-line is joined where it stands, on lines of its own
  (is (equal (format nil "<head>~%  A~%</head>")
        (shell-with-block "<head></head>" "A" nil)))
  (is (equal (format nil "<body>~%  ~a~%<div id=\"root\"></div></body>"
              +shell-noscript+)
        (shell-with-block "<body><div id=\"root\"></div></body>" nil
          +shell-noscript+))))

(test shell-with-meta-document
  (let ((document (shell-with-meta *as-sample-shell* (shell-meta))))
    (is (equal *as-expected-shell* document))
    (is (search (format nil "<meta property=\"og:site_name\" content=\"~a\">"
                  *as-title*)
          document))
    (is (search (format nil "<meta name=\"description\" content=\"~a\">"
                  *as-description*)
          document))
    (is (search +shell-noscript+ document)))
  ;; the gate's nil is this function's argument
  (let ((*top-level-settings*
          (list* :guest-allowed nil *top-level-settings*)))
    (is (null (shell-with-meta *as-sample-shell* (shell-meta)))))
  (let ((*top-level-settings*
          (list* :landing-page :posts *top-level-settings*)))
    (is (null (shell-with-meta *as-sample-shell* (shell-meta))))))

(test shell-http-described
  ;; the item's "curl of / shows the meta tags and the /p/ link"
  (with-as-web-root (root index)
    (let* ((expected (shell-with-meta *as-sample-shell* (shell-meta)))
           (r (pp-http "/")))
      (is (equal 200 (getf r :code)))
      (is (equal "text/html; charset=utf-8"
            (pp-http-header r "Content-Type")))
      (is (equal "public, max-age=60" (pp-http-header r "Cache-Control")))
      (is (null (pp-http-header r "Last-Modified")))
      (is (null (pp-http-header r "Accept-Ranges")))
      (is (equal (write-to-string (length (getf r :body)))
            (pp-http-header r "Content-Length")))
      (is (equal expected (pp-http-text r)))
      (let ((other (pp-http "/login")))
        (is (equal 200 (getf other :code)))
        (is (equal expected (pp-http-text other))))
      ;; no validator: If-Modified-Since and Range change nothing
      (let ((nm (pp-http "/"
                    :headers
                      `(("If-Modified-Since" .
                          ,(h:rfc-1123-date (file-write-date index)))))))
        (is (equal 200 (getf nm :code)))
        (is (equal expected (pp-http-text nm))))
      (let ((rr (pp-http "/" :headers '(("Range" . "bytes=0-9")))))
        (is (equal 200 (getf rr :code)))
        (is (equal expected (pp-http-text rr))))
      ;; HEAD: 200, the same headers, no body
      (let ((h (pp-http "/" :method :head)))
        (is (equal 200 (getf h :code)))
        (is (equal (pp-http-header r "Content-Type")
              (pp-http-header h "Content-Type")))
        (is (equal (pp-http-header r "Cache-Control")
              (pp-http-header h "Cache-Control")))
        (is (equal (pp-http-header r "Content-Length")
              (pp-http-header h "Content-Length")))
        (is (null (pp-http-header h "Last-Modified")))
        (is (zerop (length (getf h :body))))))))

(test shell-http-real-file-untouched
  ;; the real-file branch did not move
  (with-as-web-root (root index)
    (let* ((bytes (pp-file-bytes (as-asset root)))
           (r (pp-http "/asset.txt")))
      (is (equal 200 (getf r :code)))
      (is (equalp bytes (getf r :body)))
      (is-true (pp-http-header r "Last-Modified"))
      (is (equal "bytes" (pp-http-header r "Accept-Ranges")))
      (is (equal 304
            (getf (pp-http "/asset.txt"
                    :headers
                      `(("If-Modified-Since" .
                          ,(pp-http-header r "Last-Modified"))))
              :code))))))

(test shell-http-unchanged
  ;; setf, not let: the server's handler runs on another thread
  (let ((saved-settings *top-level-settings*)
        (old (fdefinition 'shell-text))
        (calls 0))
    (unwind-protect
        (progn
          ;; nothing is read for the block: the gate runs first. A
          ;; lexical count — the redefinition is shared with the
          ;; server's thread.
          (setf (fdefinition 'shell-text)
            (lambda (path)
              (incf calls)
              (funcall old path)))
          ;; the item's "on a model with guest login off the shell is
          ;; unchanged"
          (setf *top-level-settings*
            (list* :guest-allowed nil saved-settings))
          (with-as-web-root (root index)
            (as-static-answer index))
          ;; a guest-enabled model whose /p/ is the root index — todos,
          ;; Backlog
          (setf *top-level-settings*
            (list* :landing-page :posts saved-settings))
          (with-as-web-root (root index)
            (as-static-answer index))
          (is (zerop calls)))
      (setf (fdefinition 'shell-text) old)
      (setf *top-level-settings* saved-settings))))

(test shell-http-error-boundary
  ;; a gate that signals: the file is served as it stands — the
  ;; http-render-error-boundary shape
  (with-as-web-root (root index)
    (let ((old (fdefinition 'shell-meta))
          (bytes (pp-file-bytes index)))
      (unwind-protect
          (progn
            (setf (fdefinition 'shell-meta)
              (lambda () (error "boom")))
            (let ((r (pp-http "/")))
              (is (equal 200 (getf r :code)))
              (is (equalp bytes (getf r :body)))
              (is-true (pp-http-header r "Last-Modified"))
              (is (null (search "og:" (pp-http-text r))))))
        (setf (fdefinition 'shell-meta) old)))))

(test shell-http-no-index
  ;; the installed index.html removed: the missing-file answer is what
  ;; it is today — the SPA's own, never the public route's plain 404
  (with-as-web-root (root index)
    (delete-file index)
    (pp-assert-spa-shell "/")))

(test shell-http-bad-origin
  ;; the one case where a non-nil gate and "/p/ serves the landing
  ;; page's document" part ways, meant, and pinned so no one closes it
  (let ((*public-origin* "https://bad origin"))
    (is-true (shell-meta))
    (signals error (render-root-document)))
  (with-as-web-root (root index)
    (let ((saved *public-origin*)
          (expected (shell-with-meta *as-sample-shell* (shell-meta))))
      (unwind-protect
          (progn
            (setf *public-origin* "https://bad origin")
            (let ((r (pp-http "/")))
              (is (equal 200 (getf r :code)))
              (is (equal expected (pp-http-text r)))
              (is (search "og:site_name" (pp-http-text r)))
              (is (search +shell-noscript+ (pp-http-text r))))
            ;; while /p/ answers the plain 500 that
            ;; http-error-boundary-hides-condition pins
            (let ((r (pp-http "/p/")))
              (is (equal 500 (getf r :code)))
              (is (equal "Internal error" (pp-http-text r)))))
        (setf *public-origin* saved)))))
