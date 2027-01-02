(in-package :data-ui)

;;
;; BEGIN HTML field (the :html widget)
;;
;; Source-edited, sanitized HTML on a stored text column — the
;; designer's fragment grammar of backlog item "HTML widget,
;; stylesheet slot, and CSS selectors" (the designer-facing contract
;; is docs/styling.md). Every value passes two sanitizers, the
;; styling sanitizer's shape (sanitize-styling-html): the
;; cl-sanitize-html policy below is the belt (tags, attributes, URL
;; protocols), and the authoritative Plump walk is the grammar —
;; tags, the lp- class namespace, anchors, media — serialized
;; canonically (text and attribute values escaped, attributes
;; double-quoted).
;;
;; Writes: the engine appends sanitize-html-fields-hook to the
;; pre-create / pre-update hooks of every type that declares the
;; widget (compile-lifecycle-hooks), so a value is cleaned before
;; validate-fields and before anything is bound — and an oversized or
;; otherwise unprocessable value is rejected (report-ve), never
;; truncated. The reopened source is the sanitized result.
;;
;; Reads: clean-html-fields runs over every outgoing copy (rec and
;; list-result, beside blank-password-fields), the belt for rows
;; written around the hook — REPL, SQL, a restored snapshot. There a
;; bad value is omitted, never truncated and never a signal. One
;; caller opts out: be-update reads its row raw (:clean-html nil,
;; like :blank-passwords nil), because that record feeds a write —
;; cleaning an outgoing copy must never rewrite the column it was
;; read from.
;;

(defparameter +html-field-max-length+ 65536
  ":private: Character cap on an HTML field's source and on its
sanitized form — the stylesheet slot's cap.")

(defparameter +html-field-max-depth+ 100
  ":private: Nesting cap of the authoritative walk. Plump nests an
unclosed block inside its predecessor (<p>a<p>b is one chain), so a
run of unclosed tags deepens without limit unless bounded.")

(defparameter +html-field-max-nodes+ 40000
  ":private: Node cap of one walk — the work bound.")

(defparameter +html-field-max-dimension+ 10000
  ":private: Largest img / video width or height, in pixels.")

(defparameter +html-field-max-url-length+ 2000
  ":private: Character cap on one href or src (the app-link query cap
of web/src/urlState.ts).")

(defparameter *html-field-tags*
  '("section" "article" "nav" "header" "footer" "aside" "div" "span"
    "h1" "h2" "h3" "h4" "h5" "h6" "p" "strong" "em" "b" "i" "u" "s"
    "small" "sup" "sub" "code" "pre" "blockquote" "br" "hr" "ul" "ol"
    "li" "dl" "dt" "dd" "table" "caption" "thead" "tbody" "tfoot" "tr"
    "th" "td" "figure" "figcaption" "a" "img" "video")
  ":private: The fragment grammar's tags: the authoritative walk's
:keep set and the belt policy's allowed tags.")

(defparameter *html-field-drop-tags*
  '("script" "style" "noscript" "template" "iframe" "frame" "frameset"
    "object" "embed" "applet" "param" "portal" "svg" "math" "canvas"
    "audio" "map" "area" "form" "input" "button" "textarea" "select"
    "option" "optgroup" "datalist" "output" "label" "fieldset"
    "legend" "progress" "meter" "dialog" "slot" "link" "meta" "title"
    "base" "head" "track" "source" "xmp" "plaintext" "listing"
    "marquee" "keygen" "noembed" "noframes" "basefont" "bgsound")
  ":private: Subtrees the walk removes whole, text included —
active content, foreign content, styling, metadata, embedding,
templates and every form control. Any other unknown tag is unwrapped:
its children survive.")

(defparameter *html-field-block-tags*
  '("section" "article" "nav" "header" "footer" "aside" "div" "h1"
    "h2" "h3" "h4" "h5" "h6" "p" "pre" "blockquote" "hr" "ul" "ol"
    "li" "dl" "dt" "dd" "table" "caption" "thead" "tbody" "tfoot"
    "tr" "th" "td" "figure" "figcaption" "video")
  ":private: The tags whose edges are block boundaries in the
plain-text projection (html-field-plain-text): a line break before
and after, where the rendered fragment shows a break.")

(defparameter *html-field-policy*
  (sh:make-policy
    :allowed-tags *html-field-tags*
    :allowed-attributes
    (append
      (loop for tag in *html-field-tags*
        unless (member tag '("a" "img" "video") :test #'string=)
        collect (cons tag '("class" "title" "aria-label")))
      '(("a" . ("href" "class" "title" "aria-label"))
        ("img" . ("src" "alt" "width" "height" "class" "title"
                  "aria-label"))
        ("video" . ("src" "width" "height" "controls" "playsinline"
                    "preload" "class" "title" "aria-label"))))
    :allowed-protocols '("https" "mailto" "tel")
    :allowed-css-properties nil)
  ":private: The cl-sanitize-html belt policy for an HTML field: the
grammar's tags and attributes, no style attribute, no CSS property.
The authoritative pass owns everything — the library unwraps a
disallowed tag without visiting its children (styling-pass's
finding), so nothing here is trusted on its own.")

;; ---------------------------------------------------------------------------
;; Predicates and keys
;; ---------------------------------------------------------------------------

(defun html-field-p (field-def)
  ":private: T when the compiled (or raw) FIELD-DEF declares
:ui (:widget :html)."
  (eq (u:tree-get field-def :ui :widget) :html))

(defun html-field-keys (type-key)
  ":private: The field keys of compiled TYPE-KEY whose effective
:ui :widget is :html — a page overlay's widget counts, as on every
reader. nil for a type without one, which is most of them."
  (loop with fields = (u:tree-get *compiled-model* type-key :fields)
    for field-key in fields by #'cddr
    for field-def in (cdr fields) by #'cddr
    when (html-field-p field-def)
    collect field-key))

;; ---------------------------------------------------------------------------
;; URL rules
;; ---------------------------------------------------------------------------

(defun html-field-url-shape-ok-p (url)
  ":private: T when URL — a decoded href or src — is a plain ASCII
URL body: at most +html-field-max-url-length+ characters, every one
printable ASCII outside space (no C0 control, whitespace or DEL),
none of \\ < > \" ` { } | ^ (never URL-safe), and every % the head of
a hex pair. Nothing is stripped or repaired — an obfuscated value is
a rejected value."
  (and (stringp url)
       (plusp (length url))
       (<= (length url) +html-field-max-url-length+)
       (not (find-if
              (lambda (c)
                (let ((code (char-code c)))
                  (or (< code 33) (> code 126)
                      (member c '(#\\ #\< #\> #\" #\` #\{ #\} #\|
                                  #\^)))))
              url))
       (let ((bad nil))
         (loop for i from 0 below (length url)
           for c = (char url i)
           when (char= c #\%)
           do (unless (and (< (+ i 2) (length url))
                           (digit-char-p (char url (1+ i)) 16)
                           (digit-char-p (char url (+ i 2)) 16))
                (setf bad t)
                (return nil))
           finally (return (not bad))))))

(defun html-field-segment-ok-p (segment)
  ":private: T for one /p/ path segment: URL-safe characters only
(so no query or fragment hides in it) and, once percent-decoded,
public-segment-safe-p — never empty, . or .., a slash, a backslash or
a control."
  (and (re:scan "^[A-Za-z0-9._~%-]+$" segment)
       (public-segment-safe-p (percent-decode-segment segment))))

(defun html-field-path-ok-p (path)
  ":private: T for a site-absolute /p/ path — /p, /p/ or
/p/<segment>/… — whose every segment passes html-field-segment-ok-p."
  (let* ((segments (re:split "/" path))
         ;; "" before the first slash, an optional "" after the last
         (body (rest (if (and (cdr segments)
                              (string= "" (first (last segments))))
                         (butlast segments)
                         segments))))
    (and (string= "p" (second segments))
         (every #'html-field-segment-ok-p body))))

(defun html-field-media-src-ok (src kind)
  ":private: The media source to keep — /p/files/<type>/<path>, the
public file route's shape: a safe <type> segment, safe path
segments, no query or fragment, and a file extension the route serves
as KIND (:image or :video, through *public-file-content-types*) —
else nil."
  (let ((groups (and (html-field-url-shape-ok-p src)
                     (html-field-path-ok-p src)
                     (nth-value 1
                       (re:scan-to-strings
                         "^/p/files/([A-Za-z0-9-]+)/(.+)$" src)))))
    (when groups
      (let ((rest (aref groups 1)))
        (and (eq (case kind
                   (:image (public-file-kind rest))
                   (:video (and (public-video-p rest) :video)))
                 kind)
             src)))))

(defun html-field-href-ok (href)
  ":private: The href to keep on an <a>, or nil. SHAPE
(html-field-url-shape-ok-p) first — nothing is stripped. Then, on the
lowercased copy (mixed-case schemes are matched, the href is kept as
written): `#/app`, or `#/app?` with a URL-safe query; a safe `/p/`
path; a mailto: address with one @ in the whole URL; a clean tel:
number (clean-tel-url, returned lowercased); or a credential-free
absolute https:// URL (host of letters, digits, dots and dashes, an
optional numeric port). Everything else — other schemes,
protocol-relative //, http:, javascript:, data: — is dropped."
  (when (html-field-url-shape-ok-p href)
    (let ((lower (string-downcase href)))
      (cond
        ((u:starts-with lower "#/app")
          (when (or (string= lower "#/app")
                    (and (u:starts-with lower "#/app?")
                         (re:scan
                           "\\?[A-Za-z0-9._~!$&'()*+,;=:@/?%-]*$"
                           lower)))
            href))
        ((u:starts-with lower "/p/")
          (when (html-field-path-ok-p href) href))
        ((u:starts-with lower "mailto:")
          (when (re:scan "^mailto:[^@\\s]+@[^@\\s]+$" lower) href))
        ((u:starts-with lower "tel:") (clean-tel-url lower))
        ((u:starts-with lower "https://")
          (when (re:scan
                  "^https://[a-z0-9]([a-z0-9.-]*[a-z0-9])?(:[0-9]{1,5})?([/?#]|$)"
                  lower)
            href))))))

;; ---------------------------------------------------------------------------
;; Attribute rules
;; ---------------------------------------------------------------------------

(defun html-field-class-ok (class)
  ":private: The class attribute to keep — its tokens matching
^lp-[A-Za-z0-9_-]+$, first occurrence each, in order, space-joined —
or nil when none does. lp- is the author's namespace: no private
engine class can be borrowed, and no engine rule can catch an
author's class."
  (when (stringp class)
    (let ((kept (remove-duplicates
                  (loop for token in (re:split "\\s+" class)
                    when (re:scan "^lp-[A-Za-z0-9_-]+$" token)
                    collect token)
                  :test #'string= :from-end t)))
      (when kept (format nil "~{~a~^ ~}" kept)))))

(defun html-field-text-ok (text)
  ":private: A free-text attribute value (title, aria-label, alt) —
its string with C0 controls other than tab, newline and return, and
DEL, removed — or nil when VALUE is not a string."
  (when (stringp text)
    (remove-if
      (lambda (c)
        (let ((code (char-code c)))
          (or (= code 127)
              (and (< code 32)
                   (not (member c '(#\Tab #\Newline #\Return)))))))
      text)))

(defun html-field-dimension-ok (value)
  ":private: A width or height attribute as its integer spelling — a
whole number of pixels from 1 to +html-field-max-dimension+ — or
nil."
  (when (and (stringp value) (re:scan "^[0-9]{1,5}$" value))
    (let ((n (parse-integer value)))
      (when (<= 1 n +html-field-max-dimension+)
        (write-to-string n)))))

(defun html-field-attribute (node name)
  ":private: NODE's attribute NAME whatever its case (Plump keeps the
author's spelling), or nil."
  (loop for key being the hash-key of (plump:attributes node)
    when (string-equal key name)
    do (return (plump:attribute node key))))

(defun html-field-replace-with-text (node text)
  ":private: Replace NODE with a text node carrying TEXT, in place
(plump:make-text-node appends to the parent — remove it, then
swap)."
  (let* ((parent (plump:parent node))
         (tnode (plump:make-text-node parent text)))
    (plump:remove-child tnode)
    (plump:replace-child node tnode)))

;; ---------------------------------------------------------------------------
;; Canonical serialization
;; ---------------------------------------------------------------------------

(defparameter *html-field-void-tags* '("br" "hr" "img")
  ":private: The grammar's void elements: serialized without a
closing tag.")

(defun html-field-escape-text (text)
  ":private: TEXT for an HTML text context: & < > escaped, everything
else as written."
  (with-output-to-string (out)
    (loop for ch across text
      do (case ch
           (#\& (write-string "&amp;" out))
           (#\< (write-string "&lt;" out))
           (#\> (write-string "&gt;" out))
           (t (write-char ch out))))))

(defun html-field-escape-attribute (value)
  ":private: VALUE for a double-quoted attribute: & < > \" escaped,
and tab, newline and return as character references — a value the
parser reads back byte for byte."
  (with-output-to-string (out)
    (loop for ch across value
      do (case ch
           (#\& (write-string "&amp;" out))
           (#\< (write-string "&lt;" out))
           (#\> (write-string "&gt;" out))
           (#\" (write-string "&quot;" out))
           (#\Tab (write-string "&#x9;" out))
           (#\Newline (write-string "&#xA;" out))
           (#\Return (write-string "&#xD;" out))
           (t (write-char ch out))))))

(defun html-field-serialize (root)
  ":private: ROOT's children as the canonical string: lowercase tags,
every attribute in name order (Plump's attribute map has no order, so
its own serializer cannot be a fixed point), void elements without a
closing tag, text and attribute values escaped. The spelling
sanitize-html-field stores and html-field-clean re-reads."
  (with-output-to-string (out)
    (labels ((write-node (node)
               (typecase node
                 (plump:text-node
                   (write-string
                     (html-field-escape-text (plump:text node)) out))
                 (plump:element
                   (let ((tag (string-downcase (plump:tag-name node))))
                     (format out "<~a" tag)
                     (loop for name
                       in (sort (loop for key being the hash-key
                                    of (plump:attributes node)
                                    collect (string-downcase key))
                                #'string<)
                         do (format out " ~a=\"~a\"" name
                              (html-field-escape-attribute
                                (html-field-attribute node name))))
                     (write-char #\> out)
                     (unless (member tag *html-field-void-tags*
                                     :test #'string=)
                       (loop for child across (plump:children node)
                         do (write-node child))
                       (format out "</~a>" tag)))))))
      (loop for child across (plump:children root)
        do (write-node child)))))

;; ---------------------------------------------------------------------------
;; The authoritative walk
;; ---------------------------------------------------------------------------

(defun html-field-tag-action (tag)
  ":private: What the walk does with TAG: :keep for a grammar tag,
:drop (the subtree dies with the tag) for a dropped tag, :unwrap
(children survive) for anything else."
  (cond
    ((member tag *html-field-tags* :test #'string-equal) :keep)
    ((member tag *html-field-drop-tags* :test #'string-equal) :drop)
    (t :unwrap)))

(defun html-field-clean-element (node)
  ":private: One kept element reduced to the grammar. Reads the
attributes it may keep first (case-insensitively), removes them all,
then sets the survivors back under their lowercase names: class (lp-
tokens only), title and aria-label on every tag; href on a,
validated. An img keeps a validated /p/files/ image source, its alt
and bounded dimensions — one whose source fails becomes its alt text,
or nothing. A video keeps a validated MP4 source and bounded
dimensions, with controls, playsinline and preload=metadata forced on
and no autoplay, poster, loop or muted — one whose source fails is
removed."
  (let* ((tag (string-downcase (plump:tag-name node)))
         (class (html-field-class-ok (html-field-attribute node "class")))
         (title (nonblank-string-p
                  (html-field-text-ok (html-field-attribute node "title"))))
         (label (nonblank-string-p
                  (html-field-text-ok
                    (html-field-attribute node "aria-label"))))
         (href (and (string= tag "a")
                    (html-field-href-ok (html-field-attribute node "href"))))
         (src (and (member tag '("img" "video") :test #'string=)
                   (html-field-media-src-ok (html-field-attribute node "src")
                     (if (string= tag "img") :image :video))))
         (alt (and (string= tag "img")
                   (html-field-text-ok (html-field-attribute node "alt"))))
         (width (and src (html-field-dimension-ok
                           (html-field-attribute node "width"))))
         (height (and src (html-field-dimension-ok
                            (html-field-attribute node "height"))))
         (names (loop for name being the hash-key of (plump:attributes node)
                  collect name)))
    (dolist (name names) (plump:remove-attribute node name))
    (macrolet ((keep (name value)
                 `(when ,value (plump:set-attribute node ,name ,value))))
      (keep "class" class)
      (keep "title" title)
      (keep "aria-label" label)
      (cond
        ((string= tag "a") (keep "href" href))
        ((string= tag "img")
         (if src
           (progn
             (keep "src" src)
             (when alt (plump:set-attribute node "alt" alt))
             (keep "width" width)
             (keep "height" height))
           ;; an invalid image is not an image: its alt, else nothing
           (if (and alt (plusp (length (string-trim " " alt))))
             (html-field-replace-with-text node alt)
             (plump:remove-child node))))
        ((string= tag "video")
         (if src
           (progn
             (keep "src" src)
             (keep "width" width)
             (keep "height" height)
             (plump:set-attribute node "controls" "")
             (plump:set-attribute node "playsinline" "")
             (plump:set-attribute node "preload" "metadata"))
           (plump:remove-child node)))))))

(defun html-field-clean-text (node)
  ":private: A text node with no C0 control other than tab, newline
and return, and no DEL — rewritten in place when it carries one
(the serializer would print such a character raw)."
  (let ((text (plump:text node)))
    (unless (string= text (html-field-text-ok text))
      (html-field-replace-with-text node (html-field-text-ok text)))))

(defun html-field-walk (root)
  ":private: The authoritative pass over ROOT, a parsed fragment:
comments, CDATA (as escaped text), doctypes and processing
instructions are removed; a dropped tag takes its subtree with it,
an unknown tag is unwrapped once its children are clean, and a kept
tag is cleaned element by element. Returns nil, or the status keyword
that ended the walk early — :too-deep, :too-many-nodes."
  (block walk
    (let ((count 0))
      (labels ((bail (status) (return-from walk status))
               (visit-children (node depth)
                 (loop for child across (copy-seq (plump:children node))
                   do (visit child (1+ depth))))
               (visit (node depth)
                 (incf count)
                 (when (> count +html-field-max-nodes+)
                   (bail :too-many-nodes))
                 (when (> depth +html-field-max-depth+)
                   (bail :too-deep))
                 (cond
                   ((typep node 'plump:element)
                     (let ((tag (plump:tag-name node)))
                       (cond
                         ;; Plump reads <?pi …?> as an element named
                         ;; "?pi" that swallows what follows: unwrap
                         ;; it, never drop it, or the rest would go.
                         ((or (u:starts-with tag "?")
                              (u:starts-with tag "!"))
                           (visit-children node depth)
                           (plump:splice node))
                         ((eq (html-field-tag-action tag) :drop)
                           (plump:remove-child node))
                         ((eq (html-field-tag-action tag) :unwrap)
                           (visit-children node depth)
                           (plump:splice node))
                         (t
                           ;; the grammar's spelling is lowercase
                           (setf (plump:tag-name node)
                             (string-downcase (plump:tag-name node)))
                           (html-field-clean-element node)
                           (visit-children node depth)))))
                   ((typep node 'plump:text-node)
                     (html-field-clean-text node))
                   ((typep node 'plump:comment)
                     (plump:remove-child node))
                   ((typep node 'plump:cdata)
                     (html-field-replace-with-text node (plump:text node)))
                   ((or (typep node 'plump:doctype)
                        (typep node 'plump:xml-header)
                        (typep node 'plump:processing-instruction))
                     (plump:remove-child node)))))
        (loop for child across (copy-seq (plump:children root))
          do (visit child 1))
        nil))))

(defun html-field-clean-once (source)
  ":private: One belt pass and one walk over SOURCE, serialized; or
the status keyword the walk ended on. Signals on a parse failure
(html-field-clean's handler-case owns that)."
  (let* ((root (plump:parse (sh:sanitize source *html-field-policy*)))
         (status (html-field-walk root)))
    (if status status (html-field-serialize root))))

(defun html-field-clean (source &key fixed-point)
  ":private: SOURCE reduced to the fragment grammar. Returns two
values: the canonical string, and a status keyword — :ok, :too-long
(the source or the result is over the cap), :too-deep or
:too-many-nodes (the walk's bounds), :unparsable (a parser,
sanitizer or serializer error) or :unstable (with FIXED-POINT, the
canonical form is not its own image). Never signals."
  (handler-case
    (if (> (length source) +html-field-max-length+)
      (values nil :too-long)
      (let ((clean (html-field-clean-once source)))
        (if (keywordp clean)
          (values nil clean)
          (if (> (length clean) +html-field-max-length+)
            (values nil :too-long)
            (if fixed-point
              (let ((again (html-field-clean-once clean)))
                (if (or (keywordp again) (string/= clean again))
                  (values nil (if (keywordp again) again :unstable))
                  (values clean :ok)))
              (values clean :ok))))))
    (error (e)
      (pl:perror :in "html-field-clean" :error e)
      (values nil :unparsable))))

;; ---------------------------------------------------------------------------
;; Write and read
;; ---------------------------------------------------------------------------

(defun sanitize-html-field (value &key type-key field-key)
  ":public: VALUE as an :html field stores it: nil and :null pass
through (an absent value), a string is reduced to the fragment
grammar. Signals report-ve — a validation error — when the value
cannot be processed: not a string, over +html-field-max-length+,
nested past the walk's bounds, unparsable, or not a fixed point of
its own image. TYPE-KEY and FIELD-KEY name the field in the message.
A write is rejected, never truncated."
  (cond
    ((or (null value) (eq value :null)) value)
    ((not (stringp value))
      (report-ve "sanitize-html-field"
        "HTML value~@[ for ~a of ~a~] must be a string."
        ~field-key ~type-key))
    (t
      (multiple-value-bind (clean status)
          (html-field-clean value :fixed-point t)
        (if (eq status :ok)
          clean
          (let ((reason (case status
                          (:too-long "is over the 65,536-character limit")
                          (:too-deep "is nested too deeply")
                          (:too-many-nodes "has too many nodes")
                          (:unparsable "could not be parsed as HTML")
                          (t "could not be reduced to the HTML grammar")))
                (field (format nil "~@[for ~a of ~a: ~]"
                        field-key type-key)))
            (report-ve "sanitize-html-field"
              "HTML value ~a~a."
              ~field ~reason)))))))

(defun html-field-read-value (value)
  ":private: The outgoing copy of a stored :html VALUE: nil, :null and
a blank string as they are; a string reduced to the fragment grammar
again (the belt for rows written around the hook); nil — the field
omitted — when the value cannot be processed (over the cap, past the
walk's bounds, unparsable): fail closed, never truncate, never
signal. Never touches the column it was read from."
  (cond
    ((or (null value) (eq value :null)) value)
    ((not (stringp value)) nil)
    ((zerop (length (string-trim '(#\Space #\Tab #\Newline #\Return)
                                 value)))
      value)
    (t
      (multiple-value-bind (clean status) (html-field-clean value)
        (if (eq status :ok)
          clean
          (progn
            (pl:perror :in "html-field-read-value"
              :status "omitting unprocessable stored HTML" :reason status)
            nil))))))

(defun clean-html-fields (type-key record)
  ":private: RECORD with every :widget :html field's value passed
through html-field-read-value — the outgoing-copy belt beside
blank-password-fields. A record of a type without an HTML field, and
a nil record, come back as the same object."
  (let ((keys (and record (html-field-keys type-key))))
    (if keys
      (loop for (key value) on record by #'cddr
        append (list key (if (member key keys)
                           (html-field-read-value value)
                           value)))
      record)))

(defun sanitize-html-fields-hook (type-key data user &key id roles record)
  ":private: The engine's pre-create / pre-update sanitizer for a
type that declares :widget :html (compile-lifecycle-hooks appends it
after the author's hooks). On insert every HTML value is new and is
cleaned. On update only the values that differ from the stored row —
supplied by the request or changed by an earlier hook — are cleaned:
an untouched column returns no effect, so the UPDATE rewrites its
stored bytes, and an oversized or malformed neighbor neither is
rewritten nor blocks an update of another field. nil, :null and a
value that cleans to itself return no effect."
  (declare (ignore user id roles))
  (let ((effect nil))
    (dolist (field-key (html-field-keys type-key))
      (let* ((value (getf data field-key))
             (stored (and record (getf record field-key)))
             (untouched (and record
                             (or (and (null value) (null stored))
                                 (equal value stored)
                                 (and (or (null value) (eq value :null))
                                      (or (null stored)
                                          (eq stored :null)))))))
        (unless (or untouched (null value) (eq value :null))
          (let ((clean (sanitize-html-field value
                         :type-key type-key :field-key field-key)))
            (unless (equal clean value)
              (setf (getf effect field-key) clean))))))
    effect))

;; ---------------------------------------------------------------------------
;; Plain-text projections
;; ---------------------------------------------------------------------------

(defun html-field-text-runs (html)
  ":private: The text of a sanitized fragment as a list of runs in
document order: text-node text, an image's alt between two breaks,
and a newline wherever a block-level element or a line break stands.
The one projection every plain-text use is cut from. Never signals —
nil for a blank or unparsable value."
  (handler-case
    (let ((runs nil) (root (plump:parse html))
          ;; the block boundary: one newline string, bound once
          (newline (string #\Newline)))
      (labels ((block-p (tag)
                 (member tag *html-field-block-tags* :test #'string=))
               (visit (node)
                 (cond
                   ((typep node 'plump:text-node)
                     (let ((text (plump:text node)))
                       (when (plusp (length text)) (push text runs))))
                   ((typep node 'plump:element)
                     (let ((tag (string-downcase (plump:tag-name node))))
                       (cond
                         ((string= tag "br") (push newline runs))
                         ((string= tag "img")
                          (let ((alt (plump:attribute node "alt")))
                            (push newline runs)
                            (when (and alt (plusp (length alt)))
                              (push alt runs))
                            (push newline runs)))
                         (t
                          (when (block-p tag) (push newline runs))
                          (loop for child across (plump:children node)
                            do (visit child))
                          (when (block-p tag)
                            (push newline runs)))))))))
        (loop for child across (plump:children root)
          do (visit child))
        (nreverse runs)))
    (error (e)
      (pl:perror :in "html-field-text-runs" :error e)
      nil)))

(defun html-field-plain-text (html)
  ":private: The fragment's text — html-field-text-runs joined, every
run of whitespace collapsed to one space and the ends trimmed — or
nil when nothing remains. No source tag survives; an image leaves its
alt."
  (let ((runs (html-field-text-runs html)))
    (when runs
      (nonblank-string-p
        (collapse-whitespace (apply #'concatenate 'string runs))))))

(defun html-field-first-line (html)
  ":private: The first non-blank line of the fragment's text — the
first heading or paragraph, as plain text — or nil. The title
fallback's source, as first-nonblank-line is for Markdown."
  (loop for line in (re:split "\\n"
                     (apply #'concatenate 'string
                       (or (html-field-text-runs html) '(""))))
    for text = (nonblank-string-p (collapse-whitespace line))
    when text do (return text)))

(defun html-field-first-h1 (html)
  ":private: The plain text of the first <h1> of a sanitized fragment,
or nil — a body-only page's own headline (page-html-headline reads
it). Never signals."
  (let ((text nil))
    (handler-case
        (progn
          (plump:traverse (plump:parse html)
            (lambda (node)
              (when (and (null text)
                         (typep node 'plump:element)
                         (string-equal (plump:tag-name node) "h1"))
                (setf text (nonblank-string-p
                             (collapse-whitespace (plump:text node)))))))
          text)
      (error (e)
        (pl:perror :in "html-field-first-h1" :error e)
        nil))))

(defun html-field-first-image (html)
  ":private: (:url src :alt alt) for the first <img> of a sanitized
fragment whose source the public file route serves as an image, or
nil. The preview-image fallback after the figures and the Markdown
images."
  (handler-case
    (loop for node in (plump:get-elements-by-tag-name
                        (plump:parse html) "img")
          thereis (let ((src (plump:attribute node "src")))
                    (when (and src (eq (public-file-kind src) :image))
                      (list :url src
                        :alt (nonblank-string-p
                               (plump:attribute node "alt"))))))
    (error (e)
      (pl:perror :in "html-field-first-image" :error e)
      nil)))

(defun html-field-document (html &key (app-prefix "/"))
  ":private: A sanitized fragment as a public document's body, under
<div class=\"html-body\">: every anchor whose href is an app link
(#/app…) is rewritten structurally — the href set, never a string
replace — to APP-PREFIX followed by that link, so a reader of /p/
lands in the app; an absolute https:// anchor opens a new tab like
the Markdown walker's (target=_blank, rel=noopener noreferrer).
Media paths stay as written. The fragment comes from
html-field-read-value or sanitize-html-field; an unparsable or blank
value renders nothing."
  (if (not (and (stringp html)
              (plusp (length (string-trim '(#\Space #\Tab #\Newline #\Return)
                                 html)))))
    ""
    (handler-case
      (let ((root (plump:parse html)))
        (plump:traverse root
          (lambda (node)
            (when (typep node 'plump:element)
              (let ((tag (string-downcase (plump:tag-name node))))
                (when (string= tag "a")
                  (let ((href (plump:attribute node "href")))
                    (cond
                      ((and href (u:starts-with href "#/app"))
                        (plump:set-attribute node "href"
                          (format nil "/~@[~a/~]~a"
                            (unless (string= "" (string-trim "/" app-prefix))
                              (string-trim "/" app-prefix))
                            href)))
                      ((and href (external-link-p href))
                        (plump:set-attribute node "target" "_blank")
                        (plump:set-attribute node "rel"
                          "noopener noreferrer")))))))))
        (format nil "<div class=\"html-body\">~a</div>"
          (html-field-serialize root)))
      (error (e)
        (pl:perror :in "html-field-document" :error e)
        ""))))

;;
;; END HTML field
;;
