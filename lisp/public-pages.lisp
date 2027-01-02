(in-package :data-ui)

;;
;; Public pages: the request-time renderer (todo "Bot-crawlable
;; public pages", child 1) and its routes (child 2, below).
;;
;; Every render function is a pure function of (the live
;; *compiled-model*, guest reads through be-list / be-rec, origin) to
;; a string or nil. No tree, no pass, no worker, no manifest, no
;; set-model coupling. The anonymous reach of /p/ never exceeds the
;; guest token's reach, and is a strict subset of it: public-type-p
;; requires :guest-allowed t (the same switch that lets anyone log in
;; as guest) plus type-level guest read. Page types are admitted by
;; the sibling public-page-type-p on the same two legs (:guest-allowed
;; t plus type-level guest read) and render the projection the guest
;; reads, so the anonymous reach of /p/ still never exceeds the guest
;; token's.
;;

;;
;; BEGIN Origin
;;

(defparameter *public-origin-regex*
  "^https?://[a-zA-Z0-9][a-zA-Z0-9.-]*(:[0-9]+)?/?$"
  "An absolute http or https origin with no userinfo, no path other
  than empty or a single /, no query, and no fragment.")

(defun valid-public-origin (&optional (origin *public-origin*))
  ":private: The canonical PUBLIC_ORIGIN every public URL is built
from. Accepts one absolute http or https scheme, a host, an optional
port, no userinfo, no path other than empty or exactly one /, no
query, no fragment; signals report-e (naming PUBLIC_ORIGIN)
otherwise. Returns ORIGIN with a single trailing / removed and
nothing else changed, so PUBLIC_ORIGIN=https://blog.example/ and
=https://blog.example= produce identical URLs and //p/ cannot occur.
Stored-as-read *public-origin* is validated here at the start of
every render, not at load, so a REPL can fix it."
  (let* ((string (format nil "~a" origin))
         (match (re:scan *public-origin-regex* string)))
    (unless match
      (report-e "valid-public-origin"
        "PUBLIC_ORIGIN must be an absolute http or https origin with ~
         no userinfo, path, query, or fragment; got ~a."
        ~string))
    (re:regex-replace "/$" string "")))

(defun public-origin-absolute (origin path)
  ":private: ORIGIN (already canonical) + PATH, a site-absolute path
  string starting with /. One / between them, never two."
  (format nil "~a~a" origin path))

;;
;; END Origin
;;

;;
;; BEGIN Eligibility and projection
;;

(defun public-type-p (type-key)
  ":private: T when TYPE-KEY is renderable at /p/. Requires
(model-guest-allowed) first — a model with guest login off publishes
nothing, whatever its :type-roles say. The compiled type must not be
:base, :built-in, :internal, :is-joiner, a rollup
(:phase-a-shape :measure), a page (:phase-a-shape :page — pages have
no record page, type index, or feed, and are rendered by the page
renderer via public-page-type-p), :user-setting, or :tree (directories and
fs-backed file types both carry :tree; their bytes are served by the
file route, they are not documents), must have no view-level scope
(be-list applies :scope :user, be-rec does not, so a scoped type's
index and record pages would disagree), must be :display t, must
declare a :view-form whose :fields is t or a non-empty list, and the
guest must hold type-level read. Base types stay out even with a
guest grant: their rows have no per-record resources, so a type-level
grant cannot express per-record publication."
  (and (model-guest-allowed)
    (let ((type-def (u:tree-get *compiled-model* type-key)))
      (and type-def
        (not (getf type-def :base))
        (not (getf type-def :built-in))
        (not (getf type-def :internal))
        (not (getf type-def :is-joiner))
        (not (eq (getf type-def :phase-a-shape) :measure))
        (not (eq (getf type-def :phase-a-shape) :page))
        (not (getf type-def :user-setting))
        (not (getf type-def :tree))
        (not (u:tree-get type-def :views :main :scope))
        (getf type-def :display)
        (let ((fields (u:tree-get type-def :view-form :fields)))
          (and fields
            (or (eq fields t) (and (listp fields) fields))))
        (a:user-allowed *rbac* *guest-user* "read"
          (type-resource-name type-key))))))

(defun public-types ()
  ":private: The eligible type keys in model declaration order."
  (loop for type-key in *compiled-model* by #'cddr
    when (public-type-p type-key)
    collect type-key))

(defun public-page-type-p (type-key)
  ":private: T when TYPE-KEY is a :page t type renderable under /p/.
Requires (model-guest-allowed), :phase-a-shape :page, :display t, and
type-level guest read on the page's own type resource (no row check on
the content row — the API rule that a page is public by projection)."
  (and (model-guest-allowed)
    (let ((type-def (u:tree-get *compiled-model* type-key)))
      (and type-def
        (eq (getf type-def :phase-a-shape) :page)
        (getf type-def :display)
        (a:user-allowed *rbac* *guest-user* "read"
          (type-resource-name type-key))))))

(defun public-page-types ()
  ":private: The eligible :page t type keys in model declaration order."
  (loop for type-key in *compiled-model* by #'cddr
    when (public-page-type-p type-key)
    collect type-key))

(defun public-view-field-keys (type-key)
  ":private: The rendered field body's allowlist, in View-form order
(the author's :fields list when explicit, model field order when t):
form-field-keys on :view-form minus :id, :created-at, :updated-at,
:roles, and any field whose :type is :password / :file / :button or
whose :ui :widget is :hidden. form-field-keys drops :file / :button
only when :fields is t; an explicit list naming one still returns it,
so this second filter is mandatory. Markdown, scalars, singular
targets, M2M lists, and image widgets stay."
  (loop for key in (form-field-keys type-key :view-form)
    for field-def = (u:tree-get *compiled-model* type-key :fields key)
    unless (member key '(:id :created-at :updated-at :roles))
    unless (member (getf field-def :type) '(:password :file :button))
    unless (eq (u:tree-get field-def :ui :widget) :hidden)
    collect key))

;;
;; END Eligibility and projection
;;

;;
;; BEGIN Guest reads
;;

(defun public-record-sibling-keys (type-key field-keys)
  ":private: The record-permalink \"<field>-id\" sibling keys for the
singular-target fields in FIELD-KEYS that are not suppression-marked
(decorate-record-with-target-ids emits exactly these on be-rec and
list-result records)."
  (loop for key in field-keys
    for field-def = (u:tree-get *compiled-model* type-key :fields key)
    for sibling = (u:make-keyword (format nil "~a-id" key))
    when (and (singular-target-field-p field-def)
           (not (getf field-def :suppress-sibling)))
    collect sibling))

(defun public-record-caption-keys (type-key field-keys)
  ":private: The authored-caption \"<field>-captions\" sibling keys
for the captioned fields in FIELD-KEYS (decorate-record-with-captions
emits these on be-rec and list-result records; a key is present only
when the field has pairs)."
  (loop for key in field-keys
    for field-def = (u:tree-get *compiled-model* type-key :fields key)
    for caption-alias = (u:tree-get field-def :source
                          :caption-alias-key)
    when caption-alias
    collect (caption-sibling-key key)))

(defun project-public-record (type-key record field-keys)
  ":private: Rebuild RECORD keeping only :id, the FIELD-KEYS, the
  \"<field>-id\" siblings and the authored-caption \"<field>-captions\"
  siblings present on the record. The envelope's own
  decorations (:roles, :update / :delete caps) never survive the
  rebuild, and neither does any field the View form did not name."
  (let ((keys (append (cons :id field-keys)
                (public-record-sibling-keys type-key field-keys)
                (public-record-caption-keys type-key field-keys))))
    (loop for key in keys
      for value = (getf record key)
      when value
      append (list key value))))

(defun timestamp-or-nil (value)
  ":private: The view-result timestamp conversion applied to a raw
query value: a universal-time integer becomes the backend's UTC ISO
string; nil and :null stay absent."
  (when (and value (not (equal value :null)))
    (dt:timestamp-string :universal-time value)))

(defun record-timestamps (type-key ids)
  ":private: One query for the created / updated timestamps of IDS —
the projection never carries them (an explicit :view-form :fields
list holds only :id plus the named fields, so nothing downstream
could recover them). The ids travel as one uuid[] bind parameter
(uuid-array-literal): an index or a sitemap hands this every
guest-readable row of the type. Returns an alist of id to (created-at
updated-at) strings in the backend's UTC ISO shape. Skips the query
on an ineligible type or an empty id list."
  (when (and ids (public-type-p type-key))
    (let* ((table (u:tree-get *compiled-model* type-key :table-name))
           (sql (format nil
                   "select id, created_at, updated_at from ~a ~
                    where id = any($1::uuid[])"
                 table)))
      (loop for row in (a:with-rbac (*rbac*)
                         (a:rbac-query
                           (list sql (uuid-array-literal ids))))
        collect (cons (getf row :id)
                 (list (timestamp-or-nil (getf row :created-at))
                   (timestamp-or-nil (getf row :updated-at))))))))

(defun attach-timestamps (records timestamps)
  ":private: Pair each projected record wrapper with its timestamps
from the record-timestamps alist."
  (loop for rec in records
    for entry = (assoc (getf (getf rec :record) :id) timestamps
                   :test #'equal)
    collect (list :record (getf rec :record)
              :created-at (first (cdr entry))
              :updated-at (second (cdr entry)))))

(defun guest-records (type-key &key sort limit filters)
  ":private: Every guest-readable row of TYPE-KEY as a renderer
wrapper (:record <projected plist> :created-at <string> :updated-at
<string>) — the field body and the timestamps are kept apart so the
body printer never sees them. Reads (be-list TYPE-KEY *guest-user*
:form :view-form :skip-allowed-values t) with the given :sort, :limit
(nil unless given), and :filters; projects each record through
public-view-field-keys plus :id plus the
\"<field>-id\" siblings and the authored-caption
\"<field>-captions\" siblings; and attaches record-timestamps once
for the batch. NIL immediately when
(public-type-p TYPE-KEY) is false — eligibility lives in the read
helpers, not only in the route, so a direct call on a scoped,
guest-disabled, user-setting, or role-less type reads nothing. Never
admin reads filtered after the fact."
  (when (public-type-p type-key)
    (let* ((result (be-list type-key *guest-user*
                     :form :view-form
                     :sort sort
                     :limit limit
                     :filters filters
                     :skip-allowed-values t))
           (records (getf result :records))
           (field-keys (public-view-field-keys type-key))
           (ids (loop for r in records collect (getf r :id)))
           (timestamps (record-timestamps type-key ids)))
      (attach-timestamps
        (loop for r in records
          collect (list :record
                    (project-public-record type-key r field-keys)))
        timestamps))))

(defun guest-record (type-key id)
  ":private: One guest-readable row as a renderer wrapper, or nil
when the row is missing or unreadable — \"no page\", never an error.
The authorization gate for the record page and for every FK link
target. be-rec defaults to :update-form; the renderer must pass
:view-form."
  (when (public-type-p type-key)
    (let* ((result (be-rec id *guest-user*
                     :form :view-form :type-key type-key))
           (record (getf result :record))
           (field-keys (public-view-field-keys type-key)))
      (when record
        (first
          (attach-timestamps
            (list (list :record
                    (project-public-record type-key record field-keys)))
            (record-timestamps type-key (list id))))))))

(defun guest-page-record (type-key)
  ":private: The one projected record wrapper (:record <projected plist>)
for the public page TYPE-KEY, or nil when TYPE-KEY is not a public page
or no content row matches its :filter. Passes no filters or sort (which
page-be-list rejects) and does not catch the two-rows report-e: the
route's error boundary turns that into a plain 500."
  (when (public-page-type-p type-key)
    (let* ((result (be-list type-key *guest-user*
                     :form :view-form :skip-allowed-values t))
           (record (first (getf result :records))))
      (when record
        (list :record
          (project-public-record type-key record
            (public-view-field-keys type-key)))))))

(defun written-public-pages ()
  ":private: Each key of (public-page-types) that currently has a
content row, in model declaration order. Unwritten pages are excluded
so the footer, root index, and sitemap never advertise a 404."
  (loop for key in (public-page-types)
    when (guest-page-record key)
    collect key))

(defun public-index-keys ()
  ":private: Public row types followed by written public pages, in
model declaration order — the key list shared by site footers."
  (append (public-types) (written-public-pages)))

;;
;; END Guest reads
;;

;;
;; BEGIN Timestamps as UTC
;;

(defun parse-utc-timestamp (string)
  ":private: The backend's UTC ISO shape (2026-09-26T01:04:10, T or
space) to a universal-time integer, or nil when STRING does not match
*timestamp-regex* (a nil yields no date tag rather than a malformed
one). The database runs UTC (Etc/UTC), so zone 0 is exact."
  (let ((v (nth-value 1
              (re:scan-to-strings
                "^(\\d{4})-(\\d\\d)-(\\d\\d)[T ](\\d\\d):(\\d\\d):(\\d\\d)$"
                (or string "")))))
    (when v
      (encode-universal-time
        (parse-integer (aref v 5))
        (parse-integer (aref v 4))
        (parse-integer (aref v 3))
        (parse-integer (aref v 2))
        (parse-integer (aref v 1))
        (parse-integer (aref v 0))
        0))))

(defun iso-utc (string)
  ":private: The backend ISO string with the UTC zone suffix
(2026-09-26T01:04:10Z), or nil when STRING is absent or does not
match the timestamp shape."
  (when (and string (re:scan *timestamp-regex* string))
    (format nil "~aZ" string)))

(defun iso-utc-date (string)
  ":private: The YYYY-MM-DD date part of iso-utc's input, or nil."
  (when (and string (re:scan *timestamp-regex* string))
    (subseq string 0 10)))

(defparameter *rfc822-days*
  #("Mon" "Tue" "Wed" "Thu" "Fri" "Sat" "Sun"))

(defparameter *rfc822-months*
  #("Jan" "Feb" "Mar" "Apr" "May" "Jun"
    "Jul" "Aug" "Sep" "Oct" "Nov" "Dec"))

(defun rfc822-utc (string)
  ":private: RFC 822 with an explicit UTC zone suffix (Fri, 26 Sep
2026 01:04:10 +0000), or nil when STRING does not match the
timestamp shape."
  (let ((ut (parse-utc-timestamp string)))
    (when ut
      (multiple-value-bind (second minute hour date month year day)
        (decode-universal-time ut 0)
        (format nil "~a, ~2,'0d ~a ~d ~2,'0d:~2,'0d:~2,'0d +0000"
          (aref *rfc822-days* day)
          date
          (aref *rfc822-months* (1- month))
          year hour minute second)))))

;;
;; END Timestamps as UTC
;;

;;
;; BEGIN Titles and descriptions
;;

(defun nonblank-string-p (value)
  (and (stringp value) (plusp (length (u:trim value))) value))

(defun collapse-whitespace (string)
  ":private: Every run of whitespace to one space, trimmed — the
one-line plain text titles and descriptions are built from."
  (u:trim
    (re:regex-replace-all "\\s+"
      (remove-if (lambda (c) (not (xml-char-p c)))
        (format nil "~a" string))
      " ")))

(defun first-prose-field (type-key fields)
  ":private: The first prose field key — :widget :markdown or :html —
in View-form order whose value is a string (the title fallback and
description source). first-markdown-field, widened to HTML fields."
  (loop for key in (public-view-field-keys type-key)
    for def = (u:tree-get *compiled-model* type-key :fields key)
    when (and (member (u:tree-get def :ui :widget) '(:markdown :html))
           (stringp (getf fields key)))
    do (return key)))

(defun html-prose-field-p (type-key key)
  ":private: T when KEY is an :html prose field of TYPE-KEY (the
compiled widget; a page overlay's counts)."
  (eq (u:tree-get *compiled-model* type-key :fields key :ui :widget)
      :html))

(defun prose-plain-text (type-key key value)
  ":private: VALUE of prose field KEY as plain text: a Markdown field
through the walker, an HTML fragment through html-field-plain-text
(text nodes only, block boundaries collapsed, images their alt — no
source tag survives)."
  (if (html-prose-field-p type-key key)
    (html-field-plain-text value)
    (plain-markdown-text value)))

(defun prose-first-line (type-key key value)
  ":private: The first non-blank line of prose field KEY's VALUE as
plain text — a Markdown field's through first-nonblank-line, an HTML
fragment's first block through html-field-first-line."
  (if (html-prose-field-p type-key key)
    (html-field-first-line value)
    (first-nonblank-line (plain-markdown-text value))))

(defun public-title (type-key rec)
  ":private: The record's presentation title: (0) the non-blank value
of the type's :widget :heading field when the :view-form declares one
(page-heading-field-key — a record's title is its heading, and
reading it here keeps <title>, og:title, the JSON-LD headline, the
feed and the index entries agreeing with the <h1>); else the first
field in identity-keys (model order — that is the order
identity-keys uses) whose projected value is a nonblank string; else
the first nonblank line of the first :widget :markdown field in
View-form order, as plain text; else the humanized type key plus the
first eight characters of the uuid. The address is always the full
uuid; the title is presentation only."
  (let* ((fields (getf rec :record))
         (by-heading (nonblank-string-p
                       (getf fields (page-heading-field-key type-key))))
         (by-identity (loop for key in (identity-keys type-key)
                        for value = (nonblank-string-p (getf fields key))
                        when value do (return value)))
         (md-key (first-prose-field type-key fields))
         (by-markdown (when md-key
                        (prose-first-line type-key md-key
                          (getf fields md-key)))))
    (or by-heading
      by-identity
      (and by-markdown (nonblank-string-p by-markdown))
      (format nil "~:(~a~) ~a" type-key (subseq (getf fields :id) 0 8)))))

(defun first-nonblank-line (text)
  (when (stringp text)
    (loop for line in (re:split "\\n" text)
      for trimmed = (u:trim line)
      when (plusp (length trimmed))
      do (return trimmed))))

(defun description-excerpt (text)
  ":private: Up to 200 characters of already-collapsed plain TEXT, cut
on a word boundary when one exists in the last 40 characters; nil when
TEXT is empty."
  (when (and (stringp text) (plusp (length text)))
    (if (<= (length text) 200)
      text
      (let* ((hard (subseq text 0 200))
             (cut (position #\space hard :from-end t :start 160)))
        (if cut (subseq hard 0 cut) hard)))))

(defun public-description (type-key rec)
  ":private: Up to 200 characters of the plain text of the first
prose field (markdown or HTML, View-form order), or of the title when
there is none, collapsed to one line, cut on a word boundary when one
exists in the last 40 characters. Empty means omit the description
tags."
  (let* ((fields (getf rec :record))
         (md-key (first-prose-field type-key fields))
         (text (collapse-whitespace
                 (or (and md-key
                          (prose-plain-text type-key md-key
                            (getf fields md-key)))
                   (public-title type-key rec)))))
    (description-excerpt text)))

(defun page-description (type-key rec)
  ":private: Up to 200 characters of plain text for a page document:
the first string-valued prose field (:widget :markdown or :html) in
View-form order as plain text when non-blank, else the page's heading,
collapsed and cut through description-excerpt. Nil when empty."
  (let* ((fields (getf rec :record))
         (md-key (first-prose-field type-key fields))
         (md-text (when md-key
                    (nonblank-string-p
                      (prose-plain-text type-key md-key
                        (getf fields md-key)))))
         (text (or md-text
                 (nonblank-string-p
                   (collapse-whitespace (page-heading type-key rec))))))
    (description-excerpt text)))

;;
;; END Titles and descriptions
;;

;;
;; BEGIN HTML helpers
;;

(defun html-escape (string)
  ":private: Escape & < > \" ' for HTML text and attribute contexts."
  (with-output-to-string (s)
    (loop for ch across (format nil "~a" string)
      do (case ch
           (#\& (write-string "&amp;" s))
           (#\< (write-string "&lt;" s))
           (#\> (write-string "&gt;" s))
           (#\" (write-string "&quot;" s))
           (#\' (write-string "&#39;" s))
           (t (write-char ch s))))))

(defun attribute-safe-p (string)
  ":private: NIL when STRING holds NUL or a C0 control (tab, newline,
and return excepted — legal inside attribute values); attribute
output drops such a value rather than interpolate it."
  (not (find-if
         (lambda (c)
           (let ((code (char-code c)))
             (and (< code 32)
               (not (member c '(#\Tab #\Newline #\Return))))))
         string)))

(defun html-attribute (value)
  ":private: VALUE escaped for a double-quoted attribute, or nil when
it is absent or holds NUL / C0 controls (the attribute is dropped,
not interpolated)."
  (let ((string (and value (format nil "~a" value))))
    (when (and string (plusp (length string)) (attribute-safe-p string))
      (html-escape string))))

(defun url-encode-segment (segment)
  ":private: Percent-encode one path segment (UTF-8 bytes; alphanumerics
and - . _ ~ kept) — the spelling 02's decoder reverses."
  (with-output-to-string (s)
    (loop for byte across (b:string-to-octets
                             (format nil "~a" segment) :encoding :utf-8)
      for ch = (code-char byte)
      do (if (or (alphanumericp ch)
               (member ch '(#\- #\. #\_ #\~)))
           (write-char ch s)
           (format s "%~2,'0x" byte)))))

(defun html-anchor (href html &key title external)
  ":private: An anchor whose attributes are escaped and whose HTML —
already rendered, every string escaped by its producer — is emitted
as is. EXTERNAL (an absolute http(s) URL) carries target / rel like
the SPA's Markdown.tsx."
  (let ((href-attr (html-attribute href))
        (title-attr (html-attribute title))
        (external-attr (when external
                         " target=\"_blank\" rel=\"noopener noreferrer\"")))
    (if href-attr
      (format nil "<a href=\"~a\"~@[ title=\"~a\"~]~a>~a</a>"
        href-attr title-attr (or external-attr "") html)
      html)))

(defun html-link (href text &key title external)
  ":private: An anchor with everything escaped — html-anchor around
the escaped TEXT; EXTERNAL (an absolute http(s) URL) carries target /
rel like the SPA's Markdown.tsx."
  (html-anchor href (html-escape text)
    :title title :external external))

(defun html-document (head body)
  ":private: The full HTML document."
  (format nil "<!DOCTYPE html>~%<html lang=\"en\">~%<head>~a~%</head>~%<body>~a~%</body>~%</html>"
    head body))

(defparameter +public-style+
  "body{margin:0;font-family:system-ui,-apple-system,sans-serif;background:#ffffff;color:#1a1a1a;line-height:1.6;overflow-wrap:anywhere}
header.site{background:#f5f5f5;border-bottom:1px solid #eee;padding:.75rem 1rem;display:flex;align-items:baseline;gap:1rem;flex-wrap:wrap}
header.site h1.site{margin:0;font-size:1.15rem}
header.site h1.site a{color:inherit;text-decoration:none}
header.site h1.site img{max-height:2em;vertical-align:middle}
header.site nav{margin-left:auto}
main{max-width:44rem;margin:1.5rem auto;padding:0 1rem}
.meta{color:#888;font-size:.9rem;margin:.25rem 0 1rem}
a{color:#06c}
.record-intro{display:flex;flex-wrap:wrap;align-items:center;
  justify-content:space-between;gap:.75rem 1rem;margin:1.5rem 0}
.record-intro h1{margin:0;line-height:1.25}
.record-intro .meta{margin:.4rem 0 0;color:#586576}
.record-intro>a,dd.web-link>a{display:inline-block;color:white;
  background:#06c;border-radius:6px;
  padding:.55rem .9rem;font-size:.95rem;font-weight:600;text-decoration:none}
.record-intro>a:hover,dd.web-link>a:hover{background:#004d99}
img{max-width:100%;height:auto}
img.md-icon{width:1.5em;height:1.5em;object-fit:contain;vertical-align:middle}
video{display:block;max-width:100%;height:auto}
figure{margin:1rem 0}
figcaption{color:#888;font-size:.9rem}
figure.file{border:1px solid #eee;border-radius:6px;padding:.5rem .75rem}
.gallery{display:flex;flex-wrap:wrap;gap:1rem;align-items:flex-start;margin:1rem 0}
.gallery figure{margin:0;min-width:0}
.badge{font-weight:600;margin-right:.5rem}
dl.fields{display:grid;grid-template-columns:max-content 1fr;gap:.25rem 1rem;margin:1rem 0}
dl.fields dt{color:#888;font-size:.9rem}
dl.fields dd{margin:0;min-width:0;overflow-wrap:anywhere}
dl.fields dd.prewrap{white-space:pre-wrap}
dl.fields pre{margin:0}
.table-scroll{overflow-x:auto;overflow-wrap:normal}
table{border-collapse:collapse;width:100%;margin-top:1rem}
:is(main,article)>.table-scroll{display:flex;width:calc(100vw - 2rem);margin-left:calc(50% - 50vw + 1rem)}
:is(main,article)>.table-scroll>table{flex:0 0 44rem;width:auto;max-width:100%;margin-left:auto;margin-right:auto}
th,td{border:1px solid #ccc;padding:8px;text-align:left}
th{background:#f5f5f5}
blockquote{margin:.5rem 0;padding:.1rem 0 .1rem .9rem;border-left:3px solid #ccc;color:#888}
blockquote p{margin:.35rem 0}
pre{background:#f5f5f5;border:1px solid #eee;padding:.75rem;overflow-x:auto}
code{font-family:ui-monospace,SFMono-Regular,Menlo,monospace}
section.children{margin-top:2rem;border-top:1px solid #eee;padding-top:1rem}
section.children h2{font-size:1.1rem}
.child{margin:.75rem 0;padding:.5rem .75rem;border:1px solid #eee;border-radius:6px}
.child .meta{margin:.15rem 0 .35rem}
footer.site{border-top:1px solid #eee;margin:2rem auto;padding:.75rem 1rem;color:#888;font-size:.9rem;text-align:center;max-width:44rem}
footer.site .slot{margin:0 0 .5rem 0}
ul.index{list-style:none;padding:0}
ul.index li{margin:.5rem 0}
.html-body{overflow-wrap:anywhere;min-width:0}"
  "The public pages' inline stylesheet: copied light-theme values of
the SPA's custom properties in web/src/index.css (--bg, --fg, --link,
--muted, --border-light, --header-bg, the system-ui font) so the pages
read as the same product. Copied values, not a build artifact; no SPA
parity, no dark theme in v1.")

(defparameter +public-code-style+
  "dl.fields dt.code-label,dl.fields dd.listing{grid-column:1/-1;min-width:0}
dl.fields dt.code-label{display:flex;flex-wrap:wrap;align-items:center;
  gap:.25rem .75rem;font-size:1rem;font-weight:600;color:#23364d}
.code-label [role=status]{margin-left:auto;font-size:.85rem;font-weight:400}
.code-label button{background:white;color:#0055aa;border:1px solid #b5c5da;
  border-radius:5px;padding:.4rem .75rem;cursor:pointer;
  font:inherit;font-size:.875rem}
.code-label button:hover{background:#eef5ff}
dl.fields dd.listing pre{white-space:pre-wrap;overflow-wrap:anywhere;
  tab-size:4;font-size:.875rem;line-height:1.55;color:#192b40;
  background:#f6f8fb;border:1px solid #d8e0eb;border-radius:6px;
  margin-bottom:.75rem}
.listing .comment{color:#586a7c;font-style:italic}
.listing .keyword{color:#134da9}
.listing .string{color:#09634d}
.listing .literal{color:#943a14}
@media print{.code-label button,.code-label [role=status]{display:none}}"
  "Only documents with a rendered :code field need these rules.")

(defparameter +public-code-script+
  (remove #\Return
    (u:slurp (u:join-paths *package-root* "lisp" "public-code.js")))
  "Fixed inline module for code fields. Normalize line endings before
both hashing and emitting: HTML parsers normalize CRLF to LF.")

(defparameter +public-code-hash+
  (cl-base64:usb8-array-to-base64-string
    (ironclad:digest-sequence :sha256
      (b:string-to-octets +public-code-script+ :encoding :utf-8)))
  "The CSP approves exactly the module shipped with the renderer.")

;;
;; END HTML helpers
;;

;;
;; BEGIN Markdown: parse, plain text, and our own HTML walker
;;

(defun markdown-doc (source)
  ":private: SOURCE parsed with the tables and code-blocks extensions
enabled for parsing only (3bmd's own HTML printer is never called —
it interpolates URLs unescaped), and each top-level fenced code block
that names an image block — an `image`, `image-list` or `video` fence —
replaced by an :IMAGE-BLOCK node (md-lift-image-blocks): this is the
one parse every walker starts from, so none can forget the lift."
  (let ((mdt:*tables* t)
         (mdc:*code-blocks* t))
    (md-lift-image-blocks
      (mdg:parse-doc (md-ext:expand-tabs (or source "") :add-newlines t)))))

(defun md-mailto-address (node-string)
  ":private: The address in one 3bmd :mailto node's string. The
parser builds that string as \"mailto:\" followed by the address
(auto-link-email, 3bmd parser.lisp), so the address is the string
without that prefix — the text of the anchor, and what the
plain-text walker prints. A string without the prefix is returned
as it is."
  (let ((prefix "mailto:"))
    (if (u:starts-with node-string prefix)
      (subseq node-string (length prefix))
      node-string)))

(defun md-node-plain (node)
  ":private: The plain text of one Markdown AST node — strings as-is,
code and verbatim included, images contributing their alt, links
their label, an email autolink its address, an image block its
captions, a hard line break one space, and a list, a list item or a
block quote its blocks a space apart (md-blocks-plain). The source of
the no-identity title, public-description, and the feed <description>."
  (cond
    ((stringp node) node)
    ((consp node)
     (case (car node)
       (:heading (md-nodes-plain (getf (cdr node) :contents)))
       (:explicit-link (md-nodes-plain (getf (cdr node) :label)))
       (:reference-link (md-nodes-plain (getf (cdr node) :label)))
       (:image (md-image-plain (cdr node)))
       (:mailto (md-mailto-address (car (cdr node))))
       (:reference "")
       (:image-block (md-image-block-plain (cdr node)))
       ((3bmd-code-blocks::code-block)
        (getf (cdr node) :content))
       ((:bullet-list :counted-list :list-item :block-quote)
        (md-blocks-plain (cdr node)))
       (:line-break " ")
       (t (md-nodes-plain (cdr node)))))
    (t "")))

(defun md-nodes-plain (nodes)
  (apply #'concatenate 'string (mapcar #'md-node-plain nodes)))

(defun md-blocks-plain (nodes)
  ":private: The plain text of neighbouring block NODES — a document's
blocks, a list's items, the blocks of a list item or a block quote —
with one space between them: each is a line of its own on the page, so
their text must not run together. Inline nodes stay md-nodes-plain's,
joined with nothing."
  (format nil "~{~a~^ ~}" (mapcar #'md-node-plain nodes)))

(defun md-image-plain (rest)
  "The image node's label plain text (the node wraps its link plist
one level deeper than :explicit-link — printer.lisp does
(cdr (first rest)))."
  (md-nodes-plain (getf (cdr (first rest)) :label)))

(defun plain-markdown-text (source)
  ":private: The Markdown SOURCE as one plain-text string, its blocks a
space apart and whitespace collapsed — never a regex over the raw
Markdown."
  (collapse-whitespace (md-blocks-plain (markdown-doc source))))

(defun md-label-key (label)
  ":private: Label nodes to their concatenated text — the key the
reference alist is built from, the way extract-refs keys
print-label-to-string."
  (u:trim (md-nodes-plain label)))

(defun md-references (doc)
  ":private: Top-level :reference definitions as an alist of label
text to (source title) — the walker's own resolution table."
  (loop for node in doc
    when (and (consp node) (eq (car node) :reference))
    collect (cons (md-label-key (getf (cdr node) :label))
             (list (getf (cdr node) :source)
               (getf (cdr node) :title)))))

(defun strip-url-noise (url)
  ":private: URL with NUL, C0 controls, whitespace, and DEL removed;
nil when nothing remains. Applied before any classification, so an
obfuscated java<TAB>script: cannot slip through."
  (let ((clean (remove-if
                 (lambda (c)
                   (let ((code (char-code c)))
                     (or (<= code 32) (= code 127))))
                 (format nil "~a" url))))
    (unless (zerop (length clean)) clean)))

(defun clean-tel-url (clean)
  ":private: The tel: URL to keep, or nil: CLEAN — a URL after
strip-url-noise — is tel: in lowercase, then an optional + and a
run of digits led by a digit, with - . ( ) allowed among them (the
RFC 3966 separators) and nothing else. The one tel: rule, shared by
public-url-policy and styling-href-ok: a clean tel: number is kept
wherever mailto: is, and emitted as written."
  (when (re:scan "^tel:\\+?[0-9][0-9.()-]*$" clean)
    clean))

(defun public-url-policy (url &key image)
  ":private: The one URL policy for everything the Markdown walker
emits. Returns the URL to emit, or nil (nil means print the label as
text / no anchor / no <img>). Links: keep a relative /p/ path, a
same-document fragment, a mailto: address with no @ tricks, a clean
tel: number (clean-tel-url), or an absolute http / https URL
(case-insensitive scheme) with no userinfo. Dropped: javascript:,
data:, file:, vbscript: and any other scheme, protocol-relative //,
and anything with credentials. Images (IMAGE t): keep only a
site-absolute /p/files/... source — external, protocol-relative,
data:, and /api/file sources become alt text."
  (let ((clean (strip-url-noise url)))
    (cond
      ((null clean) nil)
      (image
        (when (re:scan "^/p/files/[a-zA-Z0-9-]+/" clean) clean))
      ((re:scan "^/p/" clean) clean)
      ((re:scan "^#" clean) clean)
      ((re:scan "^mailto:" clean)
        (when (re:scan "^mailto:[^@\\s]+@[^@\\s]+$" clean) clean))
      ((clean-tel-url clean))
      ((re:scan "^(?i)https?://" clean)
        (when (re:scan "^(?i)https?://[^/@]+([/?#]|$)" clean) clean))
      (t nil))))

(defun external-link-p (url)
  ":private: T for an absolute http(s) URL — the target / rel case."
  (re:scan "^(?i)https?://" url))

(defun md-entity-html (strings)
  ":private: A :entity node passes through only when it matches
&#?[A-Za-z0-9]+;, else it is escaped like any text."
  (let ((text (apply #'concatenate 'string strings)))
    (if (re:scan "^&#?[A-Za-z0-9]+;$" text)
      text
      (html-escape text))))

(defun md-link-html (source label refs &key title in-label icon)
  ":private: One anchor through the URL policy: an accepted source
renders a link (external http(s) carries target / rel like the SPA's
Markdown.tsx); a dropped source prints the label as text. LABEL is the
label's nodes, rendered here: inside the anchor with IN-LABEL T, since
an anchor never holds another — a link written in a link label prints
as one whose own source is dropped — else as ordinary inline content,
IN-LABEL carried from the enclosing label. ICON — an image in the
label is an icon (Markdown inline icons) — is carried from the
enclosing label into both branches: a link is looked through by the
rule, so it never decides."
  (let ((url (and (not in-label)
                  (stringp source)
                  (public-url-policy source))))
    (if url
      (html-anchor url (md-nodes-html label refs :in-label t :icon icon)
        :title title
        :external (external-link-p url))
      (md-nodes-html label refs :in-label in-label :icon icon))))

(defun md-code-block-class (lang)
  ":private: The class attribute value for a fenced block's language,
only when it matches ^[A-Za-z0-9_+-]+$ (else no class)."
  (when (and lang (re:scan "^[A-Za-z0-9_+-]+$" lang))
    (html-attribute (format nil "language-~a" lang))))

(defun md-node-html (node refs &key in-label icon)
  ":private: Our own walker over the 3bmd AST — 3bmd's HTML printer
interpolates URLs unescaped, so this file adds a fourth printer. One
case per node tag the parser and the tables / code-blocks extensions
emit, the :IMAGE-BLOCK node markdown-doc lifts an image block to,
plus a default that prints the node's string content escaped.
Every string goes through html-escape; :html / :raw-html print as
escaped text so a literal <script> is visible source; every URL goes
through public-url-policy. No regex post-processing anywhere. IN-LABEL
is T inside a link label: a link there renders no anchor. ICON is T
for an image that is an icon (Markdown inline icons): a :paragraph, a
:plain, a :heading, and a table cell decide it for their own content
by md-inline-icon-p, and every other node hands down what it was
given — so an image reached by a path that decides nothing is a
picture, as it was before the icons."
  (cond
    ((null node) "")
    ((stringp node) (html-escape node))
    ((consp node)
     (case (car node)
       (:heading
         ;; A container (Markdown inline icons): the heading decides
         ;; for its own contents.
         (let ((level (getf (cdr node) :level))
               (contents (getf (cdr node) :contents)))
           (format nil "<h~d>~a</h~d>"
             level
             (md-nodes-html contents refs
               :icon (md-inline-icon-p contents refs))
             level)))
       (:paragraph
         ;; A container too: the paragraph decides for its own inline
         ;; content.
         (format nil "<p>~a</p>"
           (md-nodes-html (cdr node) refs
             :icon (md-inline-icon-p (cdr node) refs))))
       (:plain
         ;; A tight list item's inline content: a container as well.
         ;; A table cell's :plain form never reaches this case — the
         ;; cell hands it to md-nodes-html as a list — so the cell
         ;; decides for itself, the same way (md-table-html).
         (md-nodes-html (cdr node) refs
           :icon (md-inline-icon-p (cdr node) refs)))
       (:emph
         ;; Looked through by the rule: the flag comes from above.
         (format nil "<em>~a</em>"
           (md-nodes-html (cdr node) refs
             :in-label in-label :icon icon)))
       (:strong
         (format nil "<strong>~a</strong>"
           (md-nodes-html (cdr node) refs
             :in-label in-label :icon icon)))
       (:code (format nil "<code>~a</code>" (md-nodes-html (cdr node) refs)))
       (:verbatim
         (format nil "<pre><code>~a</code></pre>"
           (md-nodes-html (cdr node) refs)))
       (:block-quote
         (format nil "<blockquote>~a</blockquote>"
           (md-nodes-html (cdr node) refs)))
       (:bullet-list
         (format nil "<ul>~a</ul>" (md-nodes-html (cdr node) refs)))
       (:counted-list
         (format nil "<ol>~a</ol>" (md-nodes-html (cdr node) refs)))
       (:list-item
         (format nil "<li>~a</li>" (md-nodes-html (cdr node) refs)))
       (:line-break "<br/>")
       (:horizontal-rule "<hr/>")
       (:entity (md-entity-html (cdr node)))
       (:link
         (let ((url (car (cdr node))))
           (if (and (not in-label) (public-url-policy url))
             (html-link (public-url-policy url) url
               :external (external-link-p (public-url-policy url)))
             (html-escape url))))
       (:mailto
         ;; The node's string is the URL, scheme included; the
         ;; address is the text.
         (let* ((raw (car (cdr node)))
                (url (and (not in-label) (public-url-policy raw)))
                (addr (md-mailto-address raw)))
           (if url
             (html-link url addr)
             (html-escape addr))))
       (:explicit-link
         ;; Looked through by the rule (Markdown inline icons): the
         ;; flag comes from above.
         (md-link-html (getf (cdr node) :source)
           (getf (cdr node) :label)
           refs
           :title (getf (cdr node) :title)
           :in-label in-label
           :icon icon))
       (:reference-link
         (let* ((label (getf (cdr node) :label))
                 (def (or (getf (cdr node) :definition) label))
                 (entry (assoc (md-label-key def) refs :test #'equal)))
           (if entry
             ;; Looked through by the rule: the flag comes from above.
             (md-link-html (first (cdr entry)) label refs
               :title (second (cdr entry))
               :in-label in-label
               :icon icon)
             ;; unresolved: literal brackets, the label as ordinary
             ;; inline content. Brackets are company by the rule, so
             ;; the flag is already T wherever this is met; it is
             ;; carried down for the image in the label.
             (format nil "[~a]"
               (md-nodes-html label refs
                 :in-label in-label :icon icon)))))
       (:image
         ;; The image node wraps its link plist one level deeper than
         ;; :explicit-link: (setf rest (cdr (first rest))). The
         ;; ICON flag ends here: md-image-html prints the class.
         (md-image-html (cdr (first (cdr node))) refs :icon icon))
       ((:reference) "")
       (:html (html-escape (md-nodes-plain (cdr node))))
       (:raw-html (html-escape (md-nodes-plain (cdr node))))
       (3bmd::table (md-table-html (cdr node) refs))
       (:image-block (md-image-block-html (cdr node)))
       (3bmd-code-blocks::code-block
         (let* ((lang (getf (cdr node) :lang))
                 (class (md-code-block-class lang)))
           (format nil "<pre><code~@[ class=\"~a\"~]>~a</code></pre>"
             class (html-escape (getf (cdr node) :content)))))
       (t (html-escape (md-nodes-plain (cdr node))))))
    (t "")))

(defun md-nodes-html (nodes refs &key in-label icon)
  ":private: NODES rendered by md-node-html, IN-LABEL and ICON
threaded through — IN-LABEL T inside a link label, where no link
renders an anchor; ICON T for an image that is an icon (Markdown
inline icons)."
  (apply #'concatenate 'string
    (mapcar (lambda (n)
              (md-node-html n refs :in-label in-label :icon icon)) nodes)))

(defun md-image-html (rest refs &key icon)
  ":private: An image through the image policy: only a site-absolute
/p/files/... source renders an <img> (alt is the plain text of the
label through html-attribute); every other source — external,
protocol-relative, data:, /api/file — becomes the escaped alt text
with no <img>. The route authorizes the row at fetch time. ICON T —
an image that is an icon (Markdown inline icons) — adds
class=\"md-icon\" after the title attribute, when there is one, and
+public-style+ sizes it; with ICON nil the <img> is exactly what it
was before the icons."
  (declare (ignore refs))
  (let* ((alt (md-nodes-plain (getf rest :label)))
         (alt-attr (html-attribute alt))
         (alt-text (html-escape alt))
         (title (getf rest :title))
         (title-attr (html-attribute title))
         (url (md-image-url rest)))
    (if url
      (format nil "<img src=\"~a\" alt=\"~a\"~@[ title=\"~a\"~]~@[ class=\"md-icon\"~]>"
        (html-attribute url) (or alt-attr "") title-attr icon)
      alt-text)))

(defun md-image-url (rest)
  ":private: The <img> source of one :image node's link plist — its
:source through public-url-policy's image rule — or nil, when the
walker prints the alt text instead (external, data:, /api/file, or a
reference-style image, which carries no :source)."
  (and (stringp (getf rest :source))
    (public-url-policy (getf rest :source) :image t)))

(defun md-preview-image-url (rest)
  ":private: The <img> source of one :image node's link plist when
the public file route serves it as an image, or nil. md-image-url
first, the walker's rule; then public-file-kind on the URL's path —
public-cut-query drops everything from the first ? or #, as the
route does — and the kind must be :image. The preview image is
fetched as an image, so a PDF, an svg, an uppercase extension, or a
name with no extension is never named, though the walker still
prints its <img> for it."
  (let ((url (md-image-url rest)))
    (and url
      (eq :image (public-file-kind (public-cut-query url)))
      url)))

(defun md-preview-image (rest)
  ":private: (:url url :alt alt) for one :image node's link plist when
md-preview-image-url accepts it, or nil. :alt is the collapsed non-blank
plain text of the inline label, or nil when blank."
  (let ((url (md-preview-image-url rest)))
    (when url
      (let* ((label (getf rest :label))
             (alt (when label
                    (nonblank-string-p
                      (collapse-whitespace (md-nodes-plain label))))))
        (list :url url :alt alt)))))

(defun md-first-preview-image (node)
  ":private: (:url url :alt alt) for the first image the preview can use
in NODE's subtree — depth-first, in document order — or nil when the
subtree holds none. Walks every list generically and stops at an :image
node, whose link plist it hands to md-preview-image, or at an
:IMAGE-BLOCK node (markdown-doc's lift), whose pictures it hands to
md-image-block-preview; an image one of them refuses is skipped, not
stopped at."
  (cond
    ((null node) nil)
    ((and (consp node) (eq (car node) :image))
      (md-preview-image (cdr (first (cdr node)))))
    ((and (consp node) (eq (car node) :image-block))
      (md-image-block-preview (cdr node)))
    ((consp node)
      (loop for child in node
        thereis (md-first-preview-image child)))
    (t nil)))

(defun md-first-image-url (node)
  ":private: The URL of the first image the preview can use in NODE's
subtree — depth-first, in document order — or nil when the subtree holds
none."
  (getf (md-first-preview-image node) :url))

(defun md-table-html (rest refs)
  ":private: A 3bmd::table node: :head holds one row of (th contents
align) cells, :body a list of rows; align is left / center / right or
nil (the align attribute is omitted). Wraps the table in a
.table-scroll box so a top-level table wider than the reading column
grows into the window and scrolls past the window edge, while nested
tables scroll inside their container. A cell is a container (Markdown
inline icons) and decides for itself, on its plain's children."
  (labels
    ((cell (node)
       (let ((tag (first node))
              (contents (second node))
              (align (third node)))
         (format nil "<~a~a>~a</~a>"
           (string-downcase (string tag))
           (if align
             (format nil " align=\"~(~a~)\"" align)
             "")
           ;; A cell is (TD (:PLAIN …) align): CONTENTS is the one
           ;; :PLAIN form. The walk of today renders it as a list —
           ;; the keyword prints nothing, the walker's :plain case is
           ;; never reached from here — so the cell decides as that
           ;; case would, on the plain's children: on CONTENTS itself
           ;; the first node is the keyword :PLAIN, which the rule
           ;; would count as company, and every image in every cell
           ;; would be an icon.
           (md-nodes-html contents refs
             :icon (md-inline-icon-p (cdr contents) refs))
           (string-downcase (string tag)))))
     (row (cells)
       (format nil "<tr>~{~a~}</tr>" (mapcar #'cell cells))))
    (let ((head (getf rest :head))
          (body (getf rest :body)))
      (format nil "<div class=\"table-scroll\"><table>~a~a</table></div>"
        (if head
          (format nil "<thead>~{~a~}</thead>" (mapcar #'row head))
          "")
        (if body
          (format nil "<tbody>~{~a~}</tbody>" (mapcar #'row body))
          "")))))

(defun markdown-html (source)
  ":private: SOURCE rendered to HTML by our own walker: parse with
the tables and code-blocks extensions (parsing only), collect the
:reference definitions, walk. An absent / empty source is the empty
string."
  (if (or (null source) (zerop (length (format nil "~a" source))))
    ""
    (let* ((doc (markdown-doc source))
           (refs (md-references doc)))
      (format nil "~{~a~^~%~}"
        (mapcar (lambda (n) (md-node-html n refs)) doc)))))

;;
;; END Markdown
;;

;;
;; BEGIN Markdown image blocks
;;
;; A top-level fenced code block whose info line is `image`,
;; `image-list` or `video` names entries — one /p/files/<type>/<path>
;; path per line, an optional quoted caption and an optional link after
;; it — and draws as figures instead of a code block (items "Image
;; widgets in markdown" and "Markdown fenced video"): `image` and
;; `video` name one entry, `image-list` several. What a block becomes
;; is each renderer's decision (md-image-block-html): a picture is the
;; image figure, an mp4 a `video` fence names is a native player
;; (render-video-figure), and any other file the file card. The spelling
;; is in docs/model-reference.md, under Markdown image blocks and
;; Markdown video blocks. The app parses it with micromark
;; (web/src/markdownImageBlock.ts), a more permissive parser than 3bmd
;; in places and a stricter one in others, so the grammar is
;; deliberately narrow and each function here mirrors its counterpart
;; there: a block either parser refuses is an ordinary code block on
;; both surfaces. None of these functions signals.
;;

(defun md-lone-carriage-return-p (text)
  ":private: T when TEXT, a string, holds a carriage return that is
not immediately followed by a newline. A carriage return alone ends a
line for micromark and is an ordinary character for 3bmd, so a block
holding one is a code block on both surfaces."
  (and (stringp text)
    (not (null (re:scan "\\r(?!\\n)" text)))))

(defun md-printable-ascii-p (text)
  ":private: T when TEXT is not empty and every character of it is
printable ASCII (code points 33 to 126)."
  (and (plusp (length text))
    (every (lambda (c) (<= 33 (char-code c) 126)) text)))

(defun md-image-block-width (token)
  ":private: The width TOKEN names — one or more digits that do not
start with 0 — as a positive integer, or nil for any other spelling.
No sign, no unit, no second number."
  (when (and (stringp token) (re:scan "^[1-9][0-9]*$" token))
    (parse-integer token)))

(defun md-image-block-kind (word)
  ":private: :image, :image-list or :video for the keyword, lowercase
and exact; nil for any other word."
  (cond
    ((string= word "image") :image)
    ((string= word "image-list") :image-list)
    ((string= word "video") :video)
    (t nil)))

(defun md-image-block-info (lang params)
  ":private: (:kind :image | :image-list | :video :width <integer> |
nil) for a fenced block's info line — LANG is the whole line as 3bmd
hands it, PARAMS the |… tail it keeps apart — or nil when the line is
not one. PARAMS must be nil: micromark folds that tail into its meta,
and the grammar has none. The lang is trimmed and split on whitespace:
the first word is the keyword, the rest is empty (no width) or one
width."
  (when (and (stringp lang) (null params))
    (let* ((words (re:split "\\s+" (u:trim lang)))
           (kind (md-image-block-kind (first words)))
           (rest (rest words))
           (width (and (null (rest rest))
                       (md-image-block-width (first rest)))))
      (and kind
        (or (null rest) width)
        (list :kind kind :width width)))))

(defun md-image-block-picture (token)
  ":private: The picture one path TOKEN names — (:url … :type … :path
… :name … :kind …) — or nil when it is not one: steps 2 and 3 of the
grammar. The token must be printable ASCII; everything from its first
? or # is dropped, as the public file route drops both;
public-url-policy, the walker's one URL policy for an image source,
is applied before the /p/files/<type>/<path> match; the path's
segments go through public-decode-segments, the route's own decoder,
and any that fails to decode or to pass its safety check is no
picture. The split keeps a trailing empty segment (re:split drops
one without :limit), so a path ending in a slash is malformed here
as it is in the app. :url is the path as written and cut (the page
prints it as written, and the route authorizes the row as guest at
fetch time), :type the type segment as written, :path the stored
path (the decoded segments after one leading /), :name its file
name, and :kind public-file-kind of the stored path."
  (when (md-printable-ascii-p token)
    (let* ((cut (subseq token 0
                   (or (position-if (lambda (c) (find c '(#\? #\#)))
                          token)
                       (length token))))
           (url (and (plusp (length cut))
                     (public-url-policy cut :image t)))
           (groups
             (and url
               (nth-value 1
                 (re:scan-to-strings "^/p/files/([a-zA-Z0-9-]+)/(.+)$"
                   url)))))
      (when groups
        (let* ((segments
                 (public-decode-segments
                   (re:split "/" (aref groups 1)
                     :limit most-positive-fixnum))))
          (when segments
            (let ((path (format nil "/~{~a~^/~}" segments)))
              (list :url url
                :type (aref groups 0)
                :path path
                :name (file-namestring-or-basename path)
                :kind (public-file-kind path)))))))))

(defun md-image-block-caption (text)
  ":private: The caption — TEXT, what sits between a picture line's
first and last double quote — with runs of spaces and tabs collapsed
to one space and both ends trimmed; nil when nothing remains, which is
no caption."
  (let ((collapsed
          (string-trim '(#\Space)
            (re:regex-replace-all "[ \\t]+" text " "))))
    (unless (zerop (length collapsed)) collapsed)))

(defun md-image-block-link (text)
  ":private: TEXT when it is a link — not empty, printable ASCII, and
no double quote (a space and a tab are not printable ASCII, so none
of the three is in it); nil otherwise."
  (and (md-printable-ascii-p text)
    (not (position #\" text))
    text))

(defun md-image-block-tail (text)
  ":private: Steps 4 to 6 of the grammar for TEXT — what follows a
picture line's path, spaces and tabs skipped, ending in no space or
tab — as the caption, the link (each nil when absent), and T when the
text is malformed. Nothing more means no caption and no link. A
double quote opens a caption that runs to the last double quote on
the line, so a caption may itself hold them; with no second quote
the line is malformed. What follows that quote, after spaces and
tabs, is the link when it is not empty. Otherwise the text is the
link. A link is one run of printable ASCII with no space, tab, or
double quote."
  (cond
    ((zerop (length text)) (values nil nil nil))
    ((char= (char text 0) #\")
     (let ((last (position #\" text :from-end t)))
       (if (zerop last)
         (values nil nil t)
         (let* ((after (subseq text (1+ last)))
                (link (md-image-block-link
                        (string-left-trim '(#\Space #\Tab) after))))
           (if (and (plusp (length after)) (null link))
             (values nil nil t)
             (values (md-image-block-caption (subseq text 1 last))
               link nil))))))
    (t (let ((link (md-image-block-link text)))
         (values nil link (null link))))))

(defun md-image-block-line (line)
  ":private: One picture line as (:url :type :path :name :kind
:caption :link) — steps 1 to 6 of the grammar — :caption and :link
nil when absent; the keyword :blank for a line of spaces, tabs, and
carriage returns; nil for a malformed line. The path is the leading
run of characters that are not a space, a tab, or a double quote."
  (let* ((trimmed (string-trim '(#\Space #\Tab #\Return) line))
         (end (position-if
                (lambda (c) (member c '(#\Space #\Tab #\")))
                trimmed))
         (picture
           (and (plusp (length trimmed))
             (md-image-block-picture
               (subseq trimmed 0 (or end (length trimmed)))))))
    (cond
      ((zerop (length trimmed)) :blank)
      ((null picture) nil)
      (t
        (multiple-value-bind (caption link malformed)
            (md-image-block-tail
              (if end
                (string-left-trim '(#\Space #\Tab)
                  (subseq trimmed end))
                ""))
          (and (not malformed)
            (append picture (list :caption caption :link link))))))))

(defun md-image-block-lines (content)
  ":private: CONTENT split on newline, each line through
md-image-block-line (step 1 trims the carriage return a CRLF line
ending leaves at a line's end), the blank lines dropped: the picture
lines' results, nil standing for a malformed line."
  (loop for line in (re:split "\\n" content)
    for result = (md-image-block-line line)
    unless (eq result :blank)
    collect result))

(defun md-image-block-one-type-p (entries)
  ":private: T when every entry's :type is the first's, compared
without regard to case."
  (let ((type (string-downcase (getf (first entries) :type))))
    (every (lambda (entry)
             (string= type (string-downcase (getf entry :type))))
      (rest entries))))

(defun md-image-block (lang params content)
  ":private: The image block one fenced code block names — (:kind
:image | :image-list | :video :width <integer> | nil :entries ((:url
:type :path :name :kind :caption :link) …)) — or nil when it names
none, which is an ordinary code block. LANG, PARAMS, and CONTENT are
the 3bmd code-block node's. First the carriage-return test, the app
gate's rule on what 3bmd hands over: nil when LANG or CONTENT holds a
carriage return that is not immediately followed by a newline. Then
the info line. Then the non-blank lines of CONTENT, each through
md-image-block-line: nil when there is no entry, a malformed line, a
second entry under :image or :video, or a :type that differs from the
first's under string-downcase. The block's kind is the grammar's alone
— what each entry is, a picture, a film, or another file, is decided
when it is drawn. The carriage-return test and the info test come
first, so an ordinary code block costs one scan and one re:split."
  (when (and (not (md-lone-carriage-return-p lang))
             (not (md-lone-carriage-return-p content)))
    (let ((info (md-image-block-info lang params)))
      (when info
        (let ((entries (md-image-block-lines content)))
          (and entries
            (every #'identity entries)
            (or (eq (getf info :kind) :image-list)
                (null (rest entries)))
            (md-image-block-one-type-p entries)
            (list :kind (getf info :kind)
              :width (getf info :width)
              :entries entries)))))))

(defun md-lift-image-block (node)
  ":private: NODE as the walker sees it: a top-level code block that
names an image block becomes (:image-block :kind … :width … :entries
(…)), each entry carrying the block's :width; every other node is
returned as it is."
  (let ((block
          (and (consp node)
            (eq (car node) '3bmd-code-blocks::code-block)
            (md-image-block (getf (cdr node) :lang)
              (getf (cdr node) :params)
              (getf (cdr node) :content)))))
    (if block
      (let ((width (getf block :width)))
        (list* :image-block
          (list :kind (getf block :kind)
            :width width
            :entries
            (loop for entry in (getf block :entries)
              collect (append entry (list :width width))))))
      node)))

(defun md-lift-image-blocks (doc)
  ":private: DOC with each top-level code block that names an image
block lifted (md-lift-image-block); nested nodes are returned as
they are, so a fence inside a list item or a blockquote stays what
3bmd made of it."
  (mapcar #'md-lift-image-block doc))

(defun md-image-block-html (block)
  ":private: An :image-block node's block as figures through the
figure printers: for :image the one figure; for :video the video figure
of its one entry (render-video-figure — the player, or the file card
when the route does not serve the file as video); for :image-list a
<div class=\"gallery\"> row around them, in written order."
  (if (eq (getf block :kind) :video)
    (render-video-figure (first (getf block :entries)))
    (let ((figures
            (apply #'concatenate 'string
              (mapcar #'render-figure (getf block :entries)))))
      (if (eq (getf block :kind) :image)
        figures
        (format nil "<div class=\"gallery\">~a</div>" figures)))))

(defun md-image-block-plain (block)
  ":private: An :image-block node's block as plain text: its captions
joined with one space — captions, never paths, so a body's block
never puts a file path into the meta description or the feed
description. The empty string when no picture has a caption."
  (format nil "~{~a~^ ~}"
    (remove nil
      (mapcar (lambda (entry) (getf entry :caption))
        (getf block :entries)))))

(defun md-image-block-preview (block)
  ":private: (:url … :alt …) for the first picture of an :image-block
node's block that the file route serves as an image, or nil when
none is: :alt is media-caption-text of the entry. A :video block is
never a preview, whatever its one entry is — a picture named by a
`video` fence included, since the page draws that as the file card,
not as a picture."
  (unless (eq (getf block :kind) :video)
    (loop for entry in (getf block :entries)
      when (eq (getf entry :kind) :image)
      do (return (list :url (getf entry :url)
                   :alt (media-caption-text entry))))))

;;
;; END Markdown image blocks
;;

;;
;; BEGIN Markdown inline icons
;;
;; An inline image written with company in its container — text, a
;; second image, a link beside it — is an icon: md-image-html prints
;; class="md-icon" on its <img>, and +public-style+ sizes it to a
;; fixed square on the middle of its line (item "Fix inline icons";
;; Donnie's Note "Another approach: fixed size": one size, and
;; nothing read from the image's title). An image alone in its
;; container is a picture and renders exactly as before. The
;; container is the paragraph, the heading, the tight list item, or
;; the table cell — not the line the image sits on — and the walker
;; decides once per container, passing the answer down as the ICON
;; flag (md-node-html, md-nodes-html, md-link-html).
;;
;; The app decides the same way in its own tree
;; (web/src/markdownInlineIcon.ts: singleImage), so the rule is
;; stated once and each side mirrors it — md-picture-content here is
;; singleImage there — and one matrix of cases, by name, runs through
;; both parsers (tests/markdown-icons-tests.lisp,
;; web/src/markdownInlineIcon.test.mjs). Two independent parsers must
;; agree, so whitespace is exactly five characters (a non-breaking
;; space is text on both), and a link, emphasis, and strong are
;; looked through. Where the parsers already read a body differently
;; — a line ending with a carriage return alone, a thematic break
;; directly followed by the picture's line — each keeps its own
;; reading, as it does for every block. None of these functions
;; signals.
;;
;; 1. Take the container's inline nodes.
;; 2. For each node: whitespace counts as nothing; an image counts as
;;    one picture; a link, emphasis, and strong are looked through at
;;    their own content; anything else is company.
;; 3. One picture and no company: that image is a picture. Otherwise
;;    every image in the container is an icon. No image at all:
;;    nothing to mark.
;;

(defun md-inline-space-p (node)
  ":private: T when NODE is nothing to the inline-icon rule: nil; a
string whose every character is a space, tab, newline, carriage
return, or form feed; or an :entity whose text is a character
reference for one of those five — decimal or hex, leading zeros
allowed — or &Tab; or &NewLine;. Nil for anything else: a
non-breaking space and every other character is company, here and in
the app alike, where the parser has already decoded the reference."
  (cond
    ((null node) t)
    ((stringp node)
     (every (lambda (c)
              (member c '(#\Space #\Tab #\Newline #\Return #\Page)))
       node))
    ((and (consp node) (eq (car node) :entity))
     (let ((text (apply #'concatenate 'string (or (cdr node) '("")))))
       (not (null
              (or (re:scan "^&#(0*(9|10|12|13|32)|[xX]0*(9|[aA]|[cC]|[dD]|20));$"
                    text)
                (re:scan "^&(Tab|NewLine);$" text))))))
    (t nil)))

(defun md-picture-content (nodes refs)
  ":private: NIL when NODES hold company, else the number of :image
nodes they hold — the inline-icon rule's count. A node that is
md-inline-space-p counts 0; an :image counts 1; :emph and :strong are
read through their own nodes; an :explicit-link through its label; a
:reference-link through its label only when its definition resolves
in REFS — by the lookup md-node-html makes, since an unresolved one
prints its brackets, and brackets are company; anything else is
company."
  (labels
      ((of-node (node)
         ;; NIL: company. Else what NODE adds to the count.
         (cond
           ((md-inline-space-p node) 0)
           ((not (consp node)) nil)
           ((eq (car node) :image) 1)
           ((member (car node) '(:emph :strong))
            (md-picture-content (cdr node) refs))
           ((eq (car node) :explicit-link)
            (md-picture-content (getf (cdr node) :label) refs))
           ((eq (car node) :reference-link)
            (let* ((label (getf (cdr node) :label))
                   (def (or (getf (cdr node) :definition) label)))
              ;; An unresolved reference prints its brackets, which
              ;; are company.
              (when (assoc (md-label-key def) refs :test #'equal)
                (md-picture-content label refs))))
           (t nil))))
    (loop
      with images = 0
      for node in nodes
      do (let ((count (of-node node)))
           (unless count (return nil))
           (incf images count))
      finally (return images))))

(defun md-single-picture-p (nodes refs)
  ":private: T when NODES are exactly one image and nothing else that
shows — the picture of its container, rendered as it was before the
icons."
  (eql 1 (md-picture-content nodes refs)))

(defun md-inline-icon-p (nodes refs)
  ":private: The ICON flag a container passes down for NODES: T unless
NODES are exactly one picture (md-single-picture-p) — an image is an
icon unless it is its container's one picture. With no image at all
there is nothing to mark, and the flag is T."
  (not (md-single-picture-p nodes refs)))

;;
;; END Markdown inline icons
;;

;;
;; BEGIN Styling sanitizer
;;

(defparameter *styling-policy*
  (sh:make-policy
    :allowed-tags '("a" "img" "span" "strong" "em" "br" "center" "p"
                    "div" "hr" "ul" "ol" "li" "code" "small" "sup"
                    "sub")
    :allowed-attributes
    '(("a" . ("href" "title" "style" "class"))
      ("img" . ("src" "alt" "title" "width" "height" "style" "class"))
      ("span" . ("style" "class"))
      ("strong" . ("style" "class"))
      ("em" . ("style" "class"))
      ("center" . ("style" "class"))
      ("p" . ("style" "class"))
      ("div" . ("style" "class"))
      ("hr" . ("style" "class"))
      ("ul" . ("style" "class"))
      ("ol" . ("style" "class"))
      ("li" . ("style" "class"))
      ("code" . ("style" "class"))
      ("small" . ("style" "class"))
      ("sup" . ("style" "class"))
      ("sub" . ("style" "class")))
    :allowed-protocols '("https" "mailto" "tel")
    :allowed-css-properties
    '("color" "background-color" "font-size" "font-weight" "font-style"
      "font-family" "text-decoration" "text-align" "margin" "margin-top"
      "margin-right" "margin-bottom" "margin-left" "padding" "padding-top"
      "padding-right" "padding-bottom" "padding-left" "display"
      "vertical-align" "height" "width" "max-height" "max-width"
      "line-height" "letter-spacing" "border" "border-radius" "gap"
      "align-items"))
  ":private: The cl-sanitize-html policy for the :styling slots: the
grammar's tags, attributes, and CSS properties. The URL protocols
here are a belt only — the authoritative pass owns URL prefixes
(styling-href-ok / styling-src-ok), because the library accepts any
/- or #-leading URL. Never sh:*email-policy* (data: URLs) or
sh:*strict-policy* (no img, no style).")

(defparameter +styling-max-length+ 4096
  ":private: Character cap on a :styling value, applied before the
first parse.")

(defun styling-href-ok (url)
  ":private: The URL to keep on an <a> href, or nil: a relative /p/
path, a mailto: address passing the public-url-policy mailto arm
verbatim (one @ in the whole URL — so ?subject= lives, a second @
does not), a clean tel: number (clean-tel-url, the markdown
walker's tel arm), or an absolute https:// URL with no userinfo,
after strip-url-noise (so a tab inside a scheme cannot slip the
prefix check). No http:, no fragments, no protocol-relative //."
  (let ((clean (strip-url-noise url)))
    (cond
      ((null clean) nil)
      ((re:scan "^/p/" clean) clean)
      ((re:scan "^mailto:" clean)
       (when (re:scan "^mailto:[^@\\s]+@[^@\\s]+$" clean) clean))
      ((clean-tel-url clean))
      ((re:scan "(?i)^https://" clean)
       (when (re:scan "(?i)^https://[^/@]+([/?#]|$)" clean) clean)))))

(defun styling-src-ok (url)
  ":private: The URL to keep on an <img> src, or nil: a
site-absolute /p/files/<type>/ source only (the public-url-policy
:image t rule) — no off-site images at all, so the SPA and /p/
agree by construction and the public CSP needs no divergence
note."
  (let ((clean (strip-url-noise url)))
    (and clean
      (re:scan "^/p/files/[a-zA-Z0-9-]+/" clean)
      clean)))

(defun styling-tag-action (tag)
  ":private: What the authoritative pass does with TAG: :keep for
the seventeen grammar tags; :drop (content dies with the tag) for
the raw-text and form elements; :unwrap (children survive as
text) for anything else."
  (cond
    ((member tag (sh:policy-allowed-tags *styling-policy*)
             :test #'string-equal)
     :keep)
    ((member tag '("script" "style" "noscript" "form" "input" "button"
                   "textarea" "select" "option" "optgroup" "fieldset"
                   "legend")
             :test #'string-equal)
     :drop)
    (t :unwrap)))

(defun styling-allowed-attrs (tag)
  ":private: The attribute whitelist for TAG from the policy, or nil
when the tag has none (br)."
  (cdr (assoc tag (sh:policy-allowed-attributes *styling-policy*)
              :test #'string-equal)))

(defun styling-css-value-ok (value)
  ":private: T when a CSS property value carries no url(, image-set(,
expression, javascript:, import, or @ (case-insensitive) — the
value shapes that can smuggle a load."
  (let ((v (string-downcase value)))
    (not (or (search "url(" v)
             (search "image-set(" v)
             (search "expression" v)
             (search "javascript:" v)
             (search "import" v)
             (search "@" v)))))

(defun styling-filter-css (css)
  ":private: A style attribute value reduced to its legal
property: value pairs — property in the policy's CSS whitelist,
value passing styling-css-value-ok — joined with \"; \". Empty
when nothing survives (the attribute then drops)."
  (let ((props nil))
    (dolist (part (re:split ";" css))
      (let* ((trimmed (string-trim '(#\Space #\Tab #\Newline) part))
             (colon (position #\: trimmed)))
        (when (and colon (plusp colon))
          (let* ((name (string-trim '(#\Space #\Tab)
                                    (subseq trimmed 0 colon)))
                 (value (string-trim '(#\Space #\Tab)
                                     (subseq trimmed (1+ colon)))))
            (when (and (plusp (length value))
                    (member name
                      (sh:policy-allowed-css-properties *styling-policy*)
                      :test #'string-equal)
                    (styling-css-value-ok value))
              (push (format nil "~A: ~A" name value) props))))))
    (format nil "~{~A~^; ~}" (nreverse props))))

(defun styling-replace-with-text (node text)
  ":private: Replace NODE with a text node carrying TEXT, in place
(plump:make-text-node appends to the parent — remove it, then
swap)."
  (let* ((parent (plump:parent node))
         (tnode (plump:make-text-node parent text)))
    (plump:remove-child tnode)
    (plump:replace-child node tnode)))

(defun styling-pass (html)
  ":private: The authoritative grammar pass over (already
library-sanitized) HTML: tags, attributes, CSS, URL prefixes,
rel / target strip, src-less img, comments, CDATA, doctype and
processing instructions. The library's sanitize-node does not
recurse into the children of a tag it unwraps, so markup nested
under a disallowed tag escapes it — this walk is what catches
<b><script>…</script></b> (probe-verified; div was the example
until it became a kept tag). Re-parses with
plump and serializes back; plump escapes text and attribute
values on serialize."
  (let ((root (plump:parse html)))
    (labels
        ((clean-element (node)
           (let ((tag (plump:tag-name node)))
             ;; Attribute whitelist (plump preserves attribute
             ;; case; remove by the exact hash key).
             (let ((allowed (styling-allowed-attrs tag))
                   (names nil))
               (maphash (lambda (k v)
                          (declare (ignore v))
                          (push k names))
                 (plump:attributes node))
               (dolist (name names)
                 (unless (member name allowed :test #'string-equal)
                   (plump:remove-attribute node name))))
             ;; CSS filter on a surviving style attribute.
             (let ((style (plump:attribute node "style")))
               (cond
                 ((null style) nil)
                 ((plusp (length (styling-filter-css style)))
                  (plump:set-attribute node "style"
                    (styling-filter-css style)))
                 (t (plump:remove-attribute node "style"))))
             ;; URL prefix rules.
             (let ((href (plump:attribute node "href")))
               (when href
                 (let ((ok (styling-href-ok href)))
                   (if ok
                     (plump:set-attribute node "href" ok)
                     (plump:remove-attribute node "href")))))
             (let ((src (plump:attribute node "src")))
               (when src
                 (let ((ok (styling-src-ok src)))
                   (if ok
                     (plump:set-attribute node "src" ok)
                     (plump:remove-attribute node "src")))))
             ;; The library's set-safe-defaults adds these to
             ;; every link; they are not our grammar.
             (when (plump:attribute node "rel")
               (plump:remove-attribute node "rel"))
             (when (plump:attribute node "target")
               (plump:remove-attribute node "target"))
             ;; A src-less img is not an image: keep the alt text
             ;; (the public-url-policy behavior), else drop it.
             (when (and (string-equal tag "img")
                     (not (plump:attribute node "src")))
               (let ((alt (plump:attribute node "alt")))
                 (if (and alt (plusp (length (string-trim " " alt))))
                   (styling-replace-with-text node alt)
                   (plump:remove-child node))))))
         (walk (node)
           (cond
             ((typep node 'plump:element)
              (let ((action (styling-tag-action (plump:tag-name node))))
                (cond
                  ((eq action :drop)
                   (plump:remove-child node))
                  ((eq action :unwrap)
                   ;; Walk the children while they are still ours,
                   ;; then splice the (now clean) children into the
                   ;; parent — every descendant is visited exactly
                   ;; once.
                   (loop for child across (copy-seq (plump:children node))
                     do (walk child))
                   (plump:splice node))
                  (t
                   (clean-element node)
                   (loop for child across (copy-seq (plump:children node))
                     do (walk child))))))
             ((typep node 'plump:comment)
              (plump:remove-child node))
             ((typep node 'plump:cdata)
              ;; CDATA becomes escaped text (the library's
              ;; escape-cdata semantics, applied on every path).
              (styling-replace-with-text node (plump:text node)))
             ((or (typep node 'plump:doctype)
                  (typep node 'plump:xml-header)
                  (typep node 'plump:processing-instruction))
              (plump:remove-child node)))))
      (loop for child across (copy-seq (plump:children root))
        do (walk child)))
    (plump:serialize root nil)))

(defun sanitize-styling-html (html)
  ":private: HTML reduced to the :styling grammar: string → string,
never signals. Truncates to +styling-max-length+ before the first
parse, runs sh:sanitize under *styling-policy* (the first pass:
tags, attributes, event handlers, URL protocols, CSS, comments,
CDATA), then styling-pass — the authoritative walk that catches
what the library misses. Idempotent on its own output (the
read-side belt depends on it); any error degrades to the empty
string (logged)."
  (handler-case
    (let* ((s (subseq html 0 (min (length html) +styling-max-length+)))
           (clean (sh:sanitize s *styling-policy*)))
      (styling-pass clean))
    (error (e)
      (pl:perror :in "sanitize-styling-html" :error e)
      "")))

(defun styling-first-style (html)
  ":private: The first non-blank style attribute in HTML (document
order, trimmed), or nil. Never signals — a malformed row degrades to
nil."
  (when (nonblank-string-p html)
    (handler-case
      (let ((found nil))
        (plump:traverse (plump:parse html)
          (lambda (node)
            (when (and (null found) (typep node 'plump:element))
              (let ((style (plump:attribute node "style")))
                (when (stringp style)
                  (let ((trimmed (u:trim style)))
                    (when (plusp (length trimmed))
                      (setf found trimmed))))))))
        found)
      (error (e)
        (pl:perror :in "styling-first-style" :error e)
        nil))))

;;
;; END Styling sanitizer
;;

;;
;; BEGIN Site chrome
;;

(defun site-chrome ()
  ":private: The one extension point the publisher / styling items
own. :title from *top-level-settings*; :publisher-name / :publisher-url /
:publisher-logo from the top-level :publisher model key when declared;
:banner-html / :footer-html from the styling slots when they are set
(sanitized at write time and again in styling-slot — each key absent when
the slot is not). Consumers: the header, the footer, og:site_name, the
favicon link, the JSON-LD publisher, and the RSS channel — all read this
plist and nothing else."
  (let ((banner (styling-slot "banner"))
        (footer (styling-slot "footer"))
        (publisher-name (model-publisher-name))
        (publisher-url (model-publisher-url))
        (publisher-logo (model-publisher-logo)))
    (append
      (list :title (or (getf *top-level-settings* :title) ""))
      (when publisher-name (list :publisher-name publisher-name))
      (when publisher-url (list :publisher-url publisher-url))
      (when publisher-logo (list :publisher-logo publisher-logo))
      (when banner (list :banner-html banner))
      (when footer (list :footer-html footer)))))

(defun type-label (type-key)
  ":private: The humanized type key (be-types emits no type labels)."
  (format nil "~:(~a~)" type-key))

(defun public-type-index-path (type-key)
  (format nil "/p/~a/" (string-downcase (string type-key))))

(defun public-home-page ()
  ":private: The configured :landing-page key when it is a public page
type, else nil. Pure settings read plus public-page-type-p; never reads
a content row."
  (let ((landing (model-landing-page)))
    (when (and landing (public-page-type-p landing))
      landing)))

(defun public-page-path (type-key)
  ":private: The site-absolute path of the public page TYPE-KEY: /p/
when it is the public home page, else /p/<downcased key>/."
  (if (eq type-key (public-home-page))
    "/p/"
    (format nil "/p/~a/" (string-downcase (string type-key)))))

(defun public-index-path (type-key)
  ":private: The site-absolute path of TYPE-KEY in the footer or root
index: public-page-path for a page type, public-type-index-path
otherwise."
  (if (eq (u:tree-get *compiled-model* type-key :phase-a-shape) :page)
    (public-page-path type-key)
    (public-type-index-path type-key)))

(defun public-record-path (type-key id)
  (format nil "/p/~a/~a" (string-downcase (string type-key)) id))

(defun public-feed-path (type-key)
  (format nil "/p/~a/rss.xml" (string-downcase (string type-key))))

(defun public-record-url (origin type-key id)
  (public-origin-absolute origin (public-record-path type-key id)))

(defun render-site-header (chrome open-in-app-href)
  ":private: The site header bar on every public page. :banner-html
(the styling slot's sanitized markup) wrapped in the same heading
element so the public stylesheet's header rules apply — the
header's home link is the title arm only (a banner may carry its
own anchors) — else the site title linking to /p/, with the
visible \"Open in app\" link that leads to the SPA."
  (let ((title (getf chrome :title))
        (banner (getf chrome :banner-html)))
    (format nil
      "<header class=\"site\">~a<nav><a href=\"~a\">Open in app</a></nav></header>~%"
      (or (when banner
            (format nil "<h1 class=\"site\">~a</h1>" banner))
        (format nil "<h1 class=\"site\"><a href=\"/p/\">~a</a></h1>"
          (html-escape title)))
      (html-attribute open-in-app-href))))

(defun render-site-footer (chrome open-in-app-href keys)
  ":private: The site footer: the styling slot (when set) in its own
div — block-level slot content cannot tangle with the inline link
run — then the \"Open in app\" link, optional publisher (linked when
:publisher-url is set, plain escaped text when only :publisher-name is
set), and one link per public index. (Built as separate segments: a
~@[~] whose subclause consumes more than the test argument would misalign
the ~{~} that follows.)"
  (let* ((footer (when (getf chrome :footer-html)
                   (format nil "<div class=\"slot\">~a</div>"
                     (getf chrome :footer-html))))
         (publisher-name (getf chrome :publisher-name))
         (publisher-url (html-attribute (getf chrome :publisher-url)))
         (publisher (cond
                      ((and publisher-name publisher-url)
                        (format nil " &middot; <a href=\"~a\">~a</a>"
                          publisher-url (html-escape publisher-name)))
                      (publisher-name
                        (format nil " &middot; ~a"
                          (html-escape publisher-name))))))
    (format nil
      "<footer class=\"site\">~a<a href=\"~a\">Open in app</a>~a~{ &middot; <a href=\"~a\">~a</a>~}</footer>"
      (or footer "")
      (html-attribute open-in-app-href)
      (or publisher "")
      (loop for key in keys
        append (list (html-attribute (public-index-path key))
                 (html-escape (type-label key)))))))

;;
;; END Site chrome
;;

;;
;; BEGIN Document head and structured data
;;

(defun render-head (spec)
  ":private: The <head> contents from a plist (:title :description
:canonical :favicon :og-type :image :image-alt :published :modified
:author-url :tags :site-name :feed :feed-title :json-ld :code-p). Every attribute
goes through html-attribute / html-escape; a tag whose value is absent is
omitted; <meta name=\"keywords\"> is never emitted; the JSON-LD block
(already \\u003c-escaped by json-ld-string) is inserted verbatim inside
its own data element. The optional code module is entirely static."
  (with-output-to-string (s)
    (write-string
      "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">"
      s)
    (format s "<title>~a</title>" (html-escape (getf spec :title)))
    (let ((description (html-attribute (getf spec :description))))
      (when description
        (format s "<meta name=\"description\" content=\"~a\">" description)))
    (let ((canonical (html-attribute (getf spec :canonical))))
      (when canonical
        (format s "<link rel=\"canonical\" href=\"~a\">" canonical)))
    (let* ((favicon-raw (getf spec :favicon))
           (favicon (html-attribute favicon-raw)))
      (when favicon
        (let ((favicon-type
                (html-attribute (public-file-content-type favicon-raw))))
          (format s "<link rel=\"icon\"~@[ type=\"~a\"~] href=\"~a\">"
            favicon-type favicon))))
    (let ((og-type (html-attribute (getf spec :og-type))))
      (when og-type
        (format s "<meta property=\"og:type\" content=\"~a\">" og-type)))
    (let ((og-title (html-attribute (getf spec :title))))
      (when og-title
        (format s "<meta property=\"og:title\" content=\"~a\">" og-title)))
    (let ((og-description (html-attribute (getf spec :description))))
      (when og-description
        (format
          s "<meta property=\"og:description\" content=\"~a\">"
          og-description)))
    (let ((image (html-attribute (getf spec :image))))
      (when image
        (format s "<meta property=\"og:image\" content=\"~a\">" image)
        (let ((image-alt (html-attribute (getf spec :image-alt))))
          (when image-alt
            (format s "<meta property=\"og:image:alt\" content=\"~a\">"
              image-alt))))
      (let ((url (html-attribute (getf spec :canonical))))
        (when url
          (format s "<meta property=\"og:url\" content=\"~a\">" url)))
      (let ((site-name (html-attribute (getf spec :site-name))))
        (when site-name
          (format
            s "<meta property=\"og:site_name\" content=\"~a\">" site-name)))
      (let ((published (html-attribute (getf spec :published))))
        (when published
          (format
            s "<meta property=\"article:published_time\" content=\"~a\">"
            published)))
      (let ((modified (html-attribute (getf spec :modified))))
        (when modified
          (format
            s "<meta property=\"article:modified_time\" content=\"~a\">"
            modified)))
      (let ((author-url (html-attribute (getf spec :author-url))))
        (when author-url
          (format s "<meta property=\"article:author\" content=\"~a\">"
            author-url)))
      (dolist (tag (getf spec :tags))
        (let ((tag-attr (html-attribute tag)))
          (when tag-attr
            (format s "<meta property=\"article:tag\" content=\"~a\">"
              tag-attr))))
      (format s "<meta name=\"twitter:card\" content=\"~a\">"
        (if image "summary_large_image" "summary")))
    (let ((feed (html-attribute (getf spec :feed)))
           (feed-title (html-attribute (getf spec :feed-title))))
      (when feed
        (format
          s "<link rel=\"alternate\" type=\"application/rss+xml\"~@[ title=\"~a\"~] href=\"~a\">"
          feed-title feed)))
    (format s "<style>~a~@[~%~a~]</style>" +public-style+
      (when (getf spec :code-p) +public-code-style+))
    (when (getf spec :code-p)
      (format s "<script type=\"module\">~a</script>" +public-code-script+))
    (let ((json-ld (getf spec :json-ld)))
      (when json-ld
        (format s "<script type=\"application/ld+json\">~a</script>"
          json-ld)))))

(defun json-ld-hash (pairs)
  ":private: One string-keyed equal hash table from a plist whose
keys are strings (plist-to-json downcases keys, so @type and
datePublished are impossible through it)."
  (let ((ht (make-hash-table :test #'equal)))
    (loop for key in pairs by #'cddr
      for value in (cdr pairs) by #'cddr
      do (setf (gethash key ht) value))
    ht))

(defun json-ld-string (object)
  ":private: OBJECT (nested string-keyed hash tables, lists as
arrays) as a JSON string with every < replaced by \\u003c — JSON has
no < outside string literals, so the global replace is exact, keeps
the block valid JSON, and means no record value can close the script
element. Do not HTML-escape the block."
  (re:regex-replace-all "<"
    (y:with-output-to-string* () (y:encode object))
    "\\\\u003c"))

;;
;; END Document head and structured data
;;

;;
;; BEGIN Record document body
;;

(defun field-label (type-key field-key)
  (or (u:tree-get *compiled-model* type-key :fields field-key :ui :label)
    (format nil "~:(~a~)" field-key)))

(defun featured-link-url (value)
  ":private: Absolute web URLs for featured links and :link fields.
Require a host and reject embedded whitespace or controls. The app's
linkFieldUrl applies the same rule before enabling Open and Copy."
  (when (nonblank-string-p value)
    (let ((url (u:trim value)))
      (when (and (re:scan
                   "^(?i)https?://[a-z0-9][a-z0-9.-]*(:[0-9]+)?([/?#]|$)"
                   url)
              (not (find #\\ url))
              (equal url (public-url-policy url)))
        url))))

(defun render-web-link (def value)
  ":private: The public Open control, or NIL for an unusable URL.
Featured textboxes predate :link and use the field label as their caption."
  (let* ((url (featured-link-url value))
         (ui (getf def :ui))
         (caption (if (eq (getf ui :widget) :link)
                    (getf ui :open-label)
                    (getf ui :label))))
    (when url
      (html-anchor url
        (format nil "~a <span aria-hidden=\"true\">↗</span>"
          (html-escape caption))
        :external t))))

(defun render-record-intro (type-key rec meta)
  ":private: Title and byline, with the optional featured link alongside.
The <h1> is render-page-heading's, so it carries the :styling
\"heading\" slot's style when the slot has a row (the page document's
headline — page-heading-style is the one reader for both documents)
and reads exactly <h1>title</h1> when it has none.
Only the guest projection supplies the URL, never the record's source code."
  (let* ((intro (format nil "~a~a"
                  (render-page-heading (public-title type-key rec)
                    (page-heading-style))
                  (or meta "")))
         (key (u:tree-get *compiled-model* type-key :featured-link-field))
         (link (when key
                 (render-web-link
                   (u:tree-get *compiled-model* type-key :fields key)
                   (u:tree-get rec :record key)))))
    (if link
      (format nil "<div class=\"record-intro\"><div>~a</div>~a</div>"
        intro link)
      intro)))

(defun author-field-key (type-key)
  ":private: The field key supplying TYPE-KEY's author: the declared
:author-field when present, else the first singular :target :users field
on the projection (View-form order)."
  (or (u:tree-get *compiled-model* type-key :author-field)
    (loop for key in (public-view-field-keys type-key)
      for def = (u:tree-get *compiled-model* type-key :fields key)
      when (and (singular-target-field-p def)
             (eq (getf def :target) :users))
      do (return key))))

(defun author-display-value (type-key fields)
  ":private: The author's non-blank display value for TYPE-KEY's record
FIELDS, or nil. Uses the declared :author-field when present (never
falling back to an unrelated :users field), else the first singular
:target :users field on the projection."
  (let ((key (author-field-key type-key)))
    (when key
      (nonblank-string-p (getf fields key)))))

(defun record-author (type-key rec)
  ":private: (:name string :path path-or-nil) for REC's author, or nil.
:path is populated only when the author field is a non-suppressed singular
target to a non-:users public type and the referenced row is readable by
guest (guest-record succeeds)."
  (let* ((fields (getf rec :record))
         (key (author-field-key type-key))
         (name (when key (nonblank-string-p (getf fields key)))))
    (when name
      (let* ((def (u:tree-get *compiled-model* type-key :fields key))
             (target (getf def :target))
             (sibling (u:make-keyword (format nil "~a-id" key)))
             (sibling-id (getf fields sibling))
             (target-rec
               (when (and (singular-target-field-p def)
                       (not (getf def :suppress-sibling))
                       target
                       (not (eq target :users))
                       (public-type-p target)
                       sibling-id)
                 (guest-record target sibling-id))))
        (list :name name
          :path (when target-rec
                  (public-record-path target sibling-id)))))))

(defun render-meta-line (type-key rec &optional (author nil author-p))
  ":private: The article meta line: the created date as <time>, and
the author span (linked when :path is present) when the record has one.
Built as independent segments joined with \" &middot; \" so a nil
timestamp never misaligns or drops the author."
  (let* ((created (getf rec :created-at))
         (iso (iso-utc created))
         (date (iso-utc-date created))
         (resolved (if author-p author (record-author type-key rec)))
         (iso-attr (html-attribute iso))
         (time-html (when iso-attr
                      (format nil "<time datetime=\"~a\">~a</time>"
                        iso-attr (html-escape (or date "")))))
         (author-name (getf resolved :name))
         (author-path (getf resolved :path))
         (author-html (when author-name
                        (format nil "<span class=\"author\">~a</span>"
                          (if author-path
                            (html-link author-path author-name)
                            (html-escape author-name)))))
         (parts (remove nil (list time-html author-html))))
    (when parts
      (format nil "<p class=\"meta\">~{~a~^ &middot; ~}</p>" parts))))

(defun record-keywords (type-key fields)
  ":private: Distinct non-blank keyword strings from TYPE-KEY's declared
:keywords-field, or nil when the type omits :keywords-field (never guesses
from field names). List values normalize string elements; string values
split on commas."
  (let ((key (u:tree-get *compiled-model* type-key :keywords-field)))
    (when key
      (let* ((value (getf fields key))
             (raw (cond
                    ((listp value)
                      (loop for item in value
                        when (stringp item)
                        collect (nonblank-string-p
                                  (collapse-whitespace item))))
                    ((stringp value)
                      (loop for part in (re:split "," value)
                        collect (nonblank-string-p
                                  (collapse-whitespace part)))))))
        (u:distinct-values (remove nil raw))))))

(defun markdown-field-keys (type-key)
  ":private: The :widget :markdown field keys in View-form order —
the rendered body and <content:encoded> follow this order."
  (loop for key in (public-view-field-keys type-key)
    for def = (u:tree-get *compiled-model* type-key :fields key)
    when (eq (u:tree-get def :ui :widget) :markdown)
    collect key))

(defun render-markdown-fields (type-key fields)
  ":private: Every markdown field's value rendered through our
walker, in View-form order. The child-entry renderer's: a child
summary is Markdown only."
  (format nil "~{~a~^~%~}"
    (loop for key in (markdown-field-keys type-key)
      collect (markdown-html (getf fields key)))))

(defun render-prose-fields (type-key fields)
  ":private: The body's prose, in View-form order: every :widget
:markdown field through the walker and every :widget :html field as
its sanitized document fragment (html-field-document — the value is
the read belt's cleaned copy; an app link becomes a root-relative
one, media paths stay). A field of any other widget renders nothing
here whatever its value (a gallery's list of names is not prose); a
blank prose field renders nothing; a Markdown-only type renders
exactly what render-markdown-fields did."
  (format nil "~{~a~^~%~}"
    (loop for key in (public-view-field-keys type-key)
      for widget = (u:tree-get *compiled-model* type-key :fields key
                               :ui :widget)
      for value = (getf fields key)
      for rendered = (cond
                       ((eq widget :html)
                         (and (value-present-p value)
                           (html-field-document value)))
                       ((eq widget :markdown) (markdown-html value)))
      when (and rendered (plusp (length rendered)))
      collect rendered)))

(defun image-widget-p (def)
  ":private: T when the field DEF is an image widget — the two
widgets the figures draw and both producers of the relations <dl>
leave alone."
  (member (u:tree-get def :ui :widget) '(:image :image-list)))

(defun image-field-values (type-key key value)
  ":private: The stored paths of one image widget's VALUE: a string
is one file, a list of strings several; anything else is skipped and
logged."
  (cond
    ((stringp value) (list value))
    ((and (listp value) (every #'stringp value)) value)
    (t
      (pl:pwarn :in "image-field-values"
        :type-key type-key :field-key key :value value)
      nil)))

(defun media-caption (pairs path)
  ":private: The authored caption for the stored PATH — the :caption
of the pair whose :name is PATH, matched exactly and never by
position (the wire contract of the \"<field>-captions\" sibling) — or
nil when there is no pair: a blank caption yields no pair, and is no
caption."
  (loop for pair in pairs
    when (string= (getf pair :name) path)
    do (return (getf pair :caption))))

(defun media-entry (asset pairs path)
  ":private: One stored file as a renderer entry: :url (the asset
type and the percent-encoded stored path), :name (the file name),
:kind (public-file-kind) and :caption (media-caption, or nil). The
renderer never reads, hashes, copies, or authorizes bytes — the file
route authorizes the row as guest at fetch time."
  (list :url (format nil "/p/files/~a/~a"
            (string-downcase (string asset))
            (encode-image-path path))
    :name (file-namestring-or-basename path)
    :kind (public-file-kind path)
    :caption (media-caption pairs path)))

(defun media-entries (type-key fields)
  ":private: One entry per stored file of every image widget on the
record, in View-form order. The asset type is (or (u:tree-get
field-def :source :table) owner-type), the same :table fe-fields
emits. Within an :image-list the entries are ordered by the stored
path — the asset type's :path column, the file name; u:safe-sort
returns a copy, and its predicate is given because it signals on an
empty list. Captions come from the record's \"<field>-captions\"
sibling, looked up by name, so the sort cannot mispair one."
  (loop for key in (public-view-field-keys type-key)
    for def = (u:tree-get *compiled-model* type-key :fields key)
    for values = (and (image-widget-p def)
                    (image-field-values type-key key
                      (getf fields key)))
    when values
    append
    (let* ((asset (or (u:tree-get def :source :table) type-key))
           (ordered (if (eq (u:tree-get def :ui :widget) :image-list)
                      (u:safe-sort values :predicate #'string<)
                      values))
           (pairs (getf fields (caption-sibling-key key))))
      (loop for path in ordered
        collect (media-entry asset pairs path)))))

(defun encode-image-path (path)
  ":private: The stored logical path (leading / stripped exactly
once — a double slash would be a 404 at the route) to encoded
segments joined by /."
  (let* ((trimmed (if (u:starts-with path "/")
                    (subseq path 1)
                    path))
         (segments (re:split "/" trimmed)))
    (format nil "~{~a~^/~}" (mapcar #'url-encode-segment segments))))

(defun media-caption-text (entry)
  ":private: The entry's caption as one line of plain text — the
treatment of titles and descriptions — or nil when it has none. The
stringp test comes first: collapse-whitespace formats its argument,
so an absent caption would otherwise come back as the text NIL."
  (let ((caption (getf entry :caption)))
    (and (stringp caption)
      (nonblank-string-p (collapse-whitespace caption)))))

(defun media-figcaption (caption)
  ":private: The <figcaption> element for a one-line CAPTION, or the
empty string when there is none."
  (if caption
    (format nil "<figcaption>~a</figcaption>" (html-escape caption))
    ""))

(defun md-image-block-href (entry)
  ":private: The href of an image-block entry's :link when
public-url-policy keeps it — the walker's one URL policy, as for
every Markdown link — else nil: a dropped link leaves the picture
with no anchor, as a dropped Markdown link prints its label as text.
Only an image-block entry carries :link; a widget's figure has none."
  (let ((link (getf entry :link)))
    (and (stringp link) (public-url-policy link))))

(defun md-video-figcaption (entry)
  ":private: The caption row of a video figure (item \"Markdown fenced
video\"). With no kept link it is media-figcaption of media-caption-text.
With a kept link (md-image-block-href, the walker's one URL policy) it
is a <figcaption> around html-anchor of the caption, else of the file
name — target / rel for an absolute http(s) URL. The link sits in the
caption row and never around the player, where it would make every
click on a playback control a navigation; a dropped link leaves an
unlinked caption."
  (let ((link (md-image-block-href entry))
        (caption (media-caption-text entry)))
    (if link
      (format nil "<figcaption>~a</figcaption>"
        (html-anchor link
          (html-escape (or caption (getf entry :name)))
          :external (external-link-p link)))
      (media-figcaption caption))))

(defun render-image-figure (entry)
  ":private: An image the route serves: <img> whose alt is the
caption, else the file name — never the record title, which
describes the page, not the picture — and a <figcaption> when there
is a caption. A blank caption shows nothing under the figure: a path
there would be the raw-path row back again. Two keys an image-block
entry carries and a widget's figure does not: :width, the picture's
width in pixels and an upper bound (<figure style=\"width:<n>px;
max-width:100%\"> and a width attribute on the <img>), and :link,
an anchor around the <img> through html-anchor (target / rel for an
absolute http(s) URL). Without either the output is exactly the
widget figure's."
  (let* ((caption (media-caption-text entry))
         (width (getf entry :width))
         (link (md-image-block-href entry))
         (img
           (format nil "<img src=\"~a\" alt=\"~a\"~@[ width=\"~d\"~]>"
             (html-attribute (getf entry :url))
             (or (html-attribute caption)
               (html-escape (getf entry :name)))
             width)))
    (format nil "<figure~@[ style=\"width:~dpx;max-width:100%\"~]>~a~a</figure>"
      width
      (if link
        (html-anchor link img :external (external-link-p link))
        img)
      (media-figcaption caption))))

(defun render-file-card (entry)
  ":private: A file the route does not serve as an image — a card:
the extension for a badge (the SPA's file tile badge), the file
name, and, when the route serves the file (pdf), an anchor that
opens it in a new tab. A refused file (svg, html) is the card with
no anchor: never a link the route answers 404. A caption, when the
image has one, is the <figcaption>."
  (let* ((caption (media-caption-text entry))
         (name (getf entry :name))
         (name-html
           (if (eq (getf entry :kind) :file)
             (format nil "<a href=\"~a\"~a>~a</a>"
               (html-attribute (getf entry :url))
               " target=\"_blank\" rel=\"noopener noreferrer\""
               (html-escape name))
             (html-escape name))))
    (format nil
      "<figure class=\"file\"><span class=\"badge\">~a</span> ~a~a</figure>"
      (html-escape (string-upcase (or (u:file-extension name) "FILE")))
      name-html
      (media-figcaption caption))))

(defun render-video-figure (entry)
  ":private: An mp4 the route serves (public-video-p) named by a
`video` fence: <figure class=\"md-video\"> holding a native <video
controls> and the caption row (md-video-figcaption) — a player with no
script, no autoplay, and its link clear of the controls. The bytes come
from /p/files/ as written, and the route authorizes the row as guest at
fetch time: the renderer never authorizes, so a private mp4 is a player
on the page and a 404 at fetch. A width is the figure's width (an
inline style with max-width:100%) and the width attribute on the
<video>; with none the player takes its own width up to the column. The
aria-label is the caption, else the file name — the image figure's alt
rule. Any other file the fence names — a picture, a .mov, an uppercase
.MP4 the route refuses — is the file card, whatever width or link its
line gives: the parsers recognise the grammar, and the renderer decides
what a source is."
  (if (public-video-p (getf entry :path))
    (let* ((caption (media-caption-text entry))
           (width (getf entry :width))
           (video
             (format nil
               "<video src=\"~a\" controls preload=\"metadata\" playsinline~@[ width=\"~d\"~] aria-label=\"~a\"></video>"
               (html-attribute (getf entry :url))
               width
               (or (html-attribute caption)
                   (html-escape (getf entry :name))))))
      (format nil
        "<figure class=\"md-video\"~@[ style=\"width:~dpx;max-width:100%\"~]>~a~a</figure>"
        width
        video
        (md-video-figcaption entry)))
    (render-file-card entry)))

(defun render-figure (entry)
  ":private: One <figure> per stored file: the image, or the card."
  (if (eq (getf entry :kind) :image)
    (render-image-figure entry)
    (render-file-card entry)))

(defun render-figures (entries)
  ":private: The figure block: every entry's figure, back to back."
  (apply #'concatenate 'string (mapcar #'render-figure entries)))

(defun file-namestring-or-basename (path)
  (let ((pos (position #\/ path :from-end t)))
    (if pos (subseq path (1+ pos)) path)))

(defun preview-image (type-key fields)
  ":private: (:url path :alt alt) for the record's preview image, or nil.
First the first image — never a file card — among the record's figures,
in figure order (using media-caption-text, nil when blank). When the
record has none, the first image of the prose, in prose order and
document order: the first inline Markdown image that the walker's image
URL rule accepts and the file route serves as an image
(md-first-preview-image), or the first <img> of an HTML fragment
served as an image (html-field-first-image)."
  (or (loop for entry in (media-entries type-key fields)
        when (eq (getf entry :kind) :image)
        do (return (list :url (getf entry :url)
                     :alt (media-caption-text entry))))
    (loop for key in (public-view-field-keys type-key)
      for value = (getf fields key)
      do (let ((found (if (html-prose-field-p type-key key)
                        (and (stringp value) (html-field-first-image value))
                        (and (eq (u:tree-get *compiled-model* type-key :fields key
                                             :ui :widget)
                                 :markdown)
                          (md-first-preview-image (markdown-doc value))))))
           (when found (return found))))))

(defun preview-image-url (type-key fields)
  ":private: The record's preview image as a site-absolute /p/files/
URL, or nil. The one value behind og:image and the JSON-LD image; the
caller makes it absolute."
  (getf (preview-image type-key fields) :url))

(defun scalar-field-row-p (type-key key fields)
  ":private: T when KEY contributes a <dl> row: a projected value
that is not nil / :null, on a field that is not markdown, not an
image widget, not a singular target (those are FK links), and not an
M2M list (those are the comma run). A :code widget also needs a
non-blank value (value-present-p): its <pre><code> box would
otherwise show empty, where a blank text of any other widget shows
no more than an empty cell."
  (let* ((def (u:tree-get *compiled-model* type-key :fields key))
         (widget (u:tree-get def :ui :widget))
         (value (getf fields key)))
    (and value
      (not (equal value :null))
      (not (member widget '(:markdown :html)))
      (not (member widget '(:image :image-list)))
      (not (singular-target-field-p def))
      (not (or (getf def :join-table) (eq (getf def :type) :list)))
      (or (not (eq widget :code))
        (value-present-p value)))))

(defun scalar-value-html (type-key key value)
  ":private: One <dd> value: booleans Yes / No (a NULL contributes no
row — the view-result fix keeps :null as :null); numbers through :ui
:precision when it is a number; :type :timestamp author fields as the
ISO string with Z; everything else escaped text."
  (let* ((def (u:tree-get *compiled-model* type-key :fields key))
         (precision (u:tree-get def :ui :precision)))
    (cond
      ((member value '(:true :false))
        (if (eq value :true) "Yes" "No"))
      ((and (numberp value) (numberp precision))
        (format nil "~,vf" precision value))
      ((and (numberp value)) (format nil "~a" value))
      ((eq (getf def :type) :timestamp) (html-escape (iso-utc value)))
      (t (html-escape value)))))

(defun render-scalar-dl (type-key fields)
  ":private: The compact <dl> of remaining scalar fields, View-form
order, one row each through render-field-row — the row printer the
page document shares, so :textarea, :code, and :hide-label read the
same on a record as on a page: a :hide-label that hides on the view
form (:view, :everywhere, and the deprecated t) omits the label text
here, while :add and :update leave it. Skip the intro's fields: the
author, the featured link, the identity fields, and the type's
:widget :heading field (the intro's <h1> prints its value). The
second value says whether the projection actually printed any code."
  (let* ((type (getf *compiled-model* type-key))
         (skip (list* (page-heading-field-key type-key)
                 (getf type :author-field)
                 (getf type :featured-link-field) (identity-keys type-key)))
         (code-p nil)
         (rows
           (loop for key in (public-view-field-keys type-key)
             for def = (u:tree-get type :fields key)
             for row = (and (not (member key skip))
                         (scalar-field-row-p type-key key fields)
                         (render-field-row type-key key def fields))
             when (and row (eq :code (u:tree-get def :ui :widget)))
             do (setf code-p t)
             when row collect row)))
    (values (when rows (format nil "<dl class=\"fields\">~{~a~}</dl>" rows))
      code-p)))

(defun public-fk-links (type-key rec)
  ":private: The projected singular-target fields (View-form order)
that are not image widgets and not a declared :author-field as <dt>/<dd>
rows — a :target image field is a figure above, and a declared author
field already renders in the byline: a :suppress-sibling field, an
ineligible target type, or a :users target renders the display value
as text; otherwise guest-record the \"<field>-id\" sibling — a record
yields an anchor to /p/<target>/<uuid> whose text is the target's
public-title, no record yields the display string. Never
resolve-reference-id; no second resolver. Targets of :users render
as text only."
  (let ((fields (getf rec :record))
        (author-field (u:tree-get *compiled-model* type-key :author-field)))
    (loop for key in (public-view-field-keys type-key)
      for def = (u:tree-get *compiled-model* type-key :fields key)
      for target = (getf def :target)
      for sibling = (u:make-keyword (format nil "~a-id" key))
      for sibling-id = (getf fields sibling)
      when (and (singular-target-field-p def)
             (not (image-widget-p def))
             (not (eq key author-field)))
      collect (let ((display (getf fields key)))
                (format nil "<dt>~a</dt><dd>~a</dd>"
                  (html-escape (field-label type-key key))
                  (if (and sibling-id
                         (not (getf def :suppress-sibling))
                         (public-type-p target)
                         (not (eq target :users)))
                    (let ((target-rec (guest-record target sibling-id)))
                      (if target-rec
                        (html-link
                          (public-record-path target sibling-id)
                          (public-title target target-rec))
                        (html-escape display)))
                    (html-escape display)))))))

(defun list-run-field-p (def)
  ":private: T when the list field DEF prints a comma run in the
relations <dl>: a :join-table or :type :list field whose widget is
not an image widget. An :image-list is a list field too, but it
renders as figures above the <dl>; printing its paths again would
show the raw paths a second time."
  (and (or (getf def :join-table) (eq (getf def :type) :list))
    (not (image-widget-p def))))

(defun render-m2m-runs (type-key fields)
  ":private: M2M list fields as <dt>/<dd> rows — a comma-separated
run of display values (the projection already holds display values)."
  (loop for key in (public-view-field-keys type-key)
    for def = (u:tree-get *compiled-model* type-key :fields key)
    for values = (getf fields key)
    when (and (list-run-field-p def) (listp values) values)
    collect (format nil "<dt>~a</dt><dd>~a</dd>"
               (html-escape (field-label type-key key))
               (html-escape (format nil "~{~a~^, ~}" values)))))

(defun render-relations-dl (type-key rec)
  ":private: FK links and M2M runs in one <dl>, View-form order
within each group."
  (let ((rows (append (public-fk-links type-key rec)
                (render-m2m-runs type-key (getf rec :record)))))
    (when rows
      (format nil "<dl class=\"fields\">~{~a~}</dl>" rows))))

(defun child-region-spec (type-key)
  ":private: The declared :view-form :children region (exactly one in
v1) with :sort normalized as region-spec-list does — (or (getf spec
:sort) '(:created-at :asc)); passing nil to be-list would select the
child type's :default-sort instead, which is the wrong contract."
  (let ((spec (car (u:tree-get *compiled-model* type-key :view-form
                       :children))))
    (when spec
      (list :type (getf spec :type)
        :via (getf spec :via)
        :sort (or (getf spec :sort) '(:created-at :asc))))))

(defun render-child-region (type-key parent-id)
  ":private: The declared child region, when the child type is
eligible: the children read through be-list as guest with the same
:fk-eq filter the SPA sends, unpaged (a crawler does not click next),
each entry rendered through the child's own View-form projection.
Child regions do not recurse. Omitted entirely when the child type is
ineligible or there are no readable children."
  (let ((spec (child-region-spec type-key)))
    (when spec
      (let* ((child (getf spec :type))
             (via (getf spec :via)))
        (when (public-type-p child)
          (let ((children (guest-records child
                           :filters `((,child ,via :fk-eq ,parent-id))
                           :sort (getf spec :sort))))
            (when children
              (format nil
                "<section class=\"children\"><h2>~a</h2>~{~a~}</section>"
                (html-escape (type-label child))
                (loop for child-rec in children
                  collect (render-child-entry child child-rec))))))))))

(defun render-child-entry (child-type rec)
  ":private: One child entry: title link to the child's own page, its
meta line, its markdown fields rendered — the child's projection,
not the parent's."
  (let* ((fields (getf rec :record))
         (id (getf fields :id))
         (title (public-title child-type rec)))
    (format nil "<div class=\"child\"><h3>~a</h3>~a~a</div>"
      (html-link (public-record-path child-type id) title)
      (or (render-meta-line child-type rec) "")
      (render-markdown-fields child-type fields))))

(defun render-record-body (type-key rec &optional (author nil author-p))
  ":private: The <article> and whether it contains a :code listing.
Intro, prose (markdown and HTML in View-form order), figures,
scalar rows, relations, then the child region."
  (let* ((fields (getf rec :record))
         (id (getf fields :id))
         (meta (if author-p
                 (render-meta-line type-key rec author)
                 (render-meta-line type-key rec))))
    (multiple-value-bind (rows code-p) (render-scalar-dl type-key fields)
      (values
        (format nil "<article>~a~a~a~a~a~a</article>"
          (render-record-intro type-key rec meta)
          (render-prose-fields type-key fields)
          (render-figures (media-entries type-key fields))
          (or rows "")
          (or (render-relations-dl type-key rec) "")
          (or (render-child-region type-key id) ""))
        code-p))))

;;
;; END Record document body
;;

;;
;; BEGIN Page document body
;;

(defun page-heading-field-key (type-key)
  ":private: The :widget :heading field key on TYPE-KEY's View form,
or nil when the form declares none. Type-generic — public-view-field-keys
serves a page and an ordinary record type alike — and the record
document reads it too (public-title, render-scalar-dl), beside the
page body; the name stays for the page path it was written for."
  (loop for key in (public-view-field-keys type-key)
    for def = (u:tree-get *compiled-model* type-key :fields key)
    when (eq (u:tree-get def :ui :widget) :heading)
    do (return key)))

(defun page-html-headline (type-key fields)
  ":private: The plain text of the first <h1> of the page's rendered
HTML fragments, View-form order — the headline a body-only page
supplies itself — or nil when no fragment carries one. Consulted only
when the View form declares no :widget :heading field (the
page-heading-field-key rule), and never when it declares one: a
declared heading field is the page's title even when blank."
  (loop for key in (public-view-field-keys type-key)
    when (html-prose-field-p type-key key)
    do (let ((headline (html-field-first-h1 (getf fields key))))
         (when headline (return headline)))))

(defun page-heading (type-key rec)
  ":private: The page's heading text: the trimmed nonblank value of
its :widget :heading field; else, when the form declares no heading
field, the first <h1> of its HTML fragments (page-html-headline), so
<title> and the JSON-LD name agree with the body a designer wrote;
else the humanized type label."
  (let* ((key (page-heading-field-key type-key))
         (fields (getf rec :record))
         (value (and key (getf fields key))))
    (cond
      ((nonblank-string-p value) (u:trim value))
      (key (type-label type-key))
      (t (or (page-html-headline type-key fields)
           (type-label type-key))))))

(defun page-heading-style ()
  ":private: The sanitized inline style string lifted from the
:styling \"heading\" slot, or nil."
  (styling-first-style (styling-slot "heading")))

(defun render-page-heading (text style)
  ":private: The <h1> headline of a page document or of a record
document — the page's heading field or type label, a record's
public-title — with the heading slot's style attribute when STYLE is
non-nil."
  (format nil "<h1~@[ style=\"~a\"~]>~a</h1>"
    (html-attribute style)
    (html-escape text)))

(defun value-present-p (value)
  ":private: T when VALUE renders a field on its own: not nil, not
:null, and not a blank string (:false and 0 are present). The page
document's rule for every field, and the record document's rule for
a :code widget's row."
  (and value
    (not (equal value :null))
    (or (not (stringp value))
      (plusp (length (u:trim value))))))

(defun render-code-row (label value)
  ":private: Full-width label and listing. LABEL is already escaped.
Encode CR so HTML newline normalization cannot change the copied text.
Only the fixed module can reveal the button or decorate the source."
  (format nil
    "<dt class=\"code-label\">~a<span role=\"status\"></span>~
     <button type=\"button\" hidden>Copy Code</button></dt>~
     <dd class=\"listing\"><pre><code>~a</code></pre></dd>"
    label (re:regex-replace-all "\\r" (html-escape value) "&#13;")))

(defun render-field-row (type-key key def fields)
  ":private: One <dt>/<dd> row for a non-heading, non-markdown field
— the one row printer of both document bodies, called by
render-scalar-dl for a record and render-page-body for a page, both
view surfaces. A :hide-label that hides on :view-form (:view,
:everywhere, and the deprecated t) omits the label text — read through
label-hidden-on-form-p, never truthiness, so :add and :update leave the
label here. The <dt> cell stays, empty: a :code row's Copy Code control
hangs off it. :textarea uses class=\"prewrap\"; :code gets a listing with
its own copy control; :link opens the URL or omits the row. Other
widgets go through scalar-value-html."
  (let* ((widget (u:tree-get def :ui :widget))
         (label (if (label-hidden-on-form-p
                       (u:tree-get def :ui :hide-label)
                       :view-form)
                  ""
                  (html-escape (field-label type-key key))))
         (value (getf fields key)))
    (case widget
      (:textarea
        (format nil "<dt>~a</dt><dd class=\"prewrap\">~a</dd>"
          label (html-escape value)))
      (:code (render-code-row label value))
      (:link
        (let ((link (render-web-link def value)))
          (when link
            (format nil "<dt>~a</dt><dd class=\"web-link\">~a</dd>"
              label link))))
      (otherwise
        (format nil "<dt>~a</dt><dd>~a</dd>"
          label (scalar-value-html type-key key value))))))

(defun render-page-body (type-key rec)
  ":private: The page document's <article>: the page's :view-form in
form order through public-view-field-keys. When no :heading widget is
declared on the view form and no HTML fragment on it carries an <h1>,
the article opens with <h1> of the type label (carrying any heading
styling slot); a declared :heading field renders as <h1> at its
position, and a body-only page's own <h1> — the first of its rendered
HTML fragments — stands alone as the headline (no fallback beside it).
Consecutive non-heading, non-prose fields share one
<dl class=\"fields\">; empty fields render nothing. The second value
says whether a :code field rendered."
  (let* ((fields (getf rec :record))
         (heading-key (page-heading-field-key type-key))
         (heading-style (page-heading-style))
         (parts nil)
         (code-p nil)
         (rows nil))
    (flet ((flush-rows ()
             (when rows
               (push (format nil "<dl class=\"fields\">~{~a~}</dl>"
                       (nreverse rows))
                 parts)
               (setf rows nil))))
      (unless (or heading-key (page-html-headline type-key fields))
        (push (render-page-heading (type-label type-key) heading-style)
          parts))
      (dolist (key (public-view-field-keys type-key))
        (let* ((def (u:tree-get *compiled-model* type-key :fields key))
               (widget (u:tree-get def :ui :widget))
               (value (getf fields key)))
          (cond
            ((eq widget :heading)
              (flush-rows)
              (push (render-page-heading (page-heading type-key rec)
                      heading-style)
                parts))
            ((eq widget :markdown)
              (when (value-present-p value)
                (flush-rows)
                (push (markdown-html value) parts)))
            ((eq widget :html)
              ;; the read belt's cleaned copy, as a document fragment
              (when (value-present-p value)
                (flush-rows)
                (push (html-field-document value) parts)))
            ((value-present-p value)
              (let ((row (render-field-row type-key key def fields)))
                (when (eq widget :code) (setf code-p t))
                (when row (push row rows)))))))
      (flush-rows))
    (values (format nil "<article>~{~a~}</article>" (nreverse parts))
      code-p)))

;;
;; END Page document body
;;

;;
;; BEGIN Documents
;;

(defun record-json-ld (origin canonical title rec image author keywords chrome)
  ":private: The BlogPosting JSON-LD object (string-keyed yason hash
tables, lists as arrays — plist-to-json downcases keys, so @type and
datePublished are impossible through it): headline, dates, url and
mainEntityOfPage (the same URL), optional image (absolute), optional
author (Person with name and optional absolute url), optional keywords
(array of strings), and optional publisher (Organization with name,
optional url, and optional absolute ImageObject logo) from CHROME.
json-ld-string applies the \\u003c replacement; render-head inserts the
result verbatim."
  (let* ((obj (json-ld-hash
                (list
                  "@context" "https://schema.org"
                  "@type" "BlogPosting"
                  "headline" title
                  "url" canonical
                  "mainEntityOfPage" canonical))))
    (when image (setf (gethash "image" obj) image))
    (let ((published (iso-utc (getf rec :created-at)))
          (modified (iso-utc (getf rec :updated-at))))
      (when published (setf (gethash "datePublished" obj) published))
      (when modified (setf (gethash "dateModified" obj) modified)))
    (when (getf author :name)
      (let ((person (json-ld-hash
                      (list "@type" "Person"
                        "name" (getf author :name)))))
        (when (getf author :path)
          (setf (gethash "url" person)
            (public-origin-absolute origin (getf author :path))))
        (setf (gethash "author" obj) person)))
    (when keywords
      (setf (gethash "keywords" obj) keywords))
    (let ((publisher-name (getf chrome :publisher-name))
          (publisher-url (getf chrome :publisher-url))
          (publisher-logo (getf chrome :publisher-logo)))
      (when publisher-name
        (setf (gethash "publisher" obj)
          (let ((pub (json-ld-hash
                       (list "@type" "Organization" "name" publisher-name))))
            (when publisher-url (setf (gethash "url" pub) publisher-url))
            (when publisher-logo
              (setf (gethash "logo" pub)
                (json-ld-hash
                  (list "@type" "ImageObject"
                    "url" (public-origin-absolute origin publisher-logo)))))
            pub))))
    (json-ld-string obj)))

(defun render-article-document (chrome open-app spec article code-p)
  ":private: Both article renderers return the HTML and a flag. Use the
same flag to include the fixed module and to authorize it in the CSP."
  (values
    (html-document
      (render-head (list* :code-p code-p spec))
      (format nil "~a<main>~a</main>~a"
        (render-site-header chrome open-app)
        article
        (render-site-footer chrome open-app (public-index-keys))))
    code-p))

(defun render-record-document (type-key id &key (origin *public-origin*))
  ":public: The record page at /p/<type>/<uuid> as a full HTML
string, or nil when guest-record finds no row (02 turns nil into
404). Signals from valid-public-origin on a bad PUBLIC_ORIGIN. Head:
viewport, <title>, meta description, canonical, optional favicon,
og:article, og:image (+ og:image:alt), article: times/author/tags,
twitter:card, the feed autodiscovery link, the JSON-LD BlogPosting block,
the inline style and, only for a rendered :code field, the code module.
The second value tells public-document whether to allow that module."
  (let* ((origin (valid-public-origin origin))
         (rec (guest-record type-key id)))
    (when rec
      (let* ((chrome (site-chrome))
             (fields (getf rec :record))
             (title (public-title type-key rec))
             (canonical (public-record-url origin type-key id))
             (site-title (getf chrome :title))
             (preview (preview-image type-key fields))
             (image (getf preview :url))
             (image-absolute (when image
                               (public-origin-absolute origin image)))
             (author (record-author type-key rec))
             (author-url (when (getf author :path)
                           (public-origin-absolute origin (getf author :path))))
             (keywords (record-keywords type-key fields))
             (feed (public-origin-absolute origin
                     (public-feed-path type-key)))
             (json-ld (record-json-ld origin canonical title rec
                         image-absolute author keywords chrome))
             (open-app (format nil "/#/app?type=~a&id=~a"
                         (url-encode-segment
                           (string-downcase (string type-key)))
                         id)))
        (multiple-value-call #'render-article-document chrome open-app
          (list :title (format nil "~a ~a ~a" title "–" site-title)
            :description (public-description type-key rec)
            :canonical canonical
            :favicon (getf chrome :publisher-logo)
            :og-type "article"
            :image image-absolute
            :image-alt (getf preview :alt)
            :published (iso-utc (getf rec :created-at))
            :modified (iso-utc (getf rec :updated-at))
            :author-url author-url
            :tags keywords
            :site-name site-title
            :feed feed
            :feed-title (format nil "~a feed" (type-label type-key))
            :json-ld json-ld)
          (render-record-body type-key rec author))))))

(defun page-json-ld (canonical heading description)
  ":private: The WebPage JSON-LD object for a public page document:
@context, @type WebPage, name, url, and optional description, encoded
through json-ld-string."
  (let ((obj (json-ld-hash
               (list "@context" "https://schema.org"
                 "@type" "WebPage"
                 "name" heading
                 "url" canonical))))
    (when description
      (setf (gethash "description" obj) description))
    (json-ld-string obj)))

(defun render-page-document (type-key &key (origin *public-origin*))
  ":public: The page document for a public :page t type at /p/<page>/
(or /p/ when it is the landing page) as a full HTML string, or nil when
the page is ineligible or has no matching content row. Signals from
valid-public-origin on a bad PUBLIC_ORIGIN. Head: viewport, <title>,
meta description, canonical, optional favicon, og:type website,
og:site_name, twitter:card, and a WebPage JSON-LD block — no article:
tags, no author, no feed link, no image. The second value tells
public-document whether to allow the code module."
  (let* ((origin (valid-public-origin origin))
         (rec (guest-page-record type-key)))
    (when rec
      (let* ((chrome (site-chrome))
             (site-title (getf chrome :title))
             (heading (page-heading type-key rec))
             (description (page-description type-key rec))
             (canonical (public-origin-absolute origin
                          (public-page-path type-key)))
             (json-ld (page-json-ld canonical heading description))
             (open-app (format nil "/#/app?type=~a"
                         (url-encode-segment
                           (string-downcase (string type-key))))))
        (multiple-value-call #'render-article-document chrome open-app
          (list :title (format nil "~a ~a ~a" heading "–" site-title)
            :description description
            :canonical canonical
            :favicon (getf chrome :publisher-logo)
            :og-type "website"
            :site-name site-title
            :json-ld json-ld)
          (render-page-body type-key rec))))))

(defun render-root-document (&key (origin *public-origin*))
  ":public: The document served at /p/: the configured landing page
when it is a public page type with a content row, else
render-root-index. Forward the landing page's code flag as well."
  (multiple-value-bind (document code-p)
      (let ((home (public-home-page)))
        (when home (render-page-document home :origin origin)))
    (if document
      (values document code-p)
      (render-root-index :origin origin))))

(defun render-type-index (type-key &key (origin *public-origin*))
  ":public: The type index at /p/<type>/ as a full HTML string, or
nil for an ineligible type. The type's :page-description rendered
through markdown-html when present, then every guest-readable record
newest-first as an entry with title link, date, and
public-description excerpt. The head carries og:type website, its own
canonical, and the feed autodiscovery link; no JSON-LD."
  (let* ((origin (valid-public-origin origin))
         (eligible (public-type-p type-key)))
    (when eligible
      (let* ((chrome (site-chrome))
             (label (type-label type-key))
             (site-title (getf chrome :title))
             (records (guest-records type-key :sort '(:created-at :desc)))
             (page-description (u:tree-get *compiled-model* type-key
                               :page-description))
             (open-app (format nil "/#/app?type=~a"
                         (url-encode-segment
                           (string-downcase (string type-key))))))
        (html-document
          (render-head
            (list :title (format nil "~a ~a ~a" label "–" site-title)
              :description (when page-description
                             (plain-markdown-text page-description))
              :canonical (public-origin-absolute origin
                           (public-type-index-path type-key))
              :favicon (getf chrome :publisher-logo)
              :og-type "website"
              :site-name site-title
              :feed (public-origin-absolute origin
                      (public-feed-path type-key))
              :feed-title (format nil "~a feed" label)))
          (format nil "~a<main><h1>~a</h1>~@[~a~]~a</main>~a"
            (render-site-header chrome open-app)
            (html-escape label)
            (when page-description (markdown-html page-description))
            (render-index-entries type-key records)
            (render-site-footer chrome open-app (public-index-keys))))))))

(defun render-index-entries (type-key records)
  ":private: The type index body: every record newest-first as a
title link, date, and public-description excerpt; \"No entries yet\"
when the type is readable but empty (an existing-but-empty container
renders)."
  (if records
    (format nil "<ul class=\"index\">~{~a~}</ul>"
      (loop for rec in records
        collect
        (let* ((fields (getf rec :record))
               (id (getf fields :id))
               (date (iso-utc-date (getf rec :created-at))))
          (format nil
            "<li><a href=\"~a\">~a</a>~@[ <span class=\"meta\">~a</span>~]~@[<p class=\"meta\">~a</p>~]</li>"
            (html-attribute (public-record-path type-key id))
            (html-escape (public-title type-key rec))
            (html-escape (or date ""))
            (html-attribute (public-description type-key rec))))))
    "<p class=\"meta\">No entries yet</p>"))

(defun render-root-index (&key (origin *public-origin*))
  ":public: The root index at /p/ as a full HTML string. Nil only
with guest off (the empty-state matrix row (a)); with guest on and
zero eligible types and zero written public pages the page renders
with a \"Nothing is published yet\" line (row (b)); with eligible
types or written public pages it lists types then written pages
(row (c))."
  (let* ((origin (valid-public-origin origin)))
    (when (model-guest-allowed)
      (let* ((chrome (site-chrome))
             (types (public-types))
             (pages (written-public-pages))
             (site-title (getf chrome :title)))
        (html-document
          (render-head
            (list :title site-title
              :canonical (public-origin-absolute origin "/p/")
              :favicon (getf chrome :publisher-logo)
              :og-type "website"
              :site-name site-title))
          (format nil "~a<main><h1>~a</h1>~a</main>~a"
            (render-site-header chrome "/#/app")
            (html-escape site-title)
            (if (or types pages)
              (format nil "<ul class=\"index\">~{~a~}</ul>"
                (append
                  (loop for key in types
                    collect (format nil
                              "<li><a href=\"~a\">~a</a> <a class=\"meta\" href=\"~a\">feed</a></li>"
                              (html-attribute (public-type-index-path key))
                              (html-escape (type-label key))
                              (html-attribute (public-feed-path key))))
                  (loop for key in pages
                    collect (format nil
                              "<li><a href=\"~a\">~a</a></li>"
                              (html-attribute (public-page-path key))
                              (html-escape (type-label key))))))
              "<p class=\"meta\">Nothing is published yet</p>")
            (render-site-footer chrome "/#/app" (append types pages))))))))

;;
;; END Documents
;;

;;
;; BEGIN App shell meta block
;;

(defun shell-meta ()
  ":private: The gate and the values of the SPA shell's meta block in
one read: nil — the shell is served as it stands — when *compiled-model*
or *rbac* is nil, guest login is off, or :landing-page names no public
:page t type with a content row; otherwise (list :title <site-chrome's
:title> :description <page-description of the landing page's record>).
Takes the same two reads render-root-document's first branch takes
(public-home-page, then guest-page-record), so a non-nil answer and
\"/p/ serves the landing page's document\" cannot drift apart on any
read of the model or the row. They part in one case, and it is meant:
PUBLIC_ORIGIN. public-route and render-page-document validate the
origin before those reads, so on a bad PUBLIC_ORIGIN /p/ is the plain
500 while this reads no origin and still answers its values — the
block needs none, and gating on it would leave the app's root bare for
exactly as long as the origin is misconfigured. Runs ahead of every
file read: serve-frontend's shell-document calls this first, so a
model it does not admit reads nothing and logs nothing.
guest-page-record already requires (model-guest-allowed) through
public-page-type-p."
  (let* ((home (and *compiled-model* *rbac* (public-home-page)))
         (rec (and home (guest-page-record home))))
    (when rec
      (list :title (getf (site-chrome) :title)
        :description (page-description home rec)))))

(defun render-shell-block (title description)
  ":private: The <meta> tags the described shell carries before
</head>, one per line and joined by newlines: meta description and
og:description only when (html-attribute DESCRIPTION) is non-nil,
og:title and og:site_name only when (html-attribute TITLE) is non-nil,
og:type website and twitter:card summary always — in that order, in
render-head's spellings and through its html-attribute escaping. The
title is the site's alone (og:site_name's value), the description the
landing page's own. No <title> (the shell keeps its element, and two
are invalid), no canonical link and no og:url (the shell's address is
the bare domain), no og:image."
  (let ((title-attr (html-attribute title))
        (description-attr (html-attribute description)))
    (format nil "~{~a~^~%~}"
      (append
        (when description-attr
          (list (format nil "<meta name=\"description\" content=\"~a\">"
                    description-attr)))
        (list "<meta property=\"og:type\" content=\"website\">")
        (when title-attr
          (list (format nil "<meta property=\"og:title\" content=\"~a\">"
                    title-attr)))
        (when description-attr
          (list (format nil
                    "<meta property=\"og:description\" content=\"~a\">"
                    description-attr)))
        (when title-attr
          (list (format nil "<meta property=\"og:site_name\" content=\"~a\">"
                    title-attr)))
        (list "<meta name=\"twitter:card\" content=\"summary\">")))))

(defparameter +shell-noscript+
  "<noscript><p><a href=\"/p/\">Public site</a></p></noscript>"
  "The described shell's link to the public site. Body content, never
head content: HTML permits only link, style, and meta inside a
<noscript> in <head>, an <a> there is non-conforming. It goes first in
<body>, outside #root, so React owns its container as before — a
crawler with no JavaScript reads a plain anchor, a browser with
scripts off shows it above the empty root, and a browser with
scripting on shows nothing.")

(defparameter *shell-head-anchor* "(?i)</head\\s*>"
  "The shell's first </head>, in any case and with whitespace before
the > tolerated: the meta block goes immediately before it.")

(defparameter *shell-body-anchor* "(?i)<body(?:\\s[^>]*)?>"
  "The shell's first <body> start tag, attributes included: the
<noscript> link goes immediately after it.")

(defun shell-anchor (shell anchor)
  ":private: The start and end positions of ANCHOR's first match in
SHELL, nil for both when SHELL has none. Only the first occurrence is
ever used."
  (re:scan anchor shell))

(defun shell-line-indent (shell pos)
  ":private: The whitespace that precedes POS on its own line — the
indentation of the line POS sits on when POS opens that line, and
never crossing a newline."
  (let ((start pos))
    (loop while (and (plusp start)
                  (find (char shell (1- start)) '(#\Space #\Tab)))
      do (decf start))
    (subseq shell start pos)))

(defun shell-indent-lines (indent block)
  ":private: BLOCK's lines joined by newlines, each indented two spaces
past INDENT: children of the line the block joins, beside the line
above it."
  (format nil "~{~a  ~a~^~%~}"
    (loop for line in (re:split "\\n" block)
      collect indent
      collect line)))

(defun shell-insert-block (shell pos block indent)
  ":private: SHELL with BLOCK spliced in at POS on lines of its own: a
newline opens the block unless POS opens a line, one closes it unless
the text at POS opens one, and every line is indented two spaces past
INDENT. SHELL itself — nothing inserted — when POS or BLOCK is nil, or
BLOCK is empty."
  (if (and pos block (plusp (length block)))
    (concatenate 'string
      (subseq shell 0 pos)
      (unless (or (zerop pos)
                (char= (char shell (1- pos)) #\Newline))
        (string #\Newline))
      (shell-indent-lines indent block)
      (unless (or (= pos (length shell))
                (char= (char shell pos) #\Newline))
        (string #\Newline))
      (subseq shell pos))
    shell))

(defun shell-splice-head (shell block)
  ":private: SHELL with BLOCK spliced before its first </head>: at the
start of that line's indentation, so the tags sit as children of <head>
beside the line above them. An anchor with text before it on its own
line is joined where it stands, on lines of its own. SHELL itself when
there is no </head> or BLOCK is nil or empty."
  (let* ((start (nth-value 0 (shell-anchor shell *shell-head-anchor*)))
         (indent (and start (shell-line-indent shell start))))
    (shell-insert-block shell
      (and start (- start (length indent)))
      block
      indent)))

(defun shell-splice-body (shell block)
  ":private: SHELL with BLOCK spliced immediately after its first <body>
start tag, a child of the <body> line. SHELL itself when there is no
<body> or BLOCK is nil or empty."
  (multiple-value-bind (start end)
      (shell-anchor shell *shell-body-anchor*)
    (shell-insert-block shell end block
      (and start (shell-line-indent shell start)))))

(defun shell-with-block (shell head-block body-block)
  ":private: SHELL with HEAD-BLOCK spliced immediately before the first
</head> (any case) and BODY-BLOCK immediately after the first <body>
start tag — each on lines of its own, indented two spaces past the
line it joins, so they sit as children of <head> and <body> beside the
line above them. Only the first occurrence of either anchor is used
and every original byte is kept in order. A missing anchor leaves that
insertion out, a nil or empty block inserts nothing, and a shell with
no anchor for either block comes back as it went in."
  (shell-splice-body (shell-splice-head shell head-block) body-block))

(defun shell-with-meta (shell meta)
  ":private: The described shell: SHELL with the meta block built from
META's :title and :description before </head> and the <noscript> link
to /p/ first in <body>; SHELL itself when META is nil. Takes the gate's
values as an argument and never calls shell-meta — the gate has to run
before the shell's file is read (serve-frontend's shell-document), so
this is reached only on a model the gate admits."
  (when meta
    (shell-with-block shell
      (render-shell-block (getf meta :title) (getf meta :description))
      +shell-noscript+)))

;;
;; END App shell meta block
;;

;;
;; BEGIN Sitemap and feed
;;

(defun xml-char-p (ch)
  ":private: The XML 1.0 Char production: #x9 | #xA | #xD |
#x20–#xD7FF | #xE000–#xFFFD | #x10000–#x10FFFF. Everything else —
the other C0 controls, #xFFFE, #xFFFF, and any surrogate SBCL lets
through — is not a character an XML parser accepts."
  (let ((code (char-code ch)))
    (or (= code 9) (= code 10) (= code 13)
      (and (>= code 32) (<= code #xD7FF))
      (and (>= code #xE000) (<= code #xFFFD))
      (and (>= code #x10000) (<= code #x10FFFF)))))

(defun xml-safe-string (string)
  ":private: STRING with every character outside the XML 1.0 Char
production dropped."
  (remove-if-not #'xml-char-p (format nil "~a" string)))

(defun xml-escape (string)
  ":private: xml-safe-string, then the five predefined XML entities."
  (with-output-to-string (s)
    (loop for ch across (xml-safe-string string)
      do (case ch
           (#\& (write-string "&amp;" s))
           (#\< (write-string "&lt;" s))
           (#\> (write-string "&gt;" s))
           (#\" (write-string "&quot;" s))
           (#\' (write-string "&apos;" s))
           (t (write-char ch s))))))

(defun cdata-wrap (string)
  ":private: STRING inside a CDATA section, with any ]]> split as
]]]]><![CDATA[> — both the text and the split go through
xml-safe-string first."
  (format nil "<![CDATA[~a]]>"
    (re:regex-replace-all "]]>"
      (xml-safe-string (format nil "~a" string))
      "]]]]><![CDATA[>")))

(defun render-sitemap (&key (origin *public-origin*))
  ":public: sitemap.xml as a string: root, every written public page
(except the landing page, which is already the root), every eligible
type index, and every record URL, absolute, XML-escaped, with
<lastmod> (the YYYY-MM-DD part of the fetched updated-at) on records
and none on indexes or pages. Nil when the model has guest login off
(there is nothing to list, and a sitemap naming a 404 root is worse
than none; 02 answers 404)."
  (let ((origin (valid-public-origin origin)))
    (when (model-guest-allowed)
      (let ((urls
              (append
                (list (public-origin-absolute origin "/p/"))
                (loop for key in (written-public-pages)
                  for path = (public-page-path key)
                  unless (string= path "/p/")
                  collect (public-origin-absolute origin path))
                (loop for key in (public-types)
                  collect (public-origin-absolute origin
                             (public-type-index-path key)))
                (loop for key in (public-types)
                  append (loop for rec in (guest-records key)
                           collect (list
                                     (public-record-url origin key
                                       (getf (getf rec :record) :id))
                                     (iso-utc-date
                                       (getf rec :updated-at))))))))
        (format nil
          "<?xml version=\"1.0\" encoding=\"UTF-8\"?>~%<urlset xmlns=\"http://www.sitemaps.org/schemas/sitemap/0.9\">~{~a~}</urlset>"
          (loop for entry in urls
            collect (if (stringp entry)
              (format nil "<url><loc>~a</loc></url>" (xml-escape entry))
              (let ((lastmod (second entry)))
                (format nil
                  "<url><loc>~a</loc>~@[<lastmod>~a</lastmod>~]</url>"
                  (xml-escape (first entry))
                  (when lastmod (xml-escape lastmod)))))))))))

(defun render-feed (type-key &key (origin *public-origin*))
  ":public: The per-type RSS 2.0 feed at /p/<type>/rss.xml as a
string, or nil for an ineligible type (a readable-but-empty type
renders with the channel and zero items). Items newest-first from the
query (:limit 50 — the limit is in the query, not applied after
hydrating everything): title, link and permalink guid, RFC 822
pubDate, plain <description>, and <content:encoded> with the rendered
markdown fields in a CDATA section."
  (let ((origin (valid-public-origin origin)))
    (when (public-type-p type-key)
      (let* ((chrome (site-chrome))
             (site-title (getf chrome :title))
             (label (type-label type-key))
             (page-description (u:tree-get *compiled-model* type-key
                               :page-description))
             (records (guest-records type-key
                        :sort '(:created-at :desc) :limit 50))
             (feed-url (public-origin-absolute origin
                         (public-feed-path type-key))))
        (format nil
          "<?xml version=\"1.0\" encoding=\"UTF-8\"?>~%<rss version=\"2.0\" xmlns:atom=\"http://www.w3.org/2005/Atom\" xmlns:content=\"http://purl.org/rss/1.0/modules/content/\" xmlns:dc=\"http://purl.org/dc/elements/1.1/\"><channel><title>~a</title><link>~a</link><description>~a</description><atom:link href=\"~a\" rel=\"self\" type=\"application/rss+xml\"/>~{~a~}</channel></rss>"
          (xml-escape (format nil "~a – ~a" label site-title))
          (xml-escape (public-origin-absolute origin
                        (public-type-index-path type-key)))
          (xml-escape (or (and page-description
                            (plain-markdown-text page-description))
                        site-title))
          (xml-escape feed-url)
          (loop for rec in records
            collect (feed-item type-key origin rec)))))))

(defun feed-item (type-key origin rec)
  ":private: One RSS <item>: title, link and guid isPermaLink=true
(the record URL), pubDate (RFC 822 from created-at), optional dc:creator,
optional category elements, plain description, and content:encoded with
the rendered prose fields (markdown, then HTML in View-form order) in
CDATA."
  (let* ((fields (getf rec :record))
         (id (getf fields :id))
         (url (public-record-url origin type-key id))
         (author-name (author-display-value type-key fields))
         (keywords (record-keywords type-key fields))
         (content (render-prose-fields type-key fields)))
    (format nil
      "<item><title>~a</title><link>~a</link><guid isPermaLink=\"true\">~a</guid>~@[<pubDate>~a</pubDate>~]~@[<dc:creator>~a</dc:creator>~]~{<category>~a</category>~}<description>~a</description><content:encoded>~a</content:encoded></item>"
      (xml-escape (public-title type-key rec))
      (xml-escape url)
      (xml-escape url)
      (rfc822-utc (getf rec :created-at))
      (when author-name (xml-escape author-name))
      (mapcar #'xml-escape keywords)
      (xml-escape (public-description type-key rec))
      (cdata-wrap content))))

;;
;; END Sitemap and feed
;;

;;
;; BEGIN Public routes (todo child 2)
;;

;; *public-file-content-types*, public-file-content-type, public-file-kind,
;; hex-byte, percent-decode-segment, public-segment-safe-p, and
;; public-decode-segments live in lisp/aux.lisp so model.lisp and
;; public-pages.lisp share one source of truth.

(defparameter *public-origin-warned* nil
  "T after decorate-public-url has logged one invalid-origin warning;
one line per process, not one per record.")

(defun public-cut-query (uri)
  ":private: URI with an absolute-form https?://host prefix stripped
and everything from the first ? dropped (query strings are ignored on
every public path — they do not change the document)."
  (let ((path (nth-value 1
                (re:scan-to-strings
                  "^(?:https?://[^/?#]*)?([^?#]*)" uri))))
    (or (and path (aref path 0)) "")))

(defun public-raw-path ()
  ":private: The raw request target (h:request-uri* — Hunchentoot has
already signaled its own 400 for a malformed percent escape before
dispatch, so %2F is still a / in script-name and unusable there),
cut at the first ? with an absolute-form host prefix stripped."
  (let ((uri (h:request-uri*)))
    (when uri (public-cut-query uri))))

(defun public-headers-for (status kind &key code-p)
  ":private: The headers every public response carries: caching by
status and artifact (200 documents and robots max-age 60, files
max-age 3600, 301s max-age 3600, every error no-store — a cached
miss must not delay a row or image published a second later),
nosniff always, and the document CSP. Only a rendered code field gets
a script-src, with the fixed module's hash as its sole source. JSON-LD
is inert data. No Access-Control-Allow-Origin anywhere."
  (let ((cache
          (case status
            (200 (case kind
                   (:file "public, max-age=3600")
                   (otherwise "public, max-age=60")))
            (301 "public, max-age=3600")
            (otherwise "no-store")))
        (csp
          (when (and (= status 200)
                  (member kind '(:root :type :record :page)))
            (format nil
              "default-src 'none'; img-src 'self'; media-src 'self'; ~
               style-src 'unsafe-inline'; base-uri 'none'; form-action 'none'~
               ~@[; script-src 'sha256-~a'~]"
              (when code-p +public-code-hash+)))))
    (append
      (list (cons "Cache-Control" cache)
        (cons "X-Content-Type-Options" "nosniff"))
      (when csp
        (list (cons "Content-Security-Policy" csp))))))

(defun public-content-type-for (kind)
  ":private: The explicit Content-Type for the artifact kind."
  (case kind
    (:file "application/octet-stream")
    (:html "text/html; charset=utf-8")
    (:feed "application/rss+xml; charset=utf-8")
    (:xml "application/xml; charset=utf-8")
    (t "text/plain; charset=utf-8")))

(defun public-error (status text)
  ":private: A plain error response: text/plain, no-store, a
one-line body — never the SPA shell, never an empty body (nil makes
Hunchentoot substitute its own status document)."
  (values status
    (public-headers-for status :text)
    text
    :text))

(defun public-not-found ()
  (public-error 404 "Not found"))

(defun public-method-not-allowed ()
  ":private: 405 with the allowed methods."
  (values 405
    (append (public-headers-for 405 :text)
      (list (cons "Allow" "GET, HEAD")))
    "Method not allowed"
    :text))

(defun public-unavailable ()
  ":private: 503 while *compiled-model* or *rbac* is nil — never the
SPA shell."
  (values 503
    (append (public-headers-for 503 :text)
      (list (cons "Retry-After" "5")))
    "Service unavailable"
    :text))

(defun public-redirect (location)
  ":private: The permanent-spelling 301 (crawlers consolidate on
permanent canonical spellings) with a one-line text body."
  (values 301
    (append (public-headers-for 301 :text)
      (list (cons "Location" location)))
    (format nil "~a" location)
    :text))

(defun public-document (kind document &optional code-p)
  ":private: A 200 document, or the plain 404 when the render
returned nil (no such public page: guest off, ineligible type,
missing or unreadable row). KIND names the artifact for the header
function (:root / :type / :record / :page get the document CSP; :feed /
:xml / :text do not); the fourth value is the content kind that names
the Content-Type."
  (if document
    (values 200
      (public-headers-for 200 kind :code-p code-p)
      document
      (case kind
        ((:root :type :record :page) :html)
        (t kind)))
    (public-not-found)))

(defun public-type-key-lookup (type-string)
  ":private: The type key for a public type segment — matched
against public-types (downcased symbol names), so an unknown or
ineligible type is a 404 without a database lookup."
  (let ((key (and (plusp (length type-string))
                (u:make-keyword type-string))))
    (when (member key (public-types)) key)))

(defun public-page-key-lookup (type-string)
  ":private: The type key for a public page segment — matched against
public-page-types (downcased symbol names), so an unknown or
ineligible page is a 404 without a database lookup."
  (let ((key (and (plusp (length type-string))
                (u:make-keyword type-string))))
    (when (member key (public-page-types)) key)))

(defun public-file-route (type-raw path-raw)
  ":private: /p/files/<type>/<path> — /api/file as guest: the type
segment must name a compiled fs-backed tree leaf with a path field
(a non-fs leaf has no path field and would 500 in fs-path), the
model must allow guests, the path segments must decode safely, the
row must be readable by the guest at fetch time (authorized-file-path
collapses :missing and :forbidden to 404 — a private file and a
missing file are indistinguishable from outside), and the stored
path's extension must be in the route's whitelist (images, mp4, and
pdf). The 200's headers say the route answers byte ranges
(Accept-Ranges: bytes) — the adapter serves one Range on a GET as a
206 (serve-public-pages). Returns the values 200 / headers /
file-plist / :file, or the 404."
  (let* ((type-key (u:make-keyword type-raw))
         (type-def (u:tree-get *compiled-model* type-key))
         (path-segments
           (public-decode-segments (re:split "/" path-raw))))
    (if (and type-def
          (getf type-def :tree)
          (getf type-def :is-leaf)
          (getf type-def :fs-backed)
          (path-field type-key)
          (model-guest-allowed)
          path-segments)
      (let* ((path (format nil "/~{~a~^/~}" path-segments))
             (content-type (public-file-content-type path)))
        (if content-type
          (multiple-value-bind (fs-path reason)
            (authorized-file-path type-key path *guest-user*)
            (declare (ignore reason))
            (if fs-path
              (values 200
                (append (public-headers-for 200 :file)
                  (list (cons "Accept-Ranges" "bytes")))
                (list :file fs-path :content-type content-type)
                :file)
              (public-not-found)))
          (public-not-found)))
      (public-not-found))))

(defun public-favicon-route ()
  ":private: /favicon.ico — delegates the model's :publisher :logo
(/p/files/<type>/<path>) to public-file-route so it inherits guest
authorization, exact image MIME type, caching, nosniff, HEAD support,
and error handling; plain 404 when no logo is declared, guest login is
off, or the file row is missing/private."
  (let* ((logo (model-publisher-logo))
         (groups (and (stringp logo)
                   (nth-value 1
                     (re:scan-to-strings "^/p/files/([^/]+)/(.+)$" logo)))))
    (if groups
      (public-file-route (aref groups 0) (aref groups 1))
      (public-not-found))))

(defun public-robots-body (origin)
  ":private: robots.txt: everything allowed, one absolute Sitemap
line — the reason this is a route and not a file in web/public/."
  (format nil "User-agent: *~%Allow: /~%Sitemap: ~a/sitemap.xml~%"
    origin))

(defun public-route (method raw-path &key (origin *public-origin*))
  ":public: The pure public router: METHOD (a keyword) and RAW-PATH
to four values — status, a headers alist, the body (a string, or a
plist (:file <fs-path-string> :content-type <whitelisted type>) for
a file to stream), and the artifact kind (:html :feed :xml :text
:file) that names the Content-Type. Touches no Hunchentoot special,
so direct tests can call it and still see a bad origin signal. The
grammar is matched on the raw path with [^/] captures (a %2F stays
inside one segment) and each capture is percent-decoded afterwards.
503 only while *compiled-model* or *rbac* is nil; a model switch is
an accepted few seconds of 500s (the adapter's boundary). 301, not
302. Query strings are ignored on every public path."
  ;; Defense in depth for direct callers: the query is cut here too,
  ;; not only in public-raw-path.
  (setf raw-path (public-cut-query raw-path))
  (unless (and *compiled-model* *rbac*)
    (return-from public-route (public-unavailable)))
  (unless (member method '(:get :head))
    (return-from public-route (public-method-not-allowed)))
  ;; The canonical origin every render builds URLs from, validated
  ;; here once (signals on a bad PUBLIC_ORIGIN; the adapter's
  ;; boundary turns that into the plain 500).
  (let ((origin (valid-public-origin origin)))
  (labels
    ((groups (regex)
       (nth-value 1 (re:scan-to-strings regex raw-path))))
    (let ((g-type (groups "^/p/([^/]+)$"))
          (g-feed (groups "^/p/([^/]+)/rss\\.xml$"))
          (g-index (groups "^/p/([^/]+)/$"))
          (g-slash (groups "^/p/([^/]+)/([^/]+)/$"))
          (g-record (groups "^/p/([^/]+)/([^/]+)$"))
          (g-file (groups "^/p/files/([^/]+)/(.+)$")))
      (cond
        ((string= raw-path "/p")
          (public-redirect "/p/"))
        ((string= raw-path "/p/")
          (multiple-value-call #'public-document :root
            (render-root-document :origin origin)))
        (g-type
          ;; only a known public type or page gets the slash redirect;
          ;; an unknown segment (/p/manifest.json) is the plain 404
          (let* ((segment (aref g-type 0))
                 (row-type (public-type-key-lookup segment))
                 (page (and (not row-type)
                         (public-page-key-lookup segment))))
            (cond
              (row-type (public-redirect (format nil "/p/~a/" segment)))
              (page (public-redirect (public-page-path page)))
              (t (public-not-found)))))
        (g-feed
          (let ((key (public-type-key-lookup (aref g-feed 0))))
            (if key
              (public-document :feed (render-feed key :origin origin))
              (public-not-found))))
        (g-index
          (let* ((segment (aref g-index 0))
                 (row-type (public-type-key-lookup segment))
                 (page (and (not row-type)
                         (public-page-key-lookup segment)))
                 (path (and page (public-page-path page))))
            (cond
              (row-type (public-document :type
                          (render-type-index row-type :origin origin)))
              ((and path (string= path "/p/")) (public-redirect path))
              (page (multiple-value-call #'public-document :page
                      (render-page-document page :origin origin)))
              (t (public-not-found)))))
        (g-slash
          (let ((key (public-type-key-lookup (aref g-slash 0))))
            (if key
              (public-redirect
                (format nil "/p/~a/~a"
                  (aref g-slash 0) (aref g-slash 1)))
              (public-not-found))))
        (g-record
          (let ((key (public-type-key-lookup (aref g-record 0)))
                (id-raw (aref g-record 1)))
            (cond
              ((null key) (public-not-found))
              ((not (re:scan *uuid-regex* id-raw)) (public-not-found))
              (t
                (multiple-value-call #'public-document :record
                  (render-record-document key id-raw :origin origin))))))
        (g-file
          (public-file-route (aref g-file 0) (aref g-file 1)))
        ((string= raw-path "/sitemap.xml")
          (public-document :xml (render-sitemap :origin origin)))
        ((string= raw-path "/robots.txt")
          (values 200
            (public-headers-for 200 :text)
            (public-robots-body origin)
            :text))
        ((string= raw-path "/favicon.ico")
          (public-favicon-route))
        (t (public-not-found)))))))

(defun public-dispatcher (request)
  "The namespace boundary: claims a request only when the raw path is
exactly /p, starts with /p/, or is exactly /sitemap.xml, /robots.txt,
or /favicon.ico; everything else returns nil so dispatch continues to
the SPA (a raw prefix dispatcher for /p would also capture /posts and
/piano — do not use one)."
  (declare (ignore request))
  (when (public-claimed-path-p (public-raw-path))
    #'serve-public-pages))

(defun public-claimed-path-p (raw-path)
  ":private: T for the paths the public namespace owns."
  (and raw-path
    (or (string= raw-path "/p")
      (u:starts-with raw-path "/p/")
      (string= raw-path "/sitemap.xml")
      (string= raw-path "/robots.txt")
      (string= raw-path "/favicon.ico"))))

(defun open-public-file (path)
  ":private: Open the authorized PATH as octets. The caller takes the
length under unwind-protect so even an error there closes the file."
  (open path :element-type '(unsigned-byte 8)))

(defun public-range-header ()
  ":private: The request's Range header, on a GET only — nil for every
other method. RFC 9110 §14.2: a server MUST ignore a Range header field
received with a request method for which range handling is not defined,
and GET is the only method for which that specification defines it. So a
HEAD with a Range runs the GET path on the full file: the 200's headers,
no Content-Range, and no body."
  (and (eq (h:request-method*) :get)
    (h:header-in* :range)))

(defun public-byte-range (header length)
  ":private: The one byte range HEADER names in a body of LENGTH bytes
— a `bytes=` range, its unit in any case — as two values, the inclusive
byte offsets START and END with START ≤ END < LENGTH. Both nil when the
header asks for nothing the route serves: absent, not a string, a
second range after a comma, an unknown unit, whitespace, `bytes=-`, or
a LENGTH that is not a positive integer — the caller then answers the
full 200, which RFC 9110 lets a server do with any Range it does not
serve. START is the keyword :unsatisfiable when the one range names no
byte: a first position at or past LENGTH, a last position below the
first, or a suffix of 0. A last position past the end is clamped to the
file's last byte, and a suffix longer than the body is the whole body.
Pure."
  (let ((groups
          (and (stringp header)
            (integerp length)
            (plusp length)
            (nth-value 1
              (re:scan-to-strings "(?i)^bytes=(\\d*)-(\\d*)\\z"
                header)))))
    (if (null groups)
      (values nil nil)
      (let* ((first-text (aref groups 0))
             (last-text (aref groups 1))
             (first (and (plusp (length first-text))
                       (parse-integer first-text)))
             (last (and (plusp (length last-text))
                      (parse-integer last-text))))
        (cond
          ;; `bytes=-`: a line with no range in it
          ((and (null first) (null last)) (values nil nil))
          ;; a suffix: the last N bytes, the whole body when N is longer
          ((null first)
            (if (plusp last)
              (values (max 0 (- length last)) (1- length))
              (values :unsatisfiable nil)))
          ;; first-last
          (last
            (if (or (>= first length) (< last first))
              (values :unsatisfiable nil)
              (values first (min last (1- length)))))
          ;; first-: to the end of the file
          ((>= first length) (values :unsatisfiable nil))
          (t (values first (1- length))))))))

(defun public-range-not-satisfiable (length)
  ":private: The 416 of a public file answer whose one byte range names
no byte: the error headers (no-store, nosniff), Content-Range: bytes
*/<length> — the length the client needs to ask again — a text/plain
content type, and the one-line body. Returns the body."
  (setf (h:return-code*) 416)
  (dolist (header (public-headers-for 416 :text))
    (setf (h:header-out (car header)) (cdr header)))
  (setf (h:header-out "Content-Range")
    (format nil "bytes */~a" length))
  (setf (h:content-type*) "text/plain; charset=utf-8")
  "Range not satisfiable")

(defun public-stream-bytes (out stream count path)
  ":private: Send COUNT bytes of PATH from STREAM's current position to
OUT, the client, and finish the output: the fixed-buffer loop, 8192
bytes at a time. A read that returns fewer bytes than asked for ends
the stream — the file shrank after its length was taken, and a loop
that trusted the length would spin on read-sequence's 0 at end of file.
A failure here is one after the headers are sent — the reader is gone
(seeking makes a browser drop the response in flight and ask again), or
a read failed mid-file — so nothing can be reported: it is one debug
line naming the path, the byte offset reached, and the error, and a
return. An error before the headers stays the adapter's plain 500."
  (let ((offset (or (file-position stream) 0))
        (total count)
        (buf (make-array 8192 :element-type '(unsigned-byte 8))))
    (handler-case
        (progn
          (loop
            while (plusp count)
            do (let* ((chunk-size (min 8192 count))
                      (read (read-sequence buf stream :end chunk-size)))
                 (write-sequence buf out :end read)
                 (decf count read)
                 (when (< read chunk-size) (return))))
          (finish-output out))
      (error (e)
        (pl:pdebug :in "public-stream-bytes"
          :status "stream ended early"
          :path path
          :offset (+ offset (- total count))
          :error e)))))

(defstruct (mp4-transfer (:constructor defer-mp4-transfer (send)))
  "An authorized MP4 response. Only SEND runs outside the request gate,
on the same Hunchentoot worker, with the already open file."
  send)

(defun serve-public-file (stream path length headers content-type status
                          start end)
  ":private: Set the route's headers and position the open file for a
full or partial response. Send ordinary files here. For an MP4 on
either route, hand the send and close to acceptor-dispatch-request."
  (let ((ranged (integerp start))
        (count (if (integerp start) (+ 1 (- end start)) length)))
    (setf (h:return-code*) (if ranged 206 status))
    (dolist (header headers)
      (setf (h:header-out (car header)) (cdr header)))
    (when ranged
      (setf (h:header-out "Content-Range")
        (format nil "bytes ~a-~a/~a" start end length)))
    (setf (h:content-type*) content-type)
    (setf (h:content-length*) count)
    (when ranged (file-position stream start))
    (if (equal content-type "video/mp4")
      (defer-mp4-transfer
        (lambda ()
          ;; A HEAD exits nonlocally from send-headers.
          (with-open-stream (input stream)
            (public-stream-bytes (h:send-headers) input count path))))
      (public-stream-bytes (h:send-headers) stream count path))))

(defun serve-authorized-file (path headers content-type status)
  ":private: Open the file under the same gate as its authorization.
Never reopen by name after the gate: another request could have
replaced it. Only a completed MP4 handoff takes ownership of STREAM."
  (let ((stream (open-public-file path))
        (response nil))
    (unwind-protect
        (let ((length (file-length stream)))
          (multiple-value-bind (start end)
              (public-byte-range (public-range-header) length)
            (if (eq start :unsatisfiable)
              (public-range-not-satisfiable length)
              (setf response
                (serve-public-file stream path length headers
                  content-type status start end)))))
      (unless (mp4-transfer-p response) (close stream)))))

(defun serve-public-pages ()
  "The Hunchentoot handler. Phase one runs inside one handler-case on
error (the server runs *show-lisp-errors-p* t, so an unhandled error
would leak the condition in an HTML page): the public-route call and,
for a file body, the open and file-length. Phase two — reached only
with a known outcome, nothing set before it — sets the status and
headers and returns a string, streams a file or defers an MP4 transfer
until the gate opens. HEAD runs the GET path; Hunchentoot drops the body.
A file answer reads the request's Range on a GET only
(public-range-header) through the pure public-byte-range: a range it
serves is a 206 with Content-Range and the range's bytes
(serve-public-file), one that names no byte is the 416 of
public-range-not-satisfiable, and anything else the full 200. The 500 is
built from nothing, so it never inherits a max-age or an image content
type from the route's own answer."
  (handler-case
      (multiple-value-bind (status headers body kind)
        (public-route (h:request-method*) (public-raw-path))
        (cond
          ((eq kind :file)
            (serve-authorized-file (getf body :file) headers
              (getf body :content-type) status))
          (t
            (setf (h:return-code*) status)
            (dolist (header headers)
              (setf (h:header-out (car header)) (cdr header)))
            (setf (h:content-type*) (public-content-type-for kind))
            body)))
    (error (e)
      (pl:perror :in "serve-public-pages"
        :error e
        :method (h:request-method*)
        :path (public-raw-path))
      (setf (h:return-code*) 500)
      (setf (h:header-out "Cache-Control") "no-store")
      (setf (h:header-out "X-Content-Type-Options") "nosniff")
      (setf (h:content-type*) "text/plain; charset=utf-8")
      "Internal error")))

;;
;; BEGIN :public-url on the wire records
;;

(defun warn-public-origin-once ()
  ":private: The invalid-PUBLIC_ORIGIN warn-once shared by the
singular and batch :public-url decorators: logs one pwarn per
process, never per record."
  (unless *public-origin-warned*
    (setf *public-origin-warned* t)
    (pl:pwarn :in "decorate-public-url"
      :reason "invalid PUBLIC_ORIGIN; key omitted"
      :value *public-origin*)))

(defun decorate-public-url (record type-key)
  ":private: Append :public-url \"<origin>/p/<type>/<uuid>\" to RECORD
when the type is public-type-p and the guest can read the row (a
fresh check — there is no lag window; a revoked role drops the key on
the next read). The key is omitted, never nil (plist-to-json renders
nil as [], truthy in JS), and never emitted under an invalid
PUBLIC_ORIGIN: the authenticated API keeps working without the key
while the public routes report the bad origin as a 500. Called from
be-rec only — never from rec, whose :record feeds valid-data on
update and would reject the unknown key. List reads go through
decorate-public-urls, the batch decorator."
  (let ((origin (ignore-errors (valid-public-origin))))
    (cond
      ((not origin)
        (warn-public-origin-once)
        record)
      ((not (public-type-p type-key)) record)
      (t
        (let ((id (getf record :id)))
          (if (user-allowed-resource *guest-user* id "read")
            (append record
              (list :public-url
                (public-record-url origin type-key id)))
            record))))))

(defun decorate-public-urls (records type-key)
  ":private: The batch form of decorate-public-url for list reads:
validates the origin once; for a public :page t type appends
:public-url (the page's absolute public-page-path, no row check — a
page is public by projection) to every record; otherwise asks
public-type-p once, harvests the guest-readable ids once
(permitted-row-ids), then decorates every record whose id is a member —
the same wire output as the singular decorator mapped over RECORDS (key
omitted, never nil), at one RBAC round trip per list instead of one per
record. be-rec keeps the singular decorator and its fresh single-row
check."
  (let ((origin (ignore-errors (valid-public-origin))))
    (cond
      ((not origin)
        (warn-public-origin-once)
        records)
      ((public-page-type-p type-key)
        (let ((url (public-origin-absolute origin
                     (public-page-path type-key))))
          (mapcar (lambda (record)
                    (append record (list :public-url url)))
            records)))
      ((not (public-type-p type-key)) records)
      (t
        (let ((ids (permitted-row-ids type-key *guest-user* "read")))
          (mapcar
            (lambda (record)
              (let ((id (getf record :id)))
                (if (member id ids :test #'equal)
                  (append record
                    (list :public-url
                      (public-record-url origin type-key id)))
                  record)))
            records))))))

;;
;; END :public-url on the wire records
;;
