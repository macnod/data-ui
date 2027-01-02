(in-package :data-ui)

;;; ---------------------------------------------------------------------------
;;; Runtime stylesheet tests (the :styling "stylesheet" slot)
;;; ---------------------------------------------------------------------------
;;;
;;; The restricted CSS grammar of lisp/stylesheet.lisp, pinned with no
;;; database: valid-stylesheet is the write gate and stylesheet-text
;;; the read belt. The designer-facing grammar is docs/styling.md;
;;; every family that document names has a case here, accepted or
;;; refused with its reason.

(def-suite stylesheet-suite
  :description "the restricted stylesheet grammar (no DB)")

(in-suite stylesheet-suite)

(defparameter *ss-valid*
  '(""                                       ; blank clears the slot
    "   /* a comment alone */  "
    "a { color: red }"
    "a { color: RED ! important }"
    "a { color: red !important }"
    "* { display: none }"
    ".a .b.c > d + e ~ f:hover { color: red }"
    "a[href] { color: red }"
    "a[href=\"x\"][lang|=en][title~=\"y\" i] { color: red }"
    "li:nth-child(2n+1):not(.x, [data-y=\"z\" i]) { color: red }"
    "a:is(:hover, :focus-visible):where(.q) { color: red }"
    "input:disabled, button:focus-visible { outline: 2px solid currentColor }"
    "html:lang(en) > p { color: red }"
    ":root { --lp-navy: #0b1f3a }"
    "p { font-family: \"Inter\", system-ui, sans-serif; font-size: clamp(1rem, 2vw, 1.5rem) }"
    ".x { color: #A1B2C3; background: linear-gradient(to right, rgba(11,31,58,.9), #0b1f3a) 0 0 / 100% 100% no-repeat }"
    ".hero { display: grid; grid-template-columns: repeat(2, minmax(0, 1fr)); gap: 2rem; width: calc(100% - 2rem) }"
    "a { color: var(--lp-ink, var(--lp-fallback, black)) }"
    "a { --lp-x: calc(1px + 2rem); color: var(--lp-x) }"
    "li { list-style-type: none }"
    "@media (max-width: 720px) { .hero { grid-template-columns: 1fr } }"
    "@media screen and (min-width: 40em), print { a:hover { color: blue } }"
    "@media all and (monochrome) { a { color: red } }"
    "@media (min-width: 720px) and (max-width: 900px) { a { color: red } }"
    "@media print { a { color: red } }"
    "@media (min-width: 720px) { @media (max-width: 900px) { @media (orientation: landscape) { a { color: red } } } }"
    "body[data-dui-guest=\"true\"][data-dui-landing=\"true\"][data-dui-type=\"home\"][data-dui-view=\"page\"] { padding: 0 }"
    ".dui-html .lp-hero img { aspect-ratio: 16 / 9; object-fit: cover; max-width: 100% }"
    "a:focus-visible { outline-offset: 2px }"
    "a { color: red } /* a closed comment is whitespace */ b { color: blue }")
  "Stylesheets valid-stylesheet accepts.")

(defparameter *ss-refused*
  '(("a { color: url(x.png) }" . "url(")
    ("a { background: u/**/rl(x.png) }" . "rl(")
    ("a { background: URL(x.png) }" . "url(")
    ("a { color: red; background-image: image-set(\"a.png\" 1x) }" . "image-set(")
    ("a { --x: 1 }" . "--x is not in the allowed set")
    ("a { -lp-x: 1 }" . "-lp-x is not in the allowed set")
    ("a { --lp-x: calc(1px + 2px); color: var(--lp-x, var(--other)) }" . "--lp-")
    ("a { color: var(--x) }" . "--lp-")
    ("a { color: var(1) }" . "--lp-")
    ("a { color: var(--lp-x) url(x.png) }" . "url(")
    ("a { --lp-x: url(a.png) }" . "url(")
    ("a { position: fixed; top: 0 }" . "position is not in the allowed set")
    ("a { z-index: 9 }" . "z-index is not in the allowed set")
    ("a { transform: scale(2) }" . "transform is not in the allowed set")
    ("a { opacity: 0 }" . "opacity is not in the allowed set")
    ("a { visibility: hidden }" . "visibility is not in the allowed set")
    ("a { pointer-events: none }" . "pointer-events is not in the allowed set")
    ("a { cursor: pointer }" . "cursor is not in the allowed set")
    ("a { content: \"x\" }" . "content is not in the allowed set")
    ("a { transition: all 1s }" . "transition is not in the allowed set")
    ("a { animation: spin 1s }" . "animation is not in the allowed set")
    ("a { filter: blur(2px) }" . "filter is not in the allowed set")
    ("a { left: 0 }" . "left is not in the allowed set")
    ("a { behavior: url(x.htc) }" . "behavior is not in the allowed set")
    ("a { -moz-binding: url(x.xml) }" . "-moz-binding is not in the allowed set")
    ("@import url(x.css);" . "@import is not allowed")
    ("@font-face { font-family: x }" . "@font-face is not allowed")
    ("@supports (display: grid) { a { color: red } }" . "@supports is not allowed")
    ("@keyframes spin { from { color: red } }" . "@keyframes is not allowed")
    ("@charset \"utf-8\";" . "@charset is not allowed")
    ("a::before { content: 'x' }" . "expected a pseudo-class")
    ("a::after { color: red }" . "expected a pseudo-class")
    ("a: { color: red }" . "ends with ':'")
    ("a { color: expression(alert(1)) }" . "expression(")
    ("a { color: red;; }" . "expected a property name")
    ("a { }" . "rule block is empty")
    ("a { color: red } b { }" . "rule block is empty")
    ("a, { color: red }" . "ends with a combinator")
    ("a > { color: red }" . "ends with a combinator")
    ("a > > b { color: red }" . "with nothing before it")
    (", a { color: red }" . "with nothing before it")
    ("{ color: red }" . "with no selector")
    ("a { color: red" . "missing its ';' or the block's closing")
    ("a { color: red; " . "rule block is missing its closing")
    ("a { color red }" . "expected ':'")
    ("a { color: }" . "has no value")
    ("a { color: !important }" . "has no value")
    ("a { color: red !important blue }" . "in a value")
    ("a { color: red !imoortant }" . "in a value")
    ("a { color: (red) }" . "in a value")
    ("a { color: rgb(0,0,0 }" . "is not allowed in a value")
    ("a { color: red) }" . ") with no (")
    ("a { font-family: \"two" . "string is not closed")
    (".a:unknown { color: red }" . "unknown is not in the allowed set")
    (".a:HOVERX { color: red }" . "hoverx is not in the allowed set")
    (".a:nth-child(:hover) { color: red }" . "in an nth selector")
    (".a:lang(en, fr) { color: red }" . "one language tag")
    ("a:not { color: red }" . "not is not in the allowed set")
    ("a { } @media { }" . "rule block is empty")
    ("a { color: red } @media { a { color: blue } }" . "@media has no query")
    ("@media { }" . "@media has no query")
    ("@media min-width { a { color: red } }" . "media type or keyword")
    ("@media (min-width: 720px) { color: red }" . "")
    ("@media (min-width: 720px) { }" . "@media block is empty")
    ("@media (min-width: 720px) { a { color: red }" . "missing its closing")
    ("@media (width >= 720px) { a { color: red } }" . "not allowed in a media query")
    ("@media (min-width: 1px) { @media (min-width: 2px) { @media (min-width: 3px) { @media (min-width: 4px) { a { color: red } } } } }" . "nested too deeply")
    ("a { color: red } <script>" . "<")
    ("a { color: red } /* never closed" . "comment is not closed")
    ("a { color: \"never closed }" . "string is not closed"))
  "Stylesheets valid-stylesheet refuses: (css . reason substring). An
empty reason is only asserted to be a refusal.")

(test ss-valid
  "Every case of *ss-valid* passes valid-stylesheet with T."
  (loop for css in *ss-valid*
    do (is (eq t (valid-stylesheet css)) "case: ~s" css)))

(test ss-refused
  "Every case of *ss-refused* signals a validation error whose text
carries the reason."
  (loop for (css . reason) in *ss-refused*
    do (let ((text (th-ss-error css)))
         (is (and (stringp text) (plusp (length text))
                  (or (zerop (length reason))
                      (search reason text :test #'char-equal)))
           "case: ~s -> ~s" css text))))

(test ss-multiline
  "A stylesheet runs over many lines — LF or CRLF — with a comment
spanning lines; a string never does (CSS strings are single-line),
and a comment that never closes is refused at its opener."
  (let ((nl (string #\Newline))
        (crlf (concatenate 'string (string #\Return) (string #\Newline))))
    (dolist (eol (list nl crlf))
      (let ((css (concatenate 'string
                  "/* the landing page" eol "   skin */" eol
                  "body[data-dui-view=\"page\"] {" eol
                  "  padding: 0;" eol
                  "  --lp-cream: #f6f1e7;" eol
                  "}" eol)))
        (is (eq t (valid-stylesheet css)))
        (is (string= css (stylesheet-text css)))))
    (let ((text (th-ss-error
                  (concatenate 'string "a { font-family: \"multi" nl
                    "line\" }"))))
      (is (and (stringp text) (search "string is not closed" text))))
    (let ((text (th-ss-error
                  (concatenate 'string "a { color: red; " nl
                    "  font-family: 'never closed }"))))
      (is (and (stringp text) (search "string is not closed" text))))))

(test ss-length-cap
  "65,536 characters pass and 65,537 are refused, the stylesheet and
the HTML field sharing one cap; the message names the limit."
  (let* ((head "a { color: red }")
         (at-cap (concatenate 'string head
                    (make-string (- +stylesheet-max-length+ (length head))
                      :initial-element #\Space))))
    (is (= +stylesheet-max-length+ (length at-cap)))
    (is (eq t (valid-stylesheet at-cap)))
    (is (eq +stylesheet-max-length+ +html-field-max-length+))
    (let ((text (th-ss-error (concatenate 'string at-cap " "))))
      (is (and (stringp text) (search "65,536" text))))))

(test ss-nesting-bound
  "@media nests to three deep and no further."
  (let ((deep (format nil "@media (min-width: 1px) { @media (min-width: 2px) { @media (min-width: 3px) { a { color: red } } } }"))
        (deeper (format nil "@media (min-width: 1px) { @media (min-width: 2px) { @media (min-width: 3px) { @media (min-width: 4px) { a { color: red } } } } } }")))
    (is (eq t (valid-stylesheet deep)))
    (is (search "nested too deeply" (th-ss-error deeper) :test #'char-equal))))

(test ss-error-position
  "The error names the line and column of the offending token, one
based, and the function that raised it."
  (let* ((nl (string #\Newline))
         (text (th-ss-error
                 (concatenate 'string "a {" nl "  color: red;" nl "  position: fixed;" nl "}"))))
    (is (and (stringp text)
          (string= "valid-stylesheet" (th-ss-function text))
          (search "line 3, column 3" text :test #'char-equal)
          (search "position is not in the allowed set" text)))
    (let ((text (th-ss-error "a { color: red } <script>")))
      (is (and (stringp text) (search "line 1, column 18" text))))))

(test ss-non-string
  "A value that is not a string is refused before any tokenizing."
  (dolist (value '(nil :null 42 (:a "b")))
    (let ((text (th-ss-error value)))
      (is (and (stringp text) (search "must be a string" text))))))

(test ss-controls-and-escapes
  "NUL, a C0 control, DEL, a backslash outside a string and a raw <
each end the tokenizing with its reason; ordinary whitespace —
space, tab, newline, return, form feed — is CSS whitespace."
  (dolist (char (list (code-char 0) (code-char 1) (code-char 11) (code-char 127)))
    (let ((text (th-ss-error (format nil "a { color: ~cred }" char))))
      (is (and (stringp text) (search "control character" text)))))
  ;; a backslash inside a string names the escape; outside one it is
  ;; simply a character outside the grammar
  (let ((text (th-ss-error "a { font-family: \"a\\b\" }")))
    (is (and (stringp text) (search "backslash" text :test #'char-equal))))
  (let ((text (th-ss-error "a\\:b { color: red }")))
    (is (and (stringp text) (search "is not allowed" text))))
  (let ((text (th-ss-error "a { color: red } <b>")))
    (is (and (stringp text) (search "the character < is not allowed" text))))
  (dolist (ws (list " " (string #\Tab) (string #\Newline) (string #\Return)
                (string (code-char 12))))
    (is (eq t (valid-stylesheet (format nil "a~a{~acolor~a:~ared~a}" ws ws ws ws ws)))
      "whitespace ~s" ws)))

(test ss-text
  "stylesheet-text is the read belt: the stored text of a valid
stylesheet, byte for byte; nil — never a signal — for a refused one,
a non-string and an over-cap string."
  (let ((css (format nil "/* kept as written */~a.dui-html .lp-hero { display: grid }" (string #\Newline))))
    (is (string= css (stylesheet-text css))))
  (is (string= "  a { color: red }  " (stylesheet-text "  a { color: red }  ")))
  (is (null (stylesheet-text "a { position: fixed }")))
  (is (null (stylesheet-text "a { color: red } <script>")))
  (is (null (stylesheet-text nil)))
  (is (null (stylesheet-text :null)))
  (is (null (stylesheet-text 42)))
  (is (null (stylesheet-text
              (concatenate 'string "a { color: red }"
                (make-string +stylesheet-max-length+ :initial-element #\Space))))))

(test ss-text-blank
  "A blank stylesheet is valid (a clear) and stylesheet-text returns
it as stored; sanitize-styling-value's own blank test is what keeps
a blank from being sent."
  (is (eq t (valid-stylesheet "   ")))
  (is (string= "   " (stylesheet-text "   "))))

(test ss-accepted-text-preserved
  "Nothing valid is rewritten: a stylesheet with comments, mixed case
and unusual whitespace comes back from stylesheet-text identical."
  (let ((css (concatenate 'string
                "/* nav */" (string #\Newline)
                "BODY[data-dui-guest=\"true\"] .LP-NAV" (string #\Tab)
                "{ COLOR : Navy ; }" (string #\Newline)
                "@Media (MAX-width:720px) { .lp-nav A { Color: RED !IMPORTANT } }")))
    (is (eq t (valid-stylesheet css)))
    (is (string= css (stylesheet-text css)))))

(defun th-ss-error (css)
  "The text of the validation error CSS raises, or :passed when none
  does (the caller asserts on the text)."
  (handler-case
      (progn (valid-stylesheet css) :passed)
    (validation-error (e) (format nil "~a" e))))

(defun th-ss-function (text)
  "The function a validation TEXT's Guru Meditation Number names — a
  report-ve message carries its function in that number's hash, not in
  its words — or nil when the text names none."
  (let ((at (search "[Guru Meditation Number " text :test #'char-equal)))
    (when at
      (let* ((rest (subseq text (+ at (length "[Guru Meditation Number "))))
             (end (position #\] rest)))
        (and end
          (gmn-fname (string-trim " " (subseq rest 0 end))))))))
