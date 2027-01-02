(in-package :data-ui)

;;
;; BEGIN Runtime stylesheet (the :styling "stylesheet" slot)
;;
;; One trusted stylesheet for the whole app, edited at runtime in
;; Admin → Styling (backlog item "HTML widget, stylesheet slot, and
;; CSS selectors"; the designer-facing contract is docs/styling.md).
;; The stored text is the author's text, byte for byte — nothing is
;; rewritten — and it reaches the browser only if the whole of it is
;; in the restricted grammar below: valid-stylesheet is the write
;; gate (a validation error, so a 400 at the REST edge, with line,
;; column and reason — never a partial application), and
;; stylesheet-text is the read belt (a row written around the gate —
;; REPL, SQL, a restored snapshot — that does not pass is omitted,
;; never served).
;;
;; The grammar is a restriction of CSS, validated as syntax — not
;; every browser's property semantics: qualified rules (a non-empty
;; selector list and a block of declarations), @media rules nesting
;; to a bound, a closed vocabulary of properties, functions, pseudo-
;; classes and at-rules, no escapes, no resource loads. It limits
;; what a stylesheet can do to the page; it is not a sandbox — a
;; trusted author can still hide the interface (docs/styling.md →
;; Recovery).
;;

(defparameter +stylesheet-max-length+ 65536
  ":private: Character cap on a stylesheet, the HTML field's cap.")

(defparameter +stylesheet-max-nesting+ 3
  ":private: How deep @media rules may nest.")

(defparameter *stylesheet-properties*
  '("align-content" "align-items" "align-self" "aspect-ratio"
    "background" "background-attachment" "background-clip"
    "background-color" "background-image" "background-origin"
    "background-position" "background-repeat" "background-size"
    "block-size" "border" "border-bottom" "border-bottom-color"
    "border-bottom-left-radius" "border-bottom-right-radius"
    "border-bottom-style" "border-bottom-width" "border-collapse"
    "border-color" "border-left" "border-left-color"
    "border-left-style" "border-left-width" "border-radius"
    "border-right" "border-right-color" "border-right-style"
    "border-right-width" "border-spacing" "border-style" "border-top"
    "border-top-color" "border-top-left-radius"
    "border-top-right-radius" "border-top-style" "border-top-width"
    "border-width" "box-shadow" "box-sizing" "caption-side"
    "color" "column-count" "column-gap" "column-rule" "column-width"
    "columns" "display" "empty-cells" "flex-basis" "flex-direction"
    "flex-flow" "flex-grow" "flex-shrink" "flex-wrap" "font"
    "font-family" "font-size" "font-size-adjust" "font-stretch"
    "font-style" "font-variant" "font-variant-caps"
    "font-variant-ligatures" "font-variant-numeric" "font-weight"
    "gap" "grid" "grid-area" "grid-auto-columns" "grid-auto-flow"
    "grid-auto-rows" "grid-column" "grid-column-end" "grid-column-gap"
    "grid-column-start" "grid-gap" "grid-row" "grid-row-end"
    "grid-row-gap" "grid-row-start" "grid-template" "grid-template-areas"
    "grid-template-columns" "grid-template-rows" "height"
    "hyphens" "image-orientation" "image-rendering" "inline-size"
    "justify-content" "justify-items" "justify-self" "letter-spacing"
    "line-break" "line-height" "list-style" "list-style-position"
    "list-style-type" "margin" "margin-bottom" "margin-left"
    "margin-right" "margin-top" "max-block-size" "max-height"
    "max-inline-size" "max-width" "min-block-size" "min-height"
    "min-inline-size" "min-width" "object-fit" "object-position"
    "order" "outline" "outline-color" "outline-offset" "outline-style"
    "outline-width" "overflow" "overflow-wrap" "overflow-x"
    "overflow-y" "padding" "padding-bottom" "padding-left"
    "padding-right" "padding-top" "place-content" "place-items"
    "place-self" "row-gap" "table-layout" "tab-size" "text-align"
    "text-align-last" "text-decoration" "text-decoration-color"
    "text-decoration-line" "text-decoration-style"
    "text-decoration-thickness" "text-emphasis" "text-emphasis-color"
    "text-emphasis-style" "text-indent" "text-overflow"
    "text-rendering" "text-shadow" "text-transform"
    "text-underline-offset" "text-underline-position" "vertical-align"
    "white-space" "widows" "width" "word-break" "word-spacing"
    "word-wrap" "--")
  ":private: The declaration properties a stylesheet may set: color
and backgrounds, typography, text, spacing, borders and outlines,
box dimensions, display with the flex and grid families, alignment,
lists, overflow and media fit. Nothing here moves or covers the
interface — position, the top / right / bottom / left offsets,
z-index, transform, opacity, visibility, pointer-events, cursor,
filter, animation, transition and content are refused by not being
here (docs/styling.md → What a stylesheet may not do). The marker
`--` stands for every --lp-* custom property.")

(defparameter *stylesheet-functions*
  '("var" "calc" "min" "max" "clamp" "rgb" "rgba" "hsl" "hsla"
    "linear-gradient" "radial-gradient" "repeat" "minmax" "fit-content")
  ":private: Every function a value may call, anywhere in it —
inside another function, inside a custom property, inside a var()
fallback. A positive list: url(, image-set(, element(, attr(,
expression(, cross-fade(, image(, paint( and anything a future
browser adds is refused by not being here, whatever its case.")

(defparameter *stylesheet-pseudo-classes*
  '("active" "any-link" "checked" "default" "defined" "disabled"
    "empty" "enabled" "first-child" "first-of-type" "focus"
    "focus-visible" "focus-within" "hover" "in-range" "indeterminate"
    "invalid" "last-child" "last-of-type" "link" "only-child"
    "only-of-type" "open" "out-of-range" "placeholder-shown"
    "read-only" "read-write" "required" "root" "target"
    "target-within" "valid" "visited")
  ":private: The simple state pseudo-classes a selector may use.
None is a pseudo-element: ::before and ::after make generated
content, which the grammar refuses.")

(defparameter *stylesheet-functional-pseudos*
  '("nth-child" "nth-last-child" "nth-of-type" "nth-last-of-type"
    "not" "is" "where" "lang")
  ":private: The functional pseudo-classes a selector may use — the
nth family, the logical :not / :is / :where, and :lang.")

(defparameter *stylesheet-media-idents*
  '("all" "and" "not" "only" "or" "aural" "screen" "print" "speech"
    "tv" "handheld" "projection" "braille" "embossed" "tty")
  ":private: The bare words a @media query may use outside its
parenthesized features.")

(defparameter +stylesheet-token-scanner+
  (re:create-scanner
    (concatenate 'string
      "/\\*(?:[^*]|\\*[^/])*\\*/"                 ; 1 comment
      "|([ \\t\\r\\n\\f]+)"                       ; 2 whitespace
      "|(\"[^\"\\n\\r]*\"|'[^'\\n\\r]*')"          ; 3 string
      "|(@[-_a-zA-Z][_a-zA-Z0-9-]*)"              ; 4 at-keyword
      "|(-?(?:--[_a-zA-Z0-9][_a-zA-Z0-9-]*|[_a-zA-Z][_a-zA-Z0-9-]*)\\()" ; 5 function
      "|(-?(?:--[_a-zA-Z0-9][_a-zA-Z0-9-]*|[_a-zA-Z][_a-zA-Z0-9-]*))"     ; 6 ident
      "|(#[-_a-zA-Z0-9]+)"                        ; 7 hash
      "|([-+]?(?:[0-9]*\\.[0-9]+|[0-9]+)(?:[eE][-+]?[0-9]+)?(?:%|[_a-zA-Z][_a-zA-Z0-9-]*)?)" ; 8 number
      "|([{}();:,])"                              ; 9 punctuation
      "|([.*+~>|^$=!&\\-\\[\\]/])")               ; 10 delimiter
    )
  ":private: One token of the grammar at the scan position: an
identifier, a function name with its (, an at-keyword, a hash, a
number with its unit or percent, a closed single-line string, a
closed comment, whitespace, punctuation and the few delimiters
selectors and values need. Everything else — <, a backslash, NUL, a
control, a bare quote — matches nothing and ends the tokenizing
with the reason.")

;; ---------------------------------------------------------------------------
;; Errors
;; ---------------------------------------------------------------------------

(defun stylesheet-line-col (source pos)
  ":private: The one-based line and column of POS in SOURCE."
  (let ((start (min pos (length source))))
    (values (1+ (count #\Newline source :end start))
      (- start (or (position #\Newline source :end start :from-end t)
                   -1)))))

(defun stylesheet-reject (source pos reason)
  ":private: Signal the validation error for REASON at POS of SOURCE,
naming the line and column."
  (multiple-value-bind (line col) (stylesheet-line-col source pos)
    (report-ve "valid-stylesheet"
      "Stylesheet error at line ~d, column ~d: ~a."
      ~line ~col ~reason)))

;; ---------------------------------------------------------------------------
;; Tokenizer
;; ---------------------------------------------------------------------------

(defparameter *stylesheet-token-kinds*
  '#(:whitespace :string :at-keyword :function :ident :hash :number
     :punct :delim)
  ":private: The token kind of each captured register of
+stylesheet-token-scanner+, whitespace register first.")

(defun stylesheet-token-kind (char)
  ":private: The token kind of a punctuation or bracket character
CHAR: the braces, parentheses, brackets, ; : and , each their own
kind, every other delimiter :delim."
  (case char
    (#\{ :lbrace) (#\} :rbrace) (#\( :lparen) (#\) :rparen)
    (#\[ :lbracket) (#\] :rbracket)
    (#\; :semicolon) (#\: :colon) (#\, :comma)
    (t :delim)))

(defun stylesheet-tokenize (source)
  ":private: SOURCE as a vector of tokens — (:kind k :text s :pos i),
a comment left out (u/**/rl( is two identifiers, never url(). Signals
the validation error, with line and column, on the first character
outside the grammar, an unterminated comment, an unterminated string,
or a backslash inside a string."
  (let ((tokens (make-array 64 :adjustable t :fill-pointer 0))
        (i 0)
        (n (length source)))
    (loop while (< i n)
      ;; a comment opener the scanner cannot match as a closed comment
      ;; would come back as two delimiters (/ and *); name the cause
      do (when (and (< (1+ i) n)
                    (char= (char source i) #\/)
                    (char= (char source (1+ i)) #\*))
           (unless (search "*/" source :start2 (+ i 2))
             (stylesheet-reject source i "the comment is not closed")))
         (let ((start nil) (end nil) (groups nil))
           (declare (ignorable start end groups))
           (multiple-value-setq (start end groups)
             (re:scan +stylesheet-token-scanner+ source :start i))
           (unless (and start (= start i))
             ;; nothing begins here: name the character
             (cond
               ((and (< (1+ i) n) (char= (char source i) #\/)
                     (char= (char source (1+ i)) #\*))
                 (stylesheet-reject source i "the comment is not closed"))
               ((find (char source i) "\"'")
                 (stylesheet-reject source i
                   "the string is not closed on its line"))
               ((or (< (char-code (char source i)) 32)
                    (= (char-code (char source i)) 127))
                 (stylesheet-reject source i
                   "a control character is not allowed"))
               ((not (graphic-char-p (char source i)))
                 (stylesheet-reject source i
                   (format nil "the character U+~4,'0X is not allowed"
                     (char-code (char source i)))))
               (t
                 (stylesheet-reject source i
                   (format nil "the character ~c is not allowed"
                     (char source i))))))
           ;; every reject above signals; a token begins at i
           (let ((register (position-if #'identity groups)))
             (when register
               (let* ((kind (if (<= 7 register 8)
                                (stylesheet-token-kind (char source i))
                                (svref *stylesheet-token-kinds* register)))
                      (text (subseq source i end)))
                 (when (and (eq kind :string) (find #\\ text))
                   (stylesheet-reject source i
                     "a backslash (an escape) is not allowed"))
                 (vector-push-extend
                   (list :kind kind :text text :pos i) tokens))))
           (setf i end)))
    tokens))

;; ---------------------------------------------------------------------------
;; Token helpers
;; ---------------------------------------------------------------------------

(defun stylesheet-trim-ws (tokens)
  ":private: TOKENS without the whitespace at either end, as a
vector."
  (let* ((n (length tokens))
         (start (or (position-if (lambda (tok)
                                   (not (eq (getf tok :kind) :whitespace)))
                                 tokens)
                    n)))
    (if (= start n)
      (make-array 0)
      (let ((end (or (position-if (lambda (tok)
                                    (not (eq (getf tok :kind) :whitespace)))
                                  tokens :from-end t :start start)
                     start)))
        (make-array (1+ (- end start))
          :initial-contents (subseq tokens start (1+ end)))))))

(defun stylesheet-token-label (token)
  ":private: TOKEN for a message: its text, quoted."
  (format nil "~s" (getf token :text)))

(defun stylesheet-not-allowed (token where)
  ":private: The message for TOKEN where it may not stand."
  (format nil "~a is not allowed ~a" (stylesheet-token-label token) where))

(defun stylesheet-custom-property-p (name)
  ":private: T when NAME — an identifier — is a designer's custom
property: --lp- followed by a name."
  (and (u:starts-with name "--lp-")
       (re:scan "^--lp-[-_a-zA-Z0-9]+$" name)))

(defun stylesheet-property-ok-p (name)
  ":private: T when property NAME is in the grammar: one of
*stylesheet-properties* — case-insensitively, as CSS property names
are (COLOR and color are one property) — or a --lp-* custom
property, whose name is case-sensitive in CSS and here."
  (or (member name *stylesheet-properties* :test #'string-equal)
      (stylesheet-custom-property-p name)))

;; ---------------------------------------------------------------------------
;; Values and declarations
;; ---------------------------------------------------------------------------

(defun stylesheet-validate-value (source body prop)
  ":private: BODY — a declaration's value tokens, trimmed, without a
terminal !important — against the grammar: identifiers, strings,
numbers with units, hashes, commas and whitespace; the operators +
- * /; and only the functions of *stylesheet-functions*, a var()
naming a --lp-* custom property. Signals through SOURCE at PROP."
  (when (zerop (length body))
    (stylesheet-reject source (getf prop :pos)
      (format nil "~a has no value" (getf prop :text))))
  (let ((depth 0))
    (loop for tok across body
      for k = (getf tok :kind)
      do (case k
           (:function
             (let ((name (string-downcase
                           (string-right-trim "(" (getf tok :text)))))
               (unless (member name *stylesheet-functions* :test #'string=)
                 (stylesheet-reject source (getf tok :pos)
                   (format nil "the function ~(~a~)( is not allowed"
                     name)))
               (when (string= name "var")
                 (let ((j (1+ (position tok body :test #'eq))))
                   (loop while (and (< j (length body))
                                    (eq (getf (aref body j) :kind)
                                        :whitespace))
                     do (incf j))
                   (unless (and (< j (length body))
                                (eq (getf (aref body j) :kind) :ident)
                                (stylesheet-custom-property-p
                                  (getf (aref body j) :text)))
                     (stylesheet-reject source (getf tok :pos)
                       "var() must name a --lp- custom property")))))
             (incf depth))
           ((:ident :string :number :hash :comma :whitespace) nil)
           (:rparen
             (decf depth)
             (when (minusp depth)
               (stylesheet-reject source (getf tok :pos)
                 "a value has a ) with no (")))
           (:delim
             (unless (find (getf tok :text) '("+" "-" "*" "/")
                           :test #'string=)
               (stylesheet-reject source (getf tok :pos)
                 (stylesheet-not-allowed tok "in a value"))))
           (t
             (stylesheet-reject source (getf tok :pos)
               (stylesheet-not-allowed tok "in a value")))))
    (unless (zerop depth)
      (stylesheet-reject source (getf prop :pos)
        "a value has a ( with no )"))))

(defun stylesheet-strip-important (body)
  ":private: BODY — a declaration's trimmed value tokens — without a
terminal !important (whitespace allowed between the two), as a
second value T when one was there."
  (let* ((count (length body))
         (bang (- count 2)))
    (if (and (>= count 2)
             (eq (getf (aref body (1- count)) :kind) :ident)
             (string-equal (getf (aref body (1- count)) :text) "important"))
      (progn
        (loop while (and (>= bang 0)
                         (eq (getf (aref body bang) :kind) :whitespace))
          do (decf bang))
        (if (and (>= bang 0)
                 (eq (getf (aref body bang) :kind) :delim)
                 (string= (getf (aref body bang) :text) "!"))
          (values (stylesheet-trim-ws (subseq body 0 bang)) t)
          (values body nil)))
      (values body nil))))

;; ---------------------------------------------------------------------------
;; Selectors
;; ---------------------------------------------------------------------------

(defun stylesheet-validate-nth (source arg)
  ":private: The argument of an nth pseudo-class: identifiers, numbers,
whitespace and the + and - of an+b."
  (loop for tok across arg
    for k = (getf tok :kind)
    unless (member k '(:ident :number :whitespace))
    unless (and (eq k :delim)
                (find (getf tok :text) '("+" "-") :test #'string=))
    do (stylesheet-reject source (getf tok :pos)
         (stylesheet-not-allowed tok "in an nth selector"))))

(defun stylesheet-validate-attribute (source arg)
  ":private: The content between the brackets of an attribute selector:
a name, then optionally an operator (= ~= ^= $= *= |=) and a value,
then optionally the flag i or s."
  (when (zerop (length arg))
    (stylesheet-reject source 0 "an attribute selector is empty"))
  (unless (eq (getf (aref arg 0) :kind) :ident)
    (stylesheet-reject source (getf (aref arg 0) :pos)
      "an attribute selector must open with an attribute name"))
  (loop for tok across arg
    for k = (getf tok :kind)
    do (case k
         ((:ident :whitespace) nil)
         (:string nil)
         (:delim
           (unless (find (getf tok :text) '("=" "|" "^" "$" "*" "~")
                         :test #'string=)
             (stylesheet-reject source (getf tok :pos)
               (stylesheet-not-allowed tok "in an attribute selector"))))
         (t
           (stylesheet-reject source (getf tok :pos)
             (stylesheet-not-allowed tok "in an attribute selector"))))))

(defun stylesheet-block-end (body from open close)
  ":private: The index in BODY of the CLOSE token that pairs with the
OPEN token at FROM (:function pairs with :rparen, :lbracket with
:rbracket), or nil when they do not close before BODY ends."
  (let ((depth 1) (j (1+ from)))
    (loop while (< j (length body))
      do (case (getf (aref body j) :kind)
           ((:function :lbracket)
             (when (eq (getf (aref body j) :kind) open) (incf depth)))
           ((:rparen :rbracket)
             (when (eq (getf (aref body j) :kind) close) (decf depth))))
      do (incf j)
      until (zerop depth))
    (and (zerop depth) (1- j))))

(defun stylesheet-validate-functional-pseudo (source body i m name)
  ":private: The functional pseudo-class NAME whose function token is
BODY's I+1: allowed by *stylesheet-functional-pseudos*, and its
argument — to the matching ) — fit for it (:lang one tag, the nth
family an an+b, :not / :is / :where a selector list). Returns the
index of that ), or signals through SOURCE."
  (let ((open (1+ i))
        (close (stylesheet-block-end body (1+ i) :function :rparen)))
    (unless (and close (<= close m))
      (stylesheet-reject source (getf (aref body open) :pos)
        (format nil "~(~a~)( is not closed" name)))
    (let ((arg (stylesheet-trim-ws (subseq body (+ open 1) close))))
      (cond
        ((string= name "lang")
          (unless (and (= 1 (length arg))
                       (eq (getf (aref arg 0) :kind) :ident))
            (stylesheet-reject source (getf (aref body open) :pos)
              "lang() takes one language tag")))
        ((u:starts-with name "nth")
          (stylesheet-validate-nth source arg))
        (t (stylesheet-validate-selector source arg))))
    close))

(defun stylesheet-validate-pseudo (source body i m)
  ":private: The pseudo-class at BODY's I — a :colon — and its name:
a simple one of *stylesheet-pseudo-classes*, or a functional one
(stylesheet-validate-functional-pseudo). Returns the index of its
last token, or signals through SOURCE."
  (let ((next (and (< (1+ i) m) (aref body (1+ i)))))
    (unless next
      (stylesheet-reject source (getf (aref body i) :pos)
        "a selector ends with ':'"))
    (let ((nk (getf next :kind)))
      (cond
        ((eq nk :ident)
          (unless (member (string-downcase (getf next :text))
                          *stylesheet-pseudo-classes* :test #'string=)
            (stylesheet-reject source (getf next :pos)
              (format nil "the pseudo-class ~(~a~) is not in the allowed set"
                (getf next :text))))
          (1+ i))
        ((eq nk :function)
          (let ((name (string-downcase (string-right-trim "("
                                         (getf next :text)))))
            (unless (member name *stylesheet-functional-pseudos*
                            :test #'string=)
              (stylesheet-reject source (getf next :pos)
                (format nil "the pseudo-class ~(~a~)( is not in the allowed set"
                  name)))
            (stylesheet-validate-functional-pseudo source body i m name)))
        (t
          (stylesheet-reject source (getf next :pos)
            "expected a pseudo-class after ':'"))))))

(defun stylesheet-validate-bracket (source body i m)
  ":private: The attribute selector at BODY's I — a :lbracket —
closed before BODY ends and fit (stylesheet-validate-attribute).
Returns the index of its ], or signals through SOURCE."
  (let ((close (stylesheet-block-end body i :lbracket :rbracket)))
    (unless (and close (<= close m))
      (stylesheet-reject source (getf (aref body i) :pos)
        "an attribute selector is not closed"))
    (stylesheet-validate-attribute source
      (stylesheet-trim-ws (subseq body (1+ i) close)))
    close))

(defun stylesheet-validate-selector (source toks)
  ":private: TOKS — one rule's prelude, the tokens before its { — as a
selector list in the grammar: compound selectors of a type selector
or *, classes, ids, attribute selectors and the pseudo-classes of
the two allowlists, joined by descendant space or the combinators
> + ~, the list by commas. Signals through SOURCE at the first token
outside it."
  (let ((body (stylesheet-trim-ws toks)))
    (when (zerop (length body))
      (stylesheet-reject source
        (if (plusp (length toks)) (getf (aref toks 0) :pos) 0)
        "a rule's selector list is empty"))
    (let ((m (length body)) (i 0) (state :start) (ready nil))
      (macrolet ((need-ready ()
                   `(unless ready
                      (stylesheet-reject source (getf (aref body i) :pos)
                        "a selector has a , or combinator with nothing before it")))
                 (two-types ()
                   `(unless (eq state :start)
                      (stylesheet-reject source (getf (aref body i) :pos)
                        "two type selectors in one compound selector"))))
        (loop while (< i m)
          do (let ((tok (aref body i)))
               (case (getf tok :kind)
                 (:whitespace (setf state :start))
                 (:ident (two-types) (setf state :compound ready t))
                 (:hash (setf state :compound ready t))
                 (:colon
                   (setf i (stylesheet-validate-pseudo source body i m))
                   (setf state :compound ready t))
                 (:lbracket
                   (setf i (stylesheet-validate-bracket source body i m))
                   (setf state :compound ready t))
                 (:comma (need-ready) (setf state :start ready nil))
                 (:delim
                   (let ((text (getf tok :text)))
                     (cond
                       ((string= text "*")
                         (two-types) (setf state :compound ready t))
                       ((string= text ".")
                         (unless (and (< (1+ i) m)
                                      (eq (getf (aref body (1+ i)) :kind)
                                          :ident))
                           (stylesheet-reject source (getf tok :pos)
                             "expected a class name after '.'"))
                         (incf i)
                         (setf state :compound ready t))
                       ((find text '(">" "+" "~") :test #'string=)
                         (need-ready) (setf state :start ready nil))
                       (t
                         (stylesheet-reject source (getf tok :pos)
                           (stylesheet-not-allowed tok "in a selector"))))))
                 (t
                   (stylesheet-reject source (getf tok :pos)
                     (stylesheet-not-allowed tok "in a selector"))))
               (incf i)))
        (unless ready
          (stylesheet-reject source (getf (aref body (1- m)) :pos)
            "a selector ends with a combinator"))))))

(defun stylesheet-validate-media-query (source toks at)
  ":private: TOKS — the tokens between @media and its { — as a
comma-separated list of queries: media types and the keywords of
*stylesheet-media-idents* in the open, features inside balanced
parentheses (name: value, a number, a ratio's /). AT is the @media
token, where an empty query is reported."
  (let ((body (stylesheet-trim-ws toks)) (depth 0))
    (when (zerop (length body))
      (stylesheet-reject source (getf at :pos) "@media has no query"))
    (loop for tok across body
      for k = (getf tok :kind)
      do (case k
           (:lparen (incf depth))
           (:rparen
             (decf depth)
             (when (minusp depth)
               (stylesheet-reject source (getf tok :pos)
                 "a media query has a ) with no (")))
           (:whitespace nil)
           (:comma
             (unless (zerop depth)
               (stylesheet-reject source (getf tok :pos)
                 (stylesheet-not-allowed tok "inside a media feature"))))
           (:ident
             (when (and (zerop depth)
                        (not (member (string-downcase (getf tok :text))
                                     *stylesheet-media-idents*
                                     :test #'string=)))
               (stylesheet-reject source (getf tok :pos)
                 (format nil "~a is not a media type or keyword"
                   (stylesheet-token-label tok)))))
           ((:number :colon)
             (when (zerop depth)
               (stylesheet-reject source (getf tok :pos)
                 (format nil "a media feature needs its ~(~a~) in parentheses"
                   (getf tok :text)))))
           (:delim
             (unless (and (plusp depth) (string= (getf tok :text) "/"))
               (stylesheet-reject source (getf tok :pos)
                 (stylesheet-not-allowed tok "in a media query"))))
           (t
             (stylesheet-reject source (getf tok :pos)
               (stylesheet-not-allowed tok "in a media query"))))
      finally (unless (zerop depth)
                (stylesheet-reject source (getf (aref body (1- (length body))) :pos)
                  "a media query has a ( with no )")))))

;; ---------------------------------------------------------------------------
;; Parser
;; ---------------------------------------------------------------------------

(defun stylesheet-parse (source)
  ":private: T when the token stream of SOURCE is a stylesheet in
the grammar; otherwise signals the validation error. One
recursive-descent pass over stylesheet-tokenize's vector, POS the
single cursor."
  (let* ((tokens (stylesheet-tokenize source))
         (n (length tokens))
         (pos 0))
    (labels ((peek () (and (< pos n) (aref tokens pos)))
             (kind () (getf (peek) :kind))
             (advance () (incf pos))
             (skip-ws ()
               (loop while (eq (kind) :whitespace) do (advance)))
             (reject (token reason)
               (stylesheet-reject source
                 (if token (getf token :pos) (length source)) reason))
             (parse-declaration ()
               (let ((prop (peek)))
                 (unless (eq (getf prop :kind) :ident)
                   (reject prop "expected a property name"))
                 (unless (stylesheet-property-ok-p (getf prop :text))
                   (reject prop (format nil "the property ~(~a~) is not in the allowed set"
                             (getf prop :text))))
                 (advance)
                 (skip-ws)
                 (unless (eq (kind) :colon)
                   (reject (peek) "expected ':' after the property name"))
                 (advance)
                 (let ((start pos) (depth 0))
                   (loop
                     (let ((k (kind)))
                       (cond
                         ((null k)
                           (reject nil "a declaration is missing its ';' or the block's closing }"))
                         ((and (zerop depth) (member k '(:semicolon :rbrace)))
                           (return))
                         ((member k '(:lbrace :rbrace :colon :at-keyword :lparen :semicolon))
                           (reject (peek) (stylesheet-not-allowed (peek) "in a value")))
                         ((eq k :function) (incf depth) (advance))
                         ((eq k :rparen)
                           (decf depth)
                           (when (minusp depth)
                             (reject (peek) "a value has a ) with no ("))
                           (advance))
                         (t (advance)))))
                   (multiple-value-bind (body important)
                       (stylesheet-strip-important
                         (stylesheet-trim-ws (subseq tokens start pos)))
                     (declare (ignore important))
                     (stylesheet-validate-value source body prop))
                   (when (eq (kind) :semicolon) (advance)))))
             (parse-declarations ()
               (let ((count 0))
                 (loop
                   (skip-ws)
                   (cond
                     ((>= pos n)
                       (reject nil "a rule block is missing its closing }"))
                     ((eq (kind) :rbrace) (advance) (return count))
                     (t (parse-declaration) (incf count))))))
             (parse-qualified-rule ()
               (let ((start pos))
                 (loop
                   (cond
                     ((>= pos n) (reject nil "a rule's selector is missing its {"))
                     ((eq (kind) :lbrace) (return))
                     ((member (kind) '(:rbrace :semicolon))
                       (reject (peek) (stylesheet-not-allowed (peek) "in a selector")))
                     (t (advance))))
                 (stylesheet-validate-selector source (subseq tokens start pos))
                 (advance)
                 (unless (plusp (parse-declarations))
                   (reject (aref tokens start) "a rule block is empty"))))
             (parse-at-rule (depth)
               (let ((at (peek)))
                 (unless (string-equal (subseq (getf at :text) 1) "media")
                   (reject at (format nil "the at-rule ~(~a~) is not allowed"
                             (getf at :text))))
                 (advance)
                 (let ((start pos))
                   (loop
                     (cond
                       ((>= pos n) (reject nil "@media is missing its block"))
                       ((eq (kind) :lbrace) (return))
                       ((member (kind) '(:rbrace :semicolon))
                         (reject (peek) (stylesheet-not-allowed (peek) "in a media query")))
                       (t (advance))))
                   (stylesheet-validate-media-query source
                     (subseq tokens start pos) at)
                   (advance)
                   ;; DEPTH counts the @media rules this one sits
                   ;; inside: the fourth is one too many
                   (when (>= depth +stylesheet-max-nesting+)
                     (reject at "@media is nested too deeply"))
                   (unless (plusp (parse-rules (1+ depth)))
                     (reject at "a @media block is empty")))))
             (parse-rules (depth)
               (let ((count 0))
                 (loop
                   (skip-ws)
                   (cond
                     ((>= pos n)
                       (reject nil "a @media block is missing its closing }"))
                     ((eq (kind) :rbrace) (advance) (return count))
                     ((eq (kind) :at-keyword) (parse-at-rule depth) (incf count))
                     ((eq (kind) :lbrace)
                       (reject (peek) "a stylesheet has a { with no selector"))
                     (t (parse-qualified-rule) (incf count)))))))
      (loop
        (skip-ws)
        (when (>= pos n) (return t))
        (cond
          ((eq (kind) :at-keyword) (parse-at-rule 0))
          ((eq (kind) :lbrace) (reject (peek) "a stylesheet has a { with no selector"))
          (t (parse-qualified-rule)))))))

;; ---------------------------------------------------------------------------
;; Gate and belt
;; ---------------------------------------------------------------------------

(defun valid-stylesheet (text)
  ":public: T when TEXT — the value of the :styling \"stylesheet\"
slot — is a whole stylesheet in the restricted grammar, blank
included (a blank clears the slot). Signals report-ve, a validation
error, otherwise: a non-string, more than
+stylesheet-max-length+ characters, or a token, selector, at-rule,
declaration, property, function or value outside the grammar — with
line, column and reason. Nothing is rewritten: accepted text is
stored as written."
  (cond
    ((not (stringp text))
      (report-ve "valid-stylesheet"
        "The stylesheet must be a string." text))
    ((> (length text) +stylesheet-max-length+)
      (report-ve "valid-stylesheet"
        "The stylesheet is over the ~:d-character limit."
        ~+stylesheet-max-length+))
    (t (stylesheet-parse text))))

(defun stylesheet-text (text)
  ":public: The stored stylesheet TEXT when it is a string the whole
of which passes valid-stylesheet, else nil — never signals. The
reader's belt (styling-slot, info-settings): a row written around
the gate that does not pass is omitted, not served."
  (and (stringp text)
       (<= (length text) +stylesheet-max-length+)
       (handler-case
           (valid-stylesheet text)
         (validation-error (e)
           (pl:perror :in "stylesheet-text"
             :status "omitting invalid stored stylesheet"
             :reason (format nil "~a" e))
           nil))
       text))

;;
;; END Runtime stylesheet
;;
