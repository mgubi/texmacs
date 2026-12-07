
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; MODULE      : doc-navigate.scm
;; DESCRIPTION : the navigation panel of documents (#820)
;; COPYRIGHT   : (C) 2026  Massimiliano Gubinelli
;;
;; This software falls under the GNU general public license version 3 or later.
;; It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
;; in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; The items of a document, in lists which a side tool shows (View >
;; Navigation panel): the sections, the numbered equations, the theorems
;; and the other numbered environments, the figures and tables, the labels.
;; A click goes to the item, and records the jump in the history of the
;; cursor (Browse back and forward); the item of the cursor is in bold.
;;
;; An entry is a vector #(kind level tag number title tree refs):
;;   kind    section, equation, environment, figure, label or broken (a
;;           reference to a label which is not in the document)
;;   level   the depth of a section (0 for the topmost of the document),
;;           0 for the others
;;   tag     the tag of the item (section, lemma, big-figure, label...)
;;   number  its number, a string, or #f; it comes from the last
;;           typesetting (nothing is typeset again): a section, a figure
;;           or a table has the number of its entry in the table of
;;           contents or the list of figures or tables, the other items
;;           the number of a label which the user put in them (for a
;;           label, the number which its references show)
;;   title   one line of text (the title, the caption, the formula, the
;;           first words of a theorem, the name of a label)
;;   tree    the tree of the item (it follows the edits until the lists
;;           are made again)
;;   refs    for a label, the number of references to it; #f otherwise
;;
;; The lists are made when the panel is first shown for a buffer, then again
;; at idle time after the buffer changes; the panel only reads them (and
;; only the list it shows), so that the menus, which are expanded after
;; every change and cursor move, stay fast. They are kept with the tree of
;; the buffer, and forgotten when the buffer is closed.

(texmacs-module (text doc-navigate)
  (:use (text text-structure)
        (text text-drd)
        (utils library cursor)
        (utils edit variants)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Entries
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (entry-new kind level tag number title tree refs)
  (vector kind level tag number title tree refs))

(tm-define (doc-entry-kind e) (vector-ref e 0))
(tm-define (doc-entry-level e) (vector-ref e 1))
(tm-define (doc-entry-tag e) (vector-ref e 2))
(tm-define (doc-entry-number e) (vector-ref e 3))
(tm-define (doc-entry-tree e) (vector-ref e 5))
(tm-define (doc-entry-refs e) (vector-ref e 6))
(define (entry-set-number! e n) (vector-set! e 3 n))
(define (entry-set-level! e n) (vector-set! e 1 n))

(tm-define (doc-entry-title e)
  (:synopsis "The text of the item of the entry @e, on one line")
  ;; made when it is first asked for (only the lines shown in the panel
  ;; need it), from the tree of the item
  (or (vector-ref e 4)
      (with s (entry-title e)
        (vector-set! e 4 s)
        s)))

(tm-define (doc-entry-path e)
  (:synopsis "The path of the item of the entry @e, #f if it was removed")
  (with t (doc-entry-tree e)
    (and (tree? t) (tree->path t))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Text of the items
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define title-max 60)

(define (cork-cut s n)
  ;; the index in the Cork string @s after its first @n characters (a
  ;; symbol <...>, such as <alpha> or <#4E2D>, is one character), or #f if
  ;; @s has no more than @n characters
  (let ((len (string-length s)))
    (let loop ((i 0) (k 0))
      (cond ((>= i len) #f)
            ((>= k n) i)
            ((char=? (string-ref s i) #\<)
             (with j (string-index s #\> i)
               (loop (if j (+ j 1) len) (+ k 1))))
            (else (loop (+ i 1) (+ k 1)))))))

(define (shorten s)
  (with i (cork-cut s (- title-max 3))
    (if (and i (cork-cut s title-max))
        (string-append (substring s 0 i) "...")
        s)))

(define (title-markup x)
  ;; the markup @x (an stree) as it is shown in a title: without labels,
  ;; footnotes and the numbers of equations (which the export would count
  ;; again outside of the document)
  (cond ((not (pair? x)) x)
        ((in? (car x) '(label eq-number nonumber footnote footnote-anchor))
         "")
        ((in? (car x) '(equation eqnarray align alignat flalign gather
                        multline))
         (cons (symbol-append (car x) '*) (map title-markup (cdr x))))
        (else (cons (car x) (map title-markup (cdr x))))))

(define (plain-text x)
  ;; the text of @x when it is only strings (which is most often the case,
  ;; and much faster than the export to text), or #f
  ;; (a string with a symbol such as <alpha> goes through the export)
  (cond ((string? x)
         (and (not (string-index x #\newline)) (not (string-index x #\<))
              x))
        ((and (pair? x) (== (car x) 'concat))
         (let loop ((l (cdr x)) (acc '()))
           (cond ((null? l) (apply string-append (reverse acc)))
                 ((plain-text (car l)) => (lambda (s) (loop (cdr l) (cons s acc))))
                 (else #f))))
        ((and (pair? x) (== (car x) 'document) (= (length x) 2))
         (plain-text (cadr x)))
        (else #f)))

(define (title-trim s)
  ;; the spaces at the ends of a plain text, as texmacs->title-string
  (let* ((n (string-length s))
         (i (let loop ((i 0))
              (if (and (< i n) (char=? (string-ref s i) #\space))
                  (loop (+ i 1)) i)))
         (j (let loop ((j n))
              (if (and (> j i) (char=? (string-ref s (- j 1)) #\space))
                  (loop (- j 1)) j))))
    (substring s i j)))

(define (item-text x)
  ;; one line of text for the markup @x (an stree)
  (catch #t
    (lambda ()
      (with y (title-markup x)
        (shorten (or (and-with s (plain-text y) (title-trim s))
                     (texmacs->title-string y)))))
    (lambda args "")))

(define (number-string t)
  ;; the number in a reference (tuple number page), as text
  (and (tree? t) (tree-is? t 'tuple) (> (tree-arity t) 0)
       (with s (item-text (tree->stree (tree-ref t 0)))
         (and (!= s "") s))))

(define (label-number name)
  (number-string (get-reference name)))

(define prune-tags
  ;; the markup which is not shown in a title (pictures may be large)
  '(raw-data image graphics label footnote footnote-anchor float))

(define (pruned-stree t budget)
  ;; the stree of the tree @t without the markup of prune-tags, and with
  ;; about @budget characters of text: the rest is left out
  (let ((left budget))
    (define (conv t)
      (cond ((<= left 0) "")
            ((tree-atomic? t)
             (let* ((s (tree->string t))
                    (n (string-length s))
                    (k (min n left)))
               (set! left (- left n))
               (if (= k n) s (substring s 0 k))))
            ((tree-in? t prune-tags) "")
            (else (cons (tree-label t)
                        (map conv (tree-children t))))))
    (conv t)))

(define title-budget 400)

(define (entry-title e)
  (let ((t (doc-entry-tree e))
        (kind (doc-entry-kind e)))
    (cond ((not (and (tree? t) (tree->path t))) "")
          ((tree-atomic? t) "")
          ((== kind 'section)
           (if (and (section-level (tree-label t)) (> (tree-arity t) 0))
               (item-text (pruned-stree (tree-ref t 0) title-budget))
               (shorten (tm/section-get-title-string t #f))))
          ((== (doc-entry-tag e) 'row)
           (item-text (pruned-stree t title-budget)))
          ((> (tree-arity t) 0)
           (item-text (pruned-stree (tree-ref t :last) title-budget)))
          (else ""))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The kinds of items
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (starred? tag) (symbol-ends? tag '*))
(define (unstarred tag) (if (starred? tag) (symbol-drop-right tag 1) tag))

(define (section-level tag)
  ;; (an appendix is at the level of a chapter in a book, see section-entries)
  (with base (unstarred tag)
    (cond ((== base 'part) 0)
          ((in? base '(chapter appendix)) 1)
          ((== base 'section) 2)
          ((== base 'subsection) 3)
          ((== base 'subsubsection) 4)
          ((== base 'paragraph) 5)
          ((== base 'subparagraph) 6)
          (else #f))))

;; equations with one number, and those with a number per row
(define single-equation-tags '(equation multline))
(define row-equation-tags
  '(eqnarray align alignat flalign gather
    eqnarray* align* alignat* flalign* gather*))

;; the markup whose content is not text of the document: the definitions
;; of macros (in the preamble), and pictures, which may be large
(define skip-tags
  '(assign macro xmacro hide-preamble show-preamble
    raw-data image graphics))

(define new-environment-tags '(new-theorem new-remark new-exercise))

(define (document-new-tags body)
  ;; the environments (new-theorem, new-remark, new-exercise) and the
  ;; figures (new-figure) defined in the preamble of the document @body (a
  ;; tree): its first paragraphs, also inside hide-preamble
  (let ((envs '()) (figs '()))
    (define (scan x)
      (when (pair? x)
        (cond ((and (in? (car x) new-environment-tags) (pair? (cdr x))
                    (string? (cadr x)))
               (set! envs (cons (string->symbol (cadr x)) envs)))
              ((and (== (car x) 'new-figure) (pair? (cdr x))
                    (string? (cadr x)))
               (with name (cadr x)
                 (set! figs (cons* (string->symbol (string-append "big-" name))
                                   (string->symbol (string-append "small-" name))
                                   figs))))
              ((in? (car x) '(document hide-preamble show-preamble))
               (for-each scan (cdr x))))))
    (when (tree-is? body 'document)
      (for (i (.. 0 (min 20 (tree-arity body))))
        (with t (tree-ref body i)
          (when (tree-in? t (append '(hide-preamble show-preamble new-figure)
                                    new-environment-tags))
            (scan (tree->stree t))))))
    (cons envs figs)))

(define (environment-tags extra)
  (numbered-unnumbered-append (append (enunciation-tag-list) extra)))

(define (figure-tags extra)
  (numbered-unnumbered-append (append (figure-tag-list) extra)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Walking the document
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; The walk goes over the trees of the buffer once (the strings are not
;; converted). A label is given to the innermost item around it, which
;; takes its number, unless something else which is numbered (an item, an
;; item of an enumeration, a footnote) came before the label inside it:
;; the label then has the number of that one, and labels nothing of the
;; lists.

(define walk-items '())      ; the items found, reversed
(define walk-labels '())     ; the labels found, reversed: (name target tree)
                             ; with target #f when the label is not that of
                             ; the item around it
(define walk-refs #f)        ; name -> number of references
(define walk-ref-trees '())  ; the references, reversed: (name . tree)
(define walk-kinds #f)       ; tag -> what the walk does with it
(define walk-tainted #f)     ; the items in which a numbered item came

(define (make-walk-kinds new-tags)
  (with h (make-ahash-table)
    (for (tag (reference-tag-list)) (ahash-set! h tag 'reference))
    (for (tag (citation-tag-list)) (ahash-set! h tag 'citation))
    (ahash-set! h 'hlink 'hlink)
    (for (tag single-equation-tags) (ahash-set! h tag 'equation))
    (for (tag row-equation-tags) (ahash-set! h tag 'rows))
    (for (tag (environment-tags (car new-tags)))
      (ahash-set! h tag 'environment))
    (for (tag (figure-tags (cdr new-tags))) (ahash-set! h tag 'figure))
    (for (tag (numbered-unnumbered-append (section-tag-list)))
      (ahash-set! h tag 'section))
    (for (tag skip-tags) (ahash-set! h tag 'skip))
    (for (tag numbering-tags) (ahash-set! h tag 'numbering))
    (ahash-set! h 'label 'label)
    h))

;; numbered markup which is not an item of the lists: a label after it has
;; its number
(define numbering-tags '(item item* footnote))

(define (taint! stack)
  (for (x stack)
    (when (vector? x) (ahash-set! walk-tainted x #t))))

(define (atom-arg t i)
  (and (< i (tree-arity t)) (tree-atomic? (tree-ref t i))
       (tree->string (tree-ref t i))))

(define (count-ref! name)
  (ahash-set! walk-refs name (+ 1 (or (ahash-ref walk-refs name) 0))))

(define (has-tag? t tag)
  (and (not (tree-atomic? t))
       (or (tree-is? t tag)
           (list-or (map (lambda (u) (has-tag? u tag)) (tree-children t))))))

(define (open-item! kind tag t stack numbered?)
  ;; an item, and the items around it in which a numbered one now came
  (with e (entry-new kind 0 tag #f #f t #f)
    (set! walk-items (cons e walk-items))
    (when numbered? (taint! stack))
    e))

(define (walk-children t stack)
  (with n (tree-arity t)
    (do ((i 0 (+ i 1))) ((= i n))
      (walk (tree-ref t i) stack))))

(define (walk-rows t stack numbered?)
  ;; the rows of a multi-line equation: each is an item when it is numbered
  (cond ((tree-atomic? t) (noop))
        ((tree-is? t 'row)
         (if (or (and numbered? (not (has-tag? t 'nonumber)))
                 (has-tag? t 'eq-number))
             (with e (open-item! 'equation 'row t stack #t)
               (walk-children t (cons e stack)))
             (walk-children t stack)))
        (else
          (with n (tree-arity t)
            (do ((i 0 (+ i 1))) ((= i n))
              (walk-rows (tree-ref t i) stack numbered?))))))

(define (walk t stack)
  ;; @t a tree of the buffer, @stack the open items (entries, or
  ;; (section tag) for a section, whose number comes from elsewhere)
  (when (not (tree-atomic? t))
    (let* ((tag (tree-label t))
           (kind (ahash-ref walk-kinds tag)))
      (cond ((not kind) (walk-children t stack))
            ((== kind 'skip) (noop))
            ((== kind 'label)
             (and-with name (atom-arg t 0)
               (let* ((target (and (pair? stack) (car stack)))
                      (own? (not (and (vector? target)
                                      (ahash-ref walk-tainted target)))))
                 (set! walk-labels
                       (cons (list name (and own? target) t) walk-labels))
                 (when (and own? (vector? target)
                            (not (doc-entry-number target))
                            (not (starred? (doc-entry-tag target))))
                   (entry-set-number! target (label-number name))))))
            ((== kind 'numbering)
             (taint! stack)
             ;; (a label in a footnote is that of the footnote)
             (walk-children t (cons 'numbering stack)))
            ((== kind 'reference)
             (for (i (.. 0 (tree-arity t)))
               (and-with name (atom-arg t i)
                 (count-ref! name)
                 (set! walk-ref-trees (cons (cons name t) walk-ref-trees)))))
            ((== kind 'citation)
             ;; (a citation refers to the label bib-key of the bibliography;
             ;; it is not checked, the bibliography may not be made yet)
             (for (i (.. 0 (if (tree-is? t 'cite-detail)
                               (min 1 (tree-arity t))
                               (tree-arity t))))
               (and-with key (atom-arg t i)
                 (count-ref! (string-append "bib-" key)))))
            ((== kind 'hlink)
             (and-with u (atom-arg t 1)
               (when (string-starts? u "#")
                 (count-ref! (string-drop u 1))))
             (walk-children t stack))
            ((== kind 'rows)
             (walk-rows t stack (not (starred? tag))))
            ((== kind 'section)
             (walk-children t (cons (list 'section tag) stack)))
            (else
             (with e (open-item! kind tag t stack (not (starred? tag)))
               (walk-children t (cons e stack))))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The numbers of the sections, the figures and the tables
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; A section, a figure and a table write an entry into the table of
;; contents or the list of figures or tables (the auxiliary data of the
;; last typesetting), which holds its number as the document shows it: in
;; the table of contents before the space which separates it from the
;; title ("2", "Appendix B"), in the lists of figures as the binding of
;; the caption. The entries are in the order in which they were written:
;; a section when its title is typeset, a figure when its caption is,
;; after the figures inside it. They are paired with the items in that
;; order: one by one when there are as many entries as items, else each
;; item with the next entry whose text holds the text of its title or
;; caption; when none of the next few does, the entry whose label (auto-n)
;; is inside the item, found by label->path (which walks the document: a
;; few times at most per list), or else the next entry.

(define flat-skip
  ;; the tags whose arguments are not the text of a title: labels,
  ;; references and citations (which the entries hold expanded),
  ;; footnotes, and the dots and the page of an entry of the table of
  ;; contents
  (append '(label pageref reference eqref hidden-binding quote
            footnote footnote-anchor float raw-data image graphics
            space hspace vspace vspace* htab datoms macro arg no-break)
          (citation-tag-list)))

(define (flat-text x)
  ;; the strings of the stree @x which are text, as they follow each other
  (cond ((string? x) x)
        ((not (pair? x)) "")
        ((in? (car x) flat-skip) "")
        ((== (car x) 'with) (flat-text (cAr x)))
        (else (apply string-append (map flat-text (cdr x))))))

(define (normalize s)
  ;; only the letters and digits of @s (the brackets of an expanded
  ;; citation, the spaces, the punctuation and the markers of the Cork
  ;; symbols differ between a title and its entry)
  (list->string
    (list-filter (string->list s)
                 (lambda (c)
                   (or (char-alphabetic? c) (char-numeric? c)
                       (>= (char->integer c) 128))))))

(define (page-label x)
  ;; the name of the first pageref of the stree @x
  (cond ((not (pair? x)) #f)
        ((and (== (car x) 'pageref) (pair? (cdr x)) (string? (cadr x)))
         (cadr x))
        (else (list-or (map page-label (cdr x))))))

(define (spaced-text x)
  ;; the text of the stree @x, with the spaces of the markup
  (cond ((string? x) x)
        ((not (pair? x)) "")
        ((in? (car x) '(space hspace)) " ")
        ((in? (car x) flat-skip) "")
        ((== (car x) 'with) (spaced-text (cAr x)))
        (else (apply string-append (map spaced-text (cdr x))))))

(define (toc-tokens x)
  ;; the strings of the entry @x of the table of contents, in their order,
  ;; with the symbol space for a space of the markup, up to the dots
  (cond ((string? x) (list x))
        ((not (pair? x)) '())
        ((in? (car x) '(space hspace)) '(space))
        ((in? (car x) '(datoms pageref)) '(end))
        ((in? (car x) flat-skip) '())
        ((== (car x) 'with) (toc-tokens (cAr x)))
        (else (append-map toc-tokens (cdr x)))))

(define (has-digit? s)
  (list-or (map char-numeric? (string->list s))))

(define (toc-number x)
  ;; the number in the entry @x of the table of contents, as a function of
  ;; the key of the item: the text before the first space of the markup
  ;; ("1", "1." in styles which add a point, "Appendix B"), when the title
  ;; follows it; an unnumbered section has only its title, which may
  ;; itself hold a space
  (let* ((l (with l (toc-tokens x)
              (with i (list-find-index l (lambda (t) (== t 'end)))
                (if i (list-head l i) l))))
         (i (list-find-index l (lambda (t) (== t 'space)))))
    (if (not i) (lambda (k) #f)
        (let* ((head (title-trim (apply string-append (list-head l i))))
               (rest (normalize (apply string-append
                                       (list-filter (list-tail l (+ i 1))
                                                    string?)))))
          (lambda (k)
            (cond ((== head "") #f)
                  ;; the title after the space: the head is the number
                  ((string-starts? rest k) head)
                  ;; the title elsewhere (the head is part of it)
                  ((>= (string-search-forwards k 0
                                               (string-append (normalize head)
                                                              rest))
                       0) #f)
                  ;; a title made by a macro, which the key does not show
                  (else (and (has-digit? head) head))))))))

(define (binding-number x)
  ;; the number in the entry @x of a list of figures (hidden-binding)
  (cond ((not (pair? x)) #f)
        ((and (== (car x) 'hidden-binding) (= (length x) 3))
         (with s (title-trim (spaced-text (caddr x)))
           (and (!= s "") s)))
        (else (list-or (map binding-number (cdr x))))))

(define (aux-entries name number)
  ;; the entries (text key label number) of the list @name of the auxiliary
  ;; data, @number giving for an entry a function of the key of an item,
  ;; which gives the number
  (with t (tree->stree (get-auxiliary name))
    (if (not (and (pair? t) (== (car t) 'document))) '()
        (list-filter
          (map (lambda (x)
                 (and-with lab (page-label x)
                   (with text (flat-text x)
                     (list text (normalize text) lab (number x)))))
               (cdr t))
          identity))))

(define pair-lookahead 4)

(define (entry-inside? lab e)
  ;; is the label @lab of an entry of the auxiliary data in the item of @e?
  ;; (exact, but label->path walks the document: only when the texts do not
  ;; tell)
  (let ((p (label->path lab))
        (q (doc-entry-path e)))
    (and (pair? p) q (list-starts? p q))))

(define pair-fallbacks 8)

(define (pair-entries! items aux key)
  ;; give the items the numbers of the entries @aux, paired in their order
  (define (take! e entry)
    (with n ((cadddr entry) (key e))
      (when (and n (not (doc-entry-number e))
                 (not (starred? (doc-entry-tag e))))
        (entry-set-number! e n))))
  (if (== (length items) (length aux))
      (for-each take! items aux)
      (let loop ((items items) (aux aux) (fallbacks pair-fallbacks))
        (when (and (pair? items) (pair? aux))
          (let* ((e (car items))
                 (k (key e))
                 (by-text (let search ((l aux) (i 0))
                            (cond ((or (null? l) (>= i pair-lookahead)) #f)
                                  ((>= (string-search-forwards k 0 (cadar l))
                                       0) l)
                                  (else (search (cdr l) (+ i 1))))))
                 (by-place (and (not by-text) (> fallbacks 0)
                                (let search ((l aux) (i 0))
                                  (cond ((or (null? l) (>= i pair-lookahead))
                                         #f)
                                        ((entry-inside? (caddr (car l)) e) l)
                                        (else (search (cdr l) (+ i 1)))))))
                 (found (or by-text by-place
                            ;; (no more walks: the next entry)
                            (and (<= fallbacks 0) aux))))
            (if (not found)
                (loop (cdr items) aux (- fallbacks 1))
                (begin
                  (take! e (car found))
                  (loop (cdr items) (cdr found)
                        (if by-text fallbacks (- fallbacks 1))))))))))

(define (entry-key e)
  (with t (doc-entry-tree e)
    (if (and (tree? t) (tree-compound? t))
        (normalize
          (flat-text (pruned-stree (tree-ref t (if (== (doc-entry-kind e)
                                                       'section)
                                                   0
                                                   (- (tree-arity t) 1)))
                                   title-budget)))
        "")))

(define (number-sections! sections)
  (pair-entries! (list-filter sections
                              (lambda (e) (section-level (doc-entry-tag e))))
                 (aux-entries "toc" toc-number) entry-key))

(define (figure-list-name tag)
  ;; big-figure -> figure, small-table* -> table
  (let* ((s (symbol->string (unstarred tag))))
    (cond ((string-starts? s "big-") (string-drop s 4))
          ((string-starts? s "small-") (string-drop s 6))
          (else s))))

(define (path<? a b)
  (cond ((null? a) (pair? b))
        ((null? b) #f)
        ((< (car a) (car b)) #t)
        ((> (car a) (car b)) #f)
        (else (path<? (cdr a) (cdr b)))))

(define (post-order<? a b)
  ;; the order in which the figures are written: an item after those
  ;; inside it
  (cond ((list-starts? a b) (!= a b))
        ((list-starts? b a) #f)
        (else (path<? a b))))

(define (sort-entries l less?)
  (map cdr (sort (map (lambda (e) (cons (doc-entry-path e) e)) l)
                 (lambda (x y) (less? (car x) (car y))))))

(define (number-figures! figures)
  (with figures* (sort-entries figures post-order<?)
    (for (name (list-remove-duplicates
                 (map (lambda (e) (figure-list-name (doc-entry-tag e)))
                      figures*)))
      (pair-entries! (list-filter figures*
                                  (lambda (e)
                                    (== (figure-list-name (doc-entry-tag e))
                                        name)))
                     (aux-entries name
                                  (lambda (x)
                                    (with n (binding-number x)
                                      (lambda (k) n))))
                     entry-key))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Making the lists
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (section-entries)
  (let* ((l (list-filter (tree-search-sections (buffer-tree)) tree->path))
         (book? (list-or (map (lambda (t) (tree-in? t '(chapter chapter*)))
                              l)))
         (level (lambda (t)
                  (if (and (not book?) (tree-in? t '(appendix appendix*))) 2
                      (section-level (tree-label t)))))
         (levels (list-filter (map level l) identity))
         (top (if (null? levels) 0 (apply min levels))))
    (map (lambda (t)
           (with lev (level t)
             (entry-new 'section (if lev (max 0 (- lev top)) 0)
                        (tree-label t) #f #f t #f)))
         l)))

(define (target-starred? target)
  (cond ((vector? target) (starred? (doc-entry-tag target)))
        ((pair? target) (starred? (cadr target)))
        (else #f)))

(define (label-entries)
  (map (lambda (x)
         (with (name target t) x
           (entry-new 'label 0
                      (cond ((vector? target) (doc-entry-tag target))
                            ((pair? target) (cadr target))
                            (else 'label))
                      (and (not (target-starred? target)) (label-number name))
                      name t
                      (or (ahash-ref walk-refs name) 0))))
       (reverse walk-labels)))

(define (broken-entries)
  (let ((defined (make-ahash-table))
        (seen (make-ahash-table)))
    (for (x walk-labels) (ahash-set! defined (car x) #t))
    (list-filter
      (map (lambda (x)
             (let ((name (car x)) (t (cdr x)))
               (and (not (ahash-ref defined name))
                    (not (string-starts? name "auto-"))
                    (not (ahash-ref seen name))
                    ;; a label of another file of the project, or one
                    ;; given by set-reference, is not broken
                    (not (tree-is? (get-reference name) 'tuple))
                    (begin
                      (ahash-set! seen name #t)
                      (entry-new 'broken 0 'reference #f name t
                                 (ahash-ref walk-refs name))))))
           (reverse walk-ref-trees))
      identity)))

(tm-define (doc-navigate-collect)
  (:synopsis "The lists of the items of the current buffer")
  ;; an association list kind -> entries, in the order of the document
  (set! walk-items '())
  (set! walk-labels '())
  (set! walk-refs (make-ahash-table))
  (set! walk-ref-trees '())
  (set! walk-tainted (make-ahash-table))
  (set! walk-kinds (make-walk-kinds (document-new-tags (buffer-tree))))
  (walk (buffer-tree) '())
  (let* ((items (reverse walk-items))
         (sections (section-entries))
         (of-kind (lambda (k)
                    (list-filter items (lambda (e) (== (doc-entry-kind e) k)))))
         (figures (of-kind 'figure))
         (result
          (list (cons 'section sections)
                (cons 'equation (of-kind 'equation))
                (cons 'environment (of-kind 'environment))
                (cons 'figure figures)
                (cons 'label (sort-entries (append (label-entries)
                                                   (broken-entries))
                                           path<?)))))
    (number-sections! sections)
    (number-figures! figures)
    (set! walk-items '())
    (set! walk-labels '())
    (set! walk-refs #f)
    (set! walk-ref-trees '())
    (set! walk-tainted #f)
    result))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The lists of the buffers
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define doc-lists (make-ahash-table))    ; buffer name -> (root . lists)
(define doc-pending (make-ahash-table))  ; buffer name -> #t when out of date

(define (buffer-key u) (url->string u))

(define doc-cost (make-ahash-table))    ; buffer name -> ms of the last lists

(define (idle-delay name)
  ;; the pause in the typing after which the lists are made again: longer
  ;; for a long document, so that they do not slow down the typing
  (max 500 (* 5 (or (ahash-ref doc-cost name) 0))))

(tm-define (doc-navigate-update)
  (:synopsis "Make the lists of the current buffer again")
  (let ((key (buffer-key (current-buffer)))
        (start (texmacs-time)))
    (ahash-remove! doc-pending key)
    (with r (doc-navigate-collect)
      (ahash-set! doc-cost key (- (texmacs-time) start))
      ;; (with the tree of the buffer, which a buffer loaded again replaces)
      (ahash-set! doc-lists key (list (buffer-tree) (style-stamp) r))
      r)))

(define view-inits
  ;; the variables of the initial environment which the view sets (the
  ;; size of the window for an automatic page, the full screen mode...)
  '("page-screen" "full-screen" "zoom" "magnification" "window"))

(define (numbering-inits)
  ;; the initial environment (as copies of its trees, which are compared
  ;; without converting them), but the variables of the view
  (with t (get-all-inits)
    (list-filter
      (map (lambda (x)
             (and (tree-is? x 'associate) (= (tree-arity x) 2)
                  (tree-atomic? (tree-ref x 0))
                  (with key (tree->string (tree-ref x 0))
                    (and (not (list-or (map (lambda (p) (string-starts? key p))
                                            view-inits)))
                         (cons key (tree-copy (tree-ref x 1)))))))
           (if (tree-atomic? t) '() (tree-children t)))
      identity)))

(define (style-stamp)
  ;; the style and the initial environment, which number the items: a
  ;; change of them is not a change of the tree (notify-buffer-changed)
  (list (tree-copy (get-style-tree)) (numbering-inits)))

(define (cached-lists)
  ;; the lists of the current buffer, or #f if there are none, or they are
  ;; those of a former tree of the buffer or of another style
  (and-with x (ahash-ref doc-lists (buffer-key (current-buffer)))
    (with (root stamp lists) x
      (and (tree->path root)
           (== (tree->path root) (tree->path (buffer-tree)))
           (== stamp (style-stamp))
           lists))))

(tm-define (doc-navigate-cached? . opt-u)
  (:synopsis "Are the lists of a buffer (the current one by default) made?")
  (with u (if (null? opt-u) (current-buffer) (car opt-u))
    (and (ahash-ref doc-lists (buffer-key u)) #t)))

(tm-define (doc-navigate-lists)
  (:synopsis "The lists of the current buffer, made if there are none")
  (or (cached-lists) (doc-navigate-update)))

(tm-define (doc-navigate-entries kind)
  (:synopsis "The entries of the kind @kind of the current buffer")
  ;; (the label list also holds the broken references)
  (with l (or (assoc-ref (doc-navigate-lists) kind) '())
    (list-filter l doc-entry-path)))

(define (current-in l kind)
  ;; the entry of @l at the cursor: for the sections and the labels the
  ;; last one which starts before the cursor (the section of the cursor),
  ;; for the others the one in which the cursor is
  (let ((cp (cursor-path))
        (inside? (in? kind '(equation environment figure)))
        (r #f))
    (for (e l)
      (with p (doc-entry-path e)
        (when (and p (if inside?
                         (list-starts? cp p)
                         (or (path-inf-eq? p cp) (list-starts? cp p))))
          (set! r e))))
    r))

(tm-define (doc-navigate-current kind)
  (:synopsis "The entry of the kind @kind at the cursor, or #f")
  (current-in (doc-navigate-entries kind) kind))

(define (refresh-panels)
  (when (navigation-panel-shown?)
    (update-menus)))

(define (drop-lists name)
  (ahash-remove! doc-lists name)
  (ahash-remove! doc-pending name)
  (ahash-remove! doc-cost name))

(tm-define (notify-buffer-closed name)
  (former name)
  (drop-lists (if (url? name) (url->string name) name)))

(tm-define (doc-navigate-refresh name)
  (:synopsis "Make the lists of the buffer @name again, if they are out of date")
  ;; (what the editor does at idle time after a change)
  (cond ((not (ahash-ref doc-pending name)) (noop))
        ((and (== (buffer-key (current-buffer)) name)
              (navigation-panel-shown?))
         (doc-navigate-update)
         (refresh-panels))
        ;; another buffer, or no panel: the lists are made again when they
        ;; are shown
        (else (drop-lists name))))

(tm-define (notify-buffer-changed name)
  (former name)
  (when (and (ahash-ref doc-lists name) (not (ahash-ref doc-pending name)))
    (if (not (navigation-panel-shown?))
        ;; (made again when the panel is shown)
        (drop-lists name)
        (begin
          (ahash-set! doc-pending name #t)
          (delayed
            (:idle (idle-delay name))
            (doc-navigate-refresh name))))))

(tm-define (doc-navigate-forget . opt-u)
  (:synopsis "Forget the lists of a buffer (the current one by default)")
  (with u (if (null? opt-u) (current-buffer) (car opt-u))
    (drop-lists (buffer-key u))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Going to an item
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (entry-target e)
  ;; the place of the cursor for the item: the end of the title of a
  ;; section (as Go to section), the start of the body of the others
  (let ((t (doc-entry-tree e))
        (kind (doc-entry-kind e)))
    (cond ((not (and (tree? t) (tree->path t))) #f)
          ((tree-atomic? t) (tree->path t :end))
          ((== kind 'section) (tree->path t 0 :end))
          ((in? kind '(label broken)) (tree->path t :end))
          ((== (doc-entry-tag e) 'row) (tree->path t 0 :start))
          (else (tree->path t (- (tree-arity t) 1) :start)))))

(tm-define (doc-navigate-go e)
  (:synopsis "Go to the item of the entry @e")
  (and-with p (entry-target e)
    (cursor-history-add (cursor-path))
    (go-to p)
    (cursor-show-if-hidden)
    (cursor-history-add (cursor-path))
    #t))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The lines of the panel
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (tag-name tag)
  (upcase-first (translate (string-replace (symbol->string (unstarred tag))
                                           "-" " "))))

(define (kind-name e)
  (with tag (doc-entry-tag e)
    (cond ((in? tag '(big-figure small-figure big-figure* small-figure*))
           (translate "Figure"))
          ((in? tag '(big-table small-table big-table* small-table*))
           (translate "Table"))
          ((in? tag '(equation multline row)) (translate "Equation"))
          (else (tag-name tag)))))

(define (with-number name n)
  (if n (string-append name " " n) name))

(tm-define (doc-entry-text e)
  (:synopsis "The line of the entry @e in the panel")
  (let ((n (doc-entry-number e))
        (title (doc-entry-title e)))
    (case (doc-entry-kind e)
      ((section)
       (string-append (make-string (* 3 (doc-entry-level e)) #\space)
                      (if n (string-append n "  ") "")
                      (if (== title "") (tag-name (doc-entry-tag e)) title)))
      ((equation)
       (string-append (if n (string-append "(" n ")  ") "") title))
      ((environment figure)
       (string-append (with-number (kind-name e) n)
                      (if (== title "") "" (string-append ": " title))))
      ((label)
       (let ((r (doc-entry-refs e)))
         (string-append
           title "  "
           (if (== (doc-entry-tag e) 'label) ""
               (string-append (with-number (kind-name e) n) ", "))
           (cond ((not r) "")
                 ((== r 0) (translate "not referred to"))
                 ((== r 1) (translate "1 reference"))
                 (else (string-append (number->string r) " "
                                      (translate "references")))))))
      ((broken)
       (string-append title "  " (translate "undefined label")))
      (else title))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The panel
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; A menu of thousands of lines takes long to make, after each change: the
;; panel shows those around the item of the cursor, a filter field is left
;; for later.
(define panel-max 400)

(define panel-kinds '(section equation environment figure label))
(define panel-tab-table (make-ahash-table))   ; window -> the kind shown

(tm-define (doc-navigate-tab win)
  (:synopsis "The list shown by the navigation panel of the window @win")
  (or (ahash-ref panel-tab-table (url->string win)) 'section))

(tm-define (doc-navigate-set-tab win kind)
  (:synopsis "Show the list @kind in the navigation panel of the window @win")
  (ahash-set! panel-tab-table (url->string win) kind)
  (update-menus))

(define (tab-title kind)
  (cond ((== kind 'section) "Contents")
        ((== kind 'equation) "Equations")
        ((== kind 'environment) "Environments")
        ((== kind 'figure) "Figures")
        (else "Labels")))

(define collecting? #f)

(define (panel-lists)
  ;; the lists of the current buffer for the panel, or #f while they are
  ;; made: the panel is expanded with the menus, after each change and
  ;; cursor move, and does not make them itself
  (or (cached-lists)
      (begin
        (when (not collecting?)
          (set! collecting? #t)
          (delayed
            (:idle 1)
            (set! collecting? #f)
            (when (and (navigation-panel-shown?) (not (cached-lists)))
              (doc-navigate-update)
              (refresh-panels))))
        #f)))

(tm-define (doc-navigate-panel-lines kind)
  (:synopsis "The lines (index text current?) of the panel for @kind")
  ;; #f while the lists are made; then at most panel-max lines, around the
  ;; item of the cursor, and the number of the others as a last element
  (and-with lists (panel-lists)
    (panel-lines lists kind)))

(define (panel-lines lists kind)
  (let* ((all (list-filter (or (assoc-ref lists kind) '()) doc-entry-path))
           (n (length all))
           (cur (current-in all kind))
           (ci (or (and cur (list-find-index all (lambda (e) (eq? e cur)))) 0))
           ;; (a window of the list around the item of the cursor)
           (start (if (<= n panel-max) 0
                      (max 0 (min (- n panel-max) (- ci (quotient panel-max 2))))))
           (l (list-head (list-tail all start) (min n panel-max))))
      (rcons (map (lambda (e i) (list i (doc-entry-text e) (eq? e cur)))
                  l (.. start (+ start (length l))))
             (- n (length l)))))

(tm-define (doc-navigate-go-index kind i)
  (:synopsis "Go to the item @i of the list @kind of the current buffer")
  ;; NOTE: the menus compare their expansions, in which the actions are
  ;; replaced by their source: the action of a line names its place in the
  ;; list, which is the same in the lists made again, not the entry
  ;; (only in the lists which the panel shows: lists made again since
  ;; could have other items at that place)
  (with l (list-filter (or (assoc-ref (or (cached-lists) '()) kind) '())
                       doc-entry-path)
    (and (< i (length l))
         (doc-navigate-go (list-ref l i)))))

(define (more-text n)
  (string-append (number->string n) " " (translate "more items")))

(define (panel-state kind)
  ;; (ready? lines more) for the widget, whose items are all evaluated
  ;; (an if of a widget only hides them)
  (with r (doc-navigate-panel-lines kind)
    (if r (list #t (cDr r) (cAr r)) (list #f '() 0))))

(tm-widget (doc-navigation-list win kind)
  (with (ready? lines more) (panel-state kind)
    (if (not ready?)
        (text "Updating..."))
    (if (and ready? (null? lines))
        (text "None"))
    (division "plain"
      (for (x lines)
        (assuming (caddr x)
          (bold
            ((eval `(verbatim ,(cadr x)))
             (doc-navigate-go-index kind (car x)))))
        (assuming (not (caddr x))
          ((eval `(verbatim ,(cadr x)))
           (doc-navigate-go-index kind (car x))))))
    (if (> more 0)
        (text (eval (more-text more))))))

(tm-widget (doc-navigation-contents win)
  ;; NOTE: the side tools are made again whenever the menus are updated and
  ;; their expansion changed: only the list shown is expanded, from the
  ;; lists already made
  (with cur (doc-navigate-tab win)
    (division "plain"
      (hlist
        (for (k panel-kinds)
          (assuming (== k cur)
            (bold ((eval (tab-title k)) (doc-navigate-set-tab win k))))
          (assuming (!= k cur)
            ((eval (tab-title k)) (doc-navigate-set-tab win k))))
        >>))
    ===
    (dynamic (doc-navigation-list win cur))))

(tm-tool* (doc-navigation-tool win)
  (:name "Navigation")
  (dynamic (doc-navigation-contents win)))

(tm-define (navigation-panel-shown? . opt-win)
  (with win (if (null? opt-win) (current-window) (car opt-win))
    (or (tool-active? :left '(doc-navigation-tool) win)
        (tool-active? :right '(doc-navigation-tool) win))))

(tm-define (toggle-navigation-panel)
  (:synopsis "Show or hide the navigation panel of the document")
  (:check-mark "v" navigation-panel-shown?)
  (if (navigation-panel-shown?)
      (tool-close :any 'doc-navigation-tool #f)
      (begin
        (doc-navigate-update)
        (tool-toggle :left 'doc-navigation-tool))))
