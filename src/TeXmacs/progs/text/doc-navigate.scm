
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
;; and the other environments, the figures and tables, the labels.
;; A click goes to the item, and records the jump in the history of the
;; cursor (Browse back and forward); the item of the cursor is in bold.
;;
;; An entry is a vector #(kind level tag number title tree refs label):
;;   kind    section, equation, environment, figure, label or broken (a
;;           reference to a label which is not in the document)
;;   level   the depth of a section (0 for the topmost of the document),
;;           0 for the others
;;   tag     the tag of the item (section, lemma, big-figure, label...)
;;   number  its number, a string, or #f; it comes from the last
;;           typesetting (nothing is typeset again): a section, a figure
;;           or a table has the number of its entry in the table of
;;           contents or the list of figures or tables, a label the number
;;           which its references show. An equation, an environment or a
;;           numbered row has the number which the typesetter gave to its
;;           node (get-typeset-number: the record of the set-binding
;;           which numbers it, concater_rep::typeset_set_binding), not one
;;           read from a label in it, which may be that of something else
;;           (a footnote, an item, a macro which numbers something).
;;   title   one line of text (the title, the caption, the formula, the
;;           first words of a theorem, the name of a label)
;;   tree    the tree of the item (it follows the edits until the lists
;;           are made again)
;;   refs    for a label, the number of references to it; #f otherwise
;;   label   for an equation or an environment, its first own label (see
;;           the walk)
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
  (vector kind level tag number title tree refs #f))

(tm-define (doc-entry-kind e) (vector-ref e 0))
(tm-define (doc-entry-level e) (vector-ref e 1))
(tm-define (doc-entry-tag e) (vector-ref e 2))
(tm-define (doc-entry-number e) (vector-ref e 3))
(tm-define (doc-entry-tree e) (vector-ref e 5))
(tm-define (doc-entry-refs e) (vector-ref e 6))
(tm-define (doc-entry-label e) (vector-ref e 7))
(define (entry-set-label! e l) (vector-set! e 7 l))
(define (entry-set-number! e n) (vector-set! e 3 n))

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

(define starred-table (make-ahash-table))
  ;; tag -> its starred form, if the style of the buffer defines it (made
  ;; again with the lists and the previews)

(define document-starred (make-ahash-table))
  ;; the environments and figures which the document defines (new-theorem,
  ;; new-figure...), whose starred forms its preamble defines

(define (reset-starred!)
  (set! starred-table (make-ahash-table))
  (set! document-starred (make-ahash-table))
  (with r (preamble-environments (buffer-tree))
    (for (tag (append (car r) (cdr r)))
      (ahash-set! document-starred tag #t))
    ;; (new-algorithm also defines specified-<name>)
    (for (tag (car r))
      (ahash-set! document-starred
                  (string->symbol (string-append "specified-"
                                                 (symbol->string tag)))
                  #t))))

(define unstarrable
  ;; (tags whose starred form is not an unnumbered one: the primitives
  ;; which have one, and some macros)
  '(item cite nocite cite-detail reference eqref pageref hlink action tabular
    active around expand if inactive include mark new-dpage new-page
    no-break-here no-indent no-page-break page-break repeat spline
    style-only style-with unquote vspace wide yes-indent))

(define (counted? tag)
  ;; is @tag numbered by a counter of the style (next-theorem for theorem,
  ;; next-figure for big-figure...)?  The starred forms of the other
  ;; macros (frac*, matrix*...) have another meaning; table is counted by
  ;; big-table, but it is a primitive (see starred-form).
  (let* ((s (symbol->string tag))
         (base (cond ((string-starts? s "big-") (string-drop s 4))
                     ((string-starts? s "small-") (string-drop s 6))
                     ((string-starts? s "specified-") (string-drop s 10))
                     (else s))))
    (style-has? (string-append "next-" base))))

(define (starred-form tag)
  ;; the unnumbered form of @tag, if it has one: a numbered environment,
  ;; figure or algorithm, also those of new-theorem and of the style
  ;; packages (for the current buffer)
  (let* ((key (list (url->string (current-buffer)) tag))
         (r (ahash-ref starred-table key)))
    (if r (and (!= r 'none) r)
        (with v (and (nin? tag unstarrable)
                     (not (starred? tag))
                     (or (ahash-ref document-starred tag)
                         ;; (a macro of the style, not a primitive: table
                         ;; is counted by big-table, and aps has a table*)
                         (and (style-has? (symbol->string tag))
                              (style-has? (string-append (symbol->string tag)
                                                         "*"))
                              (counted? tag)))
                     (symbol-append tag '*))
          (ahash-set! starred-table key (or v 'none))
          v))))

(define (title-markup x)
  ;; the markup @x (an stree) as it is shown in a title: without labels,
  ;; footnotes, the numbers of equations and of the items of lists (which
  ;; the export would count again outside of the document), references by
  ;; the names of their labels
  (cond ((not (pair? x)) x)
        ((in? (car x) '(label eq-number leq-number req-number next-number no-number
                        footnote footnote-anchor item))
         "")
        ;; (the term of an item of a description)
        ((== (car x) 'item*)
         (if (pair? (cdr x)) `(concat ,(title-markup (cadr x)) " ") ""))
        ;; (the counters: their values would be counted again outside of
        ;; the document)
        ((or (== (car x) 'value)
             (string-starts? (symbol->string (car x)) "the-"))
         "")
        ;; (a reference by the name of its label, not the number which it
        ;; prints: that of an equation or a theorem)
        ((in? (car x) (reference-tag-list))
         (if (and (pair? (cdr x)) (string? (cadr x))) (cadr x) ""))
        ((or (in? (car x) '(equation eqnarray align alignat flalign gather
                            multline leqnarray algorithm specified-algorithm))
             (in? (car x) (numbered-tag-list)))
         ;; (the numbers of the items inside, counted again, are not those
         ;; of the document)
         (cons (symbol-append (car x) '*) (map title-markup (cdr x))))
        ((starred-form (car x))
         => (lambda (tag) (cons tag (map title-markup (cdr x)))))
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

(define pruned-cut? #f)       ; was the text of the last pruned-stree cut?

(define (pruned-stree t budget)
  ;; the stree of the tree @t without the markup of prune-tags, and with
  ;; about @budget characters of its text: once they are spent, the next
  ;; paragraphs and pieces of text are left out whole (a string being cut
  ;; between two Cork characters), and pruned-cut? says so. Only the text
  ;; (the accessible arguments) is counted and cut: the arguments of with,
  ;; the formats of tables, lengths... are kept as they are.
  (let ((left budget))
    (set! pruned-cut? #f)
    (define (text-atom s)
      (let* ((n (string-length s))
             (i (cork-cut s left)))
        (set! left (- left n))
        (if (not i) s
            (begin (set! pruned-cut? #t) (substring s 0 i)))))
    (define (flow l)
      ;; the children of a concat or a document: those after the budget
      ;; are left out
      (let loop ((l l) (acc '()))
        (cond ((null? l) (reverse acc))
              ((<= left 0)
               (when (list-or (map (lambda (c) (not (empty-tree? c))) l))
                 (set! pruned-cut? #t))
               (reverse acc))
              (else (loop (cdr l) (cons (conv (car l) #t) acc))))))
    (define (conv t text?)
      (cond ((tree-atomic? t)
             (with s (tree->string t)
               (if text? (text-atom s) s)))
            ((tree-in? t prune-tags) "")
            ((tree-in? t '(concat document))
             (with l (flow (tree-children t))
               (if (null? l) ""
                   (cons (tree-label t) l))))
            (else
             ;; (only the accessible arguments are text: the variables of
             ;; with, a size of font-magnify, a length, a file name are
             ;; kept whole)
             (cons (tree-label t)
                   (map (lambda (i)
                          (with c (tree-ref t i)
                            (if (tree-accessible-child? t i)
                                (conv c #t)
                                (tree->stree c))))
                        (.. 0 (tree-arity t)))))))
    (conv t #t)))

(define (empty-tree? t)
  (and (tree-atomic? t) (== (tree->string t) "")))

(define title-budget 400)

(define formula-max 40)

(define (formula-text s)
  ;; a formula is shown by its first characters
  (with i (cork-cut s (- formula-max 3))
    (if (and i (cork-cut s formula-max))
        (string-append (substring s 0 i) "...")
        s)))

(define (entry-title e)
  (let ((t (doc-entry-tree e))
        (kind (doc-entry-kind e)))
    (cond ((not (and (tree? t) (tree->path t))) "")
          ((== kind 'section)
           (if (and (section-level (tree-label t)) (> (tree-arity t) 0))
               (item-text (pruned-stree (tree-ref t 0) title-budget))
               (shorten (tm/section-get-title-string t #f))))
          ((== (doc-entry-tag e) 'row)
           (formula-text (item-text (pruned-stree t title-budget))))
          ((== kind 'equation)
           (formula-text
             (item-text (pruned-stree (tree-ref t :last) title-budget))))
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

;; the numbered equation, and the multi-line ones, whose rows are numbered
;; by eq-number (the unstarred forms are those of the starred ones,
;; env-math.ts)
(define single-equation-tags '(equation))
(define row-equation-tags
  '(eqnarray align alignat flalign gather multline leqnarray
    eqnarray* align* alignat* flalign* gather* multline* leqnarray*))
(define row-number-tags '(eq-number leq-number req-number next-number))

;; the markup whose content is not text of the document: the definitions
;; of macros (in the preamble), and pictures, which may be large
(define skip-tags
  '(assign macro xmacro hide-preamble show-preamble
    raw-data image graphics))

(define new-environment-tags
  '(new-theorem new-remark new-exercise new-algorithm))

(define (preamble-environments body)
  ;; the environments (new-theorem, new-remark, new-exercise...) and the
  ;; figures (new-figure) which the document @body (a tree) defines, in its
  ;; paragraphs and in hide-preamble, as (envs . figs); their names
  ;; (new-theorem "conj" "Conjecture") go to doc-env-names
  (let ((envs '()) (figs '()) (names '()))
    (define (name! tags x)
      (when (and (pair? (cddr x)) (string? (caddr x)))
        (for (tag tags) (set! names (cons (cons tag (caddr x)) names)))))
    (define (scan x)
      (when (pair? x)
        (cond ((and (in? (car x) new-environment-tags) (pair? (cdr x))
                    (string? (cadr x)))
               (with tag (string->symbol (cadr x))
                 (set! envs (cons tag envs))
                 (name! (list tag (string->symbol
                                    (string-append "specified-" (cadr x))))
                        x)))
              ((and (== (car x) 'new-figure) (pair? (cdr x))
                    (string? (cadr x)))
               (let* ((name (cadr x))
                      (l (list (string->symbol (string-append "big-" name))
                               (string->symbol (string-append "small-" name)))))
                 (set! figs (append l figs))
                 (name! l x)))
              ((in? (car x) '(document concat hide-preamble show-preamble))
               (for-each scan (cdr x))))))
    (when (tree-is? body 'document)
      (for (i (.. 0 (tree-arity body)))
        (with t (tree-ref body i)
          (when (tree-in? t (append '(hide-preamble show-preamble new-figure)
                                    new-environment-tags))
            (scan (tree->stree t))))))
    (ahash-set! doc-env-names (url->string (current-buffer)) names)
    (cons envs figs)))

(define doc-env-names (make-ahash-table))
  ;; buffer -> the names of the environments which it defines (tag . name)

(define (environment-tags extra)
  (numbered-unnumbered-append (append (enunciation-tag-list) extra)))

(define (figure-tags extra)
  (numbered-unnumbered-append (append (figure-tag-list) extra)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Walking the document
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; The walk goes over the trees of the buffer once (the strings are not
;; converted). A label belongs to the innermost item around it (an
;; equation in a theorem has the labels of the equation), or to the
;; section in whose title it is; but a label of an item after anything
;; which numbers something else in it (an item inside it, a footnote, an
;; item of a list, a section, and in a theorem or a figure a macro which
;; is not text, which may hold such markup) has the number of that one: it
;; labels nothing of the lists. A label of a row comes after its
;; eq-number.

;; the markup which numbers nothing (text, formatting, mathematics, tables)
(define plain-tags
  '(concat document with math text em strong underline overline name samp
    abbr dfn kbd var acronym person tt verbatim code sub sup
    rsub rsup lsub lsup frac sqrt wide wide* neg around around* left right
    mid big lprime rprime space hspace vspace vspace* htab new-line
    next-line line-break no-break no-indent yes-indent tree
    table tformat row cell cwith twith surround with-attr flag specific
    hidden locus id link url no-number
    dueto nbsp center TeXmacs LaTeX TeX))

(define walk-items '())      ; the items found, reversed
(define walk-labels '())     ; the labels found, reversed: (name target tree)
(define walk-refs #f)        ; name -> number of references
(define walk-ref-trees '())  ; the references, reversed: (name . tree)
(define walk-kinds #f)       ; tag -> what the walk does with it
(define walk-closed #f)      ; the items whose labels are no longer theirs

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
    (for (tag (append plain-tags (textual-tag-list))) (ahash-set! h tag 'plain))
    (ahash-set! h 'label 'label)
    (ahash-set! h 'footnote 'footnote)
    (for (tag '(item item*)) (ahash-set! h tag 'numbering))
    (for (tag row-number-tags) (ahash-set! h tag 'row-number))
    h))

(define (close! stack . opt-kinds)
  ;; something which numbers came in the items of @stack (those of the
  ;; kinds @opt-kinds, all by default)
  (for (x stack)
    (when (and (vector? x)
               (or (null? opt-kinds) (in? (doc-entry-kind x) opt-kinds)))
      (ahash-set! walk-closed x #t))))

(define (atom-arg t i)
  (and (< i (tree-arity t)) (tree-atomic? (tree-ref t i))
       (tree->string (tree-ref t i))))

(define (count-ref! name)
  (ahash-set! walk-refs name (+ 1 (or (ahash-ref walk-refs name) 0))))

(define (has-tag? t tag)
  (and (not (tree-atomic? t))
       (or (tree-is? t tag)
           (list-or (map (lambda (u) (has-tag? u tag)) (tree-children t))))))

(define (open-item! kind tag t stack)
  (with e (entry-new kind 0 tag #f #f t #f)
    (set! walk-items (cons e walk-items))
    (close! stack)
    e))

(define (walk-children t stack)
  (with n (tree-arity t)
    (do ((i 0 (+ i 1))) ((= i n))
      (walk (tree-ref t i) stack))))

(define (walk-rows t stack)
  ;; the rows of a multi-line equation: each is an item when it is numbered
  (cond ((tree-atomic? t) (noop))
        ((tree-is? t 'row)
         (if (list-or (map (lambda (tag) (has-tag? t tag)) row-number-tags))
             (with e (open-item! 'equation 'row t stack)
               ;; (its labels are its own after its eq-number)
               (ahash-set! walk-closed e #t)
               (walk-children t (cons e stack)))
             (walk-children t stack)))
        (else
          (with n (tree-arity t)
            (do ((i 0 (+ i 1))) ((= i n))
              (walk-rows (tree-ref t i) stack))))))

(define (walk t stack)
  ;; @t a tree of the buffer, @stack the open items (entries, or
  ;; (section tag tree) for a section)
  (when (not (tree-atomic? t))
    (let* ((tag (tree-label t))
           (kind (ahash-ref walk-kinds tag)))
      (cond ((== kind 'plain) (walk-children t stack))
            ((not kind)
             ;; (in a theorem or a figure, a macro may number something;
             ;; in the formula of an equation, a macro, a matrix, a bold
             ;; letter..., is taken for one which does not: a macro of the
             ;; document which holds a footnote there gives its label to the
             ;; equation, as the macros are not read)
             (close! stack 'environment 'figure)
             (walk-children t stack))
            ((== kind 'skip) (noop))
            ((== kind 'label)
             (and-with name (atom-arg t 0)
               (with target (and (pair? stack) (car stack)
                                 (not (and (vector? (car stack))
                                           (ahash-ref walk-closed (car stack))))
                                 (car stack))
                 (set! walk-labels (cons (list name target t) walk-labels))
                 (when (and (vector? target) (not (doc-entry-label target)))
                   (entry-set-label! target name)))))
            ((== kind 'footnote)
             ;; (a label in a footnote is that of the footnote)
             (close! stack)
             (walk-children t (cons 'footnote stack)))
            ((== kind 'numbering)
             (close! stack)
             (walk-children t stack))
            ((== kind 'row-number)
             (if (and (pair? stack) (vector? (car stack))
                      (== (doc-entry-tag (car stack)) 'row))
                 (begin
                   (ahash-remove! walk-closed (car stack))
                   (close! (cdr stack)))
                 (close! stack)))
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
             (walk-rows t stack))
            ((== kind 'section)
             (close! stack)
             (walk-children t (cons (list 'section tag t) stack)))
            (else
             (with e (open-item! kind tag t stack)
               (walk-children t (cons e stack))))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The numbers of the sections, the figures and the tables
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; A section, a figure and a table make a label auto-n for their entry in
;; the table of contents or the list of figures or tables (the auxiliary
;; data), and the tag keeps the numbers n of the labels which it makes
;; (tree-auto-ids, the stable labels of exec_auto_id in env_exec.cpp): the
;; label of an item is known exactly. Its reference holds the number of the
;; item at the last typesetting, which the item takes when its entry shows
;; it (the table of contents before the space which separates it from the
;; title: "2", "1.", "Appendix B"; a list of figures as the binding of the
;; caption): the label of an unnumbered section has the number of
;; something before it, that of a section with a footnote in its title the
;; number of the footnote, and an entry which the last typesetting did not
;; write again an old number (Document > Update writes them all again).
;; Such an item has no number, rather than a wrong one.

(define flat-skip
  ;; the tags whose arguments are not the text of a title: labels,
  ;; references and citations, footnotes, pictures, and the dots and the
  ;; page of an entry of the table of contents
  (append '(label pageref reference eqref hidden-binding quote
            footnote footnote-anchor float raw-data image graphics
            space hspace vspace vspace* htab datoms macro arg no-break)
          (citation-tag-list)))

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
        ((in? (car x) '(with tformat table-format)) (toc-tokens (cAr x)))
        ((in? (car x) '(twith cwith)) '())
        ((in? (car x) '(resize move clipped)) (toc-tokens (cadr x)))
        (else (append-map toc-tokens (cdr x)))))

(define (toc-head x)
  ;; what the entry @x of the table of contents shows before its first
  ;; space (the number of a numbered section, with what the style adds)
  (let* ((l (with l (toc-tokens x)
              (with i (list-find-index l (lambda (t) (== t 'end)))
                (if i (list-head l i) l))))
         (i (list-find-index l (lambda (t) (== t 'space)))))
    (and i (apply string-append (list-head l i)))))

(define (binding-head x)
  ;; the number in the entry @x of a list of figures (hidden-binding)
  (cond ((not (pair? x)) #f)
        ((and (== (car x) 'hidden-binding) (= (length x) 3))
         (spaced-text (caddr x)))
        (else (list-or (map binding-head (cdr x))))))

(define (number-tokens s)
  ;; the words of @s, without the punctuation after them ("1.1." -> "1.1")
  (map (lambda (w)
         (let loop ((w w))
           (if (and (> (string-length w) 0)
                    (in? (string-ref w (- (string-length w) 1))
                         '(#\. #\: #\))))
               (loop (substring w 0 (- (string-length w) 1)))
               w)))
       (string-tokenize-by-char (string-replace s "(" " ") #\space)))

(define (shown-number head lab)
  ;; the number of the label @lab, if the text @head of its entry shows it
  (and head
       (and-with n (label-number lab)
         (and (in? n (number-tokens head)) n))))

(define (entry-heads)
  ;; label -> what its entry shows, for the table of contents and the lists
  ;; of figures and tables (not the index, the glossary, the bibliography)
  (with h (make-ahash-table)
    (for (name (list-auxiliaries))
      (when (not (or (string-starts? name "idx") (string-starts? name "gly")
                     (string-starts? name "bib")))
        (let ((t (tree->stree (get-auxiliary name)))
              (head (if (== name "toc") toc-head binding-head)))
          (when (and (pair? t) (== (car t) 'document))
            (for (x (cdr t))
              (and-with lab (page-label x)
                (when (not (ahash-ref h lab))
                  (ahash-set! h lab (or (head x) "")))))))))
    h))

(define (item-label e epoch heads)
  ;; the label of the entry of the item @e in the lists of the document
  (let ((t (doc-entry-tree e)))
    (and (tree? t) (not (starred? (doc-entry-tag e)))
         (with l (tree-auto-ids t)
           ;; (the numbers of another epoch, or of a part, are not those of
           ;; the labels of the buffer now)
           (and (pair? l) (== (car l) epoch)
                (list-find (map (lambda (n)
                                  (string-append "auto-" (number->string n)))
                                (cdr l))
                           (lambda (lab) (ahash-ref heads lab))))))))

(define (number-by-labels! items)
  ;; the numbers of the items (sections, figures, tables) from their labels
  (let ((ids (tree-auto-ids (buffer-tree)))
        (heads (entry-heads)))
    (when (pair? ids)
      (let* ((labs (map (lambda (e) (item-label e (car ids) heads)) items))
             (count (make-ahash-table)))
        (for (lab labs)
          (when lab (ahash-set! count lab (+ 1 (or (ahash-ref count lab) 0)))))
        (for-each
          (lambda (e lab)
            ;; (a tag copied with its numbers, until it is typeset again,
            ;; shares the label of another: neither has a number)
            (when (and lab (== (ahash-ref count lab) 1))
              (and-with n (shown-number (ahash-ref heads lab) lab)
                (entry-set-number! e n))))
          items labs)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The numbers of the equations and the environments
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; The typesetter records the number which a set-binding gives (that of
;; next-equation, next-theorem, the eq-number of a row...) with the node of
;; the document which it numbers: the tag whose macro made it, an equation,
;; a theorem, an eq-number (edit_env_rep::record_number). The number of an
;; item is that of its node: a footnote or an item in it, or a macro which
;; numbers something, are nodes of their own, and a starred item, which is
;; not numbered, has none. Nothing is guessed: before the buffer is typeset
;; there are no numbers, and after an edit they are those of the last
;; typesetting, until the lists are made again at idle time.

(define (node-number t)
  ;; the number of the node @t at the last typesetting, as text, or #f
  (with n (get-typeset-number t)
    (and (tree? n)
         (with s (if (tree-atomic? n) (tree->string n)
                     (item-text (tree->stree n)))
           (and (!= s "") s)))))

(define (row-number-nodes t)
  ;; the tags of the row @t which number it (eq-number...), outside of
  ;; other items (a footnote, an equation in a cell)
  (cond ((tree-atomic? t) '())
        ((tree-in? t row-number-tags) (list t))
        ((with kind (ahash-ref walk-kinds (tree-label t))
           (or (in? kind '(skip footnote rows equation environment figure))))
         '())
        (else (append-map row-number-nodes (tree-children t)))))

(define (item-number e)
  ;; the number of the equation, environment or row of the entry @e
  (let ((t (doc-entry-tree e)))
    (and (tree? t)
         (if (== (doc-entry-tag e) 'row)
             ;; (a row numbered twice has no number)
             (with l (row-number-nodes t)
               (and (= (length l) 1) (node-number (car l))))
             (node-number t)))))

(define (number-by-typesetter! items)
  (for (e items)
    (and-with n (item-number e)
      (entry-set-number! e n))))

(define (path<? a b)
  (cond ((null? a) (pair? b))
        ((null? b) #f)
        ((< (car a) (car b)) #t)
        ((> (car a) (car b)) #f)
        (else (path<? (cdr a) (cdr b)))))

(define (sort-entries l less?)
  (map cdr (sort (map (lambda (e) (cons (doc-entry-path e) e)) l)
                 (lambda (x y) (less? (car x) (car y))))))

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

(define (label-entries)
  ;; the labels, with the number which their references show, and the tag
  ;; of the item or the section in which they are
  (map (lambda (x)
         (with (name target t) x
           (entry-new 'label 0
                      (cond ((vector? target) (doc-entry-tag target))
                            ((pair? target) (cadr target))
                            (else 'label))
                      (label-number name) name t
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
  (set! walk-closed (make-ahash-table))
  (set! walk-kinds (make-walk-kinds (preamble-environments (buffer-tree))))
  (walk (buffer-tree) '())
  (let* ((items (reverse walk-items))
         (sections (section-entries))
         (of-kind (lambda (k)
                    (list-filter items (lambda (e) (== (doc-entry-kind e) k)))))
         (figures (of-kind 'figure)))
    (number-by-labels! (append sections figures))
    (number-by-typesetter! (append (of-kind 'equation) (of-kind 'environment)))
    (with result
        (list (cons 'section sections)
              (cons 'equation (of-kind 'equation))
              (cons 'environment (of-kind 'environment))
              (cons 'figure figures)
              (cons 'label (sort-entries (append (label-entries)
                                                 (broken-entries))
                                         path<?)))
    (set! walk-items '())
    (set! walk-labels '())
    (set! walk-refs #f)
    (set! walk-ref-trees '())
    (set! walk-closed #f)
    result)))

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
  (reset-starred!)
  (let ((key (buffer-key (current-buffer)))
        (start (texmacs-time)))
    (with r (doc-navigate-collect)
      ;; (only now: after an error, doc-navigate-refresh drops the former
      ;; lists)
      (ahash-remove! doc-pending key)
      (ahash-set! doc-cost key (- (texmacs-time) start))
      ;; (with the tree of the buffer, which a buffer loaded again replaces)
      (ahash-set! doc-lists key (list (buffer-tree) (style-stamp) r))
      r)))

(define view-inits
  ;; the variables of the initial environment which the view sets (the
  ;; size of the window for an automatic page, the full screen mode...)
  '("page-screen" "full-screen" "zoom" "magnification" "window"))

(define (stamp-inits)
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

(define (label-epochs)
  ;; the epochs of the numbers of the labels of the buffer (that of the
  ;; buffer, then those of its parts), which Document > Update changes; not
  ;; the next numbers, which a new section or index entry changes
  (with ids (tree-auto-ids (buffer-tree))
    (if (null? ids) '()
        (cons (car ids)
              (let loop ((l (if (> (length ids) 2) (cddr ids) '())))
                (if (< (length l) 3) '()
                    (cons (cadr l) (loop (cdddr l)))))))))

(define (stamp-aux-names)
  ;; the lists of the document which give numbers (see entry-heads)
  (list-filter (list-auxiliaries)
               (lambda (name)
                 (not (or (string-starts? name "idx")
                          (string-starts? name "gly")
                          (string-starts? name "bib"))))))

(define (style-stamp)
  ;; what numbers the items, but is not a change of the tree, which
  ;; notify-buffer-changed tells: the style, the initial environment, the
  ;; epochs of the labels (Document > Update numbers them again) and the
  ;; lists of the document (which it writes again): (name tree copy), and
  ;; the numbers which the typesetter gave (get-typeset-number), which
  ;; change when the buffer is typeset for the first time
  (list (tree-copy (get-style-tree)) (stamp-inits) (label-epochs)
        (map (lambda (name)
               (with t (get-auxiliary name)
                 (list name t (tree-copy t))))
             (stamp-aux-names))
        (get-typeset-numbers-stamp)))

(define (same-aux? x)
  ;; the list of the stamp @x is the one of the document: the same tree
  ;; (most often), or an equal one, which the stamp then keeps
  (with (name t copy) x
    (with now (get-auxiliary name)
      (or (tree-eq? t now)
          (and (== copy now)
               (begin (set-car! (cdr x) now) #t))))))

(define (same-stamp? stamp)
  (with (style inits epochs aux numbers) stamp
    (and (== style (get-style-tree))
         (== numbers (get-typeset-numbers-stamp))
         (== epochs (label-epochs))
         (== (map car aux) (stamp-aux-names))
         (list-and (map same-aux? aux))
         (== inits (stamp-inits)))))

(define (cached-lists)
  ;; the lists of the current buffer, or #f if there are none, or they are
  ;; those of a former tree of the buffer or of another style, labels or
  ;; lists of the document; after a change of the tree, the lists are kept
  ;; until they are made again at idle time (notify-buffer-changed)
  ;; NOTE: a change of the tree is only seen through notify-buffer-changed,
  ;; which the editor calls after each change made in a window: a script
  ;; which edits a buffer without it calls doc-navigate-update itself
  (let* ((key (buffer-key (current-buffer)))
         (x (ahash-ref doc-lists key)))
    (and x
         (with (root stamp lists) x
           (and (tree->path root)
                (== (tree->path root) (tree->path (buffer-tree)))
                (or (ahash-ref doc-pending key) (same-stamp? stamp))
                lists)))))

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
  (drop-lists (if (url? name) (url->string name) name))
  (ahash-remove! doc-env-names (if (url? name) (url->string name) name))
  ;; (the previews keep entries, with the trees of their buffers)
  (set! preview-cache (make-ahash-table)))

(tm-define (doc-navigate-refresh name)
  (:synopsis "Make the lists of the buffer @name again, if they are out of date")
  ;; (what the editor does at idle time after a change)
  (cond ((not (ahash-ref doc-pending name)) (noop))
        ((and (== (buffer-key (current-buffer)) name)
              (list-or (map navigation-panel-shown?
                            (buffer->windows (current-buffer)))))
         (catch #t
           (lambda () (doc-navigate-update))
           (lambda args (drop-lists name)))
         (refresh-panels))
        ;; another buffer, or no panel: the lists are made again when they
        ;; are shown
        (else (drop-lists name))))

(tm-define (notify-buffer-changed name)
  (former name)
  (when (and (ahash-ref doc-lists name) (not (ahash-ref doc-pending name)))
    (if (not (with u (name->buffer name)
               (and u (list-or (map navigation-panel-shown?
                                    (buffer->windows u))))))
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
    (cond ((assoc-ref (or (ahash-ref doc-env-names
                                     (url->string (current-buffer)))
                          '())
                      (unstarred tag))
           => translate)
          ((in? tag '(big-figure small-figure big-figure* small-figure*))
           (translate "Figure"))
          ((in? tag '(big-table small-table big-table* small-table*))
           (translate "Table"))
          ((in? tag '(equation row)) (translate "Equation"))
          (else (tag-name tag)))))

(define (with-number name n)
  (if n (string-append name " " n) name))

(define (item-name e)
  ;; the kind and the number of an equation ("Equation (3)", as the document
  ;; shows it) or an environment ("Theorem 2")
  (let ((n (doc-entry-number e))
        (name (kind-name e)))
    (cond ((not n) name)
          ((== (doc-entry-kind e) 'equation)
           (string-append name " (" n ")"))
          (else (with-number name n)))))

(tm-define (doc-entry-text e)
  (:synopsis "The line of the entry @e in the panel")
  (let ((n (doc-entry-number e))
        (title (doc-entry-title e)))
    (case (doc-entry-kind e)
      ((section)
       (string-append (make-string (* 3 (doc-entry-level e)) #\space)
                      (if n (string-append n "  ") "")
                      (if (== title "") (tag-name (doc-entry-tag e)) title)))
      ((equation environment)
       (string-append (item-name e)
                      (with l (doc-entry-label e)
                        (if l (string-append ", " l) ""))
                      (if (== title "") "" (string-append ": " title))))
      ((figure)
       (string-append (with-number (kind-name e) n)
                      (if (== title "") "" (string-append ": " title))))
      ((label)
       ;; (the number which its references show, and where it is)
       (let ((r (doc-entry-refs e)))
         (string-append
           title "  "
           (if n (string-append "[" n "]  ") "")
           (if (== (doc-entry-tag e) 'label) ""
               (string-append (kind-name e) ", "))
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
              (catch #t
                (lambda () (doc-navigate-update))
                ;; (no lists: the panel says there are none, rather than
                ;; making them again after each change of the menus)
                (lambda args
                  (ahash-set! doc-lists (buffer-key (current-buffer))
                              (list (buffer-tree) (style-stamp) '()))))
              (refresh-panels))))
        #f)))

(tm-define (doc-navigate-panel-lines kind)
  (:synopsis "The lines (index text current?) of the panel for @kind")
  ;; #f while the lists are made; then at most panel-max lines, around the
  ;; item of the cursor, and the number of the others as a last element
  (and-with lists (panel-lists)
    (panel-lines lists kind)))

(define (panel-window lists kind limit)
  ;; the entries (index entry current?) of at most @limit items of the list
  ;; @kind around the item of the cursor, and the number of the others
  (let* ((all (list-filter (or (assoc-ref lists kind) '()) doc-entry-path))
         (n (length all))
         (cur (current-in all kind))
         (ci (or (and cur (list-find-index all (lambda (e) (eq? e cur)))) 0))
         (start (if (<= n limit) 0
                    (max 0 (min (- n limit) (- ci (quotient limit 2))))))
         (l (list-head (list-tail all start) (min n limit))))
    (cons (map (lambda (e i) (list i e (eq? e cur)))
               l (.. start (+ start (length l))))
          (- n (length l)))))

(define (panel-lines lists kind)
  (let* ((w (panel-window lists kind panel-max))
         (l (car w)))
    (rcons (map (lambda (x) (list (car x) (doc-entry-text (cadr x)) (caddr x)))
                l)
           (cdr w))))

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

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Typeset previews of the equations and the environments
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; The lists of equations and environments are shown as one small document
;; each, in a texmacs-input of the panel, typeset with the style, the
;; preamble and the initial environment of the buffer: for each item a
;; header (its kind and its own label), which goes to it when clicked (an
;; action), and its preview, without numbers: an equation as an unnumbered
;; display formula, an environment by the start of its body (its first
;; paragraph, cut after some text, without footnotes, labels, the numbers
;; of the items of lists and the numbered environments inside it). Only the
;; items around the one of the cursor are shown (typesetting costs), and
;; the document changes only when the lists or the item of the cursor do.

(define preview-max 40)        ; the items of a preview document
(define preview-budget 300)    ; the characters of text of a preview

(define (preview-markup t)
  ;; the stree of the tree @t, as a preview shows it
  (title-markup (pruned-stree t preview-budget)))

(define (row-formula t)
  ;; the cells of the row @t, one after the other
  (cons 'concat
        (append-map (lambda (c)
                      (if (and (tree-is? c 'cell) (> (tree-arity c) 0))
                          (list (preview-markup (tree-ref c 0)) " ")
                          '()))
                    (tree-children t))))

(define (first-paragraphs x)
  ;; the first paragraph of the stree @x (a body), and whether there is more
  (cond ((and (pair? x) (== (car x) 'document) (pair? (cdr x)))
         (cons (cadr x) (pair? (cddr x))))
        (else (cons x #f))))

(define (entry-preview e)
  ;; the preview of the entry @e (an equation or an environment)
  (let ((t (doc-entry-tree e)))
    (cond ((not (and (tree? t) (tree->path t))) "")
          ((== (doc-entry-tag e) 'row)
           `(equation* (document ,(row-formula t))))
          ((== (tree-arity t) 0) "")
          ((== (doc-entry-kind e) 'equation)
           `(equation* ,(preview-markup (tree-ref t :last))))
          (else
           (let* ((r (first-paragraphs (preview-markup (tree-ref t :last))))
                  (par (car r)))
             (if (or (cdr r) pruned-cut?) `(concat ,par " ...") par))))))

(define (entry-header e)
  (string-append (item-name e)
                 (with l (doc-entry-label e) (if l (string-append ", " l) ""))))

;; The look of the previews: a small header in a sans serif font, which
;; goes to the item, then the item itself, smaller than in the document;
;; a click on an item with a label inserts a reference to it at the cursor
;; of the document (eqref for an equation, reference for an environment),
;; on the others goes to the item too
(define preview-header-size "0.7")
(define preview-body-size "0.85")

(define (entry-ref-label e)
  ;; the label of an equation or an environment which a click inserts a
  ;; reference to
  (and (in? (doc-entry-kind e) '(equation environment)) (doc-entry-label e)))

(define (entry-ref-tag e)
  (if (== (doc-entry-kind e) 'equation) "eqref" "reference"))

(define (preview-go-command u win kind i)
  (string-append "(doc-navigate-go-from "
                 (object->string (url->string u)) " "
                 (object->string (url->string win)) " '"
                 (symbol->string kind) " "
                 (number->string i) ")"))

(define (preview-ref-command u win tag label)
  (string-append "(doc-navigate-insert-reference "
                 (object->string (url->string u)) " "
                 (object->string (url->string win)) " "
                 (object->string tag) " "
                 (object->string label) ")"))

(define (preview-body u win kind i e)
  ;; the item @e, smaller; a click on it inserts a reference to it, or goes
  ;; to it when it has no label. (An action is inline: a formula is a
  ;; display formula in it, centered; the text of an environment is its
  ;; first paragraph. In the colors of the document, not those of a link.)
  (let* ((p (entry-preview e))
         (l (entry-ref-label e))
         (cmd (if l (preview-ref-command u win (entry-ref-tag e) l)
                  (preview-go-command u win kind i)))
         (formula (and (pair? p) (== (car p) 'equation*) (cadr p))))
    (cond (formula
           `(with "font-size" ,preview-body-size "par-mode" "center"
                  "locus-color" "preserve"
              (document
                (action (math (with "math-display" "true" ,formula)) ,cmd))))
          ((== p "") p)
          (else
           `(with "font-size" ,preview-body-size "locus-color" "preserve"
              (action ,p ,cmd))))))

(define (preview-item u win kind x)
  ;; the item (index entry current?) @x of the preview document of the
  ;; buffer @u in the window @win
  (with (i e cur?) x
    (let* ((cmd (preview-go-command u win kind i))
           (head `(with "font-family" "ss" "font-size" ,preview-header-size
                    (action ,(entry-header e) ,cmd)))
           (head* (if cur? `(marked ,head) head)))
      (list head* (preview-body u win kind i e)))))

(define (preamble-paragraphs)
  ;; the paragraphs of the buffer which define its macros
  (with t (buffer-tree)
    (if (not (tree-is? t 'document)) '()
        (map (lambda (c)
               ;; (a preamble shown in the document is hidden in a preview)
               (if (tree-is? c 'show-preamble)
                   (cons 'hide-preamble (cdr (tree->stree c)))
                   (tree->stree c)))
             (list-filter (tree-children t)
                          (lambda (c)
                            (tree-in? c '(hide-preamble show-preamble
                                          assign))))))))

(define (preview-inits)
  ;; the initial environment of the buffer, but its page and view
  (with t (get-all-inits)
    (append-map (lambda (x)
                  (if (and (tree-is? x 'associate) (= (tree-arity x) 2)
                           (tree-atomic? (tree-ref x 0))
                           (not (string-starts? (tree->string (tree-ref x 0))
                                                "page-"))
                           (not (list-or
                                  (map (lambda (p)
                                         (string-starts?
                                           (tree->string (tree-ref x 0)) p))
                                       view-inits))))
                      (list (tree->string (tree-ref x 0))
                            (tree->stree (tree-ref x 1)))
                      '()))
                (if (tree-atomic? t) '() (tree-children t)))))

(define preview-cache (make-ahash-table))
  ;; kind -> (lists current style document): the document is made again
  ;; only for other lists, another item of the cursor or another style

(define (same-entries? a b)
  (and (== (length a) (length b))
       (list-and (map eq? a b))))

(tm-define (doc-navigate-preview-document kind . opt-win)
  (:synopsis "The preview document of the list @kind of the current buffer")
  ;; (body style more), or #f while the lists are made. It is made again
  ;; when the items of the list (those which are still in the buffer: the
  ;; places of the headers are those of doc-navigate-go-index), the item
  ;; of the cursor or the style change.
  (and-with lists (panel-lists)
    (let* ((win (if (null? opt-win) (current-window) (car opt-win)))
           (key (list (url->string win) kind))
           (alive (list-filter (or (assoc-ref lists kind) '()) doc-entry-path))
           (cur (current-in alive kind))
           (st (preview-style))
           (old (ahash-ref preview-cache key)))
      (if (and old (same-entries? (car old) alive) (eq? (cadr old) cur)
               (== (caddr old) st))
          (cadddr old)
          (with r (make-preview-document lists win kind)
            (ahash-set! preview-cache key (list alive cur (tree-copy st) r))
            r)))))

(define (make-preview-document lists win kind)
    (reset-starred!)
    (close-orphan-previews)
    (let* ((w (panel-window lists kind preview-max))
           (l (car w))
           (more (cdr w)))
      (let* ((u (current-buffer))
             (items (append-map (lambda (x) (preview-item u win kind x)) l))
             (body `(document ,@(preamble-paragraphs)
                              ,@(if (null? items) '("") items))))
        ;; (the page follows the width of the panel, without the room of a
        ;; scroll bar, the one of the editor of a preview takes none: the
        ;; page of a field of a resize has its default width otherwise)
        (list `(with ,@(preview-inits) "par-mode" "left" "par-first" "0fn"
                     "page-medium" "automatic" "scroll-bars" "false"
                     ,body)
              `(style ,(tree->stree (preview-style)))
              more))))

(define (preview-style)
  ;; the style of the buffer, with the Dark mode theme when the buffer is
  ;; shown in a dark theme without it: the Plain theme on a dark interface
  ;; (edit_typeset_rep::screen_style, not in the style of the buffer), so
  ;; that the previews are as dark as the document
  (let* ((st (get-style-tree))
         (l (if (tree-is? st 'tuple) (map tree->string (tree-children st)) '()))
         (dark? (== (get-env "adapt-dark-colors") "true")))
    (if (and dark? (nin? "dark-mode" l) (nin? "programmer" l)
             (tree-is? st 'tuple))
        (stree->tree `(tuple ,@l "dark-mode"))
        st)))

(tm-define (doc-navigate-insert-reference buffer win tag label)
  (:synopsis "Insert a reference @tag (eqref, reference) to @label in @buffer")
  (:secure #t)
  ;; (a click on an item of a preview, whose editor is then the current
  ;; one: the reference goes to the cursor of the document, in the window
  ;; of the panel: \\eqref{label} or \\ref{label} of LaTeX)
  (let ((u (name->buffer buffer))
        (w (list-find (window-list) (lambda (x) (== (url->string x) win)))))
    (when u
      (if (and w (== (window->buffer w) u))
          (window-focus w)
          (buffer-focus* u))
      (when (in? tag '("eqref" "reference"))
        (insert `(,(string->symbol tag) ,label)))
      (set-message `(concat "Inserted a reference to " (verbatim ,label))
                   "navigation panel"))))

(tm-define (doc-navigate-go-from buffer win kind i)
  (:synopsis "Go to the item @i of the list @kind of @buffer in the window @win")
  (:secure #t)
  ;; (a click in a preview, whose editor is then the current one: the
  ;; jump is in the window of the panel, also when another one shows the
  ;; buffer; the buffer and the window by their names among the open
  ;; ones: string->url would read a name with : or * as a list or a
  ;; pattern)
  (let ((u (name->buffer buffer))
        (w (list-find (window-list) (lambda (x) (== (url->string x) win)))))
    (when u
      (if (and w (== (window->buffer w) u))
          (window-focus w)
          (buffer-focus* u))
      ;; (the entry of the preview which was clicked, also when the lists
      ;; were dropped since)
      (let* ((old (ahash-ref preview-cache (list win kind)))
             (l (and old (car old)))
             (e (and l (< i (length l)) (list-ref l i))))
        (if (and e (doc-entry-path e))
            (doc-navigate-go e)
            (doc-navigate-go-index kind i))))))

(define (protect-preview win kind)
  ;; the editor of a preview cannot be edited (its content is set by the
  ;; panel all the same)
  (with u (preview-url win kind)
    (when (and (buffer-exists? u) (not (buffer-read-only? u)))
      (buffer-set-read-only u #t))))

(define (preview-url win kind)
  ;; (one editor per window and list: the panels of two windows show
  ;; their own buffers)
  (string->url (string-append "tmfs://aux/doc-navigate-"
                              (symbol->string kind) "-"
                              (window-suffix (url->string win)))))

(tm-define (doc-navigate-previews?)
  (:synopsis "Are the equations and the environments shown typeset?")
  ;; (the Qt interface; the others show the lines of text)
  (qt-gui?))

(define (close-orphan-previews)
  ;; close the editors of the previews of the windows which were closed
  (let ((wins (map (lambda (w) (url->string w)) (window-list))))
    (for (b (buffer-list))
      (with name (url->string b)
        (when (and (string-starts? name "tmfs://aux/doc-navigate-")
                   (not (list-or (map (lambda (w)
                                        (string-ends? name (window-suffix w)))
                                      wins))))
          (buffer-close b))))
    (for (k (map car (ahash-table->list preview-last)))
      (when (nin? (car k) wins)
        (ahash-remove! preview-last k)))))

(define (window-suffix w)
  (string-replace (string-replace w "/" "-") ":" "-"))

(define preview-last (make-ahash-table))   ; (win kind) -> (document . flip)

(define (preview-flip win kind r)
  ;; 0 or 1, which changes when the preview document @r changes
  ;; NOTE: the menus compare their expansions, in which the arguments of a
  ;; texmacs-input are the source of their procedures, always the same: an
  ;; invisible glue of 0 or 1 pixel makes the expansion change with the
  ;; document, so that the panel is made again
  (with old (ahash-ref preview-last (list (url->string win) kind))
    (if (and old (== (car old) r)) (cdr old)
        (with flip (if (and old (== (cdr old) 0)) 1 0)
          (ahash-set! preview-last (list (url->string win) kind) (cons r flip))
          flip))))

(tm-widget (doc-navigation-preview win kind)
  ;; (assuming, and not if, whose items are made also when it is false)
  (with r (begin (protect-preview win kind)
                 (doc-navigate-preview-document kind win))
    (assuming (not r)
      (text "Updating..."))
    (assuming r
      (glue #f #f 0 (preview-flip win kind r))
      (resize '("350px" "350px" "9999px") '("100px" "600px" "9999px")
        (texmacs-input (car r) (cadr r) (preview-url win kind)))
      (assuming (> (caddr r) 0)
        (text (eval (more-text (caddr r))))))))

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
    ;; (a part which scrolls and takes the height of the panel, below the
    ;; tabs which stay in view)
    (assuming (nnull? lines)
      (resize '("350px" "350px" "9999px") '("100px" "600px" "9999px")
        (scrollable
          (division "plain"
            (for (x lines)
              ;; (the item of the cursor in bold, on a background)
              (assuming (caddr x)
                (bold
                  (pressed
                    ((eval `(verbatim ,(cadr x)))
                     (doc-navigate-go-index kind (car x))))))
              (assuming (not (caddr x))
                ((eval `(verbatim ,(cadr x)))
                 (doc-navigate-go-index kind (car x)))))))))
    (if (> more 0)
        (text (eval (more-text more))))))

(tm-widget (doc-navigation-contents win)
  ;; NOTE: the side tools are made again whenever the menus are updated and
  ;; their expansion changed: only the list shown is expanded, from the
  ;; lists already made
  (with cur (doc-navigate-tab win)
    (division "section-tabs"
      (hlist
        (for (k panel-kinds)
          (assuming (== k cur)
            (class "section-active-tab"
              ((eval (tab-title k)) (doc-navigate-set-tab win k))))
          (assuming (!= k cur)
            ((eval (tab-title k)) (doc-navigate-set-tab win k))))
        >>>))
    ===
    (assuming (and (in? cur '(equation environment)) (doc-navigate-previews?))
      (dynamic (doc-navigation-preview win cur)))
    (assuming (not (and (in? cur '(equation environment))
                        (doc-navigate-previews?)))
      (dynamic (doc-navigation-list win cur)))))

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
