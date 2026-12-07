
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
(tm-define (doc-entry-title e) (vector-ref e 4))
(tm-define (doc-entry-tree e) (vector-ref e 5))
(tm-define (doc-entry-refs e) (vector-ref e 6))
(define (entry-set-number! e n) (vector-set! e 3 n))
(define (entry-set-refs! e n) (vector-set! e 6 n))

(tm-define (doc-entry-path e)
  (:synopsis "The path of the item of the entry @e, #f if it was removed")
  (with t (doc-entry-tree e)
    (and (tree? t) (tree->path t))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Text of the items
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define title-max 60)

(define (shorten s)
  (if (<= (string-length s) title-max) s
      (string-append (substring s 0 (- title-max 3)) "...")))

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

(define (item-text x)
  ;; one line of text for the markup @x (an stree)
  (catch #t
    (lambda ()
      (shorten (or (and-with s (plain-text x) (title-trim s))
                   (texmacs->title-string x))))
    (lambda args "")))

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

(define (number-string t)
  ;; the number in a reference (tuple number page), as text
  (and (tree? t) (tree-is? t 'tuple) (> (tree-arity t) 0)
       (with s (item-text (tree->stree (tree-ref t 0)))
         (and (!= s "") s))))

(define (label-number name)
  (number-string (get-reference name)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The kinds of items
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (starred? tag) (symbol-ends? tag '*))
(define (unstarred tag) (if (starred? tag) (symbol-drop-right tag 1) tag))

(define (section-level tag)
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

(define new-environment-tags '(new-theorem new-remark new-exercise))

(define (document-new-tags body)
  ;; the environments (new-theorem, new-remark, new-exercise) and the
  ;; figures (new-figure) defined in the preamble of the document @body (an
  ;; stree): its first paragraphs, also inside hide-preamble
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
    (if (and (pair? body) (== (car body) 'document))
        (for-each scan (list-head (cdr body) (min 20 (length (cdr body))))))
    (cons envs figs)))

(define (environment-tags extra)
  (numbered-unnumbered-append (append (enunciation-tag-list) extra)))

(define (figure-tags extra)
  (numbered-unnumbered-append (append (figure-tag-list) extra)))

(define reference-tags '(reference eqref pageref))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Walking the document
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; The walk goes over the stree of the buffer once, with the reversed path
;; of each node; the items are made with their trees. Labels are given to
;; the innermost item which contains them (an equation in a theorem takes
;; the labels of the equation).

(define walk-root '())       ; the path of the buffer
(define walk-items '())      ; the items found, reversed
(define walk-labels '())     ; the labels found, reversed: (name target rp)
(define walk-refs #f)        ; name -> number of references
(define walk-ref-trees '())  ; the references, reversed: (name . rpath)

(define (rpath->tree rp)
  (path->tree (append walk-root (reverse rp))))

(define (has-tag? x tag)
  (and (pair? x)
       (or (== (car x) tag)
           (list-or (map (lambda (y) (has-tag? y tag)) (cdr x))))))

(define (open-item! kind tag title rp)
  (with e (entry-new kind 0 tag #f title (rpath->tree rp) #f)
    (set! walk-items (cons e walk-items))
    e))

(define (walk-children l rp i stack)
  (when (pair? l)
    (walk (car l) (cons i rp) stack)
    (walk-children (cdr l) rp (+ i 1) stack)))

(define (without-numbers x)
  ;; the markup @x without the tags which number a row (whose text would
  ;; be a number counted again outside of the document)
  (cond ((not (pair? x)) x)
        ((in? (car x) '(eq-number nonumber)) "")
        (else (cons (car x) (map without-numbers (cdr x))))))

(define (walk-rows x rp stack numbered?)
  ;; the rows of a multi-line equation: each is an item when it is numbered
  (cond ((not (pair? x)) (noop))
        ((== (car x) 'row)
         (if (or (and numbered? (not (has-tag? x 'nonumber)))
                 (has-tag? x 'eq-number))
             (with e (open-item! 'equation 'row
                                 (item-text (without-numbers x)) rp)
               (walk-children (cdr x) rp 0 (cons e stack)))
             (walk-children (cdr x) rp 0 stack)))
        (else
          (let loop ((l (cdr x)) (i 0))
            (when (pair? l)
              (walk-rows (car l) (cons i rp) stack numbered?)
              (loop (cdr l) (+ i 1)))))))

(define walk-kinds #f)        ; tag -> the kind of item it makes

(define (make-walk-kinds new-tags)
  (with h (make-ahash-table)
    (for (tag reference-tags) (ahash-set! h tag 'reference))
    (for (tag single-equation-tags) (ahash-set! h tag 'equation))
    (for (tag row-equation-tags) (ahash-set! h tag 'rows))
    (for (tag (environment-tags (car new-tags)))
      (ahash-set! h tag 'environment))
    (for (tag (figure-tags (cdr new-tags))) (ahash-set! h tag 'figure))
    (for (tag (numbered-unnumbered-append (section-tag-list)))
      (ahash-set! h tag 'section))
    (ahash-set! h 'label 'label)
    h))

(define (walk x rp stack)
  ;; @x the stree at the reversed path @rp, @stack the open items (entries,
  ;; or (section tag) for a section, whose number comes from elsewhere)
  (when (pair? x)
    (let* ((tag (car x))
           (kind (and (symbol? tag) (ahash-ref walk-kinds tag))))
      (cond ((not kind) (walk-children (cdr x) rp 0 stack))
            ((== kind 'label)
             (when (and (pair? (cdr x)) (string? (cadr x)))
               (let* ((name (cadr x))
                      (target (and (pair? stack) (car stack))))
                 (set! walk-labels
                       (cons (list name target rp) walk-labels))
                 (when (and (vector? target) (not (doc-entry-number target))
                            (not (starred? (doc-entry-tag target))))
                   (entry-set-number! target (label-number name))))))
            ((== kind 'reference)
             (for (a (cdr x))
               (when (string? a)
                 (ahash-set! walk-refs a (+ 1 (or (ahash-ref walk-refs a) 0)))
                 (set! walk-ref-trees (cons (cons a rp) walk-ref-trees)))))
            ((== kind 'rows)
             (walk-rows x rp stack (not (starred? tag))))
            ((== kind 'section)
             (walk-children (cdr x) rp 0 (cons (list 'section tag) stack)))
            (else
             (with e (open-item! kind tag (item-text (cAr x)) rp)
               (walk-children (cdr x) rp 0 (cons e stack))))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The numbers of the sections, the figures and the tables
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; A section, a figure and a table write an entry into the table of
;; contents or the list of figures or tables (the auxiliary data of the
;; last typesetting, in the order of the document), with a label auto-n
;; whose reference holds the number of the item. The entries are paired
;; with the items in their order, each with the next entry whose text
;; holds the text of its title or caption; an item which finds none within
;; a few entries keeps no number, and the next ones go on from where the
;; last pairing was. A section takes the number only when its entry starts
;; with it: a level whose numbers are not shown (paragraph) has no number
;; in the table of contents either.

(define flat-skip
  ;; the tags whose arguments are not text (or are the dots and the page
  ;; of an entry of the table of contents)
  '(label pageref reference eqref hidden-binding quote
    space hspace vspace vspace* htab datoms macro arg no-break))

(define (flat-text x)
  ;; the strings of the stree @x which are text, as they follow each other
  (cond ((string? x) x)
        ((not (pair? x)) "")
        ((in? (car x) flat-skip) "")
        ((== (car x) 'with) (flat-text (cAr x)))
        (else (apply string-append (map flat-text (cdr x))))))

(define (page-label x)
  ;; the name of the first pageref of the stree @x
  (cond ((not (pair? x)) #f)
        ((and (== (car x) 'pageref) (pair? (cdr x)) (string? (cadr x)))
         (cadr x))
        (else (list-or (map page-label (cdr x))))))

(define (aux-entries name)
  ;; the entries (text . label) of the list @name of the auxiliary data
  (with t (tree->stree (get-auxiliary name))
    (if (not (and (pair? t) (== (car t) 'document))) '()
        (list-filter
          (map (lambda (x)
                 (and-with lab (page-label x) (cons (flat-text x) lab)))
               (cdr t))
          identity))))

(define pair-lookahead 4)

(define (pair-entries! items aux key number-ok?)
  ;; give the items the numbers of the entries @aux, paired in their order
  (let loop ((items items) (aux aux))
    (when (and (pair? items) (pair? aux))
      (let* ((e (car items))
             (k (key e))
             (found (let search ((l aux) (i 0))
                      (cond ((or (null? l) (>= i pair-lookahead)) #f)
                            ((>= (string-search-forwards k 0 (caar l)) 0) l)
                            (else (search (cdr l) (+ i 1)))))))
        (if (not found)
            (loop (cdr items) aux)
            (let ((n (label-number (cdar found))))
              (when (and n (not (doc-entry-number e))
                         (not (starred? (doc-entry-tag e)))
                         (number-ok? (caar found) n))
                (entry-set-number! e n))
              (loop (cdr items) (cdr found))))))))

(define (entry-key e)
  (with t (doc-entry-tree e)
    (if (and (tree? t) (tree-compound? t))
        (flat-text (tree->stree (tree-ref t (if (== (doc-entry-kind e) 'section)
                                               0
                                               (- (tree-arity t) 1)))))
        "")))

(define (number-sections! sections)
  (pair-entries! (list-filter sections
                              (lambda (e) (section-level (doc-entry-tag e))))
                 (aux-entries "toc") entry-key
                 (lambda (text n) (string-starts? text n))))

(define (figure-list-name tag)
  ;; big-figure -> figure, small-table* -> table
  (let* ((s (symbol->string (unstarred tag))))
    (cond ((string-starts? s "big-") (string-drop s 4))
          ((string-starts? s "small-") (string-drop s 6))
          (else s))))

(define (number-figures! figures)
  (for (name (list-remove-duplicates
               (map (lambda (e) (figure-list-name (doc-entry-tag e))) figures)))
    (pair-entries! (list-filter figures
                                (lambda (e)
                                  (== (figure-list-name (doc-entry-tag e))
                                      name)))
                   (aux-entries name) entry-key
                   (lambda (text n) #t))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Making the lists
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (section-title t)
  ;; (the plain titles without the export to text, see item-text)
  (if (and (section-level (tree-label t)) (> (tree-arity t) 0))
      (item-text (tree->stree (tree-ref t 0)))
      (shorten (tm/section-get-title-string t #f))))

(define (section-entries)
  (let* ((l (list-filter (tree-search-sections (buffer-tree)) tree->path))
         (levels (list-filter (map (lambda (t) (section-level (tree-label t)))
                                   l)
                              identity))
         (top (if (null? levels) 0 (apply min levels))))
    (map (lambda (t)
           (let* ((tag (tree-label t))
                  (lev (section-level tag)))
             (entry-new 'section (if lev (max 0 (- lev top)) 0) tag #f
                        (section-title t)
                        t #f)))
         l)))

(define (label-entries)
  (map (lambda (x)
         (with (name target rp) x
           (let ((tag (cond ((vector? target) (doc-entry-tag target))
                            ((pair? target) (cadr target))
                            (else 'label)))
                 (starred (and (vector? target)
                               (starred? (doc-entry-tag target)))))
             (cons rp
                   (entry-new 'label 0 tag
                              (and (not starred) (label-number name))
                              name (rpath->tree rp)
                              (or (ahash-ref walk-refs name) 0))))))
       (reverse walk-labels)))

(define (broken-entries)
  (let ((defined (make-ahash-table))
        (seen (make-ahash-table)))
    (for (x walk-labels) (ahash-set! defined (car x) #t))
    (list-filter
      (map (lambda (x)
             (with (name . rp) x
               (and (not (ahash-ref defined name))
                    (not (string-starts? name "auto-"))
                    (not (ahash-ref seen name))
                    ;; a label of another file of the project, or one
                    ;; given by set-reference, is not broken
                    (not (tree-is? (get-reference name) 'tuple))
                    (begin
                      (ahash-set! seen name #t)
                      (cons rp (entry-new 'broken 0 'reference #f name
                                          (rpath->tree rp)
                                          (ahash-ref walk-refs name)))))))
           (reverse walk-ref-trees))
      identity)))

(define (rpath<? a b)
  ;; the order of the document, for reversed paths
  (let loop ((a (reverse a)) (b (reverse b)))
    (cond ((null? a) (pair? b))
          ((null? b) #f)
          ((< (car a) (car b)) #t)
          ((> (car a) (car b)) #f)
          (else (loop (cdr a) (cdr b))))))

(define (by-position l)
  ;; the entries of the pairs (rpath . entry) @l, in the order of the
  ;; document
  (map cdr (sort l (lambda (x y) (rpath<? (car x) (car y))))))

(tm-define (doc-navigate-collect)
  (:synopsis "The lists of the items of the current buffer")
  ;; an association list kind -> entries, in the order of the document
  (set! walk-root (tree->path (buffer-tree)))
  (set! walk-items '())
  (set! walk-labels '())
  (set! walk-refs (make-ahash-table))
  (set! walk-ref-trees '())
  (with body (tree->stree (buffer-tree))
    (set! walk-kinds (make-walk-kinds (document-new-tags body)))
    (walk body '() '()))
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
                (cons 'label (by-position (append (label-entries)
                                                  (broken-entries)))))))
    (number-sections! sections)
    (number-figures! figures)
    ;; the unnumbered items have no number (a label in them refers to the
    ;; number of an item around them)
    (for (e (append sections (of-kind 'environment) figures))
      (when (starred? (doc-entry-tag e))
        (entry-set-number! e #f)))
    (set! walk-items '())
    (set! walk-labels '())
    (set! walk-refs #f)
    (set! walk-ref-trees '())
    result))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The lists of the buffers
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define doc-lists (make-ahash-table))    ; buffer name -> (root . lists)
(define doc-pending (make-ahash-table))  ; buffer name -> #t when out of date

(define (buffer-key u) (url->string u))

(define last-cost 0)         ; the time the last lists took, in ms

(define (idle-delay)
  ;; the pause in the typing after which the lists are made again: longer
  ;; for a long document, so that they do not slow down the typing
  (max 500 (* 5 last-cost)))

(tm-define (doc-navigate-update)
  (:synopsis "Make the lists of the current buffer again")
  (let ((key (buffer-key (current-buffer)))
        (start (texmacs-time)))
    (ahash-remove! doc-pending key)
    (with r (doc-navigate-collect)
      (set! last-cost (- (texmacs-time) start))
      ;; (with the tree of the buffer, which a buffer loaded again replaces)
      (ahash-set! doc-lists key (cons (buffer-tree) r))
      r)))

(define (cached-lists)
  ;; the lists of the current buffer, or #f if there are none or they are
  ;; those of a former tree of the buffer
  (and-with x (ahash-ref doc-lists (buffer-key (current-buffer)))
    (and (tree->path (car x))
         (== (tree->path (car x)) (tree->path (buffer-tree)))
         (cdr x))))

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
  (ahash-remove! doc-pending name))

(tm-define (notify-buffer-closed name)
  (former name)
  (drop-lists (if (url? name) (url->string name) name)))

(tm-define (notify-buffer-changed name)
  (former name)
  (when (and (ahash-ref doc-lists name) (not (ahash-ref doc-pending name)))
    (if (not (navigation-panel-shown?))
        ;; (made again when the panel is shown)
        (drop-lists name)
        (begin
          (ahash-set! doc-pending name #t)
          (delayed
            (:idle (idle-delay))
            (cond ((not (ahash-ref doc-pending name)) (noop))
                  ((and (== (buffer-key (current-buffer)) name)
                        (navigation-panel-shown?))
                   (doc-navigate-update)
                   (refresh-panels))
                  ;; another buffer, or no panel: the lists are made again
                  ;; when they are shown
                  (else (drop-lists name))))))))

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
;; panel shows the first ones, a filter field is left for later.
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
  ;; #f while the lists are made; then the first panel-max lines, and the
  ;; number of the others as a last element
  (and-with lists (panel-lists)
    (let* ((all (list-filter (or (assoc-ref lists kind) '()) doc-entry-path))
           (n (length all))
           (l (if (> n panel-max) (list-head all panel-max) all))
           (cur (current-in l kind)))
      (rcons (map (lambda (e i) (list i (doc-entry-text e) (eq? e cur)))
                  l (.. 0 (length l)))
             (max 0 (- n panel-max))))))

(tm-define (doc-navigate-go-index kind i)
  (:synopsis "Go to the item @i of the list @kind of the current buffer")
  ;; NOTE: the menus compare their expansions, in which the actions are
  ;; replaced by their source: the action of a line names its place in the
  ;; list, which is the same in the lists made again, not the entry
  (with l (doc-navigate-entries kind)
    (and (< i (length l))
         (doc-navigate-go (list-ref l i)))))

(define (more-text n)
  (string-append (number->string n) " " (translate "more items")))

(tm-widget (doc-navigation-list win kind)
  (with r (doc-navigate-panel-lines kind)
    (if (not r)
        (text "Updating..."))
    (if (and r (null? (cDr r)))
        (text "None"))
    (if r
        (division "plain"
          (for (x (cDr r))
            (assuming (caddr x)
              (bold
                ((eval `(verbatim ,(cadr x)))
                 (doc-navigate-go-index kind (car x)))))
            (assuming (not (caddr x))
              ((eval `(verbatim ,(cadr x)))
               (doc-navigate-go-index kind (car x))))))
        (if (> (cAr r) 0)
            (text (eval (more-text (cAr r))))))))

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
