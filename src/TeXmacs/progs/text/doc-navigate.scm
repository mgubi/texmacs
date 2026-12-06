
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
;;           or a table has the number of the label which it makes for the
;;           table of contents or the list of figures, the other items the
;;           number of the label which the user put in them
;;   title   one line of text (the title, the caption, the formula, the
;;           first words of a theorem, the name of a label)
;;   tree    the tree of the item (it follows the edits until the lists
;;           are made again)
;;   refs    for a label, the number of references to it; #f otherwise
;;
;; The lists are made when the panel is first shown for a buffer, then again
;; at idle time after the buffer changes; the panel only reads them, so
;; that the menus, which are expanded after every change and cursor move,
;; stay fast.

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

(define (numbered-section? tag)
  (in? tag (section-tag-list)))

;; equations with one number, and those with a number per row
(define single-equation-tags '(equation multline))
(define row-equation-tags
  '(eqnarray align alignat flalign gather
    eqnarray* align* alignat* flalign* gather*))

(define (environment-tags)
  (numbered-unnumbered-append (enunciation-tag-list)))

(define (figure-tags)
  (numbered-unnumbered-append (figure-tag-list)))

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
(define walk-labels '())     ; the labels found, reversed: (name . target)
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

(define (make-walk-kinds)
  (with h (make-ahash-table)
    (for (tag reference-tags) (ahash-set! h tag 'reference))
    (for (tag single-equation-tags) (ahash-set! h tag 'equation))
    (for (tag row-equation-tags) (ahash-set! h tag 'rows))
    (for (tag (environment-tags)) (ahash-set! h tag 'environment))
    (for (tag (figure-tags)) (ahash-set! h tag 'figure))
    (for (tag (numbered-unnumbered-append (section-tag-list)))
      (ahash-set! h tag 'section))
    (ahash-set! h 'label 'label)
    h))

(define (walk x rp stack)
  ;; @x the stree at the reversed path @rp, @stack the open items (entries,
  ;; or the symbol section for a section, whose labels are not counted)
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
                 (when (and (vector? target) (not (doc-entry-number target)))
                   (entry-set-number! target (label-number name))))))
            ((== kind 'reference)
             (for (a (cdr x))
               (when (string? a)
                 (ahash-set! walk-refs a (+ 1 (or (ahash-ref walk-refs a) 0)))
                 (set! walk-ref-trees (cons (cons a rp) walk-ref-trees)))))
            ((== kind 'rows)
             (walk-rows x rp stack (not (starred? tag))))
            ((== kind 'section)
             (walk-children (cdr x) rp 0 (cons 'section stack)))
            (else
             (with e (open-item! kind tag (item-text (cAr x)) rp)
               (walk-children (cdr x) rp 0 (cons e stack))))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The numbers of the sections, the figures and the tables
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; A section, a figure and a table make a label auto-n for the table of
;; contents and the lists of figures and tables, whose reference holds the
;; number of the item at the last typesetting. The labels are found in
;; these lists (not in the index or the glossary, which may have many),
;; and their places (label->path) give the item.

(define (aux-page-labels t)
  (cond ((tree-atomic? t) '())
        ((and (tree-is? t 'pageref) (> (tree-arity t) 0)
              (tree-atomic? (tree-ref t 0)))
         (list (tree->string (tree-ref t 0))))
        (else (append-map aux-page-labels (tree-children t)))))

(define (list-aux? name)
  (not (or (string-starts? name "idx") (string-starts? name "gly")
           (string-starts? name "bib"))))

(define (auto-labels)
  (with l (append-map (lambda (name) (aux-page-labels (get-auxiliary name)))
                      (list-filter (list-auxiliaries) list-aux?))
    (list-remove-duplicates
      (list-filter l (lambda (s) (string-starts? s "auto-"))))))

(define (find-owner table p)
  ;; the item of @table whose path is the longest proper prefix of @p
  (and (pair? p)
       (with q (cDr p)
         (or (ahash-ref table q) (find-owner table q)))))

(define (number-by-auto-labels! entries)
  (with table (make-ahash-table)
    (for (e entries)
      (with p (doc-entry-path e)
        (when p (ahash-set! table p e))))
    (for (name (auto-labels))
      (with p (label->path name)
        (when (pair? p)
          (and-with e (find-owner table (rcons p 0))
            (when (not (doc-entry-number e))
              (entry-set-number! e (label-number name)))))))))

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

(define (label-target-kind target)
  (cond ((== target 'section) 'section)
        ((vector? target) (doc-entry-kind target))
        (else #f)))

(define (label-entries)
  (map (lambda (x)
         (with (name target rp) x
           (entry-new 'label 0
                      (or (and (vector? target) (doc-entry-tag target))
                          (and (== target 'section) 'section)
                          'label)
                      (label-number name) name (rpath->tree rp)
                      (or (ahash-ref walk-refs name) 0))))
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
                      (entry-new 'broken 0 'reference #f name
                                 (rpath->tree rp)
                                 (ahash-ref walk-refs name))))))
           (reverse walk-ref-trees))
      identity)))

(tm-define (doc-navigate-collect)
  (:synopsis "The lists of the items of the current buffer")
  ;; an association list kind -> entries, in the order of the document
  (set! walk-root (tree->path (buffer-tree)))
  (set! walk-items '())
  (set! walk-labels '())
  (set! walk-refs (make-ahash-table))
  (set! walk-ref-trees '())
  (set! walk-kinds (make-walk-kinds))
  (walk (tree->stree (buffer-tree)) '() '())
  (let* ((items (reverse walk-items))
         (sections (section-entries))
         (of-kind (lambda (k)
                    (list-filter items (lambda (e) (== (doc-entry-kind e) k)))))
         (figures (of-kind 'figure))
         (numbered-sections
          (list-filter sections
                       (lambda (e) (numbered-section? (doc-entry-tag e)))))
         (result
          (list (cons 'section sections)
                (cons 'equation (of-kind 'equation))
                (cons 'environment (of-kind 'environment))
                (cons 'figure figures)
                (cons 'label (append (label-entries) (broken-entries))))))
    (number-by-auto-labels!
      (append numbered-sections
              (list-filter figures
                           (lambda (e) (not (starred? (doc-entry-tag e)))))))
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

(define doc-lists (make-ahash-table))    ; buffer name -> lists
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
      (ahash-set! doc-lists key r)
      r)))

(tm-define (doc-navigate-cached? . opt-u)
  (:synopsis "Are the lists of a buffer (the current one by default) made?")
  (with u (if (null? opt-u) (current-buffer) (car opt-u))
    (and (ahash-ref doc-lists (buffer-key u)) #t)))

(tm-define (doc-navigate-lists)
  (:synopsis "The lists of the current buffer, made if there are none")
  (or (ahash-ref doc-lists (buffer-key (current-buffer)))
      (doc-navigate-update)))

(tm-define (doc-navigate-entries kind)
  (:synopsis "The entries of the kind @kind of the current buffer")
  ;; (the label list also holds the broken references)
  (with l (or (assoc-ref (doc-navigate-lists) kind) '())
    (list-filter l doc-entry-path)))

(tm-define (doc-navigate-current kind)
  (:synopsis "The entry of the kind @kind at the cursor or before it, or #f")
  ;; the last item which starts before the cursor (the section of the
  ;; cursor, the equation in which it is...)
  (let ((cp (cursor-path))
        (r #f))
    (for (e (doc-navigate-entries kind))
      (with p (doc-entry-path e)
        (when (and p (or (path-inf-eq? p cp) (list-starts? cp p)))
          (set! r e))))
    r))

(define (refresh-panels)
  (when (navigation-panel-shown?)
    (update-menus)))

(define (drop-lists name)
  (ahash-remove! doc-lists name)
  (ahash-remove! doc-pending name))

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

(define (panel-entries kind)
  (with l (doc-navigate-entries kind)
    (if (> (length l) panel-max) (list-head l panel-max) l)))

(define (panel-more kind)
  (max 0 (- (length (doc-navigate-entries kind)) panel-max)))

(define (more-text kind)
  (string-append (number->string (panel-more kind)) " "
                 (translate "more items")))

(define (panel-lines kind)
  ;; the lines (index text current?) of the panel
  (let* ((cur (doc-navigate-current kind))
         (l (panel-entries kind)))
    (map (lambda (e i) (list i (doc-entry-text e) (eq? e cur)))
         l (.. 0 (length l)))))

(tm-define (doc-navigate-go-index kind i)
  (:synopsis "Go to the item @i of the list @kind of the current buffer")
  ;; NOTE: the menus compare their expansions, in which the actions are
  ;; replaced by their source: the action of a line names its place in the
  ;; list, which is the same in the lists made again, not the entry
  (with l (doc-navigate-entries kind)
    (and (< i (length l))
         (doc-navigate-go (list-ref l i)))))

(tm-widget (doc-navigation-list win kind)
  (with lines (panel-lines kind)
    (if (null? lines)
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
    (if (> (panel-more kind) 0)
        (text (eval (more-text kind))))))

(tm-widget (doc-navigation-contents win)
  ;; NOTE: the side tools are made again whenever the menus are updated and
  ;; their expansion changed: the lists are only read here
  (tabs
    (tab (text "Contents")
      (dynamic (doc-navigation-list win 'section)))
    (tab (text "Equations")
      (dynamic (doc-navigation-list win 'equation)))
    (tab (text "Environments")
      (dynamic (doc-navigation-list win 'environment)))
    (tab (text "Figures")
      (dynamic (doc-navigation-list win 'figure)))
    (tab (text "Labels")
      (dynamic (doc-navigation-list win 'label)))))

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
