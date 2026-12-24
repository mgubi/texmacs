
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; MODULE      : doc-navigate-test.scm
;; DESCRIPTION : tests of the navigation panel of documents, without a window
;; COPYRIGHT   : (C) 2026  Massimiliano Gubinelli
;;
;; This software falls under the GNU general public license version 3 or later.
;; It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
;; in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; The lists of the navigation panel (text/doc-navigate.scm, #820): the
;; sections with their levels and numbers, the numbered equations (also the
;; rows of eqnarray), the theorems and the other environments, the figures,
;; the labels with their references and the broken references; the item of
;; the cursor; the jump to an item and the history of the cursor; and that
;; the document is not changed. The numbers come from the last typesetting,
;; which update-forced does here (those of the equations and environments
;; from the record of the typesetter, get-typeset-number).

(texmacs-module (check doc-navigate-test)
  (:use (check check-lib)
        (text doc-navigate)
        (utils library cursor)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Helpers
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (with-doc doc thunk)
  ;; run @thunk in a new buffer holding @doc, typeset, then close it; an
  ;; error counts as one failure
  (let* ((old (current-buffer))
         (u (new-buffer)))
    (switch-to-buffer* u)
    (buffer-set-body u (stree->tree doc))
    (update-forced)
    (with r (check-run thunk)
      (when (and (pair? r) (== (car r) 'error))
        (check-report #f "the group" (object->string r)))
      (doc-navigate-forget u)
      (buffer-close u)
      (check-restore-buffer old))))

(define (at . l)
  (append (buffer-path) l))

(define (rel p)
  (and p (list-tail p (length (buffer-path)))))

(define (entries kind)
  (doc-navigate-entries kind))

(define (column f kind)
  (map f (entries kind)))

(define (paths kind)
  (map (lambda (e) (rel (doc-entry-path e))) (entries kind)))

(define (find-entry kind title)
  (list-find (entries kind) (lambda (e) (== (doc-entry-title e) title))))

(define sample
  '(document
     (section "Intro")
     (concat "See " (eqref "eq-a") " and " (reference "thm-1") ".")
     (equation (document (concat "a=b" (label "eq-a"))))
     (subsection "Sub one")
     (theorem (document (concat (label "thm-1") "Every x.")))
     (equation* (document "c=d"))
     (section* "Unnumbered")
     (equation (document "e=f"))
     (big-figure "pic" (concat "A caption." (label "fig-1")))
     (section "Second")
     (lemma (document "Hello."))
     (eqnarray* (document (tformat (table
       (row (cell "x") (cell "=") (cell "y"))
       (row (cell "u") (cell "=") (cell (concat "v" (eq-number))))))))
     (concat "Broken " (reference "nowhere") ".")
     (concat (label "unused") "end")))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The lists
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (test-sections)
  (check-group "sections")
  (with-doc sample
    (lambda ()
      (check= (column doc-entry-title 'section)
              '("Intro" "Sub one" "Unnumbered" "Second"))
      (check= (column doc-entry-level 'section) '(0 1 0 0))
      (check= (column doc-entry-tag 'section)
              '(section subsection section* section))
      ;; the numbers of the typesetting; none for the unnumbered section
      (check= (column doc-entry-number 'section) '("1" "1.1" #f "2"))
      (check= (paths 'section) '((0) (3) (6) (9)))
      (check= (doc-entry-text (car (entries 'section))) "1  Intro")
      (check= (doc-entry-text (cadr (entries 'section))) "   1.1  Sub one"))))

(define (test-equations)
  (check-group "equations")
  (with-doc sample
    (lambda ()
      ;; the numbered equations and the numbered row of the eqnarray*; not
      ;; the equation*
      (check= (column doc-entry-title 'equation) '("a=b" "e=f" "u=v"))
      (check= (paths 'equation) '((2) (7) (11 0 0 0 1)))
      ;; the kind and the number given by the typesetter, the label, the
      ;; formula
      (check= (column doc-entry-number 'equation) '("1" "2" "3"))
      (check= (column doc-entry-label 'equation) '("eq-a" #f #f))
      (check= (doc-entry-text (car (entries 'equation)))
              "Equation (1), eq-a: a=b")
      (check= (doc-entry-text (cadr (entries 'equation))) "Equation (2): e=f"))))

(define (test-environments)
  (check-group "environments and figures")
  (with-doc sample
    (lambda ()
      (check= (column doc-entry-tag 'environment) '(theorem lemma))
      (check= (column doc-entry-title 'environment) '("Every x." "Hello."))
      (check= (column doc-entry-number 'environment) '("1" "2"))
      (check= (doc-entry-text (car (entries 'environment)))
              "Theorem 1, thm-1: Every x.")
      (check= (doc-entry-text (cadr (entries 'environment))) "Lemma 2: Hello.")
      (check= (column doc-entry-tag 'figure) '(big-figure))
      (check= (column doc-entry-title 'figure) '("A caption."))
      (check= (column doc-entry-number 'figure) '("1"))
      (check= (paths 'figure) '((8))))))

(define (test-labels)
  (check-group "labels")
  (with-doc sample
    (lambda ()
      ;; in the order of the document, with the broken references
      (check= (column doc-entry-title 'label)
              '("eq-a" "thm-1" "fig-1" "nowhere" "unused"))
      (check= (column doc-entry-kind 'label)
              '(label label label broken label))
      ;; where each label is, the number which its references show (for a
      ;; label outside of the items, that of the item before it), and how
      ;; often it is referred to
      (check= (column doc-entry-tag 'label)
              '(equation theorem big-figure reference label))
      (check= (column doc-entry-refs 'label) '(1 1 0 1 0))
      (check= (column doc-entry-number 'label) '("1" "1" "1" #f "3"))
      (check= (doc-entry-text (car (entries 'label)))
              "eq-a  [1]  Equation, 1 reference")
      (check= (doc-entry-text (list-ref (entries 'label) 4))
              "unused  [3]  not referred to")
      (check= (doc-entry-text (cadddr (entries 'label)))
              "nowhere  undefined label")
      ;; the label of the cursor: the last one before it, also a broken
      ;; reference
      (go-to (at 13 1 2))
      (check= (doc-entry-title (doc-navigate-current 'label)) "unused")
      (go-to (at 12 2 1))
      (check= (doc-entry-title (doc-navigate-current 'label)) "nowhere"))))

(define (test-private-helpers)
  (check-group "the helpers of the module")
  ;; sort-entries, which makes the list of the labels, is a private helper;
  ;; client-tmfs, loaded after it, tm-defines another sort-entries (of five
  ;; arguments), which must not replace it (Chez loaded doc-navigate.scm
  ;; from its source, in the environment of the tm-defined names, until it
  ;; was in src/Scheme/Chez/compile-inventory.scm)
  (module-provide '(client client-tmfs))
  (with-doc sample
    (lambda ()
      (check= (column doc-entry-title 'label)
              '("eq-a" "thm-1" "fig-1" "nowhere" "unused")))))

(define (test-unchanged)
  (check-group "the document is not changed")
  (with-doc sample
    (lambda ()
      (let ((before (tree->stree (buffer-tree)))
            (cp (cursor-path)))
        (doc-navigate-update)
        (check= (tree->stree (buffer-tree)) before)
        (check= (cursor-path) cp)
        (check-false (buffer-modified? (current-buffer)))))))

(define (test-empty)
  (check-group "a document without items")
  (with-doc '(document "Just text.")
    (lambda ()
      (for (k '(section equation environment figure label))
        (check= (entries k) '()))
      (check-false (doc-navigate-current 'section)))))

(define odd
  '(document
     (hide-preamble (document (new-theorem "claim" "Claim")))
     (chapter (concat "Chap" (label "ch")))
     (section "S")
     (paragraph "Para")
     (theorem* (document (concat (label "ts") "Star.")))
     (claim (document "My claim."))
     (big-table "tab" "A table.")
     (big-figure "pic" "No label.")
     (section (concat "Sym " "<alpha>"))))

;; A book: the label of a chapter title, a sectional level whose numbers
;; are not shown, a label in an unnumbered theorem, a theorem defined in
;; the preamble, figures and tables numbered by their lists, a symbol.
(define (test-odd)
  (check-group "other documents")
  (with-doc odd
    (lambda ()
      (set-main-style "book")
      ;; (the numbers of the new style, as after Document > Update)
      (update-forced)
      (generate-all-aux)
      (update-current-buffer)
      (update-forced)
      (doc-navigate-update)
      (check= (column doc-entry-title 'section) '("Chap" "S" "Para" "Sym <alpha>"))
      (check= (column doc-entry-number 'section) '("1" "1.1" #f "1.2"))
      (check= (column doc-entry-level 'section) '(0 1 4 1))
      (check= (column doc-entry-tag 'environment) '(theorem* claim))
      ;; (theorem* has no number)
      (check= (column doc-entry-number 'environment) '(#f "1.1"))
      (check= (doc-entry-text (cadr (entries 'environment)))
              "Claim 1.1: My claim.")
      (check= (column doc-entry-tag 'figure) '(big-table big-figure))
      (check= (column doc-entry-number 'figure) '("1.1" "1.1"))
      (check= (column doc-entry-text 'figure)
              '("Table 1.1: A table." "Figure 1.1: No label."))
      (check= (column doc-entry-title 'label) '("ch" "ts"))
      (check= (column doc-entry-tag 'label) '(chapter theorem*))
      (check= (car (column doc-entry-number 'label)) "1")
      (check= (doc-entry-text (car (entries 'label)))
              "ch  [1]  Chapter, not referred to"))))

;; What the walk leaves out or takes in: the bodies of macros in the
;; preamble, the citations of the bibliography, figures inside a figure,
;; an appendix of an article, a footnote in a title, a long title of Cork
;; symbols.
(define (cork n)
  ;; a title of @n Cyrillic letters, as Cork symbols
  (apply string-append (make-list n "<#43F>")))

(define article
  `(document
     (hide-preamble
       (document (assign "myfig" (macro "c" (big-figure "img" (arg "c"))))
                 (assign "mythm" (macro "b" (theorem (arg "b"))))))
     (section (concat "T" (footnote "fn")))
     (myfig "Alpha")
     (concat "See " (cite "knuth") ".")
     (equation (document "x=y"))
     (theorem (document (concat "T " (equation (document "u=v"))
                                " more" (label "thm"))))
     (section* (concat "Notes" (label "sn")))
     (big-figure (concat (small-figure "a" "cap a") (small-figure "b" "cap b"))
                 "Both")
     (section ,(cork 70))
     (appendix "App")
     (bib-list "1" (document (concat (label "bib-knuth") "Knuth.")))))

(define (test-walk)
  (check-group "what the lists hold")
  (with-doc article
    (lambda ()
      (update-forced)
      (doc-navigate-update)
      ;; nothing from the preamble
      (check= (column doc-entry-tag 'figure) '(big-figure small-figure small-figure))
      (check= (column doc-entry-tag 'environment) '(theorem))
      ;; the figures in a figure: theirs first, then the one around them
      (check= (column doc-entry-title 'figure) '("Both" "cap a" "cap b"))
      ;; (the numbers of the list of figures, which the macro myfig starts)
      (check= (column doc-entry-number 'figure) '("4" "3" "4"))
      ;; (the formula of an equation inside, without its number)
      (check= (column doc-entry-title 'environment) '("T  u=v  more"))
      (with e (list-find (entries 'label)
                         (lambda (e) (== (doc-entry-title e) "sn")))
        (check= (doc-entry-tag e) 'section*))
      ;; a citation refers to the label of the bibliography
      (with e (list-find (entries 'label)
                         (lambda (e) (== (doc-entry-title e) "bib-knuth")))
        (check= (and e (doc-entry-refs e)) 1))
      ;; the footnote is not in the title, and the section has its number
      (check= (doc-entry-text (car (entries 'section))) "1  T")
      ;; a long title is cut between two symbols
      (check= (doc-entry-title (caddr (entries 'section)))
              (string-append (cork 57) "..."))
      ;; the appendix of an article is at the level of the sections
      (check= (column doc-entry-tag 'section) '(section section* section appendix))
      (check= (column doc-entry-level 'section) '(0 0 0 0)))))

;; Titles with citations and footnotes, whose entries in the lists of
;; the document hold them expanded; the items of an enumeration in a
;; theorem; a picture in a remark.
(define cited
  '(document
     (section (concat "Related " (cite "a") " work"))
     (subsection (concat "On " (footnote "note") " one"))
     (subsection "Plain")
     (big-figure "a" (concat "Data from " (cite "a")))
     (big-figure "b" (concat "Data from " (cite "b")))
     (big-figure "c" (concat "Data from " (cite "c")))
     (big-figure "d" (concat "Data from " (cite "d")))
     (big-figure "e" "Plain one")
     (lemma (document "a"))
     (theorem (document "Main."
                        (enumerate (document (concat (item) "first" (label "it1"))))))
     (lemma (document (concat "See" (footnote (concat "fn" (label "fl"))))))
     (remark (document (concat "Picture " (image (tuple (raw-data "xxxx") "p.png")
                                                 "1cm" "" "" ""))))
     (section "Last")))

(define (test-cited)
  (check-group "titles with citations and footnotes")
  (with-doc cited
    (lambda ()
      (update-forced)
      (doc-navigate-update)
      (check= (column doc-entry-number 'section) '("1" "1.1" "1.2" "2"))
      (check= (column doc-entry-title 'section)
              '("Related [?] work" "On  one" "Plain" "Last"))
      (check= (column doc-entry-number 'figure) '("1" "2" "3" "4" "5"))
      (check= (column doc-entry-number 'environment) '("1" "2" "3" "4"))
      ;; (the items of the enumeration without their numbers)
      (check= (doc-entry-title (cadr (entries 'environment))) "Main. first")
      ;; the picture is not in the title
      (check= (doc-entry-title (cadddr (entries 'environment))) "Picture"))))

(define (count-sections n)
  (map (lambda (i) `(section ,(string-append "S" (number->string i))))
       (.. 1 (+ n 1))))

;; The numbers as the table of contents shows them: those of appendices,
;; and that of a section with a footnote (whose label has the number of the
;; footnote).
(define (test-toc-numbers)
  (check-group "the numbers of the table of contents")
  (with-doc `(document
               ,@(count-sections 11)
               (section (concat "Twelve" (footnote "fn") " end"))
               (appendix "Proofs")
               (subsection "Lemma")
               (appendix "Code")
               (appendix "Data"))
    (lambda ()
      (update-forced)
      (doc-navigate-update)
      (check= (list-tail (column doc-entry-number 'section) 10)
              '("11" "12" "A" "A.1" "B" "C"))
      (check= (doc-entry-text (list-ref (entries 'section) 11)) "12  Twelve end"))))

;; A style whose separator adds a point ("1."), and a level without
;; numbers whose title holds a space of the markup.
(define (test-toc-styles)
  (check-group "the numbers in other styles")
  (with-doc '(document
               (section "Intro")
               (subsection "Sub")
               (paragraph (concat "Proof" (space "1em") "of the claim"))
               (appendix "Proofs"))
    (lambda ()
      (update-forced)
      (doc-navigate-update)
      (check= (column doc-entry-number 'section) '("1" "1.1" #f "A"))
      (set-main-style "tmarticle")
      (update-forced)
      (generate-all-aux)
      (update-current-buffer)
      (update-forced)
      (doc-navigate-update)
      ;; (the entries show "1." and "Appendix A.")
      (check= (column doc-entry-number 'section) '("1" "1.1" #f "A"))
      (check= (doc-entry-text (car (entries 'section))) "1  Intro"))))

;; Titles made by macros (whose entries hold their expansion), and sections
;; which the lists do not show (inside a with) between the others: the
;; numbers are those of the document, or none, never those of other
;; sections.
(define (test-toc-gaps)
  (check-group "titles of macros and gaps in the contents")
  (with-doc `(document
               (section (concat (TeXmacs) " and more"))
               (paragraph (TeXmacs))
               (with "color" "blue"
                 (document ,@(count-sections 5)))
               ,@(map (lambda (s) `(section ,s))
                      '("alpha" "beta" "gamma" "delta" "epsilon" "zeta"
                        "eta" "theta" "iota" "kappa")))
    (lambda ()
      (update-forced)
      (doc-navigate-update)
      (check= (list-head (column doc-entry-number 'section) 2) '("1" #f))
      (with l (list-tail (column doc-entry-number 'section) 2)
        (check= (length l) 10)
        ;; each one its own number, or none
        (check-true
          (list-and (map (lambda (n i) (or (not n) (== n (number->string i))))
                         l (.. 7 17))))
        (check-true (list-or l))))))

;; The numbers after edits, before Document > Update: the entries of the
;; table of contents are those of the last full typesetting. An item has
;; the number of its own label (which its tag keeps), or none, never the
;; number of another item (a repeated title, a shift of the entries).
(define (no-wrong-numbers expected)
  ;; the numbers of the sections are @expected, or missing
  (with l (column doc-entry-number 'section)
    (and (== (length l) (length expected))
         (list-and (map (lambda (n x) (or (not n) (== n x))) l expected)))))

(define (test-stale-entries)
  (check-group "the numbers after edits")
  (with-doc '(document (section "Groups") "a" (subsection "Examples") "b"
                       (section "Rings") "c" (subsection "Examples") "d")
    (lambda ()
      (update-forced) (generate-all-aux) (update-current-buffer)
      (update-forced)
      (doc-navigate-update)
      (check= (column doc-entry-number 'section) '("1" "1.1" "2" "2.1"))
      ;; a new subsection with the same title in the first section
      (tree-insert! (buffer-tree) 4 '((subsection "Examples")))
      (update-forced) (apply-changes) (update-forced)
      (doc-navigate-update)
      (check-true (no-wrong-numbers '("1" "1.1" "1.2" "2" "2.1")))
      (check= (list-ref (column doc-entry-number 'section) 4) "2.1")))
  (with-doc '(document (section "Alpha") "a" (section "Beta") "b"
                       (section "Gamma") "c")
    (lambda ()
      (update-forced) (generate-all-aux) (update-current-buffer)
      (update-forced)
      ;; as many entries as sections, but shifted
      (tree-insert! (buffer-tree) 0 '((section* "Preface")))
      (tree-remove! (buffer-tree) 5 2)
      (update-forced) (apply-changes) (update-forced)
      (doc-navigate-update)
      (check-true (no-wrong-numbers '(#f "1" "2")))))
  (with-doc '(document (section "Intro") (with "color" "red" (section "Examples"))
                       (section "Examples") (section "Conclusion"))
    (lambda ()
      (update-forced)
      (doc-navigate-update)
      ;; (the section in the with is not listed: the others keep theirs)
      (check= (column doc-entry-number 'section) '("1" "3" "4")))))

;; The rows of a multi-line equation are equations with eq-number only.
;; No equation or environment has a number, also with labels (which may
;; have the number of something else: a footnote, an item, a macro).
(define (test-own-labels)
  (check-group "the own labels of equations and theorems")
  (with-doc '(document
               (assign "fn" (macro (footnote "m")))
               (equation (document (concat "z" (label "z"))))
               (align (document (tformat (table
                 (row (cell "xx") (cell (concat "=11" (label "a"))))
                 (row (cell "yy") (cell (concat "=22" (eq-number) (label "b"))))))))
               (theorem (document (concat "T" (label "t"))))
               (theorem (document (concat "S" (fn) (label "u"))))
               (lemma (document (enumerate (document (concat (item) "x"
                                                             (label "i"))))))
               (lemma (document (concat "Text" (footnote (concat "n" (label "f")))
                                        " see " (eqref "z") " and "
                                        (reference "t")))))
    (lambda ()
      (set-main-style "article")
      (update-forced)
      (doc-navigate-update)
      (check= (column doc-entry-title 'equation) '("z" "yy=22"))
      ;; (the numbers of the typesetter, which the labels of the items
      ;; show; not that of the footnote of the macro fn, nor of the item)
      (check= (column doc-entry-number 'equation) '("1" "2"))
      (check= (column doc-entry-number 'environment) '("1" "2" "3" "4"))
      (check= (map label-number '("z" "b" "t")) '("1" "2" "1"))
      (check= (map label-number '("u" "i" "f")) '("1" "1" "2"))
      (check= (column doc-entry-text 'equation)
              '("Equation (1), z: z" "Equation (2), b: yy=22"))
      ;; (the labels of an item of a list and of a footnote are not those
      ;; of the lemma, and a reference shows the name of its label)
      (check= (column doc-entry-text 'environment)
              '("Theorem 1, t: T" "Theorem 2: S" "Lemma 3: x"
                "Lemma 4: Text see z and t"))
      (check= (map doc-entry-tag
                   (list-filter (entries 'label)
                                (lambda (e) (in? (doc-entry-title e) '("i" "f")))))
              '(label label))
      ;; labels after something which numbers something else in an item
      ;; (a footnote, an inner equation or environment, a row before its
      ;; eq-number) are not the item's; a label in the heading of a
      ;; description is listed
      (with-doc '(document
                   (theorem (document (concat "A" (footnote "m") (label "p"))))
                   (theorem (document "B" (equation (document "x=y"))
                                      (concat "then" (label "q"))))
                   (theorem (document "C" (lemma (document "in"))
                                      (concat "then" (label "r"))))
                   (eqnarray* (document (tformat (table
                     (row (cell (concat "x" (label "s") (eq-number))))))))
                   (description (document
                     (concat (item* (concat "H" (label "h"))) "body"))))
        (lambda ()
          (update-forced)
          (doc-navigate-update)
          (check= (column doc-entry-label 'environment) '(#f #f #f #f))
          (check= (column doc-entry-label 'equation) '(#f #f))
          (check-true (in? "h" (column doc-entry-title 'label)))))
      ;; the own labels of common documents: after a matrix or a bold
      ;; letter in an equation, after the name of a theorem
      (with-doc '(document
                   (equation (document (concat (math-bf "x") "="
                                               (matrix (tformat (table (row (cell "1")))))
                                               (label "e"))))
                   (theorem (document (concat (dueto "Cauchy") (label "t")
                                              "Text"))))
        (lambda ()
          (update-forced)
          (doc-navigate-update)
          (check= (column doc-entry-label 'equation) '("e"))
          (check= (column doc-entry-label 'environment) '("t"))))
      ;; a long formula is cut
      (with s (doc-entry-title (car (entries 'equation)))
        (check-true (<= (string-length s) 40))))))

;; The numbers of the equations, rows and environments are those which the
;; typesetter gave to their nodes (get-typeset-number), the numbers which
;; the document shows: not those of a footnote, an item or a macro inside,
;; none for a starred item, those of the style and its packages.

(define (label-number name)
  ;; the number which the references to @name show (a concat of strings
  ;; with number-long-article)
  (with t (get-reference name)
    (and (tree-is? t 'tuple)
         (let flat ((x (tree->stree (tree-ref t 0))))
           (cond ((string? x) x)
                 ((func? x 'concat) (apply string-append (map flat (cdr x))))
                 (else "?"))))))

(define (test-typeset-numbers)
  (check-group "the numbers of the typesetter")
  (with-doc '(document
               (hide-preamble (document
                 (assign "theorem*" (macro "body" (theorem (arg "body"))))
                 (assign "myfn" (macro (footnote "n")))
                 (new-theorem "conj" "Conjecture")))
               (concat "a" (footnote "1") (footnote "2"))
               ;; a footnote in an equation, a macro with a footnote
               (equation (document (concat "x" (footnote (concat "f" (label "fa")))
                                           "=y" (label "ea"))))
               (equation (document (concat "u" (myfn) "=v" (label "eb"))))
               (equation* (document "w"))
               ;; theorem* made numbered by the document, and unnumbered
               ;; items
               (theorem (document (concat "T" (label "ta"))))
               (theorem* (document (concat "S" (label "tb"))))
               (lemma* (document "L"))
               (conj (document (concat "C" (label "tc"))))
               ;; the rows: numbered, unnumbered, numbered twice, on the
               ;; left
               (eqnarray* (document (tformat (table
                 (row (cell "a") (cell "=") (cell (concat "b" (eq-number) (label "ra"))))
                 (row (cell "c") (cell "=") (cell "d"))
                 (row (cell "e") (cell "=") (cell (concat "f" (eq-number) (eq-number))))
                 (row (cell (concat (leq-number) "g")) (cell "=") (cell (concat "h" (label "rb"))))))))
               (equation (document (concat "k" (label "ec")))))
    (lambda ()
      (set-main-style "article")
      (update-forced)
      (doc-navigate-update)
      (check= (column doc-entry-title 'equation) '("x=y" "u=v" "a=b" "e=f" "g=h" "k"))
      (check= (column doc-entry-number 'equation) '("1" "2" "3" #f "6" "7"))
      ;; (a label after a footnote has its number: the document shows (1)
      ;; at the first equation, and 3 at a reference to ea)
      (check= (map label-number '("fa" "ea" "eb")) '("3" "3" "4"))
      (check= (map label-number '("ra" "rb" "ec")) '("3" "6" "7"))
      (check= (column doc-entry-tag 'environment) '(theorem theorem* lemma* conj))
      (check= (column doc-entry-number 'environment) '("1" "2" #f "3"))
      (check= (map label-number '("ta" "tb" "tc")) '("1" "2" "3"))
      (check= (column doc-entry-text 'environment)
              '("Theorem 1, ta: T" "Theorem 2, tb: S" "Lemma: L"
                "Conjecture 3, tc: C"))))
  ;; numbered by section by a style package
  (with-doc '(document
               (section "One")
               (equation (document (concat "a" (label "e1"))))
               (section "Two")
               (theorem (document (concat "T" (label "t2"))))
               (equation (document (concat "b" (label "e2")))))
    (lambda ()
      (set-main-style "article")
      (add-style-package "number-long-article")
      (update-forced) (apply-changes) (update-forced) (apply-changes)
      (doc-navigate-update)
      (check= (column doc-entry-number 'equation) '("1.1" "2.1"))
      (check= (column doc-entry-number 'environment) '("2.1"))
      (check= (map label-number '("e1" "e2" "t2")) '("1.1" "2.1" "2.1")))))

(define (test-typeset-number-edits)
  (check-group "the numbers of the typesetter after edits")
  (with-doc '(document
               (equation (document (concat "a" (label "a"))))
               (theorem (document "T"))
               (equation (document (concat "b" (label "b"))))
               "end")
    (lambda ()
      (update-forced)
      (doc-navigate-update)
      (check= (column doc-entry-number 'equation) '("1" "2"))
      ;; an equation inserted before them: the others are renumbered
      (tree-insert! (buffer-tree) 0 (list (stree->tree '(equation (document "z")))))
      ;; (not typeset yet: the new one has no number)
      (check= (get-typeset-number (tree-ref (buffer-tree) 0)) (stree->tree ""))
      (update-forced)
      (doc-navigate-update)
      (check= (column doc-entry-title 'equation) '("z" "a" "b"))
      (check= (column doc-entry-number 'equation) '("1" "2" "3"))
      (check= (map label-number '("a" "b")) '("2" "3"))
      ;; an edit after them: the bridges of the equations are used again,
      ;; and their numbers are still there
      (tree-insert! (tree-ref (buffer-tree) 4) 3 "!")
      (update-forced)
      (doc-navigate-update)
      (check= (column doc-entry-number 'equation) '("1" "2" "3"))
      (check= (column doc-entry-number 'environment) '("1"))
      ;; the first one removed, and one made starred
      (tree-remove! (buffer-tree) 0 1)
      (tree-assign-node! (tree-ref (buffer-tree) 0) 'equation*)
      (update-forced)
      (doc-navigate-update)
      (check= (column doc-entry-title 'equation) '("b"))
      (check= (column doc-entry-number 'equation) '("1"))
      (check= (map label-number '("b")) '("1"))
      ;; (the document is the one of the edits, not changed by the lists)
      (check= (tree->stree (buffer-tree))
              '(document (equation* (document (concat "a" (label "a"))))
                         (theorem (document "T"))
                         (equation (document (concat "b" (label "b"))))
                         "end!")))))

(define (test-update)
  (check-group "Document > Update")
  (with-doc '(document (section "Alpha") "a" (section "Beta") "b")
    (lambda ()
      (set-main-style "article")
      (update-forced) (generate-all-aux) (update-current-buffer)
      (update-forced)
      (toggle-navigation-panel)
      (doc-navigate-update)
      ;; a section typed at the start
      (go-to (at 0 0 0))
      (go-start-line)
      (insert-return)
      (go-to (at 0 0))
      (make-section 'section)
      (insert "New")
      (update-forced) (apply-changes) (update-forced)
      (doc-navigate-update)
      (check-true (no-wrong-numbers '("1" "2" "3")))
      ;; what Document > Update does: no change of the tree, but new
      ;; numbers of the labels and new lists, for which the lists are made
      ;; again
      (with e (car (entries 'section))
        (renumber-auto-labels)
        (generate-all-aux)
        (update-current-buffer-keep)
        (update-forced)
        (check-false (eq? e (car (entries 'section)))))
      (check= (column doc-entry-number 'section) '("1" "2" "3"))
      (toggle-navigation-panel))))

;; A label in the title of a section has the number which its references
;; show; a tag of the lists which the document redefines stays in them.
(define (test-section-labels)
  (check-group "labels in section titles")
  (with-doc '(document
               (section (concat "A" (label "a")))
               (section (concat "B" (label "b"))))
    (lambda ()
      (set-main-style "article")
      (update-forced)
      (doc-navigate-update)
      (check= (column doc-entry-number 'label) '("1" "2"))
      (check= (column doc-entry-tag 'label) '(section section))))
  (with-doc '(document (assign "proposition"
                               (macro "body" (theorem (arg "body"))))
                       (theorem (document "t"))
                       (proposition (document (concat "p" (label "a"))))
                       (lemma (document "l")))
    (lambda ()
      (set-main-style "article")
      (update-forced)
      (doc-navigate-update)
      (check= (column doc-entry-tag 'environment) '(theorem proposition lemma))
      ;; (the proposition is the theorem of its macro, and shows its number)
      (check= (column doc-entry-number 'environment) '("1" "2" "3")))))

;; The typeset previews of the equations and the environments: one small
;; document per list, typeset with the style and the preamble of the
;; buffer: a header (the kind, the number and the own label) which goes to
;; the item, and the preview, without numbers; the item of the cursor
;; marked. The item is an action, which inserts a reference to it when it
;; has a label (eqref, reference) and goes to it otherwise; a formula is a
;; display formula in it.

(define (go-command? s)
  (and (string? s) (string-starts? s "(doc-navigate-go-from ")))

(define (all-forms x tag)
  ;; the forms of @x with the tag @tag, also inside one another
  (if (not (pair? x)) '()
      (append (if (== (car x) tag) (list x) '())
              (append-map (lambda (y) (all-forms y tag)) (cdr x)))))

(define (header-actions x)
  ;; the actions of the headers (in a sans serif font), which go to their
  ;; items
  (append-map (lambda (w) (forms-of (cdr w) 'action))
              (list-filter (all-forms x 'with)
                           (lambda (w) (== (cadr w) "font-family")))))

(define (body-actions x)
  ;; the actions of the items themselves
  (append-map (lambda (w) (forms-of (cdr w) 'action))
              (list-filter (all-forms x 'with)
                           (lambda (w) (and (== (cadr w) "font-size")
                                            (== (caddr w) "0.85"))))))

(define (formula-actions x)
  ;; the actions of the formulas: (action (math (with "math-display" "true"
  ;; formula)) command)
  (list-filter (forms-of x 'action)
               (lambda (a) (and (pair? (cadr a)) (== (car (cadr a)) 'math)))))

(define (formula-of a)
  (cAr (cadr (cadr a))))

(define (test-previews)
  (check-group "the typeset previews")
  (with-doc '(document
               (hide-preamble (document (assign "R" (macro "RR"))))
               (equation (document (concat (R) "=y" (label "e"))))
               (theorem (document (concat (label "t") "First " (R)
                                          (footnote "f") " see " (eqref "e"))
                                  "Second paragraph."))
               (eqnarray* (document (tformat (table
                 (row (cell "a") (cell "=") (cell (concat "b" (eq-number)))))))))
    (lambda ()
      (doc-navigate-update)
      (go-to (at 2 0 0 2))
      (let* ((eq (doc-navigate-preview-document 'equation))
             (env (doc-navigate-preview-document 'environment))
             (body (lambda (r) (cAr (car r)))))
        ;; the style and the preamble of the buffer
        (check= (cadr eq) `(style ,(tree->stree (get-style-tree))))
        (check= (cadr (body eq))
                '(hide-preamble (document (assign "R" (macro "RR")))))
        ;; the equations as unnumbered display formulas, with their headers
        (check= (map formula-of (formula-actions (body eq)))
                '((document (concat (R) "=y" ""))
                  (document (concat "a" " " "=" " " (concat "b" "") " "))))
        (check= (map cadr (header-actions (body eq)))
                '("Equation (1), e" "Equation (2)"))
        ;; a click on the formula of an equation with a label inserts a
        ;; reference to it, on the others goes to the equation
        (check= (map caddr (formula-actions (body eq)))
                (list (string-append "(doc-navigate-insert-reference "
                                     (object->string (url->string (current-buffer)))
                                     " "
                                     (object->string (url->string (current-window)))
                                     " \"eqref\" \"e\")")
                      (string-append "(doc-navigate-go-from "
                                     (object->string (url->string (current-buffer)))
                                     " "
                                     (object->string (url->string (current-window)))
                                     " 'equation 1)")))
        (check= (caddr (car (header-actions (body eq))))
                (string-append "(doc-navigate-go-from "
                               (object->string (url->string (current-buffer)))
                               " "
                               (object->string (url->string (current-window)))
                               " 'equation 0)"))
        ;; an environment by its first paragraph, without its footnote and
        ;; with the name of the label of a reference; the item of the
        ;; cursor marked
        (check= (cddr (body env))
                `((marked (with "font-family" "ss" "font-size" "0.7"
                            (action "Theorem 1, t"
                                    ,(string-append "(doc-navigate-go-from "
                                                    (object->string
                                                      (url->string (current-buffer)))
                                                    " "
                                                    (object->string
                                                      (url->string (current-window)))
                                                    " 'environment 0)"))))
                  (with "font-size" "0.85" "locus-color" "preserve"
                    (action (concat (concat "" "First " (R) "" " see " "e") " ...")
                            ,(string-append "(doc-navigate-insert-reference "
                                            (object->string
                                              (url->string (current-buffer)))
                                            " "
                                            (object->string
                                              (url->string (current-window)))
                                            " \"reference\" \"t\")")))))
        (check= (caddr eq) 0)
        ;; a click on a header: the item of the buffer named in it
        (doc-navigate-go-from (url->string (current-buffer))
                              (url->string (current-window)) 'equation 1)
        (check= (list-head (rel (cursor-path)) 5) '(3 0 0 0 0))
        (doc-navigate-go-from (url->string (current-buffer))
                              (url->string (current-window)) 'environment 0)
        (check= (list-head (rel (cursor-path)) 2) '(2 0))
        ;; a click on the formula of the equation with a label: a reference
        ;; to it at the cursor of the buffer
        (go-to (at 2 0 0 0))
        (doc-navigate-insert-reference (url->string (current-buffer))
                                       (url->string (current-window))
                                       "eqref" "e")
        (check= (map tree->stree (select (buffer-tree) '(:* eqref)))
                '((eqref "e") (eqref "e")))
        ;; and on the text of the theorem with a label: a reference to it
        (doc-navigate-insert-reference (url->string (current-buffer))
                                       (url->string (current-window))
                                       "reference" "t")
        (check= (map tree->stree (select (buffer-tree) '(:* reference)))
                '((reference "t")))
        ;; (only references)
        (doc-navigate-insert-reference (url->string (current-buffer))
                                       (url->string (current-window))
                                       "label" "x")
        (check= (length (select (buffer-tree) '(:* label))) 2))))
  ;; an empty item, an algorithm inside a lemma (no number), a long
  ;; paragraph cut between two Cork characters
  (with-doc `(document
               (hide-preamble (document (new-theorem "claim" "Claim")))
               (theorem (document (claim (document "inner"))
                                  (description (document
                                    (concat (item* "Term") "meaning")))))
               (lemma (document (algorithm (document "doit"))))
               (theorem)
               (remark (document (concat "Half " (math (frac "1" "2")))))
               (remark (document ,(string-append (make-string 297 #\a)
                                                 "<alpha>bcdef"))))
    (lambda ()
      (doc-navigate-update)
      (with body (cAr (car (doc-navigate-preview-document 'environment)))
        ;; (a theorem of the document inside, unnumbered; the term of a
        ;; description kept)
        (check= (length (header-actions body)) 6)
        ;; (the items without a label go to their place)
        (check-true (list-and (map (lambda (a) (go-command? (caddr a)))
                                   (body-actions body))))
        (check-true (pair? (forms-of body 'claim*)))
        (check= (forms-of body 'algorithm) '())
        (check-true (pair? (forms-of body 'algorithm*)))
        (check= (forms-of body 'claim) '())
        ;; (the starred forms of other macros have another meaning)
        (check= (forms-of body 'frac*) '())
        (check-true (pair? (forms-of body 'frac)))
        (with last (cadr (cAr (cAr body)))
          (check= last `(concat ,(string-append (make-string 297 #\a)
                                                  "<alpha>bc")
                                   " ...")))))))

;; In aps, table* is a macro of its own, and table (a primitive, which
;; next-table counts for big-table) keeps its form in a preview.
(define (test-preview-aps)
  (check-group "previews in aps")
  (with-doc '(document
               (equation (document (matrix (tformat (table (row (cell "1")
                                                                (cell "2"))))))))
    (lambda ()
      (set-main-style "aps")
      (update-forced)
      (doc-navigate-update)
      (with body (cAr (car (doc-navigate-preview-document 'equation)))
        (check= (forms-of body 'table*) '())
        (check-true (pair? (forms-of body 'table)))))))

;; The preview after an edit which removes an item, before the lists are
;; made again: its headers name the places of doc-navigate-go-index. A cut
;; leaves the attributes and the formats of tables whole; a preamble shown
;; in the document is hidden in the previews; the name which new-theorem
;; gives is the header.
(define (test-preview-edits)
  (check-group "previews after edits")
  (with-doc `(document
               (show-preamble (document (new-theorem "conj" "Conjecture")
                                        (new-algorithm "proc" "Procedure")))
               (equation (document "aa"))
               (equation (document "bb"))
               (equation (document "cc"))
               (conj (document (specified-proc (document "In.")
                                               (document "Out."))))
               (lemma (document
                       (concat ,(make-string 290 #\x)
                               (with "font-shape" "italic" "font-size" "1.2"
                                     "yyyyyyyyy")
                               (font-magnify "0.8" "zzzzzzzzzz"))
                       (tabular (tformat (cwith "1" "-1" "1" "-1" "cell-halign" "c")
                                         (table (row (cell "a") (cell "b"))))))))
    (lambda ()
      (doc-navigate-update)
      (go-to (at 6 0 0 0))
      (doc-navigate-preview-document 'equation)
      ;; the first equation removed: the second one is now the first (the
      ;; numbers changed: the lists are made again, as at idle time)
      (tree-remove! (buffer-tree) 1 1)
      (update-forced)
      (doc-navigate-update)
      (with body (cAr (car (doc-navigate-preview-document 'equation)))
        (check= (map formula-of (formula-actions body))
                '((document "bb") (document "cc"))))
      (doc-navigate-go-from (url->string (current-buffer))
                            (url->string (current-window)) 'equation 0)
      (check= (list-head (rel (cursor-path)) 1) '(1))
      (with body (cAr (car (doc-navigate-preview-document 'environment)))
        ;; (the preamble hidden, the name of the environment)
        (check= (forms-of body 'show-preamble) '())
        (check-true (pair? (forms-of body 'hide-preamble)))
        (check= (map cadr (header-actions body))
                ;; (the conjecture of a preamble which is shown is not
                ;; numbered, see test-typeset-numbers)
                '("Conjecture" "Lemma 1"))
        ;; (an algorithm of the document inside, unnumbered)
        (check-true (pair? (forms-of body 'specified-proc*)))
        ;; (the attributes of a with whole, the second paragraph left out)
        (with w (car (list-filter (all-forms body 'with)
                                  (lambda (w) (== (cadr w) "font-shape"))))
          (check= (list-head w 5) '(with "font-shape" "italic" "font-size" "1.2")))
        (check= (forms-of body 'tformat) '())
        ;; (an argument which is not text is not cut)
        (check= (map cadr (forms-of body 'font-magnify)) '("0.8")))
      ;; a click on a header after the lists were dropped (another window
      ;; showed the buffer): the entry of the preview
      (doc-navigate-preview-document 'equation)
      (doc-navigate-forget)
      (doc-navigate-go-from (url->string (current-buffer))
                            (url->string (current-window)) 'equation 1)
      (check= (list-head (rel (cursor-path)) 1) '(2))
      (check-true (string-starts? (doc-entry-text (car (entries 'environment)))
                                  "Conjecture")))))

(define (test-style-change)
  (check-group "a change of the style")
  (with-doc '(document (section "One") (lemma (document (concat "x" (label "l1")))))
    (lambda ()
      (update-forced)
      ;; (with the panel, a change keeps the lists until idle time)
      (toggle-navigation-panel)
      (check= (column doc-entry-number 'label) '("1"))
      (with old (get-style-tree)
        (add-style-package "number-long-article")
        ;; (the new style applied and typeset, as the editor does, then
        ;; what it does at idle time)
        (update-forced) (apply-changes) (update-forced) (apply-changes)
        (check-true (doc-navigate-cached?))
        (doc-navigate-refresh (url->string (current-buffer)))
        ;; (no change of the tree: the lists are made again for the style)
        (check= (column doc-entry-number 'label) '("1.1"))
        (set-style-tree old)
        (update-forced) (apply-changes))
      (toggle-navigation-panel))))

;; At most panel-max lines, around the item of the cursor.
(define (test-long)
  (check-group "a long list")
  (with-doc `(document
               ,@(map (lambda (i)
                        `(equation (document (concat "x" (label ,(string-append "e" (number->string i)))))))
                      (.. 0 450)))
    (lambda ()
      (update-forced)
      (doc-navigate-update)
      (with r (doc-navigate-panel-lines 'equation)
        (check= (length (cDr r)) 400)
        (check= (cAr r) 50)
        (check= (car (car (cDr r))) 0))
      (go-to (at 430 0 0 0))
      (with r (doc-navigate-panel-lines 'equation)
        (check= (car (car (cDr r))) 50)
        (check= (map car (list-filter (cDr r) caddr)) '(430))
        (check= (cadr (list-find (cDr r) caddr)) "Equation (431), e430: x")))))

;; With the panel shown, a change makes the lists out of date, and they
;; are made again at idle time (doc-navigate-refresh, which the suite calls).
(define (test-refresh)
  (check-group "the lists made again with the panel")
  (with-doc sample
    (lambda ()
      (toggle-navigation-panel)
      (check-true (navigation-panel-shown?))
      (tree-insert! (buffer-tree) 0 '((section "First")))
      (update-forced)
      (notify-buffer-changed (url->string (current-buffer)))
      (check-true (doc-navigate-cached?))
      ;; until then, the panel shows the former lists (not "Updating...")
      (check-true (pair? (doc-navigate-panel-lines 'section)))
      (check= (length (cDr (doc-navigate-panel-lines 'section))) 4)
      (doc-navigate-refresh (url->string (current-buffer)))
      (check= (column doc-entry-title 'section)
              '("First" "Intro" "Sub one" "Unnumbered" "Second"))
      (toggle-navigation-panel)
      (check-false (navigation-panel-shown?)))))

;; The same in a buffer whose name string->url would read as a list: a
;; name with a colon (a semicolon on Windows, where the drive of every name
;; was already one), whose windows were then not found, and the lists were
;; dropped at each change.
(define (test-refresh-odd-name)
  (check-group "the lists made again with the panel, in a file a:b.tm")
  (let* ((dir (url-append (url-temp-dir) "doc-navigate"))
         (u (url-append dir (system-literal->url
                              (if (or (os-mingw?) (os-win32?))
                                  "odd;name.tm" "odd:name.tm"))))
         (old (current-buffer)))
    (when (url-exists? u) (system-remove u))
    (when (not (url-exists? dir)) (system-mkdir dir))
    (with r (check-run
              (lambda ()
                (let ((b (new-buffer)))
                  (switch-to-buffer* b)
                  (buffer-set-body b (stree->tree sample))
                  (save-buffer-as u :overwrite)
                  (buffer-close u))
                (load-buffer u)
                (switch-to-buffer* u)
                (check= (url->string (current-buffer)) (url->string u))
                (update-forced)
                (toggle-navigation-panel)
                (check-true (navigation-panel-shown?))
                (doc-navigate-update)
                (tree-insert! (buffer-tree) 0 '((section "First")))
                (update-forced)
                (notify-buffer-changed (url->string (current-buffer)))
                (check-true (doc-navigate-cached?))
                ;; (the former lists until idle time)
                (check= (length (cDr (doc-navigate-panel-lines 'section))) 4)
                (doc-navigate-refresh (url->string (current-buffer)))
                (check= (length (entries 'section)) 5)
                (toggle-navigation-panel)
                (doc-navigate-forget u)
                (buffer-close u)))
      (when (and (pair? r) (== (car r) 'error))
        (check-report #f "the group" (object->string r))))
    (for (b (buffer-list))
      (when (== b u) (buffer-close b)))
    (check-restore-buffer old)
    (when (url-exists? u) (system-remove u))
    (system-rmdir dir)))

;; A file loaded again after it was closed has new trees: its lists are
;; made again, and closing forgets them.
(define (test-reopen)
  (check-group "a file closed and loaded again")
  (let* ((dir (url-append (url-temp-dir) "doc-navigate"))
         (u (url-append dir "reopen.tm"))
         (old (current-buffer)))
    (when (url-exists? u) (system-remove u))
    (when (not (url-exists? dir)) (system-mkdir dir))
    (with r (check-run
              (lambda ()
                (let ((b (new-buffer)))
                  (switch-to-buffer* b)
                  (buffer-set-body b (stree->tree sample))
                  (save-buffer-as u :overwrite)
                  (buffer-close u))
                (load-buffer u)
                (switch-to-buffer* u)
                (update-forced)
                (check= (length (entries 'section)) 4)
                (check-true (doc-navigate-cached? u))
                (buffer-close u)
                (check-false (doc-navigate-cached? u))
                (load-buffer u)
                (switch-to-buffer* u)
                (update-forced)
                (check= (column doc-entry-title 'section)
                        '("Intro" "Sub one" "Unnumbered" "Second"))
                (buffer-close u)))
      (when (and (pair? r) (== (car r) 'error))
        (check-report #f "the group" (object->string r))))
    (for (b (buffer-list))
      (when (== b u) (buffer-close b)))
    (check-restore-buffer old)
    (when (url-exists? u) (system-remove u))
    (system-rmdir dir)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The cursor and the jumps
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (test-current)
  (check-group "the item of the cursor")
  (with-doc sample
    (lambda ()
      (go-to (at 1 0 2))
      (check= (doc-entry-title (doc-navigate-current 'section)) "Intro")
      (check-false (doc-navigate-current 'equation))
      ;; inside the theorem: its subsection, and the theorem itself
      (go-to (at 4 0 0 3))
      (check= (doc-entry-title (doc-navigate-current 'section)) "Sub one")
      (check= (doc-entry-title (doc-navigate-current 'environment))
              "Every x.")
      ;; inside the second equation, after the unnumbered section
      (go-to (at 7 0 0 1))
      (check= (doc-entry-title (doc-navigate-current 'section)) "Unnumbered")
      (check= (doc-entry-title (doc-navigate-current 'equation)) "e=f"))))

(define (test-jumps)
  (check-group "jumps and the history")
  (with-doc sample
    (lambda ()
      (go-to (at 1 0 2))
      (let ((start (cursor-path)))
        ;; a section: the end of its title
        (check-true (doc-navigate-go (find-entry 'section "Second")))
        (check= (rel (cursor-path)) '(9 0 6))
        ;; an equation: the start of its body
        (check-true (doc-navigate-go (find-entry 'equation "e=f")))
        (check= (rel (cursor-path)) '(7 0 0 0))
        ;; a row of an eqnarray*: the start of its first cell
        (check-true (doc-navigate-go (find-entry 'equation "u=v")))
        (check= (list-head (rel (cursor-path)) 6) '(11 0 0 0 1 0))
        ;; a theorem, a figure (its caption), a label
        (check-true (doc-navigate-go (find-entry 'environment "Hello.")))
        (check= (rel (cursor-path)) '(10 0 0 0))
        (check-true (doc-navigate-go (find-entry 'figure "A caption.")))
        (check= (rel (cursor-path)) '(8 1 0 0))
        (check-true (doc-navigate-go (find-entry 'label "thm-1")))
        (check= (rel (cursor-path)) '(4 0 0 0 1))
        ;; back goes through the jumps to the start, forward again
        (cursor-history-backward)
        (check= (rel (cursor-path)) '(8 1 0 0))
        (for (i (.. 0 5)) (cursor-history-backward))
        (check= (cursor-path) start)
        (cursor-history-forward)
        (check= (rel (cursor-path)) '(9 0 6))
        ;; the action of a line of the panel: the place in the list
        (check-true (doc-navigate-go-index 'section 0))
        (check= (rel (cursor-path)) '(0 0 5))
        (check-false (doc-navigate-go-index 'section 10))))))

(define (test-edits)
  (check-group "the lists after an edit")
  (with-doc sample
    (lambda ()
      (with e (find-entry 'section "Second")
        (doc-navigate-entries 'section)
        ;; a removed item is left out until the lists are made again
        (tree-remove! (buffer-tree) 9 1)
        (update-forced)
        (check-false (doc-entry-path e))
        (check= (column doc-entry-title 'section)
                '("Intro" "Sub one" "Unnumbered"))
        (check-false (doc-navigate-go e))
        ;; an inserted one comes with the lists made again
        (tree-insert! (buffer-tree) 0 '((chapter "New")))
        (update-forced)
        (doc-navigate-update)
        (check= (column doc-entry-title 'section)
                '("New" "Intro" "Sub one" "Unnumbered"))
        (check= (column doc-entry-level 'section) '(0 1 2 1))))))

;; The editor calls notify-buffer-changed with the name of the buffer after
;; an edit (without a window it does not, so the suite calls it): without a
;; panel the lists are forgotten, and made again when they are read.
(define (test-changes)
  (check-group "the lists after a change")
  (with-doc sample
    (lambda ()
      (doc-navigate-entries 'section)
      (check-true (doc-navigate-cached?))
      (tree-insert! (buffer-tree) 0 '((section "First")))
      (update-forced)
      (notify-buffer-changed (url->string (current-buffer)))
      (check-false (doc-navigate-cached?))
      (check= (column doc-entry-title 'section)
              '("First" "Intro" "Sub one" "Unnumbered" "Second"))
      (check-true (doc-navigate-cached?)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The panel
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (labels-of x)
  ;; the verbatim labels of the expanded menu @x
  (cond ((not (pair? x)) '())
        ((and (== (car x) 'verbatim) (pair? (cdr x)) (string? (cadr x)))
         (list (cadr x)))
        (else (append-map labels-of x))))

(define (forms-of x tag)
  (cond ((not (pair? x)) '())
        ((== (car x) tag) (list x))
        (else (append-map (lambda (y) (forms-of y tag)) x))))

(define (bold-items x)
  (cond ((not (pair? x)) '())
        ((and (== (car x) 'style) (pair? (cdr x)) (== (cadr x) 128)) (list x))
        (else (append-map bold-items x))))

(define (test-panel)
  (check-group "the panel")
  (with-doc sample
    (lambda ()
      (go-to (at 4 0 0 3))
      (doc-navigate-entries 'section)
      (let* ((win (current-window))
             (old (doc-navigate-tab win))
             (expand (lambda ()
                       (menu-expand '(dynamic (doc-navigation-contents
                                                (current-window)))))))
        (doc-navigate-set-tab win 'section)
        (with x (expand)
          ;; the bar of the lists, then the sections
          (check= (labels-of x)
                  '("1  Intro" "   1.1  Sub one" "Unnumbered" "2  Second"))
          ;; the item of the cursor is in bold, the list shown is the
          ;; active tab of the bar
          (check= (labels-of (bold-items x)) '("   1.1  Sub one"))
          (check-true (pair? (bold-items x)))
          (check= (map cadr (forms-of x 'class)) '("section-active-tab"))
          ;; the same panel expands to the same menu: the side tools are
          ;; not made again at each update (the name of a class was a
          ;; procedure, a new one at each expansion)
          (check-true (== x (expand))))
        (check= (map cadr (cDr (doc-navigate-panel-lines 'equation)))
                '("Equation (1), eq-a: a=b" "Equation (2): e=f"
                  "Equation (3): u=v"))
        (check= (cAr (doc-navigate-panel-lines 'equation)) 0)
        ;; only the list shown is expanded
        (doc-navigate-set-tab win 'environment)
        (check= (doc-navigate-tab win) 'environment)
        (with x (expand)
          (if (doc-navigate-previews?)
              ;; (one typeset document, which follows the cursor)
              (begin
                (check-true (pair? (forms-of x 'texmacs-input)))
                (go-to (at 10 0 0 0))
                (check-false (== x (expand))))
              (begin
                (check= (labels-of x)
                        '("Theorem 1, thm-1: Every x." "Lemma 2: Hello."))
                (check= (labels-of (bold-items x))
                        '("Theorem 1, thm-1: Every x.")))))
        ;; while the lists are made again: no lines, and no error
        (doc-navigate-forget)
        (doc-navigate-set-tab win 'section)
        (with x (expand)
          (check= (labels-of x) '()))
        (doc-navigate-set-tab win old))
      (check-false (navigation-panel-shown?)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Running the tests
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(tm-define (doc-navigate-test-failures)
  (:synopsis "Run the tests of the navigation panel")
  (check-suite "doc-navigate")
  (test-sections)
  (test-equations)
  (test-environments)
  (test-labels)
  (test-private-helpers)
  (test-unchanged)
  (test-empty)
  (test-odd)
  (test-walk)
  (test-cited)
  (test-style-change)
  (test-toc-numbers)
  (test-toc-styles)
  (test-toc-gaps)
  (test-stale-entries)
  (test-own-labels)
  (test-typeset-numbers)
  (test-typeset-number-edits)
  (test-update)
  (test-section-labels)
  (test-long)
  (test-refresh)
  (test-refresh-odd-name)
  (test-reopen)
  (test-current)
  (test-jumps)
  (test-edits)
  (test-changes)
  (test-previews)
  (test-preview-aps)
  (test-preview-edits)
  (test-panel)
  (check-end))
