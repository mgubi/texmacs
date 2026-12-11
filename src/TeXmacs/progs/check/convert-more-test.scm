;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; MODULE      : convert-more-test.scm
;; DESCRIPTION : tests of the conversions not covered by formats-test
;; COPYRIGHT   : (C) 2026  Massimiliano Gubinelli
;;
;; This software falls under the GNU general public license version 3 or later.
;; It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
;; in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; The conversions which latex-test, formats-test and the old regtests
;; (htmltm, xmltm, tmhtml, tmmltm, mathtm, ...) leave out:
;;
;;   - MathML: the export texmacs->mathml (tmmath.scm), MathML inside HTML
;;     (texmacs->html:mathml), the import of MathML in HTML (mathtm.scm) and
;;     the round trip;
;;   - the XML parser (parse-xml) on entities, CDATA, comments, processing
;;     instructions and namespaces, and the XML names and character data of
;;     TMML (tm->xml-name, tm->xml-cdata, ...);
;;   - the encodings of the C++ converter tables (converter.cpp): Cork <->
;;     UTF-8 on the whole Cork table and on the symbols of TeXmacs (Greek,
;;     mathematics, characters without a Cork form written <#xxxx>), the
;;     HTML entities, the LaTeX accents, T2A for Cyrillic, iconv, the source
;;     code encoding and the guess of the encoding of a text;
;;   - the images: the format of a file, the size of small generated PNG,
;;     GIF, JPEG, PNM, SVG and EPS files (image->psdoc), the converters of
;;     init-images.scm, and those which need an external tool when it is
;;     there (ps2pdf, rsvg-convert);
;;   - the source code formats of the plugins (cpp, julia, java, scala,
;;     json, csv, python, scilab, mathemagix, caas, scheme) and the registry
;;     of all the formats;
;;   - the C++ parsers of Coq vernacular and JSON, the compressed trees and
;;     their tables (freed after each request of AI or LanguageTool);
;;   - the serializations (tm, stm, tmml, stree) of the control characters
;;     and of a document of 2000 paragraphs, each in at most 20 times the
;;     time of 250 paragraphs (a conversion which does not scale).
;;
;; Strings of TeXmacs trees are Cork-encoded: "\xe9" is e acute in Cork,
;; "\xc3\xa9" the same in UTF-8. Expected UTF-8 strings are built by u8
;; from their code points. The files go to the directory convert-more of
;; the temporary directory, removed at the start and at the end.

(texmacs-module (check convert-more-test)
  (:use (check check-lib)
        (convert mathml tmmath)
        (convert html tmhtml)
        (convert html htmlout)
        (convert latex texout)
        (convert latex latex-tools)
        (convert rewrite tmtm-brackets)
        (tools spell spell-lantool)
        (tools ai ai-translate)
        (dynamic fold-edit)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Helpers
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (st x) (if (tree? x) (tree->stree x) x))

(define (export s fm . opts)
  (apply convert (cons* (stree->tree s) "texmacs-tree" fm opts)))

(define (import s fm . opts)
  (st (apply convert (cons* s fm "texmacs-tree" opts))))

(define (tmfile body)
  `(document (TeXmacs ,(texmacs-version)) (style "generic") (body ,body)))

(define (u8-1 n)
  ;; the UTF-8 encoding of the code point @n
  (define (b x) (integer->char x))
  (define (cont x) (b (+ #x80 (remainder x 64))))
  (cond ((< n #x80) (string (b n)))
        ((< n #x800) (string (b (+ #xC0 (quotient n 64))) (cont n)))
        ((< n #x10000)
         (string (b (+ #xE0 (quotient n 4096))) (cont (quotient n 64)) (cont n)))
        (else
         (string (b (+ #xF0 (quotient n 262144))) (cont (quotient n 4096))
                 (cont (quotient n 64)) (cont n)))))

(define (u8 . l) (apply string-append (map u8-1 l)))

(define (cork . l) (list->string (map integer->char l)))

(define (temp-dir) (url-append (url-temp-dir) "convert-more"))

(define (run-group thunk)
  ;; an error in a group counts as one failure and does not stop the suite
  (with r (check-run thunk)
    (when (and (pair? r) (== (car r) 'error))
      (check-report #f "the group" (object->string r)))))

(define (read-table name)
  ;; the entries of the encoding table langs/encoding/@name.scm
  (let* ((u (string->url (string-append "$TEXMACS_PATH/langs/encoding/"
                                        name ".scm")))
         (port (open-input-string (string-load u))))
    (let loop ((acc '()))
      (with x (read port)
        (if (eof-object? x) (reverse acc) (loop (cons x acc)))))))

(define (hex-code s)
  ;; "#3B1" -> 945, #f for anything else ("#25#18", "<alpha>")
  (and (string? s) (string-starts? s "#") (> (string-length s) 1)
       (with h (substring s 1 (string-length s))
         (and (not (string-index h #\#)) (string->number h 16)))))

(define (ms . l)
  ;; MathML in HTML, as the export writes it
  (string-append "<math xmlns=\"http://www.w3.org/1998/Math/MathML\">"
                 (apply string-append l) "</math>"))

(define (html-math s)
  (export s "html-snippet" (cons "texmacs->html:mathml" "on")))

(define (mathml-import . l)
  (import (apply ms l) "html-snippet"))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; MathML export
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; texmacs->mathml takes math content and gives a MathML tree with the m:
;; prefix: identifiers mi, numbers mn, operators mo (the symbols in UTF-8),
;; scripts msub/msup/msubsup/mmultiscripts, mfrac, msqrt/mroot, accents
;; mover/munder, tables mtable, and with mstyle.
(define (test-mathml-export)
  (check-group "mathml export")
  (check= (texmacs->mathml "x") '(m:mi "x"))
  (check= (texmacs->mathml "x+1") '(m:mrow (m:mi "x") (m:mo "+") (m:mn "1")))
  (check= (texmacs->mathml "123") '(m:mn "123"))
  (check= (texmacs->mathml "") '(m:mrow))
  (check= (texmacs->mathml '(concat "sin" "x")) '(m:mrow (m:mi "sin") (m:mi "x")))
  ;; a decimal number is one mn; a point which is not between digits is not
  ;; part of the number
  (check= (texmacs->mathml "12.5") '(m:mn "12.5"))
  (check= (texmacs->mathml "x=0.25") '(m:mrow (m:mi "x") (m:mo "=") (m:mn "0.25")))
  (check= (texmacs->mathml "1.2.3") '(m:mrow (m:mn "1.2") (m:mi ".") (m:mn "3")))
  (check= (texmacs->mathml "2.") '(m:mrow (m:mn "2") (m:mi ".")))
  (check= (texmacs->mathml '(concat "x" (rsup "2"))) '(m:msup (m:mi "x") (m:mn "2")))
  (check= (texmacs->mathml '(concat "x" (rsub "i"))) '(m:msub (m:mi "x") (m:mi "i")))
  (check= (texmacs->mathml '(concat "x" (rsub "i") (rsup "2")))
          '(m:msubsup (m:mi "x") (m:mi "i") (m:mn "2")))
  (check= (texmacs->mathml '(concat (lsub "a") "x"))
          '(m:mmultiscripts (m:mi "x") (m:mprescripts) (m:mi "a") (m:none)))
  (check= (texmacs->mathml '(concat "x" (rprime "'"))) '(m:msup (m:mi "x") (m:mi "'")))
  (check= (texmacs->mathml '(frac "a" "b")) '(m:mfrac (m:mi "a") (m:mi "b")))
  (check= (texmacs->mathml '(sqrt "x")) '(m:msqrt (m:mi "x")))
  (check= (texmacs->mathml '(sqrt "x" "3")) '(m:mroot (m:mi "x") (m:mn "3")))
  (check= (texmacs->mathml '(frac (concat "x" (rsup "2")) (sqrt "y")))
          '(m:mfrac (m:msup (m:mi "x") (m:mn "2")) (m:msqrt (m:mi "y"))))
  ;; the symbols: letters are identifiers, relations and operators mo
  (check= (texmacs->mathml "<alpha>+<beta>")
          `(m:mrow (m:mi ,(u8 #x3B1)) (m:mo "+") (m:mi ,(u8 #x3B2))))
  (check= (texmacs->mathml "<leq><infty>")
          `(m:mrow (m:mo ,(u8 #x2264)) (m:mi ,(u8 #x221E))))
  (check= (texmacs->mathml "<cdot>") `(m:mo ,(u8 #x22C5)))
  (check= (texmacs->mathml "<#2A01>") `(m:mi ,(u8 #x2A01)))
  (check= (texmacs->mathml "<mathe>") '(m:mn "e"))
  (check= (texmacs->mathml "<up-d>") '(m:mo "d"))
  ;; the big operators and their limits
  (check= (texmacs->mathml '(concat "<sum>" (rsub "i") (rsup "n")))
          `(m:msubsup (m:mo ,(u8 #x2211)) (m:mi "i") (m:mi "n")))
  (check= (texmacs->mathml '(concat "a" (big "sum") "b"))
          '(m:mrow (m:mi "a") (m:mo "&Sum;") (m:mi "b")))
  (check= (texmacs->mathml '(big-around "<sum>" "x"))
          '(m:mrow (m:mo "&Sum;") (m:mi "x")))
  ;; the big uplus of the documents made before is pluscup (#1078)
  (check= (texmacs->mathml '(big "uplus")) (texmacs->mathml '(big "pluscup")))
  ;; (and the import of what it gives, which the table is read for)
  (check-true (string-occurs? "(big \"pluscup\")"
                (object->string
                  (convert (string-append "<html><body><p>F <math><munder>"
                             "<mo>&UnionPlus;</mo><mi>i</mi></munder>"
                             "<mi>A</mi></math>.</p></body></html>")
                           "html-document" "texmacs-stree"))))
  ;; brackets
  (check= (texmacs->mathml '(concat (left "(") "x" (right ")")))
          '(m:mrow (m:mo (@ (form "prefix")) "(") (m:mi "x")
                   (m:mo (@ (form "postfix")) ")")))
  (check= (texmacs->mathml '(around "(" "x" ")"))
          '(m:mrow (m:mo "(") (m:mi "x") (m:mo ")")))
  (check= (texmacs->mathml '(surround "(" ")" "x"))
          '(m:mrow (m:mo "(") (m:mi "x") (m:mo ")")))
  ;; accents, above, below, negation, arrows with text
  (check= (texmacs->mathml '(wide "x" "^")) '(m:mover (m:mi "x") (m:mo "&Hat;")))
  (check= (texmacs->mathml '(wide "x" "<bar>"))
          '(m:mover (m:mi "x") (m:mo "&OverBar;")))
  (check= (texmacs->mathml '(wide* "x" "<bar>"))
          '(m:munder (m:mi "x") (m:mo "&OverBar;")))
  (check= (texmacs->mathml '(above "x" "y")) '(m:mover (m:mi "x") (m:mi "y")))
  (check= (texmacs->mathml '(below "x" "y")) '(m:munder (m:mi "x") (m:mi "y")))
  (check= (texmacs->mathml '(neg "="))
          '(m:menclose (@ (notation "updiagonalstrike")) (m:mo "=")))
  (with arrow `(m:mo (@ (stretchy "true")) ,(u8 #x2192))
    (check= (texmacs->mathml '(long-arrow "<rubber-rightarrow>" "f"))
            `(m:mover ,arrow (m:mi "f")))
    (check= (texmacs->mathml '(long-arrow "<rubber-rightarrow>" "" "g"))
            `(m:munder ,arrow (m:mi "g")))
    (check= (texmacs->mathml '(long-arrow "<rubber-rightarrow>" "f" "g"))
            `(m:munderover ,arrow (m:mi "g") (m:mi "f"))))
  ;; tables: the column alignments come from the cwith
  (check= (texmacs->mathml '(tformat (cwith "1" "-1" "1" "1" "cell-halign" "r")
                                     (table (row (cell "a") (cell "b")))))
          '(m:mtable (@ (columnalign "right left"))
                     (m:mtr (m:mtd (m:mi "a")) (m:mtd (m:mi "b")))))
  (check= (texmacs->mathml '(tformat (table (row (cell "a")) (row (cell "1")))))
          '(m:mtable (@ (columnalign "left"))
                     (m:mtr (m:mtd (m:mi "a"))) (m:mtr (m:mtd (m:mn "1")))))
  ;; a table without tformat
  (check= (texmacs->mathml '(table (row (cell "a"))))
          '(m:mtable (@ (columnalign "left")) (m:mtr (m:mtd (m:mi "a")))))
  (check= (texmacs->mathml '(table (row (cell "a") (cell "b")) (row (cell "1") (cell "2"))))
          '(m:mtable (@ (columnalign "left left"))
                     (m:mtr (m:mtd (m:mi "a")) (m:mtd (m:mi "b")))
                     (m:mtr (m:mtd (m:mn "1")) (m:mtd (m:mn "2")))))
  ;; with: the color, the series, the text mode
  (check= (texmacs->mathml '(with "color" "red" "x"))
          '(m:mstyle (@ (mathcolor "red")) (m:mi "x")))
  (check= (texmacs->mathml '(with "math-font-series" "bold" "x"))
          '(m:mstyle (@ (mathvariant "bold")) (m:mi "x")))
  (check= (texmacs->mathml '(with "math-display" "true" "x"))
          '(m:mstyle (@ (displaystyle "true")) (m:mi "x")))
  (check= (texmacs->mathml '(with "mode" "text" "if")) '(m:mtext "if"))
  ;; the spaces at the ends of a text are kept by no-break spaces
  (check= (texmacs->mathml '(with "mode" "text" "hi there "))
          '(m:mtext "hi there &#xA0;"))
  (check= (texmacs->mathml '(with "mode" "text" " a")) '(m:mtext "&#xA0; a"))
  (check= (texmacs->mathml '(rigid "x")) '(m:mrow (m:mi "x")))
  (check= (texmacs->mathml '(document "a" "b")) '(m:mrow (m:mi "a") (m:mi "b")))
  ;; the tags which are not primitives give nothing
  (check= (texmacs->mathml '(foo "x")) "")
  (check= (texmacs->mathml '(text "ab")) ""))

;; With texmacs->html:mathml, the mathematics of an HTML export is MathML in
;; the namespace of MathML, inline in the text.
(define (test-mathml-html)
  (check-group "mathml in html")
  (check= (html-math '(with "mode" "math" (frac "a" "b")))
          (ms "<mfrac><mi>a</mi><mi>b</mi></mfrac>"))
  (check= (html-math '(concat "Let " (with "mode" "math" "x") " be."))
          (string-append "Let " (ms "<mi>x</mi>") " be."))
  (check= (html-math '(with "mode" "math" (concat "<alpha><leq>2" (rsub "i"))))
          (ms "<mrow><mi>" (u8 #x3B1) "</mi><mo>" (u8 #x2264)
              "</mo><msub><mn>2</mn><mi>i</mi></msub></mrow>"))
  (check= (html-math '(with "mode" "math"
                        (concat "x" (rsup "2") "+" (sqrt "y" "3"))))
          (ms "<mrow><msup><mi>x</mi><mn>2</mn></msup><mo>+</mo>"
              "<mroot><mi>y</mi><mn>3</mn></mroot></mrow>"))
  (check= (html-math '(with "mode" "math" (tformat (table (row (cell "a") (cell "b"))))))
          (ms "<mtable columnalign=\"left left\">\n  <mtr>\n"
              "    <mtd><mi>a</mi></mtd>\n    <mtd><mi>b</mi></mtd>\n"
              "  </mtr>\n</mtable>"))
  ;; without the option, there is no MathML
  (check-false (string-occurs? "<math" (export '(with "mode" "math" (frac "a" "b"))
                                               "html-snippet"
                                               (cons "texmacs->html:mathml" "off"))))
  (with s (export (tmfile '(document (with "mode" "math" (frac "a" "b"))))
                  "html-document" (cons "texmacs->html:mathml" "on"))
    (check-true (string-occurs? (ms "<mfrac><mi>a</mi><mi>b</mi></mfrac>") s)))
  (check-group "raw html")
  ;; the html tag keeps its markup (written <less>, <gtr>) and gives its
  ;; characters in UTF-8, <alpha> and Cork ones included
  (check= (export '(specific "html" "<less>b<gtr>x<alpha><less>/b<gtr>")
                  "html-snippet")
          (string-append "<b>x" (u8 #x3B1) "</b>"))
  (check= (export `(specific "html" ,(string-append "a" (cork 233) "<less>br/<gtr>"))
                  "html-snippet")
          (string-append "a" (u8 #xE9) "<br/>")))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Labels inside formulas in HTML
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (occurrences what s)
  (let loop ((pos 0) (n 0))
    (with i (string-search-forwards what pos s)
      (if (< i 0) n (loop (+ i (string-length what)) (+ n 1))))))

(define sample-number 0)

(define (with-sample-buffer body thunk)
  ;; @thunk applied to @body loaded in a buffer of its own, from a file of
  ;; its own (a name never used before: no stale file cache), then closed
  (set! sample-number (+ sample-number 1))
  (let* ((name (string-append "sample-" (number->string sample-number)))
         (tm (url-append (temp-dir) (string-append name ".tm")))
         (old (current-buffer))
         (before (buffer-list)))
    (string-save (serialize-texmacs
                  (stree->tree `(document (TeXmacs ,(texmacs-version))
                                          (style "article") (body ,body))))
                 tm)
    (load-buffer tm :strict)
    (with r (thunk name)
      (for (b (buffer-list))
        (when (nin? b before)
          (buffer-pretend-saved b)
          (buffer-close b)))
      (check-restore-buffer old)
      r)))

(define (html-of-buffer body . opts)
  ;; the HTML of a document as File > Export makes it for the labels: the
  ;; macros of the style are expanded by the editor (html-expand), then
  ;; converted
  (with-sample-buffer body
    (lambda (name)
      (apply convert (cons* (html-expand (buffer-tree))
                            "texmacs-tree" "html-snippet" opts)))))

(define (with-converter-options opts thunk)
  ;; the export of a buffer takes the options of the converters from the
  ;; preferences: they are set in memory only (not saved), as the
  ;; preferences dialog would set them, then restored exactly
  (let* ((olds (map (lambda (p)
                      (list (car p) (cpp-has-preference? (car p))
                            (get-preference (car p))))
                    opts)))
    (for (p opts)
      (cpp-set-preference (car p) (cdr p))
      (notify-preference (car p)))
    (with r (check-run thunk)
      (for (o olds)
        (if (cadr o)
            (cpp-set-preference (car o) (caddr o))
            (cpp-reset-preference (car o)))
        (notify-preference (car o)))
      r)))

(define (html-export-of-buffer body . opts)
  ;; the HTML file of a document exported as by File > Export > Html:
  ;; buffer-export (exec_html on the view, attach_data, the converter of
  ;; html files, with current-save-target set to the file)
  (with-sample-buffer body
    (lambda (name)
      (let ((html (url-append (temp-dir) (string-append name ".html")))
            (source current-save-source)
            (target current-save-target))
        (with-converter-options opts
          (lambda ()
            (export-buffer-main (current-buffer) html "html"
                                (list :overwrite))))
        (set! current-save-source source)
        (set! current-save-target target)
        (if (url-exists? html) (string-load html) "")))))

;; a file included from another directory is expanded where it is, as it
;; is typeset: its heading and its theorem are numbered with the rest (#781);
;; a nested include resolves against the main document, as for the
;; typesetter (base_file_name)
(define (test-html-include)
  (check-group "html export: included files")
  (let* ((dir (url-append (temp-dir) "inc781"))
         (save (lambda (u body)
                 (string-save
                  (serialize-texmacs
                   (stree->tree `(document (TeXmacs ,(texmacs-version))
                                           (style "article") (body ,body))))
                  u))))
    (system-mkdir dir)
    (save (url-append dir "part.tm")
          '(document (section "Included part")
                     (theorem (document "Included theorem."))
                     (include "nested781.tm")))
    (save (url-append (temp-dir) "nested781.tm")
          '(document "Nested in the main directory."))
    (with s (html-export-of-buffer
             '(document (section "First")
                        (include "inc781/part.tm")
                        (section "Last")
                        (theorem (document "Last theorem."))))
      (check-true (string-occurs? "2<span style=\"margin-left: 1em\"></span>Included part" s))
      (check-true (string-occurs? "Theorem <class style=\"font-style: normal\">1</class>. </strong><i>Included" s))
      (check-true (string-occurs? "3<span style=\"margin-left: 1em\"></span>Last" s))
      (check-true (string-occurs? "Theorem <class style=\"font-style: normal\">2</class>" s))
      (check-true (string-occurs? "Nested in the main directory." s)))))

;; a macro which calls itself is stopped by the evaluator after thousands of
;; levels, as deep as the stack of C++ allows: the conversion of the
;; expansion overflowed the stack of Scheme, and no HTML was written (a
;; crash on Windows, where Guile had no limit); it is now converted again,
;; cut, with an error there (#813). Whether a tree overflows depends on the
;; markup and on the system (the frames, the limit of Guile): the HTML is
;; either whole, or cut with the error, and always written
(define (deep-tree wrap n leaf)
  ;; @leaf in @n levels of @wrap (a loop: no recursion of Scheme)
  (do ((i 0 (+ i 1)) (t leaf (wrap t))) ((= i n) t)))

(define (html-of-deep wrap n)
  (export `(document "before" ,(deep-tree wrap n "leaf") "after")
          "html-snippet"))

(define (whole-or-cut? s leaf)
  ;; the HTML @s has its beginning and its end, and either @leaf, the
  ;; deepest content, or the error of the cut, not both (the HTML may break
  ;; the line in the middle of the error)
  (and (string-occurs? "before" s)
       (string-occurs? "after" s)
       (if (string-occurs? leaf s)
           (not (string-occurs? "nesting" s))
           (string-occurs? "nesting" s))))

(define (stree-strings x)
  ;; the strings of the stree @x, without a recursion (@x may be deep)
  (let loop ((todo (list x)) (acc '()))
    (cond ((null? todo) acc)
          ((string? (car todo)) (loop (cdr todo) (cons (car todo) acc)))
          ((pair? (car todo))
           (loop (cons (caar todo) (cons (cdar todo) (cdr todo))) acc))
          (else (loop (cdr todo) acc)))))

(define (stree-whole-or-cut? x leaf)
  ;; whole-or-cut? for the stree @x of the HTML
  (let* ((l (stree-strings x))
         (has? (lambda (s) (exists? (lambda (y) (string-occurs? s y)) l))))
    (and (has? "before") (has? "after")
         (if (has? leaf) (not (has? "nesting")) (has? "nesting")))))

(define (test-html-deep-recursion)
  (check-group "html export: a macro which calls itself")
  (for (def '((assign "wm" (macro "x" (with "color" "red" (wm (arg "x")))))
              (assign "wm" (macro "x" (tabular (tformat (table (row (cell (wm (arg "x")))))))))
              (assign "wm" (macro "x" (surround "a" "b"
                                                (with "color" "red"
                                                      (wm (arg "x"))))))
              (assign "wm" (macro "x" (with "color" "red" "font-shape" "italic"
                                            "font-series" "bold"
                                            "font-family" "tt"
                                            "font-size" "1.19"
                                            "par-left" "1cm"
                                            (wm (arg "x")))))))
    ;; (the evaluator stops with an error of its own, which is not exported:
    ;; "a" stands for the deepest content)
    (with s (html-export-of-buffer `(document ,def "before" (wm "a") "after"))
      (check-true (string-occurs? "before" s))
      (check-true (string-occurs? "after" s))))
  ;; a formula for MathJax, converted by texmacs->latex (audit 6 of #879)
  (with s (html-export-of-buffer
           `(document (assign "wm" (macro "x" (with "color" "red"
                                                    "font-shape" "italic"
                                                    "font-series" "bold"
                                                    "font-family" "tt"
                                                    "font-size" "1.19"
                                                    "par-left" "1cm"
                                                    "par-right" "1cm"
                                                    "par-first" "1cm"
                                                    "math-level" "0"
                                                    "math-display" "true"
                                                    (concat "x+"
                                                            (wm (arg "x"))))))
                      "before" (concat "a " (math (wm "a"))) "after")
           '("texmacs->html:mathjax" . "on"))
    (check-true (string-occurs? "before" s))
    (check-true (string-occurs? "after" s)))
  (check-group "html export: a tree nested too deep is cut")
  (let ((with1 (lambda (t) `(with "color" "red" ,t)))
        (with3 (lambda (t) `(with "color" "red" "font-shape" "italic"
                                  "par-left" "1cm" ,t)))
        (frac (lambda (t) `(frac "1" ,t)))
        (tab (lambda (t) `(tformat (table (row (cell ,t))))))
        (eq (lambda (t) `(equation* (document ,t))))
        (sur (lambda (t) `(surround "a" "b" (with "par-left" "1cm" ,t)))))
    ;; deep trees: whole, or cut with the error (by the HTML export, or,
    ;; past about 2000 levels, when export makes the stree a tree)
    (for (s (list (html-of-deep with1 3000) (html-of-deep with3 1000)
                  (html-of-deep frac 1500) (html-of-deep tab 1000)
                  (html-of-deep sur 3000) (html-of-deep eq 1000)
                  (html-of-deep (lambda (t) `(equation* ,(with3 t))) 1000)
                  ;; (a chain of <tformat>, around a table)
                  (export `(document
                            "before"
                            ,(deep-tree (lambda (t)
                                          `(tformat (cwith "1" "1" "1" "1"
                                                           "cell-halign" "c")
                                                    ,t))
                                        3000 '(table (row (cell "leaf"))))
                            "after")
                          "html-snippet")))
      (check-true (whole-or-cut? s "leaf")))
    ;; deeper than the stack of C, the stree converted by texmacs->html
    ;; (export would first make a tree of it, a recursion of C++ which
    ;; overflows the stack sooner): femtolisp raised 'memory-error, which
    ;; the export did not catch (60000), or its collector, which copied the
    ;; nested lists by a recursion of C, overflowed the stack (a crash,
    ;; 45000); s7 converts both whole (deeper costs it gigabytes)
    (for (n '(45000 60000))
      (with x (texmacs->html `(document "before" ,(deep-tree with1 n "leaf")
                                        "after") '())
        (check-true (stree-whole-or-cut? x "leaf"))))
    ;; a table, whole or cut, keeps its structure: a <td> in each <table>
    (with s (html-of-deep tab 1000)
      (check= (occurrences "<table" s) (occurrences "<td" s)))
    ;; 100000 levels: the stree made into a tree for the export was not cut,
    ;; and the recursions of C++ on it crashed TeXmacs (in the conversion to
    ;; a tree, under every Scheme, or in rewrite_equation_number for LaTeX);
    ;; it is cut at the depth which the editor takes (about 2000 levels with
    ;; a stack of 8 MB), with the error, which the HTML shows (#813)
    (with deep (deep-tree with1 100000 "leaf")
      (with s (export `(document "before" ,deep "after") "html-snippet")
        (check-true (whole-or-cut? s "leaf"))
        (check-true (string-occurs? "nesting" s)))
      (with s (export `(document "before" ,deep "after") "latex-snippet")
        (check-true (string-occurs? "before" s))
        (check-true (string-occurs? "after" s))
        (check-false (string-occurs? "leaf" s))))
    ;; the error of a document is shown, in red (it was left out)
    (with s (export '(document "before" (error "nesting too deep") "after")
                    "html-snippet")
      (check-true (string-occurs? "nesting" s))
      (check-true (string-occurs? "red" s)))
    ;; shallow trees are whole
    (for (s (list (html-of-deep with1 100) (html-of-deep with3 40)
                  (html-of-deep frac 40) (html-of-deep tab 15)
                  (html-of-deep eq 25) (html-of-deep sur 25)))
      (check-true (string-occurs? "leaf" s))
      (check-true (string-occurs? "after" s))
      (check-false (string-occurs? "nesting" s)))))

;; The weak tabs of a line and the vertical spaces of a paragraph are looked
;; for in its <with> and <concat>, down to 64 levels (tmconcat.scm,
;; tmhtml.scm): looked for at each level of a nesting, through all the
;; levels below, they made the export of a <surround> 1000 deep take minutes
;; (a time cubic in the depth), which the runners of CI took for a hang
;; ("a tree nested too deep is cut" above). Inline markup around a block was
;; exponential in its depth (exists? ran its predicate twice).
(define (nested-line n leaf)
  ;; @leaf in @n levels of an inline <with> in a <concat>
  (deep-tree (lambda (t) `(with "color" "red" (concat "a" ,t))) n leaf))

(define (test-html-nested-lines)
  (check-group "html export: tabs and spaces in nested markup")
  (for (n '(1 3 20))
    ;; a weak tab is dropped when another tab follows (or precedes) in the
    ;; line, however deep
    (with s (export `(document
                      (concat "x" (htab "5mm" "last")
                              ,(nested-line n '(concat "l" (htab "5mm" "first")
                                                       "r" (htab "5mm") "s"))
                              (htab "5mm" "first") "y"))
                    "html-snippet")
      (check= (list n (string-occurs? "lr" s)
                    (string-occurs? "center-tab" s)
                    (string-occurs? "right-tab" s))
              (list n #t #f #t)))
    ;; the spaces of a paragraph
    (with s (export `(document "x"
                               ,(nested-line n '(concat (vspace* "2fn") "leaf"
                                                        (vspace "3fn")))
                               "y")
                    "html-snippet")
      (check= (list n (string-occurs? "margin-top: 2em; margin-bottom: 3em" s))
              (list n #t))))
  ;; deep lines around a block (a tab), in a time linear in their depth
  (for (n '(30 1000))
    (with s (export `(document
                      "before"
                      ,(nested-line n '(concat "l" (htab "5mm") "leaf"))
                      "after")
                    "html-snippet")
      (check-true (whole-or-cut? s "leaf"))))
  ;; deep blocks, nested and in <surround>
  (for (s (list (html-of-deep (lambda (t) `(surround "a" "b" (with "par-left" "1cm" ,t)))
                              1000)
                (html-of-deep (lambda (t) `(with "par-left" "1cm" (with "color" "red" ,t)))
                              2000)))
    (check-true (whole-or-cut? s "leaf"))))

;; The tabs of a line (tmconcat.scm) cut it in the HTML when they get a
;; part of the line in the typesetter (lazy_paragraph.cpp): the tabs with a
;; weight (an ordinary tab has the weight 1), or, when no tab has one, the
;; first "first" tab, the last "last" tab and the tabs of weight 0; the
;; others are dropped. A "last" tab was always dropped (has-tab-after?
;; looked for the tabs from the tab itself on, since 2012), and a weak tab
;; was dropped when any tab followed it ("last") or preceded it ("first"),
;; also a weak tab of the other kind, and kept with an ordinary tab on its
;; other side (#883). A kept weak tab in a <with> had no width, and a tab
;; in a <concat> in the line was lost (#883)
(define (html-of-line . l)
  (export `(document (concat ,@l)) "html-snippet"))

(define (test-html-weak-tabs)
  (check-group "html export: weak tabs")
  (let ((tab '(htab "5mm"))
        (first-tab '(htab "5mm" "first"))
        (last-tab '(htab "5mm" "last"))
        (zero-tab '(htab "5mm" "0")))
    ;; alone in the line: a tab
    (check= (html-of-line "x" last-tab "y") (html-of-line "x" tab "y"))
    (check= (html-of-line "x" first-tab "y") (html-of-line "x" tab "y"))
    (check-true (string-occurs? "right-tab" (html-of-line "x" last-tab "y")))
    ;; with an ordinary tab in the line: dropped
    (check= (html-of-line "x" tab "y" last-tab "z") (html-of-line "x" tab "yz"))
    (check= (html-of-line "x" first-tab "y" tab "z") (html-of-line "xy" tab "z"))
    (check= (html-of-line "x" last-tab "y" tab "z") (html-of-line "xy" tab "z"))
    (check= (html-of-line "x" tab "y" first-tab "z") (html-of-line "x" tab "yz"))
    (check= (html-of-line "x" tab "y" zero-tab "z") (html-of-line "x" tab "yz"))
    ;; without one: the first "first" tab, the last "last" tab and the tabs
    ;; of weight 0
    (check= (html-of-line "x" last-tab "y" last-tab "z") (html-of-line "xy" tab "z"))
    (check= (html-of-line "x" first-tab "y" first-tab "z") (html-of-line "x" tab "yz"))
    (check= (html-of-line "x" last-tab "y" first-tab "z")
            (html-of-line "x" tab "y" tab "z"))
    (check= (html-of-line "x" first-tab "y" last-tab "z")
            (html-of-line "x" tab "y" tab "z"))
    (check= (html-of-line "x" zero-tab "y" first-tab "z")
            (html-of-line "x" tab "y" tab "z"))
    (check= (html-of-line "x" zero-tab "y") (html-of-line "x" tab "y"))
    ;; the centering of wide-centered
    (check= (html-of-line '(htab "0fn" "last") "x" '(htab "0fn" "first"))
            (html-of-line tab "x" tab))
    (check-true (string-occurs? "center-tab"
                                (html-of-line '(htab "0fn" "last") "x"
                                              '(htab "0fn" "first"))))
    ;; in a <with>, as a tab there
    (check= (html-of-line "x" `(with "color" "red" (concat "a" ,last-tab "b")) "y")
            (html-of-line "x" `(with "color" "red" (concat "a" ,tab "b")) "y"))
    (check= (html-of-line "x" `(with "color" "red" (concat "a" ,last-tab "b"))
                          tab "y")
            (html-of-line "x" '(with "color" "red" "ab") tab "y"))
    (check= (html-of-line "x" `(with "color" "red"
                                     (concat "a" ,last-tab "b" ,tab "c")))
            (html-of-line "x" `(with "color" "red" (concat "ab" ,tab "c"))))
    ;; the whole body of a <with>: a space of its length
    (for (t (list last-tab first-tab '(htab "5mm" "2")))
      (check= (html-of-line "x" `(with "color" "red" ,t) "y")
              (html-of-line "x" `(with "color" "red" ,tab) "y")))
    (check-true (string-occurs? "margin-left: 5mm"
                                (html-of-line "x" `(with "color" "red" ,last-tab)
                                              "y")))
    ;; in a <concat> in the line
    (check= (html-of-line "x" `(concat "a" ,tab "b") "y")
            (html-of-line "x" "a" tab "b" "y"))
    (check= (html-of-line "x" `(concat "a" ,last-tab "b") "y" `(concat ,tab) "z")
            (html-of-line "xaby" tab "z"))
    (check= (html-of-line "x" `(concat (concat ,first-tab) "y") "z")
            (html-of-line "x" tab "yz"))))

;; A block among the items of a line with a tab, and a table after the tab,
;; are kept on their side of the tab (seen as lost while fuzzing #896, with
;; <center> and <tabular> not expanded: the converter only knows the
;; primitives which these macros of the style expand to, as File > Export
;; expands them first)
(define (test-html-blocks-and-tabs)
  (check-group "html export: blocks and tables beside a tab")
  (let* ((table '(tabular (table (row (cell "ta") (cell "tb")))))
         (has-all? (lambda (s l) (list-and (map (cut string-occurs? <> s) l)))))
    (for (block '((center "ctr") (padded-center "ctr")
                  (padded-right-aligned "ctr") (with "par-mode" "right" "ctr")))
      (for (tab '((htab "5mm") (htab "5mm" "first") (htab "5mm" "last")))
        (for (right (list table "x"))
          (with s (html-of-buffer `(document (concat "c" ,block ,tab ,right)))
            (check-true (has-all? s (list "left-tab" "right-tab" "c" "ctr"
                                          (if (== right "x") "x" "<table"))))
            (when (== (car block) 'center)
              (check-true (string-occurs? "<center>" s)))))))
    (check-true (has-all? (html-of-buffer `(document (concat (center "ctr")
                                                             (htab "5mm") ,table)))
                          (list "<center>" "ctr" "<table" "right-tab")))))

;; A paragraph which is a document is made blocks again at each level of a
;; nesting (tmhtml-p): the blocks of the inner levels were cut again one at
;; a time at each level, and the export of 2000 nested documents took 40 s
;; (a time cubic in the depth, 4000 levels: minutes). A nesting of
;; documents is exported in a time linear in its depth.
(define nested-documents
  ;; the nestings: a name, the wrap of a level, and the paragraphs of n
  ;; levels from the top, if they are those of the nesting
  (list (list "p t" (lambda (t) `(document "p" ,t))
              (lambda (n leaf) (append (make-list n "p") (list leaf))))
        (list "t q" (lambda (t) `(document ,t "q"))
              (lambda (n leaf) (append (list leaf) (make-list n "q"))))
        (list "p t q" (lambda (t) `(document "p" ,t "q"))
              (lambda (n leaf) (append (make-list n "p") (list leaf)
                                       (make-list n "q"))))
        ;; a vertical space before a block, whose <div> is merged with the
        ;; <div> of the space at the next level (not a stable block)
        (list "space before a block"
              (lambda (t) `(document (concat (vspace* "1fn")
                                             (with "par-left" "1cm"
                                                   (document "a")))
                                     ,t))
              #f)
        ;; nested blocks, <div> in <div>
        (list "nested blocks"
              (lambda (t) `(document (with "par-left" "1cm"
                                           (with "par-right" "1cm"
                                                 (with "par-left" "2cm"
                                                       (document "a"))))
                                     ,t))
              #f)
        ;; a block which is made inline by as-block at the next level (a
        ;; <div> of a class "...-license" merged with that of the block)
        (list "a block made inline"
              (lambda (t) `(document (with "par-mode" "left"
                                           (tmdoc-license "x"))
                                     ,t))
              #f)))

(define (test-html-nested-documents)
  (check-group "html export: nested documents")
  ;; for these contents, the HTML of a nesting is that of its paragraphs
  (for (leaf (list "leaf"
                   '(with "par-left" "1cm" (document "leaf" "b"))
                   '(concat (vspace* "1fn") "leaf" (vspace "2fn"))
                   '(concat "a" (htab "5mm") "leaf")))
    (for (nest (list-filter nested-documents caddr))
      (for (n '(1 2 5))
        (check= (export `(document "before" ,(deep-tree (cadr nest) n leaf)
                                   "after")
                        "html-snippet")
                (export `(document "before" ,@((caddr nest) n leaf) "after")
                        "html-snippet")))))
  ;; a document of a block (blocks made blocks again)
  (with s (export '(document "a" (document (with "par-left" "1cm"
                                                 (document "b" "c"))
                                           "d"))
                  "html-snippet")
    (check= (list (string-occurs? "margin-left" s) (occurrences "<p>" s))
            (list #t 4)))
  ;; deep nestings, in a time linear in their depth (1500 levels in at most
  ;; 20 times the time of 150, at least 4 s; with the fix 0.1 to 0.6 s,
  ;; without it 15 to 55 s, on the binary of CI): whole, or cut with the error
  (for (nest nested-documents)
    (check-fast-sizes (string-append "nested documents, " (car nest))
                      (lambda (n)
                        (lambda ()
                          (whole-or-cut? (html-of-deep (cadr nest) n) "leaf")))
                      (lambda (n) #t) 150 1500 "levels")))

;; The paragraph of a nested document whose only paragraph has a vertical
;; space takes the margins of the outer paragraph too: its <p>, which has
;; a style, was given a <div> whose first child was its attribute list
;; (add-style-attr), and the export failed (wrong-type-arg). A margin set
;; by both is the larger one, as for nested <div>
(define (p-styles s)
  ;; the styles of the <p> of the HTML @s
  (let loop ((pos 0) (r '()))
    (with i (string-search-forwards "<p" pos s)
      (if (< i 0) (reverse r)
          (let* ((e (string-search-forwards ">" i s))
                 (tag (substring s i e))
                 (j (string-search-forwards "style=\"" 0 tag)))
            (loop e (cons (if (< j 0) ""
                              (with k (string-search-forwards "\"" (+ j 7) tag)
                                (substring tag (+ j 7) k)))
                          r)))))))

(define (style-set s)
  ;; the declarations of the style @s, sorted
  (sort (map tm-string-trim-both (string-tokenize-by-char s #\;)) string<?))

(define (test-html-margins-of-nested-paragraphs)
  (check-group "html export: margins of a paragraph and of its nested document")
  (for (p (list
           ;; the case of the audit of #896 (<center> is no primitive: it
           ;; is lost, as without the fix)
           (list '(document (concat (vspace "2fn") (concat (center "ctr"))
                                    (document (concat (with "font-shape" "italic"
                                                            (vspace* "1fn"))))))
                 '(("margin-top: 1em" "margin-bottom: 2em")))
           (list '(document (concat (vspace "2fn")
                                    (document (concat (vspace* "1fn") "x"))))
                 '(("margin-top: 1em" "margin-bottom: 2em")))
           (list '(document (concat (document (concat (vspace* "1fn") "x"))
                                    (vspace "2fn")))
                 '(("margin-top: 1em" "margin-bottom: 2em")))
           (list '(document (concat (vspace* "3fn")
                                    (document (concat "x" (vspace "1fn")))))
                 '(("margin-top: 3em" "margin-bottom: 1em")))
           ;; set by both: the larger one
           (list '(document (concat (vspace* "3fn")
                                    (document (concat (vspace* "1fn") "x"
                                                      (vspace "5fn")))
                                    (vspace "4fn")))
                 '(("margin-top: 3em" "margin-bottom: 5em")))
           (list '(document (concat (vspace* "1fn")
                                    (document (concat (vspace* "2fn") "x"))))
                 '(("margin-top: 2em")))
           ;; after another paragraph, in inline markup
           (list '(document "p" (concat (vspace "2fn")
                                        (document (concat (with "font-shape" "italic"
                                                                (concat (vspace* "1fn") "y"))))))
                 '(() ("margin-top: 1em" "margin-bottom: 2em")))))
    (with s (catch #t (lambda () (export (car p) "html-snippet"))
              (lambda args (string-append "error " (object->string args))))
      (check= (map style-set (p-styles s)) (map style-set (map (cut string-recompose <> "; ") (cadr p))))))
  (check= (export '(document (concat (vspace "2fn")
                                     (document (concat (vspace* "1fn") "x"))))
                  "html-snippet")
          (export '(document (concat (vspace* "1fn") "x" (vspace "2fn")))
                  "html-snippet")))

;; Two more kinds of nesting were exported in a time quadratic in their
;; depth (#883): inline markup around a block, whose block was looked for
;; down all the levels below at each level (force-block?), and a <concat>
;; with a document among its items, whose blocks were copied and looked at
;; again at each level (tmhtml-concat). Each is timed as the nested
;; documents above, on a size which takes 7 to 20 s without the fix, on
;; the binary of CI (limit 4 s), and 0.1 to 0.3 s with it
(define nested-blocks
  (list (list "inline markup around a block"
              (lambda (t) `(document (with "color" "red" ,t))) 3000)
        (list "a concat with a document"
              (lambda (t) `(concat "a" (document ,t))) 2000)
        (list "a vertical space before a document"
              (lambda (t) `(document "p" (concat (vspace* "1fn") (document ,t))))
              2000)
        (list "a concat with documents"
              (lambda (t) `(concat (document "a") "b" (document ,t "c") (label "l")))
              2000)))

(define (test-html-nested-blocks)
  (check-group "html export: nested inline markup and concat")
  ;; the HTML of a <concat> with documents among its items is that of the
  ;; paragraphs side by side, here; a label glued to a table at the edge of
  ;; a document, and a heading after a label, are kept
  (let ((table '(tformat (twith "table-width" "1par")
                         (table (row (cell "c1") (cell "c2"))))))
    (for (p (list (list '(document "before" (concat "a" (document "x" "y")) "after")
                        '(document "before" "a" "x" "y" "after"))
                  (list '(document "p" (concat (vspace* "1fn") (document "x" "y")
                                               (vspace "2fn")))
                        '(document "p" (concat (vspace* "1fn") "x")
                                   (concat "y" (vspace "2fn"))))
                  (list '(document (concat "a" (document "x") "b" (document "y") "c"))
                        '(document "a" "x" "b" "y" "c"))
                  (list `(document (concat (label "l") (document ,table "x")))
                        `(document (concat (label "l") ,table) "x"))
                  (list `(document (concat (document "x" ,table) (label "l")))
                        `(document "x" (concat ,table (label "l"))))
                  (list '(document (concat (label "l") (document (section-title "s") "x")))
                        '(document (concat (label "l") (section-title "s")) "x"))
                  (list '(document (concat (section-title "s") (document "x") (label "l")))
                        '(document (concat (section-title "s") (label "l")) "x"))
                  ;; a document in inline markup among the items (lost
                  ;; paragraphs and margins under s7, audit 1 of #896)
                  (list `(document "p" (concat (label "l") (document ,table)
                                               (strong (document (concat "a" (document "b"))))))
                        `(document "p" (concat (label "l") ,table)
                                   (strong (document "a" "b"))))
                  (list '(document (concat (strong (document (concat "x" (document "y"))))
                                           (document "z") (vspace "2fn")))
                        '(document (strong (document "x" "y")) (concat "z" (vspace "2fn"))))))
      (check= (export (car p) "html-snippet") (export (cadr p) "html-snippet")))
    (with s (export `(document (concat (label "l") (document ,table "x")))
                    "html-snippet")
      (check-true (string-occurs? "id=\"l\"" s))))
  ;; deep nestings, in a time linear in their depth: whole, or cut with the
  ;; error
  (for (nest nested-blocks)
    (check-fast-sizes (string-append "nested blocks, " (car nest))
                      (lambda (n)
                        (lambda ()
                          (whole-or-cut? (html-of-deep (cadr nest) n) "leaf")))
                      (lambda (n) #t) (quotient (caddr nest) 10) (caddr nest)
                      "levels")))

;; A length in px kept its unit only in the attributes of HTML: in CSS it
;; was a bare number, which the browsers drop (vspace "10px" gave
;; margin-bottom: 10, #901). The larger of two margins which collapse,
;; when one of them is not a length, was the second one, whatever the
;; other was
(define (test-html-css-lengths)
  (check-group "html export: lengths in CSS")
  (check= (tmlength->htmllength "10px") "10px")
  (check= (tmlength->htmllength "10px" #t) "10px")
  (check= (tmlength->htmllength "10px" #f) "10")
  (check= (tmlength->htmllength "10mm") "10mm")
  (with s (html-of-buffer '(document (concat "a" (vspace "10px")) "b"))
    (check-true (string-occurs? "margin-bottom: 10px" s)))
  (with s (html-of-buffer '(document (concat (vspace* "1fn") "a" (vspace "10px"))))
    (check= (map style-set (p-styles s))
            (list (style-set "margin-top: 1em; margin-bottom: 10px"))))
  (check= (css-merge-styles "margin-bottom: auto" "margin-bottom: 5mm")
          "margin-bottom: 5mm")
  (check= (css-merge-styles "margin-bottom: 5mm" "margin-bottom: auto")
          "margin-bottom: 5mm")
  (check= (css-merge-styles "margin-top: 1em" "margin-top: 2em")
          "margin-top: 2em")
  (check= (css-merge-styles "margin-top: 2em" "margin-top: 1em")
          "margin-top: 2em"))

;; The alignment of a paragraph: "right" (Format > Alignment > Right
;; aligned, padded-right-aligned) was lost, as the table of the HTML of
;; <with> had no entry for it (#904); left and justify used the attribute
;; align of <div>, which is not HTML5
(define (test-html-paragraph-alignment)
  (check-group "html export: alignment of paragraphs")
  (for (p '(((padded-right-aligned "ctr") "text-align: right")
            ((with "par-mode" "right" "ctr") "text-align: right")
            ((with "par-mode" "left" "ctr") "text-align: left")
            ((with "par-mode" "justify" "ctr") "text-align: justify")
            ((with "par-mode" "center" "ctr") "<center>")
            ((padded-center "ctr") "<center>")))
    (with s (html-of-buffer `(document "a" ,(car p) "b"))
      (check= (map (cut string-occurs? <> s) (list (cadr p) "ctr" "align="))
              (list #t #t #f)))))

;; The stylesheets of the documentation (tmdoc.css, mmxdoc.css) justified
;; with a rule P { TEXT-ALIGN: justify }: a rule on the element beats the
;; alignment it inherits, so a paragraph in a <center>, in a cell with an
;; alignment or in a <div style="text-align: right"> was justified, and a
;; centred line of text shown at the left (#934). The paragraphs now
;; inherit the justification of BODY (and .tmdoc-body), as with the CSS
;; header of the export. The stylesheets are those of the sources
;; (misc/web/css, web/css), next to TEXMACS_PATH.
(define (css-rules s)
  ;; the rules of the CSS @s, as pairs of the upcased selectors (without
  ;; spaces) and the upcased declarations, without the comments (and
  ;; without the CR of a checkout with CR LF, as on Windows)
  (let* ((no-comments
          (let loop ((s s))
            (with i (string-search-forwards "/*" 0 s)
              (if (< i 0) s
                  (with e (string-search-forwards "*/" i s)
                    (if (< e 0) (substring s 0 i)
                        (loop (string-append (substring s 0 i)
                                             (substring s (+ e 2)
                                                        (string-length s))))))))))
         (blocks (string-tokenize-by-char no-comments #\})))
    (append-map
     (lambda (b)
       (with i (string-search-forwards "{" 0 b)
         (if (< i 0) '()
             (list (cons (upcase-all
                          (string-replace
                           (string-replace
                            (string-replace
                             (string-replace (substring b 0 i) "\r" "")
                             "\n" "") " " "")
                           "\t" ""))
                         (upcase-all (substring b (+ i 1)
                                                (string-length b))))))))
     blocks)))

(define (test-html-doc-stylesheets)
  (check-group "html export: the justification of the doc stylesheets")
  (for (f '("misc/web/css/tmdoc.css" "misc/web/css/mmxdoc.css"
            "web/css/tmdoc.css"))
    (let* ((u (url-append (url-append (system->url "$TEXMACS_PATH") "../..")
                          f))
           (rules (if (url-exists? u) (css-rules (string-load u)) '()))
           (aligned (lambda (sel)
                      (list-filter
                       rules
                       (lambda (r)
                         (and (in? sel (string-tokenize-by-char (car r) #\,))
                              (string-occurs? "TEXT-ALIGN" (cdr r))))))))
      (check= (list f (url-exists? u)) (list f #t))
      ;; no TEXT-ALIGN on P itself, which would beat a <center> around it
      (check= (list f (map car (aligned "P"))) (list f '()))
      ;; the justification is inherited from BODY and .tmdoc-body
      (check= (list f (map (lambda (r) (string-occurs? "TEXT-ALIGN:JUSTIFY"
                                                       (string-replace
                                                        (cdr r) " " "")))
                           (append (aligned "BODY") (aligned ".TMDOC-BODY"))))
              (list f '(#t #t))))))

(define (p-contents s)
  ;; the contents of the <p> of the HTML @s (they are not nested)
  (let loop ((pos 0) (r '()))
    (let* ((i1 (string-search-forwards "<p>" pos s))
           (i2 (string-search-forwards "<p " pos s))
           (i (cond ((< i1 0) i2) ((< i2 0) i1) (else (min i1 i2)))))
      (if (< i 0) (reverse r)
          (let* ((e (string-search-forwards "</p>" i s))
                 (e* (if (< e 0) (string-length s) e)))
            (loop e* (cons (substring s i e*) r)))))))

;; A table on a line of text (an inline table) was put in a <p>, with the
;; text around it in inline <div>: a <p> may not contain them, a browser
;; closed the <p> before the table and left an empty <p> after it (#903).
;; Such a paragraph is a <div> of the class tmhtml-p, with the margins of a
;; <p> (without them, it was closer to the paragraphs around it); the blocks
;; and tables beside a tab are kept on their side of the tab (#896)
(define (test-html-tables-in-lines)
  (check-group "html export: a table on a line of text")
  (let* ((table '(tabular (table (row (cell "ta") (cell "tb")))))
         (no-block-in-p?
          (lambda (s)
            (list-and (map (lambda (c) (and (not (string-occurs? "<table" c))
                                            (not (string-occurs? "<div" c))
                                            (not (string-occurs? "<center" c))))
                           (p-contents s))))))
    (for (body (list `(concat "qq" ,table)
                     table
                     `(concat "qq" ,table "d")
                     `(concat "qq" (center "x") ,table)
                     `(concat "qq" (center "x") "d" ,table)
                     `(concat "qq" (padded-right-aligned "x") "d" ,table)
                     `(concat "qq" (htab "5mm") ,table)
                     `(concat "qq" ,table (htab "5mm") "d")
                     `(concat (vspace* "1fn") "qq" ,table (vspace "2fn"))))
      (with s (html-of-buffer `(document "a" ,body "b"))
        (check= (list (no-block-in-p? s) (string-occurs? "<table" s)
                      (string-occurs? "ta" s)
                      (or (== body table) (string-occurs? "qq" s)))
                (list #t #t #t #t))))
    ;; the <div> has the class tmhtml-p, whose CSS gives it the margins of
    ;; a <p> (none in a compact block); the vertical spaces of the
    ;; paragraph are in its style, which wins over the class
    (with s (html-of-buffer `(document "a" (concat "qq" ,table) "b"))
      (check= (list (string-occurs? "<div class=\"tmhtml-p\">" s)
                    (string-occurs? "margin" s))
              (list #t #f)))
    (with s (html-of-buffer `(document (concat (vspace* "0.5fn") "qq" ,table
                                               (vspace "2fn"))))
      (check= (list (string-occurs? "class=\"tmhtml-p\"" s)
                    (string-occurs?
                     "style=\"margin-top: 0.5em; margin-bottom: 2em\"" s))
              (list #t #t)))
    (with s (html-of-buffer `(document "p" (concat (vspace* "0.5fn")
                                                   (document (concat "qq" ,table)))
                                       "b"))
      (check= (list (string-occurs? "class=\"tmhtml-p\"" s)
                    (string-occurs? "style=\"margin-top: 0.5em\"" s)
                    (occurrences "<div" s))
              (list #t #t 2)))
    (with s (html-of-buffer `(document "a" (with "par-par-sep" "0fn"
                                                 (document "x" (concat "qq" ,table)
                                                           "y"))
                                       "b"))
      (check= (list (string-occurs? "compact-block" s)
                    (string-occurs? "<div class=\"tmhtml-p\">" s)
                    (string-occurs? "margin" s))
              (list #t #t #f)))
    ;; the CSS of the export has the margins of the class, also where those
    ;; of a <p> are changed
    (with s (string-recompose
             (list-filter (string-tokenize-by-char
                           (string-replace
                            (html-export-of-buffer `(document (concat "qq" ,table)))
                            "\n" " ")
                           #\space)
                          (lambda (w) (!= w "")))
             " ")
      (for (rule '("div:where(.tmhtml-p) { margin-top: 1em; margin-bottom: 1em }"
                   ".title-block p { margin: 0px }"
                   ".title-block div:where(.tmhtml-p) { margin: 0px }"
                   ".compact-block p { margin-top: 0px; margin-bottom: 0px }"
                   ".compact-block div:where(.tmhtml-p) { margin-top: 0px; margin-bottom: 0px }"
                   "dd p { padding-top: 0em; }"
                   "dd div:where(.tmhtml-p) { padding-top: 0em; }"))
        (check-true (string-occurs? rule s))))
    ;; text alone stays in a <p>
    (check-true (string-occurs? "<p>" (html-of-buffer '(document "a"))))))

;; A serialization which failed left its text, indentation and flags to the
;; next one, also to a LaTeX export after an HTML one (#902); ahash-with,
;; around the conversion of a formula (:math in tmhtml-env), keeps its old
;; value after an error
(define (test-output-after-error)
  (check-group "html and latex export after a failed serialization")
  (let* ((html (lambda () (convert '(document "hello") "texmacs-stree"
                                   "html-snippet")))
         (latex (lambda () (convert '(document "hello") "texmacs-stree"
                                    "latex-snippet")))
         (html0 (html))
         (latex0 (latex))
         (bad '(p "AAA" (div "BBB" ((@ (style "s")) "CCC"))))
         (fail (lambda ()
                 (catch #t (lambda () (serialize-html bad) 'no-error)
                   (lambda args 'error)))))
    (check= (fail) 'error)
    (check= (html) html0)
    (check= (fail) 'error)
    (check= (latex) latex0)
    (check= (fail) 'error)
    (check= (serialize-latex '(!document "x")) "x")
    (check= (latex) latex0)))

;; The LaTeX of a formula, also that of the formulas for MathJax in the
;; HTML export, in a time linear in its size: the export of a macro which
;; calls itself in a formula (a formula of 1 MB, which s7 converts whole)
;; took minutes for MathJax.
;;   - the text after the last space was made again with each piece added
;;     to it, and copied again to look for a space (output.scm): quadratic
;;     in the length of a text without a space;
;;   - the arguments of a macro expanded by a macro of its body (!recurse)
;;     were expanded again at each level of a nesting of such macros
;;     (tmmathbf, latex-tools.scm). The macros of a body are now all in
;;     !recurse (latex-define.scm): an expansion is complete, also outside
;;     a bold formula, where \longequal and the like were left undefined;
;;   - the brackets of each <concat> were looked for in all its descendants
;;     (tmtm-brackets.scm).
;; Each is timed on a size 10 times as large, which may take 20 times as
;; long as the small one, or 4 s if that is more (10 s at most). Without the
;; fixes, on a Mac M4 under s7: 16, 16 and 9 s (much more under Guile);
;; with them 0.2 s under s7, 2 s under Guile. The nestings are wide rather
;; than deep, 300 levels: with the limit of Guile on Linux, the smallest
;; (init-guile.scm), the check of tmmathbf overflows its stack at 450.
(define (latex-wide-nesting wrap n)
  ;; @n levels of @wrap around a <!concat> of 400 groups
  (deep-tree (lambda (t)
               (wrap `(!concat ,@(make-list 400 '(!group "a")) ,t)))
             n "leaf"))

(define (wide-concat-nesting n leaf)
  ;; @n levels of a <concat> of 400 <with>, and of one around the next level
  (deep-tree (lambda (t)
               `(concat ,@(make-list 400 '(with "color" "red" "a"))
                        (with "color" "red" ,t)))
             n leaf))

(define (tree-occurrences tag t)
  ;; the number of nodes @tag in @t (occurrences of a string in its LaTeX
  ;; would copy the whole string at each one under Guile)
  (if (npair? t) 0
      (apply + (if (== (car t) tag) 1 0)
             (map (cut tree-occurrences tag <>) (cdr t)))))

(define (test-latex-linear)
  (check-group "latex export: long and deep formulas, in linear time")
  ;; a text without a space, of many pieces
  (check-fast-sizes "latex output without spaces"
                    (lambda (n)
                      (lambda ()
                        (string-length
                         (serialize-latex
                          `(!concat ,@(make-list n '(textbf "x")) "y")))))
                    (lambda (n) (+ (* 10 n) 1)) 3000 30000 "pieces")
  ;; the text, and the formulas which follow each other, made one
  (check= (serialize-latex `(!concat ,@(make-list 3 '(textbf "x")) "y"))
          "\\textbf{x}\\textbf{x}\\textbf{x}y")
  (check= (serialize-latex '(!concat "x " (!math "a")
                                     (!math (!concat "b" "+" "c"))
                                     " y" (textbf "z") (!math "t")))
          "x $a b + c$ y\\textbf{z}$t$")
  ;; nested macros which expand their arguments again (!recurse)
  (check-fast-sizes "nested tmmathbf"
                    (lambda (n)
                      (lambda ()
                        (with r (latex-expand-macros
                                 (latex-wide-nesting
                                  (lambda (t) `(tmmathbf ,t)) n))
                          (tree-occurrences 'boldsymbol r))))
                    (lambda (n) n) 30 300 "levels")
  ;; nested <concat> with brackets at the bottom
  (check-fast-sizes "brackets of nested concat"
                    (lambda (n)
                      (lambda ()
                        (tmtm-match-brackets
                         (wide-concat-nesting n '(concat (left "(") "x")))))
                    (lambda (n)
                      (wide-concat-nesting n '(concat (left "(") "x"
                                                      (right "."))))
                    30 300 "levels")
  ;; the macros which a macro uses are expanded too, also in a bold formula
  ;; (whose arguments are no longer expanded twice)
  (for (x '((!concat "a" (longdownequal) "b")
            (tmmathbf (!concat "a" (longdownequal) (legeangle) "b"))
            (skey (longhookuparrow))
            (tmmathbf (!concat (longupminus) (geleangle)))))
    (with s (serialize-latex (latex-expand-macros x))
      (check= (list s (string-occurs? "rotatebox" s)
                    (list-filter '("longequal" "longminus" "leangle"
                                   "geangle" "longhook")
                                 (cut string-occurs? <> s)))
              (list s #t '()))))
  ;; (footnotes, line notes and numbers)
  (for (x '((renderfootnote "1" "note")
            (tmlinenumber "1" "note")
            (tmmathbf (tmlinenote "a" "b" "c"))))
    (with s (serialize-latex (latex-expand-macros x))
      (check= (list s (list-filter '("tmrsup" "tmdummy" "tmlinenote"
                                     "tmparsep" "tmparmod")
                                   (cut string-occurs? <> s)))
              (list s '()))))
  ;; the environments made of other environments
  (for (e '("tmcompact" "tmcompressed" "tmamplified"))
    (check= (serialize-latex (latex-expand-macros `((!begin ,e) "x")))
            (string-append "\\begingroup\\setlength{\\parskip}{"
                           (cadr (assoc e '(("tmcompact" "0em")
                                            ("tmcompressed" "0.25em")
                                            ("tmamplified" "0.75em"))))
                           "}x\\endgroup")))
  (for (e '(("tmjumpin" "-1.5em") ("tmindent" "0pt")))
    (with s (serialize-latex (latex-expand-macros `((!begin ,(car e)) "x")))
      (check= (list (string-starts? s "\\begin{list}")
                    (string-occurs? (string-append "\\setlength{\\parindent}{"
                                                   (cadr e) "}") s)
                    (string-occurs? "\\item[]x" s)
                    (string-occurs? "tmparmod" s))
              (list #t #t #t #f)))))

(define formula-label-samples
  ;; a document, the labels of its formulas, and the references to them
  (list
   ;; the document of #617: the label in front, in a concat
   (list '(document (equation (document (concat (label "eq:one") "a=b+c.")))
                    (concat "See " (eqref "eq:one") "."))
         '("eq:one") '("eq:one"))
   ;; the label at the end
   (list '(document (equation (document (concat "x=1" (label "eq:end")))))
         '("eq:end") '())
   (list '(document (equation* (document (concat "a=b" (label "eq:star")))))
         '("eq:star") '())
   ;; several labels in one formula
   (list '(document (equation (document (concat (label "eq:t1") "a=b"
                                                (label "eq:t2")))))
         '("eq:t1" "eq:t2") '())
   ;; labels in the cells of equation arrays
   (list '(document
           (eqnarray* (document
                       (tformat
                        (table (row (cell "a") (cell "=")
                                    (cell (concat "b" (label "eq:r1"))))
                               (row (cell "c") (cell "=")
                                    (cell (concat "d" (label "eq:r2")))))))))
         '("eq:r1" "eq:r2") '())
   (list '(document
           (align (document
                   (tformat
                    (table (row (cell "a") (cell (concat "=b" (label "eq:a1"))))
                           (row (cell "c") (cell (concat "=d" (label "eq:a2")))))))))
         '("eq:a1" "eq:a2") '())
   ;; an inline formula
   (list '(document (concat "Let " (math (concat "x" (label "eq:in")))
                            " and " (reference "eq:in") "."))
         '("eq:in") '("eq:in"))))

;; A label inside a formula gives one anchor in front of the formula, with
;; MathJax as with MathML (which both drop the label tag), and the
;; references link to it (#588, #617). Checked on the HTML of the converter,
;; and on the file of the export of the buffer, as File > Export makes it
;; (#666).
(define (check-formula-labels where mathjax? s labels refs)
  ;; the formula is MathJax or MathML
  (check= (list where (if mathjax?
                          (or (string-occurs? "\\(" s)
                              (string-occurs? "\\begin{" s))
                          (string-occurs? "<math" s)))
          (list where #t))
  (for (l labels)
    (check= (list where l (occurrences (string-append "<a id=\"" l "\">") s))
            (list where l 1)))
  (for (l refs)
    (check= (list where l (occurrences (string-append "href=\"#" l "\"") s))
            (list where l 1))))

(define (test-html-formula-labels)
  (check-group "html labels in formulas")
  (with before (std-converter-options "texmacs-stree" "html-stree")
    (test-html-formula-labels-with)
    ;; the options of the export are those of before
    (check= (std-converter-options "texmacs-stree" "html-stree") before)))

(define (test-html-formula-labels-with)
  (for (opts (list (list (cons "texmacs->html:mathjax" "on")
                         (cons "texmacs->html:mathml" "off"))
                   (list (cons "texmacs->html:mathjax" "off")
                         (cons "texmacs->html:mathml" "on"))))
    (with mathjax? (== (cdar opts) "on")
      (for (sample formula-label-samples)
        (with (body labels refs) sample
          (with kind (if mathjax? "mathjax" "mathml")
            (check-formula-labels (list kind body)
                                  mathjax? (apply html-of-buffer body opts)
                                  labels refs)
            (with s (apply html-export-of-buffer body opts)
              (check-formula-labels (list kind "export" body)
                                    mathjax? s labels refs)
              ;; a whole document, which loads MathJax or not
              (check= (list kind "export" body
                            (string-occurs? "<html" s)
                            (string-occurs? "</html>" s)
                            (string-occurs? "npm/mathjax" s))
                      (list kind "export" body #t #t mathjax?)))))))))

;; The LaTeX of the MathJax formulas uses only the macros and environments
;; of MathJax 3 (TeX input, packages base and ams): the accents of the
;; accents package and of TeXmacs (#607), and the arrays which the Html
;; export expands to equations-base inside a formula (#611).
(define (mathjax-of body)
  (html-of-buffer body (cons "texmacs->html:mathjax" "on")
                  (cons "texmacs->html:mathml" "off")))

(define (mathjax-formula-has? body . what)
  ;; the HTML of @body contains each string of @what
  (with s (mathjax-of body)
    (list-and (map (cut string-occurs? <> s) what))))

(define mathjax-unknown
  ;; LaTeX which MathJax does not know
  '("\\ring" "\\invbreve" "\\underaccent" "bracefill"
    "equationsbase" "equations-base" "\\["))

(define (mathjax-unknown-in body)
  (with s (mathjax-of body)
    (list-filter mathjax-unknown (cut string-occurs? <> s))))

(define mathjax-accents
  '("<hat>" "<tilde>" "<bar>" "<vect>" "<breve>" "<invbreve>" "<check>"
    "<abovering>" "<acute>" "<grave>" "<dot>" "<ddot>" "<dddot>" "<ddddot>"
    "<rightarrow>" "<leftarrow>" "<leftrightarrow>"
    "<overbrace>" "<underbrace>" "<poverbrace>" "<punderbrace>"
    "<sqoverbrace>" "<squnderbrace>"))

(define (mathjax-array env . args)
  ;; @env with two rows in an equation, as the LaTeX import makes it
  `(document
    (equation
     (document
      (,env ,@args
            (document (tformat (table (row (cell "a") (cell "=b,"))
                                      (row (cell "c") (cell "=d."))))))))))

(define (test-html-mathjax-formulas)
  (check-group "html mathjax formulas")
  ;; #607: the ring accent is \mathring
  (check-true (mathjax-formula-has? '(math (wide "O" "<abovering>"))
                                    "\\(\\mathring{O}\\)"))
  (check-true (mathjax-formula-has? '(math (wide "O" "<invbreve>"))
                                    "\\overparen{O}"))
  ;; the accents below: \underset at the size of the formula
  (check-true (mathjax-formula-has? '(math (wide* "O" "<hat>"))
                                    "\\underset{\\textstyle\\hat{}}{O}"))
  (check-true (mathjax-formula-has? '(math (wide* "O" "<abovering>"))
                                    "\\underset{\\textstyle\\mathring{}}{O}"))
  (check-true (mathjax-formula-has? '(math (wide* "O" "<invbreve>"))
                                    "\\underset{\\textstyle\\overparen{}}{O}"))
  (check-true (mathjax-formula-has?
               '(math (wide* "O" "<dddot>"))
               "\\underset{\\textstyle\\dddot{\\hphantom{O}}}{O}"))
  ;; a brace above whose tip points down, and conversely
  (check-true (mathjax-formula-has?
               '(math (wide "O" "<underbrace>"))
               "\\overset{\\textstyle\\underbrace{\\hphantom{O}}}{O}"))
  (check-true (mathjax-formula-has?
               '(math (wide* "O" "<overbrace>"))
               "\\underset{\\textstyle\\overbrace{\\hphantom{O}}}{O}"))
  (for (acc mathjax-accents)
    (for (w '(wide wide*))
      (for (x '("O" "xyz"))
        (with body `(math (,w ,x ,acc))
          (check= (list body (mathjax-unknown-in body)) (list body '()))))))
  ;; #611: aligned in an equation, as in the issue
  (with body (mathjax-array 'aligned)
    (check-true (mathjax-formula-has? body "\\begin{aligned}"
                                      "\\end{aligned}"))
    (check= (mathjax-unknown-in body) '()))
  ;; the arrays which the export expands: aligned when the columns are
  ;; aligned right and left in turn, else an array
  (for (env '(aligned* eqsplit eqsplit* align* flalign*))
    (check= (list env (mathjax-formula-has? (mathjax-array env)
                                            "\\begin{aligned}"))
            (list env #t)))
  (for (env '(alignedat alignedat*))
    (check= (list env (mathjax-formula-has? (mathjax-array env "2")
                                            "\\begin{aligned}"))
            (list env #t)))
  (check-true (mathjax-formula-has? (mathjax-array 'gather*)
                                    "\\begin{array}{cc}"))
  (check-true (mathjax-formula-has?
               '(document
                 (equation
                  (document
                   (eqnarray*
                    (document
                     (tformat (table (row (cell "a") (cell "=") (cell "b"))
                                     (row (cell "c") (cell "=") (cell "d")))))))))
               "\\begin{eqnarray*}"))
  ;; arrays of LaTeX which TeXmacs does not define are kept
  (check-true (mathjax-formula-has? (mathjax-array 'gathered)
                                    "\\begin{gathered}"))
  (check-true (mathjax-formula-has? (mathjax-array 'subarray "c")
                                    "\\begin{subarray}{c}"))
  (for (env '(aligned aligned* eqsplit align* gather* eqnarray* multline*
              gathered))
    (with body (mathjax-array env)
      (check= (list env (mathjax-unknown-in body)) (list env '()))))
  (with body (mathjax-array 'alignedat "2")
    (check= (mathjax-unknown-in body) '()))
  ;; the arrays outside formulas are unchanged
  (check-true (mathjax-formula-has?
               '(document
                 (align* (document (tformat (table (row (cell "a")
                                                        (cell "=b")))))))
               "\\begin{array}{rl}")))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Patterns as backgrounds in the Html export
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (pattern-cell-sample bg)
  `(block* (tformat (cwith "1" "1" "1" "1" "cell-background" ,bg)
                    (table (row (cell "a"))))))

(define (test-html-pattern-background)
  (check-group "html export: a pattern as background of a cell")
  (let* ((shipped (url->system
                   (url-resolve "$TEXMACS_PATH/misc/patterns/floral/paisley.png"
                                "r")))
         (found (html-export-of-buffer
                 (pattern-cell-sample `(pattern ,shipped "50px" ""))))
         ;; the image is not (yet) where the document is: the page may
         ;; find it next to it
         (missing (html-export-of-buffer
                   (pattern-cell-sample '(pattern "nowhere-yet.png"
                                                  "100%" "100%"))))
         ;; a name which could break out of the url('...') stays white
         (hostile (html-export-of-buffer
                   (pattern-cell-sample
                    '(pattern "x') ; background:url(javascript:1)"
                              "100%" "100%"))))
         (hostile2 (html-export-of-buffer
                    (pattern-cell-sample
                     '(pattern "javascript:alert(1)" "100%" "100%"))))
         ;; a pattern which is not a background is as before
         (as-color (html-export-of-buffer
                    '(with "color" (pattern "nowhere-yet.png" "100%" "100%")
                       "x")))
         (as-ornament (html-export-of-buffer
                       '(with "ornament-color"
                          (pattern "nowhere-yet.png" "100%" "100%")
                          (ornament "x"))))
         (plain (html-export-of-buffer
                 (pattern-cell-sample "red"))))
    (check-true (string-occurs? "background: url('" found))
    ;; the file which was found, by an address a browser reads: as it is
    ;; on Unix, file:///D:/... for D:\... on Windows
    (check-true (string-occurs? (string-append "background: url('"
                                               (tmhtml-pattern-address shipped)
                                               "')")
                                found))
    (check-true (string-occurs? "/misc/patterns/floral/paisley.png')" found))
    (check-false (string-occurs? "%5c" found))
    (check= (tmhtml-pattern-address "D:\\a\\b c.png") "file:///D:/a/b c.png")
    (check= (tmhtml-pattern-address "c:/a/b.png") "file:///c:/a/b.png")
    (check= (tmhtml-pattern-address "/a/b.png") "/a/b.png")
    (check= (tmhtml-pattern-address "floral/paisley.png") "floral/paisley.png")
    (check-true (string-occurs? "background-size: " found))
    (check-true (string-occurs? "background: url('nowhere-yet.png')" missing))
    (check-true (string-occurs? "background-size: 100% 100%" missing))
    (check-false (string-occurs? "#FFFFFF" missing))
    (for (h (list hostile hostile2))
      (check-true (string-occurs? "background-color: #FFFFFF" h))
      (check-false (string-occurs? "url(" h))
      (check-false (string-occurs? "javascript" h)))
    (for (h (list as-color as-ornament))
      (check-false (string-occurs? "nowhere-yet" h))
      (check-false (string-occurs? "color=\"\"" h))
      (check-false (string-occurs? "color: ;" h))
      (check-false (string-occurs? "color: \"" h)))
    ;; an ordinary color is as before
    (check-true (string-occurs? "background-color: " plain))
    (check-false (string-occurs? "url(" plain))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; MathML import
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; MathML in an HTML document, in the namespace of MathML (as TeXmacs and
;; most tools write it), becomes a math tag, or an equation* with
;; display="block". MathML without the xmlns attribute, as HTML5 allows it,
;; is read in the same way.
(define (test-mathml-import)
  (check-group "mathml import")
  (check= (mathml-import "<mi>x</mi>") '(math "x"))
  (check= (mathml-import "<mi>x</mi><mo>+</mo><mn>1</mn>") '(math "x+1"))
  (check= (mathml-import "<mrow><mi>x</mi><mo>=</mo><mn>12.5</mn></mrow>")
          '(math "x=12.5"))
  (check= (mathml-import "<msup><mi>x</mi><mn>2</mn></msup>")
          '(math (concat "x" (rsup "2"))))
  (check= (mathml-import "<msub><mi>x</mi><mi>i</mi></msub>")
          '(math (concat "x" (rsub "i"))))
  (check= (mathml-import "<msubsup><mi>x</mi><mi>i</mi><mn>2</mn></msubsup>")
          '(math (concat "x" (rsub "i") (rsup "2"))))
  (check= (mathml-import "<mmultiscripts><mi>x</mi><mi>a</mi><mi>b</mi>"
                         "<mprescripts/><mi>c</mi><mi>d</mi></mmultiscripts>")
          '(math (concat (lsup "d") (lsub "c") "x" (rsub "a") (rsup "b"))))
  (check= (mathml-import "<mfrac><mi>a</mi><mi>b</mi></mfrac>") '(math (frac "a" "b")))
  ;; a fraction without a line is a stack
  (check= (mathml-import "<mfrac linethickness=\"0\"><mi>a</mi><mi>b</mi></mfrac>")
          '(math (stack (tformat (table (row (cell "a")) (row (cell "b")))))))
  (check= (mathml-import "<msqrt><mi>x</mi></msqrt>") '(math (sqrt "x")))
  (check= (mathml-import "<mroot><mi>x</mi><mn>3</mn></mroot>") '(math (sqrt "x" "3")))
  ;; the entities and the UTF-8 characters become TeXmacs symbols
  (check= (mathml-import "<mi>&alpha;</mi><mo>&le;</mo><mi>&#x3B2;</mi>")
          '(math "<alpha><leq><beta>"))
  (check= (mathml-import "<mi>" (u8 #x3B1) "</mi>") '(math "<alpha>"))
  (check= (mathml-import "<mo>&rarr;</mo><mo>&InvisibleTimes;</mo><mo>&infin;</mo>")
          '(math "<rightarrow>*<infty>"))
  (check= (mathml-import "<mi>&Ropf;</mi><mi>&Ascr;</mi><mi>&gfr;</mi>")
          '(math "<bbb-R><cal-A><frak-g>"))
  ;; the brackets
  (check= (mathml-import "<mo>(</mo><mi>x</mi><mo>)</mo>")
          '(math (around* "(" "x" ")")))
  (check= (mathml-import "<mrow><mo>(</mo><mi>x</mi><mo>)</mo></mrow>")
          '(math (around* "(" "x" ")")))
  (check= (mathml-import "<mfenced><mi>x</mi><mi>y</mi></mfenced>")
          '(math (around* "(" "xy" ")")))
  ;; under and over
  (check= (mathml-import "<munderover><mo>&sum;</mo><mi>i</mi><mi>n</mi></munderover>")
          '(math (concat (big "sum") (rsub "i") (rsup "n"))))
  (check= (mathml-import "<mover><mi>x</mi><mo>^</mo></mover>") '(math (wide "x" "^")))
  (check= (mathml-import "<mover><mi>x</mi><mo>&#xAF;</mo></mover>")
          '(math (wide "x" "<wide-bar>")))
  (check= (mathml-import "<munder><mi>x</mi><mo>&#x332;</mo></munder>")
          '(math (wide* "x" "<wide-bar>")))
  ;; text, style, enclosures, tables
  (check= (mathml-import "<mtext>if </mtext>") '(math (with "mode" "text" "if")))
  (check= (mathml-import "<ms>str</ms>") '(math (with "mode" "text" "str")))
  (check= (mathml-import "<mstyle mathcolor=\"red\"><mi>x</mi></mstyle>")
          '(math (with "color" "red" "x")))
  (check= (mathml-import "<mi mathvariant=\"bold\">x</mi>")
          '(math (with "math-font-series" "bold" "x")))
  (check= (mathml-import "<menclose notation=\"updiagonalstrike\"><mi>x</mi></menclose>")
          '(math (neg "x")))
  (check= (mathml-import "<mphantom><mi>x</mi></mphantom>") '(math (phantom "x")))
  (check= (mathml-import "<mtable><mtr><mtd><mi>a</mi></mtd><mtd><mi>b</mi></mtd></mtr>"
                         "<mtr><mtd><mi>c</mi></mtd><mtd><mi>d</mi></mtd></mtr></mtable>")
          '(math (tabular (table (row (cell "a") (cell "b"))
                                 (row (cell "c") (cell "d"))))))
  ;; semantics keeps the presentation, without the annotation
  (check= (mathml-import "<semantics><mi>x</mi><annotation encoding=\"TeX\">x"
                         "</annotation></semantics>")
          '(math "x"))
  (check= (mathml-import "<mspace width=\"1em\"/>") '(math ""))
  ;; display="block" makes an equation
  (check= (import (string-append "<math display=\"block\" xmlns=\"http://www.w3.org/"
                                 "1998/Math/MathML\"><mi>x</mi></math>")
                  "html-snippet")
          '(equation* "x"))
  ;; inline in a paragraph; and with a prefix of the namespace
  (check= (import (string-append "<p>Let " (ms "<mi>x</mi>") " be.</p>") "html-snippet")
          '(concat "Let " (math "x") " be."))
  (check= (import (string-append "<m:math xmlns:m=\"http://www.w3.org/1998/Math/"
                                 "MathML\"><m:mi>x</m:mi></m:math>")
                  "html-snippet")
          '(math "x"))
  ;; without xmlns
  (check= (import "<math><mi>x</mi><mo>+</mo><mn>1</mn></math>" "html-snippet")
          '(math "x+1"))
  (check= (import "<math><mfrac><mi>a</mi><mi>b</mi></mfrac></math>" "html-snippet")
          '(math (frac "a" "b")))
  (check= (import "<p>Let <math><mi>x</mi></math> be.</p>" "html-snippet")
          '(concat "Let " (math "x") " be."))
  (check= (import "<math display=\"block\"><mi>x</mi></math>" "html-snippet")
          '(equation* "x"))
  ;; an error is shown in red
  (check= (mathml-import "<merror><mi>x</mi></merror>")
          '(math (with "color" "red" "x"))))

;; TeXmacs -> MathML in HTML -> TeXmacs: the formula comes back in a math
;; tag.
(define (test-mathml-round-trip)
  (check-group "mathml round trip")
  (for-each
   (lambda (x)
     (check= (import (html-math `(with "mode" "math" ,x)) "html-snippet")
             `(math ,x)))
   (list "x" "x+1" "<alpha><leq><beta>" '(frac "a" "b") '(sqrt "x")
         '(sqrt "x" "3") '(concat "x" (rsup "2"))
         '(concat "x" (rsub "i") (rsup "2"))
         '(concat "x" (rsup "2") "+" (frac "a" (sqrt "b")))))
  ;; the bar comes back as the wide bar
  (check= (import (html-math '(with "mode" "math" (wide "x" "<bar>"))) "html-snippet")
          '(math (wide "x" "<wide-bar>")))
  ;; the hat, which the export writes as the entity &Hat;
  (check= (import (html-math '(with "mode" "math" (wide "x" "^"))) "html-snippet")
          '(math (wide "x" "^")))
  (check= (mathml-import "<mover><mi>x</mi><mo>&Hat;</mo></mover>")
          '(math (wide "x" "^")))
  ;; decimal numbers
  (check= (import (html-math '(with "mode" "math" "x=12.5")) "html-snippet")
          '(math "x=12.5"))
  (check= (import (html-math '(concat "a " (with "mode" "math" "x") " b"))
                  "html-snippet")
          '(concat "a " (math "x") " b")))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; XML
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; parse-xml gives an SXML tree under *TOP*: the entities of XML and the
;; character references are replaced, the other entities kept, the CDATA
;; sections are text, the comments are removed, the processing instructions
;; and the doctype are *PI* and *DOCTYPE* nodes, the prefixes of the
;; namespaces are kept as they are.
(define (test-xml-parser)
  (check-group "xml parser")
  (check= (parse-xml "") '(*TOP*))
  (check= (parse-xml "text only") '(*TOP* "text only"))
  (check= (parse-xml "<a/><b/>") '(*TOP* (a) (b)))
  (check= (parse-xml "<a>&lt;&gt;&quot;&apos;&amp;</a>") '(*TOP* (a "<>\"'&")))
  (check= (parse-xml "<a>&#65;&#x42;&#xE9;&#233;&#x1F600;</a>")
          `(*TOP* (a ,(string-append "AB" (u8 #xE9 #xE9 #x1F600)))))
  (check= (parse-xml "<a>&eacute;&alpha;&unknown;</a>")
          '(*TOP* (a "&eacute;&alpha;&unknown;")))
  (check= (parse-xml "<a>&amp</a>") '(*TOP* (a "&")))
  (check= (parse-xml "<!DOCTYPE a [<!ENTITY me \"Myself\">]><a>&me;</a>")
          '(*TOP* (*DOCTYPE* "a") (a "Myself")))
  (check= (parse-xml (string-append "<?xml version=\"1.0\"?><a x=\"1\">t&amp;u<b/>"
                                    "<!-- c --><![CDATA[<raw>&]]><?pi data?></a>"))
          '(*TOP* (*PI* xml "version=\"1.0\"")
                  (a (@ (x "1")) "t&u" (b) "<raw>&" (*PI* pi "data"))))
  (check= (parse-xml "<a><!-- x --><!--y-->b</a>") '(*TOP* (a "b")))
  (check= (parse-xml "<a><![CDATA[]]></a>") '(*TOP* (a "")))
  (check= (parse-xml "<a><![CDATA[x]]>y<![CDATA[z]]></a>") '(*TOP* (a "x" "y" "z")))
  (check= (parse-xml "<?pi?><a/>") '(*TOP* (*PI* pi "") (a)))
  (check= (parse-xml "<a x=\"&lt;&amp;&quot;\" y='a\"b'/>")
          '(*TOP* (a (@ (x "<&\"") (y "a\"b")))))
  ;; the entities of XML are replaced once, in attributes and CDATA too
  (check= (parse-xml "<a x=\"q=1&amp;lt=2&amp;amp;&amp;#65;\"/>")
          '(*TOP* (a (@ (x "q=1&lt=2&amp;&#65;")))))
  (check= (parse-xml "<a><![CDATA[a&amp;b]]></a>") '(*TOP* (a "a&amp;b")))
  (check= (parse-xml (string-append "<!DOCTYPE a [<!ENTITY e \"E&#38;#66;\">"
                                    "<!ENTITY f \"&e;F\">]><a x=\"&f;\">&f;</a>"))
          '(*TOP* (*DOCTYPE* "a") (a (@ (x "EBF")) "EBF")))
  (check= (parse-xml "<a  b = 'single' c=\"d\" >  x  </a>")
          '(*TOP* (a (@ (b "single") (c "d")) "  x  ")))
  (check= (parse-xml "<n:a xmlns:n=\"urn:x\"><n:b n:c=\"d\"/></n:a>")
          '(*TOP* (n:a (@ (xmlns:n "urn:x")) (n:b (@ (n:c "d"))))))
  (check= (parse-xml (string-append "<!DOCTYPE html><a>" (u8 #xE9) "</a>"))
          `(*TOP* (*DOCTYPE* "html") (a ,(u8 #xE9))))
  ;; the parser is lenient: an unclosed element is closed
  (check= (parse-xml "<a><b>unclosed</a>") '(*TOP* (a (b "unclosed"))))
  (check= (parse-xml "<a xml:space=\"preserve\"> </a>")
          '(*TOP* (a (@ (xml:space "preserve")) " ")))
  ;; script and style are raw text in HTML: no elements, no entities
  (check= (parse-html "<script>if (a<b) x;</script>") '(*TOP* (script "if (a<b) x;")))
  (check= (parse-html "<script type=\"text/javascript\">a&amp;&&<p>b</script><p>c</p>")
          '(*TOP* (script (@ (type "text/javascript")) "a&amp;&&<p>b") (p "c")))
  (check= (parse-html "<SCRIPT>x<y</SCRIPT>") '(*TOP* (script "x<y")))
  (check= (parse-html "<Script>x<y</Script><p>c</p>")
          '(*TOP* (script "x<y") (p "c")))
  (check= (parse-html "<script>x</sCrIpT><p>c</p>") '(*TOP* (script "x") (p "c")))
  (check= (parse-html "<script>x</scr") '(*TOP* (script "x</scr")))
  (check= (parse-html "<style>a>b {}</style>") '(*TOP* (style "a>b {}")))
  (check= (parse-html "<script></script><p>c</p>") '(*TOP* (script) (p "c")))
  (check= (parse-xml "<script>a<b/></script>") '(*TOP* (script "a" (b))))
  (check= (import "<script>if (a<b) x;</script><p>after</p>" "html-snippet") "after"))

;; The names of the TeXmacs tags and the strings of TeXmacs in XML (TMML):
;; a character which is not allowed in an XML name, and _, is written
;; _code_; the symbols are written in UTF-8 when they come back as the same
;; symbol, else as tm-sym elements.
(define (test-xml-names)
  (check-group "xml names and cdata")
  (check= (tm->xml-name "equation*") "equation_42_")
  (check= (tm->xml-name "a_b") "a_95_b")
  (check= (tm->xml-name "1x") "_49_x")
  (check= (tm->xml-name "-x.y:z") "_45_x.y:z")
  (check= (tm->xml-name "a b") "a_32_b")
  (check= (tm->xml-name "foo-bar") "foo-bar")
  (for-each (lambda (s) (check= (xml-name->tm (tm->xml-name s)) s))
            '("equation*" "a_b" "1x" "-x.y:z" "a b" "foo-bar" "x<y>" "_"))
  (check= (old-tm->xml-cdata "a&b>c<alpha>d") "a&amp;b&gt;c&alpha;d")
  (check= (old-xml-cdata->tm "a&amp;b&gt;c&alpha;d<e") "a&b<gt>c<alpha>d<less>e")
  (check= (tm->xml-cdata "abc") "abc")
  (check= (tm->xml-cdata "") "")
  (check= (tm->xml-cdata "a&b>c") "a&amp;b&gt;c")
  (check= (tm->xml-cdata "\xe9<alpha>") (u8 #xE9 #x3B1))
  (check= (tm->xml-cdata "x<less>y<gtr>")
          '(!concat "x" (tm-sym "less") "y" (tm-sym "gtr")))
  (check= (tm->xml-cdata "x<foo>y") '(!concat "x" (tm-sym "foo") "y"))
  ;; <#3B1> is written as a symbol, since alpha comes back as <alpha>
  (check= (tm->xml-cdata "<#3B1>") '(tm-sym "#3B1"))
  ;; and so is <#1F600>, which comes back by its name: the name is written
  ;; as the character
  (check= (tm->xml-cdata "<#1F600>") '(tm-sym "#1F600"))
  (check= (tm->xml-cdata "<emoji-grinning-face>") (u8 #x1F600))
  (check= (xml-unspace "  a   b  " #t #t) "a b")
  (check= (xml-unspace "  a   b  " #f #f) " a b ")
  (check= (xml-unspace "  a \n\t b  " #t #f) "a b ")
  (check= (xml-unspace "  a   b  " #f #t) " a b"))

;; TMML with the names and characters above
(define (test-tmml-special)
  (check-group "tmml special")
  (check= (export '(my_tag "y") "tmml-snippet") "<my_95_tag>y</my_95_tag>")
  (check= (export '(foo-bar "y") "tmml-snippet") "<foo-bar>y</foo-bar>")
  (check= (export '(with "my_var" "1" "y") "tmml-snippet")
          "<with my_95_var=\"1\">y</with>")
  (check= (export "<#3B1><#1F600><foo>" "tmml-snippet")
          "<tm-sym>#3B1</tm-sym><tm-sym>#1F600</tm-sym><tm-sym>foo</tm-sym>")
  (check= (export "<emoji-grinning-face>" "tmml-snippet") (u8 #x1F600))
  (check= (export (cork #x10 #x11 #x15 #x16 #x1c) "tmml-snippet")
          (u8 #x201C #x201D #x2013 #x2014 #xFB01))
  (let ((doc (tmfile `(document (foo-bar "x") (my_tag "y") (a.b "z")
                                (equation* (document "w"))
                                "<#3B1><#1F600><foo>\x10\x11\x15\x16\x1c"
                                "a & b <less> c <gtr> d \"q\" 'r'"
                                ,(string-append "a\x09" "b\x0d\x7f\xff")))))
    (check= (import (export doc "tmml-document") "tmml-document") doc)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Encodings
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; The Cork table (corktounicode) is used both ways: every entry of a Cork
;; byte and a code point gives the code point in UTF-8 and back.
(define (test-cork-table)
  (check-group "cork table")
  (let* ((t (read-table "corktounicode"))
         (l (list-filter t (lambda (e) (and (list? e) (= (length e) 2)
                                            (hex-code (car e)) (hex-code (cadr e))
                                            (< (hex-code (car e)) 256))))))
    (check-true (>= (length l) 250))
    (check= (list-filter
             (map (lambda (e)
                    (let ((c (cork (hex-code (car e)))) (u (u8 (hex-code (cadr e)))))
                      (and (!= (cork->utf8 c) u) e)))
                  l)
             identity)
            '())
    (check= (list-filter
             (map (lambda (e)
                    (let ((c (cork (hex-code (car e)))) (u (u8 (hex-code (cadr e)))))
                      (and (!= (utf8->cork u) c) e)))
                  l)
             identity)
            '()))
  ;; the symbols of tmuniversaltounicode: all give their code point, but
  ;; <mu> which is the Greek letter (the micro sign comes back as <mu>);
  ;; all come back but those which have a Cork byte
  (let* ((t (read-table "tmuniversaltounicode"))
         (l (list-filter t (lambda (e) (and (list? e) (= (length e) 2)
                                            (string? (car e))
                                            (string-starts? (car e) "<")
                                            (hex-code (cadr e)))))))
    (check-true (>= (length l) 900))
    (check= (list-filter
             (map (lambda (e)
                    (and (!= (cork->utf8 (car e)) (u8 (hex-code (cadr e)))) e))
                  l)
             identity)
            '(("<mu>" "#B5")))
    (check= (list-filter
             (map (lambda (e)
                    (and (!= (utf8->cork (u8 (hex-code (cadr e)))) (car e))
                         (list (car e) (utf8->cork (u8 (hex-code (cadr e)))))))
                  l)
             identity)
            `(("<sterling>" ,(cork #xbf)) ("<guillemotleft>" ,(cork #x13))
              ("<guillemotright>" ,(cork #x14))))))

;; The symbols of tmuniversaltounicode-extra: all give their code point
;; and come back, since none takes a code point which another table reads
;; back as something else; <mathhyphen> exports to the Cork hyphen, one way.
(define (test-extra-symbols)
  (check-group "extra symbols")
  (let* ((t (read-table "tmuniversaltounicode-extra"))
         (l (list-filter t (lambda (e) (and (list? e) (= (length e) 2)
                                            (string? (car e))
                                            (string-starts? (car e) "<")
                                            (hex-code (cadr e)))))))
    (check-true (>= (length l) 150))
    (check= (list-filter
             (map (lambda (e)
                    (and (!= (cork->utf8 (car e)) (u8 (hex-code (cadr e)))) e))
                  l)
             identity)
            '())
    (check= (list-filter
             (map (lambda (e)
                    (and (!= (utf8->cork (u8 (hex-code (cadr e)))) (car e))
                         (not (member (cadr e) '("#200B")))
                         (list (car e) (utf8->cork (u8 (hex-code (cadr e)))))))
                  l)
             identity)
            '()))
  (check= (cork->utf8 "<mathhyphen>") (u8 #x2010))
  (check= (utf8->cork (u8 #x2010)) (cork #x7f)))

(define greek
  '(("alpha" #x3B1) ("beta" #x3B2) ("gamma" #x3B3) ("delta" #x3B4)
    ("varepsilon" #x3B5) ("zeta" #x3B6) ("eta" #x3B7) ("theta" #x3B8)
    ("iota" #x3B9) ("kappa" #x3BA) ("lambda" #x3BB) ("mu" #x3BC)
    ("nu" #x3BD) ("xi" #x3BE) ("omicron" #x3BF) ("pi" #x3C0) ("rho" #x3C1)
    ("varsigma" #x3C2) ("sigma" #x3C3) ("tau" #x3C4) ("upsilon" #x3C5)
    ("varphi" #x3C6) ("chi" #x3C7) ("psi" #x3C8) ("omega" #x3C9)
    ("Gamma" #x393) ("Delta" #x394) ("Theta" #x398) ("Lambda" #x39B)
    ("Xi" #x39E) ("Pi" #x3A0) ("Sigma" #x3A3) ("Phi" #x3A6) ("Psi" #x3A8)
    ("Omega" #x3A9) ("epsilon" #x3F5) ("phi" #x3D5) ("vartheta" #x3D1)))

(define math-symbols
  '(("leq" #x2264) ("geq" #x2265) ("neq" #x2260) ("infty" #x221E)
    ("rightarrow" #x2192) ("leftarrow" #x2190) ("Rightarrow" #x21D2)
    ("mapsto" #x21A6) ("forall" #x2200) ("exists" #x2203)
    ("partial" #x2202) ("nabla" #x2207) ("in" #x2208) ("emptyset" #x2205)
    ("cap" #x2229) ("cup" #x222A) ("wedge" #x2227) ("vee" #x2228)
    ("approx" #x2248) ("equiv" #x2261) ("subset" #x2282) ("circ" #x2218)
    ("cdot" #x22C5) ("cdots" #x22EF) ("ldots" #x2026) ("langle" #x27E8)
    ("rangle" #x27E9) ("aleph" #x2135) ("ell" #x2113) ("bullet" #x2022)
    ("times" #xD7) ("pm" #xB1) ("neg" #xAC)))

;; The symbols of TeXmacs to UTF-8 and back; one way only: the big
;; operators come back as <big-...>, the symbols which have a variant as
;; the variant.
(define (test-cork-symbols)
  (check-group "cork symbols")
  (for-each (lambda (e)
              (let ((sym (string-append "<" (car e) ">")))
                (check= (cork->utf8 sym) (u8 (cadr e)))
                (when (!= (car e) "mu")
                  (check= (utf8->cork (u8 (cadr e))) sym))))
            (append greek math-symbols))
  (check= (utf8->cork (u8 #xB5)) "<mu>")
  (check= (cork->utf8 "<sum><prod><int>") (u8 #x2211 #x220F #x222B))
  (check= (utf8->cork (u8 #x2211 #x220F #x222B)) "<big-sum><big-prod><big-int>")
  (check= (cork->utf8 "<to><notin><perp><hbar><oplus><otimes>")
          (u8 #x2192 #x2209 #x22A5 #x210F #x2295 #x2297))
  (check= (utf8->cork (u8 #x2192)) "<rightarrow>")
  (check= (utf8->cork (u8 #x211D #x1D538)) "<bbb-R><bbb-A>")
  (check= (cork->utf8 "<less><gtr>") "<>")
  (check= (utf8->cork "<>&") "<less><gtr>&")
  ;; symbols of no character of their own, one way only (#1082)
  (check= (cork->utf8 "<leadsto><wasyleadsto>") (u8 #x219D #x219D))
  (check= (cork->utf8 "<nleqslant><nsubseteqq>")
          (u8 #x2A7D #x338 #x2AC5 #x338))
  (check= (utf8->cork (u8 #x219D)) "<rightsquigarrow>")
  (check= (utf8->cork (u8 #x2A7D #x338 #x2AC5 #x338 #x2A7D))
          "<nleqslant><nsubseteqq><leqslant>")
  ;; an unknown symbol is kept
  (check= (cork->utf8 "<unknownsym>") "<unknownsym>"))

;; Cork bytes: the accented Latin letters are those of Latin-1 where they
;; are there, the others (0x80-0xBF, 0x00-0x1F) are the T1 encoding of TeX.
(define (test-cork-bytes)
  (check-group "cork bytes")
  (check= (cork->utf8 "\xe9\xe0\xef\xc7") (u8 #xE9 #xE0 #xEF #xC7))
  ;; 0xDF is the capital sharp s, written SS, and 0xFF the sharp s
  (check= (cork->utf8 "\xdf\xff") (string-append "SS" (u8 #xDF)))
  (check= (cork->utf8 "\x80\x8a\x9a\xa0\xae\xbf\xd0\xdd\xde\xf0\xfe")
          (u8 #x102 #x141 #x17D #x103 #x151 #xA3 #xD0 #xDD #xDE #xF0 #xFE))
  (check= (cork->utf8 (cork 0 1 2 3 4 5 6 7 8 9 10 11 12))
          (u8 #x60 #xB4 #x2C6 #x2DC #xA8 #x2DD #x2DA #x2C7 #x2D8 #xAF #x2D9
              #xB8 #x2DB))
  (check= (cork->utf8 (cork #x0d #x0e #x0f #x10 #x11 #x12 #x13 #x14 #x15 #x16 #x17))
          (u8 #x201A #x2039 #x203A #x201C #x201D #x201E #xAB #xBB #x2013
              #x2014 #x2060))
  ;; 0x18 (zero of the per mille), 0x1A (dotless j) are one way
  (check= (cork->utf8 (cork #x18 #x19 #x1a #x1b #x1c #x1d #x1e #x1f #x7f))
          (string-append "0" (u8 #x131) "j" (u8 #xFB00 #xFB01 #xFB02 #xFB03
                                              #xFB04 #x2010)))
  (check= (utf8->cork (u8 #xE9 #xE0 #xDF #xFF)) "\xe9\xe0\xff\xb8")
  (check= (utf8->cork (u8 #x201C #x201D #x2018 #x2019)) (cork #x10 #x11 #x60 #x27))
  (check= (utf8->cork (u8 #xAB #xBB #xA7 #xA3)) (cork #x13 #x14 #x9f #xbf))
  (check= (utf8->cork (u8 #xA0)) "<varspace>")
  (check= (utf8->cork (u8 #xFB01)) (cork #x1c))
  (check= (utf8->cork (u8 #x153 #x152 #x131 #x142)) (cork #xf7 #xd7 #x19 #xaa))
  ;; the TeX ligatures of the quotes are made only by the backquote
  (check= (cork->utf8 "``x'' -- ---") (string-append (u8 #x2018 #x2018) "x'' -- ---"))
  ;; per mille
  (check= (cork->utf8 (cork #x25 #x18)) (u8 #x2030)))

;; Characters without a Cork form are written <#xxxx> (upper case
;; hexadecimal), and come back.
(define (test-cork-unicode)
  (check-group "cork unicode")
  (check= (utf8->cork (u8 #x416 #x44F #x430)) "<#416><#44F><#430>")
  (check= (cork->utf8 "<#416><#44F><#430>") (u8 #x416 #x44F #x430))
  (check= (utf8->cork (u8 #x10D3)) "<#10D3>")
  ;; an emoji comes by its name, as alpha does (emoji-test.scm)
  (check= (utf8->cork (u8 #x1F600)) "<emoji-grinning-face>")
  (check= (utf8->cork (u8 #x4E2D #x6587)) "<#4E2D><#6587>")
  (check= (cork->utf8 "<#3B1><#10D3><#1F600>") (u8 #x3B1 #x10D3 #x1F600))
  (check= (cork->utf8 "<#3b1>") (u8 #x3B1))
  ;; <#3B1> gives alpha, which comes back as <alpha>
  (check= (utf8->cork (cork->utf8 "<#3B1>")) "<alpha>")
  (for-each (lambda (s) (check= (cork->utf8 (utf8->cork s)) s))
            (list (u8 #x416 #x430 #x431) (u8 #x5D0 #x5D1) (u8 #x627 #x644)
                  (u8 #x4E2D #x6587) (u8 #x1F600 #x1F680) (u8 #x10D3)
                  (string-append "caf" (u8 #xE9) " na" (u8 #xEF) "ve")))
  ;; bytes which are not UTF-8 are kept
  (check= (utf8->cork "\xff\xfe") "\xff\xfe")
  (check= (utf8->cork "\xc3") "\xc3")
  ;; string-convert with the Cork encoding
  (check= (string-convert "caf\xe9 <alpha>" "Cork" "UTF-8")
          (string-append "caf" (u8 #xE9) " " (u8 #x3B1)))
  (check= (string-convert (string-append "caf" (u8 #xE9) " " (u8 #x3B1)) "UTF-8" "Cork")
          "caf\xe9 <alpha>"))

;; The other encodings: HTML entities, LaTeX accents, T2A (Cyrillic), the
;; source code (UTF-8, but the TeX ligatures of ASCII kept), iconv.
;; Plain text and the Cork bytes 0x08-0x0A (#439, #866). In document text
;; they are the glyphs of the breve, the macron and the dot accent (cork->utf8,
;; the exports); in plain text (cork-text->utf8, the "Cork-text" source of
;; string-convert) 0x09 and 0x0A are a tab and a newline. The import of
;; plain text reads its tabs, newlines and backspaces before the conversion
;; to Cork, and its export writes the glyphs of the document <#AF>, <#2D9>.
(define (test-cork-text)
  (define (dot) (u8 #x2D9))
  (define (macron) (u8 #xAF))
  (define (breve) (u8 #x2D8))
  (define (paste s . opts) (apply import (cons* s "verbatim-snippet" opts)))
  (define (verb t . opts) (apply export (cons* t "verbatim-snippet" opts)))
  (check-group "cork text")
  (check= (cork-text->utf8 "a\nb\tc") "a\nb\tc")
  (check= (cork->utf8 "a\nb\tc") (string-append "a" (dot) "b" (macron) "c"))
  ;; the other bytes are those of cork->utf8 (0x08 the breve, 0x0D U+201A)
  (check= (cork-text->utf8 (string-append (cork 8 #x0d #xe9) "<#2D9><alpha>\n"))
          (string-append (u8 #x2D8 #x201A #xE9 #x2D9 #x3B1) "\n"))
  ;; (0xFF is the sharp s in Cork, 0xDF in Latin-1)
  (check= (string-convert "a\nb\t\xff" "Cork-text" "UTF-8")
          (string-append "a\nb\t" (u8 #xDF)))
  (check= (string-convert "a\nb\t\xff" "Cork-text" "ISO-8859-1") "a\nb\t\xdf")
  (check= (string-convert "a\nb\t<alpha>" "Cork-text" "SourceCode")
          (string-append "a\nb\t" (u8 #x3B1)))
  (check= (string-convert "a\nb\tc" "Cork" "UTF-8")
          (string-append "a" (dot) "b" (macron) "c"))
  (check= (string-convert "a\nb\tc" "Cork" "SourceCode")
          (string-append "a" (dot) "b" (macron) "c"))
  ;; raw HTML is text: its newlines and tabs are kept
  (check= (export '(specific "html" "<less>p<gtr>\nx\ty") "html-snippet")
          "<p>\nx\ty")
  ;; the exports of a document keep the glyphs
  (with s (string-append "a" (cork 9) "b" (cork 10) "c")
    (check= (export s "html-snippet") "a&macr;b&#x02D9;c")
    (check= (export s "latex-snippet") "a\\={}b\\.{}c")
    (check= (export s "tmml-snippet") (string-append "a" (macron) "b" (dot) "c")))
  (check-group "plain text import of the breve, macron and dot accent")
  (check= (paste (dot)) (cork 10))
  (check= (paste (macron)) (cork 9))
  (check= (paste (breve)) (cork 8))
  (check= (paste (string-append "x" (dot) "y" (macron) "z"))
          (string-append "x" (cork 10) "y" (cork 9) "z"))
  (check= (paste (string-append "a" (breve) "b")) (string-append "a" (cork 8) "b"))
  ;; next to a real tab, newline and backspace (the encoding is given: a
  ;; text with a backspace is not guessed to be UTF-8)
  (check= (paste (string-append (dot) "\t" (macron) "\n" (breve)))
          `(document ,(string-append (cork 10) "       " (cork 9)) ,(cork 8)))
  (check= (paste (string-append (dot) "\t" (macron) "\n" (breve) "\nab" (cork 8) "c")
                 (cons "verbatim->texmacs:encoding" "utf-8"))
          `(document ,(string-append (cork 10) "       " (cork 9))
                     ,(cork 8) "ac"))
  (check= (paste (string-append "x\t" (dot) "\ny"))
          `(document ,(string-append "x       " (cork 10)) "y"))
  ;; the tabs go to the next multiple of 8 characters, not bytes
  (check= (paste (string-append (u8 #x3B1) "\tx")) "<alpha>       x")
  (check= (paste (string-append "a" (u8 #x3B1) (cork 8) "b")
                 (cons "verbatim->texmacs:encoding" "utf-8"))
          "ab")
  ;; Latin-1 (0xAF is the macron) and a file of text
  (check= (paste "\xaf\tx\nb" (cons "verbatim->texmacs:encoding" "iso-8859-1"))
          `(document ,(string-append (cork 9) "       x") "b"))
  ;; (the body of the document: its initial environment is tested in formats)
  (check= (cadr (import (string-append "x" (dot)) "verbatim-document"))
          `(body ,(string-append "x" (cork 10))))
  (check-group "plain text export of the breve, macron and dot accent")
  (check= (verb (cork 10 9 8)) (string-append (dot) (macron) (breve)))
  (check= (verb `(document ,(string-append "a" (cork 10)) ,(string-append (cork 9) "b")))
          (string-append "a" (dot) "\n" (macron) "b"))
  (check= (verb (cork 10) (cons "texmacs->verbatim:encoding" "cork")) "<#2D9>")
  (check= (verb (string-append "a" (cork 9 10))
                (cons "texmacs->verbatim:encoding" "iso-8859-1"))
          "a\xaf?")
  (check= (verb (cork 10 9) (cons "texmacs->verbatim:encoding" "SourceCode"))
          (string-append (dot) (macron)))
  (check= (verb (cork 8) (cons "texmacs->verbatim:encoding" "cork")) "<#2D8>")
  ;; the round trip export -> import keeps them, also in Cork, where the
  ;; import keeps the names which the export writes (<less> for a <)
  (with docs (list (cork 10 9 8)
                   (string-append "x" (cork 10) "y" (cork 9) "z" (cork 8) "w")
                   `(document ,(string-append "x" (cork 10) "y")
                              ,(string-append (cork 9 8) "z") "")
                   `(document ,(string-append "a<less>b<gtr><alpha>" (cork 9))
                              "c"))
    (for-each (lambda (d) (check= (paste (verb d)) d)) docs)
    (with c (cons "texmacs->verbatim:encoding" "cork")
      (for-each (lambda (d)
                  (check= (paste (verb d c) (cons "verbatim->texmacs:encoding"
                                                  "cork"))
                          d))
                docs)))
  ;; a text in Cork with a bare < is still encoded
  (check= (paste "a<b" (cons "verbatim->texmacs:encoding" "cork")) "a<less>b")
  (check-group "plain text import of a long line with tabs")
  ;; the column of the tabs is counted as the line is made: a line of
  ;; 400 KB with a tab every 10 bytes took 29 s when it was counted again
  ;; at each tab, and takes some 30 ms (the bound is generous for CI)
  (let* ((line (apply string-append (make-list 40000 "abcdefghi\t")))
         (r (timed (lambda () (paste line)))))
    (check= (string-length (car r)) 640000)
    (check= (substring (car r) 0 20) "abcdefghi       abcd")
    (check-true (< (cdr r) 2000))))

;; A plain text dropped on a document (#918): the interfaces give its UTF-8
;; to dropped-text, which reads it as a pasted text. TMView and the SDL
;; drops of Vue inserted utf8->cork of the text, QTMWidget its raw UTF-8:
;; the newlines and tabs became dot accents and macrons, in one line.
(define (test-dropped-text)
  (define (dot) (u8 #x2D9))
  (define (macron) (u8 #xAF))
  (define (breve) (u8 #x2D8))
  (define (drop s) (st (dropped-text s)))
  (check-group "dropped plain text")
  (check= (drop "abc") "abc")
  (check= (drop "a\nb\tc") '(document "a" "b       c"))
  ;; CR LF and CR are newlines, as in a paste (a CR was a low quote)
  (check= (drop "a\r\nb\rc") '(document "a" "b" "c"))
  (check= (drop (string-append "caf" (u8 #xE9) " " (u8 #x3B1)))
          "caf\xe9 <alpha>")
  ;; the dot accent, macron and breve stay characters, also next to a
  ;; real newline and tab
  (check= (drop (string-append "x" (dot) "y" (macron) "z" (breve)))
          (string-append "x" (cork 10) "y" (cork 9) "z" (cork 8)))
  (check= (drop (string-append (dot) "\t" (macron) "\n" (breve)))
          `(document ,(string-append (cork 10) "       " (cork 9)) ,(cork 8)))
  ;; the same tree as the paste of the same text
  (for (s (list "a\nb\tc" (string-append (u8 #xE9) "\t" (dot) "\n\nz")))
    (check= (drop s) (import s "verbatim-snippet")))
  ;; a full file name stays one string, as dropped-documents reads it
  (check= (drop (string-append "/tmp/caf" (u8 #xE9) ".tm")) "/tmp/caf\xe9.tm"))

;; An HTML dropped on a document, from a web page or a word processor
;; (#927): the interfaces give it to dropped-html, which reads it as a
;; pasted HTML. The drops read only the plain text, without the links,
;; emphasis or lists which a paste of the same selection keeps.
(define (test-dropped-html)
  (define (drop s . text) (st (dropped-html s (if (pair? text) (car text) ""))))
  (define (paste s)
    ;; get_selection (html-snippet to texmacs-snippet) and selection_paste
    (with t (st (convert (convert s "html-snippet" "texmacs-snippet")
                         "texmacs-snippet" "texmacs-tree"))
      (if (and (tm-func? t 'document 1) (!= (cadr t) "")) (cadr t) t)))
  (check-group "dropped html")
  (check= (drop "<b>bold</b> and <a href=\"http://x.org\">link</a>"
                "bold and link")
          '(concat (with "font-series" "bold" "bold") " and "
                   (hlink "link" "http://x.org")))
  (check= (drop "<p>one</p><p>two</p>" "one\ntwo") '(document "one" "two"))
  (check= (drop "<ul><li>a</li><li>b</li></ul>")
          '(itemize (document (concat (item) "a") (concat (item) "b"))))
  (check= (drop (string-append "<em>caf" (u8 #xE9) "</em>")) '(em "caf\xe9"))
  ;; the same tree as the paste of the same HTML
  (for (s (list "<b>bold</b> and <a href=\"http://x.org\">link</a>"
                "<p>one</p><p><i>two</i></p>"
                "<html><body><!--StartFragment--><i>x</i><!--EndFragment--></body></html>"))
    (check= (drop s) (paste s)))
  ;; the black color which the HTML of the clipboard gives is dropped, as
  ;; default_with_simplify does for a paste
  (check= (drop "<span style=\"color:black\">plain</span>") "plain")
  ;; the header of the HTML of the Windows clipboard, and the zeros at the
  ;; end, are removed as in a paste
  (let* ((html "<html><body><i>w</i></body></html>")
         (head (lambda (b e)
                 (string-append "Version:0.9\r\nStartHTML:" b
                                "\r\nEndHTML:" e "\r\nStartFragment:0000000000"
                                "\r\nEndFragment:0000000000\r\n")))
         (n (string-length (head "0000000000" "0000000000")))
         (pad (lambda (k) (with s (number->string k)
                            (string-append (make-string (- 10 (string-length s)) #\0) s))))
         (cf (string-append (head (pad n) (pad (- (+ n (string-length html)) 1)))
                            html (string (integer->char 0)))))
    (check= (drop cf) '(with "font-shape" "italic" "w")))
  ;; an HTML which gives nothing: the plain text, read by dropped-text
  (check= (drop "<span></span>" "a\nb") '(document "a" "b"))
  (check= (drop "<br>" "a\nb") '(document "a" "b"))
  (check= (drop "<p></p><p> </p>" "a\nb") '(document "a" "b"))
  ;; a picture is something
  (check= (car (drop "<img src=\"a.png\">" "a")) 'image)
  (check= (drop "" "a") "a")
  ;; nothing at all: nothing is inserted
  (check= (drop "<p></p><p></p>" "") ""))

(define (test-other-encodings)
  (check-group "other encodings")
  (check= (utf8->html (string-append (u8 #xE9) "<&>" (u8 #x3B1 #x20AC #x221E)))
          "&eacute;&lt;&amp;&gt;&alpha;&euro;&infin;")
  (check= (utf8->html (u8 #x10D3)) "&#x10D3;")
  (check= (utf8->html (u8 #xA0)) "&nbsp;")
  (check= (utf8->html "plain") "plain")
  (check= (html->utf8 "&eacute;&alpha;&euro;&amp;&lt;&nbsp;")
          (string-append (u8 #xE9 #x3B1 #x20AC) "&<" (u8 #xA0)))
  (check= (html->utf8 "&#xE9;") (u8 #xE9))
  (check= (html->utf8 "&bogus;") "&bogus;")
  ;; FIXME: html->utf8 only decodes the hexadecimal references of
  ;; U+0080-U+00FF (hex_entities_to_utf8 in converter.cpp:924), so that it
  ;; does not undo utf8->html: (html->utf8 "&#x10D3;") gives "&#x10D3;",
  ;; expected the UTF-8 of U+10D3; the decimal "&#233;" is not decoded either.
  ;; LaTeX
  (check= (string-convert (string-append "caf" (u8 #xE9) " " (u8 #xDF)) "UTF-8" "LaTeX")
          "caf{\\'e} {\\ss}")
  (check= (string-convert (u8 #xE7 #xF6 #xA7) "UTF-8" "LaTeX")
          "{\\c c}{\\\"o}{\\textsection}")
  (check= (string-convert "{\\'e}{\\ss}{\\c c}" "LaTeX" "UTF-8") (u8 #xE9 #xDF #xE7))
  (check= (string-convert "\\`{\\i}" "LaTeX" "UTF-8") (u8 #xEC))
  (check= (string-convert "plain" "UTF-8" "LaTeX") "plain")
  ;; T2A: the Cyrillic letters are bytes
  (check= (utf8->t2a (string-append (u8 #x416 #x44F #x430) " x"))
          (string-append (cork #xc6 #xff #xe0) " x"))
  (check= (t2a->utf8 (string-append (cork #xc6 #xff #xe0) " x"))
          (string-append (u8 #x416 #x44F #x430) " x"))
  ;; the source code keeps the ASCII ligatures
  (check= (cork->sourcecode "\xe9<alpha>-- ``x''")
          (string-append (u8 #xE9 #x3B1) "-- ``x''"))
  (check= (sourcecode->cork (string-append (u8 #xE9 #x3B1) "--``x''"))
          "\xe9<alpha>--``x''")
  ;; iconv
  (check= (string-convert "caf\xe9" "ISO-8859-1" "UTF-8") (string-append "caf" (u8 #xE9)))
  (check= (string-convert (string-append "caf" (u8 #xE9)) "UTF-8" "ISO-8859-1") "caf\xe9")
  (check= (string-convert "\xe9" "Cork" "ISO-8859-1") "\xe9")
  (check= (string-convert (u8 #x416) "UTF-8" "KOI8-R") (cork #xf6))
  ;; a character which cannot be converted is replaced by U+FFFD, or by ?
  ;; when the target encoding has no U+FFFD, and the conversion goes on
  (check= (string-convert "caf\xe9 x" "UTF-8" "ISO-8859-1") "caf? x")
  (check= (string-convert (string-append "a" (u8 #x20AC) "b") "UTF-8" "ISO-8859-1")
          "a?b")
  (check= (string-convert (string-append (u8 #x3B1) (u8 #x416)) "UTF-8" "KOI8-R")
          (string-append "?" (cork #xf6)))
  (check= (string-convert "ab\xc3" "UTF-8" "ISO-8859-1") "ab?")
  ;; (no hexadecimal digit after \xe9: S7 would read it in the escape)
  (check= (string-convert (string-append "a\xe9" "b\xe9") "ASCII" "UTF-8")
          (string-append "a" (u8 #xFFFD) "b" (u8 #xFFFD)))
  (check= (string-convert (string-append "a\xe9" "b") "ASCII" "Cork")
          "a<#FFFD>b")
  ;; the guess of the encoding of a text
  (check= (guess-wencoding "abc") "ASCII")
  (check= (guess-wencoding (string-append "caf" (u8 #xE9))) "UTF-8")
  (check= (guess-wencoding (string-append (u8 #xFEFF) "caf" (u8 #xE9))) "UTF-8-BOM")
  (check= (guess-wencoding "caf\xe9") "ISO-8859")
  (check= (guess-wencoding (cork #x81 #x82 #x83)) "other")
  ;; ASCII escapes of Cork
  (check= (escape-to-ascii "\xe9\xe0<alpha>\x80x") "\\xe9\\xe0&lt;alpha&gt;\\x80x")
  ;; strings of TeXmacs characters
  (check= (tmstring->list "a\xe9<alpha><#3B1>b") '("a" "\xe9" "<alpha>" "<#3B1>" "b"))
  (check= (tmstring-length "a<alpha><#3B1>b") 4)
  (check= (downgrade-math-letters "<b-x><bbb-R><cal-A><frak-g>") "xRAg")
  (check= (encode-base64 "TeXmacs") "VGVYbWFjcw==")
  (check= (decode-base64 "VGVYbWFjcw==") "TeXmacs"))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Images
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (hex->string h)
  (let loop ((i 0) (acc '()))
    (if (>= i (string-length h)) (list->string (reverse acc))
        (loop (+ i 2)
              (cons (integer->char (string->number (substring h i (+ i 2)) 16))
                    acc)))))

;; small images made by ImageMagick (-strip): a red PNG of 30x20 pixels, a
;; blue GIF of 40x10, a green JPEG of 16x24
(define png-30x20
  (string-append
   "89504e470d0a1a0a0000000d494844520000001e000000140103000000a0651f87"
   "00000003504c5445ff000019e209370000000c4944415408d76360a03d00000064"
   "00015747236a0000000049454e44ae426082"))

(define gif-40x10
  (string-append
   "47494638396128000a00f000000000ff00000021f90400000000002c0000000028"
   "000a00000211848fa9cbed0fa39cb4da8bb3debcfbaf15003b"))

(define jpg-16x24
  (string-append
   "ffd8ffe000104a46494600010100000100010000ffdb004300100b0c0e0c0a100e"
   "0d0e1211101318281a181616183123251d283a333d3c3933383740485c4e404457"
   "453738506d51575f626768673e4d71797064785c656763ffdb0043011112121815"
   "182f1a1a2f6342384263636363636363636363636363636363636363636363636363"
   "6363636363636363636363636363636363636363636363636363ffc00011080018"
   "001003012200021101031101ffc4001500010100000000000000000000000000000005"
   "ffc40014100100000000000000000000000000000000ffc4001501010100000000"
   "000000000000000000000005ffc40014110100000000000000000000000000000000"
   "ffda000c03010002110311003f0088025a30003fffd9"))

(define (bounding-box ps)
  ;; the four numbers of the %%BoundingBox of the PostScript @ps
  (let ((i (string-search-forwards "%%BoundingBox:" 0 ps)))
    (and (>= i 0)
         (let* ((start (+ i 14))
                (end (or (string-index ps #\newline start) (string-length ps)))
                (l (string-tokenize-by-char (substring ps start end) #\space)))
           (map string->number (list-filter l (lambda (x) (!= x ""))))))))

;; a check left out for a missing tool
(define (images-skip what why)
  (display* "  SKIP [" what "] " why "\n"))

;; The size of an image, in points (a pixel is a point when the file gives
;; no resolution), is the bounding box of its PostScript form (image->psdoc,
;; which goes through the convert of ImageMagick for the bitmaps and SVG:
;; without it, every image becomes misc/pixmaps/unknown.eps, and these
;; checks are skipped); an EPS file gives its own bounding box.
(define (test-images)
  (check-group "images")
  (let* ((dir (temp-dir))
         (png (url-append dir "a.png")) (gif (url-append dir "a.gif"))
         (jpg (url-append dir "a.jpg")) (pnm (url-append dir "a.pnm"))
         (svg (url-append dir "a.svg")) (eps (url-append dir "a.eps")))
    (string-save (hex->string png-30x20) png)
    (string-save (hex->string gif-40x10) gif)
    (string-save (hex->string jpg-16x24) jpg)
    (string-save (string-append "P6\n3 2\n255\n" (make-string 18 (integer->char 200)))
                 pnm)
    (string-save (string-append
                  "<?xml version=\"1.0\"?>\n<svg xmlns=\"http://www.w3.org/2000/svg\" "
                  "width=\"50pt\" height=\"25pt\" viewBox=\"0 0 50 25\">"
                  "<rect width=\"50\" height=\"25\" fill=\"red\"/></svg>\n")
                 svg)
    (string-save (string-append "%!PS-Adobe-3.0 EPSF-3.0\n%%BoundingBox: 10 20 110 70\n"
                                "newpath 10 20 moveto 110 70 lineto stroke\n"
                                "showpage\n%%EOF\n")
                 eps)
    (check= (url-size png) 84)
    (check= (map file-format (list png gif jpg pnm svg eps))
            '("png-file" "gif-file" "jpeg-file" "pnm-file" "svg-file"
              "postscript-file"))
    (check= (file-format (string->url "a.JPEG")) "jpeg-file")
    (check= (file-format (string->url "a.tiff")) "tif-file")
    (check-true (file-of-format? png "image"))
    (check-false (file-of-format? (string->url "a.tm") "image"))
    ;; (Qt 6 cannot write PostScript: the bitmaps go to PostScript with the
    ;; convert of ImageMagick, which TeXmacs does not use on Windows, where
    ;; convert is another command; without it image->psdoc gives the
    ;; picture of an unknown image)
    (if (not (has-convert?))
        (images-skip "the PostScript of bitmaps and svg"
                     "no convert of ImageMagick (never used on Windows)")
        (begin
          (check= (bounding-box (image->psdoc png)) '(0 0 30 20))
          (check= (bounding-box (image->psdoc gif)) '(0 0 40 10))
          (check= (bounding-box (image->psdoc jpg)) '(0 0 16 24))
          (check= (bounding-box (image->psdoc pnm)) '(0 0 3 2))
          ;; an SVG has the size it declares, whatever the resolution at
          ;; which ImageMagick renders it (72 dpi for its own renderer, 96
          ;; dpi through rsvg-convert): 50 x 25 pt, and 100 x 40 px, which
          ;; are 75 x 30 pt
          (check= (bounding-box (image->psdoc svg)) '(0 0 50 25))
          (with svg-px (url-append dir "b.svg")
            (string-save (string-append
                          "<?xml version=\"1.0\"?>\n<svg "
                          "xmlns=\"http://www.w3.org/2000/svg\" "
                          "width=\"100px\" height=\"40px\">"
                          "<rect width=\"100\" height=\"40\" fill=\"red\"/>"
                          "</svg>\n")
                         svg-px)
            (check= (bounding-box (image->psdoc svg-px)) '(0 0 75 30)))
          ;; image->postscript goes through the converters of the format
          (check= (bounding-box (image->postscript png)) '(0 0 30 20))))
    (check= (bounding-box (image->postscript eps)) '(10 20 110 70))
    (check-true (string-starts? (image->postscript eps) "%!PS-Adobe"))
    (check= (image->postscript (string->url "a.unknownformat")) "")
    ;; with an external tool, when it is there
    (when (url-exists-in-path? "ps2pdf")
      (let ((pdf (url-append dir "b.pdf")))
        (check= (convert eps "postscript-file" "pdf-file" (cons 'dest pdf)) pdf)
        (check= (and (url-exists? pdf) (substring (string-load pdf) 0 5)) "%PDF-")))
    ;; PDF to EPS by gs-convert, also for a name with a space: the file is
    ;; written and given back (#745: -sOutputFile= was cut from its name)
    (when (url-exists-in-path? "gs")
      (let ((pdf (url-append dir "a b.pdf"))
            (out (url-append dir "a b.eps")))
        (system-copy "$TEXMACS_PATH/misc/pixmaps/unknown.pdf" pdf)
        (check= (convert pdf "pdf-file" "postscript-file" (cons 'dest out))
                out)
        (check-true (and (url-exists? out)
                         (string-starts? (string-load out) "%!PS-Adobe")))))
    (when (and (url-exists-in-path? "rsvg-convert")
               (not (url-exists-in-path? "inkscape")))
      (let ((out (url-append dir "c.png")))
        (check= (convert svg "svg-file" "png-file" (cons 'dest out)) out)
        (check= (and (url-exists? out) (substring (string-load out) 1 4)) "PNG")))))

;; The image formats and their converters (init-images.scm)
(define (test-image-formats)
  (check-group "image formats")
  (for-each
   (lambda (e)
     (check= (list (car e) (format-get-name (car e)) (format-get-suffixes* (car e)))
             e))
   '(("postscript" "Postscript" (tuple "ps" "eps")) ("pdf" "Pdf" (tuple "pdf"))
     ("xfig" "Xfig" (tuple "fig")) ("xmgrace" "Xmgrace" (tuple "agr" "xmgr"))
     ("svg" "Svg" (tuple "svg")) ("geogebra" "Geogebra" (tuple "ggb"))
     ("xpm" "Xpm" (tuple "xpm")) ("jpeg" "Jpeg" (tuple "jpg" "jpeg"))
     ("tif" "Tif" (tuple "tif" "tiff")) ("ppm" "Ppm" (tuple "ppm"))
     ("gif" "Gif" (tuple "gif")) ("png" "Png" (tuple "png"))
     ("pnm" "Pnm" (tuple "pnm"))))
  (check= (format-get-suffixes* "sound")
          '(tuple "au" "cdr" "cvs" "dat" "gsm" "ogg" "snd" "voc" "wav"))
  (check= (format-get-suffixes* "animation") '(tuple "gif"))
  (check= (format-default-suffix "image") "png")
  ;; the image formats are those which a converter takes to PostScript:
  ;; pdf needs Ghostscript (except on Windows), svg inkscape or
  ;; rsvg-convert, ppm the convert of ImageMagick
  (let* ((pdf? (or (os-mingw?) (url-exists-in-path? "gs")))
         (svg? (or (url-exists-in-path? "inkscape")
                   (url-exists-in-path? "rsvg-convert")))
         (ppm? (has-convert?))
         (opt (lambda (ok? l) (if ok? l '()))))
    (with l (cdr (format-get-suffixes* "image"))
      (for-each (lambda (s) (check-true (in? s l)))
                (append '("png" "jpg" "jpeg" "gif" "pnm" "ps" "eps" "tif")
                        (opt pdf? '("pdf")) (opt svg? '("svg"))
                        (opt ppm? '("ppm")))))
    (with l (image-formats)
      (for-each (lambda (f) (check-true (in? f l)))
                (append '("gif" "jpeg" "png" "pnm" "postscript" "tif")
                        (opt pdf? '("pdf")) (opt svg? '("svg"))
                        (opt ppm? '("ppm"))))))
  ;; the bitmaps go to PostScript by image->psdoc, without external tool
  (for-each (lambda (fm)
              (check= (converter-search (string-append fm "-file")
                                        "postscript-document")
                      (list (string-append fm "-file") "postscript-document")))
            '("png" "jpeg" "gif" "tif" "pnm"))
  ;; (fig2ps is a shell script of TeXmacs, which Windows does not run)
  (if (url-exists-in-path? "fig2ps")
      (check= (converter-search "xfig-file" "postscript-file")
              '("xfig-file" "postscript-file"))
      (images-skip "xfig to PostScript" "no fig2ps command")))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Source code formats and the registry
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define code-formats
  ;; format, name, suffixes
  '(("cpp" "C++ source code" ("cpp" "cc" "hpp" "hh"))
    ("julia" "Julia source code" ("jl"))
    ("java" "Java source code" ("java"))
    ("scala" "Scala source code" ("scala" "sc" "sbt"))
    ("json" "JSON" ("json"))
    ("csv" "CSV" ("csv"))
    ("python" "Python source code" ("py"))
    ("scilab" "Scilab source code" ("sce" "sci"))
    ("mathemagix" "Mathemagix source code" ("mmx" "mmh"))
    ("caas" "Caas source code" ())
    ("scheme" "Scheme source code" ("scm"))
    ("code" "Source code" ())))

;; Each source code format is verbatim with the encoding SourceCode: one
;; paragraph per line, the symbols in UTF-8, the ASCII kept as it is (no
;; quotes of TeX), and back. A document is a source file, which keeps its
;; tabs, line ends and encoding (see source-files-test.scm).
(define (test-code-formats)
  (check-group "code formats")
  (for-each
   (lambda (e)
     (let* ((fm (car e))
            (snip (string-append fm "-snippet"))
            (doc (string-append fm "-document")))
       (check-true (format? fm))
       (check= (format-get-name fm) (cadr e))
       (check= (format-get-suffixes* fm) (cons 'tuple (caddr e)))
       (for-each (lambda (s) (check= (format-from-suffix s) fm)) (caddr e))
       (check= (export '(document "x = \"a\\b\" <less> 1" "  y\xe9<alpha>") snip)
               (string-append "x = \"a\\b\" < 1\n  y" (u8 #xE9 #x3B1)))
       (check= (export '(document "x" "y") doc) "x\ny")
       (check= (export "``x'' -- y" snip)
               (if (== fm "code")
                   (string-append (u8 #x2018 #x2018) "x'' -- y")
                   "``x'' -- y"))
       (check= (import (string-append "x = 1\n  y " (u8 #xE9 #x3B1) " <\n") snip)
               '(document "x = 1" "  y \xe9<alpha> <less>" ""))
       (check= (import "x = 1\n  y\n" doc)
               '(document (body (document "x = 1" "  y" ""))
                          (initial (collection
                                    (associate "language" "verbatim")
                                    (associate "font-family" "tt")
                                    (associate "par-first" "0cm")
                                    ;; (to save the file as it was)
                                    (associate "source-encoding" "utf-8")
                                    (associate "source-line-ends" "unix")
                                    (associate "source-indent" "spaces")
                                    ;; (typeset as lines of code)
                                    (associate "code-lines" "true")))))
       (with code '(document "def f(x):" "    return x <less> 1" "" "# \xe9")
         (check= (import (export code snip) snip) code))))
   code-formats)
  ;; the markup is lost; the tabs are kept, as the character <#9>
  (check= (export '(concat "x" (em "y")) "cpp-snippet") "xy")
  (check= (import "a\tb" "python-snippet") "a<#9>b")
  (check= (export "a<#9>b" "python-snippet") "a\tb")
  ;; a Cork byte 0x09 is a macron, not a tab
  (check= (export "a\tb" "python-snippet") (string-append "a" (u8 #xAF) "b"))
  ;; the verbatim export, unlike the source code, makes quotes of ``
  (check= (export "``x''" "verbatim-snippet") (string-append (u8 #x2018 #x2018) "x''"))
  ;; texmacs->code with an explicit encoding
  (check= (texmacs->code (stree->tree "\xe9<alpha>") "utf-8") (u8 #xE9 #x3B1))
  (check= (texmacs->code (stree->tree "\xe9<alpha>") "Cork") "\xe9<alpha>"))

;; The formats reachable from TeXmacs, and back
(define (test-format-registry)
  (check-group "format registry")
  (let ((from (converters-from "texmacs-tree"))
        (to (converters-to "texmacs-tree")))
    (for-each
     (lambda (fm)
       (for-each (lambda (kind)
                   (with x (string-append fm kind)
                     (check-true (in? x from))
                     (check-true (in? x to))))
                 '("-snippet" "-document" "-file")))
     '("cpp" "julia" "java" "scala" "json" "csv" "python" "scilab"
       "mathemagix" "caas" "scheme" "code" "texmacs" "stm" "tmml" "html"
       "verbatim" "latex" "bibtex" "tmbib"))
    ;; latex-class can only be imported
    (check-true (in? "latex-class-document" to))
    (check-false (in? "latex-class-document" from))
    ;; no image or pdf format from TeXmacs trees by convert
    (check-false (in? "png-file" from))
    (check-false (in? "pdf-file" from)))
  ;; the source code formats are not in the import and export menus
  (let ((ex* (converters-from-special* "texmacs-file" "-file" #f))
        (ex (converters-from-special "texmacs-file" "-file" #f))
        (im (converters-to-special "texmacs-file" "-file" #f)))
    (for-each (lambda (fm) (check-true (in? fm ex*)))
              '("cpp" "json" "csv" "python" "scheme" "caas"))
    (for-each (lambda (fm) (check-false (in? fm ex)))
              '("cpp" "json" "csv" "python" "scheme" "caas"))
    (check-true (in? "latex-class" im))
    (check-false (in? "latex-class" ex)))
  ;; the Coq formats are only declared by the Coq plugin, gpg by the
  ;; crypto modules
  (check-false (format? "vernac"))
  (check-false (format? "gallina"))
  (check= (format-from-suffix "v") "generic")
  (check-false (format? "tmu")))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Other C++ parsers
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Coq vernacular: the statements and proofs become coq-... tags
(define (test-vernac)
  (check-group "coq vernacular")
  (check= (st (vernac->texmacs "Lemma foo : True.\nProof. trivial. Qed."))
          '(document (coq-enunciation "" "dark grey" "Lemma" "foo" ": True.")
                     (coq-proof "" "dark grey"
                                (coq-command "" "dark grey" "Proof.")
                                (concat (coq-command "" "dark grey" "trivial.")
                                        " "
                                        (coq-command "" "dark grey" "Qed.")))))
  (check= (st (vernac-document->texmacs "Lemma foo : True."))
          '(document (body (coq-enunciation "" "dark grey" "Lemma" "foo" ": True."))
                     (style (tuple "generic" "coq")))))

;; JSON: objects are attr, arrays tuple, the other values strings (null
;; the empty string); the printer writes the trees back.
;; the answers of the chatbots, as LaTeX documents (ai.cpp): ChatGPT gives
;; its text as it is, Gemini in JSON; the commands of LaTeX which begin
;; with \n are not newlines
(define ai-answer-doc
  (string-append "\\documentclass{article}\n\\begin{document}\n"
                 "$\\nu \\ni x$, $a\\nonumber$ \\noindent b\n"
                 "\\end{document}"))

(define (gemini-answer latex)
  (string-append "{\"candidates\": [{\"content\": {\"parts\": [{\"text\": "
                 (tree->json latex) "\n}]}}]}"))

(define (test-ai-answers)
  (check-group "ai answers")
  (with r '(with "mode" "text"
             (concat (math "<nu><ni>x") ", " (math (concat "a" (no-number)))
                     (no-indent) "b "))
    (check= (st (cpp-ai-latex-output ai-answer-doc "chatgpt" "check")) r)
    ;; (Upsilon adds the answer as it came, folded, after the answer of an
    ;; engine which gives it in JSON)
    (with g (st (cpp-ai-latex-output (gemini-answer ai-answer-doc)
                                     "gemini" "check"))
      (check= (if (func? g 'document) (cadr g) g) r))))

(define (test-json)
  (check-group "json")
  (check= (st (json->tree "{\"a\": [1, 2.5, \"x\"], \"b\": null, \"c\": true}"))
          '(attr "a" (tuple "1" "2.5" "x") "b" "" "c" "true"))
  (check= (st (json->tree "{\"k\": false}")) '(attr "k" "false"))
  (check= (st (json->tree "\"a\\nb\\\"c\\\\\"")) "a\nb\"c\\")
  (check= (st (json->tree "[]")) '(tuple))
  (check= (st (json->tree "{}")) '(attr))
  (check= (tree->json "x\"y") "\"x\\\"y\"")
  (check= (tree->json "a\nb\tc\\") "\"a\\nb\\tc\\\\\"")
  ;; the other control characters as \u00XX (JSON does not allow them raw)
  (check= (tree->json (string #\a (integer->char 1) #\b (integer->char 27)))
          "\"a\\u0001b\\u001b\"")
  (check= (tree->json (stree->tree '(tuple "a"))) "[ \"a\" ]")
  (check= (tree->json (stree->tree '(attr "a" "b"))) "{ \"a\": \"b\" }")
  (check= (tree->json (stree->tree '(attr "a" (tuple "1" "2") "b" (attr "c" "d"))))
          "{\n  \"a\": [\n    \"1\",\n    \"2\"\n  ],\n  \"b\": { \"c\": \"d\" }\n}")
  (check= (tree->json (stree->tree '(tuple (json-number "1") (json-boolean "true")
                                           (json-null))))
          "[\n  1,\n  true,\n  null\n]")
  (check= (tree->json (stree->tree '(frac "a" "b"))) "")
  (with s "{\"a\": [\"1\", \"x\"], \"b\": {\"c\": \"d\"}}"
    (check= (st (json->tree (tree->json (json->tree s)))) (st (json->tree s))))
  ;; an empty array or object
  (check= (tree->json (stree->tree '(tuple))) "[]")
  (check= (tree->json (stree->tree '(attr))) "{}")
  (check= (tree->json (stree->tree '(attr "a" (tuple) "b" (attr))))
          "{\n  \"a\": [],\n  \"b\": {}\n}")
  (check= (tree->json (stree->tree '(tuple (tuple) (attr) (tuple "1"))))
          "[\n  [],\n  {},\n  [ \"1\" ]\n]")
  (with s "{\"a\": [], \"b\": {}}"
    (check= (st (json->tree (tree->json (json->tree s)))) (st (json->tree s))))
  ;; numbers with a sign and an exponent, kept as they are written
  (check= (st (json->tree "[-1, 2e3, -0.5, 1.5E-2, 6e+1]"))
          '(tuple "-1" "2e3" "-0.5" "1.5E-2" "6e+1"))
  ;; the escapes of strings: \f is a form feed, \/ a slash, \u a code
  ;; point in utf8, a surrogate pair one character, an unpaired surrogate
  ;; the replacement character
  (check= (st (json->tree "\"a\\fb\"")) (string-append "a" (string (integer->char 12)) "b"))
  (check= (st (json->tree "\"a\\/b\"")) "a/b")
  (check= (st (json->tree "\"\\u00e9\\u00C9\"")) (u8 #xE9 #xC9))
  (check= (st (json->tree "\"\\ud83d\\ude00\"")) (u8 #x1F600))
  (check= (st (json->tree "\"\\ud83dx\"")) (string-append (u8 #xFFFD) "x"))
  ;; the parser does not fail on what is not JSON: what it can read is kept,
  ;; an unclosed array or object ends with the input, a key without a value
  ;; has the empty string, and what cannot begin a value is skipped
  (check= (st (json->tree "[1, [2")) '(tuple "1" (tuple "2")))
  (check= (st (json->tree "{\"a\": {\"b\": 1")) '(attr "a" (attr "b" "1")))
  (check= (st (json->tree "{\"a\" 1}")) '(attr "a" "" "1" ""))
  (check= (st (json->tree "garbage [1]")) '(tuple "1"))
  (check= (st (json->tree "")) ""))

;; The compressed trees (for the AI tools): the tags become compressed
;; nodes with an identifier, which decompress-tree undoes.
(define (test-compress)
  (check-group "compressed trees")
  (with t (stree->tree '(document "a" (frac "x" "y")))
    (check= (st (compress-tree t)) '(document "a" (compressed "x0" "x" "y")))
    (check= (st (decompress-tree (compress-tree t))) '(document "a" (frac "x" "y")))
    (check= (compress-html t 0)
            (string-append "<body><p>a</p><p><div id=\"x0\">x</div>"
                           "<div id=\"cont-x0\">y</div></p></body>")))
  ;; a code which is not known (of another session of TeXmacs, or garbled
  ;; in the answer) loses its markup, and keeps its text
  (check= (st (decompress-tree
               (stree->tree '(concat "a " (compressed "x999999" "b") " c"))))
          '(concat "a " "b" " c"))
  (check= (st (decompress-html
               "<body><p>a <div id=\"x999999\">b</div> c</p></body>" 0))
          '(document (concat "a " "b" " c")))
  (check= (st (decompress-tree (stree->tree '(compressed "x999999")))) ""))

;; The tables of the codes (#438): each request of AI or LanguageTool has
;; its own, freed once its answer is decompressed, and a chat has its own,
;; freed when its session is closed; the default table is left alone.
(define (compress-table-key-list)
  (map tree->stree (tree-children (compress-table-keys))))

(define (compress-tables-like prefix)
  ;; the tables of compress-table-new with this prefix: <prefix>-<number>
  (with n (+ (string-length prefix) 1)
    (list-filter (compress-table-key-list)
                 (lambda (s)
                   (and (string? s) (string-starts? s (string-append prefix "-"))
                        (> (string-length s) n)
                        (string->number (substring s n (string-length s))))))))

(define (no-ai-request? model)
  ;; no check may reach the network, whatever the preferences: the AI tools
  ;; are only called with a model of no engine (nothing is built or sent)
  (== (cpp-ai-engine model) "unknown"))

(define (compress-table-serial name)
  ;; the number of a table of compress-table-new: <prefix>-<number>
  (with pos (string-search-backwards "-" (string-length name) name)
    (string->number (substring name (+ pos 1) (string-length name)))))

;; The answers of the translation process (ai-translate*), given by a canned
;; engine (no request): an engine often wraps its answer in <p>, which
;; gives a document; it is not nested in the document of the buffer, but
;; its paragraphs take the place of the paragraph (#526).
(define (choices-answer body)
  ;; an answer of Albert (as cpp-ai-output reads it) with this body
  (string-append "{\"choices\":[{\"message\":{\"content\":\"<body>"
                 (string-replace body "\"" "\\\"") "</body>\"}}]}"))

(define ((canned-translate answer) serial tp st next)
  ;; translate-process-one (ai-translate.scm) with the engine replaced by
  ;; @answer, a function of the HTML sent which gives the body answered
  (let* ((t (tree-pointer->tree tp))
         (table (compress-table-new "translate"))
         (t* (with-compress-table table (lambda () (compress-tree t))))
         (in (compressed->html t* 1))
         (n (string-length in))
         (text (if (and (string-starts? in "<body>") (string-ends? in "</body>"))
                   (substring in 6 (- n 7)) in))
         (return (ai-translate-callback serial tp st "albert" next table)))
    (return (choices-answer (answer text)))))

(define (translate-step answer)
  ;; one translation process on the buffer, or its selection, as a user
  ;; action (its changes are one step of the undo history)
  (archive-state)
  (start-editing)
  ((make-process (canned-translate answer) 'translate-check))
  (end-editing))

(define (translate-selection body from to answer)
  ;; the body of a buffer holding @body, once its selection from @from to
  ;; @to (paths in the body) is translated by @answer
  (buffer-set-body (current-buffer) (stree->tree body))
  (selection-set (append (buffer-path) from) (append (buffer-path) to))
  (translate-step (lambda (in) answer))
  (tm->stree (buffer-tree)))

(define translate-pending #f)

(define ((deferred-translate answer) serial tp st next)
  ;; canned-translate, whose answer comes when translate-answer-now is
  ;; called, as the answer of an engine comes after a while
  (set! translate-pending
        (lambda () ((canned-translate (lambda (in) answer))
                    serial tp st next))))

(define (translate-later answer)
  (archive-state)
  (start-editing)
  ((make-process (deferred-translate answer) 'translate-check))
  (end-editing))

(define (translate-answer-now)
  (with f translate-pending
    (set! translate-pending #f)
    (when f (f))))

(define (translate-body body answer)
  ;; the body of a buffer holding @body, once translated
  (buffer-set-body (current-buffer) (stree->tree body))
  (translate-step answer)
  (tm->stree (buffer-tree)))

(define (answer-by l)
  ;; the answer to the paragraph whose HTML is the car of an element of @l,
  ;; the HTML itself to the others
  (lambda (in)
    (with a (assoc in l)
      (if a (cadr a) in))))

(define (answer-first body)
  ;; @body for the paragraph of para (below), the HTML itself for the others
  (lambda (in)
    (if (string-starts? in "it is ") body in)))

(define (test-translate-paragraphs)
  (let* ((old (current-buffer))
         (before (buffer-list))
         (u (new-buffer))
         (para '(concat "it is " (em "b"))))
    (dynamic-wind
      (lambda () (noop))
      (lambda ()
        (switch-to-buffer* u)
        ;; one paragraph in <p>: the paragraph, with its markup
        (check= (translate-body
                 `(document ,para "second")
                 (answer-first "<p>Bonjour <div id=\"x0\">b</div></p>"))
                '(document (concat "Bonjour " (em "b")) "second"))
        ;; two paragraphs: two paragraphs of the document
        (check= (translate-body `(document ,para "second")
                                (answer-first "<p>Un</p>\n<p>Deux</p>\n"))
                '(document "Un" "Deux" "second"))
        ;; without <p>, as before
        (check= (translate-body
                 `(document ,para "second")
                 (answer-first "Bonjour <div id=\"x0\">b</div>"))
                '(document (concat "Bonjour " (em "b")) "second"))
        ;; no empty paragraph for a <p></p> at the end (as ai_post)
        (check= (translate-body `(document ,para "second")
                                (answer-first "<p>Un</p><p></p>"))
                '(document "Un" "second"))
        (check= (translate-body `(document ,para "second")
                                (answer-first "<p>Un</p><p>Deux</p><p></p>"))
                '(document "Un" "Deux" "second"))
        ;; a theorem as a paragraph is left a theorem
        (check= (translate-body
                 '(document (theorem (document "a" "b")) "second")
                 (answer-by
                  '(("<div id=\"x0\"><p>a</p>\n<p>b</p></div>"
                     "<div id=\"x0\"><p>un</p>\n<p>deux</p></div>"))))
                '(document (theorem (document "un" "deux")) "second"))
        ;; one undo gives back the paragraph
        (buffer-set-body u (stree->tree `(document ,para "second")))
        (archive-state) (start-editing) (end-editing) (clear-undo-history)
        (translate-step (answer-first "<p>Un</p>\n<p>Deux</p>"))
        (check= (tm->stree (buffer-tree)) '(document "Un" "Deux" "second"))
        (archive-state) (start-editing) (undo 0) (end-editing)
        (check= (tm->stree (buffer-tree)) `(document ,para "second"))
        ;; the process goes on with the next paragraphs, the first being
        ;; translated into two
        (check= (translate-body
                 '(document "one" "two" "three")
                 (answer-by '(("one" "<p>Un</p><p>Deux</p>")
                              ("two" "<p>Trois</p>")
                              ("three" "Quatre"))))
                '(document "Un" "Deux" "Trois" "Quatre"))
        (check= (translate-body
                 '(document "one" "two" "three")
                 (answer-by '(("two" "<p>Deux</p><p>Trois</p>")
                              ("three" "<p>Quatre</p><p>Cinq</p>"))))
                '(document "one" "Deux" "Trois" "Quatre" "Cinq"))
        (check-false (process-running? 'translate-check))
        ;; empty paragraphs are no answer: the text stays
        (check= (translate-body `(document ,para "second")
                                (answer-first "<p></p>"))
                `(document ,para "second"))
        (check= (translate-body `(document ,para "second")
                                (answer-first "<p></p>\n<p></p>"))
                `(document ,para "second"))
        ;; a selection inside a paragraph (make-process puts it in an
        ;; identity tag): one paragraph in <p> takes its place, several
        ;; split the paragraph, also when the engine kept the identity
        ;; (<div id="x0">) around them
        (check= (translate-selection '(document "it is good" "second")
                                     '(0 3) '(0 5) "<p>was</p>")
                '(document "it was good" "second"))
        (check= (translate-selection '(document "it is good" "second")
                                     '(0 3) '(0 5) "<p>was</p><p>and</p>")
                '(document "it was" "and good" "second"))
        (check= (translate-selection
                 '(document "it is good" "second") '(0 3) '(0 5)
                 "<div id=\"x0\"><p>was</p><p>and</p></div>")
                '(document "it was" "and good" "second"))
        (check= (translate-selection
                 '(document (concat "it is " (em "b"))) '(0 0 3) '(0 0 5)
                 "<p>was</p><p>and</p>")
                '(document "it was" (concat "and " (em "b"))))
        ;; in a theorem and in a cell with a document, the paragraph is
        ;; split; inside em, math, a section title, a cell without a
        ;; document, the paragraphs are joined (no text is lost)
        (check= (translate-selection
                 '(document (theorem (document "it is good")))
                 '(0 0 0 3) '(0 0 0 5) "<p>was</p><p>and</p>")
                '(document (theorem (document "it was" "and good"))))
        (check= (translate-selection
                 '(document (tabular (table (row (cell (document
                                                        "it is good"))))))
                 '(0 0 0 0 0 0 3) '(0 0 0 0 0 0 5) "<p>was</p><p>and</p>")
                '(document (tabular (table (row (cell (document
                                                       "it was"
                                                       "and good")))))))
        (check= (translate-selection
                 '(document (tabular (table (row (cell "it is good")))))
                 '(0 0 0 0 0 3) '(0 0 0 0 0 5) "<p>was</p><p>and</p>")
                '(document (tabular (table (row (cell "it was and good"))))))
        (check= (translate-selection
                 '(document (tabular (table (row (cell "it is good")))))
                 '(0 0 0 0 0 0) '(0 0 0 0 0 10) "<p>was</p><p>and</p>")
                '(document (tabular (table (row (cell "was and"))))))
        (check= (translate-selection
                 '(document (em "is good") "second")
                 '(0 0 0) '(0 0 2) "<p>was</p><p>and</p>")
                '(document (em "was and good") "second"))
        (check= (translate-selection
                 '(document (math "xy+z") "second")
                 '(0 0 0) '(0 0 2) "<p>a</p><p>b</p>")
                '(document (math "a b+z") "second"))
        (check= (translate-selection
                 '(document (section "it is good") "second")
                 '(0 0 3) '(0 0 5) "<p>was</p><p>and</p>")
                '(document (section "it was and good") "second"))
        (check-false (process-running? 'translate-check))
        ;; an answer which comes later does not move the cursor of the user,
        ;; who went on editing elsewhere (a selection is cancelled by any
        ;; change of the buffer: post_notify, edit_modify.cpp)
        (buffer-set-body u (stree->tree '(document "it is good" "other")))
        (selection-set (append (buffer-path) '(0 3))
                       (append (buffer-path) '(0 5)))
        (translate-later "<p>was</p><p>and</p>")
        (go-to (append (buffer-path) '(1 2)))
        (translate-answer-now)
        (check= (tm->stree (buffer-tree))
                '(document "it was" "and good" "other"))
        (check= (cursor-path) (append (buffer-path) '(2 2)))
        (check-false (process-running? 'translate-check))
        ;; an answer for a buffer which is no longer the current one
        (buffer-set-body u (stree->tree '(document "it is good" "other")))
        (selection-set (append (buffer-path) '(0 3))
                       (append (buffer-path) '(0 5)))
        (translate-later "<p>was</p><p>and</p>")
        (let* ((v (new-buffer)))
          (switch-to-buffer* v)
          (buffer-set-body v (stree->tree '(document "elsewhere")))
          (go-end)
          (with c (cursor-path)
            (translate-answer-now)
            (check= (current-buffer) v)
            (check= (tm->stree (buffer-get-body u))
                    '(document "it was" "and good" "other"))
            (check= (tm->stree (buffer-get-body v)) '(document "elsewhere"))
            (check= (cursor-path) c))
          (switch-to-buffer* u))
        (check-false (process-running? 'translate-check))
        ;; LanguageTool: an answer of a paragraph with corrections is a
        ;; concat with spell-error, also if it came back in <p>
        (for (wrap (list (lambda (h) h)
                         (lambda (h) (string-append "<p>" h "</p>"))))
          (buffer-set-body u (stree->tree `(document ,para "second")))
          (let* ((t (tree-ref (buffer-tree) 0))
                 (tp (tree->tree-pointer t))
                 (st (tm->stree t))
                 (table (compress-table-new "lantool"))
                 (html (wrap (with-compress-table table
                               (lambda () (compress-html t 1)))))
                 (pos (string-search-forwards "is " 0 html))
                 (json (string-append
                        "{\"software\":{},\"matches\":[{"
                        "\"message\":\"A verb\","
                        "\"replacements\":[{\"value\":\"was\"}],"
                        "\"offset\":" (number->string pos) ","
                        "\"length\":2,\"rule\":{\"id\":\"A\"}}]}"))
                 (end (make-process-end 'lantool-check))
                 (serial process-serial)
                 (went-on #f))
            (with-compress-table table
              (lambda ()
                ((lantool-processed-one serial tp st
                                        (lambda () (set! went-on #t)))
                 html json)))
            (compress-table-free table)
            (end)
            (check= (tm->stree (buffer-tree))
                    `(document (concat "it " (spell-error "is" "A verb" "was")
                                       " " (em "b"))
                               "second"))
            (check-true went-on))))
      (lambda ()
        (for (b (buffer-list))
          (when (nin? b before) (buffer-close b)))
        (check-restore-buffer old)))))

(define (test-compress-tables)
  (check-group "compression tables")
  (let* ((t (stree->tree '(document (concat "it is " (em "b") " " (frac "x" "y")))))
         (default (compress-table-size ""))
         (t1 (compress-table-new "check"))
         (t2 (compress-table-new "check"))
         (h1 (with-compress-table t1 (lambda () (compress-html t 1))))
         (h2 (with-compress-table t2 (lambda () (compress-html t 1)))))
    ;; codes numbered from x0 in each table: the same HTML in both
    (check-false (== t1 t2))
    (check= h1 h2)
    (check-true (>= (string-search-forwards "id=\"x0\"" 0 h1) 0))
    (check= (compress-table-size t1) 2)
    (check= (compress-table-size "") default)
    ;; the round trip, in the table of the compression
    (check= (st (with-compress-table t1 (lambda () (decompress-html h1 1))))
            (st t))
    ;; freed: the table is gone, and its codes lose their markup, not text
    (compress-table-free t1)
    (check= (compress-table-size t1) -1)
    (check-false (in? t1 (compress-table-key-list)))
    (check= (compress-table-size t2) 2)
    (compress-table-free t2)
    (check= (st (with-compress-table t1 (lambda () (decompress-html h1 1))))
            '(document (concat "it is " "b" " " (concat "x" "y"))))
    ;; and neither decompressing nor compressing makes it again
    (check= (compress-table-size t1) -1)
    (with-compress-table t1 (lambda () (compress-html t 1)))
    (check= (compress-table-size t1) -1)
    (check= (st (with-compress-table t1 (lambda () (decompress-html h1 1))))
            '(document (concat "it is " "b" " " (concat "x" "y"))))
    (check= (compress-tables-like "check") '())
    ;; a callback decompresses in its table, which is freed afterwards
    (with t3 (compress-table-new "check")
      (let* ((h (with-compress-table t3 (lambda () (compress-html t 1))))
             (r ((compress-table-callback t3
                   (lambda (s) (st (decompress-html s 1)))) h)))
        (check= r (st t))
        (check= (compress-table-size t3) -1)))
    ;; also when the callback fails
    (with t4 (compress-table-new "check")
      (catch #t
        (lambda () ((compress-table-callback t4 (lambda () (error "fails")))))
        (lambda args #f))
      (check= (compress-table-size t4) -1))
    ;; Correct (an engine without a command: no request is sent) makes one
    ;; table, between the two tables made here, and frees it
    (when (no-ai-request? "no-such-engine")
      (let* ((before (compress-table-new "check"))
             (r (cpp-ai-correct t "english" "no-such-engine"))
             (after (compress-table-new "check")))
        (check-true (tree? r))
        (check= (- (compress-table-serial after) (compress-table-serial before))
                2)
        (compress-table-free before)
        (compress-table-free after)))
    (check= (compress-tables-like "ai") '())
    ;; a chat keeps its table until its session is stopped; the keys of
    ;; two sessions are not confused, even when their names joined by "-"
    ;; are the same (the connections a-b, c and a, b-c)
    (let* ((k1 (cpp-ai-chat-key "a-b" "c"))
           (k2 (cpp-ai-chat-key "a" "b-c"))
           (u (stree->tree '(document (concat "it is " (em "b")))))
           (clipboard (compress-table-size "ai-clipboard")))
      (check-false (== (tree->stree k1) (tree->stree k2)))
      (compress-table-open k1)
      (compress-table-open k2)
      (with-compress-table k1 (lambda () (compress-html t 1)))
      (with-compress-table k2 (lambda () (compress-html u 1)))
      (check= (compress-table-size k1) 2)
      (check= (compress-table-size k2) 1)
      (connection-stop "a-b" "c")
      (check= (compress-table-size k1) -1)
      (check= (compress-table-size k2) 1)
      (check= (compress-table-size "") default)
      (check= (compress-table-size "ai-clipboard") clipboard)
      (connection-stop "a" "b-c")
      (check= (compress-table-size k2) -1))
    ;; LanguageTool: a check (while no spell process runs, the text comes
    ;; back as its own answer, without a request) and its corrections
    (let* ((h #f) (out #f)
           (return (lambda (html r)
                     (set! h html)
                     (let* ((pos (string-search-forwards "is " 0 html))
                            (json (string-append
                                   "{\"software\":{},\"matches\":[{"
                                   "\"message\":\"A verb\","
                                   "\"replacements\":[{\"value\":\"was\"}],"
                                   "\"offset\":" (number->string pos) ","
                                   "\"length\":2,\"rule\":{\"id\":\"A\"}}]}")))
                       (set! out (st (decompress-html
                                      (lantool-correct html json) 1)))))))
      (check-false (process-running? 'spell))
      (when (not (process-running? 'spell))
        (lantool-process* t return)
        (check= h h1)
        (check= out '(document (concat "it " (spell-error "is" "A verb" "was")
                                       " " (em "b") " " (frac "x" "y"))))
        (check= (compress-tables-like "lantool") '())))
    ;; the answer of a translation: an error of the engine (here the body
    ;; of an HTTP error from Albert, as the Qt request now gives it) is no
    ;; translation, which would replace the paragraph by nothing; with the
    ;; errors of #273, it is an "Error: ..." which stops the process
    (let* ((err "{\"detail\":\"Invalid authentication credentials\"}")
           (ok (string-append "{\"choices\":[{\"message\":{\"content\":"
                              "\"<body><p>Bonjour</p></body>\"}}]}")))
      (check-false (ai-translation-answer? "" "albert"))
      (check-false (ai-translation-answer? #f "albert"))
      (check-true (or (not (ai-translation-answer? err "albert"))
                      (string-starts? (cpp-ai-output err "albert") "Error:")))
      (check-true (ai-translation-answer? ok "albert")))
    ;; the callback of one paragraph of the translation process, given these
    ;; answers directly (no request): the error and the empty answer leave
    ;; the paragraph, the answer with text replaces it (with the markup of
    ;; the codes of its table); the table is freed and the process goes on
    (let* ((old (current-buffer))
           (before (buffer-list))
           (u (new-buffer))
           (para '(concat "it is " (em "b")))
           (body (string-append "<body><p>Bonjour <div id=\\\"x0\\\">b"
                                "</div></p></body>"))
           (answers
            (list (list "{\"detail\":\"Invalid authentication credentials\"}"
                        para)
                  (list "" para)
                  (list (string-append "{\"choices\":[{\"message\":"
                                       "{\"content\":\"" body "\"}}]}")
                        ;; (the answer is a document of one paragraph,
                        ;; which takes the place of the paragraph: #526)
                        '(concat "Bonjour " (em "b")))))
           (end (make-process-end 'translate-check))
           (serial process-serial))
      (dynamic-wind
        (lambda () (noop))
        (lambda ()
          (switch-to-buffer* u)
          (for (a answers)
            (buffer-set-body u (stree->tree `(document ,para "second")))
            (let* ((t (tree-ref (buffer-tree) 0))
                   (tp (tree->tree-pointer t))
                   (st (tm->stree t))
                   (table (compress-table-new "translate"))
                   (went-on #f))
              (with-compress-table table (lambda () (compress-tree t)))
              ((ai-translate-callback serial tp st "albert"
                                      (lambda () (set! went-on #t)) table)
               (car a))
              (check= (tm->stree (tree-ref (buffer-tree) 0)) (cadr a))
              (check= (tree-arity (buffer-tree)) 2)
              (check= (compress-table-size table) -1)
              (check-true went-on))))
        (lambda ()
          (end)
          (for (b (buffer-list))
            (when (nin? b before) (buffer-close b)))
          (check-restore-buffer old))))
    ;; the answers of the translation process in <p> (#526)
    (test-translate-paragraphs)
    ;; the translation process, whose request cannot be launched (an engine
    ;; without a command: cpp-ai-async-eval-command says so, and will not
    ;; call back): the process stops at the first paragraph, whose table is
    ;; freed all the same, and the second one is not tried (one table only,
    ;; between the two made here); both paragraphs are left as they were,
    ;; and their tree pointers detached (one left attached, once collected,
    ;; was used by buffer-close)
    (let* ((m (get-preference "ai")))
      (when (no-ai-request? m)
        (let* ((old (current-buffer))
               (before (buffer-list))
               (u (new-buffer))
               (doc '(document (concat "it is " (em "b")) (concat "c " (em "d")))))
          (dynamic-wind
            (lambda () (noop))
            (lambda ()
              (switch-to-buffer* u)
              (buffer-set-body u (stree->tree doc))
              (go-start)
              (let* ((first (compress-table-new "check"))
                     (dummy (ai-translate* "french"))
                     (last (compress-table-new "check")))
                (check= (- (compress-table-serial last)
                           (compress-table-serial first))
                        2)
                (compress-table-free first)
                (compress-table-free last))
              (check-false (process-running? 'translate))
              (check= (st (buffer-tree)) doc)
              (check= (compress-tables-like "translate") '()))
            (lambda ()
              (ai-abort-translate)
              (for (b (buffer-list))
                (when (nin? b before) (buffer-close b)))
              (check-restore-buffer old)))
          (check-false (process-running? 'translate)))))
    (check= (compress-table-size "") default)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Serializations of special characters
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define all-bytes
  ;; every Cork byte but < and >, which are symbols
  (list->string (list-filter (map integer->char (iota 256))
                             (lambda (c) (nin? c (list #\< #\>))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; HTML export: attribute values and addresses
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; A value of the document which ends up in an attribute (a color, a length,
;; the address of a link, of an image) cannot end the attribute and start
;; another one (onmouseover=...), nor a declaration of the style; a link or an
;; image does not run javascript:.
(define (html-of t) (export t "html-snippet"))

(define (test-html-escape)
  (check-group "html export: attributes and addresses")
  (check= (html-of '(with "color" "red" "text")) "<font color=\"red\">text</font>")
  (check= (html-of '(with "color" "red\" onmouseover=\"alert(1)" "text"))
          "<font color=\"inherit\">text</font>")
  (check= (html-of '(hlink "t" "http://a/b?x=1&y=2"))
          "<a href=\"http://a/b?x=1&amp;y=2\">t</a>")
  (check= (html-of '(hlink "t" "x\" onclick=\"y"))
          "<a href=\"x&quot; onclick=&quot;y\">t</a>")
  (check= (html-of '(hlink "t" "javascript:alert(1)")) "<a href=\"#\">t</a>")
  (check= (html-of '(hlink "t" " Java&#9;script&colon;alert(1)"))
          "<a href=\" Java&amp;#9;script&amp;colon;alert(1)\">t</a>")
  (check= (tmhtml-safe-url " Java&#9;script&colon;alert(1)") "#")
  (check= (html-of '(hlink "t" "data:text/html,x")) "<a href=\"#\">t</a>")
  (check= (html-of '(hlink "t" "sec.html#a")) "<a href=\"sec.html#a\">t</a>")
  (check= (html-of '(html-div-class "c\" onclick=\"x" "t"))
          "<div class=\"c&quot; onclick=&quot;x\">\n  t\n</div>")
  ;; the colors and the lengths of the styles (the tables of the editor
  ;; need the expansion of its style macros, and give nothing here)
  (check= (tmcolor->htmlcolor "#ff0000") "#ff0000")
  (check= (tmcolor->htmlcolor "pastel red") "#ffdfdf")
  (check= (tmbgcolor->htmlbgcolor "#ff0000") "#ff0000")
  (check= (tmcolor->htmlcolor "red\" onmouseover=\"alert(1)") "inherit")
  (check= (tmcolor->htmlcolor "red; position: fixed") "inherit")
  (check= (tmbgcolor->htmlbgcolor "red}</style><script>") "inherit")
  (check= (tmcolor->htmlcolor "url(javascript:alert(1))") "inherit")
  (check= (tmlength->htmllength "1cm") "1cm")
  (check= (tmlength->htmllength "1cm; position: fixed") #f)
  ;; obfuscated schemes: numeric references with leading zeros, without ;
  (for (u '("&#106;avascript:1" "javascript&#0058;1" "javascript&#x003a;1"
            "javascript&#58 1" "&#x6A;avascript&colon;alert(1)" "JaVa\tScRiPt:1"))
    (check= (tmhtml-safe-url u) "#"))
  (check= (tmhtml-safe-url "page.html?a=1&b=2") "page.html?a=1&b=2")
  ;; the full documents, as File > Export makes them
  (let* ((cell (lambda (bg)
                 (html-of-buffer
                  `(document (tabular (tformat (cwith "1" "1" "1" "1" "cell-background" ,bg)
                                               (table (row (cell "a")))))))))
         (hostile "red\" onmouseover=\"alert(1)"))
    (check-false (string-occurs? "onmouseover" (cell hostile)))
    (check-true (string-occurs? "inherit" (cell hostile)))
    (check-true (string-occurs? "background-color: #ff0000" (cell "#ff0000")))
    )
  ;; The patterns: the export of a document turns a pattern into a white
  ;; background (an issue of its own), so the cell is converted here by
  ;; tmhtml-tformat on a tree which was not expanded.
  (let ((pat (lambda (u)
               (apply string-append
                      (map serialize-html
                           (tmhtml-tformat
                            `((cwith "1" "1" "1" "1" "cell-background"
                                     (pattern ,u "100%" "100%" "red"))
                              (table (row (cell "a"))))))))))
    (check-false (string-occurs? "javascript" (pat "javascript:alert(1)")))
    (check-true (string-occurs? "url('x%27%29%3bb:url%28http://evil/x')"
                                (pat "x');b:url(http://evil/x")))
    (check-false (string-occurs? "');position" (pat "x.png');position:fixed;b:url('")))
    (check-true (string-occurs? "background: url('x.png'); background-size: 100% 100%"
                                (pat "x.png")))
    (check-true (string-occurs? "data:image/png;base64,AA"
                                (pat "data:image/png;base64,AA"))))
  ;; the addresses with characters beyond Latin 1 (Guile 1.8: integer->char
  ;; stops at 255)
  (for (u '("http://a/<#43B>.html" "http://a/<#20AC>x" "<#4E2D>.html"))
    (check-true (string? (html-of-buffer `(document (hlink "t" ,u)))))
    (check-true (string? (html-of-buffer `(document (image ,u "1cm" "1cm" "" "")))))
    (check-true (string? (html-of-buffer `(document (html-video ,u "1" "2"))))))
  (check= (tmhtml-safe-url "http://a/&#1083;&#8217;x") "http://a/&#1083;&#8217;x")
  (check= (tmhtml-safe-url "&#1083;javascript:1") "&#1083;javascript:1")
  (check-false (string-occurs? "javascript"
               (html-of-buffer
                '(document (image "&#x6A;avascript&colon;alert(1).png" "1cm" "1cm" "" "")))))
  (check-false (string-occurs? "\" onerror"
               (html-of-buffer
                '(document (html-video "a\" onerror=\"x" "1" "2")))))
  ;; values which are not lengths or numbers do not crash the export
  (check-true (string? (html-of-buffer '(document (with "font-size" "big" "text")))))
  (check-true (string? (html-of-buffer
                        '(document (with "ornament-border" "x" "ornament-hpadding" "y" "t")))))
  (check= (tmhtml-safe-url "javascript:x" #t) "#")
  (check= (tmhtml-safe-url "data:image/png;base64,AA" #t) "data:image/png;base64,AA")
  (check= (tmhtml-safe-url "data:image/svg+xml,x" #t) "#")
  (check= (tmhtml-safe-url "images/a.png" #t) "images/a.png")
  (check= (htmlout-attribute-value "a\"b<c>d&e&amp;f&#9;") "a&quot;b&lt;c&gt;d&amp;e&amp;f&#9;"))

(define (test-serialize-special)
  (check-group "special characters")
  ;; tm: the control characters are written \@ + code
  (check= (serialize-texmacs-snippet (stree->tree (cork 0 9 10 13 #x1f #x7f #x80 #xff)))
          (string-append "\\0\\t\\n\\M\\_" (cork #x7f #x80 #xff)))
  (check= (serialize-texmacs-snippet (stree->tree "<#1F600><alpha>\\<less>"))
          "\\<#1F600\\>\\<alpha\\>\\\\\\<less\\>")
  (check= (st (parse-texmacs-snippet (serialize-texmacs-snippet (stree->tree all-bytes))))
          `(document ,all-bytes))
  ;; stm
  ;; the tabs and newlines are kept; the quote and the backslash are
  ;; escaped twice (once for TeXmacs, once for Scheme), and the reader
  ;; takes both the doubled and the plain Scheme escapes
  (check= (texmacs->stm (stree->tree (cork 9 10 34 92)))
          (cork 34 9 10 92 92 92 34 92 92 92 92 34))
  (check= (st (stm-snippet->texmacs (cork 34 97 92 92 92 34 98 34))) "a\"b")
  (check= (st (stm-snippet->texmacs (cork 34 97 92 34 98 34))) "a\"b")
  (check= (st (stm-snippet->texmacs (texmacs->stm (stree->tree all-bytes)))) all-bytes)
  ;; tmml: the Cork bytes are written in UTF-8, and come back
  (check= (export (cork 0 9 #x7f #xff) "tmml-snippet") (u8 #x60 #xAF #x2010 #xDF))
  ;; the bytes which are one way to Unicode (0x18 zero, 0x1A j, 0xDF SS)
  ;; are lost
  (with two-way (list->string (list-filter (string->list all-bytes)
                                           (lambda (c) (nin? (char->integer c)
                                                             '(#x18 #x1a #xdf)))))
    (check= (import (export (tmfile `(document ,two-way)) "tmml-document")
                    "tmml-document")
            (tmfile `(document ,two-way))))
  (check= (import (export (cork #x18 #x1a #xdf) "tmml-snippet") "tmml-snippet") "0jSS")
  ;; a whole document
  (with doc (tmfile `(document ,all-bytes "<#1F600><alpha><foo>"))
    (check= (st (parse-texmacs (serialize-texmacs (stree->tree doc)))) doc)
    (check= (import (export doc "stm-document") "stm-document") doc))
  ;; the spaces at the end of a paragraph of a document are kept
  (with doc (tmfile '(document "a " "b " (concat "c" (em "d "))))
    (check= (st (parse-texmacs (serialize-texmacs (stree->tree doc)))) doc))
  (check= (st (parse-texmacs-snippet (serialize-texmacs-snippet
                                      (stree->tree '(document "a b " "c")))))
          '(document "a b " "c"))
  ;; and the space at the very end of a snippet
  (check= (serialize-texmacs-snippet (stree->tree "a ")) "a\\ ")
  (check= (st (parse-texmacs-snippet (serialize-texmacs-snippet (stree->tree "a "))))
          '(document "a "))
  (check= (st (parse-texmacs-snippet (serialize-texmacs-snippet
                                      (stree->tree '(document "a" "b ")))))
          '(document "a" "b "))
  (check= (st (parse-texmacs-snippet (serialize-texmacs-snippet
                                      (stree->tree '(concat (em "a") " ")))))
          '(document (concat (em "a") " ")))
  ;; stree <-> tree
  (check= (st (stree->tree '(concat "a" "b"))) '(concat "a" "b"))
  (check= (st (stree->tree 'foo)) "foo")
  (check= (st (stree->tree 12)) "12")
  (check= (st (stree->tree '(document))) '(document))
  (check= (tm->stree (stree->tree '(concat "a" (em "b")))) '(concat "a" (em "b")))
  (check= (tm->stree "x") "x")
  (check= (st (tm->tree '(frac "a" "b"))) '(frac "a" "b"))
  (check= (st (string->tree all-bytes)) all-bytes)
  (check= (tree->string (stree->tree all-bytes)) all-bytes))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Big documents
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (big-document n)
  (cons 'document
        (map (lambda (i)
               `(concat ,(string-append "Paragraph " (number->string i) " with ")
                        (em "emphasis")
                        " and <alpha> \xe9 " (with "mode" "math" (frac "a" "b"))))
             (iota n))))

(define (timed thunk)
  ;; the value of @thunk and the time it took in ms
  (let* ((t0 (texmacs-time))
         (r (thunk)))
    (cons r (- (texmacs-time) t0))))

;; The time of a conversion depends on the machine: on the shared runners
;; of CI the tmml check (the only one of about 1 s: the others take some
;; 10 ms) took 2003, 2101 and 2161 ms against a limit of 2 s. What these
;; checks are meant to catch is a conversion which does not scale (a loop
;; over the document in a loop over its paragraphs, 8 times as long for a
;; document 4 times as long...), so each conversion is also timed on 250
;; paragraphs, in the same process (a slow machine is slow for both), and the
;; big one may take at most scaling-factor times the small one (linear is 8,
;; 7 to 9 measured for tmml, quadratic 64), but at least 4 s (the small
;; times are too short, and noisy, to be a reference) and at most 10 s.
(define scaling-small 250)
(define scaling-big 2000)
(define scaling-factor 20)

(define (scaling-limit small-ms)
  ;; the limit in ms of the big run, from the time of the small one
  (min 10000 (max 4000 (* scaling-factor small-ms))))

(define (fastest-run thunk tries ok?)
  ;; @thunk timed up to @tries times, until once with a time in ms which
  ;; satisfies @ok?: a run may be slow for a moment (the garbage collector,
  ;; a neighbour on a shared runner), while a slow conversion stays slow
  (with r (timed thunk)
    (if (or (<= tries 1) (ok? (cdr r))) r
        (with r2 (fastest-run thunk (- tries 1) ok?)
          (if (< (cdr r2) (cdr r)) r2 r)))))

(define (check-fast what make expect)
  ;; the thunk (make n) of a conversion of a document of @n paragraphs gives
  ;; (expect n), and the big run takes at most (scaling-limit small-time) ms
  (check-fast-sizes what make expect scaling-small scaling-big "paragraphs"))

(define (check-fast-sizes what make expect small big unit)
  ;; check-fast with a small run of @small @unit and a big one of @big
  (let* ((rs (check-run (lambda ()
                          (fastest-run (make small) 3
                                       (lambda (ms) #f)))))
         (limit (if (and (pair? rs) (integer? (cdr rs)))
                    (scaling-limit (cdr rs))
                    4000))
         (rb (check-run (lambda ()
                          (fastest-run (make big) 3
                                       (lambda (ms) (< ms limit)))))))
    (cond ((and (pair? rs) (== (car rs) 'error))
           (check-report #f what (object->string rs)))
          ((and (pair? rb) (== (car rb) 'error))
           (check-report #f what (object->string rb)))
          (else
           (check-report (equal? (car rs) (expect small))
                         what "wrong result")
           (check-report (equal? (car rb) (expect big))
                         what "wrong result")
           (check-report (< (cdr rb) limit)
                         (string-append what " scales")
                         (string-append (number->string (cdr rb)) " ms for "
                                        (number->string big)
                                        " " unit ", "
                                        (number->string (cdr rs)) " ms for "
                                        (number->string small)
                                        ", limit "
                                        (number->string limit)))))))

(define (big-file n)
  (tmfile (big-document n)))

;; A document of 2000 paragraphs goes through each serialization and back,
;; in at most 20 times the time of one of 250 paragraphs (4 s at least).
(define (test-big-document)
  (check-group "big document")
  (with s (serialize-texmacs (stree->tree (big-file 2000)))
    (check-true (> (string-length s) 100000)))
  (check-fast "stree->tree"
              (lambda (n) (with doc (big-file n) (lambda () (st (stree->tree doc)))))
              big-file)
  (check-fast "tree->stree"
              (lambda (n) (with t (stree->tree (big-file n))
                            (lambda () (tree->stree t))))
              big-file)
  (check-fast "tm"
              (lambda (n) (with t (stree->tree (big-file n))
                            (lambda () (st (parse-texmacs (serialize-texmacs t))))))
              big-file)
  (check-fast "stm"
              (lambda (n) (with doc (big-file n)
                            (lambda () (import (export doc "stm-document")
                                               "stm-document"))))
              big-file)
  (check-fast "tmml"
              (lambda (n) (with doc (big-file n)
                            (lambda () (import (export doc "tmml-document")
                                               "tmml-document"))))
              big-file)
  (check-fast "verbatim"
              (lambda (n) (with body (big-document n)
                            (lambda () (length (cdr (import (export body "verbatim-snippet")
                                                            "verbatim-snippet"))))))
              identity)
  (check-fast "texmacs-file"
              (lambda (n) (with doc (big-file n)
                            (lambda ()
                              (let* ((u (export doc "texmacs-file"))
                                     (r (st (convert u "texmacs-file" "texmacs-tree"))))
                                (system-remove u)
                                r))))
              big-file)
  (with body (cons 'document (make-list 2000 "x"))
    (check= (length (cdr (import (export body "html-snippet") "html-snippet"))) 2000))
  ;; 4000 elements at the top, a paragraph and a table for the fraction
  (with body (cons 'document (make-list 2000 '(concat "a" (with "mode" "math"
                                                                (frac "a" "b")))))
    (check= (length (cdr (import (export body "html-snippet") "html-snippet"))) 4000)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The export to PDF
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; The native PDF writer does not compress the objects of the outline and
;; of the links, which are read in the file. The buffer is exported as soon
;; as it is loaded, as texmacs -c does: its hyperlinks are in the PDF. The
;; title of a bookmark is a hexadecimal string (UTF-16BE) without escapes,
;; and a URI a literal string in which ( ) and \ are escaped. The writer on
;; MuPDF (the one of the Vue builds) leaves out the spaces and writes the
;; title as a literal string, escaped as a URI is.
(define (test-pdf-export)
  (check-group "pdf export")
  (if (not (and (supports-native-pdf?) (get-boolean-preference "native pdf")))
      (images-skip "pdf export" "no native PDF writer")
      (let* ((tm (url-append (temp-dir) "links.tm"))
             (pdf (url-append (temp-dir) "links.pdf"))
             (old (current-buffer))
             (before (buffer-list))
             (body `(document
                      (section "f(x)")
                      (concat "See " (hlink "one" "https://example.org/a)b")
                              " and " (hlink "two" "https://example.org/a\\b")
                              "."))))
        (string-save (serialize-texmacs (stree->tree (tmfile body))) tm)
        (load-buffer tm :strict)
        (export-buffer pdf)
        (for (b (buffer-list))
          (when (nin? b before) (buffer-close b)))
        (check-restore-buffer old)
        (with s (if (url-exists? pdf) (string-load pdf) "")
          (define (has? what) (>= (string-search-forwards what 0 s) 0))
          (check-true (string-starts? s "%PDF-"))
          (check-true (or (has? "/Title <FEFF003100200066002800780029>")
                          (has? "/Title(1 f\\(x\\))")))
          (check-true (or (has? "/URI (https://example.org/a\\)b)")
                          (has? "/URI(https://example.org/a\\)b)")))
          (check-true (or (has? "/URI (https://example.org/a\\\\b)")
                          (has? "/URI(https://example.org/a\\\\b)")))))))

;; #945: a tagged PDF (PDF/UA-1), by the writer on MuPDF when it is asked
;; for (TEXMACS_PDF_TAGGED=1, or the preference texmacs->pdf:tagged): a
;; structure tree in the catalog, which says the PDF is marked and in which
;; language, the headings, paragraphs, lists, formulas (with their LaTeX as
;; alternate description) and links of the document as structure elements,
;; and the links with a description and their place in the structure.
(define (test-tagged-pdf-export)
  (check-group "tagged pdf export")
  (if (not (and (supports-native-pdf?) (get-boolean-preference "native pdf")))
      (images-skip "tagged pdf export" "no native PDF writer")
      (let* ((tm (url-append (temp-dir) "tagged.tm"))
             (pdf (url-append (temp-dir) "tagged.pdf"))
             (old (current-buffer))
             (before (buffer-list))
             (env (getenv "TEXMACS_PDF_TAGGED"))
             (body `(document
                      (section "Title")
                      (concat "See " (hlink "the site" "https://example.org")
                              " and " (math "x+1") ".")
                      (itemize (document (concat (item) "One")
                                         (concat (item) "Two")))
                      (with "image-alt" "A drawing"
                        (image (tuple (raw-data ,(export-png)) "png")
                               "1cm" "" "" "")))))
        (string-save (serialize-texmacs (stree->tree (tmfile body))) tm)
        (load-buffer tm :strict)
        (system-setenv "TEXMACS_PDF_TAGGED" "1")
        (export-buffer pdf)
        (system-setenv "TEXMACS_PDF_TAGGED" (or env ""))
        (for (b (buffer-list))
          (when (nin? b before) (buffer-close b)))
        (check-restore-buffer old)
        (with s (if (url-exists? pdf) (string-load pdf) "")
          ;; (the writers differ by their spaces: none is compared)
          (define s* (string-replace
                      (string-replace
                       (string-replace (string-replace s " " "") "\t" "")
                       "\r" "") "\n" ""))
          (define (has? what)
            (>= (string-search-forwards (string-replace what " " "") 0 s*) 0))
          (check-true (string-starts? s "%PDF-"))
          (check-true (has? "/StructTreeRoot"))
          (check-true (has? "/MarkInfo<</Marked true>>"))
          (check-true (has? "/Lang(en-US)"))
          (check-true (has? "/DisplayDocTitle true"))
          (check-true (has? "/Type/Metadata"))
          (check-true (has? "/S/H1"))
          (check-true (has? "/S/P"))
          (check-true (has? "/S/L"))
          (check-true (has? "/S/LI"))
          (check-true (has? "/S/Lbl"))
          (check-true (has? "/S/LBody"))
          (check-true (has? "/S/Formula"))
          (check-true (has? "/Alt(x + 1)"))
          (check-true (has? "/S/Link"))
          (check-true (has? "/Contents(https://example.org)"))
          (check-true (has? "/S/Figure"))
          (check-true (has? "/Alt(A drawing)"))
          (check-true (has? "/StructParents 0"))
          (check-true (has? "/Tabs/S"))))))

;; An included document is tagged too: its content keeps its places while the
;; tagged PDF is typeset (the body of the buffer, with the include replaced
;; by what it includes, for that time), and the buffer is as it was after.
(define (test-tagged-pdf-include)
  (check-group "tagged pdf export: an included document")
  (if (not (and (supports-native-pdf?) (get-boolean-preference "native pdf")))
      (images-skip "tagged pdf include" "no native PDF writer")
      (let* ((part (url-append (temp-dir) "tagged-part.tm"))
             (tm (url-append (temp-dir) "tagged-main.tm"))
             (pdf (url-append (temp-dir) "tagged-main.pdf"))
             (old (current-buffer))
             (before (buffer-list))
             (env (getenv "TEXMACS_PDF_TAGGED")))
        (string-save (serialize-texmacs
                      (stree->tree
                       (tmfile `(document (section "Part")
                                          (concat "So " (math "y+2") ".")))))
                     part)
        (string-save (serialize-texmacs
                      (stree->tree
                       (tmfile `(document (section "Main") "Main."
                                          (include "tagged-part.tm")
                                          "End."))))
                     tm)
        (load-buffer tm :strict)
        (switch-to-buffer tm)
        (update-forced)
        (let ((body (tree->stree (buffer-tree)))
              (parts (tree->stree (get-auxiliary "parts")))
              (refs (sort (list-references* #f) string<?)))
          (system-setenv "TEXMACS_PDF_TAGGED" "1")
          (export-buffer pdf)
          (system-setenv "TEXMACS_PDF_TAGGED" (or env ""))
          (check-true (== (tree->stree (buffer-tree)) body))
          ;; (the labels of the tags keep their numbers when the document
          ;; is typeset again: the expanded body numbers them as the body)
          (update-current-buffer)
          (update-forced)
          (check-true (== (sort (list-references* #f) string<?) refs))
          ;; (the typesetting of the expanded body does not stay in the
          ;; auxiliary data of the document, which a save would write)
          (check-true (== (tree->stree (get-auxiliary "parts")) parts))
          (check-false (buffer-modified? tm)))
        (for (b (buffer-list))
          (when (nin? b before) (buffer-close b)))
        (check-restore-buffer old)
        (with s (if (url-exists? pdf) (string-load pdf) "")
          (define s* (string-replace
                      (string-replace
                       (string-replace (string-replace s " " "") "\t" "")
                       "\r" "") "\n" ""))
          (define (has? what)
            (>= (string-search-forwards (string-replace what " " "") 0 s*) 0))
          (check-true (has? "/StructTreeRoot"))
          (check-true (has? "/S/H1"))
          (check-true (has? "/Alt(y + 2)"))))))

;; A document which includes itself (twice) is expanded once: the typesetter
;; reports the cycle, as without tagging (the expansion grew as 2^16 before)
;; A picture which is itself a tagged PDF, of no alternative text of the
;; user's: its structure is grafted in place of its Figure (a Div), its
;; marked content referred to in its form (/Stm, /StructParents); with an
;; alternative text, it is a Figure (docs/pdf-tagging.md)
(define (test-tagged-pdf-graft)
  (check-group "tagged pdf export: a tagged picture")
  (if (not (and (supports-native-pdf?) (get-boolean-preference "native pdf")))
      (images-skip "tagged pdf graft" "no native PDF writer")
      (let* ((pic-tm (url-append (temp-dir) "graft-pic.tm"))
             (pic (url-append (temp-dir) "graft-pic.pdf"))
             (tm (url-append (temp-dir) "graft-main.tm"))
             (pdf (url-append (temp-dir) "graft-main.pdf"))
             (old (current-buffer))
             (before (buffer-list))
             (env (getenv "TEXMACS_PDF_TAGGED")))
        (string-save (serialize-texmacs
                      (stree->tree
                       (tmfile `(document "A paragraph of the picture."
                                          (itemize
                                           (document (concat (item) "Item")))))))
                     pic-tm)
        (string-save (serialize-texmacs
                      (stree->tree
                       (tmfile `(document
                                 "Main."
                                 (big-figure (image "graft-pic.pdf" "6cm" ""
                                                    "" "")
                                             "Grafted.")
                                 (with "image-alt" "A page"
                                   (image "graft-pic.pdf" "3cm" "" "" ""))))))
                     tm)
        (system-setenv "TEXMACS_PDF_TAGGED" "1")
        (load-buffer pic-tm :strict)
        (export-buffer pic)
        (load-buffer tm :strict)
        (export-buffer pdf)
        (system-setenv "TEXMACS_PDF_TAGGED" (or env ""))
        (for (b (buffer-list))
          (when (nin? b before) (buffer-close b)))
        (check-restore-buffer old)
        (with s (if (url-exists? pdf) (string-load pdf) "")
          (define s* (string-replace
                      (string-replace
                       (string-replace (string-replace s " " "") "\t" "")
                       "\r" "") "\n" ""))
          (define (has? what)
            (>= (string-search-forwards (string-replace what " " "") 0 s*) 0))
          (check-true (has? "/StructParents 2000000"))
          (check-true (has? "/Stm"))
          (check-true (has? "/S/LBody"))
          (check-true (has? "/Alt(A page)"))))))

;; Tagged by default: TEXMACS_PDF_TAGGED=0 (or the preference off) gives
;; a PDF of no structure
(define (test-untagged-pdf-export)
  (check-group "untagged pdf export")
  (if (not (and (supports-native-pdf?) (get-boolean-preference "native pdf")))
      (images-skip "untagged pdf export" "no native PDF writer")
      (let* ((tm (url-append (temp-dir) "untagged.tm"))
             (pdf (url-append (temp-dir) "untagged.pdf"))
             (old (current-buffer))
             (before (buffer-list))
             (env (getenv "TEXMACS_PDF_TAGGED")))
        (string-save (serialize-texmacs
                      (stree->tree (tmfile `(document (section "Title")
                                                      "Text."))))
                     tm)
        (load-buffer tm :strict)
        (system-setenv "TEXMACS_PDF_TAGGED" "0")
        (export-buffer pdf)
        (system-setenv "TEXMACS_PDF_TAGGED" (or env ""))
        (for (b (buffer-list))
          (when (nin? b before) (buffer-close b)))
        (check-restore-buffer old)
        (with s (if (url-exists? pdf) (string-load pdf) "")
          (check-true (string-starts? s "%PDF-"))
          (check-false (>= (string-search-forwards "StructTreeRoot" 0 s) 0))))))

(define (test-tagged-pdf-cycle)
  (check-group "tagged pdf export: an include cycle")
  (if (not (and (supports-native-pdf?) (get-boolean-preference "native pdf")))
      (images-skip "tagged pdf cycle" "no native PDF writer")
      (let* ((tm (url-append (temp-dir) "tagged-self.tm"))
             (pdf (url-append (temp-dir) "tagged-self.pdf"))
             (old (current-buffer))
             (before (buffer-list))
             (env (getenv "TEXMACS_PDF_TAGGED")))
        (string-save (serialize-texmacs
                      (stree->tree
                       (tmfile `(document "Self." (include "tagged-self.tm")
                                          (include "tagged-self.tm")))))
                     tm)
        (load-buffer tm :strict)
        (system-setenv "TEXMACS_PDF_TAGGED" "1")
        (export-buffer pdf)
        (system-setenv "TEXMACS_PDF_TAGGED" (or env ""))
        (for (b (buffer-list))
          (when (nin? b before) (buffer-close b)))
        (check-restore-buffer old)
        (check-true (url-exists? pdf))
        (check-true (< (url-size pdf) 1000000)))))

;; Tools > Accessibility > Check for a tagged PDF (pdf-tag-check): the
;; pictures which a tagged PDF describes by no alternative text of the
;; user's, met by its tagger while the document is printed (not an image in
;; a formula), those of the included files, the title and the language; and
;; the export, tagged, warns of none of it (it used to say "2 images have no
;; alternative text" in the window of the errors at each export, a report
;; of the forum)
(define (test-tagged-pdf-check)
  (check-group "tagged pdf: the check of a document")
  (if (not (and (supports-native-pdf?) (get-boolean-preference "native pdf")))
      (images-skip "tagged pdf check" "no native PDF writer")
      (test-tagged-pdf-check*)))

(define (test-tagged-pdf-check*)
  (let* ((inc (url-append (temp-dir) "check-inc.tm"))
         (tm (url-append (temp-dir) "check-main.tm"))
         (pdf (url-append (temp-dir) "check-main.pdf"))
         (old (current-buffer))
         (before (buffer-list))
         (env (getenv "TEXMACS_PDF_TAGGED"))
         (img (lambda () `(image (tuple (raw-data ,(export-png)) "png")
                                 "1cm" "" "" "")))
         (errors (lambda () (tree-children (get-debug-messages "Errors"
                                                               1000000)))))
    (string-save (serialize-texmacs
                  (stree->tree (tmfile `(document "Included." ,(img)))))
                 inc)
    (string-save (serialize-texmacs
                  (stree->tree
                   (tmfile `(document
                             "Text."
                             ,(img)
                             (with "image-alt" "A drawing" ,(img))
                             (concat "In a formula " (math ,(img)) ".")
                             (big-figure ,(img) "A caption.")
                             (include "check-inc.tm")))))
                 tm)
    (load-buffer tm :strict)
    (let* ((r (pdf-tag-check))
           (pics (assoc-ref r 'pictures))
           (rp (tree->path (buffer-tree))))
      (check-true (assoc-ref r 'tagged))
      (check= (assoc-ref r 'drawn) 3)
      (check= (assoc-ref r 'elsewhere) 0)
      (check= (length pics) 2)
      (check-false (buffer-modified? tm))
      (check= pics (list (append rp '(1)) (append rp '(4 0))))
      (check= (assoc-ref r 'included) '(("check-inc.tm" . 1)))
      (check-false (assoc-ref r 'title))
      (check-false (assoc-ref r 'language))
      (check= (length (pdf-tag-check-lines r)) 5)
      ;; the next picture after the cursor, then the first one again
      (go-to (append rp '(0 0)))
      (check= (pdf-tag-next-picture) (append rp '(1)))
      (check= (pdf-tag-next-picture) (append rp '(4 0)))
      (check= (pdf-tag-next-picture) (append rp '(1)))
      ;; the export says nothing of them
      (with n (length (errors))
        (system-setenv "TEXMACS_PDF_TAGGED" "1")
        (export-buffer pdf)
        (system-setenv "TEXMACS_PDF_TAGGED" (or env ""))
        (check-true (url-exists? pdf))
        (check= (length (errors)) n)
        (check-false (list-find (errors)
                                (lambda (m) (string-occurs?
                                             "alternative text"
                                             (object->string (tm->stree m)))))))
      ;; with the alternative texts, a title and a language which a PDF
      ;; cannot say
      (for (p pics) (image-set-alt (path->tree p) "A picture"))
      (init-env "global-title" "A title")
      (init-env "language" "arabic")
      (let ((r2 (pdf-tag-check)))
        (check= (assoc-ref r2 'pictures) '())
        (check-true (assoc-ref r2 'title))
        (check= (assoc-ref r2 'language) "arabic")
        (check= (pdf-tag-next-picture) #f)
        ;; a picture added after: Next checks again when none is left
        (tree-insert! (buffer-tree) 0 (list (stree->tree (img))))
        (update-forced) (apply-changes)
        (check= (pdf-tag-next-picture) (append rp '(0))))
      (init-env "language" "german")
      (buffer-set-body tm (stree->tree '(document "Nothing to say.")))
      (with r3 (pdf-tag-check)
        (check= (pdf-tag-check-lines r3)
                '("Nothing is missing for an accessible tagged PDF"))))
    (buffer-pretend-saved tm)
    (for (b (buffer-list))
      (when (nin? b before) (buffer-close b)))
    (check-restore-buffer old)))

;; The pictures which the check reports are those of which the tagged export
;; makes Figures without an alternative text of the user's ("Image f.png"),
;; whatever decides what is printed: folded, hidden, ignore, specific, if
;; and case (literal or computed conditions), a marginal note, a macro
;; definition, an include. Next picture goes from one to the next also when
;; the editor puts the cursor out of the picture (the end of the text before
;; an image in a line, before a specific), and the alternative text set then
;; goes to the picture in focus.

(define (pdf-alt-images pdf)
  ;; the files of the pictures described as "Image f.png" in @pdf (MuPDF
  ;; writes "/Alt(Image ...)", Hummus, of the Qt builds, "/Alt (Image ...)")
  (with s (if (url-exists? pdf) (string-load pdf) "")
    (let loop ((i 0) (r '()))
      (with j (string-search-forwards "/Alt" i s)
        (if (< j 0) (reverse r)
            (let* ((n (string-length s))
                   (b (let skip ((b (+ j 4)))
                        (if (and (< b n) (char-whitespace? (string-ref s b)))
                            (skip (+ b 1)) b)))
                   (h "(Image ")
                   (e (+ b (string-length h))))
              (if (and (<= e n) (== (substring s b e) h))
                  (with k (string-search-forwards ")" e s)
                    (loop k (cons (substring s e k) r)))
                  (loop b r))))))))

(define (picture-files l)
  ;; the files of the images at the places @l
  (map (lambda (p) (tree->string (tree-ref (path->tree p) 0))) l))

(define (check-pictures-doc name style body files)
  ;; save @body (images of the @files, written next to it), load it and
  ;; check it, then export it as Export as PDF does: the check and the
  ;; export, of the document loaded
  (for (n files)
    (string-save (export-png) (url-append (temp-dir) n)))
  (with tm (url-append (temp-dir) (string-append name ".tm"))
    (string-save (serialize-texmacs
                  (stree->tree
                   `(document (TeXmacs ,(texmacs-version)) (style ,style)
                              (body ,body))))
                 tm)
    (load-buffer tm :strict)
    (update-forced) (apply-changes)
    (let* ((r (pdf-tag-check))
           (pdf (url-append (temp-dir) (string-append name ".pdf")))
           (env (getenv "TEXMACS_PDF_TAGGED")))
      (system-setenv "TEXMACS_PDF_TAGGED" "1")
      (wrapped-print-to-file pdf)
      (system-setenv "TEXMACS_PDF_TAGGED" (or env ""))
      (list tm r (pdf-alt-images pdf)))))

(define (test-tagged-pdf-check-hidden)
  (check-group "tagged pdf: the check prints what the export prints")
  (if (not (and (supports-native-pdf?) (get-boolean-preference "native pdf")))
      (images-skip "tagged pdf check" "no native PDF writer")
      (test-tagged-pdf-check-hidden*)))

(define (test-tagged-pdf-check-hidden*)
  (let* ((old (current-buffer))
         (before (buffer-list))
         (img (lambda (n) `(image ,(string-append n ".png") "1cm" "" "" "")))
         (names '("a" "b" "c" "fold" "unfold" "ign" "scr" "prn" "iff" "ift"
                  "ifc1" "ifc2" "mn" "case1" "case2" "case3" "case4" "mac"
                  "inc" "inner"))
         (files (map (lambda (n) (string-append n ".png")) names))
         (shown '("a.png" "b.png" "c.png" "unfold.png" "prn.png" "ift.png"
                  "ifc1.png" "mn.png" "case2.png" "case4.png")))
    (string-save (serialize-texmacs
                  (stree->tree (tmfile `(document "I." ,(img "inc")
                                                  (include
                                                   "check-hidden-inner.tm")))))
                 (url-append (temp-dir) "check-hidden-inc.tm"))
    (string-save (serialize-texmacs
                  (stree->tree (tmfile `(document "J." ,(img "inner")))))
                 (url-append (temp-dir) "check-hidden-inner.tm"))
    (with (tm r alts)
        (check-pictures-doc
         "check-hidden" "generic"
         `(document
           (concat "Some text " ,(img "a") " more " ,(img "b") ".")
           "Para."
           (concat "x " ,(img "c"))
           (folded "Summary" ,(img "fold"))
           (unfolded "Summary" ,(img "unfold"))
           (ignore ,(img "ign"))
           (specific "screen" ,(img "scr"))
           (specific "printer" ,(img "prn"))
           (if "false" ,(img "iff"))
           (if "true" ,(img "ift"))
           (if (equal "a" "a") ,(img "ifc1") ,(img "ifc2"))
           (concat "m" (marginal-note "normal" "c" ,(img "mn")))
           (case "false" ,(img "case1") ,(img "case2"))
           (case (equal "a" "b") ,(img "case3") ,(img "case4"))
           (assign "logo" (macro ,(img "mac")))
           (include "check-hidden-inc.tm"))
         files)
      (let* ((rp (tree->path (buffer-tree)))
             (pics (assoc-ref r 'pictures))
             (step (lambda ()
                     (with p (pdf-tag-next-picture)
                       (update-forced) (apply-changes)
                       p))))
        ;; the check and the export agree, picture by picture
        (check= (picture-files pics) shown)
        (check= alts (append shown '("inc.png" "inner.png")))
        (check= (assoc-ref r 'drawn) (length alts))
        ;; (the file which holds the picture, also in an included one)
        (check= (assoc-ref r 'included) '(("check-hidden-inc.tm" . 1)
                                          ("check-hidden-inner.tm" . 1)))
        (check= (assoc-ref r 'elsewhere) 0)
        (check-false (buffer-modified? tm))
        ;; the steps, the editor typesetting between them (it puts the
        ;; cursor at the end of "Some text " for the first picture)
        (go-to (append rp '(0 0 0)))
        (for (p pics) (check= (step) p))
        (check= (step) (car pics))
        ;; Focus > Alternative text, the cursor out of the picture
        (set-current-image-alt "First")
        (check= (picture-files (assoc-ref (pdf-tag-check) 'pictures))
                (cdr shown))
        (check= (step) (cadr pics))
        (buffer-pretend-saved tm)))
    (for (b (buffer-list))
      (when (nin? b before) (buffer-close b)))
    (check-restore-buffer old)))

;; A presentation is printed with its slides made (wrapped-print-to-file):
;; a folded part of a slide gives a slide more, whose pictures are copies
;; of those of the document, each found by the mark which the check puts
;; on the pictures of the copy before the slides are made
;; (pdf-tag-mark-copy); a hidden slide is printed too. The document is left
;; as it was. The same picture on several slides, with and without an
;; alternative text, is found where it has none, each time; and the copy
;; is closed when the making of the slides fails.
(define (test-tagged-pdf-check-slides)
  (check-group "tagged pdf: the check of a presentation")
  (if (not (and (supports-native-pdf?) (get-boolean-preference "native pdf")))
      (images-skip "tagged pdf check" "no native PDF writer")
      (let* ((old (current-buffer))
             (before (buffer-list))
             (img (lambda (n) `(image ,(string-append n ".png")
                                      "1cm" "" "" ""))))
        (with (tm r alts)
            (check-pictures-doc
             "check-slides" "beamer"
             `(document
               (screens (shown (document "S1" ,(img "s1")
                                         (folded "x" ,(img "sfold"))))
                        (hidden (document "S2" ,(img "s2")))))
             '("s1.png" "sfold.png" "s2.png"))
          (check= alts '("s1.png" "s1.png" "sfold.png" "s2.png"))
          (check= (assoc-ref r 'drawn) 4)
          (check= (picture-files (assoc-ref r 'pictures))
                  '("s1.png" "sfold.png" "s2.png"))
          (check= (assoc-ref r 'elsewhere) 0)
          (check-false (buffer-modified? tm))
          (check= (length (buffer-list)) (+ (length before) 1)))
        (with (tm r alts)
            (check-pictures-doc
             "check-slides-same" "beamer"
             `(document
               (screens (shown (document "S1" ,(img "y")))
                        (hidden (document "S2" ,(img "y")))
                        (hidden (document "S3" (with "image-alt" "d"
                                                 ,(img "z"))))
                        (hidden (document "S4" ,(img "z")
                                          (folded "f" "more")))))
             '("y.png" "z.png"))
          (let ((rp (tree->path (buffer-tree)))
                (n (length (buffer-list))))
            (check= alts '("y.png" "y.png" "z.png" "z.png"))
            (check= (assoc-ref r 'drawn) 4)
            (check= (assoc-ref r 'pictures)
                    (map (lambda (p) (append rp p))
                         '((0 0 0 1) (0 1 0 1) (0 3 0 1))))
            (check= (assoc-ref r 'elsewhere) 0)
            (check-false (buffer-modified? tm))
            ;; a failure while the slides are made
            (check-true
             (catch #t
               (lambda ()
                 (wrapped-print-to-file
                  (url-append (temp-dir) "check-slides-fail.pdf")
                  (lambda () (error "check-slides-fail")))
                 #f)
               (lambda args #t)))
            (check= (current-buffer) tm)
            (check= (length (buffer-list)) n)))
        ;; included documents in a presentation: no mark, the file which
        ;; holds the picture
        (string-save (serialize-texmacs
                      (stree->tree (tmfile `(document "I." ,(img "i1")
                                                      (include
                                                       "check-slides-i2.tm")))))
                     (url-append (temp-dir) "check-slides-i1.tm"))
        (string-save (serialize-texmacs
                      (stree->tree (tmfile `(document "J." ,(img "i2")))))
                     (url-append (temp-dir) "check-slides-i2.tm"))
        (with (tm r alts)
            (check-pictures-doc
             "check-slides-incl" "beamer"
             `(document
               (screens (shown (document "S1" ,(img "s1")
                                         (include "check-slides-i1.tm")))))
             '("s1.png" "i1.png" "i2.png"))
          (check= alts '("s1.png" "i1.png" "i2.png"))
          (check= (assoc-ref r 'drawn) 3)
          (check= (picture-files (assoc-ref r 'pictures)) '("s1.png"))
          (check= (assoc-ref r 'included) '(("check-slides-i1.tm" . 1)
                                            ("check-slides-i2.tm" . 1)))
          (check= (assoc-ref r 'elsewhere) 0))
        (for (b (buffer-list))
          (when (nin? b before) (buffer-close b)))
        (check-restore-buffer old))))

;; Next picture checks the document again when one of the pictures of the
;; last check is no longer in the buffer (a picture moved: deleted and put
;; elsewhere), and after a check which failed (the slides could not be made:
;; dynamic-make-slides fails while check-slides-fail? is set), and says
;; the error while the check fails.
(define check-slides-fail? #f)

(tm-define (dynamic-make-slides)
  (:require check-slides-fail?)
  (error "check-slides-fail"))

(define (test-tagged-pdf-check-next)
  (check-group "tagged pdf: next picture checks again")
  (if (not (and (supports-native-pdf?) (get-boolean-preference "native pdf")))
      (images-skip "tagged pdf check" "no native PDF writer")
      (let* ((old (current-buffer))
             (before (buffer-list))
             (img (lambda (n) `(image ,(string-append n ".png")
                                      "1cm" "" "" ""))))
        ;; a picture moved
        (with (tm r alts)
            (check-pictures-doc "check-next" "generic"
                                `(document "Text." ,(img "na") ,(img "nb"))
                                '("na.png" "nb.png"))
          (let ((rp (tree->path (buffer-tree))))
            (check= (picture-files (assoc-ref r 'pictures))
                    '("na.png" "nb.png"))
            (image-set-alt (path->tree (append rp '(2))) "B")
            (tree-remove! (buffer-tree) 1 1)
            (tree-insert! (buffer-tree) 2 (list (stree->tree (img "na"))))
            (update-forced) (apply-changes)
            (check= (pdf-tag-next-picture) (append rp '(2)))
            (buffer-pretend-saved tm)))
        ;; a check which fails, then one which does not
        (with (tm r alts)
            (check-pictures-doc
             "check-next-slides" "beamer"
             `(document (screens (shown (document "S1" ,(img "nc")))))
             '("nc.png"))
          (let ((rp (tree->path (buffer-tree))))
            (set! check-slides-fail? #t)
            (with r2 (pdf-tag-check)
              (check-true (string? (assoc-ref r2 'error)))
              (check= (assoc-ref r2 'pictures) '()))
            (check= (pdf-tag-next-picture) #f)
            (set! check-slides-fail? #f)
            (check= (pdf-tag-next-picture) (append rp '(0 0 0 1)))))
        (set! check-slides-fail? #f)
        (for (b (buffer-list))
          (when (nin? b before) (buffer-close b)))
        (check-restore-buffer old))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The images written by an export
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; #697: the converters put the images next to the file which they write, and
;; only knew that file when called through export-buffer-main; a target which
;; cannot be written crashed in make_eps.

(define (export-png)
  (string-load (url-append "$TEXMACS_PATH/misc/images" "fancy-c.png")))

(define (for-latex n)
  ;; the name in a document is /D/a/x.png on Windows; LaTeX reads D:/a/x.png
  (if (os-mingw?)
      (string-append (substring n 1 2) ":" (substring n 2 (string-length n)))
      n))

(define (embedded-image-sample)
  `(document (concat "a" (image (tuple (raw-data ,(export-png)) "png")
                                "1cm" "" "" "")
                     "b")))

(define (eps-suffix)
  (if (get-boolean-preference "native pdf") "pdf" "eps"))

(define (has-text? what s)
  (>= (string-search-forwards what 0 s) 0))

(define (has-image? s)
  ;; an image in a PDF, as PDFHummus writes it or the writer on MuPDF
  (or (has-text? "/Subtype /Image" s) (has-text? "/Subtype/Image" s)))

(define (check-image-file u)
  ;; @u holds the picture
  (with s (if (url-exists? u) (string-load u) "")
    (cond ((== (eps-suffix) "eps") (check-true (string-starts? s "%!PS")))
          ((supports-native-pdf?)
           (check-true (string-starts? s "%PDF-"))
           (check-true (has-image? s)))
          (else (check-true (!= s ""))))))

(define (check-latex-image root suffix)
  ;; the file @root.@suffix of the temporary directory shows its image, which
  ;; is next to it and is called after it
  (let* ((tex (url-append (temp-dir)
                          (if (== suffix "") root
                              (string-append root "." suffix))))
         (image (string-append root "-1." (eps-suffix)))
         (doc (if (url-exists? tex) (string-load tex) "")))
    (check-true (has-text? (string-append "{" image "}") doc))
    (check-image-file (url-append (temp-dir) image))))

(define (folder-files dir)
  (url->list (url-expand (url-complete (url-append dir (url-wildcard "*"))
                                       "fr"))))

(define (image-name-in s)
  ;; the name in the last braces opened in the LaTeX @s: the includegraphics
  (with b (string-search-backwards "{" (string-length s) s)
    (substring s (+ b 1) (string-search-forwards "}" b s))))

(define (linked-image-size image exporter)
  ;; the size of the image file of a document which links @image, exported
  ;; by @exporter to a folder of its own
  (with-sample-buffer `(document (image ,image "1cm" "" "" ""))
    (lambda (name)
      (let* ((dir (url-append (temp-dir) name))
             (img (url-append dir (string-append "x-1." (eps-suffix)))))
        (system-mkdir dir)
        (exporter (url-append dir "x.tex"))
        (if (url-exists? img) (url-size img) 0)))))

(define (test-export-images)
  (check-group "export: the images go next to the target")
  (with-sample-buffer (embedded-image-sample)
    (lambda (name)
      (let ((target current-save-target)
            (source current-save-source))
        ;; called directly, as from a script
        (check-false (buffer-export (current-buffer)
                                    (url-append (temp-dir) "script.tex")
                                    "latex"))
        (check-latex-image "script" "tex")
        (check-true (== current-save-target target))
        ;; each export has its own images, also after another one
        (check-false (buffer-export (current-buffer)
                                    (url-append (temp-dir) "script2.tex")
                                    "latex"))
        (check-latex-image "script2" "tex")
        ;; as from the menu File > Export
        ((buffer-exporter "latex") (url-append (temp-dir) "menu.tex"))
        (check-latex-image "menu" "tex")
        (check-true (== current-save-target target))
        (check-false (tree-export (buffer-tree)
                                  (url-append (temp-dir) "tree.tex") "latex"))
        (check-latex-image "tree" "tex")
        ;; a name without the suffix tex
        (check-false (buffer-export (current-buffer)
                                    (url-append (temp-dir) "other.ltx")
                                    "latex"))
        (check-latex-image "other" "ltx")
        ;; html
        (check-false (buffer-export (current-buffer)
                                    (url-append (temp-dir) "script.html")
                                    "html"))
        (check-true (url-exists? (url-append (temp-dir) "script-1.png")))
        (check-true (== current-save-source source))
        ;; any other name
        (check-false (buffer-export (current-buffer)
                                    (url-append (temp-dir) "text.txt")
                                    "latex"))
        (check-latex-image "text" "txt")
        (check-false (buffer-export (current-buffer)
                                    (url-append (temp-dir) "notes")
                                    "latex"))
        (check-latex-image "notes" "")
        ;; saving does not make a target for the next conversion
        (save-buffer)
        (check-true (== current-save-target target)))))
  (check-group "conversion without a target: the images are temporary")
  (let* ((dir (url-append (temp-dir) "loose"))
         (ext (eps-suffix))
         (doc (url-append dir "doc.tm"))
         (sample (embedded-image-sample))
         (old (current-buffer)))
    (system-mkdir dir)
    (string-save (serialize-texmacs (stree->tree (tmfile "x"))) doc)
    (load-buffer doc :strict)
    ;; as for the text sent to an AI, the labels of a plugin, ...
    (let* ((before (length (folder-files dir)))
           (first (image-name-in (export sample "latex-snippet")))
           (second (image-name-in (export sample "latex-snippet"))))
      (check-true (url-exists? (system->url first)))
      (check-image-file (system->url first))
      (check-true (url-descends? (system->url first) (url-temp-dir)))
      (check-false (== first second))
      ;; a name which LaTeX can read on Windows too: a drive and slashes
      (check-true (string-starts? second (image-name-for-program (url-temp-dir))))
      (check-false (has-text? "\\" second))
      ;; Windows: the drive, its colon and a slash (X:/), only there
      (when (os-mingw?)
        (check-true (and (> (string-length second) 3)
                         (char-alphabetic? (string-ref second 0))
                         (== (substring second 1 3) ":/"))))
      (export sample "html-snippet")
      (check= (length (folder-files dir)) before))
    (buffer-close doc)
    (check-restore-buffer old))
  (check-group "the name of an image in LaTeX stays as it is")
  (check= (slashes-of-name "D:\\a\\b\\x.pdf") "D:/a/b/x.pdf")
  (check= (slashes-of-name "/a/b c/x.pdf") "/a/b c/x.pdf")
  ;; through the conversion: a long name with spaces is not broken
  (with-sample-buffer (embedded-image-sample)
    (lambda (name)
      (let* ((root "a long name with spaces so that the line must be broken at once")
             (tex (url-append (temp-dir) (string-append root ".tex"))))
        (check-false (buffer-export (current-buffer) tex "latex"))
        (check-true (has-text? (string-append "{" root "-1." (eps-suffix) "}")
                               (if (url-exists? tex) (string-load tex) ""))))))
  ;; a space, a letter which is not ASCII, an underscore: no escapes, no break
  (with name (string-append "/some/long/folder with a space/and_an_underscore/"
                            "and a long name so that the line must be broken/"
                            "h\xc3\xa9/image-1.pdf")
    (check= (serialize-latex `(includegraphics (!file-name ,name)))
            (string-append "\\includegraphics{" name "}")))
  (check-group "conversion for MathJax: the images are temporary")
  (let* ((formula `(document (math (concat "x+" (graphics ""
                                                  (point "0" "0")
                                                  (line (point "0" "0")
                                                        (point "1" "1")))))))
         (html (html-export-of-buffer formula
                                      '("texmacs->html:mathjax" . "on")))
         (image (url-append (temp-dir) (string-append "image-1." (eps-suffix))))
         (beside (url-append (temp-dir) (string-append "sample-"
                                         (number->string sample-number)
                                         "-1." (eps-suffix)))))
    (check-true (!= html ""))
    (check-false (url-exists? image))
    (check-false (url-exists? beside)))
  (check-group "html images: formulas in their environment")
  ;; the fonts around a formula and of all the preambles; the size of the
  ;; text around is that of HTML
  (let* ((height
          (lambda (body)
            (let* ((s (html-export-of-buffer
                       body '("texmacs->html:images" . "on")
                       '("texmacs->html:static-math" . "off")
                       '("texmacs->html:mathjax" . "off")
                       '("texmacs->html:mathml" . "off")))
                   (i (string-search-forwards "height: " 0 s)))
              (if (< i 0) ""
                  (substring s i (string-search-forwards "em" i s))))))
         (f '(math (big "sum")))
         (plain (height `(document ,f))))
    (check-false (== plain ""))
    (check-false (== (height `(document (with "math-font" "Fira" ,f))) plain))
    (with fira '(hide-preamble (assign "math-font" "Fira"))
      (check-false (== (height `(document (hide-preamble (assign "y" "1"))
                                          ,fira ,f))
                       plain)))
    (check= (height `(document (with "font-size" "2" ,f))) plain))
  ;; equal formulas in other environments share their image
  (let* ((s (html-export-of-buffer
             '(document (concat (math "a") " " (with "color" "red" (math "b"))
                                " " (math "a")))
             '("texmacs->html:images" . "on")
             '("texmacs->html:static-math" . "off")
             '("texmacs->html:mathjax" . "off")
             '("texmacs->html:mathml" . "off")))
         (srcs (let loop ((i 0) (acc '()))
                 (with j (string-search-forwards "src=\"" i s)
                   (if (< j 0) (reverse acc)
                       (with k (string-search-forwards "\"" (+ j 5) s)
                         (loop k (cons (substring s (+ j 5) k) acc))))))))
    (check= (length srcs) 3)
    (check= (car srcs) (caddr srcs))
    (check-false (== (car srcs) (cadr srcs))))
  (check-group "conversion for the clipboard: the images")
  (let* ((dir (url-append (temp-dir) "clipboard"))
         (ext (eps-suffix))
         (doc (url-append dir "doc.tm"))
         (sample (embedded-image-sample))
         (other `(document (image (tuple (raw-data ,(export-png)) "png")
                                  "2cm" "" "" "")))
         (old (current-buffer)))
    (define (copy t fm)
      (with-global copying-to-clipboard? #t (export t fm)))
    (system-mkdir dir)
    (string-save (export-png) (url-append dir "export-linked.png"))
    (string-save (serialize-texmacs (stree->tree (tmfile "x"))) doc)
    (load-buffer doc :strict)
    ;; next to the document; the same copy, the same file; another one, another
    (let* ((name (image-name-in (copy sample "latex-snippet")))
           (u (url-append dir (system->url name)))
           (n (length (folder-files dir))))
      (check-true (string-starts? name "image-"))
      (check-false (string-starts? name "image-1."))
      (check-image-file u)
      (check= (image-name-in (copy sample "latex-snippet")) name)
      (check= (length (folder-files dir)) n)
      (with name2 (image-name-in (copy other "latex-snippet"))
        (check-false (== name2 name))
        (check-true (url-exists? (url-append dir (system->url name2))))))
    (let* ((n (length (folder-files dir)))
           (s1 (copy sample "html-snippet"))
           (m (length (folder-files dir)))
           (s2 (copy sample "html-snippet")))
      (check= m (+ n 1))
      (check= (length (folder-files dir)) m)
      (check= s1 s2))
    ;; a linked image is the one of the document
    (with s (copy '(document (image "export-linked.png" "1cm" "" "" ""))
                  "latex-snippet")
      (check-true (has-text? "{export-linked.png}" s)))
    (buffer-close doc)
    ;; a document which is not on disk: an absolute name in the home
    (with u (new-buffer)
      (switch-to-buffer u)
      (let* ((name (image-name-in (copy sample "latex-snippet")))
             (file (system->url name)))
        (check-true (url-descends? file
                                   (string->url
                                    "$TEXMACS_HOME_PATH/system/images")))
        (check-image-file file)
        (system-remove file))
      (buffer-pretend-saved u)
      (buffer-close u))
    (check-restore-buffer old))
  (check-group "export: the name of an image, as it is (#706)")
  ;; an absolute name with spaces and an accented letter, long enough for the
  ;; line to be wrapped: the text has it whole (not h{\'e}, nor on two lines)
  (let* ((dir (string-append (url->unix (temp-dir))
                             "/a folder with a rather long name, so that"
                             " the line is wrapped, h"
                             (string (integer->char 195) (integer->char 169))))
         (name (string-append dir "/linked.png")))
    (system-mkdir (unix->url dir))
    (string-save (export-png) (unix->url name))
    (with s (export `(document (image ,name "1cm" "" "" "")) "latex-snippet")
      (check-true (has-text? (string-append "{" (for-latex name) "}") s))))
  ;; a %, which LaTeX would read as a comment, is given by a macro; the
  ;; space which ends the macro is skipped, and \space gives a space after %
  (let* ((dir (url->unix (temp-dir)))
         (text (lambda (n)
                 (export `(document (image ,(string-append dir "/" n)
                                           "1cm" "" "" ""))
                         "latex-snippet"))))
    (for (n (list "50%done.png" "a% b.png"))
      (string-save (export-png) (unix->url (string-append dir "/" n))))
    (check-true (has-text? (string-append (for-latex dir) "/50\\csname @percentchar\\endcsname done.png}")
                           (text "50%done.png")))
    (check-true (has-text? (string-append (for-latex dir) "/a\\csname @percentchar\\endcsname \\space b.png}")
                           (text "a% b.png"))))
  (check-group "copy to the clipboard: the images of a real copy (#706)")
  ;; through selection_set, as Edit > Copy to > LaTeX: only a copy to the
  ;; clipboard (primary) keeps its image next to the document, not one to
  ;; the selection of the mouse; on the offscreen platform only, whose
  ;; clipboard is that of the process, not the one of the developer
  (if (!= (getenv "QT_QPA_PLATFORM") "offscreen")
      (images-skip "real copy" "not on the offscreen platform")
      (let* ((dir (url-append (temp-dir) "real-copy"))
             (doc (url-append dir "doc.tm"))
             (old (current-buffer))
             (images (lambda ()
                       (list-filter (map (lambda (u) (url->string (url-tail u)))
                                         (folder-files dir))
                                    (lambda (s) (string-starts? s "image-"))))))
        (system-mkdir dir)
        (string-save (serialize-texmacs
                      (stree->tree `(document (TeXmacs ,(texmacs-version))
                                              (style "generic")
                                              (body ,(embedded-image-sample)))))
                     doc)
        (load-buffer doc :strict)
        ;; the buffer is closed and the selections cleared also after an
        ;; error, which would otherwise leave them to the next suites
        (dynamic-wind
          (lambda () #f)
          (lambda ()
            (switch-to-buffer doc)
            ;; the selection is found in the boxes (without them: a crash)
            (update-forced)
            (select-all)
            (clipboard-copy-export "latex" "mouse")
            (check= (images) '())
            (clipboard-copy-export "latex" "primary")
            (check= (length (images)) 1))
          (lambda ()
            (clipboard-clear "primary")
            (clipboard-clear "mouse")
            (buffer-pretend-saved doc)
            (buffer-close doc)
            (check-restore-buffer old)))))
  (check-group "export: a target which cannot be written is an error")
  (with-sample-buffer (embedded-image-sample)
    (lambda (name)
      (let* ((dir (url-append (temp-dir) "no-such-folder"))
             (snippet (stree->tree '(document "x")))
             (none (url-append dir (string-append "x." (eps-suffix))))
             (extents (print-snippet none snippet #t)))
        ;; the size of the snippet is known all the same
        (check= (length extents) 10)
        (check-false (url-exists? none))
        (check-true (buffer-export (current-buffer)
                                   (url-append dir "x.tex") "latex"))
        (check-true (buffer-export (current-buffer)
                                   (url-append dir "x.pdf") "pdf"))
        (check-false (url-exists? dir)))))
  (check-group "export: a failure is reported, and leaves no file (#705)")
  (with-sample-buffer (embedded-image-sample)
    (lambda (name)
      (let* ((messages '())
             (capture (lambda (msg . args) (set! messages (cons msg messages))))
             (last-message (lambda () (object->string (car messages))))
             (target (url-append (temp-dir) "failed.txt"))
             (tex (url-append (temp-dir) "image-failed.tex"))
             (image (url-append (temp-dir)
                                (string-append "image-failed-1."
                                               (eps-suffix)))))
        ;; a conversion which fails: an error, and no file (not the text
        ;; "Error: bad format or data", nor an empty file for a converter
        ;; which throws)
        (check-true (buffer-export (current-buffer) target "no-such-format"))
        (check-false (url-exists? target))
        (with-global set-message capture
          (export-buffer-main (current-buffer) target "no-such-format"
                              '(:overwrite)))
        (check-false (url-exists? target))
        (check-true (string-starts? (last-message) "(concat \"Could not save"))
        ;; the text is written, but not its image: said so
        (system-mkdir image)
        (image-write-failures-reset)
        (check-false (buffer-export (current-buffer) tex "latex"))
        (check= (image-write-failures) (list image))
        (with-global set-message capture
          (export-buffer-main (current-buffer) tex "latex" '(:overwrite)))
        (check-true (has-text? "an image could" (last-message)))
        ;; the message is written as a Scheme string: a \ of the name doubled
        (check-true (has-text? (let* ((o (object->string (url->system image)))
                                      (n (string-length o)))
                                 (substring o 1 (- n 1)))
                               (last-message)))
        (check= (image-write-failures) '())
        (system-rmdir image)
        ;; and when it can be written, as usual
        (with-global set-message capture
          (export-buffer-main (current-buffer) tex "latex" '(:overwrite)))
        (check-false (has-text? "an image could" (last-message)))
        (check-image-file image)
        ;; a LaTeX conversion which fails inside its C++ part gives an empty
        ;; text: no file either (a sqrt without argument fails in tmtex)
        (check-true (tree-export (stree->tree '(document (sqrt))) target
                                 "latex"))
        (check-false (url-exists? target))
        (check-false (buffer-export (current-buffer) target "latex"))
        (check-true (url-exists? target))
        ;; a PDF written twice in the same second is written both times
        ;; (its time stamp, in seconds, does not change)
        (with pdf (url-append (temp-dir) "twice.pdf")
          (check-false (buffer-export (current-buffer) pdf "pdf"))
          (check-false (buffer-export (current-buffer) pdf "pdf"))))))
  (check-group "export: a relative target is in the current directory")
  (if (not (and (supports-native-pdf?) (get-boolean-preference "native pdf")))
      (images-skip "relative target" "no native PDF writer")
      (let* ((rel (system->url "convert-more-test-697.pdf"))
             (abs (url-append (url-pwd) rel)))
        ;; the only file outside the temporary directory, removed at once
        (if (or (url-exists? abs) (not (folder-writable? (url-pwd))))
            (images-skip "relative target" "current directory not writable")
            (begin
              (print-snippet rel (stree->tree '(document "x")) #t)
              (check-true (url-exists? abs))
              (system-remove abs)))))
  (check-group "export: a linked image next to the document")
  (string-save (export-png) (url-append (temp-dir) "export-linked.png"))
  (if (not (or (url-exists-in-path? "gs") (supports-native-image->pdf?)))
      (images-skip "linked image"
                   "gs or MuPDF is needed to convert the png")
      (let* ((buffer-exporter*
              (lambda (u) (buffer-export (current-buffer) u "latex")))
             (tree-exporter
              (lambda (u) (tree-export (buffer-tree) u "latex")))
             ;; the size of the placeholder of a missing image
             (missing (linked-image-size "export-missing.png"
                                         buffer-exporter*)))
        (check-true (!= (linked-image-size "export-linked.png"
                                           buffer-exporter*)
                        missing))
        (check-true (!= (linked-image-size "export-linked.png"
                                           tree-exporter)
                        missing)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The suite
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(tm-define (convert-more-test-failures)
  ;; (at the start of the body: Guile 1.8 rejects a define after expressions)
  (define objstms (getenv "TEXMACS_PDF_OBJSTMS"))
  (check-suite "convert-more")
  (when (url-exists? (temp-dir)) (system-rmdir-recursive (temp-dir)))
  (system-mkdir (temp-dir))
  ;; (the checks read the objects of the PDF files: none in compressed
  ;; object streams, which a tagged PDF of MuPDF uses)
  (system-setenv "TEXMACS_PDF_OBJSTMS" "0")
  (for-each run-group
            (list test-mathml-export test-mathml-html test-html-formula-labels
                  test-html-mathjax-formulas test-html-pattern-background
                  test-html-include
                  test-html-deep-recursion test-html-nested-lines
                  test-html-weak-tabs test-html-blocks-and-tabs
                  test-html-nested-documents test-html-margins-of-nested-paragraphs
                  test-html-nested-blocks
                  test-html-css-lengths test-html-paragraph-alignment
                  test-html-doc-stylesheets
                  test-html-tables-in-lines test-output-after-error
                  test-latex-linear
                  test-mathml-import
                  test-mathml-round-trip test-xml-parser test-xml-names
                  test-tmml-special test-cork-table test-extra-symbols test-cork-symbols
                  test-cork-bytes test-cork-unicode test-cork-text test-dropped-text
                  test-dropped-html
                  test-other-encodings
                  test-images test-image-formats test-code-formats
                  test-format-registry test-vernac test-json test-ai-answers
                  test-compress test-compress-tables
                  test-html-escape test-serialize-special test-big-document test-pdf-export
                  test-tagged-pdf-export test-tagged-pdf-include
                  test-tagged-pdf-cycle test-tagged-pdf-check
                  test-tagged-pdf-check-hidden test-tagged-pdf-check-slides
                  test-tagged-pdf-check-next
                  test-tagged-pdf-graft test-untagged-pdf-export
                  test-export-images))
  (system-setenv "TEXMACS_PDF_OBJSTMS" (or objstms ""))
  (when (url-exists? (temp-dir)) (system-rmdir-recursive (temp-dir)))
  (check-end))
