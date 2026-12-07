
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; MODULE      : tm-bibliography.scm
;; DESCRIPTION : how the bibliography of a document is made
;; COPYRIGHT   : (C) 1999-2012  Joris van der Hoeven, 2026  Massimiliano Gubinelli
;;
;; This software falls under the GNU general public license version 3 or later.
;; It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
;; in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; When the editor generates a bibliography (edit_process.cpp), what makes it
;; is decided here: the .bib or the .bbl file found, BibTeX, the styles of
;; TeXmacs or of CSL, or the database (docs/tau-design.md, stage M). The C++
;; runs BibTeX and reads its result (Plugins/Bibtex).

(texmacs-module (kernel texmacs tm-bibliography))

(define (bib-error msg)
  (debug-message "std-error" (string-append msg "\n")))

(define (copy-bst-file base style)
  ;; a style next to the document @base goes where BibTeX finds it
  (let* ((bst (string-append style ".bst"))
         (u1 (url-append (string->url "$TEXMACS_HOME_PATH/system/bib") bst))
         (u2 (url-relative base (string->url bst))))
    (when (and (url-exists? u2)
               (or (not (url-exists? u1)) (url-newer? u2 u1)))
      (system-copy u2 u1))))

(define (find-bib-file base fname suffix rooted?)
  ;; the file @fname (with @suffix) of the bibliography of the document @base:
  ;; as it is named, next to the document, or in a folder above it
  (let* ((name (if (string-ends? fname suffix) fname
                   (string-append fname suffix)))
         (f (string->url name))
         (r (url-relative base f))
         (a (url-expand (url-relative base (url-append (url-ancestor) f)))))
    (cond ((and (url-exists? f) (or (not rooted?) (url-rooted? f))) f)
          ((url-exists? r) r)
          ((url-exists? a) (url-resolve a "r"))
          (else (url-none)))))

(define (database?)
  (== (get-preference "database tool") "on"))

(define (as-tree x)
  (if (tree? x) x (stree->tree x)))

(define (arrange-bib t)
  ;; the dashes of the entries as en dashes; no empty document
  (define endash (string (integer->char 21)))
  (define (arrange s)
    (cond ((string? s) (string-replace s "--" endash))
          ((== s '(document)) '(document ""))
          ((pair? s) (cons (car s) (map arrange (cdr s))))
          (else s)))
  (stree->tree (arrange (tree->stree t))))

(define (star? c)
  (and (tree-atomic? c) (== (tree->string c) "*")))

(define (load-bib-string bib-file fname)
  (when (not (url-exists? bib-file))
    (bib-error (string-append "Could not load BibTeX file " fname)))
  (string-load bib-file))

(define (with-star-entries bib-t bib-file fname)
  ;; the keys @bib-t with "*" replaced by all the entries of @bib-file
  (apply tree
         (cons 'document
               (append-map
                (lambda (c)
                  (if (not (star? c)) (list c)
                      (let ((pt (parse-bib (load-bib-string bib-file fname))))
                        (if (not (tree-is? pt 'document)) '()
                            (append-map
                             (lambda (e)
                               (if (and (tree-is? e 'bib-entry)
                                        (>= (tree-arity e) 2))
                                   (list (tree-ref e 1))
                                   '()))
                             (tree-children pt))))))
                (tree-children bib-t)))))

(define (bib-entries-of bib-file xbib-file fname bib-t)
  ;; the entries @bib-t of @bib-file and of the entries of TeXmacs
  (let* ((s (load-bib-string bib-file fname))
         (x (if (url-exists? xbib-file) (string-load xbib-file) #f))
         (all (if x (string-append s "\n" x) s)))
    (bib-select-entries (parse-bib all) bib-t)))

(define (internal-style style)
  ;; the style of TeXmacs which replaces the BibTeX style @style
  (if (in? style '("abbrv" "abstract" "acm" "alpha" "elsart-num"
                   "ieeetr" "siam" "unsrt"))
      (string-append "tm-" style)
      "tm-plain"))

(define (bib-keys bib-t)
  (if (tree-compound? bib-t)
      (map tree->string (list-filter (tree-children bib-t) tree-atomic?))
      '()))

(define (compile-from-bib doc bib-t bib style fname bib-file xbib-file)
  ;; the bibliography made from the file @bib-file
  (let* ((csl? (string-starts? style "csl-"))
         (bib-t (if (and (or (not (supports-bibtex?))
                             (string-starts? style "tm-") csl?)
                         (tree-is? bib-t 'document))
                    (with-star-entries bib-t bib-file fname)
                    bib-t))
         (star (and (tree-compound? bib-t)
                    (list-or (map star? (tree-children bib-t)))))
         (style (if (and (not (supports-bibtex?))
                         (not (string-starts? style "tm-")) (not csl?))
                    (internal-style style)
                    style))
         (bib-file (if (and (database?) (not (url-rooted? bib-file)))
                       (find-bib-file doc fname ".bib" #t)
                       bib-file))
         (t (cond ((database?)
                   (as-tree
                    (apply bib-compile
                           (append (list bib style bib-t bib-file)
                                   (if star '() (list xbib-file))))))
                  ((string-starts? style "tm-")
                   (let ((te (bib-entries-of bib-file xbib-file fname bib-t))
                         (name (string-drop style 3)))
                     (module-provide `(bibtex ,(string->symbol name)))
                     (stree->tree (bib-process bib name (tree->stree te)))))
                  (csl?
                   (let ((te (bib-entries-of bib-file xbib-file fname bib-t)))
                     (stree->tree (csl-bib-process bib style (tree->stree te)
                                                   (tree->stree bib-t)))))
                  (else (bibtex-run bib style bib-file (bib-keys bib-t))))))
    (let ((r (arrange-bib t)))
      (when (database?) (bib-attach bib bib-t bib-file xbib-file))
      (list r #t ""))))

(define (compile-without-bib doc bib-t bib style fname xbib-file)
  ;; the bibliography when there is no .bib file: the .bbl file, or the
  ;; database, or the entries of TeXmacs
  (let ((bbl-file (find-bib-file doc fname ".bbl" #f)))
    (cond ((not (url-none? bbl-file))
           (list (arrange-bib (bibtex-load-bbl bib bbl-file)) #f ""))
          ((database?)
           (let ((t (as-tree (bib-compile bib style bib-t xbib-file))))
             (bib-attach bib bib-t xbib-file)
             (list (arrange-bib t) #f "")))
          ((list-or (map (lambda (c)
                           (not (and (tree-atomic? c)
                                     (string-starts? (tree->string c)
                                                     "TeXmacs:"))))
                         (if (tree-compound? bib-t) (tree-children bib-t) '())))
           (bib-error (string-append "Could not load BibTeX file " fname))
           (list (tree "") #f "Could not find bibliography file"))
          (else
           (list (arrange-bib (as-tree (bib-compile bib style bib-t xbib-file)))
                 #f "")))))

(tm-define (compile-bibliography doc bib-t bib style fname)
  (:synopsis "The bibliography @bib of the document @doc")
  ;; @bib-t: the keys cited, @style: the style, @fname: the .bib file asked;
  ;; a tuple of the bibliography, whether it was made from a .bib file, and
  ;; an error message
  (copy-bst-file doc style)
  (let* ((bib-file (find-bib-file doc fname ".bib" #f))
         (xbib-file (string->url "$TEXMACS_PATH/misc/bib/texmacs.bib"))
         (r (if (url-none? bib-file)
                (compile-without-bib doc bib-t bib style fname xbib-file)
                (compile-from-bib doc bib-t bib style fname
                                  bib-file xbib-file))))
    (tree 'tuple (car r) (if (cadr r) "true" "false") (caddr r))))
