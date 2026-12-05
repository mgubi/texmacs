
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; MODULE      : tm-fields.scm
;; DESCRIPTION : the documents shown in the fields and boxes of dialogs
;; COPYRIGHT   : (C) 1999  Joris van der Hoeven, 2026  Massimiliano Gubinelli
;;
;; This software falls under the GNU general public license version 3 or later.
;; It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
;; in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; A field of a dialog (texmacs-input) and a box of a dialog which shows a
;; document (texmacs-output) show a small document: what is around its
;; content is decided here, and Texmacs/Window (tm_window.cpp, tm_button.cpp)
;; makes the editor or typesets the box (docs/tau-design.md, stage M).

(texmacs-module (kernel texmacs tm-fields))

(define (initial-set l var val)
  ;; @l with the variable @var at @val, in place if it was there
  (if (assoc var l)
      (map (lambda (x) (if (== (car x) var) (cons var val) x)) l)
      (append l (list (cons var val)))))

(define (atom-is? t s)
  ;; whether the tree @t is the string @s
  (and (tree-atomic? t) (== (tree->string t) s)))

(define (with-pairs t)
  ;; the variables and values of a with @t, without its body
  (let loop ((i 0) (r '()))
    (if (>= (+ i 2) (tree-arity t)) (reverse r)
        (loop (+ i 2)
              (if (tree-atomic? (tree-ref t i))
                  (cons (cons (tree->string (tree-ref t i)) (tree-ref t (+ i 1)))
                        r)
                  r)))))

(tm-define (embedded-document body style retina)
  (:synopsis "The document of a field or a box of a dialog")
  ;; @body: the content, which may be a with of the variables of the
  ;; document; @style: the style; @retina: the retina zoom (2 on a screen
  ;; with twice the pixels)
  (let* ((inner (if (tree-is? body 'with)
                    (tree-ref body (- (tree-arity body) 1))
                    body))
         (doc-body (if (tree-is? inner 'document) inner (tree 'document inner)))
         (init (list (cons "page-medium" "automatic")
                     (cons "page-screen-left" "4px")
                     (cons "page-screen-right" "4px")
                     (cons "page-screen-top" "2px")
                     (cons "page-screen-bot" "2px")))
         (init (if (tree-is? body 'with)
                   (let loop ((l init) (p (with-pairs body)))
                     (if (null? p) l
                         (loop (initial-set l (caar p) (cdar p)) (cdr p))))
                   init))
         (init (initial-set init "dpi" "600"))
         (init (initial-set init "zoom-factor" (if (== retina 2) "1.0" "1.2")))
         ;; TODO: to be carefully checked for all operating systems
         (init (initial-set init "no-zoom" "true"))
         (prj (assoc "project" init)))
    (apply tree
           `(document
             ,(tree 'TeXmacs (texmacs-version))
             ,style
             ,(tree 'body doc-body)
             ,(tree 'initial
                    (apply tree
                           (cons 'collection
                                 (map (lambda (x)
                                        (tree 'associate (car x) (cdr x)))
                                      init))))
             ,@(if prj (list (tree 'project (cdr prj))) '())))))

(tm-define (embedded-document-zoom doc)
  (:synopsis "The zoom factor which the document @doc asks, or -1")
  (let find ((t doc))
    (if (tree-atomic? t) -1.0
        (let loop ((i 0))
          (if (>= i (tree-arity t)) -1.0
              (let ((c (tree-ref t i)))
                (cond ((or (tree-is? c 'initial) (tree-is? c 'collection))
                       (find c))
                      ((and (tree-is? c 'associate) (== (tree-arity c) 2)
                            (atom-is? (tree-ref c 0) "zoom-factor"))
                       (or (string->number (tree->string (tree-ref c 1))) 0.0))
                      (else (loop (+ i 1))))))))))

(tm-define (output-box-background bg body)
  (:synopsis "The background of a box which shows a document")
  ;; @bg: the background color of the document, @body: its body; a white
  ;; document whose body sets no background takes the color of the fields
  ;; of the page (the "field" background of the widgets)
  (define (sets-background? c)
    (and (tree-is? c 'associate) (== (tree-arity c) 2)
         (atom-is? (tree-ref c 0) "bg-color")))
  (if (and (== bg "white")
           (not (and (tree-compound? body)
                     (let loop ((l (tree-children body)))
                       (and (pair? l)
                            (or (sets-background? (car l))
                                (loop (cdr l))))))))
      "#fafafa"
      ""))
