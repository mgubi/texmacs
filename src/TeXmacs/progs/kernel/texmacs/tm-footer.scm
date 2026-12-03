
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; MODULE      : tm-footer.scm
;; DESCRIPTION : the text of the footer, from what the editor gathers
;; COPYRIGHT   : (C) 2026  Massimiliano Gubinelli
;;
;; This software falls under the GNU general public license version 3 or later.
;; It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
;; in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; The editor (Edit/Interface/edit_footer.cpp) gathers what the footer
;; shows, its context, and asks here for the text: on the left the
;; environment at the cursor, on the right the nodes around it. The text is
;; kept for its context; footer-hook, which adds what depends on other
;; things (git, shared files...), runs each time (docs/tau-design.md, stage
;; H1).

(texmacs-module (kernel texmacs tm-footer))

(define (concat-of items)
  (stree->tree `(concat ,@items)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The left footer: the environment at the cursor
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; the context is a tuple of (variable value initial-value)
(define (left-compose c)
  (define (val v) (cadr (assoc v c)))
  (define (init v) (caddr (assoc v c)))
  (let* ((mode (val "mode"))
         (lan (val "language"))
         (items '()))
    (define (add! . xs) (set! items (append items xs)))
    (define (var! v)
      (when (!= (val v) (init v)) (add! (string-append " " (val v)))))
    (define (fonts! font family series shape)
      (add! " " `(verbatim ,(val font)))
      (var! family)
      (add! " " (val "size"))
      (var! series)
      (var! shape))
    (cond ((== mode "prog") (add! "program"))
          ((!= (init "language") lan) (add! " " lan))
          (else (add! " " mode)))
    (cond ((or (== mode "text") (== mode "src") (== (val "new-fonts") "true"))
           (fonts! "font" "font-family" "font-series" "font-shape"))
          ((== mode "math")
           (fonts! "math-font" "math-font-family"
                   "math-font-series" "math-font-shape"))
          ((== mode "prog")
           (when (!= (val "prog-session") "default")
             (add! "-" (val "prog-session")))
           (fonts! "prog-font" "prog-font-family"
                   "prog-font-series" "prog-font-shape")))
    (when (!= (val "color") "black") (add! " " (val "color")))
    (when (and (nnull? items) (== (car items) " ")) (set! items (cdr items)))
    (with con (assoc "connection" c)
      (when con
        (let ((status (cadr con)) (plan (caddr con)))
          (cond ((== status "0")
                 ;; a plug-in of requests (an HTTP API) or of a command
                 ;; line has its link only while it answers: between two,
                 ;; it is waiting
                 (add! (if (or (connection-request? plan)
                               (connection-cmdline? plan))
                           " [idle]" " [dead]")))
                ((or (== status "1") (== status "3")) (add! " [busy]"))
                ((== status "2") (add! " [idle]"))))))
    (concat-of items)))

(define left-last-context #f)
(define left-last-text #f)

(define-public (footer-left-text ctx)
  (with c (map cdr (cdr (tree->stree ctx)))
    (when (not (== c left-last-context))
      (set! left-last-text (left-compose c))
      (set! left-last-context c))
    (footer-hook left-last-text)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The right footer: the nodes around the cursor
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; A text is a string, a verbatim part, or a list of pieces (strings and
;; verbatim parts), which are put in a concat; the empty string is no text
;; (as in C++).

(define (as-pieces r)
  (if (or (string? r) (and (pair? r) (== (car r) 'verbatim))) (list r) r))

(define (tstring t)
  (if (tree-atomic? t) (tree->string t) ""))

(define (child st i)
  (tstring (tree-ref st i)))

(define (accent-type s)
  (cond ((== s "^") "hat")
        ((== s "~") "tilde")
        ((and (>= (string-length s) 2)
              (string-starts? s "<") (string-ends? s ">"))
         (substring s 1 (- (string-length s) 1)))
        (else "unknown accent")))

(define (as-symbol s)
  (if (<= (string-length s) 1) s (string-append "<" s ">")))

(define with-plain-vars
  '("mode" "color" "par-mode" "language"
    "font-family" "font-shape" "font-series"
    "math-language" "math-font-family" "math-font-shape" "math-font-series"
    "prog-language" "prog-font-family" "prog-font-shape" "prog-font-series"
    "prog-session"))

;; the variables of a with, as pieces
(define (with-text st)
  (let* ((n (tree-arity st)) (k (quotient (- n 1) 2)))
    (if (or (even? n) (== (tree-label (tree-ref st (- n 1))) 'graphics))
        (list "")
        (let loop ((i 0) (items '()))
          (if (>= i k) (reverse items)
              (let ((var (tree-ref st (* 2 i)))
                    (val (tree-ref st (+ (* 2 i) 1))))
                (if (and (tree-atomic? var) (!= (tree->string var) "")
                         (tree-atomic? val))
                    (let* ((v (tree->string var))
                           (x (tree->string val))
                           (sep (if (> i 0) (list " ") '()))
                           (piece (cond ((in? v with-plain-vars) x)
                                        ((in? v '("font" "math-font"
                                                  "prog-font"))
                                         `(verbatim ,x))
                                        (else (string-append v "=" x)))))
                      (loop (+ i 1) (append (list piece) (reverse sep) items)))
                    (loop (+ i 1) items))))))))

;; the node of the cursor: (label name l node child-name)
(define (operation-text at)
  (let* ((lab (tree->string (tree-ref at 0)))
         (name (tree->string (tree-ref at 1)))
         (l (string->number (tree->string (tree-ref at 2))))
         (st (tree-ref at 3))
         (name0 (tree->string (tree-ref at 4)))
         (n (tree-arity st))
         (s0 (lambda () (child st 0)))
         (r ""))
    (when (and (>= n 2) (== lab "wide*"))
      (set! r (list "under " (accent-type (child st 1)))))
    (when (and (== r "") (>= n 1))
      (set! r
        (cond ((== lab "hspace") (list "space"))
              ((== lab "vspace*") (list "vertical space before"))
              ((== lab "vspace") (list "vertical space"))
              ((== lab "space") (list "space"))
              ((== lab "float")
               (if (tree-atomic? (tree-ref st 0)) (s0) "float"))
              ((== lab "mid") (list "middle " (as-symbol (s0))))
              ((== lab "right") (list "close " (as-symbol (s0))))
              ((== lab "big") (list "big " (as-symbol (s0))))
              ((== lab "lprime") (list "left prime " (s0)))
              ((== lab "long-arrow") (list "long arrow " (s0)))
              ((== lab "rprime") (list "prime " (s0)))
              ((== lab "sqrt") (if (== n 1) "square root" "n-th root"))
              ((== lab "wide") (accent-type (child st 1)))
              ((== lab "assign") (list "assign " (s0)))
              ((== lab "provide") (list "provide " (s0)))
              ((== lab "with") (cons "with " (with-text st)))
              ((== lab "provides") (list "provides " (s0)))
              ((== lab "value") (list "value " (s0)))
              ((== lab "quote-value") (list "quoted value " (s0)))
              ((== lab "or-value") (list "or-value " (s0)))
              ((== lab "arg") (list "argument " (s0)))
              ((== lab "quote-arg") (list "quoted argument " (s0)))
              ((== lab "compound")
               (if (tree-atomic? (tree-ref st 0)) (s0) "compound"))
              ((or (== lab "include*") (== lab "include"))
               (list "include " `(verbatim ,(s0))))
              ((or (== lab "inactive") (== lab "inactive*"))
               (list "inactive " name0))
              ((== lab "label") (list "label: " `(verbatim ,(s0))))
              ((== lab "reference") (list "reference: " `(verbatim ,(s0))))
              ((== lab "pageref")
               (list "page reference: " `(verbatim ,(s0))))
              ((== lab "get-attachment")
               (list "get attachment: " `(verbatim ,(s0))))
              ((== lab "write") (list "write to " `(verbatim ,(s0))))
              ((== lab "toc-notify")
               (list "toc notify: " `(verbatim ,(child st 1))))
              ((== lab "cache-ref") (list "cache-ref: " `(verbatim ,(s0))))
              ((== lab "specific") (list "specific " (s0)))
              ((== lab "hyphenate-as")
               (list "hyphenate as " `(verbatim ,(s0))))
              ((== lab "image") (list "image"))
              (else ""))))
    (when (== r "")
      (set! r (if (== lab "image") "image" name)))
    (if (== l 0) (cons "before " (as-pieces r)) r)))

;; the character before the cursor: ("" r emoji utf8? mode)
(define (char-text at)
  (let ((r (tree->string (tree-ref at 1)))
        (e (tree->string (tree-ref at 2)))
        (utf8? (== (tree->string (tree-ref at 3)) "true"))
        (mode (tree->string (tree-ref at 4))))
    (if (!= e "")
        `(verbatim ,(string-append r " ("
                                   (substring e 1 (- (string-length e) 1))
                                   ")"))
        (begin
          (cond ((== r "") (set! r "start"))
                ((== r " ") (set! r "space"))
                ((== r "<#9>") (set! r "tab")))
          (when (and (== r "space") (== mode "math")) (set! r "apply"))
          (when (and (string-starts? r "<") (not (string-starts? r "<#"))
                     utf8?)
            (set! r (string-append r " ("
                                   (substring r 1 (- (string-length r) 1))
                                   ")")))
          (if (string-starts? r "<") `(verbatim ,r) r)))))

;; a node around the cursor: (label name l node), as the pieces it adds
(define (around-text e)
  (let* ((lab (tree->string (tree-ref e 0)))
         (name (tree->string (tree-ref e 1)))
         (l (string->number (tree->string (tree-ref e 2))))
         (st (tree-ref e 3))
         (n (tree-arity st))
         (ls (lambda (k) (number->string k))))
    (cond ((in? lab '("document" "para" "concat" "tformat" "cell")) '())
          ((== lab "surround")
           (cond ((== l 0) (list "left surrounding "))
                 ((== l 1) (list "right surrounding "))
                 (else '())))
          ((in? lab '("move" "shift" "resize" "clipped"))
           (if (== l 0) (list (string-append lab " ")) '()))
          ((== lab "float")
           (if (and (>= n 1) (tree-atomic? (tree-ref st 0)))
               (list (string-append (child st 0) " "))
               (list "float ")))
          ((== lab "long-arrow")
           (cond ((== l 1) (list "above "))
                 ((== l 2) (list "below "))
                 (else '())))
          ((== lab "below")
           (list (if (== l 0) "body " "script below ")))
          ((== lab "above")
           (list (if (== l 0) "body " "script above ")))
          ((== lab "frac")
           (list (if (== l 0) "numerator " "denominator ")))
          ((== lab "sqrt")
           (cond ((== n 1) (list "square root "))
                 ((== l 0) (list "root "))
                 (else (list "index "))))
          ((== lab "wide")
           (if (>= n 1)
               (list (string-append (accent-type (child st 1)) " "))
               (list "wide ")))
          ((== lab "wide*")
           (if (>= n 1)
               (list (string-append "under " (accent-type (child st 1)) " "))
               (list "var-wide ")))
          ((== lab "tree")
           (list (if (== l 0) "root "
                     (string-append "branch(" (ls l) ") "))))
          ((== lab "table") (list (string-append "(" (ls (+ l 1)) ",")))
          ((== lab "row") (list (string-append (ls (+ l 1)) ") ")))
          ((== lab "with") (append (with-text st) (list " ")))
          ((== lab "drd-props")
           (list (cond ((== l 0) "drd property(variable) ")
                       ((odd? l)
                        (string-append "drd property("
                                       (ls (+ (quotient l 2) 1)) ") "))
                       (else (string-append "value("
                                            (ls (quotient l 2)) ") ")))))
          ((== lab "compound")
           (if (and (>= n 1) (tree-atomic? (tree-ref st 0)))
               (list (string-append (child st 0) " "))
               (list "compound ")))
          ((== lab "hlink")
           (list (cond ((< n 2) "hyperlink ")
                       ((== l 0) "hyperlink(text) ")
                       (else "hyperlink(destination) "))))
          ((== lab "tuple")
           (list (string-append "tuple(" (ls (+ l 1)) ") ")))
          ((== lab "attr")
           (list (if (even? l)
                     (string-append "variable(" (ls (+ (quotient l 2) 1)) ") ")
                     (string-append "value(" (ls (+ (quotient l 2) 1)) ") "))))
          ((== lab "specific") (list "texmacs "))
          ((in? lab '("anim-constant" "anim-translate" "anim-progressive"))
           (if (== l 0) (list (string-append lab " ")) '()))
          ((== lab "anim-accelerate")
           (if (and (== l 0) (== n 2))
               (list (string-append (child st 1) " "))
               '()))
          (else (list (string-append name " "))))))


(define-public (footer-right-text ctx)
  (let* ((around (tree-ref ctx 0))
         (at (tree-ref ctx 1))
         (show? (== (tree->string (tree-ref ctx 2)) "true"))
         (cf (apply append (map around-text (tree-children around)))))
    (if (not show?) (concat-of cf)
        (let ((lf (if (== (tree->string (tree-ref at 0)) "")
                      (char-text at)
                      (operation-text at))))
          (concat-of (append cf (as-pieces lf)))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The messages of the keyboard (stage H2)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (has-char? s c)
  (and (member c (string->list s)) #t))

;; a shortcut of several keys was typed (edit_keyboard.cpp, try_shortcut):
;; (comb rewritten-comb rewritten-result result), the keys as the keyboard
;; tables rewrite them; the message tells it for a while, longer when the
;; shortcut inserts something
(define-public (keyboard-shortcut-message ctx)
  (let* ((comb (tree->string (tree-ref ctx 0)))
         (rew (tree-ref ctx 1))
         (rhs (tree-ref ctx 2))
         (shorth (tree->string (tree-ref ctx 3))))
    (when (or (and (has-char? comb #\space) (!= comb " "))
              (and (has-char? comb #\-) (!= comb "-")))
      (let* ((t1 (if (and (tree-is? rhs 'render-key) (== (tree-arity rhs) 1))
                     (tree-ref rhs 0) rhs))
             (t2 (if (tree-is? t1 'with)
                     (tree-ref t1 (- (tree-arity t1) 1)) t1))
             (r (tstring t2)))
        (when (and (string-starts? r "<") (not (string-starts? r "<#"))
                   (!= (cork->utf8 r) r))
          (set! rhs (tree 'concat rhs
                          (string-append " ("
                                         (substring r 1 (- (string-length r) 1))
                                         ")"))))
        (set-temporary-message (tree 'concat "keyboard shortcut: " rew)
                               (tree 'verbatim rhs)
                               (if (== shorth "") 1 3000))))))

;; the footer of a LaTeX command ("latex", with its help) or of a hybrid
;; one ("argument", "primitive", "macro" or "value"): its left and right
(define-public (command-footer-text ctx)
  (let ((kind (tree->string (tree-ref ctx 0)))
        (name (tree->string (tree-ref ctx 1)))
        (help (tree->string (tree-ref ctx 2)))
        (key (kbd-system-rewrite "return")))
    (if (== kind "latex")
        (tree 'tuple (tree 'concat key (string-append ": " help))
              "latex command")
        (tree 'tuple (tree 'concat key (string-append ": insert " kind " ") name)
              "hybrid command"))))
