
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; MODULE      : shell-menus.scm
;; DESCRIPTION : the menus of the desktop shell of Tau, from their descriptions
;; COPYRIGHT   : (C) 2026  Massimiliano Gubinelli
;;
;; This software falls under the GNU general public license version 3 or later.
;; It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
;; in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; The core of Tau describes a menu, a bar or a dialog in JSON, as it does
;; for the page (kernel/gui/menu-serial.scm writes it); the desktop shell
;; (src/Tau/tau_shell_main.cpp) has it as data (tau_shell_glue.cpp: an
;; object is a list of pairs with symbols as keys, an array a list) and
;; makes it here with the widgets of TeXmacs, which Vue implements. An
;; entry is a button whose command sends the number of its action to the
;; core, a submenu a button whose contents are asked for when it opens, an
;; input a field whose value is the answer under a number.

(texmacs-module (tau-shell shell-menus))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The descriptions
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-public (jfind x key)
  "The pair of @key in the object @x, or #f"
  (let loop ((l x))
    (cond ((not (pair? l)) #f)
          ((and (pair? (car l)) (eq? (caar l) key)) (car l))
          (else (loop (cdr l))))))

(define-public (jhas? x key) (and (jfind x key) #t))
(define-public (jref x key) (and-with p (jfind x key) (cdr p)))

(define-public (jstr x key)
  "The string under @key, or the empty string"
  (with v (jref x key) (if (string? v) v "")))

(define-public (jtext x key)
  "The string under @key, as a text for the screen"
  (shell-text (jstr x key)))

(define-public (jnum x key)
  "The integer under @key (a number which is not one, or is too large, is 0
or the largest)"
  (with v (jref x key)
    (cond ((not (real? v)) 0)
          ((not (= v v)) 0)
          ((> v 1e9) 1000000000)
          ((< v -1e9) -1000000000)
          ((and (integer? v) (exact? v)) v)
          (else (inexact->exact (truncate v))))))

(define-public (jsize x key)
  "A size in pixels under @key, for the widgets"
  (max 0 (min (jnum x key) 16384)))

(define-public (jtruth x key)
  "Whether there is something true under @key (false and null are not)"
  (and (jfind x key) (!= (jref x key) #f)))

(define-public (jlist x key)
  "The list under @key, or the empty list"
  (with v (jref x key) (if (list? v) v '())))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; What is said to the core
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-public (shell-escape s)
  "@s as an argument of a line for the core: its newlines and backslashes
escaped (src/Tau/tau_native.cpp reads it)"
  (if (not (or (string-index s #\newline) (string-index s #\return)
               (string-index s #\\)))
      s
      (apply string-append
             (map (lambda (c)
                    (cond ((char=? c #\newline) "\\n")
                          ((char=? c #\return) "\\r")
                          ((char=? c #\\) "\\\\")
                          (else (string c))))
                  (string->list s)))))

(define-public (shell-say* . l)
  "Say the strings and the numbers of @l to the core, as one line"
  (shell-say (apply string-append
                    (map (lambda (x) (if (number? x) (number->string x) x)) l))))

(define-public (shell-datum x)
  "A value which a widget gives its command, as data which the core reads
(it does not evaluate it)"
  (cond ((string? x) (string-quote (cork->utf8 x)))
        ((boolean? x) (if x "#t" "#f"))
        ((and (integer? x) (exact? x)) (number->string x))
        ((real? x) (number->string (exact->inexact x)))
        ((null? x) "()")
        ((list? x)
         (string-append "(" (string-recompose (map shell-datum x) " ") ")"))
        (else "#f")))

(define (invoke-command number)
  (object->command
    (lambda args
      ;; (what was typed in a field and not given yet goes first: "Ok")
      (shell-commit-inputs)
      (shell-say* "invoke " number))))

(define (answer-command number submit)
  ;; the command of an input: its value is the answer under a number. In a
  ;; dialog which a return validates (one which asks for values), the value
  ;; given by return then presses its last button ("Ok"), as in the page
  (object->command
    (lambda args
      ;; (an input which is given up says #f)
      (when (and (nnull? args) (not (== args '(#f))))
        (shell-say* "answer " number
                    (shell-escape
                     (apply string-append
                            (map (lambda (x) (string-append " " (shell-datum x)))
                                 args))))
        (when (and (!= submit 0) (not (shell-committing-inputs?)))
          (shell-commit-inputs) ; (the other fields of the dialog)
          (shell-say* "invoke " submit))))))

(define (toggle-command number on?)
  ;; a toggle answers what it becomes
  (object->command
    (lambda args
      (set! on? (if (and (pair? args) (boolean? (car args))) (car args) (not on?)))
      (shell-say* "answer " number (if on? " #t" " #f")))))

(define-public (scheme-command code)
  "A command which has the core evaluate @code"
  (object->command
    (lambda args (shell-say* "scheme " (shell-escape code)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Where a node is
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; In a menu or a bar, or in a dialog (or a tool), where it is laid out; in
;; a row or in a column; inside something which has a size (a resize). As a
;; number, which the slots of the parts which are sent again keep
;; (shell-slot): 1 for a dialog, 2 for a row, 4 for a size.

(define-public (context dialog? row? sized?)
  (+ (if dialog? 1 0) (if row? 2 0) (if sized? 4 0)))
(define-public (dialog? c) (odd? c))
(define-public (row? c) (odd? (quotient c 2)))
(define-public (sized? c) (odd? (quotient c 4)))
(define (in-row c) (context (dialog? c) #t (sized? c)))
(define (in-column c) (context (dialog? c) #f (sized? c)))
(define-public menu-context (context #f #f #f))

(define-public (pack l c)
  "The widgets @l together, as the context @c lays them out"
  (cond ((and (pair? l) (null? (cdr l))) (car l))
        ((dialog? c) (if (row? c) (widget-hlist l) (widget-vlist l)))
        (else (if (row? c) (widget-hmenu l) (widget-vmenu l)))))

;; the first input of what is being made: it takes the keyboard
(define-public first-input #f)
(define-public (first-input-reset) (set! first-input #f))
(define-public (first-input-get) first-input)

;; the button which a return in a field of the dialog being made presses
(define dialog-submit 0)
(define-public (dialog-submit-set n) (set! dialog-submit n))

(define-public (last-button items)
  "The action of the last button among the nodes @items, in their order"
  (with r 0
    (for (node items)
      (when (and (== (jstr node 'kind) "entry") (jtruth node 'button))
        (set! r (jnum node 'action)))
      (when (jhas? node 'items)
        (with b (last-button (jlist node 'items))
          (when (!= b 0) (set! r b)))))
    r))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The submenus
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; The contents of a submenu are asked from the core when Vue opens it, and
;; waited for a little (a busy core froze the window, 3 s for each menu).
;; What is not there by then comes later (contents-came) into a slot which
;; shows an ellipsis meanwhile.
(define contents-waited (make-ahash-table))

(define (black) (color "black"))

(define (submenu-contents number)
  (with c (shell-expand number (if (shell-busy?) 0 80))
    (if (list? c)
        (widget-vmenu (build-items (jlist c 'items) 0 menu-context))
        (let* ((wait (widget-text "<#2026>" widget-style-grey (black) #f))
               (slot (shell-slot 0 0 (widget-vmenu (list wait)))))
          (ahash-set! contents-waited number slot)
          slot))))

(define-public (contents-came number c)
  "The contents @c of the submenu @number, which came after it opened"
  (and-with slot (ahash-ref contents-waited number)
    (ahash-remove! contents-waited number)
    (shell-slot-set! slot (widget-vmenu (build-items (jlist c 'items) 0
                                                     menu-context)))
    (shell-debug (string-append "the menu " (number->string number)
                                " is filled"))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The nodes
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (hex2 n)
  (with s (number->string (logand n 255) 16)
    (if (< (string-length s) 2) (string-append "0" s) s)))

(define (rgba->hex s)
  ;; "rgba(r,g,b,a)", as the page has a color, to "#rrggbb"
  (let* ((i (string-index s #\())
         (in (if i (substring s (+ i 1) (string-length s)) s))
         (l (string-tokenize-by-char in #\,))
         (num (lambda (k)
                (or (and (> (length l) k)
                         (with n (string->number (string-trim-both (list-ref l k)))
                           (and (integer? n) (exact? n) n)))
                    0))))
    (string-append "#" (hex2 (num 0)) (hex2 (num 1)) (hex2 (num 2)))))

(define (build-label node style)
  ;; what an entry or a submenu shows: its icon or its label
  (cond ((!= (jstr node 'icon) "")
         ;; By its name, as the menus of TeXmacs name it: Vue finds the file
         ;; in the icon set and the theme, and gives it the size of an icon
         ;; (the file which the core found is drawn at its own size: a flag
         ;; filled the window)
         (widget-xpm (string->url (jtext node 'icon))))
        ((jhas? node 'color)
         ;; a color of a palette: a patch of it
         (let ((w (if (jhas? node 'width) (jsize node 'width) 24))
               (h (if (jhas? node 'height) (jsize node 'height) 18)))
           (widget-color (rgba->hex (jstr node 'color)) #f #f
                         (* w 256) (* h 256))))
        ((jtruth node 'symbol)
         ;; a symbol of a palette of mathematics: typeset as in a document
         ;; (the font of the interface has no such glyphs). A symbol which
         ;; Unicode has not comes under its name of TeXmacs ("<big-int-2>"),
         ;; and the core also says the symbol as TeXmacs names it ("<jmath>"),
         ;; which is what is typeset: back from Unicode it would be a
         ;; character by its number, which the fonts of mathematics may not
         ;; have. (Not transparent: on the grey of the menus, a canvas of Vue
         ;; which paints nothing behind it stays white.)
         (let* ((l (jstr node 'label))
                (n (string-length l))
                (sym (if (and (> n 2) (char=? (string-ref l 0) #\<)
                              (char=? (string-ref l (- n 1)) #\>))
                         l (jtext node 'label)))
                (sym* (if (!= (jstr node 'tm) "") (jstr node 'tm) sym)))
           (widget-box '(tuple) sym* (black) #f #f)))
        (else (widget-text (jtext node 'label) style (black) #f))))

(define (strings-of l)
  (map (lambda (v) (shell-text (if (string? v) v ""))) l))

(define (labelled node w)
  ;; an input with its label before it
  (if (== (jstr node 'label) "") w
      (widget-hlist (list (widget-text (jtext node 'label) 0 (black) #f)
                          (widget-glue #f #f (* 6 256) 0)
                          w))))

(define told-kinds (make-ahash-table))

(define (build-kind kind node style st c)
  (let ((row (in-row c)) (column (in-column c))
        (items (lambda (c*) (build-items (jlist node 'items) style c*)))
        (width (jtext node 'width)))
    (cond
     ((in? kind '("horizontal" "hlist" "class"))
      (if (dialog? c) (widget-hlist (items row)) (widget-hmenu (items row))))
     ((in? kind '("vertical" "vlist" "division"))
      (if (dialog? c) (widget-vlist (items column)) (widget-vmenu (items column))))
     ((== kind "minibar") (widget-minibar-menu (items row)))
     ((== kind "tile")
      ;; (at least one column: with none the layout went round for ever)
      (widget-tmenu (items row)
                    (if (jhas? node 'columns) (max 1 (jnum node 'columns)) 8)))
     ((== kind "separator")
      (widget-separator (if (dialog? c) (jtruth node 'vertical) (row? c))))
     ((== kind "group") (widget-menu-group (jtext node 'label) style))
     ((== kind "glue")
      (widget-glue (jtruth node 'hext) (jtruth node 'vext)
                   (* (jsize node 'width) 256) (* (jsize node 'height) 256)))
     ((== kind "text") (widget-text (jtext node 'label) style (black) #f))
     ((== kind "color")
      ;; a patch of a color by itself (the color of the text, in the footer)
      (and (jhas? node 'color) (build-label node style)))
     ((== kind "entry")
      (let* ((st* (logior st
                          (if (and (jtruth node 'button) (dialog? c))
                              widget-style-button 0)
                          (if (and (dialog? c) (!= (jstr node 'check) ""))
                              widget-style-pressed 0)))
             ;; (a symbol or a color of a palette: the patch alone)
             (patch? (or (jtruth node 'symbol) (jhas? node 'color))))
        (widget-menu-button (build-label node st*)
                            (invoke-command (jnum node 'action))
                            (jtext node 'check)
                            (if patch? "" (jtext node 'shortcut))
                            st*)))
     ((== kind "submenu")
      (let* ((number (jnum node 'contents))
             (pw (object->promise-widget
                  (lambda () (submenu-contents number))))
             (label (build-label node st)))
        (if (== (jstr node 'pull) "right")
            (widget-pullright-button label pw)
            (widget-pulldown-button label pw))))
     ((== kind "refreshable")
      ;; a part which the core may send again (refresh-part)
      (shell-slot (jnum node 'number) c (pack (items c) c)))
     ((in? kind '("hsplit" "vsplit"))
      (with l (items column)
        (cond ((< (length l) 2) (pack l column))
              ((== kind "hsplit") (widget-hsplit (car l) (cadr l)))
              (else (widget-vsplit (car l) (cadr l))))))
     ((== kind "scrollable")
      ;; A list of choices scrolls by itself in Vue when it has less room
      ;; than it needs (in a resize): around it a canvas would be a second
      ;; thing which scrolls, at the same place, and the wheel went to the
      ;; one which had nothing to scroll
      (with in (jlist node 'items)
        (if (and (= (length in) 1) (== (jstr (car in) 'kind) "choice"))
            (pack (items column) column)
            (widget-scrollable (pack (items column) column) 0))))
     ((== kind "resize")
      (let* ((inside (context (dialog? c) #f #t))
             (inner (pack (items inside) inside))
             (h (jtext node 'height)))
        (widget-resize inner 0 width h width h width h "" "")))
     ((== kind "box")
      (widget-vlist
       (append (if (== (jstr node 'label) "") '()
                   (list (widget-menu-group (jtext node 'label) style)))
               (items column))))
     ((== kind "aligned")
      (let ((lhs (map (lambda (r)
                        (pack (build-items (jlist r 'left) style row) row))
                      (jlist node 'rows)))
            (rhs (map (lambda (r)
                        (pack (build-items (jlist r 'right) style row) row))
                      (jlist node 'rows))))
        (widget-aligned lhs rhs)))
     ((== kind "tabs")
      ;; (with icons for the tabs, by their names as for the buttons: the
      ;; preferences)
      (let* ((l (jlist node 'tabs))
             (tabs (map (lambda (t)
                          (pack (build-items (jlist t 'label) style row) row))
                        l))
             (bodies (map (lambda (t)
                            (pack (build-items (jlist t 'items) style column)
                                  column))
                          l))
             (icons (list-filter
                     (map (lambda (t)
                            (and (!= (jstr t 'icon) "")
                                 (string->url (jtext t 'icon))))
                          l)
                     (lambda (x) x))))
        (if (and (pair? tabs) (= (length icons) (length tabs)))
            (widget-icon-tabs icons tabs bodies)
            (widget-tabs tabs bodies))))
     ((== kind "view")
      ;; A view fills the room it is given, and where nothing gives it any
      ;; (a page of tabs in a window which takes the size of its contents:
      ;; the consoles) it had none. It gets the size which the core says,
      ;; unless something around it already sets one (a resize).
      (let* ((w (jsize node 'width)) (h (jsize node 'height))
             (v (shell-view-new (jnum node 'view) #t
                                (or (not (jhas? node 'input))
                                    (jtruth node 'input))
                                w h)))
        (if (and (not (sized? c)) (> w 0) (> h 0))
            (let ((vw (string-append (number->string w) "px"))
                  (vh (string-append (number->string h) "px")))
              (widget-resize v 0 vw vh vw vh vw vh "" ""))
            v)))
     ((== kind "input")
      (let* ((value (jstr node 'value))
             (others (list-filter (jlist node 'proposals)
                                  (lambda (v) (!= v value))))
             (w (widget-input (answer-command (jnum node 'answer) dialog-submit)
                              (jtext node 'type)
                              (cons (shell-text value) (strings-of others))
                              st width)))
        (when (and (not first-input) (== st style)) ; (enabled)
          (set! first-input w))
        w))
     ((== kind "enum")
      (let ((vals (append (strings-of (jlist node 'values))
                          (if (jtruth node 'editable) (list "") '()))))
        (labelled node
                  (widget-enum (answer-command (jnum node 'answer) 0)
                               vals (jtext node 'value) st width))))
     ((== kind "choice")
      (let* ((cmd (answer-command (jnum node 'answer) 0))
             (vals (strings-of (jlist node 'values)))
             (chosen (strings-of (jlist node 'chosen)))
             (one (if (pair? chosen) (car chosen) "")))
        (cond ((jhas? node 'filter)
               (widget-filtered-choice cmd vals one (jtext node 'filter)))
              ((jtruth node 'multiple) (widget-choices cmd vals chosen st))
              (else (widget-choice cmd vals one st)))))
     ((== kind "toggle")
      (with on? (jtruth node 'on)
        (labelled node
                  (widget-toggle (toggle-command (jnum node 'answer) on?)
                                 on? st))))
     (else
      (when (not (ahash-ref told-kinds kind))
        (ahash-set! told-kinds kind #t)
        (display* "tau_shell] no widget yet for " kind "\n"))
      (and (dialog? c)
           (widget-text (string-append "[" kind "]") widget-style-grey
                        (black) #f))))))

(define-public (build node style c)
  "The widget of the node @node in the context @c, or #f"
  (let* ((kind (jstr node 'kind))
         (enabled? (or (not (jhas? node 'enabled)) (jtruth node 'enabled)))
         (st (logior style (if enabled? 0
                               (+ widget-style-inert widget-style-grey))))
         (w (build-kind kind node style st c)))
    (if (and w (!= (jstr node 'help) "") (in? kind '("entry" "submenu")))
        (widget-balloon w (widget-text (jtext node 'help) 0 (black) #f))
        w)))

(define-public (build-items items style c)
  "The widgets of the nodes @items (in their order: the first input is the
one which takes the keyboard)"
  (let loop ((l items) (acc '()))
    (if (null? l) (reverse acc)
        (with w (build (car l) style c)
          (loop (cdr l) (if w (cons w acc) acc))))))
