
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; MODULE      : menu-serial.scm
;; DESCRIPTION : the interface as data, for the page of Tau
;; COPYRIGHT   : (C) 2026  Massimiliano Gubinelli
;;
;; This software falls under the GNU general public license version 3 or later.
;; It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
;; in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Tau has no widgets (docs/tau-design.md): menus, icon bars and dialogs are
;; described to the page as data, in the vocabulary of the menu markup
;; (menu-define.scm) with its dynamic parts evaluated and its attributes
;; resolved. This file walks the markup as menu-widget.scm does, and makes
;; nodes where that file makes widgets.
;;
;; A node is an association list, with its kind under 'kind; a list of
;; nodes is a vector. They are written as JSON.
;;
;; The actions of the entries and the contents of the submenus are closures.
;; They are kept in a table, under numbers which go to the page; the page
;; sends a number back to invoke an action or to ask for the contents of a
;; submenu. The numbers belong to a part of the interface (the menu bar, an
;; icon bar...): they are forgotten when the part is described again.

(texmacs-module (kernel gui menu-serial)
  (:use (kernel gui menu-widget) (kernel gui tau-json)))

(define json json-write)          ;; (kernel gui tau-json)
(define json-join json-write-join)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The actions and the contents which are kept for the page
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define serial-table (make-ahash-table)) ;; number -> (part . closure)
(define serial-parts (make-ahash-table)) ;; part -> list of numbers
(define serial-next 1)
(define serial-part "none")              ;; the part which is being described

(define (serial-keep proc)
  "Keep the closure @proc for the current part, return its number."
  (with n serial-next
    (set! serial-next (+ serial-next 1))
    (ahash-set! serial-table n (cons serial-part proc))
    (ahash-set! serial-parts serial-part
                (cons n (or (ahash-ref serial-parts serial-part) '())))
    n))

(define serial-children (make-ahash-table)) ;; part -> list of parts
(define serial-refresh (make-ahash-table))  ;; number -> (kind . part)
(define serial-contents (make-ahash-table)) ;; numbers of contents -> #t
(define serial-answers (make-ahash-table))  ;; numbers of inputs -> #t
(define serial-actions (make-ahash-table))  ;; numbers of actions -> #t

(define (serial-keep-action proc)
  "Keep the action @proc of an entry (tau-invoke)."
  (with n (serial-keep proc)
    (ahash-set! serial-actions n #t)
    n))

(define (serial-keep-contents make)
  "Keep the closure @make, which gives the contents of a submenu (tau-expand)."
  (with n (serial-keep make)
    (ahash-set! serial-contents n #t)
    n))

(define (serial-forget part)
  "Forget the closures of @part, and those of the parts inside it."
  (for (sub (or (ahash-ref serial-children part) '()))
    (serial-forget sub))
  (ahash-remove! serial-children part)
  (for (n (or (ahash-ref serial-parts part) '()))
    (ahash-remove! serial-table n)
    (ahash-remove! serial-contents n)
    (ahash-remove! serial-answers n)
    (ahash-remove! serial-actions n)
    (ahash-remove! serial-refresh n))
  (ahash-remove! serial-parts part))

(define (serial-in-part part thunk)
  "The value of @thunk, whose closures are kept for @part."
  ;; (the part is given back on an error too: what was described next was
  ;; kept for a part which was gone)
  (with old serial-part
    (set! serial-part part)
    (with r (catch #t thunk
              (lambda err (set! serial-part old) (apply throw err)))
      (set! serial-part old)
      r)))

(define (from-page x)
  "The value @x of the page (strings in UTF-8) for TeXmacs."
  (cond ((string? x) (utf8->cork x))
        ((pair? x) (map from-page x))
        (else x)))

(define (serial-keep-answer cmd)
  "Keep the command @cmd, which the page calls with the value of an input."
  (with n (serial-keep (lambda args (apply cmd (map from-page args))))
    (ahash-set! serial-answers n #t)
    n))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; What the core says by itself
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; The messages which Scheme sends (a dialog which opens or closes, a part
;; which is refreshed) wait here; they leave at the end of the turn of the
;; core (tau_turn), in their order.

(define outbox '())

(define-public (tau-post kind part props)
  (set! outbox (cons `((t . ,kind) (part . ,part) ,@props) outbox)))

(tm-define (tau-outbox)
  (:synopsis "The waiting messages for the page as JSON, or the empty string")
  (if (null? outbox) ""
      (with l (reverse outbox)
        (set! outbox '())
        ;; (each by itself: one which cannot be written is left out, and
        ;; the others of the turn still leave)
        (string-append
         "{\"msgs\":["
         (json-join
          (list-filter
           (map (lambda (m) (catch #t (lambda () (json m)) (lambda args "")))
                l)
           (lambda (s) (!= s ""))))
         "]}"))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Labels
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (serial-text s)
  "The string @s of TeXmacs for the page."
  (cork->utf8 s))

(define (translatable? s)
  (or (string? s) (func? s 'concat) (func? s 'verbatim) (func? s 'replace)))

(define (active? style)
  (== (logand style widget-style-inert) 0))

(define (icon-file name)
  "The file of the icon @name, or the empty string. As the core finds it
   (mupdf_load_xpm): the markup says .xpm, and the icon is the SVG file of
   that name in the theme (light) of the icon sets along the path of the
   pixmaps, or else next to where the name is found; then PNG files."
  (let* ((base (if (string-ends? name ".xpm")
                   (substring name 0 (- (string-length name) 4))
                   name))
         (path (unix->url "$TEXMACS_PIXMAP_PATH"))
         (try (lambda (dir suffix)
                (with u (url-resolve
                         (url-append dir (unix->url (string-append base suffix)))
                         "r")
                  (and (not (url-none? u)) (url-concretize u))))))
    (or (try (url-append path (unix->url "light")) ".svg")
        (try path ".svg")
        (try path "_x2.png")
        (try path ".png")
        "")))

(define icon-files (make-ahash-table))

(tm-define (tau-forget-icon-files)
  (:synopsis "Find the files of the icons again (the icon set changed)")
  (set! icon-files (make-ahash-table)))

(define (icon-file* name)
  (or (ahash-ref icon-files name)
      (with f (icon-file name)
        (ahash-set! icon-files name f)
        f)))

(define (css-color col)
  "The colour @col of TeXmacs (a name, #rrggbb) for a style sheet."
  (with l (named-color->rgba col)
    (if (and (list? l) (>= (length l) 3))
        (string-append "rgba(" (number->string (first l)) ","
                       (number->string (second l)) ","
                       (number->string (third l)) ","
                       (number->string (if (>= (length l) 4)
                                           (/ (round (* 100 (/ (fourth l) 255.0))) 100.0)
                                           1))
                       ")")
        "")))

(define (pattern-file col)
  "The file of the pattern @col, or the empty string."
  (if (and (func? col 'pattern) (>= (length col) 2) (string? (cadr col)))
      (let* ((name (unix->url (cadr col)))
             (u (if (url-rooted? name) name
                    (url-resolve (url-append (unix->url "$TEXMACS_PATTERN_PATH")
                                             name) "r"))))
        (if (and (not (url-none? u)) (url-exists? u)) (url-concretize u) ""))
      ""))

(define (serial-color col w h)
  "The properties of a label which is a colour or a pattern, of a size."
  `((color . ,(if (string? col) (css-color col) ""))
    ,@(with f (if (string? col) "" (pattern-file col))
        (if (== f "") '() `((file . ,f) (pattern . #t))))
    (width . ,(if (number? w) w 24))
    (height . ,(if (number? h) h 16))))

(define (serial-label p style)
  "The properties of the label @p."
  (cond ((translatable? p)
         `((label . ,(serial-text (translate p)))))
        ((tuple? p 'balloon 2)
         (append (serial-label (cadr p) style)
                 (if (translatable? (caddr p))
                     `((help . ,(serial-text (translate (caddr p)))))
                     '())))
        ((tuple? p 'extend)
         (serial-label (cadr p) style))
        ((tuple? p 'style 2)
         (serial-label (caddr p) style))
        ((tuple? p 'text 2)
         `((label . ,(serial-text (caddr p))) (symbol . #t)))
        ((tuple? p 'icon 1)
         `((icon . ,(cadr p)) (file . ,(icon-file* (cadr p)))))
        ((tuple? p 'color 5)
         (serial-color (second p) (fifth p) (sixth p)))
        (else '())))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Entries
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (find-shortcut what)
  "The shortcut of the command @what, as it is shown."
  (with r (kbd-find-inv-binding what)
    (cond ((nstring? r) "")
          ((== r "") "")
          (else (serial-text (translate (kbd-system-rewrite r)))))))

(define (entry-shortcut label action opt-key)
  (cond (opt-key (serial-text (translate (kbd-system-rewrite opt-key))))
        ((pair? label) "")
        (else (with source (promise-source action)
                (if source (find-shortcut source) "")))))

(define (entry-check-sub result propose)
  (cond ((string? result) result)
        (result propose)
        (else "")))

(define (entry-check opt-check action)
  (if opt-check
      (entry-check-sub ((cadr opt-check)) (car opt-check))
      (with source (promise-source action)
        (cond ((not (and source (pair? source))) "")
              (else (with prop (property (car source) :check-mark)
                      (entry-check-sub
                       (and prop (apply (cadr prop) (cdr source)))
                       (and prop (car prop)))))))))

(define (label-add-dots l)
  (cond ((string? l) (string-append l "..."))
        ((and (pair? l) (in? (car l) '(concat verbatim)))
         `(,@(cDr l) ,(label-add-dots (cAr l))))
        (else l)))

(define (entry-dots label action)
  (with source (promise-source action)
    (if (and source (pair? source) (property (car source) :interactive))
        (label-add-dots label)
        label)))

(define (entry-enabled? style action)
  (and (active? style)
       (with source (promise-source action)
         (or (not (pair? source))
             (with prop (property (car source) :applicable)
               ;; (yes or no: the test may answer with what it found)
               (or (not prop)
                   (if (apply (car prop) (list)) #t #f)))))))

(define (entry-help action)
  (and-with source (promise-source action)
    (and (pair? source)
         (or (and-with prop (property (car source) :balloon)
               (with txt (apply (car prop) (cdr source))
                 (and (string? txt) txt)))
             (and-with prop (property (car source) :synopsis)
               (and (pair? prop) (string? (car prop))
                    (not (string-occurs? "@" (car prop)))
                    (translate (car prop))))))))

(define (entry-attrs label action opt-key opt-check)
  (cond ((match? label '(check :%1 :string? :%1))
         (entry-attrs (cadr label) action opt-key (cddr label)))
        ((match? label '(shortcut :%1 :string?))
         (entry-attrs (cadr label) action (caddr label) opt-check))
        (else (values label action opt-key opt-check))))

(define (serial-bold style)
  (if (!= (logand style widget-style-bold) 0) '((bold . #t)) '()))

;; The commands of the items of a promise may go through a procedure which
;; it sets (menu-wrap-commands, menu-widget.scm): the menus of the tags of
;; the footer run them with the cursor in the tag. It is kept for the
;; entries, and for the submenus, whose contents are described later.
(define (serial-wrapped action)
  (with wrap (menu-commands-wrapper)
    (if (not wrap) action
        (lambda () (wrap action)))))

(define (serial-with-wrapper wrap thunk)
  (with outer (menu-commands-wrapper)
    (dynamic-wind
      (lambda () (menu-wrap-commands wrap))
      thunk
      (lambda () (menu-wrap-commands outer)))))

(define (serial-entry p style)
  "The node of the entry @p: its label and its action."
  (receive (label action opt-key opt-check)
      (entry-attrs (car p) (cAr p) #f #f)
    (let* ((enabled? (entry-enabled? style action))
           (props (serial-label (entry-dots label action) style))
           (help (or (assoc-ref props 'help)
                     (and-with h (entry-help action) (serial-text h)))))
      `((kind . entry)
        ,@(assoc-remove! (list-copy props) 'help)
        (shortcut . ,(entry-shortcut label action opt-key))
        (check . ,(entry-check opt-check action))
        (enabled . ,enabled?)
        ,@(if (!= (logand style widget-style-button) 0) '((button . #t)) '())
        ,@(serial-bold style)
        ,@(if help `((help . ,help)) '())
        (action . ,(serial-keep-action (serial-wrapped action)))))))

;; In the page a symbol of a palette is a picture which the core makes: the
;; fonts of the browser do not have all the symbols of TeXmacs (<jmath>,
;; the big operators...), nor the same glyphs. Each is drawn once, as in
;; a formula in the default font (make_symbol_image), and kept among the
;; files of the user (which stay in the browser).

(define (string-ascii? s)
  (list-and (map (lambda (c) (< (char->integer c) 128)) (string->list s))))

(define symbol-files (make-ahash-table))

(define (symbol-file-name sym)
  (string-append
   (apply string-append
          (map (lambda (c) (number->string (char->integer c) 16))
               (string->list sym)))
   ".png"))

(define (symbol-file sym)
  "The file of a picture of the symbol @sym, or the empty string."
  (or (ahash-ref symbol-files sym)
      (let* ((dir (url-append (unix->url "$TEXMACS_HOME_PATH")
                              (unix->url "system/cache/symbol-pictures")))
             (u (url-append dir (unix->url (symbol-file-name sym))))
             (f (catch #t
                  (lambda ()
                    (when (not (url-exists? u))
                      (when (not (url-exists? dir)) (system-mkdir dir))
                      (symbol->image u sym))
                    (if (url-exists? u) (url-concretize u) ""))
                  (lambda args ""))))
        (ahash-set! symbol-files sym f)
        f)))

(define (symbol-tip symstring sh)
  "The balloon of a symbol in the page: the picture of the symbol, as the core
   draws it (the balloon of the core is its markup), and its keyboard
   equivalent. Nothing where the page has no pictures: the help is the text."
  (with f (if (in-browser?) (symbol-file symstring) "")
    (if (== f "") '()
        `((tip . ,(list->vector
                   (cons `((kind . text) (label . ,(serial-text symstring))
                           (symbol . #t) (file . ,f))
                         (if (== sh "") '()
                             (list `((kind . text)
                                     (label . ,(string-append
                                                "keyboard equivalent: "
                                                sh))))))))))))

(define (serial-symbol p style)
  "The node of the symbol button @p."
  (with (tag symstring . opt) p
    (let* ((opt-cmd (and (nnull? opt) (procedure? (car opt)) (car opt)))
           (source (and opt-cmd (promise-source opt-cmd)))
           (sh (find-shortcut (if source source symstring))))
      `((kind . entry)
        (label . ,(serial-text symstring))
        (symbol . #t)
        ;; (as TeXmacs names it, for an interface which typesets it itself:
        ;; the desktop; Unicode does not say which glyph of mathematics)
        ,@(if (and (in-desktop?) (string-ascii? symstring))
              `((tm . ,symstring)) '())
        ;; (no picture while the command search makes its index)
        ,@(if (and (in-browser?) (not serial-indexing))
              (with f (symbol-file symstring)
                (if (== f "") '() `((file . ,f))))
              '())
        (shortcut . ,sh)
        (check . "")
        (enabled . ,(active? style))
        (help . ,(if (== sh "") (serial-text symstring)
                     (string-append (serial-text symstring)
                                    ",  keyboard equivalent: " sh)))
        ,@(if serial-indexing '() (symbol-tip symstring sh))
        (action . ,(serial-keep-action (or opt-cmd
                                    (lambda () (insert symstring)))))))))

(define (serial-submenu p style)
  "The node of the submenu @p: its label, and a number for its contents."
  (with (tag label . items) p
    `((kind . submenu)
      (pull . ,(if (== tag '=>) "down" "right"))
      ,@(serial-label label style)
      ,@(serial-bold style)
      (enabled . ,(active? style))
      (contents . ,(with wrap (menu-commands-wrapper)
                     (serial-keep-contents
                      (lambda ()
                        (serial-with-wrapper wrap
                          (lambda () (serial-items-list items style #f))))))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Items
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (new-style style x)
  (if (> x 0) (logior style x) (logand style (lognot (- x)))))

(define (serial-container kind items style bar? . props)
  (list `((kind . ,kind)
          ,@props
          (items . ,(list->vector (serial-items-list items style bar?))))))

(define (serial-nodes items style)
  (list->vector (serial-items-list items style #f)))

(define (continuous-input? type)
  "Whether the field of the type @type gives its text and the key at each key"
  ;; (as the other ports say it, vue_widget.cpp: the search and replace
  ;; bars, the spell checker, the fields of the forms; a type may be
  ;; "name#serial:type")
  (let* ((i (string-search-forwards ":" 0 type))
         (name (if (>= i 0) (substring type 0 i) ""))
         (t (if (>= i 0) (substring type (+ i 1) (string-length type)) type))
         (j (string-search-forwards "#" 0 name))
         (serial (if (>= j 0) (substring name (+ j 1) (string-length name)) "")))
    (or (string-starts? t "search")
        (string-starts? t "replace-")
        (string-starts? t "spell")
        (string-starts? serial "form-"))))

(define (serial-input p style)
  "The node of the text field @p."
  (with (tag cmd type props width) p
    (with l (list-filter (props) string?)
      `((kind . input) (type . ,type)
        ;; (these give their text and the key at each key: search-widgets.scm,
        ;; spell-widgets.scm)
        (continuous . ,(and (string? type) (continuous-input? type)))
        (value . ,(if (null? l) "" (serial-text (car l))))
        (proposals . ,(list->vector (map serial-text l)))
        (width . ,width)
        (enabled . ,(active? style))
        (answer . ,(serial-keep-answer cmd))))))

(define (serial-enum cmd vals val width style)
  "The properties of a choice in a list which unfolds, as make-enum."
  (let* ((translate* (if (!= (logand style widget-style-verb) 0)
                         identity translate))
         (xval (val))
         (xvals (vals))
         (edit? (and (nnull? xvals) (== (cAr xvals) "")))
         (nvals (if edit? `(,@(cDr xvals) ,xval) `(,@xvals ,xval)))
         (xvals* (list-remove-duplicates nvals))
         (dec (map (lambda (v) (cons (translate* v) v)) xvals*))
         (cmd* (lambda (r) (cmd (or (assoc-ref dec r) r)))))
    `((value . ,(serial-text (translate* xval)))
      (values . ,(list->vector (map serial-text (map car dec))))
      (editable . ,edit?)
      (width . ,width)
      (enabled . ,(active? style))
      (answer . ,(serial-keep-answer cmd*)))))

(define (serial-setting x)
  (with s (if (procedure? x) (x) x)
    (if (translatable? s) (serial-text (translate s)) "")))

(define (serial-choice p style many?)
  "The node of the list @p, of which one or several are chosen."
  (with (tag cmd vals val) p
    (with v (val)
      `((kind . choice) (multiple . ,many?)
        (values . ,(list->vector (map serial-text (vals))))
        (chosen . ,(list->vector
                    (map serial-text
                         (cond ((string? v) (list v))
                               ((list? v) (list-filter v string?))
                               (else '())))))
        (enabled . ,(active? style))
        (answer . ,(serial-keep-answer cmd))))))

(define (serial-tabs p style icons?)
  "The node of the tabs @p: for each a label and a page."
  (with tab
      (lambda (x)
        (let* ((key (if icons? (caddr x) (cadr x)))
               (items (if icons? (cdddr x) (cddr x))))
          `(,@(if icons?
                  `((icon . ,(cadr x)) (file . ,(icon-file* (cadr x))))
                  '())
            (label . ,(serial-nodes (list key) style))
            (items . ,(serial-nodes items style)))))
    (list `((kind . tabs) (tabs . ,(list->vector (map tab (cdr p))))))))

(define (serial-size x)
  "The size wished among @x, as make-resize."
  (cond ((string? x) x)
        ((and (list? x) (>= (length x) 2) (string? (cadr x))) (cadr x))
        (else "")))

(define (serial-refreshable kind make)
  "A node whose contents, the nodes of @make, are sent again by tau-refresh."
  (let* ((n (serial-keep make))
         (sub (string-append serial-part "/" (number->string n))))
    (ahash-set! serial-refresh n (cons kind sub))
    (ahash-set! serial-children serial-part
                (cons sub (or (ahash-ref serial-children serial-part) '())))
    (list `((kind . refreshable) (name . ,kind) (number . ,n)
            (items . ,(list->vector (serial-in-part sub make)))))))

(define (serial-view wid input?)
  "The node of a view in a dialog: a document which is shown (texmacs-output)
   or edited (texmacs-input). The widget is the view, or the window of the
   view; it lives as long as the part of the interface."
  (with l (texmacs-widget-size wid)
    (serial-keep (lambda () wid))
    (list `((kind . view) (view . ,(caddr l)) (input . ,input?)
            (width . ,(quotient (car l) 256))
            (height . ,(quotient (cadr l) 256))))))

(define (serial-dialog-item p style bar?)
  "The nodes of the item @p of a dialog: an input, tabs, a layout."
  (with tag (car p)
    (cond ((== tag 'input) (list (serial-input p style)))
          ((== tag 'enum)
           (with (tag cmd vals val width) p
             (list `((kind . enum)
                     ,@(serial-enum cmd vals val width style)))))
          ((== tag 'setting-enum)
           (with (tag cmd setting vals val width) p
             (list `((kind . enum) (label . ,(serial-setting setting))
                     ,@(serial-enum cmd vals val width style)))))
          ((== tag 'choice) (list (serial-choice p style #f)))
          ((== tag 'choices) (list (serial-choice p style #t)))
          ((== tag 'filtered-choice)
           (with (tag cmd vals val filter) p
             (list `(,@(serial-choice (list tag cmd vals val) style #f)
                     (filter . ,(serial-text (filter)))))))
          ((== tag 'toggle)
           (with (tag cmd on) p
             (list `((kind . toggle) (on . ,(if (on) #t #f))
                     (enabled . ,(active? style))
                     (answer . ,(serial-keep-answer cmd))))))
          ((== tag 'setting-toggle)
           (with (tag cmd setting on) p
             (list `((kind . toggle) (label . ,(serial-setting setting))
                     (on . ,(if (on) #t #f))
                     (enabled . ,(active? style))
                     (answer . ,(serial-keep-answer cmd))))))
          ((== tag 'setting-group)
           (serial-container 'box (cddr p) style #f
                             `(label . ,(serial-setting (cadr p)))))
          ((== tag 'aligned)
           (list `((kind . aligned)
                   (rows . ,(list->vector
                             (map (lambda (x)
                                    `((left . ,(serial-nodes (list (cadr x))
                                                             style))
                                      (right . ,(serial-nodes (list (caddr x))
                                                              style))))
                                  (cdr p)))))))
          ((in? tag '(tabs responsive-tabs)) (serial-tabs p style #f))
          ((in? tag '(icon-tabs responsive-icon-tabs))
           (serial-tabs p style #t))
          ((in? tag '(scrollable hsplit vsplit))
           (serial-container tag (cdr p) style #f))
          ((in? tag '(division class))
           (with name (cadr p)
             (serial-container tag (cddr p) style #f
                               `(name . ,(with s (if (procedure? name)
                                                     (name) name)
                                           (if (string? s) s ""))))))
          ((== tag 'resize)
           (let* ((w ((cadr p))) (h ((caddr p))))
             (with-resize w h
               (lambda ()
                 (serial-container tag (cdddr p) style #f
                                   `(width . ,(serial-size w))
                                   `(height . ,(serial-size h)))))))
          ((== tag 'texmacs-output)
           (with (tag t tmstyle) p
             (serial-view (widget-texmacs-output (attach-resize (t)) (tmstyle))
                          #f)))
          ((== tag 'texmacs-input)
           (with (tag t tmstyle name) p
             (serial-view (widget-texmacs-input (attach-resize (t)) (tmstyle)
                                                (or (name) (url-none)))
                          #t)))
          ((== tag 'refresh)
           (with (tag s kind) p
             (with name (if (string? s) (string->symbol s) s)
               (serial-refreshable
                kind
                (lambda () (serial-items (list 'link name) style bar?))))))
          ((== tag 'color-input)
           ;; a colour to choose, with the colours proposed: the command
           ;; gets the colour as a tree, as from the picker of the other
           ;; ports (the page has a picker of its own, and the swatches)
           (with (tag cmd bg? props) p
             (let* ((l (catch #t (lambda () (if (procedure? props) (props) props))
                         (lambda err '())))
                    (cols (list-filter
                           (map (lambda (c)
                                  (cond ((string? c) c)
                                        ((and (tree? c) (tree-atomic? c))
                                         (tree->string c))
                                        (else #f)))
                                (if (list? l) l '()))
                           identity)))
               (list `((kind . color-input)
                       (proposals . ,(list->vector (map serial-text cols)))
                       (answer . ,(serial-keep-answer
                                   (lambda (c) (cmd (tree c))))))))))
          ((== tag 'ink)
           ;; drawn with the pointer: the command gets the strokes, each a
           ;; list of points (x y) in pixels, y going up, as in the other
           ;; ports
           (with (tag cmd) p
             (list `((kind . ink)
                     (answer . ,(serial-keep-answer
                                 (lambda (strokes) (cmd strokes))))))))
          ;; a tree view: nothing of TeXmacs uses one yet
          (else (serial-other p)))))

(define (serial-other p)
  "A node for what the page does not show yet."
  (list `((kind . ,(car p)) (unsupported . #t))))

(define (serial-tagged p style bar?)
  "The nodes of the item @p, whose head is a symbol."
  (with tag (car p)
    (cond ((in? tag '(-> =>)) (list (serial-submenu p style)))
          ((== tag 'symbol) (list (serial-symbol p style)))
          ((== tag 'group)
           (list `((kind . group) ,@(serial-label (cadr p) style))))
          ((== tag 'text)
           (list `((kind . text) ,@(serial-label (cadr p) style)
                   ,@(serial-bold style))))
          ((== tag 'glue)
           (list `((kind . glue) (hext . ,(second p)) (vext . ,(third p))
                   (width . ,(fourth p)) (height . ,(fifth p)))))
          ((== tag 'color)
           (list `((kind . color)
                   ,@(serial-color (second p) (fifth p) (sixth p)))))
          ((== tag 'invisible) (list))
          ;; containers
          ((in? tag '(horizontal vertical hlist vlist))
           (serial-container tag (cdr p) style
                             (if (in? tag '(horizontal hlist)) #t #f)))
          ((== tag 'minibar)
           (serial-container tag (cdr p)
                             (logior style widget-style-mini) #t))
          ((== tag 'tile)
           (serial-container tag (cddr p) style #f `(columns . ,(cadr p))))
          ((== tag 'extend)
           (serial-items-list (list (cadr p)) style bar?))
          ((== tag 'style)
           (serial-items-list (cddr p) (new-style style (cadr p)) bar?))
          ;; what computes
          ((== tag 'if)
           (if ((cadr p)) (serial-items-list (cddr p) style bar?) '()))
          ((== tag 'when)
           (let* ((ok? (and (active? style) ((cadr p))))
                  (st (logior style
                              (if ok? 0 (+ widget-style-inert
                                           widget-style-grey)))))
             (serial-items-list (cddr p) st bar?)))
          ((== tag 'for)
           (with (tag gen-func vals-promise) p
             (serial-items-list (append-map gen-func (vals-promise))
                                style bar?)))
          ((== tag 'mini)
           (let* ((maxi (logand style (lognot widget-style-mini)))
                  (mini (logior maxi widget-style-mini)))
             (serial-items-list (cddr p) (if ((cadr p)) mini maxi) bar?)))
          ((== tag 'link)
           (with linked ((eval (cadr p)))
             (if linked (serial-items linked style bar?) '())))
          ((== tag 'dynamic)
           (with dyn (eval (cadr p))
             (if dyn (serial-items dyn style bar?) '())))
          ((== tag 'promise)
           ;; (the promise may set the wrapper of the commands of its
           ;; items, for them only)
           (serial-with-wrapper (menu-commands-wrapper)
             (lambda ()
               (with value ((cadr p))
                 (if (match? value ':menu-item)
                     (serial-items value style bar?)
                     '())))))
          ((== tag 'refreshable)
           (serial-refreshable
            ((cadr p))
            (lambda () (serial-items-list (cddr p) style bar?))))
          ((== tag 'cached)
           (serial-items-list (cdddr p) style bar?))
          ((== tag 'opening)
           ;; (a tool and its items: the core of Tau has no openings of
           ;; tools, see embedded_tool_opening in tm_window.cpp)
           (serial-items-list (cddr p) style bar?))
          ((in? tag '(input enum choice choices filtered-choice toggle
                      color-input tree-view setting-enum setting-toggle
                      setting-group texmacs-input texmacs-output
                      aligned tabs icon-tabs responsive-tabs
                      responsive-icon-tabs scrollable resize hsplit vsplit
                      refresh ink division class))
           (serial-dialog-item p style bar?))
          (else (serial-items-list p style bar?)))))

(define (serial-items-list l style bar?)
  (append-map (lambda (p) (serial-items p style bar?)) l))

(define (serial-items p style bar?)
  "The nodes of the menu items @p, in a bar if @bar?, with a given @style."
  ;; (an item whose code fails, a test or a check mark, is left out and
  ;; said: the whole bar was lost with it, its numbers already forgotten)
  (catch #t
    (lambda () (serial-items-now p style bar?))
    (lambda err
      (display* "menu item failed: " err "\n")
      '())))

(define (serial-items-now p style bar?)
  (if (pair? p)
      (cond ((translatable? (car p))
             (list (serial-entry p style)))
            ((symbol? (car p))
             (serial-tagged p style bar?))
            ((match? (car p) ':menu-wide-label)
             (list (serial-entry p style)))
            (else (serial-items-list p style bar?)))
      (cond ((== p '---) (list `((kind . separator))))
            ((== p '|) (list `((kind . separator) (vertical . #t))))
            (else '()))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The command search (the compact interface of the page)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; The entries of a menu and of all its submenus, each with the labels of
;; the submenus above it, for the page to search by name (Ctrl/Cmd-K). The
;; menu is described as for a bar, in a part of its own, and each submenu
;; is expanded as when it is opened (its contents in a part inside that
;; one), so the numbers of the actions are those which tau-invoke runs; a
;; new index forgets the numbers of the last one. The symbols of the
;; palettes are left out (their labels are glyphs, which no name typed
;; finds), and while the index is made their pictures are not made.

(define serial-indexing #f)
(define index-depth 6)          ;; submenus inside submenus, at most
(define index-budget 3000)      ;; milliseconds, at most

(define (index-label node)
  (or (assoc-ref node 'label) (assoc-ref node 'help) ""))

(define (index-entry node path)
  `((label . ,(index-label node))
    (path . ,(list->vector (reverse path)))
    (shortcut . ,(or (assoc-ref node 'shortcut) ""))
    (check . ,(or (assoc-ref node 'check) ""))
    (enabled . ,(if (assoc-ref node 'enabled) #t #f))
    (action . ,(assoc-ref node 'action))))

(define (index-walk top deadline)
  "The entries of the nodes @top and of their submenus, until @deadline"
  ;; Breadth first: the entries of each menu, then those of the submenus,
  ;; level by level, so that the time which runs out takes the deepest ones
  ;; (paper sizes, languages), not whole menus at the end of the bar. Each
  ;; item to do is (node path depth), the path the labels above, reversed.
  (let loop ((todo (map (lambda (n) (list n '() 0)) top))
             (later '())
             (acc '()))
    (cond ((> (texmacs-time) deadline) acc)
          ((null? todo)
           (if (null? later) acc
               (with (node path depth) (car later)
                 (loop (map (lambda (n)
                              (list n (cons (index-label node) path) (+ depth 1)))
                            (index-expand (assoc-ref node 'contents)))
                       (cdr later) acc))))
          (else
            (with (node path depth) (car todo)
              (with kind (assoc-ref node 'kind)
                (cond ((and (== kind 'entry) (not (assoc-ref node 'symbol))
                            (assoc-ref node 'action)
                            (!= (index-label node) ""))
                       (loop (cdr todo) later (cons (index-entry node path) acc)))
                      ((and (== kind 'submenu) (< depth index-depth)
                            (assoc-ref node 'contents)
                            (!= (index-label node) ""))
                       (loop (cdr todo) (append later (list (car todo))) acc))
                      ((vector? (assoc-ref node 'items))
                       (loop (append (map (lambda (n) (list n path depth))
                                          (vector->list (assoc-ref node 'items)))
                                     (cdr todo))
                             later acc))
                      (else (loop (cdr todo) later acc)))))))))

(define (index-expand n)
  "The nodes of the contents kept under @n (as tau-expand, without JSON)"
  (with x (and (ahash-ref serial-contents n) (ahash-ref serial-table n))
    (if (not x) '()
        (let* ((part (car x))
               (sub (string-append part "/x" (number->string n))))
          (serial-forget sub)
          (when (not (in? sub (or (ahash-ref serial-children part) '())))
            (ahash-set! serial-children part
                        (cons sub (or (ahash-ref serial-children part) '()))))
          (with old serial-part
            (catch #t
              (lambda () (serial-in-part sub (cdr x)))
              (lambda args (set! serial-part old) '())))))))

(tm-define (tau-index-menu part menu)
  (:synopsis "The entries of the menu @menu and of its submenus, for @part")
  (serial-forget part)
  (with old serial-part
    (set! serial-indexing #t)
    (let* ((top (catch #t
                  (lambda () (serial-in-part part
                               (lambda () (serial-items menu 0 #t))))
                  (lambda args '())))
           (entries (catch #t
                      (lambda ()
                        (index-walk top (+ (texmacs-time) index-budget)))
                      (lambda args '()))))
      (set! serial-indexing #f)
      (set! serial-part old)
      `((entries . ,(list->vector (reverse entries)))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; What the core calls
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(tm-define (tau-serialize-part* part menu)
  (:synopsis "The menu @menu as a node, for the part @part of the interface")
  (serial-forget part)
  (set! serial-part part)
  `((items . ,(list->vector (serial-items menu 0 #t)))))

(tm-define (tau-serialize-part part menu)
  (:synopsis "The menu @menu as JSON, for the part @part of the interface")
  (json (tau-serialize-part* part menu)))

(tm-define (tau-expand n)
  (:synopsis "The contents kept under the number @n, as JSON")
  ;; Only what was kept as contents: a number of an action is not run
  ;; here. What a submenu holds is kept in a part of its own, inside the
  ;; part of the submenu, and forgotten when the submenu is opened again:
  ;; a menu which is opened many times does not fill the table.
  (with x (and (ahash-ref serial-contents n) (ahash-ref serial-table n))
    (if (not x)
        ;; (a submenu of a menu which was described again meanwhile)
        "{\"items\":[{\"kind\":\"text\",\"label\":\"(the menu had changed)\"}]}"
        (let* ((part (car x))
               (sub (string-append part "/x" (number->string n))))
          (serial-forget sub)
          (when (not (in? sub (or (ahash-ref serial-children part) '())))
            (ahash-set! serial-children part
                        (cons sub (or (ahash-ref serial-children part) '()))))
          (with old serial-part
            (catch #t
              (lambda ()
                (json `((items . ,(list->vector
                                   (serial-in-part sub (cdr x)))))))
              (lambda args
                (set! serial-part old)
                "{\"items\":[]}")))))))

;; A number which is no longer kept: the menu or the dialog was described
;; again while the click was on its way. The user is told, rather than
;; nothing happening. (Not for an answer: a field of a dialog may give its
;; value as the dialog goes, after its numbers were forgotten.)
(define (serial-stale)
  (set-temporary-message "The menu had changed: choose again" "" 2500))

(tm-define (tau-invoke n)
  (:synopsis "Run the action kept under the number @n")
  ;; (only the number of an action: the contents of a submenu, an input or
  ;; a view are not run from outside)
  (with x (ahash-ref serial-table n)
    (cond ((not x) (serial-stale))
          ((ahash-ref serial-actions n)
           (with action (cdr x)
             (exec-delayed (lambda () (protected-call action))))))))

(tm-define (tau-answer n . args)
  (:synopsis "Give the value @args of the input kept under the number @n")
  ;; (only the number of an input: an action of a menu, or the contents of
  ;; a submenu, is not given values from outside)
  (and-with x (and (ahash-ref serial-answers n) (ahash-ref serial-table n))
    (with cmd (cdr x)
      (exec-delayed
        (lambda () (protected-call (lambda () (apply cmd args))))))))

(tm-define (tau-refresh kind)
  (:synopsis "Describe again the parts of the interface of the kind @kind")
  (for (x (ahash-table->list serial-refresh))
    (let* ((n (car x)) (k (cadr x)) (sub (cddr x)))
      ;; (a part inside another one which was just described is forgotten)
      ;; (one which fails does not stop the others)
      (when (and (== k kind) (ahash-ref serial-refresh n))
        (with make (cdr (ahash-ref serial-table n))
          (serial-forget sub)
          (catch #t
            (lambda ()
              (tau-post "refresh" sub
                        `((number . ,n)
                          (items . ,(list->vector
                                     (serial-in-part sub make))))))
            (lambda err
              (display* "refresh failed: " err "\n"))))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Dialogs
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; A dialog is a part of the interface as a bar is, which the page shows in
;; a window of its own. It has the number of a window (window-new,
;; kernel/texmacs/tm-registry.scm), whose fields (texmacs-input) are made in
;; its opening and end with it; the page says when the user closes it
;; (tau-dialog-closed), and takes it away when the core says so.

(define dialog-quits (make-ahash-table)) ;; number -> what is done on closing
(define dialog-shown (make-ahash-table)) ;; number -> (menu name . props)

(define (dialog-part id)
  (string-append "dialog-" (number->string id)))

(tm-define (tau-dialog-new)
  (:synopsis "A number for a new dialog")
  (window-new))

(define (in-dialog-opening id thunk)
  ;; @thunk with the dialog @id as the current opening, and the former one
  ;; current again afterwards
  (let* ((old (opening-current)))
    (opening-set id)
    (with r (catch #t thunk
              (lambda err (opening-set old) (apply throw err)))
      (opening-set old)
      r)))

(tm-define (tau-dialog-show id menu name quit . props)
  (:synopsis "Show the dialog @id with the contents @menu and the title @name")
  (with part (dialog-part id)
    (serial-forget part)
    (ahash-set! dialog-quits id quit)
    (ahash-set! dialog-shown id (cons* menu name props))
    ;; (the fields of the dialog are made as it is described)
    (let ((items (in-dialog-opening id
                   (lambda ()
                     (serial-in-part
                      part (lambda () (serial-items menu 0 #f)))))))
      (window-made id)
      (tau-post "dialog" part
                `((id . ,id)
                  (title . ,(serial-text (translate name)))
                  ,@props
                  (items . ,(list->vector items)))))))

(tm-define (tau-dialog-close id)
  (:synopsis "Take the dialog @id away")
  ;; (its fields end at once: window-end)
  (window-end id)
  (when (ahash-ref dialog-quits id)
    (ahash-remove! dialog-quits id)
    (ahash-remove! dialog-shown id)
    (serial-forget (dialog-part id))
    (tau-post "close" (dialog-part id) `((id . ,id)))))

(tm-define (tau-dialogs-again)
  (:synopsis "Describe the dialogs which are open again (the icon set changed)")
  ;; (not those with fields, texmacs-input: they would be made again, and
  ;; what is typed in them lost; those keep their icons)
  (for (x (ahash-table->list dialog-shown))
    (let ((id (car x)) (menu (cadr x)) (name (caddr x)) (props (cdddr x)))
      (when (and (ahash-ref dialog-quits id) (not (window-has-fields? id)))
        (apply tau-dialog-show
               (cons* id menu name (ahash-ref dialog-quits id) props))))))

(tm-define (tau-dialog-closed id)
  (:synopsis "The user closed the dialog @id")
  (and-with quit (ahash-ref dialog-quits id)
    (exec-delayed (lambda () (protected-call quit)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Questions
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (interactive-call fun vals types)
  (learn-interactive
   fun (map (lambda (i v t) (cons (number->string i) (if (== t "password") "" v)))
            (.. 0 (length vals)) vals types))
  (apply fun vals))

(tm-define (tau-interactive fun args)
  (:synopsis "Ask the arguments @args of @fun in a dialog and call it")
  (if (null? args) (fun)
      (let* ((id (tau-dialog-new))
             (close (lambda () (tau-dialog-close id)))
             (types (map cadr args))
             (vals (list->vector
                    (map (lambda (a) (if (pair? (cddr a)) (caddr a) "")) args)))
             (ok (lambda ()
                   (close)
                   (interactive-call fun (vector->list vals) types)))
             (row (lambda (a i)
                    `(item (text ,(car a))
                           (input ,(lambda (s)
                                     (when (string? s) (vector-set! vals i s)))
                                  ,(cadr a) ,(lambda () (cddr a)) "24em"))))
             (question? (and (list-1? args) (== (car types) "question")))
             (answer (lambda (v)
                       (list v (lambda ()
                                 (close)
                                 (interactive-call fun (list v) types)))))
             (buttons (if question?
                          (map answer (cddar args))
                          `(("Cancel" ,close) ("Ok" ,ok))))
             (body (if question?
                       `(text ,(caar args))
                       `(aligned ,@(map row args (.. 0 (length args))))))
             (menu `(vertical
                      (glue #f #f 0 10)
                      (hlist (glue #f #f 16 0) ,body (glue #f #f 16 0))
                      (glue #f #f 0 12)
                      (hlist (glue #t #f 16 0)
                             (style ,widget-style-button ,@buttons)
                             (glue #f #f 16 0))
                      (glue #f #f 0 10))))
        (tau-dialog-show id menu
                         (if (string-ends? (caar args) "?")
                             "Question" "Enter data")
                         close
                         `(submit . ,(not question?))))))
