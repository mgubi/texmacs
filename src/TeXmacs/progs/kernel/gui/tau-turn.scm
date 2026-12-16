;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; MODULE      : tau-turn.scm
;; DESCRIPTION : what the core of Tau decides for the page
;; COPYRIGHT   : (C) 2026  Massimiliano Gubinelli
;;
;; This software falls under the GNU general public license version 3 or later.
;; It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
;; in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; The C++ of Tau (src/Tau) draws the views and passes the keys and the
;; pointer on; what is said to the page besides, and what the messages of
;; the page which are not input ask, is decided here:
;;
;;   - the bars which are shown, the full screen, the parts of the
;;     interface (the menu bar, the icon bars, the tools, a context menu);
;;   - the footer and its menus (the interactive status bar);
;;   - the state of the buffers and of the places, for the tabs and panes;
;;   - the messages of the page which name an action, a dialog, a buffer
;;     or a file (tau-call, from tau_call in src/Tau);
;;   - what is pasted from the page, and the images dropped on a view.
;;
;; All of it leaves by the outbox of menu-serial.scm, at the end of the
;; turn of the core (tau-turn-end).

(texmacs-module (kernel gui tau-turn)
  (:use (kernel gui menu-serial) (kernel gui tau-json)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The bars and the parts of the interface
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; The core has no windows (Texmacs/tm_window.hpp): a view is shown at a
;; place, and the bars around the views are of the page. The bars are
;; there until they are hidden, the tools once they are shown.

(define part-visible (make-ahash-table))

(define (tool-part? part)
  (or (string-starts? part "side-") (string-starts? part "bottom-")))

(tm-define (tau-get-visible part)
  (:synopsis "Whether the part @part of the interface is shown")
  (with v (ahash-ref part-visible part)
    (if (boolean? v) v (not (tool-part? part)))))

(tm-define (tau-set-visible part flag)
  (:synopsis "Show or hide the part @part of the interface")
  (ahash-set! part-visible part (== flag #t))
  (tau-post "visible" part `((visible . ,(== flag #t)))))

(tm-define (tau-fullscreen on?)
  (:synopsis "The page in full screen or not")
  (tau-post "fullscreen" "" `((on . ,(== on? #t)))))

;; Presentation mode hides the header (the menu) and the footer, which come
;; back as they were when it is left. The bars and the full screen are of
;; the page, which has one set of them for all the places: what was shown
;; is kept for the page, so leaving at another place than the one where the
;; mode was entered restores the bars as they were.
(define bars-before-presentation (cons #t #t)) ; (header . footer)

(tm-define (tau-full-screen on? edit? presenting?)
  (:synopsis "Enter or leave full screen (@edit?) or presentation mode")
  ;; @presenting?: whether presentation mode was on (tm_frame.cpp keeps it)
  (cond ((and on? (not edit?))
         (when (not presenting?)
           (set! bars-before-presentation
                 (cons (tau-get-visible "menu") (tau-get-visible "footer"))))
         (tau-set-visible "menu" #f)
         (tau-set-visible "footer" #f))
        (presenting?
         (tau-set-visible "menu" (car bars-before-presentation))
         (tau-set-visible "footer" (cdr bars-before-presentation))))
  ;; (the page takes the whole screen, if the browser lets it)
  (tau-fullscreen on?))

(tm-define (tau-part-name which)
  (:synopsis "The part of the interface of number @which (tm_frame.cpp)")
  ;; -1 for the menu bar, 0 to 3 for the icon bars, 10 and more for the
  ;; side tools, 20 and more for the bottom tools
  (cond ((< which 0) "menu")
        ((< which 10) (string-append "icons-" (number->string which)))
        ((< which 20) (string-append "side-" (number->string (- which 10))))
        (else (string-append "bottom-" (number->string (- which 20))))))

(define (serialized part menu)
  ;; (an error is no description: the part is then empty, on both sides;
  ;; the page dropped it, and kept a bar whose numbers were forgotten)
  (catch #t
    (lambda () (tau-serialize-part* part menu))
    (lambda err
      (display* "tau: the part " part " cannot be described: " err "\n")
      '((items . #())))))

(tm-define (tau-chrome which menu)
  (:synopsis "Describe the menu @menu for the part of number @which")
  (with part (tau-part-name which)
    (tau-post "chrome" part (serialized part menu))))

;; The parts are described to the page when they changed, and all of them
;; when another place takes the bars: the page has one set of them, for the
;; view which has the keyboard (Texmacs/Window/tm_frame.cpp asks, with the
;; DRD of that view)
(define bars-owner 0)
(define described-parts (make-ahash-table))

(tm-define (tau-forget-parts)
  (:synopsis "Describe all the parts again, at the next change")
  (set! bars-owner 0))

;; The compact interface of the page (?ui=compact, which the page says with
;; the message "compact"): the strip of texmacs/menus/compact-menu.scm in
;; the place of the mode icon bar, no main icon bar, and in the place of
;; the focus bar the menu of the panel (the page shows it in its panel,
;; with the tools at the right, which the format dialogs open there)
(define tau-compact? #f)

(define (tau-compact)
  (when (not tau-compact?)
    (set! tau-compact? #t)
    (set! footer-doc-last #f)
    (set-compact-side-tools! #t)
    (tau-forget-parts)
    (update-menus)))

;; The style which the editor typesets with on the screen when the paper is
;; dark (screen_dark_paper, edit_typeset.cpp): the theme of dark documents
;; added at the end, unless the document has a theme of its own, or is a
;; presentation or a poster (their themes are other packages). The document
;; and what is printed keep the style of the document.
(define tau-dark-paper-themes
  '("dark-mode" "blackboard" "bluish" "boring-white" "dark-vador" "granite"
    "ice" "manila-paper" "metal" "pale-blue" "parchment" "pine" "programmer"
    "reddish" "ridged-paper" "rough-paper" "xperiment"))

(tm-define (tau-screen-style style)
  (:synopsis "The style @style with the dark theme on a dark screen")
  (with l (tree->stree style)
    (if (or (not (func? l 'tuple))
            (null? (cdr l))
            (not (list-and (map string? (cdr l))))
            (in? (cadr l) '("beamer" "poster"))
            (nnull? (list-intersection (cdr l) tau-dark-paper-themes)))
        style
        (stree->tree (append l '("dark-mode"))))))

(tm-define (tau-follow-icon-set)
  (:synopsis "The icons of the bars and the menus in the icon set chosen")
  ;; (the set in front of the path of the icons, the files of the icons
  ;; found again, all the parts described again)
  ;; (not before the glue of Tau is there, gui_open; the parts and the
  ;; dialogs which are open, the preferences, are described after the
  ;; change, and only when there is a view: update-menus needs one, and the
  ;; preferences are said at the start too)
  (when (defined? 'tau-apply-icon-set)
    (tau-apply-icon-set)
    (tau-forget-icon-files)
    (tau-forget-parts)
    (exec-delayed
      (lambda ()
        (when (not (url-none? (current-view-url)))
          (update-menus)
          (tau-dialogs-again))))))

(define (compact-part which menu)
  (cond ((not tau-compact?) menu)
        ((== which 0) "(horizontal)")
        ((== which 1) "(horizontal (link tau-compact-strip))")
        ;; (the panel of the properties: the sections and the Focus menu,
        ;; whose entries have names, in the place of the focus bar)
        ((== which 2) "(vertical (link tau-compact-panel))")
        (else menu)))

(tm-define (tau-describe-part which menu* place)
  (:synopsis "Describe the menu @menu (a string) for the part @which")
  (define menu (compact-part which menu*))
  (lazy-initialize-force)
  ;; (an error in the expansion is said and taken as what it gives, which
  ;; differs from what was described: the part is described again, as
  ;; well as it can be; as the calls from C++ do, s7_tm.cpp)
  (let* ((xmenu (#_catch #t
                  (lambda () (menu-expand (string->object menu)))
                  (lambda (type info)
                    (display* "Error: "
                              (#_catch #t (lambda () (apply format #f info))
                                (lambda _ (list type info)))
                              "\n")
                    (cons type info)))))
    (if (!= bars-owner place)
        (begin
          (set! bars-owner place)
          (set! described-parts (make-ahash-table)))
        (set! xmenu (and (not (equal? (ahash-ref described-parts which) xmenu))
                         xmenu)))
    (when xmenu
      (ahash-set! described-parts which xmenu)
      (tau-chrome which (string->object menu)))))

(tm-define (tau-popup menu view)
  (:synopsis "The context menu @menu (a name) of the view @view")
  ;; (a part as the others, which the page shows under the pointer)
  ;; (the compact interface has a menu of its own there, compact-menu.scm)
  (with name (if (string? menu) (string->symbol menu) menu)
    (tau-post "popup" (number->string view)
              (serialized "popup"
                          `(vertical (link ,(if (and tau-compact?
                                                     (== name 'texmacs-popup-menu))
                                                'tau-compact-popup
                                                name)))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The footer
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; The interactive status bar (docs/vue-interactive-footer.md): when the
;; footer is the environment at the cursor and not a message, and the
;; preference asks for it, its two menus (the properties of the text at the
;; cursor, the tags around it) are described as parts are, "footer-env" and
;; "footer-path", and the page (or the program which has the windows on the
;; desktop) shows them in the place of the texts. They are described again
;; when their expansions change, as the bars are, or when the tags are
;; others (footer-menu-key: the menu of a tag holds its tree, which the
;; expansion does not show).

(define footer-on? #f)
(define footer-last-env #f)
(define footer-last-path #f)
(define footer-last-key #f)

(define footer-env-menu '(horizontal (link texmacs-footer-environment)))
(define footer-path-menu '(horizontal (link texmacs-footer-path)))

(tm-define (tau-footer-menus)
  (:synopsis "Describe the menus of the footer again when they changed")
  ;; (the compact interface has the interactive footer, whatever the
  ;; preference)
  (if (not (and (or tau-compact? (== (get-preference "interactive footer") "on"))
                (footer-environment?)))
      (begin
        (when footer-on? (tau-post "footer-menus" "" '((on . #f))))
        (set! footer-on? #f))
      (let* ((xenv (menu-expand footer-env-menu))
             (xpath (menu-expand footer-path-menu))
             (key (footer-menu-key))
             (other? (not (== key footer-last-key))))
        (set! footer-last-key key)
        (when (or (not footer-on?) other? (not (== xenv footer-last-env)))
          (set! footer-last-env xenv)
          (tau-post "chrome" "footer-env"
                    (serialized "footer-env" footer-env-menu)))
        (when (or (not footer-on?) other? (not (== xpath footer-last-path)))
          (set! footer-last-path xpath)
          (tau-post "chrome" "footer-path"
                    (serialized "footer-path" footer-path-menu)))
        (when (not footer-on?) (tau-post "footer-menus" "" '((on . #t))))
        (set! footer-on? #t))))

(tm-define (tau-footer side text)
  (:synopsis "The text @text of the footer at the side @side")
  (tau-post "footer" side `((text . ,(cork->utf8 text))))
  ;; (the editor sends the left footer first, then the right one)
  (when (== side "right")
    (tau-footer-menus)
    (tau-footer-doc)))

;; The end of the footer of the compact interface: the words and the zoom
;; (compact-menu.scm, tau-compact-footer), described again when they change
(define footer-doc-menu '(horizontal (link tau-compact-footer)))
(define footer-doc-last #f)

(tm-define (tau-footer-doc)
  (:synopsis "Describe the end of the footer again when it changed")
  (when tau-compact?
    (with x (menu-expand footer-doc-menu)
      (when (!= x footer-doc-last)
        (set! footer-doc-last x)
        (tau-post "chrome" "footer-doc"
                  (serialized "footer-doc" footer-doc-menu))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The buffers and the places, for the tabs and the panes of the page
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; The page shows the views where it wants; what it needs to know is which
;; documents there are and which one each place of the core shows. This is
;; said whenever it changes, whatever changed it. The names of the buffers
;; are as the system has them (UTF-8): they come back as they went, to
;; name a buffer (tau-call "buffer").

(define (place-number w)
  ;; (the number of the place tmfs://place/N, or #f)
  (with s (url->string w)
    (and (string-starts? s "tmfs://place/")
         (string->number (substring s 13 (string-length s))))))

(define (place-of-number n)
  (string->url (string-append "tmfs://place/" (number->string n))))

(define (buffer-state b)
  (let* ((title (buffer-get-title b))
         (file (url->string (url-tail b)))
         ;; (a title which is the name of the file is in UTF-8 as the name)
         (named? (or (== title "") (== title file))))
    `((name . ,(url->string b))
      (title . ,(if named? file (cork->utf8 title)))
      (modified . ,(buffer-modified? b)))))

(define (place-state w)
  (let* ((n (place-number w))
         (v (and n (tau-view-number n))))
    (if (not v) '()
        (list `((window . ,n)
                (view . ,v)
                (buffer . ,(url->string (place-to-buffer w))))))))

(tm-define (tau-state)
  (:synopsis "The buffers and the places, as the page is told of them")
  ;; (and where the main and the mode icon bars are, which is of the page)
  `((bars . ,(cork->utf8 (get-preference "icon bars")))
    (buffers . ,(list->vector
                 (map buffer-state (list-filter (buffer-list) buffer-in-menu?))))
    (windows . ,(list->vector (append-map place-state (place-list))))))

(define last-state "")

(tm-define (tau-keyboard-to-view)
  (:synopsis "Ask the page to give the keyboard back to the view")
  ;; (keyboard-focus-on "canvas": a button of a dialog done, the canvas
  ;; takes the keyboard, as in the other ports)
  (tau-post "keyboard" "" '()))

(tm-define (tau-state-changed)
  (:synopsis "Tell the page the state of the buffers when it changed")
  (with st (tau-state)
    (with s (json-write st)
      (when (!= s last-state)
        (set! last-state s)
        (tau-post "buffers" "" st)))))

(tm-define (tau-turn-end)
  (:synopsis "What is said to the page at the end of a turn, as JSON")
  (catch #t tau-state-changed
    (lambda err (display* "tau: the state of the buffers: " err "\n")))
  (tau-outbox))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; What is copied, pasted and dropped
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; What is copied goes to the clipboard of the browser as text and as HTML
;; (the export of TeXmacs), and the HTML carries the snippet of TeXmacs in
;; an attribute (data-texmacs-snippet), so that a page of Tau which pastes
;; it, this one or another, gets the document as it was; other programs
;; read the HTML or the text. In the attribute, the characters which HTML
;; or its readers would change are written %XX.

(define (snippet-char-escape c)
  (with n (char->integer c)
    (if (or (< n 33) (> n 126) (in? c '(#\% #\" #\' #\< #\> #\&)))
        (string-append "%" (if (< n 16) "0" "") (number->string n 16))
        (string c))))

(define (snippet-escape s)
  (apply string-append (map snippet-char-escape (string->list s))))

(define (snippet-unescape s)
  (let loop ((i 0) (r '()))
    (cond ((>= i (string-length s)) (list->string (reverse r)))
          ((and (char=? (string-ref s i) #\%) (<= (+ i 3) (string-length s)))
           (with n (string->number (substring s (+ i 1) (+ i 3)) 16)
             (if n (loop (+ i 3) (cons (integer->char n) r))
                 (loop (+ i 1) (cons #\% r)))))
          (else (loop (+ i 1) (cons (string-ref s i) r))))))

(define snippet-attribute "data-texmacs-snippet=\"")

(define (selection-content t)
  ;; what is copied is (tuple format content mode language): its content
  (if (and (tree-is? t 'tuple) (>= (tree-arity t) 2)) (tree-ref t 1) t))

(define (selection-html t)
  ;; the HTML of the selection @t, with its snippet of TeXmacs
  (let* ((c (selection-content t))
         (tm (convert c "texmacs-tree" "texmacs-snippet"))
         (h (convert c "texmacs-tree" "html-snippet")))
    (string-append "<div " snippet-attribute (snippet-escape tm) "\">"
                   h "</div>")))

(define (html-snippet-of html)
  ;; the snippet of TeXmacs which the HTML @html carries, or #f
  (let ((i (string-search-forwards snippet-attribute 0 html)))
    (and (>= i 0)
         (let* ((b (+ i (string-length snippet-attribute)))
                (e (string-search-forwards "\"" b html)))
           (and (> e b) (snippet-unescape (substring html b e)))))))

(tm-define (tau-clipboard-post t text)
  (:synopsis "Give what is copied, the tree @t with its text @text, to the page")
  (with html (catch #t (lambda () (selection-html t))
               (lambda err (display* "tau: the HTML of a copy: " err "\n") ""))
    (tau-post "clipboard" "" `((text . ,text) (html . ,html)))))

(tm-define (tau-paste-convert text html)
  (:synopsis "The snippet of TeXmacs for @html, or else @text, of the page")
  ;; (as the other interfaces read the clipboard of the system: HTML when
  ;; there is some, else text; the HTML of a copy of Tau carries its
  ;; snippet of TeXmacs, which is taken as it is)
  (let ((own (and (!= html "") (html-snippet-of html))))
    (cond (own own)
          ((!= html "")
           (let* ((s (convert html "html-snippet" "texmacs-snippet"))
                  (t (convert s "texmacs-snippet" "texmacs-tree")))
             (convert (tau-default-with-simplify t) "texmacs-tree"
                      "texmacs-snippet")))
          (else (convert text "verbatim-snippet" "texmacs-snippet")))))

;; A name of a file or of a buffer from the other side: one with a control
;; character (a new line...) is none which TeXmacs can have, and making an
;; address of it ended the core
(define (plain-name? s)
  (and (string? s)
       (list-and (map (lambda (c)
                        (with n (char->integer c) (and (>= n 32) (!= n 127))))
                      (string->list s)))))

(tm-define (tau-drop-tree paths)
  (:synopsis "The images of the files @paths, dropped on a view, as a tree")
  ;; (the paths are of the system; in the document they are a text) (a PDF
  ;; or PostScript picture has its own size; a bitmap its pixels as
  ;; points, or the width of the paragraph when it is larger)
  (with images
      (append-map
       (lambda (p)
         (if (not (and (!= p "") (plain-name? p))) '()
             (let* ((u (system->url p))
                    (ext (locase-all (or (url-suffix u) "")))
                    (size (and (nin? ext '("pdf" "ps" "eps"))
                               (tau-picture-size p)))
                    (wh (cond ((not size) '("" ""))
                              ((or (<= (car size) 0) (<= (cadr size) 0)
                                   (> (car size) 400))
                               '("1par" ""))
                              (else
                               (list (string-append
                                      (number->string (inexact->exact (car size)))
                                      "pt")
                                     (string-append
                                      (number->string (inexact->exact (cadr size)))
                                      "pt"))))))
               (list `(image ,(utf8->cork (url->string u))
                             ,(car wh) ,(cadr wh) "" "")))))
       (string-tokenize-by-char paths #\newline))
    (if (null? images) #f (stree->tree `(concat ,@images)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The messages of the page which are not input
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; What the tabs and the panes ask, for a place (which the page calls a
;; window): to show a buffer there ("switch"), to close a buffer ("close"),
;; a new document there ("new"), to give the place up ("close-window"). The
;; buffer is named as in the state.
(define (tau-buffer what place name)
  (let ((win (place-of-number place)))
    (when (and (plain-name? name) (not (url-none? (place->view win))))
      (if (== what "close-window")
          (delayed (safely-kill-place win))
          (with buf (system->url name)
            (when (!= win (current-place))
              (switch-to-place win)
              (place-focus win))
            (cond ((== what "switch") (switch-to-buffer buf))
                  ((== what "close") (tau-close-buffer buf))
                  ((== what "new") (new-document))))))))

(define (tau-fullscreen-left)
  ;; the browser left the full screen (the user pressed Escape): TeXmacs
  ;; leaves its full screen mode too
  (cond ((full-screen-edit?) (toggle-full-screen-edit-mode))
        ((full-screen?) (toggle-full-screen-mode))))

(define (tau-footer-budget n)
  ;; the room of the tags in the footer, in characters, which the page
  ;; measured: the outer tags which do not fit are folded
  (when (>= n 1)
    (footer-set-budget n)
    (tau-footer-menus)))

(define (tau-chosen ticket path)
  ;; the file which the page was asked for (tau-files.scm), or a file which
  ;; was dropped on the page (ticket 0): it is in the file system now (no
  ;; file: the question of the ticket is answered with none). A path of
  ;; the system as it is: a name with an accent written as a text of
  ;; TeXmacs was the name of no file
  (tau-file-chosen ticket (system->url (if (plain-name? path) path ""))))

;; The messages, with the types of their arguments: what does not have
;; them is dropped (the arguments come from the other side, as data)
(define (tau-commands)
  ;; the entries of the menu bar as it was last described, for the command
  ;; search of the page (menu-serial.scm, tau-index-menu)
  (with menu (or (ahash-ref described-parts -1) '())
    (tau-post "commands" "" (tau-index-menu "commands" menu))))

(define tau-calls
  `(("invoke" ,tau-invoke ,integer?)
    ("commands" ,tau-commands)
    ("compact" ,tau-compact)
    ("answer" ,tau-answer ,integer? . any)
    ("close" ,tau-dialog-closed ,integer?)
    ("context" ,(lambda (view) (tau-popup "texmacs-popup-menu" view)) ,integer?)
    ("fullscreen-left" ,tau-fullscreen-left)
    ("footer-budget" ,tau-footer-budget ,integer?)
    ("chosen" ,tau-chosen ,integer? ,string?)
    ("buffer" ,tau-buffer ,string? ,integer? ,string?)))

(define (arguments-fit? types args)
  (cond ((== types 'any) #t)
        ((null? types) (null? args))
        ((null? args) #f)
        (else (and ((car types) (car args))
                   (arguments-fit? (cdr types) (cdr args))))))

(tm-define (tau-call name args)
  (:synopsis "The message @name of the page with the arguments @args")
  (with x (assoc name tau-calls)
    (cond ((not x)
           (display* "tau: a message the core does not know: " name "\n"))
          ((not (arguments-fit? (cddr x) args))
           (display* "tau: a wrong message: " name " " args "\n"))
          (else (apply (cadr x) args)))))
