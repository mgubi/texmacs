
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; MODULE      : shell-chrome.scm
;; DESCRIPTION : the bars, the footer and the dialogs of the shell of Tau
;; COPYRIGHT   : (C) 2026  Massimiliano Gubinelli
;;
;; This software falls under the GNU general public license version 3 or later.
;; It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
;; in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; The parts of the window which the core describes (the menu bar, the icon
;; bars, the tools at a side or below, the menus of the footer), the parts
;; which it sends again, the dialogs, the menu of a view, its tooltips and
;; the files which it asks for: made with shell-menus.scm and put in their
;; places by the primitives of src/Tau/tau_shell_glue.cpp.

(texmacs-module (tau-shell shell-chrome)
  (:use (tau-shell shell-menus)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The parts of the window
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; (the fourth icon bar has the tabs of the documents, shell-panes.scm: what
;; the core says of it is dropped)
(define frame-parts
  '("menu" "icons-0" "icons-1" "icons-2" "side-0" "side-1"
    "bottom-0" "bottom-1"))

;; the interactive footer: its menus are shown
(define footer-menus-on? #f)

(define-public (set-footer-menus on?)
  (set! footer-menus-on? on?)
  (shell-footer-menus on? #f #f))

;; the tools which have a field (the search): it took the keyboard when
;; the tool came, and the view has it back when the tool goes
(define had-input (make-ahash-table))

(define logo #f)
(define (tau-logo)
  (when (not logo)
    (set! logo (url-resolve (string->url
                             "$TEXMACS_PATH/misc/pixmaps/tau-logo.svg") "r")))
  (and (not (url-none? logo)) logo))

(define (with-logo w)
  ;; the logo of Tau at the left of the menus: a button for the page about
  ;; Tau and what changed (as "About Tau" in the Help menu)
  (with l (tau-logo)
    (if (not l) w
        (widget-hmenu
         (list (widget-menu-button
                (widget-xpm l)
                (scheme-command "(load-help-article \"about/tau/tau\")")
                "" "" 0)
               w)))))

(define (set-tool-focus part)
  ;; a tool with a field (the search) takes the keyboard when it comes,
  ;; and the view has it back when the tool goes. (By the field itself,
  ;; not by the first with its type: the search of another tool, laid out
  ;; before it, took the keyboard.)
  (let ((input (first-input-get)) (had? (ahash-ref had-input part)))
    (cond (input
           (ahash-set! had-input part #t)
           (and (not had?) input))
          (else
           (when had?
             (ahash-set! had-input part #f)
             (shell-focus-view))
           #f))))

(define-public (set-part part desc)
  "The part @part of the window, as the core describes it"
  (if (in? part '("footer-env" "footer-path"))
      ;; the interactive status bar: its two menus, which Vue lays out in
      ;; the place of the texts of the footer
      (with w (widget-hmenu (build-items (jlist desc 'items) 0
                                         (context #f #t #f)))
        (if (== part "footer-env")
            (shell-footer-menus footer-menus-on? w #f)
            (shell-footer-menus footer-menus-on? #f w)))
      (let* ((tool? (or (string-starts? part "side-")
                        (string-starts? part "bottom-")))
             (c (context tool? (not tool?) #f)))
        (first-input-reset)
        (let* ((w (pack (build-items (jlist desc 'items) 0 c) c))
               (focus (and tool? (set-tool-focus part))))
          (first-input-reset)
          (when (in? part frame-parts)
            (shell-frame-set part (if (== part "menu") (with-logo w) w)))
          (when focus (shell-focus-input focus))))))

(define-public (set-visible part on?)
  "Show or hide the part @part of the window"
  (when (in? part (cons "footer" frame-parts))
    (shell-frame-visible part on?)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The parts which are sent again
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-public (refresh-part m)
  "A refreshable, sent again: each of its slots gets contents of its own"
  ;; (A widget is in one place. The contents of a slot may have a slot of
  ;; the same number: they are given to the slot which is refreshed, never
  ;; to the new one, which held itself, and its layout had no end; the
  ;; slots are taken before any is filled.)
  (for (p (shell-slots (jnum m 'number)))
    (let ((slot (car p)) (c (cdr p)))
      (shell-slot-set! slot (pack (build-items (jlist m 'items) 0 c) c)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The dialogs
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define dialogs (make-ahash-table)) ; number of a dialog -> its window

(define-public (remove-dialog id)
  (and-with win (ahash-ref dialogs id)
    (ahash-remove! dialogs id)
    (shell-window-close win)))

(define-public (show-dialog m)
  "A dialog of the core, in a window of its own (shown again: with its new
contents)"
  (let ((id (jnum m 'id)) (c (context #t #f #f)))
    (remove-dialog id)
    (first-input-reset)
    (dialog-submit-set (if (jtruth m 'submit) (last-button (jlist m 'items)) 0))
    (with body (pack (build-items (jlist m 'items) 0 c) c)
      (dialog-submit-set 0)
      (first-input-reset)
      (ahash-set! dialogs id
                  (shell-window body (jtext m 'title)
                                (object->command
                                 (lambda args (shell-say* "close " id))))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The menu of a view, the tooltips, the files
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-public (show-context-menu m)
  (shell-popup (widget-vmenu (build-items (jlist m 'items) 0 menu-context))))

(define-public (show-tooltip m)
  (shell-tooltip (jtext m 'id) (jnum m 'view) (jsize m 'x) (jsize m 'y)
                 (jsize m 'width) (jsize m 'height)))

(define-public (choose-file m)
  ;; (the page has a panel on the files which it keeps; here the files are
  ;; those of the computer, which the dialog of the system shows)
  (with mode (jstr m 'mode)
    (when (!= mode "browse")
      (shell-choose-file (jnum m 'ticket) (== mode "save")
                         (jstr m 'dir) (jstr m 'name) (jtext m 'title)))))
