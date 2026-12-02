
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; MODULE      : shell-messages.scm
;; DESCRIPTION : what the core of Tau says, in the desktop shell
;; COPYRIGHT   : (C) 2026  Massimiliano Gubinelli
;;
;; This software falls under the GNU general public license version 3 or later.
;; It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
;; in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; The messages of the core in JSON (docs/tau-design.md, "The protocol"),
;; which src/Tau/tau_shell_main.cpp gives to shell-message as data, are
;; what the page of Tau gets (misc/tau/web/tau.mjs does the same with
;; them). The views themselves (their pixels, their places) do not come
;; here: the C++ of the shell draws them.

(texmacs-module (tau-shell shell-messages)
  (:use (tau-shell shell-menus) (tau-shell shell-chrome)
        (tau-shell shell-panes)))

(define (handle kind part desc)
  (cond
   ((== kind "batch")
    ;; what Scheme said in a turn: each with its kind and its part
    (for (m (jlist desc 'msgs))
      (handle (jstr m 't) (jstr m 'part) m)))
   ((== kind "chrome") (set-part part desc))
   ((== kind "visible") (set-visible part (jtruth desc 'visible)))
   ((== kind "footer-menus") (set-footer-menus (jtruth desc 'on)))
   ((== kind "footer")
    (shell-footer (if (== part "left") "left" "right") (jtext desc 'text)))
   ((== kind "buffers") (set-buffers desc))
   ((== kind "dialog") (show-dialog desc))
   ((== kind "close") (remove-dialog (jnum desc 'id)))
   ((== kind "refresh") (refresh-part desc))
   ((== kind "popup") (show-context-menu desc))
   ((== kind "tooltip") (show-tooltip desc))
   ((== kind "preference")
    ;; a preference which Vue reads (the place of the icon bars, the
    ;; theme, the icons): they are the core's, which says them (as TeXmacs
    ;; keeps them, not texts for the screen: no encoding)
    (shell-preference (jstr desc 'name) (jstr desc 'value)))
   ((== kind "clipboard") (shell-clipboard-set (jstr desc 'text)))
   ((== kind "paste-request")
    (with view (current-view-number)
      (when (!= view 0)
        (shell-say* "paste " view " " (shell-escape (shell-clipboard-text))))))
   ((== kind "files") (choose-file desc))
   ((== kind "fullscreen") (shell-fullscreen (jtruth desc 'on)))
   ;; Print and Preview write a PDF: the program of the system shows it
   ((== kind "open-pdf") (shell-open-file (jstr desc 'path)))
   ;; (contents which come here came after the shell had stopped waiting)
   ((== kind "contents")
    (with n (string->number part)
      (when (integer? n) (contents-came n desc))))))

(tm-define (shell-message kind part desc)
  ;; (an error is said, and the shell goes on with the next message)
  (catch #t
    (lambda () (handle kind part desc))
    (lambda err
      (display* "tau_shell] the message " kind " " part " failed: "
                err "\n"))))
