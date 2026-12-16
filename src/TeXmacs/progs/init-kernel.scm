
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; MODULE      : init-kernel.scm
;; DESCRIPTION : Initialization of the TeXmacs kernel
;; COPYRIGHT   : (C) 1999  Joris van der Hoeven
;;
;; This software falls under the GNU general public license version 3 or later.
;; It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
;; in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Loaded by init-s7.scm or init-guile.scm, once the module system and the
;; kernel's compatibility module are loaded; common to both interpreters.
;; The initialization continues with init-texmacs.scm.

(define remote-client-list (list))
;; Tau on the desktop: the core is a program of the machine, started by the
;; one which has the windows (tau_shell, which sets TAU_DESKTOP). It has
;; the files of the computer and its programs, and something which shows
;; its interface, as a page does
(define (in-desktop?)
  (let ((s (getenv "TAU_DESKTOP")))
    (and (string? s) (not (string=? s "")))))

;; Tau in a page (and not under node, for the tests): the plugins which need
;; a program are Web Workers there (worker_link.cpp)
(define (in-browser?)
  (let ((s (getenv "TEXMACS_WEB_PLATFORM")))
    (and (string? s) (not (string=? s "")) (not (in-desktop?)))))

(define (tm-interactive-hook fun args) (tau-interactive fun args))

(inherit-modules (kernel boot abbrevs)
                 (kernel boot debug) (kernel boot srfi)
                 (kernel boot ahash-table) (kernel boot prologue))
(inherit-modules (kernel library base) (kernel library list)
                 (kernel library tree) (kernel library content)
                 (kernel library patch))
(inherit-modules (kernel regexp regexp-match) (kernel regexp regexp-select))
(inherit-modules (kernel logic logic-rules) (kernel logic logic-query)
                 (kernel logic logic-data))
(inherit-modules (kernel texmacs tm-define)
                 (kernel texmacs tm-program-languages)
                 (kernel texmacs tm-preferences) (kernel texmacs tm-modes)
                 (kernel texmacs tm-plugins) (kernel texmacs tm-secure)
                 (kernel texmacs tm-convert) (kernel texmacs tm-dialogue)
                 (kernel texmacs tm-language) (kernel texmacs tm-file-system)
                 (kernel texmacs tm-footer) (kernel texmacs tm-names)
                 (kernel texmacs tm-registry) (kernel texmacs tm-session)
                 (kernel texmacs tm-fields) (kernel texmacs tm-bibliography)
                 (kernel texmacs tm-states))
(inherit-modules (kernel gui gui-markup)
                 (kernel gui menu-define) (kernel gui menu-widget)
                 (kernel gui kbd-define) (kernel gui kbd-render)
                 (kernel gui speech-define)
                 (kernel gui kbd-handlers)
                 (kernel gui menu-test)
                 (kernel old-gui old-gui-widget)
                 (kernel old-gui old-gui-factory)
                 (kernel old-gui old-gui-form)
                 (kernel old-gui old-gui-test))
(lazy-define (kernel gui menu-convert) make-menu-widget**)
;; Tau: the interface as data, for the page
(lazy-define (kernel gui menu-serial)
             tau-serialize-part tau-serialize-part* tau-expand tau-invoke
  tau-answer tau-refresh tau-outbox tau-dialog-new tau-dialog-show
  tau-dialog-close tau-dialog-closed tau-dialogs-again tau-interactive)
;; Tau: what the core decides for the page (src/Tau calls it)
(lazy-define (kernel gui tau-turn)
             tau-get-visible tau-set-visible tau-fullscreen tau-part-name
  tau-chrome tau-describe-part tau-forget-parts tau-popup tau-footer tau-footer-menus tau-state tau-state-changed
  tau-turn-end tau-paste-convert tau-clipboard-post tau-drop-tree tau-call)
