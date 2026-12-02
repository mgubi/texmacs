
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; MODULE      : shell-stubs.scm
;; DESCRIPTION : what Vue asks of Scheme, which is in the core of Tau
;; COPYRIGHT   : (C) 2026  Massimiliano Gubinelli
;;
;; This software falls under the GNU general public license version 3 or later.
;; It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
;; in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; The desktop shell of Tau (src/Tau/tau_shell_main.cpp) has the kernel of
;; Scheme and not the editor, which is in the core. Vue calls a few
;; functions of the editor and of its interface by their names: here they
;; do what the shell needs of them. Loaded in the user module, after the
;; kernel (not a module: these are the names which Vue looks up).

(define (lazy-initialize-force) #t)
(define (menu-expand x) x)
(define (kbd-system-rewrite k) k)
(define (footer-environment?) #f)
(define (footer-set-budget n) #t)
(define (get-window-zoom-factor) 1.0)
(define (wheel-capture?) #t)
(define (set-message . l) #t)
(define (format-get-name x) x)
(define (format-get-suffixes* x) (list))
(define (safely-quit-TeXmacs) (quit))
(define (open-window) #t)
