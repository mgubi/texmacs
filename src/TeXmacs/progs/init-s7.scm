
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; MODULE      : init-s7.scm
;; DESCRIPTION : s7-specific start of the initialization
;; COPYRIGHT   : (C) 1999-2020  Joris van der Hoeven & Massimiliano Gubinelli
;;
;; This software falls under the GNU general public license version 3 or later.
;; It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
;; in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; The initialization file of TeXmacs on s7 (scheme_init_file in s7_tm.cpp).
;; It sets up s7, loads the module system and the kernel's compatibility
;; module, then the common init-kernel.scm (all in init-s7-kernel.scm) and
;; init-texmacs.scm.

;; (in the environment where this file is loaded, which the kernel takes as
;; the current module: s7 loads into the rootlet by default)
(load (url-concretize "$TEXMACS_PATH/progs/init-s7-kernel.scm") (curlet))
(load (url-concretize "$TEXMACS_PATH/progs/init-texmacs.scm"))
