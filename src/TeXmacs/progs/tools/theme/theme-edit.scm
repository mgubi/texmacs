
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; MODULE      : theme-edit.scm
;; DESCRIPTION : basic themes
;; COPYRIGHT   : (C) 2020  Joris van der Hoeven
;;
;; This software falls under the GNU general public license version 3 or later.
;; It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
;; in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(texmacs-module (tools theme theme-edit)
  (:use (generic document-edit)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Style package rules for themes
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(tm-define (basic-themes)
  ;; "dark-mode" and "programmer" are only here: beamer and poster have
  ;; their own lists (fold-edit.scm, poster-edit.scm), which they keep
  (list "blackboard" "bluish" "boring-white" "dark-mode" "dark-vador"
        "granite" "ice" "manila-paper" "metal" "pale-blue" "parchment"
        "pine" "programmer" "reddish" "ridged-paper" "rough-paper"
        "xperiment"))

(tm-define (current-basic-theme)
  (with l (get-style-list)
    (or (list-find l (cut in? <> (basic-themes))) "plain")))

(tm-define (default-basic-theme?)
  (== (current-basic-theme) "plain"))

(tm-define (select-default-basic-theme)
  (:check-mark "v" default-basic-theme?)
  (with theme (current-basic-theme)
    (when (!= theme "plain")
      (toggle-style-package theme))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The Plain theme on a dark interface
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; A document in the Plain theme is shown in the Dark mode theme while the
;; interface is dark, unless the preference "plain theme follows dark
;; interface" is off. The theme is added by the editor to the style with
;; which it typesets for the screen (edit_typeset_rep::screen_style), not
;; to the document: it is not saved, printed or exported.

(tm-define (plain-theme-follows-dark?)
  (!= (get-preference "plain theme follows dark interface") "off"))

(tm-define (toggle-plain-theme-follows-dark)
  (:check-mark "v" plain-theme-follows-dark?)
  (set-preference "plain theme follows dark interface"
                  (if (plain-theme-follows-dark?) "off" "on")))

(tm-define (implicit-dark-theme? st)
  (:synopsis "Is the dark mode theme added for the screen to the style @st?")
  ;; @st: the style of a document, a tuple of names; its theme is Plain
  ;; (none of the basic themes), and it is not a slideshow or a poster,
  ;; whose themes are other ones
  (let* ((l (if (tree? st) (tree->stree st) st))
         (l* (if (and (pair? l) (== (car l) 'tuple)) (cdr l) l)))
    (and (list? l*) (nnull? l*) (list-and (map string? l*))
         (nin? (car l*) '("beamer" "poster"))
         (not (list-or (map (cut in? <> (basic-themes)) l*))))))

(tm-define (style-category p)
  (:require (and (not (or (in-beamer?) (in-poster?))) (in? p (basic-themes))))
  :basic-theme)

(tm-define (style-category-precedes? x y)
  (:require (and (== x "alt-colors") (== y :basic-theme)))
  #t)

(tm-define (style-category-precedes? x y)
  (:require (and (== x :basic-theme)
                 (in? y (list :theorem-decorations))))
  #t)
