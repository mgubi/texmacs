
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; MODULE      : tm-registry.scm
;; DESCRIPTION : the places, the views shown there and their history
;; COPYRIGHT   : (C) 2026  Massimiliano Gubinelli
;;
;; This software falls under the GNU general public license version 3 or later.
;; It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
;; in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; The registry of the buffers and of their views (Texmacs/Data) keeps the
;; objects, the buffers and the views with their editors, and finds them
;; from their names; what is kept about them, and the rules, are here
;; (docs/tau-design.md, stage K).
;;
;; A view is shown at a place, a number (Texmacs/tm_window.hpp): a pane of
;; the page (1, 2, 3...), or a field of a dialog (-1, -2...), which is not
;; in the list of the places. Scheme names a place tmfs://place/N.

(texmacs-module (kernel texmacs tm-registry))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The places
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define last-place 0)
(define last-embedded-place 0)
(define places '())                     ; the panes, in the order of creation
(define place-zooms (make-ahash-table)) ; of each place, panes and fields
(define place-properties (make-ahash-table))

(tm-define (place-number->url place)
  (:synopsis "The url of the place @place (as place_url, tm_window.hpp)")
  (if (== place 0) (url-none)
      (string->url (string-append "tmfs://place/" (number->string place)))))

(tm-define (place-url->number u)
  (:synopsis "The number of the place @u, or 0")
  (let ((s (url->string u)))
    (if (not (string-starts? s "tmfs://place/")) 0
        (let ((n (string->number (substring s 13 (string-length s)))))
          (if (and (integer? n) (place? n)) n 0)))))

(tm-define (place-new embedded? zoom)
  (:synopsis "A new place, a pane or a field of a dialog, at the zoom @zoom")
  (let ((place (if embedded?
                   (begin (set! last-embedded-place (- last-embedded-place 1))
                          last-embedded-place)
                   (begin (set! last-place (+ last-place 1))
                          last-place))))
    (when (not embedded?) (set! places (append places (list place))))
    (ahash-set! place-zooms place zoom)
    place))

(tm-define (place-delete place)
  (:synopsis "The place @place is no longer")
  (set! places (list-filter places (lambda (p) (!= p place))))
  (ahash-remove! place-zooms place)
  (ahash-remove! place-properties place))

(tm-define (place? place)
  (:synopsis "Whether the number @place is that of a place")
  (and (!= place 0) (ahash-ref place-zooms place) #t))

(tm-define (place-zoom place)
  (:synopsis "The zoom of the place @place")
  (or (ahash-ref place-zooms place) 1.0))

(tm-define (place-set-zoom place zoom)
  (:synopsis "Set the zoom of the place @place")
  (when (place? place) (ahash-set! place-zooms place zoom)))

(tm-define (place-numbers)
  (:synopsis "The numbers of the panes, in the order of their creation")
  places)

(tm-define (place-list)
  (:synopsis "The panes, as urls")
  (map place-number->url places))

(tm-define (places-number)
  (:synopsis "The number of the panes")
  (length places))

;; what is kept for the current place
(tm-define (place-set-property what val)
  (:synopsis "Set the property @what of the current place to @val")
  (let ((place (place-url->number (current-place))))
    (when (!= place 0)
      (with t (or (ahash-ref place-properties place) (make-ahash-table))
        (ahash-set! t what val)
        (ahash-set! place-properties place t)))))

(tm-define (place-get-property what)
  (:synopsis "The property @what of the current place")
  (let* ((place (place-url->number (current-place)))
         (t (and (!= place 0) (ahash-ref place-properties place))))
    (and t (ahash-ref t what))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The history of the views
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; the views which were shown, the last one first
(define view-history '())

(define (same-url? u v) (== (url->string u) (url->string v)))

(define (history-without u)
  (list-filter view-history (lambda (v) (not (same-url? v u)))))

(tm-define (view-history-add u)
  (:synopsis "The view @u is shown: it is the most recent")
  (set! view-history (cons u (history-without u))))

(tm-define (view-history-remove u)
  (:synopsis "The view @u is no longer")
  (set! view-history (history-without u)))

(tm-define (view-list)
  (:synopsis "The views which were shown, the most recent first")
  view-history)

(tm-define (view-recent* name same? other? active? passive?)
  (:synopsis "The most recent view, of the buffer @name or not, shown or not")
  ;; same?: of the buffer @name; other?: of another buffer; active?: shown
  ;; at a place; passive?: shown nowhere
  (let loop ((l view-history))
    (if (null? l) (url-none)
        (let* ((v (car l))
               (b (view->buffer v)))
          (if (or (url-none? b)
                  (and same? (not (same-url? b name)))
                  (and other? (same-url? b name))
                  (and active? (url-none? (view->place-url v)))
                  (and passive? (not (url-none? (view->place-url v)))))
              (loop (cdr l))
              v)))))
