
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; MODULE      : tm-names.scm
;; DESCRIPTION : the names and the titles of new buffers
;; COPYRIGHT   : (C) 2026  Massimiliano Gubinelli
;;
;; This software falls under the GNU general public license version 3 or later.
;; It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
;; in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; The registry of the buffers (Texmacs/Data/new_buffer.cpp) asks here
;; which name a new buffer gets and which title a buffer shows
;; (docs/tau-design.md, stage H4).

(texmacs-module (kernel texmacs tm-names))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The name of a new buffer
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (scratch-name i) (url-scratch "no_name_" ".tm" i))

(tm-define (new-buffer-name)
  (:synopsis "The name of a new buffer without a name")
  (let ((names (map url->string (buffer-list))))
    (let loop ((i 1))
      (with u (scratch-name i)
        (if (in? (url->string u) names) (loop (+ i 1)) u)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The title of a buffer
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (ascii? s)
  (let loop ((l (string->list s)))
    (or (null? l)
        (and (< (char->integer (car l)) 128) (loop (cdr l))))))

;; "No name [2]" for no_name_2.tm (in English, if the translation is not in
;; ASCII)
(define (no-name-title name)
  (let ((no-name (translate "No name")))
    (string-append (if (ascii? no-name) no-name "No name")
                   " [" (substring name 8 (- (string-length name) 3)) "]")))

(define (base-title u doc)
  (let* ((name (url->string (url-tail u)))
         (name (if (and (string-starts? name "no_name_")
                        (string-ends? name ".tm"))
                   (no-name-title name)
                   name))
         (name (if (in? name (list "" "."))
                   (url->string (url-tail (url-append u (url-parent))))
                   name))
         (name (if (in? name (list "" ".")) (url->string u) name)))
    (if (url-rooted-tmfs? u)
        (with t (tmfs-title (url->string u) doc) (if (string? t) t ""))
        name)))

(tm-define (buffer-propose-title old-title u doc)
  (:synopsis "The title of the buffer @u, of body @doc, which was @old-title")
  ;; a title which no other buffer has: the old one if it still fits, else
  ;; the first free one of "name", "name (2)", "name (3)"...
  (let ((name (base-title u doc))
        (titles (map buffer-get-title (buffer-list))))
    (let loop ((j 1))
      (with ret (if (> j 1)
                    (string-append name " (" (number->string j) ")")
                    name)
        (cond ((== ret old-title) ret)
              ((in? ret titles) (loop (+ j 1)))
              (else ret))))))
