;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; MODULE      : tau-json.scm
;; DESCRIPTION : values of Scheme written as JSON, for the page of Tau
;; COPYRIGHT   : (C) 2026  Massimiliano Gubinelli
;;
;; This software falls under the GNU general public license version 3 or later.
;; It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
;; in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; What the core of Tau says to the page is JSON (docs/tau-design.md, "The
;; protocol"), written here and only here. An object is an association
;; list with symbols as names, an array a vector; strings are written as
;; they are (a text of TeXmacs is made UTF-8 before, cork->utf8).

(texmacs-module (kernel gui tau-json))

(define (json-char c)
  (with n (char->integer c)
    (cond ((== c #\") "\\\"")
          ((== c #\\) "\\\\")
          ((== n 10) "\\n")
          ((== n 13) "\\r")
          ((== n 9) "\\t")
          ((< n 32) "")
          (else (string c)))))

(define-public (json-write-string s)
  "The string @s as JSON"
  (string-append "\"" (apply string-append (map json-char (string->list s)))
                 "\""))

(define-public (json-write-join l)
  "The strings @l separated by commas"
  (if (null? l) ""
      (apply string-append
             (cons (car l)
                   (append-map (lambda (x) (list "," x)) (cdr l))))))

;; (a number as JSON has it: Scheme also writes 1/2, +nan.0 or +inf.0,
;; which the readers of the page and of the shell do not take)
(define (json-number x)
  (cond ((and (exact? x) (integer? x)) (number->string x))
        ((and (real? x) (= x x) (< (abs x) 1e300))
         (number->string (exact->inexact x)))
        (else "0")))

(define (json-object? x)
  (and (list? x)
       (list-and (map (lambda (p) (and (pair? p) (symbol? (car p)))) x))))

(define-public (json-write x)
  "The value @x as JSON"
  (cond ((string? x) (json-write-string x))
        ((== x #t) "true")
        ((== x #f) "false")
        ((number? x) (json-number x))
        ((symbol? x) (json-write-string (symbol->string x)))
        ((vector? x)
         (string-append "[" (json-write-join (map json-write (vector->list x)))
                        "]"))
        ;; (an object is a list of pairs with a name: anything else which
        ;; got here, the list of trees which a test returned, is no value)
        ((json-object? x)
         (string-append
          "{"
          (json-write-join
           (map (lambda (p)
                  (string-append (json-write-string (symbol->string (car p)))
                                 ":" (json-write (cdr p))))
                x))
          "}"))
        (else "null")))
