;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; MODULE      : base-test.scm
;; DESCRIPTION : tests of the base library and of hash tables
;; COPYRIGHT   : (C) 2026  Massimiliano Gubinelli
;;
;; This software falls under the GNU general public license version 3 or later.
;; It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
;; in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; The routines of kernel/library/base.scm (booleans, numbers, strings,
;; symbols, functions, objects, urls) and the adaptive hash tables of
;; kernel/boot/ahash-table.scm. The routines on buffers, windows, views and
;; positions need an open editor and are left to other suites.
;;
;; Strings are byte strings: a character above 127 is written as an escape
;; such as "\xe9" and counts as one character.

(texmacs-module (check base-test)
  (:use (check check-lib)))

(define e-acute (integer->char 233))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Booleans and numbers
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; xor is true when an odd number of its arguments are true values
(define (test-booleans)
  (check-group "booleans")
  (check= (xor) #f)
  (check= (xor #t) #t)
  (check= (xor #f) #f)
  (check= (xor #t #t) #f)
  (check= (xor #t #f) #t)
  (check= (xor #f #f) #f)
  (check= (xor #t #t #t) #t)
  (check= (xor #f 1) #t)
  (check= (xor 'a "b") #f))

;; string-number? asks the C++ side whether a string reads as a double
(define (test-numbers)
  (check-group "numbers")
  (check= (float->string 2.5) "2.5")
  (check= (float->string 3) "3")
  (check= (float->string -0.5) "-0.5")
  (check= (string->float "3") 3.0)
  (check= (string->float "2.5") 2.5)
  (check= (string->float "-1/2") -0.5)
  (check-true (inexact? (string->float "7")))
  (check-error (string->float "abc") #t)
  (check= (string-number? "12") #t)
  (check= (string-number? "-1.5") #t)
  (check= (string-number? "1e3") #t)
  (check= (string-number? "abc") #f)
  (check= (string-number? "") #f)
  (check= (string-number? " 1") #f)
  (check= (string-number? "1a") #f)
  (check= (string-number? 12) #f)
  (check= (string-number? 'a) #f))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Characters
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; tm-char-whitespace? only knows the four ASCII spaces: the byte A0 is a
;; character of the Cork encoding, not a non-breaking space
(define (test-characters)
  (check-group "characters")
  (check= (char->string #\a) "a")
  (check= (char->string #\space) " ")
  (check= (char->string e-acute) "\xe9")
  (check= (tm-char-whitespace? #\space) #t)
  (check= (tm-char-whitespace? (integer->char 9)) #t)
  (check= (tm-char-whitespace? #\newline) #t)
  (check= (tm-char-whitespace? #\return) #t)
  (check= (tm-char-whitespace? #\a) #f)
  (check= (tm-char-whitespace? (integer->char 160)) #f)
  (check= (tm-char-whitespace? (integer->char 0)) #f)
  (check= (char-in-string? #\a "abc") #t)
  (check= (char-in-string? #\c "abc") #t)
  (check= (char-in-string? #\d "abc") #f)
  (check= (char-in-string? #\a "") #f)
  (check= (char-in-string? e-acute "caf\xe9") #t))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Prefixes, suffixes and substrings
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (test-affixes)
  (check-group "prefixes and suffixes")
  (check= (string-starts? "abc" "ab") #t)
  (check= (string-starts? "abc" "abc") #t)
  (check= (string-starts? "abc" "") #t)
  (check= (string-starts? "" "") #t)
  (check= (string-starts? "ab" "abc") #f)
  (check= (string-starts? "abc" "b") #f)
  (check= (string-starts? "" "a") #f)
  (check= (string-starts? "\xe9t\xe9" "\xe9") #t)
  (check= (string-ends? "abc" "bc") #t)
  (check= (string-ends? "abc" "abc") #t)
  (check= (string-ends? "abc" "") #t)
  (check= (string-ends? "bc" "abc") #f)
  (check= (string-ends? "abc" "b") #f)
  (check= (string-ends? "" "a") #f)
  (check= (string-ends? "caf\xe9" "f\xe9") #t)
  (check= (string-contains? "abcd" "bc") #t)
  (check= (string-contains? "abcd" "abcd") #t)
  (check= (string-contains? "abc" "") #t)
  (check= (string-contains? "" "") #t)
  (check= (string-contains? "" "a") #f)
  (check= (string-contains? "abc" "ac") #f)
  (check= (string-contains? "abc" "abcd") #f)
  (check= (string-contains? "a\xe9z" "\xe9") #t))

;; string-take and friends count characters; out of range is an error
(define (test-substrings)
  (check-group "substrings")
  (check= (string-tail "abc" 1) "bc")
  (check= (string-tail "abc" 0) "abc")
  (check= (string-tail "abc" 3) "")
  (check-error (string-tail "abc" 4) #t)
  (check= (string-drop "abc" 2) "c")
  (check= (string-drop-right "abc" 1) "ab")
  (check= (string-drop-right "abc" 3) "")
  (check= (string-drop-right "abc" 0) "abc")
  (check-error (string-drop-right "abc" 4) #t)
  (check= (string-take "abc" 2) "ab")
  (check= (string-take "abc" 0) "")
  (check= (string-take "abc" 3) "abc")
  (check-error (string-take "abc" 4) #t)
  (check= (string-take-right "abc" 2) "bc")
  (check= (string-take-right "abc" 0) "")
  (check= (string-take-right "abc" 3) "abc")
  (check-error (string-take-right "abc" 4) #t)
  (check= (string-take "\xe9t\xe9" 1) "\xe9")
  (check= (string-tail "\xe9t\xe9" 2) "\xe9")
  (check= (force-string "abc") "abc")
  (check= (force-string "") "")
  (check= (force-string 'abc) "")
  (check= (force-string #f) "")
  (check= (force-string '("a")) ""))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Trimming and iteration
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; the trims remove the whitespace of tm-char-whitespace?, and keep the
;; whitespace inside the string
(define (test-trimming)
  (check-group "trimming")
  (check= (tm-string-trim "  ab c ") "ab c ")
  (check= (tm-string-trim "\t\n\rab") "ab")
  (check= (tm-string-trim "ab") "ab")
  (check= (tm-string-trim "") "")
  (check= (tm-string-trim "   ") "")
  (check= (tm-string-trim-right "  ab c ") "  ab c")
  (check= (tm-string-trim-right "ab\n\r\t ") "ab")
  (check= (tm-string-trim-right "") "")
  (check= (tm-string-trim-right "   ") "")
  (check= (tm-string-trim-both "\t a b \n") "a b")
  (check= (tm-string-trim-both "ab") "ab")
  (check= (tm-string-trim-both "") "")
  (check= (tm-string-trim-both " \n ") "")
  (check= (tm-string-trim-both " \xa0 ") "\xa0")
  (check= (list-drop-right-while '(1 2 3 4) even?) '(1 2 3))
  (check= (list-drop-right-while '(1 2 4 6) even?) '(1))
  (check= (list-drop-right-while '(2 4) even?) '())
  (check= (list-drop-right-while '() even?) '())
  (check= (list-drop-right-while '(1 3) even?) '(1 3)))

(define (test-string-iteration)
  (check-group "string iteration")
  (check= (reverse-list->string '(#\a #\b #\c)) "cba")
  (check= (reverse-list->string '()) "")
  (check= (string-concatenate '("ab" "" "c")) "abc")
  (check= (string-concatenate '()) "")
  (check= (string-join '("a" "b" "c")) "a b c")
  (check= (string-join '("a" "b") "-") "a-b")
  (check= (string-join '("a" "b") "") "ab")
  (check= (string-join '("a") ", ") "a")
  (check= (string-join '()) "")
  (check= (string-join '("" "") ",") ",")
  (check= (string-map char-upcase "abc") "ABC")
  (check= (string-map char-upcase "") "")
  (check= (string-map (lambda (c) (if (== c #\a) e-acute c)) "aza")
          "\xe9z\xe9")
  (check= (string-fold cons '() "abc") '(#\c #\b #\a))
  (check= (string-fold cons '() "") '())
  (check= (string-fold-right cons '() "abc") '(#\a #\b #\c))
  (check= (string-fold-right cons '() "") '())
  (check= (string-fold (lambda (c n) (+ n 1)) 0 "a\xe9z") 3))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Splitting and joining
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; a separator at an end or a repeated separator gives empty pieces, so that
;; string-recompose undoes string-tokenize-by-char and string-decompose
(define (test-splitting)
  (check-group "splitting")
  (check= (string-split-lines "a\nb") '("a" "b"))
  (check= (string-split-lines "a\nb\n") '("a" "b" ""))
  (check= (string-split-lines "\na") '("" "a"))
  (check= (string-split-lines "a\n\nb") '("a" "" "b"))
  (check= (string-split-lines "") '(""))
  (check= (string-split-lines "abc") '("abc"))
  (check= (string-tokenize-by-char "a,b,c" #\,) '("a" "b" "c"))
  (check= (string-tokenize-by-char "abc" #\,) '("abc"))
  (check= (string-tokenize-by-char "" #\,) '(""))
  (check= (string-tokenize-by-char "," #\,) '("" ""))
  (check= (string-tokenize-by-char ",a,,b," #\,) '("" "a" "" "b" ""))
  (check= (string-tokenize-by-char "a\xe9z\xe9" e-acute) '("a" "z" ""))
  (check= (string-tokenize-by-char-n "a:b:c:d" #\: 2) '("a" "b" "c:d"))
  (check= (string-tokenize-by-char-n "a:b:c:d" #\: 1) '("a" "b:c:d"))
  (check= (string-tokenize-by-char-n "a:b" #\: 0) '("a:b"))
  (check= (string-tokenize-by-char-n "a:b" #\: 5) '("a" "b"))
  (check= (string-tokenize-by-char-n "" #\: 1) '(""))
  (check= (string-tokenize-by-char-n "::" #\: 1) '("" ":"))
  (check= (string-decompose "a--b--c" "--") '("a" "b" "c"))
  (check= (string-decompose "a--b----c" "--") '("a" "b" "" "c"))
  (check= (string-decompose "--a--" "--") '("" "a" ""))
  (check= (string-decompose "abc" "--") '("abc"))
  (check= (string-decompose "" "-") '(""))
  (check= (string-decompose "a-b" "-") '("a" "b"))
  (check= (string-decompose "x\xe9\xe9y" "\xe9\xe9") '("x" "y"))
  ;; a long string: the pieces are found in linear time, without a recursion
  ;; as deep as their number (with copies of the rest of the string at each
  ;; piece, 20000 lines took about 400 MB with S7)
  (with s (apply string-append (make-list 20000 "ab\n"))
    (check= (length (string-decompose s "\n")) 20001)
    (check= (length (string-tokenize-by-char s #\newline)) 20001)
    (check= (car (string-decompose s "b\na")) "a"))
  (check= (string-tokenize-comma "a, b ,c") '("a" "b" "c"))
  (check= (string-tokenize-comma " a ") '("a"))
  (check= (string-tokenize-comma "") '(""))
  (check= (string-tokenize-comma "a,,b") '("a" "" "b")))

(define (test-joining)
  (check-group "joining")
  (check= (string-recompose '("a" "b" "c") ",") "a,b,c")
  (check= (string-recompose '("a" "b") #\/) "a/b")
  (check= (string-recompose '("a") ",") "a")
  (check= (string-recompose '() ",") "")
  (check= (string-recompose '("" "") ",") ",")
  (check= (string-recompose '("a" "b") "") "ab")
  (check= (string-recompose (string-tokenize-by-char ",a,,b," #\,) ",")
          ",a,,b,")
  (check= (string-recompose (string-decompose "--a----b" "--") "--")
          "--a----b")
  (check= (string-recompose-comma '("a" "b" "c")) "a, b, c")
  (check= (string-recompose-comma '("a")) "a")
  (check= (string-recompose-comma '()) "")
  ;; linear: the lines of a long source file (quadratic, this took minutes
  ;; and gigabytes)
  (with l (make-list 100000 (make-string 40 #\a))
    (check= (string-length (string-recompose l "\n")) 4099999))
  (check= (raw-quote "x") "\"x\"")
  (check= (raw-quote "") "\"\"")
  (check= (raw-quote "a\"b") "\"a\"b\""))

;; a component without "=" has the value "true"; only the first "=" cuts
(define (test-alists)
  (check-group "string alists")
  (check= (string->alist "a=1/b=2") '(("a" . "1") ("b" . "2")))
  (check= (string->alist "a=1/b/c=x=y")
          '(("a" . "1") ("b" . "true") ("c" . "x=y")))
  (check= (string->alist "a=") '(("a" . "")))
  (check= (string->alist "=v") '(("" . "v")))
  (check= (string->alist "") '(("" . "true")))
  (check= (alist->string '(("a" . "1") ("b" . "2"))) "a=1/b=2")
  (check= (alist->string '(("a" . "1"))) "a=1")
  (check= (alist->string '()) "")
  (check= (string->alist (alist->string '(("x" . "1") ("y" . "z"))))
          '(("x" . "1") ("y" . "z"))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Symbols, functions and objects
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (test-symbols)
  (check-group "symbols")
  (check= (symbol<=? 'a 'b) #t)
  (check= (symbol<=? 'a 'a) #t)
  (check= (symbol<=? 'b 'a) #f)
  (check= (symbol<=? 'a 'ab) #t)
  (check= (symbol-starts? 'tm-define 'tm-) #t)
  (check= (symbol-starts? 'tm 'tm-) #f)
  (check= (symbol-ends? 'list->string '->string) #t)
  (check= (symbol-ends? 'string 'list) #f)
  (check= (symbol-drop 'abc 1) 'bc)
  (check= (symbol-drop 'abc 0) 'abc)
  (check= (symbol-drop-right 'abc 1) 'ab)
  ;; s7 has no empty symbol (see docs/s7/04-progs-changes.md)
  (when (not (s7-scheme?))
    (check= (symbol-drop-right 'abc 3) (string->symbol "")))
  (check-error (symbol-drop 'abc 4) #t))

(define (test-functions)
  (check-group "functions")
  (check= ((compose car cdr) '(1 2 3)) 2)
  (check= ((compose (lambda (x) (* 2 x)) +) 1 2 3) 12)
  (check= ((compose string->symbol symbol->string) 'a) 'a)
  (check= ((non even?) 3) #t)
  (check= ((non even?) 2) #f)
  (check= ((non <) 1 2) #f)
  (check= ((non <) 2 1) #t)
  (check= ((non (lambda () #f))) #t))

;; Guile's curried define, which the TeXmacs code uses (the vendored s7 is
;; patched for it)
(define ((base-test-adder a) b) (+ a b))
(define (((base-test-adder3 a) b) . l) (apply + a b l))

(define (base-test-curried-twice k l)
  (define ((scale k) x) (* k x))
  (define (walk l) (if (null? l) '() (cons ((scale k) (car l)) (walk (cdr l)))))
  (walk (cdr l)))

(define (test-curried-define)
  (check-group "curried define")
  (check= ((base-test-adder 1) 2) 3)
  (check= (map (base-test-adder 10) '(1 2)) '(11 12))
  (check= (((base-test-adder3 1) 2) 3 4) 10)
  (check= (((base-test-adder3 1) 2)) 3)
  (check= (let () (define ((mul a) b) (* a b)) ((mul 6) 7)) 42)
  (check= (base-test-curried-twice 2 '(0 1 2)) '(2 4))
  (check= (base-test-curried-twice 3 '(0 1 2)) '(3 6)))

;; A procedure defined inside another under the name of a macro (collect
;; of boot-9 in Guile, with of TeXmacs) is that procedure in all the body
;; of the other, not the macro (sections-of-changes in git-project.scm)
(define (base-test-local-collect l)
  (define (collect x y) (list 'local x y))
  (collect (car l) (length l)))

(define (base-test-local-with x)
  (define (with a b) (+ a b))
  (let ((y (with x 1)))
    (with y 10)))

;; Two named lets, one inside the other, both called in tail position only:
;; the inner one (each) calls the outer one (loop) when it is done
(define (base-test-nested-loops n)
  (let ((rounds 0) (sum 0))
    (let loop ()
      (set! rounds (+ rounds 1))
      (let each ((i 0))
        (if (< i n)
            (begin (set! sum (+ sum (each-value i))) (each (+ i 1)))
            (if (< rounds 3) (loop) (list rounds sum)))))))

(define (each-value i) (* i i))

;; The same, with each called from within an argument (+ 0 ...), so that it
;; is a procedure, not a loop, whose body calls the named let around it: the
;; parser of tree-sitter (ts-parse.scm) applied a value of each as a
;; procedure under guile_cpp
(define (base-test-nested-loops* n)
  (let ((rounds 0))
    (let loop ()
      (set! rounds (+ rounds 1))
      (let* ((v (make-vector n 1)) (k (vector-length v)) (last #f))
        (let each ((i 0))
          (if (< i k)
              (let ((r (vector-ref v i)))
                (set! last r)
                (+ 0 (each (+ i 1))))
              (cond ((and last (< rounds 4)) (loop))
                    (else rounds))))))))

(define (test-local-definitions)
  (check-group "local definitions and loops")
  (check= (base-test-local-collect '(a b c)) '(local a 3))
  (check= (base-test-local-with 4) 15)
  (check= (base-test-nested-loops 3) '(3 15))
  (check= (base-test-nested-loops* 2) 4))

;; object->string* writes the kinds of data it knows and #f for others
(define (test-objects)
  (check-group "objects")
  (check= (string->object "(a 1 \"b\")") '(a 1 "b"))
  (check= (string->object "42") 42)
  (check= (string->object "sym") 'sym)
  (check-true (eof-object? (string->object "")))
  (check= (object->string* '()) "()")
  (check= (object->string* '(a 1)) "(a 1)")
  (check= (object->string* 12) "12")
  (check= (object->string* "s") "\"s\"")
  (check= (object->string* 'a) "a")
  (check= (object->string* (string->tree "x")) "\"x\"")
  (check= (object->string* (stree->tree '(concat "a" (b)))) "(concat \"a\" (b))")
  (check= (object->string* #t) "#f")
  (check= (object->string* #\a) "#f")
  (check= (string->object (object->string* '(f "x" 2))) '(f "x" 2))
  (check= (func? '(a b) 'a) #t)
  (check= (func? '(a) 'a) #t)
  (check= (func? '(a b) 'b) #f)
  (check= (func? '() 'a) #f)
  (check= (func? 'a 'a) #f)
  (check= (func? '(a b) 'a 1) #t)
  (check= (func? '(a b) 'a 2) #f)
  (check= (func? '(a) 'a 0) #t)
  (check-error (func? '(a b) 'a 1 2) #t)
  (check= (tuple? '()) #t)
  (check= (tuple? '(1 2)) #t)
  (check= (tuple? 3) #f)
  (check= (tuple? '(1 . 2)) #f)
  (check= (tuple? '(a b) 'a) #t)
  (check= (tuple? '(a b) 'a 2) #f)
  (check= (tuple? '() 'a) #f))

;; object-address, a primitive of Guile 1.8 which guile_cpp lacked: GOOPS
;; prints its instances and classes with it, boot-9 its modules, srfi-35
;; its condition types, and they failed with "Unbound variable:
;; object-address". (GOOPS itself is not loaded here: it would change the
;; primitives of the process for the suites which follow.)
(define (test-object-addresses)
  (check-group "object addresses")
  (when (== (scheme-dialect) "guile-c")
    (let ((p (list 1 2)) (q (list 1 2)))
      (check-true (integer? (object-address p)))
      (check= (object-address p) (object-address p))
      (check-false (= (object-address p) (object-address q))))
    (with s (call-with-output-string
              (lambda (port) (display (current-module) port)))
      (check-true (string-starts? s "#<"))
      ;; boot-9's %print-module ends with the address in hex
      (check-true (string-ends?
                   s (string-append
                      " " (number->string (object-address (current-module)) 16)
                      ">"))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Urls and output
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; url->list and list->url convert between a url-or and the list of its
;; alternatives; the buffer predicates only look at the name of a url
(define (test-urls)
  (check-group "urls")
  (let ((a (string->url "a"))
        (b (string->url "b"))
        (c (string->url "c")))
    (check= (url->list (url-none)) '())
    (check= (map url->string (url->list a)) '("a"))
    (check= (map url->string (url->list (url-or a (url-or b c))))
            '("a" "b" "c"))
    (check= (url-none? (list->url '())) #t)
    (check= (url->string (list->url (list a))) "a")
    (check= (map url->string (url->list (list->url (list a b c))))
            '("a" "b" "c")))
  (check= (url-wrap (string->url "a")) #f)
  (check= (check-unix (url->string (url-autosave (string->url (check-unix-abs "tmp/a.tm"))
                                                 "~")))
          (check-abs "tmp/a.tm~"))
  (check= (url-autosave (string->url "http://www.texmacs.org/a.tm") "~") #f)
  (check= (url-autosave (string->url "tmfs://help/a") "~") #f)
  (check= (first-in-path) "")
  ;; (no program is in the path in WebAssembly, where none can run)
  (check= (first-in-path "no-such-program-for-base-test" "sh")
          (if (url-exists-in-path? "sh") "sh" ""))
  (check= (first-in-path "no-such-program-for-base-test") "")
  (check= (buffer-in-recent-menu? (string->url "/tmp/a.tm")) #t)
  (check= (buffer-in-recent-menu? (string->url "tmfs://part/a")) #t)
  (check= (buffer-in-recent-menu? (string->url "tmfs://help/a")) #f)
  (check= (buffer-in-menu? (string->url "tmfs://help/a")) #t)
  (check= (buffer-in-menu? (string->url "tmfs://apidoc/a")) #t)
  (check= (buffer-in-menu? (string->url "tmfs://remote-file/a")) #t)
  (check= (buffer-in-menu? (string->url "tmfs://grep/a")) #f)
  (check= (buffer-exists? "/no/such/buffer/for-base-test.tm") #f)
  ;; the properties of symbols, which S7 has not (prologue.scm): the
  ;; documentation of the Scheme functions reads them
  (set-symbol-property! 'base-test-symbol 'base-test-prop 42)
  (check= (symbol-property 'base-test-symbol 'base-test-prop) 42)
  (check= (symbol-property 'base-test-symbol 'base-test-other) #f)
  ;; the directory of the check suites lists this very file
  (check-true
   (in? "base-test.scm"
        (map (lambda (u) (url->string (url-tail u)))
             (url-read-directory
              (url-append (system->url "$TEXMACS_PATH") "progs/check")
              "*.scm")))))

(define (test-output)
  (check-group "output")
  (check= (tm-with-output-to-string (lambda () (display "hi"))) "hi")
  (check= (tm-with-output-to-string (lambda () #t)) "")
  (check= (tm-with-output-to-string (lambda () (write "a") (display 1)))
          "\"a\"1"))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Hash tables
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; ahash-table->list has no order, so the lists are sorted before comparing
(define (sorted-alist t)
  (sort (ahash-table->list t)
        (lambda (x y) (string<=? (object->string (car x))
                                 (object->string (car y))))))

(define (make-abc)
  (list->ahash-table '((a . 1) (b . 2) (c . 3))))

;; keys are compared with equal?, so strings and lists are good keys; a key
;; bound to #f is present, although ahash-ref cannot tell it from a missing one
(define (test-hash-basics)
  (check-group "hash tables")
  (let ((h (make-ahash-table)))
    (check= (ahash-size h) 0)
    (check= (ahash-table->list h) '())
    (check= (ahash-ref h 'a) #f)
    (check= (ahash-get-handle h 'a) #f)
    (ahash-set! h 'a 1)
    (check= (ahash-ref h 'a) 1)
    (check= (ahash-get-handle h 'a) '(a . 1))
    (check= (ahash-size h) 1)
    (ahash-set! h 'a 2)
    (check= (ahash-ref h 'a) 2)
    (check= (ahash-size h) 1)
    (ahash-set! h "k" 'string)
    (ahash-set! h (list 1 2) 'list)
    (ahash-set! h 3 'number)
    (check= (ahash-ref h (string-append "k" "")) 'string)
    (check= (ahash-ref h (list 1 2)) 'list)
    (check= (ahash-ref h 3) 'number)
    (check= (ahash-ref h "\xe9") #f)
    (ahash-set! h "\xe9" 'accent)
    (check= (ahash-ref h "\xe9") 'accent)
    (check= (ahash-size h) 5)
    (ahash-set! h 'f #f)
    (check= (ahash-ref h 'f) #f)
    ;; storing #f in an s7 hash table removes the key, or does not add it
    ;; (see docs/s7/03-compat-layer.md)
    (if (s7-scheme?)
        (begin
          (check= (ahash-get-handle h 'f) #f)
          (check= (ahash-size h) 5))
        (begin
          (check= (ahash-get-handle h 'f) '(f . #f))
          (check= (ahash-size h) 6))))
  (let ((h (make-abc)))
    (check-true (ahash-remove! h 'b))
    (check= (ahash-ref h 'b) #f)
    (check= (ahash-size h) 2)
    (check-false (ahash-remove! h 'b))
    (check-false (ahash-remove! h 'zz))
    (check= (ahash-size h) 2)
    (ahash-remove! h 'a)
    (ahash-remove! h 'c)
    (check= (ahash-size h) 0)
    (check= (ahash-table->list h) '())
    (check-false (ahash-remove! h 'a)))
  ;; many keys, to go through the growing of the table
  (let ((h (make-ahash-table)))
    (for-each (lambda (i) (ahash-set! h i (* i i))) (iota 200))
    (check= (ahash-size h) 200)
    (check= (ahash-ref h 199) (* 199 199))
    (for-each (lambda (i) (ahash-remove! h i)) (iota 190))
    (check= (ahash-size h) 10)
    (check= (ahash-ref h 195) (* 195 195))
    (check= (ahash-ref h 5) #f)))

(define (test-hash-lists)
  (check-group "hash tables and lists")
  (check= (sorted-alist (make-abc)) '((a . 1) (b . 2) (c . 3)))
  (check= (ahash-size (list->ahash-table '())) 0)
  (check= (ahash-table->list (list->ahash-table '((a . 1) (a . 2))))
          '((a . 2)))
  (check= (ahash-fold (lambda (k v s) (+ v s)) 0 (make-abc)) 6)
  (check= (ahash-fold (lambda (k v s) (+ v s)) 0 (make-ahash-table)) 0)
  (check= (sort (ahash-fold (lambda (k v s) (cons k s)) '() (make-abc))
                symbol<=?)
          '(a b c))
  (check= (sorted-alist (list->frequencies '(a b a c a b)))
          '((a . 3) (b . 2) (c . 1)))
  (check= (ahash-size (list->frequencies '())) 0)
  (check= (ahash-ref (list->frequencies '("x" "x")) "x") 2)
  (check= (ahash-ref* (make-abc) 'a 0) 1)
  (check= (ahash-ref* (make-abc) 'z 0) 0)
  (check= (ahash-ref* (list->ahash-table '((f . #f))) 'f 'dflt) 'dflt))

(define (test-hash-operations)
  (check-group "operations on hash tables")
  (check= (sorted-alist (ahash-table-invert (make-abc)))
          '((1 . a) (2 . b) (3 . c)))
  (check= (ahash-size (ahash-table-invert (make-ahash-table))) 0)
  ;; two keys with one value: one of them wins
  (check-true (in? (ahash-ref (ahash-table-invert
                               (list->ahash-table '((a . 1) (b . 1))))
                              1)
                   '(a b)))
  (check= (sorted-alist (ahash-table-append (make-abc)
                                            (list->ahash-table
                                             '((c . 30) (d . 4)))))
          '((a . 1) (b . 2) (c . 30) (d . 4)))
  (check= (ahash-size (ahash-table-append)) 0)
  (check= (sorted-alist (ahash-table-append (make-abc))) (sorted-alist (make-abc)))
  (check= (sorted-alist (ahash-table-difference
                         (make-abc) (list->ahash-table '((b . 0) (z . 1)))))
          '((a . 1) (c . 3)))
  (check= (sorted-alist (ahash-table-difference (make-abc) (make-ahash-table)))
          '((a . 1) (b . 2) (c . 3)))
  (check= (ahash-size (ahash-table-difference (make-abc) (make-abc))) 0)
  (check= (sorted-alist (ahash-table-map (lambda (v) (* 10 v)) (make-abc)))
          '((a . 10) (b . 20) (c . 30)))
  (check= (ahash-size (ahash-table-map (lambda (v) v) (make-ahash-table))) 0)
  (check= (sorted-alist (ahash-table-select (make-abc) '(a c z)))
          '((a . 1) (c . 3)))
  (check= (ahash-size (ahash-table-select (make-abc) '())) 0)
  ;; the operations make new tables and leave their arguments alone
  (let ((h (make-abc)))
    (ahash-table-map (lambda (v) 0) h)
    (ahash-table-difference h (make-abc))
    (ahash-table-invert h)
    (check= (sorted-alist h) '((a . 1) (b . 2) (c . 3)))))

;; ahash-with binds a key during its body and puts the old value back, also
;; after an error; a key which was missing comes back bound to #f
(define (test-hash-with)
  (check-group "ahash-with")
  (let ((h (make-abc)))
    (check= (ahash-with h 'a 10 (ahash-ref h 'a)) 10)
    (check= (ahash-ref h 'a) 1)
    (check= (ahash-with h 'z 5 (+ (ahash-ref h 'z) (ahash-ref h 'b))) 7)
    (check= (ahash-ref h 'z) #f)
    (check= (ahash-with h 'a 2 (ahash-with h 'a 3 (ahash-ref h 'a))) 3)
    (check= (ahash-ref h 'a) 1)
    ;; also after an error in the body (#902)
    (check= (catch #t (lambda () (ahash-with h 'a 10 (car '())))
              (lambda args 'error))
            'error)
    (check= (ahash-ref h 'a) 1)
    (check= (catch #t (lambda () (ahash-with h 'z 5 (ahash-with h 'a 3 (car '()))))
              (lambda args 'error))
            'error)
    (check= (list (ahash-ref h 'a) (ahash-ref h 'z)) '(1 #f))))

(define-table base-test-table
  (a . 1)
  (b . ,(+ 1 1)))

(extend-table base-test-table
  (c . 3)
  (a . 10))

(define-collection base-test-collection
  x y)

(extend-collection base-test-collection
  z)

;; fill-dictionary reads entries (key1 ... keyn value)
(define (test-dictionaries)
  (check-group "dictionaries and declared tables")
  (let ((d (make-ahash-table)))
    (fill-dictionary d '((a b 1) (c 2)))
    (check= (sorted-alist d) '((a . 1) (b . 1) (c . 2))))
  (let ((d (make-ahash-table)))
    (fill-dictionary d '())
    (check= (ahash-size d) 0))
  (let ((d (make-ahash-table)))
    (fill-dictionary d '((1)))
    (check= (ahash-size d) 0))
  (let ((d (make-ahash-table)))
    (define-table-decls d '((p . 1) (q . 2)))
    (check= (sorted-alist d) '((p . 1) (q . 2))))
  (let ((d (make-ahash-table)))
    (define-collection-decls d '(p q))
    (check= (sorted-alist d) '((p . #t) (q . #t))))
  (check= (sorted-alist base-test-table) '((a . 10) (b . 2) (c . 3)))
  (check= (sorted-alist base-test-collection) '((x . #t) (y . #t) (z . #t)))
  (check= (ahash-ref base-test-collection 'w) #f))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Deep recursions and deep lists
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (deep-map-recursion n)
  ;; @n levels of a recursion through map (a builtin of C under femtolisp)
  (if (= n 0) 0
      (car (map (lambda (x) (+ x (deep-map-recursion (- n 1)))) '(1)))))

(define (call-return return x)
  ;; a callback named return (LanguageTool, the AI translation...)
  (return x))

(define (deep-nest n wrap leaf)
  ;; @leaf wrapped @n times by @wrap
  (do ((i 0 (+ i 1)) (x leaf (wrap x))) ((= i n) x)))

(define (nest-depth x unwrap)
  ;; how many times @unwrap applies to @x (until it gives #f), and the leaf
  (let loop ((x x) (n 0))
    (let ((y (unwrap x)))
      (if y (loop y (+ n 1)) (list n x)))))

(define (deep-nest-survives-gc? n wrap unwrap)
  ;; nesting @n deep through @wrap is still there after a collection
  (let ((x (deep-nest n wrap "leaf")))
    (gc)
    (equal? (nest-depth x unwrap) (list n "leaf"))))

(define (test-deep-recursions)
  (check-group "deep recursions")
  ;; a local variable named return is called (femtolisp made it its special
  ;; form return, which gave its argument: the callbacks were never called)
  (check= (call-return (lambda (y) (list 'called y)) 1) '(called 1))
  (check= (let ((return (lambda (y) (* 2 y)))) (if #t (return 3) 0)) 6)
  ;; a recursion too deep for the stack is the error 'stack-overflow, which
  ;; the callers catch (the HTML export then cuts the tree, #813): Guile's
  ;; key, which femtolisp gives too (it gave 'memory-error); s7, whose stack
  ;; is on the heap, goes to the end
  (check-true (in? (catch #t (lambda () (deep-map-recursion 200000) 'whole)
                     (lambda (key . args) key))
                   '(whole stack-overflow)))
  ;; the collector of femtolisp copied the cars of the lists by a recursion
  ;; of C as deep as their nesting: a crash past 150000 levels
  (when (femtolisp-scheme?)
    (let ((x (do ((i 0 (+ i 1)) (t "leaf" (list 'f t))) ((= i 1000000) t))))
      (gc)
      (check= (let loop ((t x) (n 0))
                (if (pair? t) (loop (cadr t) (+ n 1)) (list n t)))
              '(1000000 "leaf"))))
  ;; and the other objects by a recursion of C too (#908): a crash for data
  ;; nested deep through vectors, closures, the tails of improper lists,
  ;; vectors in lists or hash tables (and the values of femtolisp's own
  ;; gensyms, which TeXmacs does not make: its gensym interns its symbols)
  (when (femtolisp-scheme?)
    (check-true (deep-nest-survives-gc? 1000000
                  (lambda (x) (vector x))
                  (lambda (x) (and (vector? x) (vector-ref x 0)))))
    (check-true (deep-nest-survives-gc? 1000000
                  (lambda (x) (lambda () x))
                  (lambda (x) (and (procedure? x) (x)))))
    (check-true (deep-nest-survives-gc? 1000000
                  (lambda (x) (cons 'f (vector x)))
                  (lambda (x) (and (pair? x) (vector-ref (cdr x) 0)))))
    (check-true (deep-nest-survives-gc? 1000000
                  (lambda (x) (list (vector x)))
                  (lambda (x) (and (pair? x) (vector-ref (car x) 0)))))
    (check-true (deep-nest-survives-gc? 200000
                  (lambda (x) (let ((h (make-ahash-table)))
                                (ahash-set! h 'next x) h))
                  (lambda (x) (and (hash-table? x) (ahash-ref x 'next))))))
  ;; a hash table reachable from its own values is copied once by the
  ;; collector of femtolisp (a crash, or two copies of the table)
  (let ((h (make-ahash-table)))
    (ahash-set! h 'self h)
    (ahash-set! h 'list (list 1 h))
    (gc)
    (check-true (eq? (ahash-ref h 'self) h))
    (check-true (eq? (cadr (ahash-ref h 'list)) h))))

;; The hashq tables compare their keys with eq?. Under femtolisp they were
;; equal tables, which hash and compare the keys whole: a memo of the HTML
;; export keyed by the nodes of a tree 3000 deep took hours (#921, #1003).
;; Its eq tables hash the address of a list, which the collector changes:
;; they are hashed again after a collection. (s7 has no hashq functions.)
(define (test-hashq-tables)
  (check-group "hashq tables")
  (when (defined? 'hashq-set!)
    (test-hashq-tables*)))

(define (test-hashq-tables*)
  (let ((h (make-hash-table 16)) (a (list 1 2)) (b (list 1 2)))
    (hashq-set! h a 'a)
    (hashq-set! h b 'b)
    (hashq-set! h 'sym 's)
    (hashq-set! h 7 'seven)
    (hashq-set! h #\x 'x)
    (check= (hashq-ref h a) 'a)
    (check= (hashq-ref h b) 'b)
    (check= (hashq-ref h (list 1 2) 'none) 'none)
    (check= (hashq-ref h 'sym) 's)
    (check= (hashq-ref h 7) 'seven)
    (check= (hashq-ref h #\x) 'x)
    (gc)
    (check= (hashq-ref h a) 'a)
    (check= (hashq-ref h b) 'b)
    (hashq-remove! h a)
    (check= (hashq-ref h a 'none) 'none)
    (check= (hashq-ref h b) 'b))
  ;; many keys, through collections
  (let* ((h (make-hash-table 64))
         (keys (map (lambda (i) (list 'k i)) (iota 5000))))
    (for-each (lambda (k) (hashq-set! h k (cadr k))) keys)
    (gc)
    (check-true (list-and (map (lambda (k) (== (hashq-ref h k) (cadr k)))
                               keys)))
    (for-each (lambda (k) (hashq-set! h k (- (cadr k)))) keys)
    (gc)
    (check-true (list-and (map (lambda (k) (== (hashq-ref h k) (- (cadr k))))
                               keys))))
  ;; the nodes of a deep tree as keys, in a time linear in the depth
  (let* ((h (make-hash-table 64))
         (x (deep-nest 3000 (lambda (t) (list 'with "color" "red" t)) "leaf"))
         (t0 (texmacs-time)))
    (let loop ((t x) (n 0))
      (when (pair? t)
        (hashq-set! h t n)
        (loop (cadddr t) (+ n 1))))
    (check= (hashq-ref h x) 0)
    (check= (hashq-ref h (cadddr x)) 1)
    (check-true (< (- (texmacs-time) t0) 5000))))

;; restricted-vector-sort! of guile_cpp sorted the vector in place with
;; std::stable_sort, which merges through a buffer of malloc: an element
;; which was only there while the predicate ran (and collected) was freed
;; (sort.cpp). The predicate collects every 1500 calls and allocates, so
;; that the freed cells are used again.
(define (sort-with-collections n)
  ;; the elements left at the wrong place or damaged after the sort
  (let* ((k 0)
         (v (list->vector (map (lambda (i) (list i (make-string 3 #\a)))
                               (iota n)))))
    (restricted-vector-sort!
     v (lambda (a b)
         (set! k (+ k 1))
         (when (= (modulo k 1500) 0) (gc) (make-list 2000 'x) (make-string 100))
         (> (car a) (car b)))
     0 n)
    (let loop ((i 0) (bad 0))
      (if (= i n) bad
          (let ((e (vector-ref v i)))
            (loop (+ i 1)
                  (if (and (pair? e) (integer? (car e)) (= (car e) (- n 1 i))
                           (string? (cadr e)) (string=? (cadr e) "aaa"))
                      bad (+ bad 1))))))))

(define (sort-or-error seq less)
  (catch #t (lambda () (sort seq less)) (lambda args 'error)))

(define (shuffled n)
  ;; 0 ... n-1 in another order
  (map (lambda (i) (modulo (* i 7919) n)) (iota n)))

(define (permutation-or-error? thunk n)
  ;; @thunk gives a vector of 0 ... n-1 in some order, or raises an error
  (catch #t
    (lambda () (equal? (sort (vector->list (thunk)) <) (iota n)))
    (lambda args #t)))

(define (circular-making-predicate l)
  ;; makes the list @l of 3 elements circular at its first call, then
  ;; answers #f; an error after 10000 calls (an unbounded walk)
  (let ((calls 0))
    (lambda (x y)
      (set! calls (+ calls 1))
      (when (= calls 1) (set-cdr! (cddr l) l))
      (when (> calls 10000) (error "circular-making-predicate: unbounded"))
      #f)))

(define (sorted-strings n m)
  ;; @n strings of numbers below @m (many equal) sorted by string<=?
  (sort (map (lambda (i) (number->string (modulo (* i 7) m))) (iota n))
        string<=?))

(define (test-sort-collections)
  (check-group "sorting and the collector")
  ;; (the sorts of Guile 1.8 and of guile_cpp: restricted-vector-sort! is
  ;; theirs)
  (when (defined? 'restricted-vector-sort!)
    (check= (sort-with-collections 2000) 0)
    (let ((v (vector 5 3 9 1 7 2)))
      (restricted-vector-sort! v < 1 5)
      (check= v #(5 1 3 7 9 2)))
    ;; predicates which are not strict orders (<=, string<=?, always true,
    ;; as menus of TeXmacs use): guile_cpp's std::sort ran off the end of
    ;; its items (a crash, or #<unknown> in the result)
    (check= (sort (make-list 5000 7) <=) (make-list 5000 7))
    ;; (the quicksort of vectors of Guile 1.8 may refuse such a predicate:
    ;; an error, but not a wrong result)
    (check-true (in? (sort-or-error (make-vector 5000 7) <=)
                     (list (make-vector 5000 7) 'error)))
    (check-true (in? (sort-or-error (make-vector 1000 1) (lambda (a b) #t))
                     (list (make-vector 1000 1) 'error)))
    (check= (apply + (sort (iota 3000) (lambda (a b) #t))) (apply + (iota 3000)))
    (check= (sort (list 3 1 2 1 3) <=) '(1 1 2 3 3))
    (for-each (lambda (n)
                (check= (sorted-strings n 5)
                        (sort (map (lambda (i) (number->string (modulo (* i 7) 5)))
                                   (iota n))
                              string<?)))
              '(30 100 1000))
    ;; sort is stable on lists, as in Guile 1.8
    (let* ((l (map (lambda (i) (cons (modulo i 3) i)) (iota 1200)))
           (key<? (lambda (a b) (< (car a) (car b))))
           (by-key (append-map (lambda (k) (list-filter l (lambda (p) (= (car p) k))))
                               '(0 1 2))))
      (check= (sort l key<?) by-key)
      (check= (stable-sort (list->vector l) key<?) (list->vector by-key)))
    ;; a predicate which cuts the list sort! writes into (a crash)
    (let ((l (list 5 4 3 2 1 0)))
      (sort! l (lambda (a b) (set-cdr! l '()) (< a b)))
      (check-true (list? l)))
    ;; any predicate (random here) gives a permutation of the input:
    ;; std::stable_sort of libstdc++ went out of its buffer with such
    ;; predicates (guile_cpp's sorts are now a merge sort of their own);
    ;; the quicksort of vectors of Guile 1.8 may raise an error instead
    (for-each
     (lambda (n)
       (let ((l (shuffled n)) (rnd (lambda (a b) (= (random 2) 0))))
         (check= (sort (sort l rnd) <) (iota n))
         (check= (sort (stable-sort l rnd) <) (iota n))
         (check-true (permutation-or-error?
                      (lambda () (sort (list->vector l) rnd)) n))
         (check-true (permutation-or-error?
                      (lambda () (let ((v (list->vector l))) (sort! v rnd) v)) n))
         (check-true (permutation-or-error?
                      (lambda () (let ((v (list->vector l)))
                                   (restricted-vector-sort! v rnd 0 n) v))
                      n))))
     '(0 1 2 3 5 16 17 100 1000 3000))
    ;; sorted? with a predicate which cuts the list (a crash)
    (let ((l (list 1 2 3 4 5)))
      (check-true (boolean? (sorted? l (lambda (a b) (set-cdr! l '()) (< a b))))))
    ;; a predicate which makes the list circular: the walks of sorted?,
    ;; merge and merge! are bounded by the lengths at the start, as in Guile
    ;; 1.8 (they never ended; here an error after 10000 calls)
    (let ((l (list 1 2 3)))
      (check= (sorted? l (circular-making-predicate l)) #t))
    (let ((a (list 1 3 5)))
      (check= (length (merge a (list 100 200) (circular-making-predicate a))) 5))
    (let ((a (list 1 3 5)))
      (check= (length (merge! a (list 100 200) (circular-making-predicate a))) 5))
    ;; a circular list is an error (sort ate all the memory), as in Guile 1.8
    (let ((l (list 3 1 2)))
      (set-cdr! (cddr l) l)
      (check= (catch #t (lambda () (sort l <) 'sorted) (lambda args (car args)))
              'wrong-type-arg)
      (check= (catch #t (lambda () (sort! l <) 'sorted) (lambda args (car args)))
              'wrong-type-arg))
    ;; as in Guile 1.8: () is sorted before the predicate is checked, merge
    ;; of an improper list is an error, the order of the keys which <= does
    ;; not separate
    (check= (sort '() 'not-a-procedure) '())
    (check= (catch #t (lambda () (merge '(1 3 . 5) '(2) <)) (lambda args (car args)))
            'wrong-type-arg)
    (check= (merge '(1 3 5) '(2 4) <) '(1 2 3 4 5))
    (check= (sort '((1 . a) (0 . x) (1 . b) (1 . c) (0 . y))
                  (lambda (a b) (<= (car a) (car b))))
            '((0 . y) (0 . x) (1 . c) (1 . b) (1 . a)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The reports of the errors
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; An error which reaches a call of Scheme from C++ (a menu item, a key, a
;; delayed command: here command-eval) is printed on the error port with the
;; position of the expression which failed and, with the debug option
;; backtrace (developer mode), the procedures which led to it, as with Guile
;; 1.8; guile_cpp reads the stack where the error is thrown, before C++
;; unwinds it (guile_cpp_tm.cpp, capture_error_stack)

(define (error-report-inner x)
  (let ((y (+ x 1)))
    (car y)))

(define (error-report-outer x)
  (list (error-report-inner x)))

;; the handler of a lazy-catch which escapes by a continuation: its error
;; must leave nothing behind for a later throw to the same key
(define (error-report-escape)
  (call/cc
    (lambda (k)
      (lazy-catch 'error-report-key
                  (lambda () (list 1) (throw 'error-report-key))
                  (lambda args (k 'escaped))))))

(define (error-report-throw)
  (list 2)
  (throw 'error-report-key))

;; a handler which runs for a caught throw calls C++, which calls Scheme,
;; where a throw to the same key is not caught: its own stack, not the one
;; of an earlier throw whose handler escaped
(define (error-report-site-x) (list 1 (throw 'error-report-kk)))
(define (error-report-site-y) (vector 2 (throw 'error-report-kk)))
(define (error-report-site-z) (list 3 (throw 'error-report-kk)))

(define (error-report-stale!)
  (catch 'error-report-foo
    (lambda ()
      (lazy-catch #t (lambda () (error-report-site-x))
                  (lambda args (throw 'error-report-foo))))
    (lambda args #f)))

(define (error-report-inner-call)
  (command-eval (object->command error-report-site-y)))

(tm-define (error-report-macro x)
  (with y (+ x 1)
    (when (> y 0)
      (string-append "a" y))))

;; what (thunk) prints on the error port when a command runs it
(define (error-report thunk backtrace?)
  (let* ((port (open-output-string))
         (old (current-error-port))
         (was-on? (in? 'backtrace (debug-options))))
    (dynamic-wind
      (lambda ()
        (set-current-error-port port)
        (if backtrace? (debug-enable 'backtrace) (debug-disable 'backtrace)))
      (lambda () (command-eval (object->command thunk)))
      (lambda ()
        (set-current-error-port old)
        (if was-on? (debug-enable 'backtrace) (debug-disable 'backtrace))))
    (get-output-string port)))

;; s contains "<file>:<line>:<column>: <what>", the file ending with name
(define (error-at? s name what)
  (define (digits i)
    (if (and (< i (string-length s)) (char-numeric? (string-ref s i)))
        (digits (+ i 1))
        i))
  (define (number-colon i)
    (with j (digits i)
      (and (> j i) (< j (string-length s)) (== (string-ref s j) #\:) (+ j 1))))
  (let search ((from 0))
    (with i (string-search-forwards (string-append name ":") from s)
      (and (>= i 0)
           (or (with j (number-colon (+ i (string-length name) 1))
                 (with k (and j (number-colon j))
                   (and k (string-starts? (substring s k (string-length s))
                                          (string-append " " what)))))
               (search (+ i 1)))))))

(define (found? what s)
  (>= (string-search-forwards what 0 s) 0))

(define (test-error-reports)
  (check-group "error reports")
  (when (== (scheme-dialect) "guile-c")
    (with r (error-report (lambda () (error-report-outer 5)) #f)
      (check-true (error-at? r "base-test.scm"
                             "In procedure car in expression (car y):"))
      (check-true (found? "(expecting pair): 6" r))
      (check-false (found? "Backtrace:" r)))
    (with r (error-report (lambda () (error-report-outer 5)) #t)
      (check-true (found? "Backtrace:" r))
      (check-true (found? "error-report-outer" r))
      (check-true (found? "error-report-inner" r))
      (check-true (error-at? r "base-test.scm" "In procedure car")))
    ;; the code of macros (with, when, tm-define) keeps its positions
    (with r (error-report (lambda () (error-report-macro 1)) #f)
      (check-true (error-at? r "base-test.scm" "In procedure string-append")))
    ;; a throw to another key
    (with r (error-report (lambda () (throw 'error-report-key 1)) #f)
      (check-true (found? "uncaught throw to error-report-key" r)))
    ;; a handler which throws the error again (wrap-catch, which the menus
    ;; use, or by hand), or which returns after a catch of its own: the
    ;; position and the stack of the first throw
    (with r (error-report (lambda () ((wrap-catch error-report-outer) 5)) #t)
      (check-true (error-at? r "base-test.scm"
                             "In procedure car in expression (car y):"))
      (check-true (found? "error-report-inner" r)))
    (with r (error-report
             (lambda ()
               (lazy-catch #t (lambda () (error-report-outer 5))
                           (lambda err (apply throw err))))
             #f)
      (check-true (error-at? r "base-test.scm"
                             "In procedure car in expression (car y):")))
    (with r (error-report
             (lambda ()
               (lazy-catch #t (lambda () (error-report-outer 5))
                           (lambda err
                             (catch #t (lambda () (throw 'error-report-other))
                                    (lambda args #f))
                             #f)))
             #f)
      (check-true (error-at? r "base-test.scm"
                             "In procedure car in expression (car y):")))
    ;; a later throw has its own stack, not the one of an escaped handler
    (check= (error-report (lambda () (error-report-escape)) #t) "")
    (with r (error-report (lambda () (error-report-throw)) #t)
      (check-true (found? "error-report-throw" r))
      (check-false (found? "error-report-escape" r)))
    (with r (error-report
             (lambda ()
               (error-report-stale!)
               (catch 'error-report-kk
                 (lambda ()
                   (lazy-catch #t (lambda () (error-report-site-z))
                               (lambda args (error-report-inner-call))))
                 (lambda args #f)))
             #t)
      (check-true (found? "error-report-site-y" r))
      (check-false (found? "error-report-site-x" r)))
    (with r (error-report
             (lambda ()
               (error-report-stale!)
               (catch 'error-report-kk
                 (lambda ()
                   (with-throw-handler #t (lambda () (error-report-site-z))
                                       (lambda args (error-report-inner-call))))
                 (lambda args #f)))
             #t)
      (check-true (found? "error-report-site-y" r))
      (check-false (found? "error-report-site-x" r)))
    ;; an error which a catch of Scheme takes is not printed
    (check= (error-report (lambda ()
                            (catch #t (lambda () (car 1)) (lambda args #f)))
                          #t)
            "")))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The suite
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(tm-define (base-test-failures)
  (check-suite "base")
  (test-booleans)
  (test-numbers)
  (test-characters)
  (test-affixes)
  (test-substrings)
  (test-trimming)
  (test-string-iteration)
  (test-splitting)
  (test-joining)
  (test-alists)
  (test-symbols)
  (test-functions)
  (test-curried-define)
  (test-local-definitions)
  (test-objects)
  (test-object-addresses)
  (test-urls)
  (test-output)
  (test-hash-basics)
  (test-hash-lists)
  (test-hash-operations)
  (test-hash-with)
  (test-dictionaries)
  (test-deep-recursions)
  (test-hashq-tables)
  (test-sort-collections)
  (test-error-reports)
  (check-end))
