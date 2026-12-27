;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; MODULE      : define-test.scm
;; DESCRIPTION : tests of tm-define, modes and lazy definitions
;; COPYRIGHT   : (C) 2026  Massimiliano Gubinelli
;;
;; This software falls under the GNU general public license version 3 or later.
;; It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
;; in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; TeXmacs is extended from Scheme with the macros of
;; kernel/texmacs/tm-define.scm, kernel/texmacs/tm-modes.scm and
;; kernel/boot/boot.scm. The tests check
;;
;;   - overloading: each tm-define of an existing name wraps the previous
;;     definition, which its body can call as former; the conditions of
;;     :require and :mode decide whether the new body or former runs, so
;;     the latest definition whose conditions hold wins (there is no
;;     ordering by specificity);
;;   - the properties (:synopsis, :interactive, :argument...) and how
;;     property, help and tm-property read and change them;
;;   - the bookkeeping tables (sources, names, defining modules);
;;   - tm-define-macro;
;;   - modes defined with texmacs-modes, their predicates and the sub-mode
;;     relation which the dependencies between modes give;
;;   - lazy-define and the module macros (texmacs-module :use and
;;     :inherit, define-public, provide-public).
;;
;; Everything defined here lives in the running TeXmacs, so the names all
;; start with define-test-. Nothing here needs a buffer or the GUI: the
;; modes of TeXmacs which look at the cursor (in-math% and so on) are not
;; tested, only modes defined here.

(texmacs-module (check define-test)
  (:use (check check-lib)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Definitions under test
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; overloading by :require, later definitions first
(tm-define (define-test-f x) (list 'base x))
(tm-define (define-test-f x) (:require (number? x)) (list 'number x))
(tm-define (define-test-f x) (:require (integer? x)) (list 'integer x))

;; a less specific condition defined later hides a more specific one
(tm-define (define-test-o x) 'base)
(tm-define (define-test-o x) (:require (integer? x)) 'integer)
(tm-define (define-test-o x) (:require (number? x)) 'number)

;; former is the previous definition
(tm-define (define-test-former x) (list 'base x))
(tm-define (define-test-former x)
  (:require (> x 10))
  (list 'big (former x)))
(tm-define (define-test-former x)
  (:require (> x 100))
  (list 'huge (former x)))

;; an unconditional redefinition replaces the definition, but may still
;; call the former one
(tm-define (define-test-wrap x) (* x 2))
(tm-define (define-test-wrap x) (+ (former x) 1))

;; several conditions are all required
(tm-define (define-test-two x y) 'base)
(tm-define (define-test-two x y)
  (:require (number? x))
  (:require (number? y))
  'both)

;; rest arguments: former is applied to all of them
(tm-define (define-test-rest . args) (cons 'base args))
(tm-define (define-test-rest . args)
  (:require (= (length args) 2))
  (cons 'two (apply former args)))
(tm-define (define-test-rest a . args)
  (:require (number? a))
  (list 'number a (apply former a args)))

;; a curried head
(tm-define ((define-test-curry a) b) (list a b))

;; a first definition with a condition gets a former which does nothing
;; (this prints a warning "conditional master routine" when loaded)
(tm-define (define-test-master x)
  (:require (number? x))
  (list 'number x))

;; properties
(tm-define (define-test-prop x)
  (:synopsis "Synopsis of @x")
  (:argument x "The argument")
  (:default x 3)
  (:proposals x '(1 2))
  (:interactive #t)
  (:secure #t)
  (:check-mark "v" number?)
  (:balloon (lambda () "balloon"))
  (:type (-> int int))
  (:returns "result")
  (:note "note")
  (:applicable #t)
  x)

(tm-define (define-test-syn*)
  (:synopsis* "Both synopses")
  'syn)

(tm-define (define-test-later) (:synopsis "first") 1)
(tm-property (define-test-later) (:synopsis "second"))

(tm-define (define-test-redef) (:synopsis "old") 'old)
(tm-define (define-test-redef) (:synopsis "new") 'new)

;; a macro, implemented by the function define-test-mac$impl
(tm-define-macro (define-test-mac x)
  (list 'quote (list x x)))
(tm-define-macro (define-test-mac2 . l)
  `(list ,@(reverse l)))

;; modes
(define define-test-flag #f)
(tm-define (define-test-flag-value) define-test-flag)

(texmacs-modes
  (define-test-on% #t)
  (define-test-off% #f)
  (define-test-flag% (define-test-flag-value))
  (define-test-on-sub% #t define-test-on%)
  (define-test-off-sub% #t define-test-off%)
  (define-test-deep% #t define-test-on-sub%)
  (define-test-both% #t define-test-on% define-test-flag%)
  (define-test-own% #f define-test-on%))

;; a condition together with a property: the property is stored under the
;; conditions which do not depend on the arguments (the modes)
(tm-define (define-test-req x) x)
(tm-define (define-test-req x) (:require (number? x)) (:synopsis "req") x)
(tm-define (define-test-in-mode) 1)
(tm-property (define-test-in-mode) (:mode define-test-on?) (:synopsis "on"))
(tm-define (define-test-out-mode) 1)
(tm-property (define-test-out-mode) (:mode define-test-off?)
  (:synopsis "off"))

;; overloading by mode
(tm-define (define-test-m) 'base)
(tm-define (define-test-m) (:mode define-test-on?) (list 'on (former)))
(tm-define (define-test-m) (:mode define-test-off?) 'off)
(tm-define (define-test-m) (:mode define-test-off-sub?) 'off-sub)

(tm-define (define-test-dyn) 'normal)
(tm-define (define-test-dyn) (:mode define-test-flag?) 'flagged)

;; a mode and a condition on the arguments together
(tm-define (define-test-mr x) 'base)
(tm-define (define-test-mr x)
  (:mode define-test-flag?)
  (:require (number? x))
  'flagged-number)

;; module macros
(provide-public (define-test-pp) 1)
(provide-public (define-test-pp) 2)
(provide-public define-test-pv 10)
(provide-public (car x) 'not-car)
(define-public (define-test-pub) 'pub)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Overloading
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (test-overloading)
  ;; the latest definition whose conditions hold runs
  (check-group "overloading by condition")
  (check= (define-test-f 1) '(integer 1))
  (check= (define-test-f 1.5) '(number 1.5))
  (check= (define-test-f "a") '(base "a"))
  (check= (define-test-two 1 2) 'both)
  (check= (define-test-two 1 'a) 'base)
  (check= (define-test-two 'a 2) 'base)
  ;; there is no ordering by specificity: only the order of definition
  (check= (define-test-o 1) 'number)
  (check= (define-test-o 1.5) 'number)
  (check= (define-test-o 'a) 'base)
  (check= ((define-test-curry 1) 2) '(1 2))
  ;; the first definition had a condition: when it fails, former does
  ;; nothing and returns its value (#f here)
  (check= (define-test-master 1) '(number 1))
  (check-false (define-test-master "a")))

(define (test-former)
  ;; former is the definition which was current when the new one was made
  (check-group "former")
  (check= (define-test-former 5) '(base 5))
  (check= (define-test-former 50) '(big (base 50)))
  (check= (define-test-former 500) '(huge (big (base 500))))
  (check= (define-test-wrap 3) 7)
  ;; rest arguments are passed on with apply
  (check= (define-test-rest 'a) '(base a))
  (check= (define-test-rest 'a 'b) '(two base a b))
  (check= (define-test-rest 1) '(number 1 (base 1)))
  (check= (define-test-rest 1 2) '(number 1 (two base 1 2)))
  ;; the latest head decides the arity: (a . args) needs one argument
  (check-error (define-test-rest) #t))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Properties
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (test-properties)
  ;; quoted properties keep the option's arguments as a list, evaluated
  ;; ones (:interactive, :secure, :check-mark, :balloon) the list of their
  ;; values; :default and :proposals become thunks
  (check-group "properties")
  (check= (property 'define-test-prop :synopsis) '("Synopsis of @x"))
  (check= (property define-test-prop :synopsis) '("Synopsis of @x"))
  (check= (help define-test-prop) '("Synopsis of @x"))
  (check= (property 'define-test-prop :arguments) '(x))
  (check= (property 'define-test-prop '(:argument x)) '("The argument"))
  (check= ((property 'define-test-prop '(:default x))) 3)
  (check= ((property 'define-test-prop '(:proposals x))) '(1 2))
  (check= (property 'define-test-prop :interactive) '(#t))
  (check= (property 'define-test-prop :secure) '(#t))
  (check= (property 'define-test-prop :check-mark) (list "v" number?))
  (check= ((car (property 'define-test-prop :balloon))) "balloon")
  (check= (property 'define-test-prop :type) '((-> int int)))
  (check= (property 'define-test-prop :returns) '("result"))
  (check= (property 'define-test-prop :note) '("note"))
  (check-true (procedure? (car (property 'define-test-prop :applicable))))
  (check-true ((car (property 'define-test-prop :applicable)) 'any))
  (check-false (property 'define-test-prop :balloon-not-a-property))
  (check-false (property 'define-test-f :synopsis))
  (check-false (help define-test-f))
  (check= (define-test-prop 4) 4)
  ;; :synopsis* sets :synopsis too
  (check= (property 'define-test-syn* :synopsis) '("Both synopses"))
  (check= (property 'define-test-syn* :synopsis*) '("Both synopses"))
  ;; the latest value of a property wins
  (check= (property 'define-test-later :synopsis) '("second"))
  (check= (define-test-later) 1)
  (check= (property 'define-test-redef :synopsis) '("new"))
  (check= (define-test-redef) 'new)
  ;; a property defined under a condition: an argument condition does not
  ;; apply to properties, a mode does
  (check= (property 'define-test-req :synopsis) '("req"))
  (check= (define-test-req 2) 2)
  (check= (property 'define-test-in-mode :synopsis) '("on"))
  (check-false (property 'define-test-out-mode :synopsis))
  ;; unknown options are refused when the definition is expanded
  (check-error (eval '(tm-define (define-test-bad) (:no-such-option 1) 1)
                     (current-module))
               'texmacs-error)
  (check-false (defined? 'define-test-bad)))

(define (test-bookkeeping)
  ;; tm-define keeps the sources (latest first), the name of each version
  ;; and the module of each definition
  (check-group "bookkeeping")
  (check= (length (procedure-sources define-test-f)) 3)
  (check= (car (procedure-sources define-test-wrap))
          '(lambda (x) (+ (former x) 1)))
  (check= (procedure-name define-test-f) 'define-test-f)
  (check= (procedure-name define-test-wrap) 'define-test-wrap)
  (check= (ahash-ref tm-defined-module 'define-test-f)
          '((check define-test) (check define-test) (check define-test)))
  ;; tm-property adds a property, not a definition
  (check= (length (procedure-sources define-test-later)) 1)
  ;; the definitions are global, in the module texmacs-user
  (if (s7-scheme?)
      (check-true (defined? 'define-test-f (rootlet)))
      (check-true (module-defined? texmacs-user 'define-test-f)))
  (check-true (predicate-option? 'foo?))
  (check-false (predicate-option? 'foo))
  (check-true (predicate-option? '(lambda (x) x)))
  (check= (tm-macroify 'foo) 'foo$impl)
  (check= (tm-macroify '(foo x)) '(foo$impl x)))

(define (test-contexts)
  ;; the context lists behind properties: newest entry first
  (check-group "contexts")
  (let* ((c1 (ctx-insert #f 'd1 '(c1)))
         (c2 (ctx-insert c1 'd2 '(c2))))
    (check= c1 '(((c1) . d1)))
    (check= (ctx-find c2 '(c1)) 'd1)
    (check= (ctx-find c2 '(c2)) 'd2)
    (check-false (ctx-find c2 '(c3)))
    (check= (ctx-remove c2 '(c1)) '(((c2) . d2))))
  (let ((ctx (list (cons (list (lambda (x) (> x 5))) 'big)
                   (cons '() 'any))))
    (check= (ctx-resolve ctx '(7)) 'big)
    (check= (ctx-resolve ctx '(3)) 'any))
  (check-false (ctx-resolve '() '()))
  (check= (ctx-add-condition '(a) 0 'b) '(a b)))

(define (test-macros)
  (check-group "tm-define-macro")
  (check= (define-test-mac 3) '(3 3))
  (check= (define-test-mac (+ 1 2)) '((+ 1 2) (+ 1 2)))
  (check= (define-test-mac2 1 2 3) '(3 2 1))
  (check-true (procedure? define-test-mac$impl))
  (check= (define-test-mac$impl 'a) '(quote (a a))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Modes
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (test-modes)
  ;; foo% defines the predicate foo?, which also requires the modes foo%
  ;; depends on
  (check-group "mode predicates")
  (check-true (define-test-on?))
  (check-false (define-test-off?))
  (check-true (define-test-on-sub?))
  (check-false (define-test-off-sub?))
  (check-true (define-test-deep?))
  (check-false (define-test-own?))
  (check-true (texmacs-in-mode? 'define-test-on%))
  (check-true (texmacs-in-mode? 'define-test-on?))
  (check-false (texmacs-in-mode? 'define-test-off-sub%))
  (check-false (texmacs-in-mode? 'define-test-no-such-mode%))
  (check= (symbol-procedure 'define-test-on%) define-test-on?)
  (check= (texmacs-mode-mode 'define-test-on?) 'define-test-on%)
  (check= (texmacs-mode-mode define-test-on?) 'define-test-on%)
  ;; the modes of the lazy keyboards of init-texmacs have their predicate:
  ;; without it, every lazy-keyboard-force raised and caught an error in
  ;; texmacs-in-mode? (#947)
  (check-true (procedure? (symbol-procedure 'in-active-graphics%)))
  (check-true (procedure? graphics-wheel))
  ;; the modes are evaluated each time
  (set! define-test-flag #f)
  (check-false (define-test-flag?))
  (check-false (define-test-both?))
  (set! define-test-flag #t)
  (check-true (define-test-flag?))
  (check-true (define-test-both?))
  (set! define-test-flag #f)

  ;; a mode is a sub-mode of the modes it depends on, transitively
  (check-group "sub-modes")
  (check-true (texmacs-submode? 'define-test-on-sub? 'define-test-on?))
  (check-true (texmacs-submode? define-test-on-sub? define-test-on?))
  (check-true (texmacs-submode? 'define-test-deep? 'define-test-on?))
  (check-true (texmacs-submode? 'define-test-both? 'define-test-flag?))
  (check-false (texmacs-submode? 'define-test-on? 'define-test-on-sub?))
  (check-false (texmacs-submode? 'define-test-on-sub? 'define-test-off?))
  (check-true (texmacs-submode? 'define-test-on? 'always?))
  (check-true (texmacs-submode? 'prevail? 'define-test-on?))

  ;; :mode is a condition like :require
  (check-group "overloading by mode")
  (check= (define-test-m) '(on base))
  (set! define-test-flag #f)
  (check= (define-test-dyn) 'normal)
  (check= (define-test-mr 1) 'base)
  (set! define-test-flag #t)
  (check= (define-test-dyn) 'flagged)
  (check= (define-test-mr 1) 'flagged-number)
  (check= (define-test-mr 'a) 'base)
  (set! define-test-flag #f))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Lazy definitions
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (test-lazy)
  ;; init-texmacs.scm declares cas->stree with lazy-define; forcing it
  ;; loads (utils cas cas-out), whose definition overloads the stub
  (check-group "lazy-define")
  (lazy-define-force 'cas->stree)
  (check-true (in? '(utils cas cas-out)
                   (ahash-ref tm-defined-module 'cas->stree)))
  (check= (length (procedure-sources cas->stree)) 2)
  (check-true (pair? (cas->stree '(+ a b))))
  ;; forcing it again does nothing
  (lazy-define-force 'cas->stree)
  (check= (length (procedure-sources cas->stree)) 2)
  ;; a name which is defined already is left alone
  (eval '(lazy-define (check define-test-nowhere) define-test-f)
        (current-module))
  (check= (length (procedure-sources define-test-f)) 3)
  (check= (define-test-f 1) '(integer 1))
  ;; a new name gets a stub, a tm-define of any number of arguments
  (eval '(lazy-define (check define-test-nowhere) define-test-lazy)
        (current-module))
  (check-true (procedure? define-test-lazy))
  (check= (length (procedure-sources define-test-lazy)) 1)
  (check= (cadar (procedure-sources define-test-lazy)) 'args)
  ;; a stub whose module does not define the name raises an error rather
  ;; than calling itself again
  (eval '(lazy-define (check check-lib) define-test-missing) (current-module))
  (check-error (define-test-missing) 'texmacs-error)
  ;; a stub kept as a value (as the :function of a converter) and called
  ;; after the name was defined calls the definition
  (eval '(lazy-define (check check-lib) define-test-saved) (current-module))
  (let ((saved (eval 'define-test-saved (current-module))))
    (eval '(tm-define (define-test-saved x) (list 'saved x)) (current-module))
    (check-false (eq? saved (eval 'define-test-saved (current-module))))
    (check= (saved 1) '(saved 1))
    (check= ((eval 'define-test-saved (current-module)) 2) '(saved 2)))
  ;; options apply to the stubs
  (eval '(lazy-define (check define-test-nowhere)
           (:interactive #t) define-test-lazy-opt)
        (current-module))
  (check-true (procedure? define-test-lazy-opt))
  (check= (property 'define-test-lazy-opt :interactive) '(#t)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Modules
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; texmacs-module switches the current module, so it is evaluated here
;; and the current module is restored afterwards
(define (define-test-make-module form)
  (let ((here (current-module)))
    (eval form here)
    (set-current-module here)))

(define (test-modules)
  (check-group "provide-public and define-public")
  ;; provide-public only defines names which are not defined yet
  (check= (define-test-pp) 1)
  (check= define-test-pv 10)
  (check= (car '(1 2)) 1)
  (check= (define-test-pub) 'pub)
  ;; (the module of this file, not the current one: when the suite runs,
  ;; the current module is the one which called it)
  (if (s7-scheme?)
      (check-true (memq 'define-test-pub
                        ((resolve-module '(check define-test)) '*exports*)))
      (check-true (module-defined?
                   (module-public-interface
                    (resolve-module '(check define-test)))
                   'define-test-pub)))
  ;; S7 modules see everything in the rootlet, where the public names are
  ;; published, and :use is not enforced (see src/docs/s7); the same for
  ;; femtolisp, which has one global environment, and for Chez, whose
  ;; modules are compiled ahead of time and cannot be made at run time
  (when (not (or (s7-scheme?) (femtolisp-scheme?) (chez-scheme?)))
    (test-texmacs-module)))

(define (test-texmacs-module)
  (check-group "texmacs-module")
  (define-test-make-module
    '(texmacs-module (check define-test-mod-a) (:use (check check-lib))))
  (define-test-make-module
    '(texmacs-module (check define-test-mod-b)))
  (let ((a (resolve-module '(check define-test-mod-a)))
        (b (resolve-module '(check define-test-mod-b))))
    ;; :use imports the public macros of check-lib; every module sees
    ;; texmacs-user and so the kernel and the tm-defined functions
    (check-true (module-defined? a 'check=))
    (check-false (module-defined? b 'check=))
    (check-true (module-defined? b 'tm-define))
    (check-true (module-defined? b 'check-suite))
    ;; define-public exports, define does not
    (eval '(define-public (define-test-mod-f) 42) a)
    (eval '(define (define-test-mod-private) 43) a)
    (check-true (module-defined? (module-public-interface a)
                                 'define-test-mod-f))
    (check-false (module-defined? (module-public-interface a)
                                  'define-test-mod-private))
    (check-false (module-defined? b 'define-test-mod-f))
    (check-false (defined? 'define-test-mod-f))
    ;; :inherit uses a module and exports its public names again
    (define-test-make-module
      '(texmacs-module (check define-test-mod-c)
         (:inherit (check define-test-mod-a))))
    (let ((c (resolve-module '(check define-test-mod-c))))
      (check-true (module-defined? (module-public-interface c)
                                   'define-test-mod-f))
      (check= (eval '(define-test-mod-f) c) 42))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The compiled modules of Chez
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Chez compiles the modules listed in src/Scheme/Chez/compile-inventory.scm;
;; it loads another module from its source, in the one environment of the
;; tm-defined names, so that the private definitions of the module are
;; replaced by a tm-define of the same name in a module loaded after it (the
;; sort-entries of text/doc-navigate.scm by that of client/client-tmfs.scm)
(define chez-uncompiled-allowed
  ;; (the modules of the other Schemes)
  '("kernel/boot/boot-s7-test.scm" "kernel/boot/compat-femtolisp.scm"
    "kernel/boot/compat-s7-test.scm" "kernel/boot/compat-s7.scm"))

(define (module-header? s)
  ;; does a line of @s start with (texmacs-module and a space or a newline?
  (let loop ((i 0))
    (with j (string-search-forwards "(texmacs-module" i s)
      (and (>= j 0)
           (or (and (or (== j 0) (== (string-ref s (- j 1)) #\newline))
                    (< (+ j 15) (string-length s))
                    (char-whitespace? (string-ref s (+ j 15))))
               (loop (+ j 1)))))))

(define (progs-module-files dir rel)
  ;; the files of @dir (with the name @rel under progs) which are modules
  (append-map
    (lambda (u)
      (let* ((name (url->string (url-tail u)))
             (r (if (== rel "") name (string-append rel "/" name))))
        (cond ((url-directory? u)
               (if (in? name '("." "..")) '() (progs-module-files u r)))
              ((and (string-ends? name ".scm") (module-header? (string-load u)))
               (list r))
              (else '()))))
    (url-read-directory dir "*")))

(define (chez-compiled? rel)
  ;; the compiled file of the module of @rel (progs/a/b.scm: (a b))
  (with which (map string->symbol
                   (string-tokenize-by-char (string-drop-right rel 4) #\/))
    ((eval 'module-so-file) which)))

(define (test-chez-compiled)
  (check-group "the compiled modules of Chez")
  (check= (list-filter (progs-module-files (url-unix "$TEXMACS_PATH" "progs")
                                           "")
                       (lambda (rel)
                         (and (nin? rel chez-uncompiled-allowed)
                              (not (chez-compiled? rel)))))
          '()))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The private names of the modules of the plug-ins
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; r-edit (plug-in r) and mmx-indent (plug-in mathemagix) both define the
;; private helpers standard-indent? and reference-row-bis, with different
;; indenters. Each module keeps its own: on Chez, the modules of the
;; plug-ins are loaded from source, whose plain definitions were global, so
;; that the module loaded last replaced the helpers of the other (#1079).
;; (femtolisp has one global environment for all the modules: left out)

(define (plugin-private m name)
  ;; the private name of the module m, loaded by resolve-module
  (module-ref (resolve-module m) name))

(define (plugin-reference-rows m lines)
  ;; reference-row-bis of m for the rows after the first, with lines as the
  ;; rows of the program
  (with n (length lines)
    (with-global program-row (lambda (r) (and (>= r 0) (< r n) (list-ref lines r)))
      (map (plugin-private m 'reference-row-bis) (cdr (iota n))))))

;; Chez: the private names of a module loaded from source behave as on Guile
;; and s7 (the audit of #1079): before its definition a name is the global
;; one, defined? and eval in the module see the private names, a private
;; procedure keeps its name, a name declared by lazy-define stays global
;; also when lazy-define-force loads the module, and so do the names of the
;; functions which a macro calls
(define source-module-lines
  '("(texmacs-module (define-test-src))"
    "(define original-string-upcase string-upcase)"
    "(define (string-upcase s) (string-append \"<\" (original-string-upcase s) \">\"))"
    "(define (dts-up) (string-upcase \"a\"))"
    "(define (dts-q) 1)"
    "(define dts-seen (defined? 'dts-q))"
    "(define dts-eval (eval '(dts-q) (current-module)))"
    "(define (dts-even? n) (if (= n 0) #t (dts-odd? (- n 1))))"
    "(define (dts-odd? n) (if (= n 0) #f (dts-even? (- n 1))))"
    "(define (dts-lazy) 'lazy)"
    "(define (dts-wrap-helper x) (list 'wrapped x))"
    "(define (dts-build x) `(dts-wrap-helper ,x))"
    "(define-macro (dts-wrap x) (dts-build x))"
    "(define dts-wrapped (dts-wrap 5))"
    "(define dts-lam (lambda (x) x))"
    "(define (dts-use-time) (time 5))"
    "(define (time x) (* x 2))"
    "(define (dts-late) 'late)"
    "(define (dts-h4 x) (* x 10))"
    "(tm-define (dts-build4 x) `(dts-h4 ,x))"
    "(define-macro (dts-mac4 x) (dts-build4 x))"
    "(define dts-use4 (dts-mac4 4))"
    "(define (in-dts-priv?) #t)"
    "(texmacs-modes (in-dts% #t in-dts-priv%))"
    "(define dts-mode (in-dts?))"
    "(define dts-cl (case-lambda ((x) x) ((x y) y)))"
    "(define dts-ev (eval 'dts-use4))"))

(define (test-source-module)
  (check-group "a module loaded from source (Chez)")
  (let* ((dir (url-append (url-temp-dir) "define-test"))
         (f (url-append dir "define-test-src.scm"))
         (m '(define-test-src))
         (private (lambda (name) (module-ref m name))))
    (system-mkdir dir)
    (string-save (string-append (string-recompose source-module-lines "\n") "\n") f)
    (eval '(lazy-define (define-test-src) dts-lazy))
    (lazy-define-force 'dts-lazy)
    ((eval 'tm-load-file) (url->system f) #t)
    (check= ((private 'dts-up)) "<A>")
    (check= (string-upcase "a") "A")
    (check= (private 'dts-seen) #t)
    (check= (private 'dts-eval) 1)
    (check= ((private 'dts-even?) 10) #t)
    (check= (procedure-name (private 'dts-even?)) 'dts-even?)
    (check-false (defined? 'dts-even?))
    (check= (eval '(dts-lazy)) 'lazy)
    ;; (a function which builds the expansion of a macro: its names stay
    ;; global, as those of the macro)
    (check= (private 'dts-wrapped) '(wrapped 5))
    (check= (procedure-name (private 'dts-lam)) 'dts-lam)
    ;; a private name which is a keyword elsewhere (time of Chez), used
    ;; before its definition
    (check= ((private 'dts-use-time)) 10)
    ;; a lazy-define of a private name after the module was loaded
    (eval '(lazy-define (define-test-src) dts-late))
    (check= (eval '(dts-late)) 'late)
    ;; names which a macro puts in a form: a tm-define which builds the
    ;; expansion of a macro, a predicate of texmacs-modes
    (check= (private 'dts-use4) 40)
    (check= (private 'dts-mode) #t)
    (check= (procedure-name (private 'dts-cl)) 'dts-cl)
    ;; eval while the module is loaded, as on Guile in the current module
    (check= (private 'dts-ev) 40)
    (system-remove f)))

;; Chez: user modules loaded from source, each with an environment of its
;; own, as on Guile and s7: the definitions made by a macro or by eval while
;; the module is loaded, and those of a file it loads, are its own, and the
;; file sees its private names. Each case is loaded twice, as two modules
;; which define the same names.
(define (user-module-lines what v extra)
  (cond ((== what "mac")
         ;; a definition made by a macro of the module, of a new name and of
         ;; a name which the module also defines
         (list "(define-macro (dtu-def name val) `(define ,name ,val))"
               (string-append "(dtu-def dtu-mac '" v ")")
               "(define (dtu-mac-of) dtu-mac)"
               "(define dtu-mac2 #f)"
               (string-append "(dtu-def dtu-mac2 '" v ")")
               "(define (dtu-mac2-of) dtu-mac2)"))
        ((== what "ev")
         ;; a definition made by eval while the module is loaded
         (list (string-append "(eval '(define dtu-ev '" v "))")
               "(define (dtu-ev-of) dtu-ev)"
               "(define dtu-ev2 #f)"
               (string-append "(eval '(define dtu-ev2 '" v "))")
               "(define (dtu-ev2-of) dtu-ev2)"
               ;; (a name used before its definition in the same eval)
               (string-append "(eval '(begin (define (dtu-e1) (dtu-e2))"
                              " (define (dtu-e2) '" v ")))")
               "(define (dtu-e1-of) (dtu-e1))"))
        ((== what "prim")
         ;; variables of Chez which the module redefines: its own uses,
         ;; not the code of the syntax of Chez (append of quasiquote, void
         ;; of define)
         (list (string-append "(define (append . l) '" v ")")
               "(define (void) 'my-void)"
               "(define (dtu-app) (append '(1) '(2)))"
               "(define (dtu-qq x) `(q ,@x r))"
               "(define dtu-after 1)"))
        ((== what "late")
         ;; a name used before a macro defines it, a macro which defines a
         ;; gensym, a macro of an eval whose body calls a private helper
         (list "(define (dtu-use-later) (dtu-mx))"
               "(define-macro (dtu-defthing name val) `(define (,name) ,val))"
               (string-append "(dtu-defthing dtu-mx '" v ")")
               "(define dtu-later (dtu-use-later))"
               (string-append "(define-macro (dtu-counter name) (let ((c (gensym)))"
                              " `(begin (define ,c 0) (define (,name)"
                              " (set! ,c (+ ,c 1)) ,c))))")
               "(dtu-counter dtu-ctr)"
               "(define dtu-count (begin (dtu-ctr) (dtu-ctr)))"
               (string-append "(define (dtu-helper) '" v ")")
               "(eval '(define-macro (dtu-hm) (list 'quote (dtu-helper))))"
               "(define dtu-hm-val (dtu-hm))"
               ;; (a set! of a name which an eval defines later)
               "(define (dtu-init!) (set! dtu-late 5))"
               "(eval '(define dtu-late 0))"
               "(dtu-init!)"
               "(define dtu-late-val dtu-late)"
               ;; (functions compiled before an eval or a macro defines a
               ;; name which is also global, called after: the module's own,
               ;; as Guile looks it up at the first call)
               "(define (dtu-sh-f) (dtu-sh-glob))"
               "(define (dtu-sh-g) (dtu-sh-glob2))"
               (string-append "(eval '(define (dtu-sh-glob) '" v "))")
               "(define-macro (dtu-sh-def name val) `(define (,name) ,val))"
               (string-append "(dtu-sh-def dtu-sh-glob2 '" v ")")
               ;; (a private name never defined: the error names it)
               "(define (dtu-err) (dtu-never))"
               "(if #f (define (dtu-never) 1))"
               ;; (a set! and a reference of a name, both decided at their
               ;; first call: the same variable)
               "(define (dtu-sget) dtu-sv)"
               "(define (dtu-sput! v) (set! dtu-sv v))"
               "(dtu-sput! 1)"
               "(define dtu-sfirst (dtu-sget))"
               "(eval '(define dtu-sv 0))"
               "(dtu-sput! 2)"
               "(define dtu-ssecond (dtu-sget))"
               ;; (a private name never defined: module-ref gives the
               ;; global one)
               "(if #f (define dtu-gx 1))"
               ;; (a macro whose body uses a macro defined after it)
               "(define-macro (dtu-m1 x) `(quote ,(dtu-m2 x)))"
               "(define-macro (dtu-m2 y) `(list 'wrapped ,y))"
               "(define dtu-mm (dtu-m1 1))"))
        ((== what "nopriv")
         ;; a module without plain definitions, whose helper an eval
         ;; defines after its use
         (list "(tm-define (dtu-np-pub) (dtu-np-helper))"
               (string-append "(eval '(define (dtu-np-helper) '" v "))")))
        ((== what "plugin")
         ;; the init file of a plug-in, initialized while the module is
         ;; loaded, defines global names
         (list "(define dtu-r (begin (reinit-plugin-single \"r\") 'done))"))
        (else
         ;; a file loaded by the module, which defines dtu-extra
         (list (string-append "(define dtu-private '" v ")")
               "(define (dtu-use-eg0) (dtu-extra-glob))"
               (string-append "(load " (object->string extra) ")")
               "(define dtu-loaded (dtu-extra))"
               "(define dtu-loaded-mac dtu-xm-val)"
               ;; (a file which is not a .scm, read by Chez)
               (string-append "(load " (object->string
                                         (string-append extra ".ss")) ")")
               "(define dtu-ss-val dtu-ss)"))))

(define (test-source-user-modules)
  (check-group "user modules loaded from source (Chez)")
  (let* ((dir (url-append (url-temp-dir) "define-test"))
         (load-module
          (lambda (what v)
            (let* ((name (string-append "define-test-u" v "-" what))
                   (f (url-append dir (string-append name ".scm")))
                   (x (url-append dir (string-append name "-extra.scm")))
                   (lines (cons (string-append "(texmacs-module (" name "))")
                                (user-module-lines what v (url->system x)))))
              ;; (names used before their definitions, a macro which uses
              ;; a definition of the file)
              (string-save
               (string-append
                "(define (dtu-extra) (list dtu-private (dtu-extra-late)))\n"
                "(define (dtu-extra-late) 'extra)\n"
                "(define dtu-xs '(1 2))\n"
                "(define-macro (dtu-xm) `(quote ,dtu-xs))\n"
                "(define dtu-xm-val (dtu-xm))\n"
                "(define (dtu-extra-glob) (list 'mine dtu-private))\n")
               x)
              (string-save "(define dtu-ss (list 'ss dtu-private))\n"
                           (url-glue x ".ss"))
              (string-save (string-append (string-recompose lines "\n") "\n") f)
              ((eval 'tm-load-file) (url->system f) #t)
              (system-remove f)
              (system-remove x)
              (system-remove (url-glue x ".ss"))
              (list (string->symbol name)))))
         (call (lambda (m name) ((module-ref m name)))))
    (system-mkdir dir)
    ;; (globals which the modules also define, late)
    (eval '(define (dtu-extra-glob) 'global))
    (eval '(define (dtu-sh-glob) 'global))
    (eval '(define (dtu-sh-glob2) 'global))
    (eval '(define dtu-sv 'global))
    (eval '(define dtu-gx 'global))
    (with ms (map (lambda (v) (load-module "mac" v)) '("a" "b"))
      (for-each (lambda (m v)
                  (check= (call m 'dtu-mac-of) v)
                  (check= (call m 'dtu-mac2-of) v))
                ms '(a b)))
    (with ms (map (lambda (v) (load-module "ev" v)) '("a" "b"))
      (for-each (lambda (m v)
                  (check= (call m 'dtu-ev-of) v)
                  (check= (call m 'dtu-ev2-of) v)
                  (check= (call m 'dtu-e1-of) v))
                ms '(a b)))
    (with ms (map (lambda (v) (load-module "load" v)) '("a" "b"))
      (for-each (lambda (m v)
                  (check= (module-ref m 'dtu-loaded) (list v 'extra))
                  (check= (module-ref m 'dtu-loaded-mac) '(1 2))
                  (check= (module-ref m 'dtu-ss-val) (list 'ss v))
                  (check= (call m 'dtu-use-eg0) (list 'mine v)))
                ms '(a b)))
    (with ms (map (lambda (v) (load-module "late" v)) '("a" "b"))
      (for-each (lambda (m v)
                  (check= (module-ref m 'dtu-later) v)
                  (check= (module-ref m 'dtu-count) 2)
                  (check= (module-ref m 'dtu-hm-val) v)
                  (check= (module-ref m 'dtu-late-val) 5)
                  (check= (call m 'dtu-sh-f) v)
                  (check= (call m 'dtu-sh-g) v)
                  (check= (module-ref m 'dtu-ssecond) 2)
                  (check= (module-ref m 'dtu-gx) 'global)
                  (check= (module-ref m 'dtu-mm) '(wrapped 1))
                  (check-false
                   (string-contains?
                    (catch #t (lambda () (call m 'dtu-err) "")
                      (lambda args (object->string args)))
                    "define-test-u")))
                ms '(a b)))
    (check= (eval '(dtu-sh-glob)) 'global)
    ;; a module loaded again, where a private name became a tm-define
    (let ((f (url-append dir "define-test-ur.scm")))
      (string-save (string-append "(texmacs-module (define-test-ur))\n"
                                  "(define (dtu-rh) 'private)\n"
                                  "(tm-define (dtu-rcall) (dtu-rh))\n"
                                  "(define (dtu-rf) (dtu-rg))\n"
                                  "(define (dtu-rg) 'old)\n"
                                  "(tm-define (dtu-rkeep) (dtu-rf))\n") f)
      ((eval 'tm-load-file) (url->system f) #t)
      (check= (eval '(dtu-rcall)) 'private)
      (string-save (string-append "(texmacs-module (define-test-ur))\n"
                                  "(tm-define (dtu-rh) 'global)\n"
                                  "(tm-define (dtu-rcall) (dtu-rh))\n") f)
      ((eval 'tm-load-file) (url->system f) #t)
      (check= (eval '(dtu-rcall)) 'global)
      ;; (a function of the old source, not called yet, keeps its helpers)
      (check= (eval '(dtu-rkeep)) 'old)
      (system-remove f))
    (check= (eval '(dtu-sh-glob2)) 'global)
    (load-module "nopriv" "a")
    (check= (eval '(dtu-np-pub)) 'a)
    (check-false (defined? 'dtu-late))
    (with ms (map (lambda (v) (load-module "prim" v)) '("a" "b"))
      (for-each (lambda (m v)
                  (check= (call m 'dtu-app) v)
                  (check= ((module-ref m 'dtu-qq) '(1)) '(q 1 r))
                  (check= (module-ref m 'dtu-after) 1))
                ms '(a b)))
    (check= (append '(1) '(2)) '(1 2))
    (when (url-exists? (url-unix "$TEXMACS_PATH" "plugins/r/progs/init-r.scm"))
      (with m (load-module "plugin" "a")
        (check= (module-ref m 'dtu-r) 'done)
        ;; (not a private name of the module)
        (check-true (defined? 'r-serialize))
        (check-true (eq? (module-ref m 'r-serialize) (eval 'r-serialize)))))
    (check-false (defined? 'dtu-mac))
    (check-false (defined? 'dtu-mac2))
    (check-false (defined? 'dtu-ev))
    (check-false (defined? 'dtu-extra))
    (check-false (defined? 'dtu-private))))

(define (run-source-user-modules)
  (with r (check-run test-source-user-modules)
    (when (and (pair? r) (== (car r) 'error))
      (check-report #f "the group" (object->string r)))))

(define (run-plugin-privates)
  ;; an error is a failure
  (with r (check-run test-plugin-privates)
    (when (and (pair? r) (== (car r) 'error))
      (check-report #f "the group" (object->string r)))))

(define (run-source-module)
  (with r (check-run test-source-module)
    (when (and (pair? r) (== (car r) 'error))
      (check-report #f "the group" (object->string r)))))

(define (test-plugin-privates)
  (check-group "the private names of the modules of the plug-ins")
  (when (and (url-exists? (url-unix "$TEXMACS_PATH" "plugins/r/progs/r-edit.scm"))
             (url-exists? (url-unix "$TEXMACS_PATH"
                                    "plugins/mathemagix/progs/mmx-indent.scm")))
    (let ((mmx '(mmx-indent)) (r '(r-edit)))
      ;; (mmx-indent first: r-edit, loaded after it, replaced its helpers)
      (resolve-module mmx)
      (resolve-module r)
      (check= ((plugin-private mmx 'standard-indent?) "x :=") #t)
      (check= ((plugin-private mmx 'standard-indent?) "x <-") #f)
      (check= ((plugin-private r 'standard-indent?) "x <-") #t)
      (check= ((plugin-private r 'standard-indent?) "x :=") #f)
      ;; the other private functions of each module call its own helper
      (check= (plugin-reference-rows mmx '("x :=" "y <-" "z")) '(0 2))
      (check= (plugin-reference-rows r '("x :=" "y <-" "z")) '(1 1))
      ;; and they are not global (on Chez the names of the modules loaded
      ;; from source; Guile and s7 keep them in their modules)
      (when (chez-scheme?)
        (check-false (defined? 'standard-indent?))
        (check-false (defined? 'reference-row-bis))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The suite
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Delayed commands
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Without a window the delayed commands never run, and the change time
;; and idle time do not advance: the test calls the command which delayed
;; schedules itself, with its own change and idle times. The command
;; returns the delay before it is called again, or #t when it is done.
;;
;; exec-delayed-pause, change-time and idle-time are glue functions, which
;; with-global replaces. With S7 a function which calls a glue function keeps
;; calling the C++ function after such a replacement, but not the code which
;; comes from a macro (here delayed), which S7 expands when it runs it.

(define delayed-change 0)
(define delayed-idle 0)
(define delayed-runs 0)

(define (delayed-command)
  (let ((cmd #f))
    (with-global exec-delayed-pause (lambda (c) (set! cmd c))
      (delayed
        (:refresh 100)
        (set! delayed-runs (+ delayed-runs 1))))
    cmd))

(define (test-delayed)
  (check-group "delayed :refresh")
  (with-global change-time (lambda () delayed-change)
    (with-global idle-time (lambda () delayed-idle)
      (let ((cmd (delayed-command)))
        (set! delayed-runs 0)
        ;; the body waits until the user has been idle for 100 ms
        (set! delayed-idle 30)
        (check= (cmd) 70)
        (check= delayed-runs 0)
        (set! delayed-idle 150)
        (check= (cmd) #t)
        (check= delayed-runs 1)))))

;; lazy-initialize registers the module in the pending list of tm-modes, and
;; the delayed command which loads it removes it from there: the macro expands
;; in other modules, which set! the variables of tm-modes (with S7, before its
;; patch 0006, the command removed it from another variable of the same name)
(define (lazy-pending)
  (length (eval 'lazy-initialize-pending
                (resolve-module '(kernel texmacs tm-modes)))))

(define (test-lazy-initialize)
  (check-group "lazy-initialize")
  (let ((cmd #f)
        (n (lazy-pending)))
    (with-global exec-delayed-pause (lambda (c) (set! cmd c))
      (with-global idle-time (lambda () 10000)
        (lazy-initialize (check check-lib) #f)
        (check= (lazy-pending) (+ n 1))
        (check-true (procedure? cmd))
        (check= (and (procedure? cmd) (cmd)) #t)
        (check= (lazy-pending) n)))))

;; the remote control mode is toggled with a set! from another module than the
;; one of its flag
(define (test-remote-control-mode)
  (check-group "remote control mode")
  (let ((old (remote-control-mode?)))
    (toggle-remote-control-mode)
    (check= (remote-control-mode?) (not old))
    (toggle-remote-control-mode)
    (check= (remote-control-mode?) old)))

(tm-define (define-test-failures)
  (check-suite "tm-define")
  (test-overloading)
  (test-former)
  (test-properties)
  (test-bookkeeping)
  (test-contexts)
  (test-macros)
  (test-modes)
  (test-lazy)
  (test-modules)
  (when (chez-scheme?)
    (test-chez-compiled) (run-source-module) (run-source-user-modules))
  (when (not (femtolisp-scheme?))
    (run-plugin-privates))
  (test-delayed)
  (test-lazy-initialize)
  (test-remote-control-mode)
  (check-end))
