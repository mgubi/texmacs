
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; MODULE      : tm-define.scm
;; DESCRIPTION : Macros for defining TeXmacs functions
;; COPYRIGHT   : (C) 1999  Joris van der Hoeven
;;
;; This software falls under the GNU general public license version 3 or later.
;; It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
;; in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(texmacs-module (kernel texmacs tm-define))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Contextual overloading
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-public (ctx-add-condition l kind opt)
  ;;(display* "add condition " l ", " opt "\n")
  (append l (list opt)))

(define-public (ctx-insert ctx data conds)
  ;;(display* "insert " ctx ", " data ", " conds "\n")
  (cons (cons conds data) (or ctx '())))

(define-public (ctx-find ctx conds)
  ;;(display* "find " ctx ", " conds "\n")
  (cond ((or (not ctx) (null? ctx)) #f)
        ((== (caar ctx) conds) (cdar ctx))
        (else (ctx-find (cdr ctx) conds))))

(define-public (ctx-remove ctx conds)
  ;;(display* "remove " ctx ", " conds "\n")
  (cond ((or (not ctx) (null? ctx)) '())
        ((== (caar ctx) conds) (ctx-remove (cdr ctx) conds))
        (else (cons (car ctx) (ctx-remove (cdr ctx) conds)))))

(define (and-apply l args)
  (or (null? l)
      (and (apply (car l) (or args '()))
           (and-apply (cdr l) args))))

(define-public (ctx-resolve ctx args)
  ;;(display* "resolve " ctx ", " args "\n")
  (cond ((or (not ctx) (null? ctx)) #f)
        ((and-apply (caar ctx) args) (cdar ctx))
        (else (ctx-resolve (cdr ctx) args))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Global variables and subroutines
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-public tm-defined-table (make-ahash-table))
(define-public tm-defined-name (make-ahash-table))
(define-public tm-defined-module (make-ahash-table))
(define-public define-option-table (make-hash-table 100))

(define-public cur-conds '())

(define cur-props-table (make-ahash-table))
(define cur-props '())

(define (ca*r x) (if (pair? x) (ca*r (car x)) x))
(define (ca*adr x) (ca*r (cadr x)))

(define (lambda* head body)
  (if (pair? head)
      (lambda* (car head) `((lambda ,(cdr head) ,@body)))
      (car body)))

(define (listify args)
  (if (pair? args)
      (cons (car args) (listify (cdr args)))
      (list args)))

(define (apply* fun head)
  (cond ((list? head)
         `(,(apply* fun (car head)) ,@(cdr head)))
        ((pair? head)
         `(apply ,(apply* fun (car head)) (cons* ,@(listify (cdr head)))))
        (else fun)))

(define (and* conds)
  (if (list-1? conds) (car conds) `(and ,@conds)))

(define (begin* conds)
  (if (list-1? conds) (car conds) `(begin ,@conds)))

(if (s7-scheme?)
    ;; as with Guile, the name s7 knows (a named procedure prints as its
    ;; name, others as #<...>), else the name given by tm-define
    (define-public (procedure-name fun)
      (and (procedure? fun)
           (let ((s (object->string fun)))
             (if (and (> (string-length s) 0)
                      (not (char=? (string-ref s 0) #\#)))
                 (string->symbol s)
                 (ahash-ref tm-defined-name fun)))))
    (let ((old-procedure-name procedure-name))
      (set! procedure-name
            (lambda (fun)
              (and (procedure? fun)
                   (or (old-procedure-name fun)
                       (ahash-ref tm-defined-name fun)))))))

(define-public (procedure-symbol-name fun)
  (cond ((symbol? fun) fun)
        ((string? fun) (string->symbol fun))
        ((and (procedure? fun) (ahash-ref tm-defined-name fun))
         (ahash-ref tm-defined-name fun))
        ((and (procedure? fun) (not (s7-scheme?)))
         (procedure-name fun))
        ((procedure? fun)
         ;; s7 prints named procedures as their name, others as #<...>
         (let ((s (object->string fun)))
           (and (> (string-length s) 0)
                (not (char=? (string-ref s 0) #\#))
                (string->symbol s))))
        (else #f)))

(define-public (procedure-string-name fun)
  (and-with name (procedure-symbol-name fun)
    (symbol->string name)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Overloading
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define cur-cond-kinds '())

(define (ctx-add-condition! kind opt)
  (set! cur-cond-kinds (append cur-cond-kinds (list kind)))
  (set! cur-conds (ctx-add-condition cur-conds kind opt)))

(define (define-option-mode opt decl)
  (ctx-add-condition! 0 (car opt))
  decl)

(define-public (predicate-option? x)
  (or (and (symbol? x) (string-ends? (symbol->string x) "?"))
      (and (pair? x) (== (car x) 'lambda))))

(define (define-option-match opt decl)
  (cond ((predicate-option? opt) (ctx-add-condition! 3 opt))
        ((and (pair? opt) (null? (cdr opt))
              (predicate-option? (car opt))
              (list? (cadr decl)) (= (length (cadr decl)) 3))
         (ctx-add-condition! 3 (car opt)))
        (else (ctx-add-condition! 3 `(lambda args (match? args ',opt)))))
  decl)

(define (define-option-require opt decl)
  (define-option-match
    `(lambda ,(cdadr decl) ,(car opt))
    decl))

(define (define-option-applicable opt decl)
  (with prop `(',(ca*adr decl) :applicable (list (lambda args ,@opt)))
    (set! cur-props (cons prop cur-props))
    ;;(define-option-require opt decl)
    decl))

(ahash-set! define-option-table :mode define-option-mode)
(ahash-set! define-option-table :require define-option-require)
(ahash-set! define-option-table :applicable define-option-applicable)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Properties of overloaded functions
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-public (property-set! var prop what conds)
  "Associate a property to a function symbol under conditions"
  (let* ((key (cons var prop)))
    (ahash-set! cur-props-table key
                (ctx-insert (ahash-ref cur-props-table key) what conds))))

(define-public (property var prop)
  "Retrieve a property of a function symbol"
  (if (procedure? var) (set! var (procedure-symbol-name var)))
  (let* ((key (cons var prop)))
    (ctx-resolve (ahash-ref cur-props-table key) #f)))

(define (argument-free-conds)
  ;; the conditions which do not depend on the arguments of the function
  ;; (modes, of kind 0), under which its properties are stored
  (let loop ((l cur-conds) (k cur-cond-kinds))
    (cond ((or (null? l) (null? k)) '())
          ((>= (car k) 2) (loop (cdr l) (cdr k)))
          (else (cons (car l) (loop (cdr l) (cdr k)))))))

(define (property-rewrite l)
  `(property-set! ,@l (list ,@(argument-free-conds))))

(define ((define-property . l) opt decl)
  (for (which l)
    (set! cur-props (cons `(',(ca*adr decl) ,which ',opt) cur-props)))
  decl)

(define ((define-property* which) opt decl)
  (set! cur-props (cons `(',(ca*adr decl) ,which (list ,@opt)) cur-props))
  decl)

(define (compute-arguments decl)
  (cond ((pair? (cadr decl)) (cdadr decl))
        ((and (pair? (caddr decl)) (== (caaddr decl) 'lambda))
         (cadr (caddr decl)))
        (else
         (texmacs-error "compute-arguments" "Bad argument documentation"))))

(define (define-option-argument opt decl)
  (let* ((var (ca*adr decl))
         (args (compute-arguments decl))
         (arg (list :argument (car opt))))
    (set! cur-props (cons `(',var :arguments ',args) cur-props))
    (set! cur-props (cons `(',var ',arg ',(cdr opt)) cur-props))
    decl))

(define (define-option-default opt decl)
  (let* ((var (ca*adr decl))
         (arg (list :default (car opt))))
    (set! cur-props (cons `(',var ',arg (lambda () ,@(cdr opt))) cur-props))
    decl))

(define (define-option-proposals opt decl)
  (let* ((var (ca*adr decl))
         (arg (list :proposals (car opt))))
    (set! cur-props (cons `(',var ',arg (lambda () ,@(cdr opt))) cur-props))
    decl))

(ahash-set! define-option-table :type (define-property :type))
(ahash-set! define-option-table :synopsis (define-property :synopsis))
(ahash-set! define-option-table :synopsis* (define-property :synopsis :synopsis*))
(ahash-set! define-option-table :returns (define-property :returns))
(ahash-set! define-option-table :note (define-property :note))
(ahash-set! define-option-table :argument define-option-argument)
(ahash-set! define-option-table :default define-option-default)
(ahash-set! define-option-table :proposals define-option-proposals)
(ahash-set! define-option-table :secure (define-property* :secure))
(ahash-set! define-option-table :check-mark (define-property* :check-mark))
(ahash-set! define-option-table :interactive (define-property* :interactive))
(ahash-set! define-option-table :balloon (define-property* :balloon))

(define-public (procedure-sources about)
  (or (and (procedure? about)
           (ahash-ref tm-defined-table (procedure-symbol-name about)))
      (and (procedure-source about)
           (list (procedure-source about)))))

(define-public (help about)
  ;; very provisional
  (cond ((property about :synopsis)
         (property about :synopsis))
        ((procedure-documentation about)
         (procedure-documentation about))
        (else #f)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Overloaded functions with properties
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (unlambda pred?)
  (if (func? pred? 'lambda)
      (caddr pred?)
      (list pred?)))

(define-public (tm-add-condition var head body)
  (if (null? cur-conds) body
      `((if ,(and* (map unlambda cur-conds))
            ,(begin* body)
            ,(apply* 'former head)))))

(define (tm-global-ref var)
  ;; expression for the value of the tm-defined var: on femtolisp, the global
  ;; one, also in a module which defines var privately
  (if (femtolisp-scheme?) `(top-level-value ',var) var))

(define (tm-defining-module-name)
  ;; expression for the name of the module in which a tm-define is expanded
  (if (or (s7-scheme?) (femtolisp-scheme?))
      '*module-name*
      '(module-name temp-module)))

(define (tm-define-overloaded-chez var nval)
  ;; Chez compiles each module ahead of time: the definition goes to the
  ;; interaction environment, which holds all the tm-defined names, and the
  ;; expansion does not depend on what was defined before it
  `(let* ((former (if (top-level-bound? ',var (interaction-environment))
                      (top-level-value ',var (interaction-environment))
                      (lambda args (noop))))
          (new-val ,(if (null? cur-conds)
                        nval
                        `(let ((former former)) ,nval))))
     (define-top-level-value ',var new-val (interaction-environment))
     (ahash-set! tm-defined-table ',var
                 (cons ',nval (or (ahash-ref tm-defined-table ',var) '())))
     (ahash-set! tm-defined-name new-val ',var)
     (ahash-set! tm-defined-module ',var
                 (cons (tm-current-module-name)
                       (or (ahash-ref tm-defined-module ',var) '())))
     ,@(map property-rewrite cur-props)))

(define-public-macro (tm-define-overloaded head . body)
  (let* ((var (ca*r head))
         (nbody (tm-add-condition var head body))
         (nval (lambda* head nbody)))
    (cond
     ((chez-scheme?) (tm-define-overloaded-chez var nval))
     ((ahash-ref tm-defined-table var)
        `(let ((former ,(tm-global-ref var)))
           ;;(if (== (length (ahash-ref tm-defined-table ',var)) 1)
           ;;    (display* "Overloaded " ',var "\n"))
           ;;(display* "Overloaded " ',var "\n")
           ;;(display* "   " ',nval "\n")
           ,@(cond ((s7-scheme?)
                    `((set! ,var ,nval)))
                   ((femtolisp-scheme?)
                    ;; a global definition, even when the module which
                    ;; overloads var has a private var
                    `((define-global! ',var ,nval)))
                   (else
                 `((set! temp-module ,(current-module))
                   (set! temp-value ,nval)
                   (set-current-module texmacs-user)
                   (set! ,var temp-value)
                   (set-current-module temp-module))))
           (ahash-set! tm-defined-table ',var
                       (cons ',nval (ahash-ref tm-defined-table ',var)))
           (ahash-set! tm-defined-name ,(tm-global-ref var) ',var)
	   (ahash-set! tm-defined-module ',var
		       (cons ,(tm-defining-module-name)
			     (ahash-ref tm-defined-module ',var)))
           ,@(map property-rewrite cur-props)))
     (else
        `(begin
           ;; the conditions are tested when the definition is expanded: in
           ;; S7, cur-conds as seen by the expanded code is not this one
           ,@(if (nnull? cur-conds)
                 `((display* "warning: conditional master routine " ',var "\n")
                   (display* "   " ',nval "\n"))
                 '())
           ;;(display* "Defined " ',var "\n")
           ;;(if (nnull? cur-conds) (display* "   " ',nval "\n"))
           ,@(cond ((s7-scheme?)
                 `((varlet (rootlet) ',var
                     ,(if (null? cur-conds) nval
                          (list 'let '((former (lambda args (noop)))) nval)))))
                   ((femtolisp-scheme?)
                 `((define-global! ',var
                     ,(if (null? cur-conds) nval
                          (list 'let '((former (lambda args (noop)))) nval)))))
                   (else
                 `((set! temp-module ,(current-module))
                   (set! temp-value
                         ,(if (null? cur-conds) nval
                              (list 'let '((former (lambda args (noop)))) nval)))
                   (set-current-module texmacs-user)
                   (define-public ,var temp-value)
                   (set-current-module temp-module))))
           (ahash-set! tm-defined-table ',var (list ',nval))
           (ahash-set! tm-defined-name ,(tm-global-ref var) ',var)
	   (ahash-set! tm-defined-module ',var
                       (list ,(tm-defining-module-name)))
           ,@(map property-rewrite cur-props))))))

(define-public (tm-thunk-with-source body)
  ;; the expression of a thunk running body, for the macros of menus and
  ;; keyboards; procedure-source gives the source of the thunk back to the
  ;; shortcuts and the help, which Chez does not keep by itself
  (if (chez-scheme?)
      `(source-record! (lambda () ,@body) '(lambda () ,@body))
      `(lambda () ,@body)))

(define-public (tm-define-sub head body)
  (if (and (pair? (car body)) (keyword? (caar body)))
      (let ((decl (tm-define-sub head (cdr body))))
        (if (not (ahash-ref define-option-table (caar body)))
            (texmacs-error "tm-define-sub" "unknown option ~S" (caar body)))
        ((ahash-ref define-option-table (caar body)) (cdar body) decl))
      (cons 'tm-define-overloaded (cons head body))))

(define-public-macro (tm-define head . body)
  (set! cur-conds '())
  (set! cur-cond-kinds '())
  (set! cur-props '())
  (tm-define-sub head body))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Overloaded macros with properties
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-public (tm-macroify head)
  (if (pair? head)
      (cons (tm-macroify (car head)) (cdr head))
      (string->symbol (string-append (symbol->string head) "$impl"))))

(define-public-macro (tm-define-macro head . body)
  (with macro-head (tm-macroify head)
    ;;(display* (ca*r head) "\n")
    ;;(display* "   " `(tm-define ,macro-head ,@body) "\n")
    ;;(display* "   " `(define-public-macro ,head
    ;;                   ,(apply* (ca*r macro-head) head)) "\n")
    ;; On s7, the macro is defined in the user module with eval and not
    ;; with-module: with-let would renumber the user module, which then
    ;; looks newer than the modules loaded before, and every lookup of a
    ;; kernel symbol from those modules would scan their whole environment
    (cond ((chez-scheme?)
        `(begin
           (tm-define ,macro-head ,@body)
           (define-top-level-syntax ',(ca*r head)
             (lambda (stx)
               (datum->syntax (car (syntax->list stx))
                 (apply ,(ca*r macro-head) (cdr (syntax->datum stx)))))
             (interaction-environment))))
          ((s7-scheme?)
        `(begin
           (tm-define ,macro-head ,@body)
           (eval '(define-public-macro ,head
                    ,(apply* (ca*r macro-head) head))
                 *texmacs-user-module*)))
          ((femtolisp-scheme?)
        `(begin
           (tm-define ,macro-head ,@body)
           (define-public-macro ,head
             ,(apply* (ca*r macro-head) head))))
          (else
        `(begin
           (tm-define ,macro-head ,@body)
           (set! temp-module ,(current-module))
           (set-current-module texmacs-user)
           (define-public-macro ,head
             ,(apply* (ca*r macro-head) head))
           (set-current-module temp-module))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Associating extra properties to existing function symbols
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-public (tm-property-sub head body)
  (if (null? body)
      (cons 'tm-property-overloaded (cons head body))
      (let ((decl (tm-property-sub head (cdr body))))
        ((ahash-ref define-option-table (caar body)) (cdar body) decl))))

(define-public-macro (tm-property head . body)
  (set! cur-conds '())
  (set! cur-cond-kinds '())
  (set! cur-props '())
  (tm-property-sub head body))

(define-public-macro (tm-property-overloaded head . body)
  `(begin
     ,@(map property-rewrite cur-props)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Lazy function declations
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define lazy-define-table (make-ahash-table))

(define-public (not-define-option? item)
  (not (and (pair? item) (keyword? (car item)))))

;; the stub of each name of lazy-define, as it was defined
(define lazy-stub-table (make-ahash-table))

(define-public (lazy-define-stub-set! name stub)
  (ahash-set! lazy-stub-table name stub))

(define-public (lazy-define-stub? name f)
  (eq? f (ahash-ref lazy-stub-table name)))

(define-public (lazy-define-add! module name)
  (let* ((old (ahash-ref lazy-define-table name))
         (new (if old (cons module old) (list module))))
    (ahash-set! lazy-define-table name new)))

(define (lazy-define-one-chez module opts name)
  ;; the stub is replaced when the module defines name; if it does not,
  ;; the stub would call itself
  ;; (tm-lazy-declare!: the module keeps name global when it is loaded from
  ;; source, see tm-eval-module in boot-chez.scm)
  `(when (begin (lazy-define-add! ',module ',name)
                ((top-level-value 'tm-lazy-declare!) ',module ',name)
                (not (defined? ',name)))
     (letrec ((stub #f))
       (tm-define (,name . args)
         ,@opts
         (unless (module-loaded? ',module)
           (resolve-module ',module))
         ;; (module-ref: also a private name of a module loaded from
         ;; source, when the lazy-define comes after it was loaded)
         (let ((r (module-ref ',module ',name #f)))
           (if (or (not r) (eq? r stub))
               (texmacs-error "lazy-define"
                              ,(string-append "Could not retrieve "
                                              (symbol->string name))))
           (apply r args)))
       (set! stub (top-level-value ',name (interaction-environment))))))

(define-public (lazy-define-one module opts name)
  ;; the module is recorded when the form is evaluated, not when it is
  ;; expanded (femtolisp expands (when #f (lazy-define ...)) when it
  ;; compiles it)
  (if (chez-scheme?) (lazy-define-one-chez module opts name)
  (with name-star (string->symbol (string-append (symbol->string name) "*"))
    `(when (begin (lazy-define-add! ',module ',name) (not (defined? ',name)))
       (tm-define (,name . args)
         ,@opts
         ;; loading the module redefines the name; if it does not, the name
         ;; is still bound to this stub, which must not call itself again.
         ;; The stub is compared with the one which was defined, not with
         ;; the binding when it is called: a stub which was kept as a value
         ;; (the :function of a converter) may be called after the module
         ;; was loaded, and then calls the definition of the module.
         (let* ((m (resolve-module ',module))
                (r ,(cond ((s7-scheme?)
                        `(m ',name))
                          ((femtolisp-scheme?)
                        `(module-ref m ',name #f))
                          (else
                        `(module-ref (module-ref texmacs-user
                                                 '%module-public-interface)
                                     ',name #f)))))
           (if (or (not r) (lazy-define-stub? ',name r))
               (texmacs-error "lazy-define"
                              ,(string-append "Could not retrieve "
                                              (symbol->string name))))
           (apply r args)))
       (lazy-define-stub-set! ',name ,name)))))

(define-public-macro (lazy-define module . names)
  (receive (opts real-names) (list-break names not-define-option?)
    `(begin
       ,@(map (lambda (name) (lazy-define-one module opts name))
              real-names))))

(define-public (lazy-define-force name)
  (if (procedure? name) (set! name (procedure-symbol-name name)))
  (let* ((im (ahash-ref lazy-define-table name))
         (modules (if im im '())))
    (ahash-remove! lazy-define-table name)
    (for-each module-provide modules)))
