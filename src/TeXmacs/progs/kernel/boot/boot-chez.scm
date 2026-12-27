(when (top-level-bound? '*boot-chez-loaded*)
  (display "WARNING: boot-chez.scm loaded more than once!\n"))
(define *boot-chez-loaded* #t)

;; `include' resolves included files against these directories
(eval-when (compile load eval)
  (let ((tm-path (getenv "TEXMACS_PATH")))
    (when (and tm-path (> (string-length tm-path) 0))
      (source-directories (cons (string-append tm-path "/progs/kernel/boot") (source-directories))))
    (source-directories (append (source-directories)
                                '("TeXmacs/progs/kernel/boot" "progs/kernel/boot" ".")))))

;;; ---------------------------------------------------------------------------
;;; Engine globals
;;;
;;; These must exist before anything else in this file runs.  The kernel
;;; caches them by symbol right after the load (marked [C++] below), and
;;; reap-blackboxes! -- installed as the collect-request handler a few forms
;;; down -- reads tm-blackbox-guardian, so a GC during this very file would
;;; otherwise raise "variable tm-blackbox-guardian is not bound".
;;; ---------------------------------------------------------------------------

;; [C++] the value of '(): the kernel calls tmscm_null() for every empty list
(define tmscm-null '())

;; [C++] guardian that collects the addresses of unreachable blackbox objects
(define tm-blackbox-guardian (make-guardian))

;; The environment every dynamically evaluated TeXmacs form lands in.
(define tm-user-env (interaction-environment))

;; [C++] root of the Scheme-object handle stack (src/Scheme/Scheme/object.cpp):
;; a pair whose car is the list of live handles.  object.cpp mutates the car.
(define object-stack '(()))

(define compilation-environment
  (if (top-level-bound? 'compilation-environment)
      compilation-environment
      (make-parameter (interaction-environment))))

;; --- Strings are byte strings ----------------------------------------------
;; As in Guile 1.8 and s7, a Scheme string holds bytes: one character per
;; byte, of code 0 to 255, whether the bytes are UTF-8 text, 8-bit Cork or
;; binary data.  The TeXmacs Scheme code is written for that (lengths and
;; offsets in bytes, Cork in documents, UTF-8 through explicit conversions).
;; Files, sources and the console are read and written byte for byte;
;; strings cross the glue as they are (string_to_tmscm, chez_tm.cpp).
(define tm-byte-transcoder
  (make-transcoder (latin-1-codec) (eol-style none) (error-handling-mode replace)))
(current-transcoder tm-byte-transcoder)
(let ((out (open-fd-output-port 1 (buffer-mode line) tm-byte-transcoder))
      (err (open-fd-output-port 2 (buffer-mode none) tm-byte-transcoder)))
  ;; the parameters of Chez, not the R6RS procedures without argument
  (for-each (lambda (name port)
              ((top-level-value name (scheme-environment)) port))
            '(current-output-port console-output-port
              current-error-port console-error-port)
            (list out out err err)))

;; A path which came from C++ as bytes, as Chez wants it for the system:
;; Chez encodes the path strings it hands to the system as UTF-8
(define (tm-os-path s)
  (if (and (string? s)
           (let loop ((i 0))
             (or (fx= i (string-length s))
                 (and (fx< (char->integer (string-ref s i)) 128)
                      (loop (fx+ i 1))))))
      s
      (guard (e (else s))
        (bytevector->string (string->cork-bytes s)
                            (make-transcoder (utf-8-codec) (eol-style none)
                                             (error-handling-mode raise))))))

;; The reader of the Guile-flavoured sources (Guile's lexical syntax, the
;; dialect tests folded), which the module compiler uses too
(include "chez-reader.scm")
(import (chez-reader))

;; Guile's primitive loader
(unless (top-level-bound? 'primitive-load)
  (define-top-level-value 'primitive-load
    (top-level-value 'load (scheme-environment))))

;; --- Guile eval/defined?/filter semantics ----------------------------------
;; Guile's eval accepts 1 argument (current module); R6RS eval requires 2.
(define primitive-eval (if (top-level-bound? 'primitive-eval) primitive-eval (top-level-value 'eval (scheme-environment))))

(define (tm-quote-eval-literals x)
  (cond ((or (record? x) (box? x) (procedure? x)) (list 'quote x))
        ((pair? x)
         (if (eq? (car x) 'quote)
             x
             (let* ((a (car x))
                    (d (cdr x))
                    (a* (tm-quote-eval-literals a))
                    (d* (tm-quote-eval-literals d)))
               (if (and (eq? a a*) (eq? d d*))
                   x
                   (cons a* d*)))))
        (else x)))

;;; --- Symbol & Keyword semantics (mirroring Guile) -------------------------
;; In Guile, keywords (:up, :next, etc.) are distinct from symbols, so (symbol? :up) => #f.
;; Chez Scheme inherits symbols for keywords by default. Defining symbol? and keyword?
;; here ensures eval and other predicates recognize them properly.
(define chez:symbol? (top-level-value 'symbol? (scheme-environment)))

(define (symbol? x)
  (and (chez:symbol? x)
       (not (keyword? x))))

(define (keyword? x)
  (and (chez:symbol? x)
    (let ((s (symbol->string x)))
      (and (> (string-length s) 0) (char=? (string-ref s 0) #\:)))))

(define (keyword->symbol k)
  (string->symbol (substring (symbol->string k) 1 (string-length (symbol->string k)))))

(define (symbol->keyword s)
  (string->symbol (string-append ":" (symbol->string s))))

;;; ---------------------------------------------------------------------------
;;; Redefined `eval` with fast-path lookup
;;;
;;; In Chez Scheme, `eval` is 2-argument (form, environment), whereas Guile's
;;; `eval` defaults to the current module environment. Furthermore, Chez's
;;; native `eval` invokes the syntax-case expander on every form before
;;; `compile-interpret-simple` interprets simple variable references (~2.6 µs
;;; and syntax-object allocation).
;;;
;;; During interactive editing, menu generation, and cursor updates, TeXmacs
;;; frequently calls `eval` on bare symbols (e.g. `(menu-expand-link p)` on
;;; `'file-menu`, or focus-tag lookups in `generic-menu.scm`), self-evaluating
;;; literals, quoted data, and 0-argument dynamic generator calls `(generator)`.
;;;
;;; Fast-path:
;;; 1. Bound symbols: resolved via `top-level-value` in ~14 ns (direct value-cell
;;;    dereference, ~200x faster than native `eval`, zero GC allocation).
;;; 2. Self-evaluating literals (numbers, strings, booleans, procedures, chars, '()):
;;;    returned as-is immediately without quote-walking or expansion.
;;; 3. (quote datum): unwrapped directly to `datum` in ~4 ns (660x faster, 0 alloc).
;;; 4. Nullary calls: `(proc)` where `proc` is a bound top-level procedure executes
;;;    the procedure directly in native machine code, bypassing the expander.
;;; 5. General forms: sanitized via non-allocating `tm-quote-eval-literals` and
;;;    forwarded to native `primitive-eval`.
;;; ---------------------------------------------------------------------------
(define eval
  (lambda (form . env)
    (let ((e (cond ((null? env) tm-user-env)
                   ;; a module (resolve-module gives its name): its public
                   ;; definitions are global (see chez-global-names in
                   ;; src/Scheme/Chez/compiler-scan.scm)
                   ((list? (car env)) tm-user-env)
                   (else (car env))))
          ;; a module loaded from source, or without an environment the
          ;; one being loaded (Guile evaluates in the current module): in
          ;; its environment (tm-source-toplevel, below)
          ;; (the cheap tests first: eval is called often)
          (ctx (cond ((null? env)
                      (and (pair? tm-module-stack)
                           (top-level-bound? 'tm-source-modules)
                           (tm-source-loading)))
                     ((pair? (car env))
                      (and (top-level-bound? 'tm-source-modules)
                           (hashtable-ref tm-source-modules (car env) #f)))
                     (else #f))))
      (cond
        (ctx (tm-source-prescan! ctx (list form))
             (tm-source-toplevel ctx form))
        ;; 1. Bound symbols (fast variable lookup)
        ((and (symbol? form) (top-level-bound? form e))
         (top-level-value form e))
        ;; 2. Self-evaluating literals
        ((or (number? form) (string? form) (boolean? form) (procedure? form) (char? form) (null? form))
         form)
        ;; 3. (quote datum)
        ((and (pair? form) (eq? (car form) 'quote) (pair? (cdr form)) (null? (cddr form)))
         (cadr form))
        ;; 4. Nullary procedure call: (proc)
        ((and (pair? form) (null? (cdr form)) (symbol? (car form)) (top-level-bound? (car form) e))
         (let ((p (top-level-value (car form) e)))
           (if (procedure? p)
               (p)
               (let ((form* (tm-quote-eval-literals form)))
                 (primitive-eval form* e)))))
        ;; 5. General fallback
        (else
         (let ((form* (if (or (record? form) (box? form) (procedure? form) (pair? form))
                          (tm-quote-eval-literals form)
                          form)))
           (primitive-eval form* e)))))))


;;; Foundational helpers & Guile compatibility primitives
;; Guile's `noop` is a pass-through: it returns its first argument when
;; called with one, and #f when called with none.  The previous Chez version
;; discarded all arguments, which broke callers that use `noop` as an
;; identity decoder (for example `stm-table-decode-format` for `cell-halign`).
(define (noop . args)
  (if (null? args) #f (car args)))

;;; --- C++ hooks for blackbox objects ---------------------------------------
;; The only foreign procedures the kernel needs before the glue layer is bound:
;; the guardian installed just below reclaims blackboxes through
;; c-delete-blackbox, and Chez's native equal? / equal-hash dispatch through
;; the other two via record-type-equal-procedure / record-type-hash-procedure.
;; They are defined here, ahead of those consumers, so a collection that fires
;; while this file is still being evaluated cannot find them unbound.
(define c-delete-blackbox
  (foreign-procedure "tmscm_delete_blackbox" (uptr) void))

(define c-blackbox-equal?
  (foreign-procedure "tmscm_blackbox_equal" (uptr uptr) boolean))

(define c-blackbox-hash
  (foreign-procedure "tmscm_blackbox_hash" (uptr) iptr))

(define c-blackbox->string
  (foreign-procedure "tmscm_blackbox_to_string" (uptr) scheme-object))

(define chez-heap-built?
  (foreign-procedure "chez_heap_built" () boolean))

;; Wrap C++ blackbox pointers in a Chez record type so native equal?, member,
;; assoc, remove, subst, and equal-hash dispatch to C++ equality/hashing
;; everywhere (including inside vectors, records, and cyclic structures).
;; ptr is mutable so the guardian reaper can zero it after tm_delete.
(define-record-type tm-blackbox
  (fields (mutable ptr)))

(define tm-blackbox-rtd (record-type-descriptor tm-blackbox))

(define (tm-make-blackbox addr)
  (let ((b (make-tm-blackbox addr)))
    (tm-blackbox-guardian b)
    b))

(record-type-equal-procedure tm-blackbox-rtd
  (lambda (b1 b2 eql?)
    (c-blackbox-equal? (tm-blackbox-ptr b1) (tm-blackbox-ptr b2))))

;; printed as with Guile and s7: <tree ...>, <url a/b>...
(record-writer tm-blackbox-rtd
  (lambda (b port wr)
    (display (c-blackbox->string (tm-blackbox-ptr b)) port)))

(record-type-hash-procedure tm-blackbox-rtd
  (lambda (b hash)
    (c-blackbox-hash (tm-blackbox-ptr b))))

(define (reap-blackboxes!)
  (let loop ()
    (let ((b (tm-blackbox-guardian)))
      (when b
        (let ((addr (tm-blackbox-ptr b)))
          (when (not (= addr 0))
            (c-delete-blackbox addr)
            (tm-blackbox-ptr-set! b 0)))
        (loop)))))

(let ((old-crh (collect-request-handler)))
  (collect-request-handler
    (lambda ()
      (old-crh)
      (reap-blackboxes!))))

(define (make-hash-table . _) (make-hashtable equal-hash equal?))
(define (make-ahash-table . _) (make-hashtable equal-hash equal?))


;; Pre-bind common TeXmacs option keywords so unquoted keywords evaluate without error
(for-each
  (lambda (k)
    (unless (top-level-bound? k)
      (define-top-level-value k k)))
  '(:profile :mode :require :applicable :type :synopsis :synopsis* :returns :note
    :argument :arguments :default :proposals :secure :check-mark :interactive :balloon
    :or :and :not :repeat :group :quote :exclude :range :and-not :match :replace :all :*
    :same :up :down :first :last :next :previous :notes :footnotes :current
    :state :state-slots :prioritary :idle :pause :every :refresh :while :clean :permanent :do
    :name :quit :side :bottom :title :side-centered :bottom-indent :auto :any :free
    :bottom-left :bottom-right :transient-bottom :transient-left :transient-right :left :right :top
    :strict :strict* :manual :cmd :here :distill :other :format :syntax :limits :middle
    :highlight :pattern :gradient :picture :fallback-on-pictures :latex-annotations :mathml :mathjax
    :penalty :option :mixed :inline :block :empty :collapse :element :elem :pre :raw :terms
    :transparent :atomic :focus :selectable :operator :spacing :args :leaf :char :cursor
    :one :several :preamble :uninit :on-cpu-idle :shell
    :%0 :%1 :%2 :%3 :%4 :%5 :%6 :%7 :%8 :%9
    :0 :1 :2 :3 :4 :5 :6 :7 :8 :9
    :- :advanced :always :answer :apply :approx :attached :background :basic-theme
    :bbb :beamer-theme :beamer-title-theme :big :black :bold :boolean? :box-color :box-shape :braces
    :brackets :button-color :button-shape :cal :calc :case :category :cell :cell-halign :cell-lsep
    :cmdline :code :column :comma :commander :comment-by-list :comment-list :comment-type-list :comments-in-buffer :commit
    :completes :compress :condensed :contains :created :cut :dead :declaration :denominator :device
    :dides :difference :directory :end :environment :error :expand :factor :family :file
    :fillp :filter-in :fold :font-shape :frak :function :function-with-options :global :glyphs :gpg-decrypted-style
    :gpg-empty :gpg-mismatch :handler :hidden :hide :in-row :in-row-group :initialize :integer? :interrupted
    :it :italic :keep-folded :keep-unfolded :language :lasprat :launch :left-margin :lhw :light
    :link :literal :loaded :loading :loasc :loc :local :lodes :loh :ltac
    :lvw :macpath :mag :math :math-correct :math-display :math-input :medium :menu-item :menu-item-list :menu-label
    :menu-wide-item :menu-wide-label :modified :mono :multiply :must-recognize :new :new-window :none :normal
    :now :numerator :oblique :off :order :ornament- :ornament-border :ornament-color :ornament-extra-color :ornament-hpadding
    :ornament-shadow-color :ornament-shape :ornament-sunny-color :ornament-swell :ornament-title-style :ornament-vpadding :out-row :out-row-group :out-table :over
    :overwrite :packages :paragraph :pasprat :poster-theme :poster-title-style :preferences :prefix :preformatted :pretty
    :procedure :program :program-theme :promptrepl :pseudos :question :recognize :recurse :remove-folded :remove-unfolded
    :removed :required :right-margin :rotate-backward :rotate-forward :row :sansserif :save-directory :save-file :saved
    :scale :scripts :section :serializer :serif :session :session-theme :setup :short-over :short-subscript
    :short-superscript :short-width :show :silent :similar :simplify-output :size :slant :small :smallcaps
    :socket :sort :space :sqrt :ss :start :stretch :string? :strong :style
    :subscript :suffix :superscript :tab-completion :test-input-done :texmacs :theorem-decorations :thin :this :timings
    :toplvl :translatable? :tt :tuple? :typeset_math_string :typewriter :uhw :unchanged :unfold :up-to-date
    :upc :update :uph :upw :users :uvw :var-compress :var-expand :var-first :var-last
    :var-next :var-previous :vcnt :vernac :versions :visible :void :weight :wide :wildcard
    :winpath
    :< :> :/ :<lsub :<lsup :<lprime :<rsub :<rsup :<rprime :<not :<long-arrow :<Prefix :<Postfix :<left :<right :<mid :<big :<around :<around* :<row :<big-around :<frac :<sqrt :<wide :<table))

;; Stays in boot-chez.scm because Pass 1 (`transpile-conditional') evaluates
;; `(if (not (defined? 'filter)) ...)' in compat.scm before any module loads.
(define (defined? sym) (top-level-bound? sym))

;; Guile compatibility shims that are only needed once a module is running now
;; live in kernel/boot/chez-compat.scm: `catch', `lazy-catch', `throw', `with',
;; `while', the list helpers (`map-in-order', `symbol-append'), the port and
;; file helpers (`open-file', `OPEN_READ'/`OPEN_WRITE', `call-with-*-string'),
;; char-sets, `record-accessor', `server-mode?', `scm-error', `random', `hash',
;; and the macro-expansion helpers.  `filter', `last-pair', `1+' and `1-' are
;; already exported by `(chezscheme)'.

(define-syntax with-wallet
  (syntax-rules ()
    ((_ body ...)
     (if (and (top-level-bound? 'wallet-initialized?)
              (wallet-initialized?)
              (wallet-persistent-status-on?)
              (wallet-off?))
         (wallet-dialogue-turn-on (lambda (x) body ...))
         (begin body ...)))))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Classical Lisp/Guile macro definitions under Chez Scheme
;;
;; In Chez Scheme, `module` bodies enforce strict R6RS internal definition grammar:
;;   (module Name () defs ... exprs ...)
;; All definitions MUST precede all expressions.
;;
;; Standard macros (`define-macro`, `define-public-macro`) are pure syntax transformers
;; and emit only definitions (`define-syntax` and `export`).
;;
;; Stateful macros that mutate intra-compiler tables or require dynamic overloading
;; (e.g. `tm-define`, `tm-define-overloaded`, `tm-define-macro`, `tm-property`) are
;; handled by the transpiler itself: it expands them in interpreter style, partitions
;; the resulting S-expression trace into pure definitions and expressions, and emits a
;; compliant compilable unit for Chez's `compile-file`.  (This used to be routed through
;; a `define-public-macro-trace` / `'macro-transformer` property; both were removed on
;; 2026-11-05 — nothing read the property and no module used the macro.)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Macro transformer bodies are evaluated dynamically in `(compilation-environment)`
;; so they can access expand-time helpers installed during compilation.

;; In a Chez module body no definition may follow an expression, which Guile
;; and s7 allow.  A macro expansion such as plugin-configure's,
;;   (begin (texmacs-modes ...) (plugin-configure-start ...) (texmacs-modes ...)),
;; is put in order here: its expressions become definitions of dummy
;; variables, so that the definitions of the next forms may follow it.
(define tm-definition-heads
  '(define define-syntax define-public define-public-macro define-module-macro
    define-state provide-public define-macro define-menu define-widget
    define-record-type define-values bib-define-style texmacs-modes
    cas-define-test plugin-configure))

(define (tm-definition-form? f)
  (and (pair? f)
       (or (memq (car f) tm-definition-heads)
           (and (eq? (car f) 'begin) (exists tm-definition-form? (cdr f))))))

(define tm-body-counter 0)

(define (tm-body-order x)
  (if (and (pair? x) (eq? (car x) 'begin) (list? x)
           (exists tm-definition-form? (cdr x)))
      (let ((forms (cdr x)))
        (cons 'begin
              (let loop ((l forms))
                (cond ((null? l) '())
                      ((tm-definition-form? (car l))
                       (cons (car l) (loop (cdr l))))
                      (else
                       (set! tm-body-counter (+ tm-body-counter 1))
                       (cons `(define ,(string->symbol
                                        (string-append
                                         "_tm_expr_"
                                         (number->string tm-body-counter)))
                                (begin ,(car l) (void)))
                             (loop (cdr l))))))))
      x))

(define-syntax define-macro
  (lambda (x)
    (syntax-case x ()
      ((_ (nm . formals) body ...)
       #'(define-syntax nm
           (lambda (stx)
             (datum->syntax (car (syntax->list stx))
               (tm-body-order
               (eval `(apply (lambda formals body ...)
                             ',(cdr (syntax->datum stx)))
                     (compilation-environment)))))))
      ((_ nm (lambda formals body ...))
       #'(define-syntax nm
           (lambda (stx)
             (datum->syntax (car (syntax->list stx))
               (tm-body-order
               (eval `(apply (lambda formals body ...)
                             ',(cdr (syntax->datum stx)))
                     (compilation-environment)))))))
      ((_ nm proc)
       #'(define-syntax nm
           (lambda (stx)
             (datum->syntax (car (syntax->list stx))
               (tm-body-order
               (eval `(apply proc ',(cdr (syntax->datum stx)))
                     (compilation-environment))))))))))

;; The Guile macro-expansion helpers (`ca*r', `ca*adr', `apply*', `listify',
;; `and*', `begin*', `unlambda') and `fresh-tm-dummy' are in chez-compat.scm.
;; `lambda*' is not among them: kernel/texmacs/tm-define.scm owns and exports it.
;;
;; The `guile-*?' dialect predicates cannot move: the transpiler evaluates a
;; top-level `(if (guile-c?) ...)' as a compile-time test while it walks the
;; sources (abbrevs.scm:63), which happens before any module has been loaded.
(define (guile-a?) #f)
(define (guile-b?) #f)
(define (guile-c?) #f)
(define (guile-b-c?) #f)

;; Stays here for the same reason: tm-preferences.scm replaces it with a
;; top-level `(set! has-look-and-feel? test-look-and-feel)', which only reaches
;; the interaction-environment cell that boot-chez.scm defines.  boot.scm writes
;; this as `(== x "emacs")', abbrevs' alias for `equal?'; abbrevs is not loaded
;; yet at this point, so the primitive is used directly.
(define has-look-and-feel? (lambda (x) (equal? x "emacs")))

(define chez:sort (if (top-level-bound? 'chez:sort) chez:sort (top-level-value 'sort (scheme-environment))))
(define original-display (if (top-level-bound? 'original-display) original-display (top-level-value 'display (scheme-environment))))
(define original-write (if (top-level-bound? 'original-write) original-write (top-level-value 'write (scheme-environment))))

;; `display-to-string' and `object->string' live in kernel/boot/chez-compat.scm.
;; The io hooks below cannot use them: they are installed by this file and must
;; work before any module exists.  The module loader, for instance, reports a
;; missing module-deps.scm through `display' while it is still loading
;; chez-compat itself.  Capturing into a string port directly keeps the
;; bootstrap closed; chez-compat.scm exposes the same two procedures publicly.

(define (tm-output s)
  (original-display s))

(define (tm-errput s)
  (original-display s (console-error-port)))

(define (display . l)
  (if (or (null? l) (not (null? (cdr l))))
      (apply original-display l)
      (tm-output (call-with-string-output-port
                  (lambda (p) (original-display (car l) p))))))
(define (write . l)
  (if (or (null? l) (not (null? (cdr l))))
      (apply original-write l)
      (tm-output (call-with-string-output-port
                  (lambda (p) (original-write (car l) p))))))

(define-syntax provide-public
  (syntax-rules ()
    ((_ (name . args) body ...) (define-public (name . args) body ...))
    ((_ name val) (define-public name val))))

;; Called from C++ (src/Texmacs/Server/tm_server.cpp, tm_debug.cpp), so this
;; cell is part of the bootstrap contract and stays here.  The `on-entry' /
;; `on-exit' macros that mutate it are in chez-compat.scm.
(define (quit-TeXmacs-scheme) (noop))

;; Controls the export keyword, which is not permitted in run-time.
(define compile-export-mode? (make-parameter #f))

(define-syntax with-export-if-active
  (lambda (x)
    (syntax-case x ()
      ((_ id def-form)
       (if (compile-export-mode?)
           #'(begin (export id) def-form)
           #'def-form))
      ((_ (id ...) def-form)
       (if (compile-export-mode?)
           #'(begin (export id ...) def-form)
           #'def-form)))))

(define-syntax with-module-export-if-active
  (lambda (x)
    (syntax-case x ()
      ((_ macro-name (helpers ...) def-form)
       (if (compile-export-mode?)
           #'(begin
               (export macro-name)
               (indirect-export macro-name helpers ...)
               def-form)
           #'def-form)))))

;; A public name is also global, as with Guile: a module which uses it without
;; importing it (one compiled before the module which defines it, whose
;; import the compiler then leaves out, or a module which does not :use it)
;; finds it there. Not over a global of the same name (a tm-define).
(define (tm-public-global! name value)
  (unless (top-level-bound? name)
    (define-top-level-value name value)))

(define-syntax define-public
  (syntax-rules ()
    ((_ (name . args) body ...)
     (begin
       (with-export-if-active name (define (name . args) body ...))
       (define-values () (begin (tm-public-global! 'name name) (values)))))
    ((_ name val)
     (begin
       (with-export-if-active name (define name val))
       (define-values () (begin (tm-public-global! 'name name) (values)))))))


(meta define (recolor-syntax x helpers module-scope call-scope)
  (cond
    [(and (symbol? x) (memq x helpers))
     (datum->syntax module-scope x)]
    [(pair? x)
     (cons (recolor-syntax (car x) helpers module-scope call-scope)
           (recolor-syntax (cdr x) helpers module-scope call-scope))]
    [(vector? x)
     (vector-map (lambda (e) (recolor-syntax e helpers module-scope call-scope)) x)]
    [else
     (datum->syntax call-scope x)]))

(define-syntax define-module-macro
  (syntax-rules ()
    [(_ (macro-name . args) (helpers ...) . body)
     (with-module-export-if-active macro-name (helpers ...)
       (define-syntax macro-name
         (lambda (call-stx)
           (define module-scope #'macro-name)
           (define call-scope (car (syntax->list call-stx)))
           (define helper-list '(helpers ...))
           (syntax-case call-stx ()
             [(_ . call-args)
              (let ((raw (eval `(apply (lambda args . body)
                                       ',(syntax->datum #'call-args))
                               (compilation-environment))))
                (recolor-syntax raw helper-list module-scope call-scope))]))))]))

(define-syntax define-public-macro
  (syntax-rules ()
    ((_ (nm . formals) body ...)
     (with-export-if-active nm (define-macro (nm . formals) body ...)))
    ((_ nm val)
     (with-export-if-active nm (define-macro nm val)))))


(define *texmacs-modules-loaded* (make-ahash-table))

(define (module-file-name which)
  (let* ((ps (map symbol->string which))
         (rel (apply string-append
                     (cdr (apply append (map (lambda (p) (list "/" p)) ps)))))
         (std (string-append (getenv "TEXMACS_PATH") "/progs/" rel ".scm")))
    ;; else in $GUILE_LOAD_PATH, which has the progs of the plug-ins and of
    ;; the user, as on Guile, s7 and femtolisp
    (if (or (file-exists? std) (not (top-level-bound? 'url-exists?)))
        std
        (let ((u (url-unix "$GUILE_LOAD_PATH" (string-append rel ".scm"))))
          (if (url-exists? u)
              (tm-os-path (url-materialize u "r"))
              std)))))

(define (module-loaded? m)
  (hashtable-ref *texmacs-modules-loaded* m #f))

(define (module-so-file which)
  (let* ((ps (map symbol->string which))
         (rel (let loop ((l ps))
                (if (null? (cdr l)) (car l)
                    (string-append (car l) "/" (loop (cdr l))))))
         (so-name (string-append rel ".so"))
         (boot-env (getenv "TEXMACS_BOOT_PATH"))
         (tm-path (getenv "TEXMACS_PATH"))
         (candidates
           (append
             (if boot-env (list (string-append boot-env "/" so-name)) '())
             (if tm-path (list (string-append tm-path "/boot/" so-name)) '())
             (list (string-append "boot/" so-name)))))
    (let loop ((c candidates))
      (cond ((null? c) #f)
            ((file-exists? (car c)) (car c))
            (else (loop (cdr c)))))))

(define (module-spec->symbol which)
  (let* ((ps (map symbol->string which))
         (joined (let loop ((l ps))
                   (if (null? (cdr l)) (car l)
                       (string-append (car l) ":" (loop (cdr l)))))))
    (string->symbol joined)))

(define *module-deps-table* #f)
(define *module-loading-stack* (make-ahash-table))

(define (module-deps-file)
  (let* ((boot-env (getenv "TEXMACS_BOOT_PATH"))
         (tm-path (getenv "TEXMACS_PATH"))
         (candidates
           (append
             (if boot-env (list (string-append boot-env "/module-deps.scm")) '())
             (if tm-path (list (string-append tm-path "/boot/module-deps.scm")) '())
             (list "boot/module-deps.scm"))))
    (let loop ((c candidates))
      (cond ((null? c) #f)
            ((file-exists? (car c)) (car c))
            (else (loop (cdr c)))))))

(define (read-file-safely path)
  (if (and path (file-exists? path))
      (call-with-input-file path read)
      (begin
        (display (string-append "ERROR: file not found: " (or path "#f") "\n"))
        #f)))

(define (load-module-deps-table!)
  (unless *module-deps-table*
    (set! *module-deps-table* (make-ahash-table))
    (let ((entries (read-file-safely (module-deps-file))))
      (when (list? entries)
        (for-each
          (lambda (entry)
            (when (and (pair? entry) (pair? (cdr entry)))
              (hashtable-set! *module-deps-table* (car entry) (cadr entry))))
          entries)))))

(define (parse-module-header-deps fname which)
  (guard (e (else
             (display (string-append "ERROR: parse-module-header-deps failed for " fname "\n"))
             (display-condition e)
             (newline)
             '()))
    (call-with-input-file fname
      (lambda (p)
        (let loop ()
          (let ((form (read p)))
            (cond
              ((eof-object? form) '())
              ((and (pair? form) (eq? (car form) 'texmacs-module))
               (let ((deps '()))
                 (for-each
                   (lambda (opt)
                     (when (and (pair? opt) (memq (car opt) '(:use :inherit)))
                       (for-each
                         (lambda (s)
                           (unless (or (equal? s which) (member s deps))
                             (set! deps (cons s deps))))
                         (cdr opt))))
                   (cddr form))
                 (reverse deps)))
              (else (loop)))))))))

(define (module-dependencies which)
  (load-module-deps-table!)
  (or (hashtable-ref *module-deps-table* which #f)
      (let* ((fname (module-file-name which))
             (deps (if (file-exists? fname)
                       (parse-module-header-deps fname which)
                       '())))
        (hashtable-set! *module-deps-table* which deps)
        deps)))

(define (load-module-file which)
  (let ((so (module-so-file which)))
    (if so
        (begin
          (primitive-load so)
          (guard (e (else (display (list 'IMPORT-FAIL (module-spec->symbol which) (tm-error-message e))) (newline) #f))
            (eval `(import ,(module-spec->symbol which)) (interaction-environment))))
        (let ((fname (module-file-name which)))
          (when (file-exists? fname)
            (tm-load-file fname #t))))))

(define (module-load which)
  (when (and (list? which)
             (not (module-loaded? which))
             (not (hashtable-ref *module-loading-stack* which #f)))
    (hashtable-set! *module-loading-stack* which #t)
    (for-each module-load (module-dependencies which))
    (hashtable-delete! *module-loading-stack* which)
    (hashtable-set! *texmacs-modules-loaded* which #t)
    (load-module-file which)))

(define (module-provide m)
  ;; Sbuild_heap() sets chez-heap-built? to #t only after heap construction returns.
  ;; In normal startup (init-texmacs-chez.scm), it is already #t so module-provide loads
  ;; files normally. In texmacs.boot, it is #f during Sbuild_heap(), preventing resident
  ;; boot modules from redundantly searching the filesystem for dependencies.
  (when (and (chez-heap-built?)
             (not (compile-export-mode?))
             (getenv "TEXMACS_PATH")
             (not (module-loaded? m)))
    (module-load m)))

(define (resolve-module m)
  (module-provide m)
  m)

;; Guile's gc: all the generations, then the C++ objects of the blackboxes
;; which became unreachable are deleted (a plain (collect) may leave the
;; older generations, and the guardian is reaped by the collect-request
;; handler only; the widgets let go of #776 stayed)
(define (gc)
  (collect (collect-maximum-generation))
  (reap-blackboxes!))

;; Guile's debug and reader options, which do not apply
(define (debug-options . args) '())
(define (debug-enable . opts) (noop))
(define (debug-disable . opts) (noop))
(define (debug-set! . opts) (noop))
(define (read-set! . opts) (noop))
(define (read-enable . opts) (noop))

;; The module being loaded: every compiled module starts with
;; (tm-module-start! '<name>) and ends with (tm-module-end!), which the module
;; compiler adds (convert-to-r6rs.scm); a stack, since loading a module loads
;; its dependencies first.  tm-define records it (tm-defined-module), as Guile
;; does with (current-module).
(define tm-module-stack '())
(define (tm-module-start! m) (set! tm-module-stack (cons m tm-module-stack)))
(define (tm-module-end!)
  (when (pair? tm-module-stack) (set! tm-module-stack (cdr tm-module-stack))))
(define (tm-current-module-name)
  (if (pair? tm-module-stack) (car tm-module-stack) 'texmacs-user))

;; Guile's current-module, as a name (eval accepts it, see eval above)
(define (current-module)
  (if (pair? tm-module-stack) (car tm-module-stack) '(texmacs-user)))
(define (module-public-interface m) m)
;; Guile's module-name: a module is its name here
(define (module-name m) m)
(define (module-defined? m sym)
  ;; a module (its name): what it exports, or a global definition
  (or (top-level-bound? sym)
      (let ((g (hashtable-ref tm-source-privates (cons m sym) #f)))
        (and g (tm-private-bound? g) #t))
      (and (pair? m) (not (equal? m '(texmacs-user)))
           (guard (e (#t #f))
             (eval `(let () (import ,(module-spec->symbol m)) ,sym)
                   (interaction-environment))
             #t))))

;; as on s7: the module is loaded
(define (module-available? m)
  (and (module-loaded? m) #t))

;; Guile's module-ref, for the exports of a module (a module is its name)
;; The private definitions which the tests reach in their module, but which
;; cannot be global because another module defines the same name
;; (chez-registered-names, compiler-scan.scm): their values, by module
(define tm-module-privates (make-hashtable equal-hash equal?))
;; and those of the modules loaded from source (tm-eval-module): (module .
;; name) -> the global which holds it
(define tm-source-privates (make-hashtable equal-hash equal?))
;; name -> the globals which hold it in such modules (procedure-name)
(define tm-source-private-names (make-eq-hashtable))
(define (tm-module-private! m sym v)
  (hashtable-set! tm-module-privates (cons m sym) v)
  v)

(define (module-ref m sym . default)
  (module-provide m)
  (guard (e (#t (if (pair? default)
                    (car default)
                    (raise e))))
    (cond
     ((hashtable-contains? tm-module-privates (cons m sym))
      (hashtable-ref tm-module-privates (cons m sym) #f))
     ;; a private name of a module loaded from source (tm-eval-module)
     ;; (once it is defined: else the global name, as Guile which reads
     ;; an imported name)
     ((let ((g (hashtable-ref tm-source-privates (cons m sym) #f)))
        (and g (tm-private-bound? g) g))
      => (lambda (g) (top-level-value g (interaction-environment))))
     ((top-level-bound? sym (interaction-environment))
      (top-level-value sym (interaction-environment)))
     (else
      (eval `(let () (import ,(module-spec->symbol m)) ,sym)
            (interaction-environment))))))


(define-syntax use-modules
  (syntax-rules ()
    ((_ mod ...)
     (begin (module-provide 'mod) ...))))

(define-syntax inherit-modules
  (syntax-rules ()
    ((_ mod ...)
     (begin (module-provide 'mod) ...))))

(define-syntax import-from
  (syntax-rules ()
    ((_ mod ...)
     (begin (module-provide 'mod) ...))))

(define-syntax texmacs-module
  (syntax-rules ()
    ((_ name options ...)
     (tm-process-module 'name '(options ...)))))

(define (tm-process-module name options)
  (hashtable-set! *texmacs-modules-loaded* name #t)
  (for-each
    (lambda (action)
      (if (pair? action)
          (cond ((equal? (car action) ':use)
                 (for-each module-provide (cdr action)))
                ((equal? (car action) ':inherit)
                 (for-each module-provide (cdr action)))
                ((equal? (car action) ':export)
                 (display "Warning] :export no longer supported\n")))))
    options))


;; Chez Scheme retains no source for compiled procedures and, unlike Guile
;; 1.8's memoizer, exposes no hook to capture it.  Source is therefore recorded
;; explicitly by the macro layer that *creates* the procedure -- the
;; source-record! calls in $>, $symbol (kernel/gui/gui-markup.scm) and
;; kbd-map-one (kernel/gui/kbd-define.scm) -- and kept in a weak table keyed by
;; procedure, so entries die with the closures they describe.
(define procedure-source-table (make-weak-eq-hashtable))

(define (source-record! proc form)
  "Attach the source form FORM to PROC and return PROC."
  (if (procedure? proc) (hashtable-set! procedure-source-table proc form))
  proc)

;; Total, like the stub it replaces: a miss yields #f, never an error.
(define (procedure-source p)
  (if (procedure? p) (hashtable-ref procedure-source-table p #f) #f))

;; Stays in boot-chez.scm because kernel/texmacs/tm-define.scm:95 replaces it
;; via a top-level `(set! procedure-name ...)`.

(define (promise-source action)
  (and (procedure? action)
       (let ((source (procedure-source action)))
         (and (pair? source)
              (equal? (car source) 'lambda)
              (equal? (cadr source) '())
              (null? (cdddr source))
              (caddr source)))))


(define texmacs-user
  (if (top-level-bound? 'texmacs-user)
      texmacs-user
      tm-user-env))

(define texmacs-user-kernel tm-user-env)

(define developer-mode? #f)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Engine bootstrap
;;;
;;; This section used to be the C string literal `init_prg' in
;;; src/Scheme/Chez/chez_tm.cpp, which initialize_scheme() evaluated form by
;;; form before any progs file was read.  chez_tm.cpp now carries no Scheme
;;; source at all: it registers the foreign entry points declared here and
;;; loads this file (or boots texmacs.boot, which contains it).
;;;
;;; The routines of the glue are defined at the end of this file: nothing
;;; before may call one at load time.  The names the kernel caches by symbol
;;; are marked [C++].
;;;
;;; The kernel also needs a `load' that predates tm-load-file (which is defined
;;; here), so it loads this file with Chez's primitive `load'.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Chez's own condition messages are format strings; capture the kernel format
;; before the progs shims can rebind it, so messages render with irritants.
(define tm-format format)

(define (tm-safe-irritants e)
  (guard (_ (else '()))
    (cond ((syntax-violation? e)
           (list (syntax-violation-form e) (syntax-violation-subform e)))
          ((condition? e) (condition-irritants e))
          (else '()))))

(define (tm-error-message e)
  (cond ((condition? e)
         (let ((m (condition-message e)) (irr (tm-safe-irritants e)))
           (if (pair? irr)
               (guard (_ (else m)) (apply tm-format m irr))
               m)))
        (else (call-with-string-output-port
                (lambda (p) (display e p))))))

(import (rnrs io ports))

;;; ---------------------------------------------------------------------------
;;; Byte strings and bytevectors
;;; A Scheme string holds bytes (code points U+0000-U+00FF), which cross the
;;; glue unchanged.  This loop converts one to a bytevector, for the paths
;;; given to the system (tm-os-path); R6RS string->bytevector would allocate
;;; a transcoded port per string.
;;; ---------------------------------------------------------------------------

;; A byte string to its bytes.  A character above 255 (only integer->char
;; makes one) is written in UTF-8, so that nothing is lost.
(define (string->cork-bytes s)
  (let* ((n (string-length s))
         (bv (make-bytevector n)))
    (let loop ((i 0))
      (if (fx= i n)
          bv
          (let ((c (char->integer (string-ref s i))))
            (if (fx<= c 255)
                (begin (bytevector-u8-set! bv i c) (loop (fx+ i 1)))
                (call-with-bytevector-output-port
                  (lambda (p)
                    (do ((j 0 (fx+ j 1))) ((fx= j n))
                      (let ((c (char->integer (string-ref s j))))
                        (if (fx<= c 255)
                            (put-u8 p c)
                            (put-bytevector
                              p (string->utf8 (string (string-ref s j)))))))))))))))

;; Keywords evaluate to themselves in Guile and s7. The module compiler binds
;; those of a module (tm-bind-keywords), and the list above the common ones;
;; the forms read at run time (scripts, -x, the evaluations of C++) bind
;; theirs before they are evaluated, as (load-buffer f :confirm-large).
(define (tm-bind-form-keywords x)
  (let walk ((x x))
    (cond ((pair? x) (walk (car x)) (walk (cdr x)))
          ((and (keyword? x) (not (top-level-bound? x tm-user-env)))
           (define-top-level-value x x tm-user-env)))))

;; [C++] (tm-eval-string s): read one form and evaluate it in tm-user-env.
;; eval_scheme() routes every C++-side evaluation through this.
;; counts, for scheme_caught_errors () in C++, the errors which a call from
;; C++ gives back as its result
(define tm-count-caught-error
  (foreign-procedure "chez_count_caught_error" () void))

(define (tm-eval-string s)
  (guard (e (else (begin
    (tm-count-caught-error)
    (display (list 'EVAL-ERROR s (tm-error-message e)
                   (tm-safe-irritants e)))
    (newline)
    (cons (tm-condition-key e) (tm-condition-args e)))))
    (let ((x (read (open-input-string s))))
      (if (eof-object? x) x
          (begin
            (tm-bind-form-keywords x)
            (eval x tm-user-env))))))

;; [C++] (tm-load-file f): the engine's file loader.  Calls the primitive
;; `load' bound at definition time, not the Guile-compatible `load' that
;; init-texmacs-chez.scm installs afterwards (which calls back into here).
;; With a second argument #t (load-module-file), a module (a source which
;; starts with texmacs-module) gets an environment of its own, as a compiled
;; module (tm-eval-module, below).
(define (tm-load-file f . module?)
  (guard (e (else (begin
             (display-condition e)
             (newline)
             (tm-backtrace e)
             (display (list 'LOAD-ERROR f (tm-error-message e)
                            (tm-safe-irritants e)))
             (newline)
             (cons #t (list (tm-error-message e))))))
    (if (tm-guile-source? f)
        ;; a source of TeXmacs, a plug-in or the user, read as on Guile
        (let ((forms (tm-read-guile-file (tm-os-path f))))
          (cond ((and (tm-module-header forms)
                      (or (and (pair? module?) (car module?))
                          ;; (a module loaded by load while another one is
                          ;; loaded: a module of its own)
                          (tm-source-loading)))
                 (tm-eval-module (tm-module-header forms) forms))
                ((tm-source-loading)
                 ;; loaded while a module loaded from source is loaded: in
                 ;; that module, as Guile and s7 do
                 => (lambda (ctx)
                      (tm-source-prescan! ctx forms)
                      (for-each (lambda (x) (tm-source-toplevel ctx x))
                                forms)))
                (else
                 (for-each (lambda (x)
                             (tm-bind-form-keywords x)
                             (tm-eval-toplevel x))
                           forms))))
        (let ((ctx (tm-source-loading)))
          (if (and ctx
                   (let ((n (string-length f)))
                     (and (> n 3) (string=? (substring f (- n 3) n) ".ss"))))
              ;; (a source of Chez, loaded while a module loaded from source
              ;; is loaded: in that module too; not a compiled file)
              (let ((forms (call-with-input-file (tm-os-path f)
                             (lambda (p)
                               (let loop ((acc '()))
                                 (let ((x (read p)))
                                   (if (eof-object? x) (reverse acc)
                                       (loop (cons x acc)))))))))
                (tm-source-prescan! ctx forms)
                (for-each (lambda (x) (tm-source-toplevel ctx x)) forms))
              (primitive-load f))))))

;; The forms of a Scheme source of TeXmacs, read as Guile reads it (the plain
;; read of Chez does not know Guile's lexical syntax, "\x05" for instance)
(define (tm-read-scheme-file f) (tm-read-guile-file (tm-os-path f)))

;; A shared initialization file (init-kernel, init-texmacs), compiled in the
;; boot directory by the module compiler, else its source
(define (tm-load-init name)
  (let ((so (module-so-file (list name))))
    (if so
        (primitive-load so)
        (tm-load-file (string-append (getenv "TEXMACS_PATH") "/progs/"
                                     (symbol->string name) ".scm")))))

;; A top-level form of a source, as Guile evaluates it: a conditional at
;; the top level may hold definitions (the init files of the plug-ins), which
;; Chez allows only at the top level, so its test is evaluated first, then
;; the forms of the chosen branch one by one
(define (tm-eval-toplevel x)
  (define (each l) (for-each tm-eval-toplevel l))
  (if (pair? x)
      (case (car x)
        ((begin) (each (cdr x)))
        ((if)
         (if (and (pair? (cdr x)) (pair? (cddr x)))
             (if (eval (cadr x) tm-user-env)
                 (tm-eval-toplevel (caddr x))
                 (when (pair? (cdddr x)) (tm-eval-toplevel (cadddr x))))
             (eval x tm-user-env)))
        ((when) (when (eval (cadr x) tm-user-env) (each (cddr x))))
        ((unless) (unless (eval (cadr x) tm-user-env) (each (cddr x))))
        (else (let ((r (eval x tm-user-env))) (tm-source-macro! x) r)))
      (eval x tm-user-env)))

;;; ---------------------------------------------------------------------------
;;; Modules loaded from source
;;; A compiled module is a Chez module: its plain definitions are its own,
;;; and only its public and tm-defined names are global. A module loaded from
;;; source (the modules of the plug-ins and of the user, a module of progs not
;;; compiled yet) is evaluated form by form, as an init file, and its plain
;;; definitions would be global, replacing those of the same name of other
;;; modules (standard-indent? of r-edit and of mmx-indent, #1079).
;;;
;;; So such a module m has an environment of its own, as on Guile (a module
;;; per file) and s7 (an environment per module, module-load in
;;; boot-s7.scm): a table of its private names, each held by the global
;;; "(m)x" (a symbol no reader produces), and looked up before the global
;;; environment. Each form of m is expanded by Chez in the global environment
;;; (so the macros, tm-define, define-public... are those of all modules),
;;; then the variables of the expanded code (the core forms, where a macro
;;; has put all its names) are looked up in the table of m: this is what
;;; Guile does when it memoizes a form in its module. A copy of the Chez
;;; environment (copy-environment) cannot serve: it is a snapshot, which
;;; would not see a global defined or set after it (a tm-define, a module
;;; loaded later). A whole Chez module, as the compiler makes, cannot either:
;;; its body is expanded before any of its forms runs, and a file it loads or
;;; an eval cannot reach its names.
;;;
;;; The private names of m are those of its plain defines: written at the top
;;; level (also in begin, if, when and unless), made by a macro of a source
;;; (define-macro, expanded here one step at a time), by an eval while m is
;;; loaded, or by a file which m loads. A name stays global when the module
;;; also defines it otherwise (tm-define, menu-bind, define-public...), when a
;;; lazy-define declares it for the module, or when a definition of a macro of
;;; the module mentions it (the body of a define-macro is evaluated in the
;;; global environment, where the macro is used), and so the names which the
;;; plain definitions of these names use (a function which builds the
;;; expansion of a macro). module-ref, module-defined?, (eval form m) and,
;;; while m is loaded, defined?, eval and load see the private names.
;;; ---------------------------------------------------------------------------

(define chez:expand (top-level-value 'expand (scheme-environment)))
(define chez:top-level-syntax
  (top-level-value 'top-level-syntax (scheme-environment)))

;; is x a macro of the global environment? (top-level-syntax? is true of
;; all the names: a variable, or an unbound name, has a core transformer)
(define (tm-global-keyword? x)
  (and (chez:symbol? x)
       (procedure? (chez:top-level-syntax x tm-user-env))))

;; the name of a module, if forms start with (texmacs-module name ...)
(define (tm-module-header forms)
  (and (pair? forms) (pair? (car forms))
       (eq? (caar forms) 'texmacs-module)
       (pair? (cdar forms)) (list? (cadar forms)) (pair? (cadar forms))
       (cadar forms)))

;; the name defined by the head of a definition ((f a) b) -> f
(define (tm-definition-name h)
  (cond ((symbol? h) h)
        ((pair? h) (tm-definition-name (car h)))
        (else #f)))

(define tm-macro-definition-heads
  '(define-macro define-public-macro define-module-macro tm-define-macro
    define-syntax let-syntax letrec-syntax define-record-type))

(define (tm-module-private-names forms)
  ;; the private names of the plain definitions written in forms, and the
  ;; table of the names which stay global
  (let ((defined '()) (macros '())
        (kept (make-eq-hashtable)) (defs (make-eq-hashtable)))
    ;; (the names of the plain definitions which a macro uses stay global,
    ;; and so the names which these definitions use: a function which
    ;; builds the expansion of a macro, (define (f x) `(g ,x)), puts g in
    ;; the code where the macro is used)
    (define (keep-symbols x)
      (cond ((symbol? x)
             (unless (hashtable-ref kept x #f)
               (hashtable-set! kept x #t)
               (for-each keep-symbols (hashtable-ref defs x '()))))
            ((pair? x) (keep-symbols (car x)) (keep-symbols (cdr x)))
            ((vector? x) (vector-for-each keep-symbols x))))
    (define (walk x)
      (when (and (pair? x) (symbol? (car x)))
        (let ((h (car x)))
          (cond ((memq h '(begin)) (for-each walk (cdr x)))
                ((memq h '(if when unless))
                 (when (pair? (cdr x)) (for-each walk (cddr x))))
                ((not (pair? (cdr x))))
                ((eq? h 'define)
                 (let ((n (tm-definition-name (cadr x))))
                   (when n
                     (set! defined (cons n defined))
                     (hashtable-set! defs n (cons x (hashtable-ref defs n '()))))))
                ((memq h tm-macro-definition-heads) (set! macros (cons x macros)))
                (else
                 ;; another definition (tm-define, menu-bind, define-public,
                 ;; tm-widget...): its name stays global
                 (let ((s (symbol->string h)))
                   (when (or (memq h '(menu-bind provide-public))
                             (and (>= (string-length s) 3)
                                  (string=? (substring s 0 3) "tm-"))
                             (and (>= (string-length s) 6)
                                  (string=? (substring s 0 6) "define")))
                     (let ((n (tm-definition-name (cadr x))))
                       (when n (hashtable-set! kept n #t))))))))))
    (for-each walk forms)
    (for-each keep-symbols macros)
    (values (filter (lambda (n) (not (hashtable-ref kept n #f)))
                    (reverse defined))
            kept)))

(define (tm-private-global m x)
  (string->symbol
    (call-with-string-output-port
      (lambda (p) (original-write m p) (original-display x p)))))

;; the names which a lazy-define declares for a module (lazy-define-one-chez
;; in tm-define.scm): (module . name) -> #t. (Not lazy-define-table, from
;; which lazy-define-force removes the name before it loads the module.)
(define tm-lazy-declarations (make-hashtable equal-hash equal?))
(define (tm-lazy-declare! m name)
  (hashtable-set! tm-lazy-declarations (cons m name) #t))
(define (tm-lazy-declared? m name)
  (hashtable-ref tm-lazy-declarations (cons m name) #f))

;; module -> its environment, #(name privates keywords kept loading? reverse
;; later): privates the table name -> global of its private names, keywords
;; those of them which are keywords (keyword) or variables (primitive) of
;; Chez, kept the names which stay global, loading? while the module is
;; loaded, reverse the table global -> name of privates, later the globals
;; which would hold the other names (tm-source-resolve)
(define tm-source-modules (make-hashtable equal-hash equal?))

(define (tm-source-context m)
  (or (hashtable-ref tm-source-modules m #f)
      (let ((ctx (vector m (make-eq-hashtable) (make-eq-hashtable)
                         (make-eq-hashtable) #f (make-eq-hashtable)
                         (make-eq-hashtable))))
        (hashtable-set! tm-source-modules m ctx)
        ctx)))

(define (tm-source-private! ctx x)
  ;; make x a private name of the module of ctx: its global
  (or (hashtable-ref (vector-ref ctx 1) x #f)
      (let* ((m (vector-ref ctx 0))
             (g (tm-private-global m x)))
        (hashtable-set! (vector-ref ctx 1) x g)
        (hashtable-set! (vector-ref ctx 5) g x)
        (hashtable-delete! tm-source-dead g)
        ;; (a keyword, or a variable of Chez, which expand writes as
        ;; ($primitive x): the forms which write x get an alias)
        (cond ((tm-global-keyword? x)
               (hashtable-set! (vector-ref ctx 2) x 'keyword))
              ((tm-chez-variable? x)
               (hashtable-set! (vector-ref ctx 2) x 'primitive)))
        (hashtable-set! tm-source-privates (cons m x) g)
        (let ((l (hashtable-ref tm-source-private-names x '())))
          (unless (memq g l)
            (hashtable-set! tm-source-private-names x (cons g l))))
        g)))

;; is x a variable of Chez, not redefined? (expand writes it ($primitive x))
(define (tm-chez-variable? x)
  (and (top-level-bound? x (scheme-environment))
       (top-level-bound? x tm-user-env)
       (eq? (top-level-value x tm-user-env)
            (top-level-value x (scheme-environment)))))

(define (tm-source-prescan! ctx forms)
  ;; the private names and the names which stay global of forms, which a
  ;; module loads (its own, those of a file which it loads, an eval while it
  ;; is loaded, the expansion of a macro), before they are evaluated: so a
  ;; name used before its definition is the private one, and the names which
  ;; a macro of these forms uses stay global
  (call-with-values (lambda () (tm-module-private-names forms))
    (lambda (privates kept)
      (let ((k (vector-ref ctx 3)) (m (vector-ref ctx 0)))
        (vector-for-each (lambda (n) (hashtable-set! k n #t))
                         (hashtable-keys kept))
        (for-each (lambda (x)
                    (unless (or (gensym? x) (hashtable-ref k x #f)
                                (tm-lazy-declared? m x))
                      (tm-source-private! ctx x)))
                  privates)))))

(define (tm-source-reset! ctx)
  ;; a module loaded again: its private names are those of its new source
  (let ((m (vector-ref ctx 0)))
    (vector-for-each (lambda (x) (hashtable-delete! tm-source-privates (cons m x)))
                     (hashtable-keys (vector-ref ctx 1)))
    ;; (their globals stay bound: they no longer count, unless the name is
    ;; private again)
    (vector-for-each (lambda (g) (hashtable-set! tm-source-dead g #t))
                     (hashtable-values (vector-ref ctx 1)))
    (vector-set! ctx 1 (make-eq-hashtable))
    (vector-set! ctx 2 (make-eq-hashtable))
    (vector-set! ctx 3 (make-eq-hashtable))
    (vector-set! ctx 5 (make-eq-hashtable))))

(define (tm-source-define ctx x)
  ;; a plain definition (define head body ...) in the module of ctx: that of
  ;; the global of its name, when the name is private
  (let* ((h (cadr x))
         (n (tm-definition-name h))
         (g (and n
                 (or (hashtable-ref (vector-ref ctx 1) n #f)
                     (and (not (gensym? n))
                          (not (hashtable-ref (vector-ref ctx 3) n #f))
                          (not (tm-lazy-declared? (vector-ref ctx 0) n))
                          (tm-source-private! ctx n))))))
    (cond ((not g) x)
          ((and (symbol? h) (pair? (cddr x)) (null? (cdddr x))
                (pair? (caddr x)) (memq (car (caddr x)) '(lambda case-lambda)))
           ;; (the procedure keeps its name: Chez names it after the
           ;; variable of the let)
           `(define ,g (let ((,h ,(caddr x))) ,h)))
          ((symbol? h) `(define ,g ,@(cddr x)))
          ((symbol? (car h))
           `(define ,g (let ((,(car h) (lambda ,(cdr h) ,@(cddr x))))
                         ,(car h))))
          (else
           (cons 'define
                 (cons (let rename ((h h))
                         (if (pair? h) (cons (rename (car h)) (cdr h)) g))
                       (cddr x)))))))

;; the transformers of the macros defined by a source (define-macro), which
;; a module loaded from source expands one step at a time at its top level,
;; so that the definitions they make are its own, as on Guile
(define tm-source-macros (make-weak-eq-hashtable))

(define (tm-source-macro! x)
  ;; after the top-level form x of a source: if it defines a macro, record it
  (when (and (pair? x) (memq (car x) '(define-macro define-public-macro))
             (pair? (cdr x)))
    (let ((n (tm-definition-name (cadr x))))
      (when (tm-global-keyword? n)
        (hashtable-set! tm-source-macros
                        (chez:top-level-syntax n tm-user-env) #t)))))

;; (define-macro (name . formals) body ...) of a module loaded from source:
;; the body of define-macro is evaluated in the global environment when the
;; macro is used, so here it is a procedure made in the module (it sees its
;; private names, as on Guile), held by the global "(m)name/macro"
(define (tm-source-macro-definition ctx x)
  (let* ((h (and (pair? (cdr x)) (cadr x)))
         (n (and h (tm-definition-name h)))
         (proc (cond ((not n) #f)
                     ((and (pair? h) (symbol? (car h)))
                      `(lambda ,(cdr h) ,@(cddr x)))
                     ((and (symbol? h) (pair? (cddr x)) (null? (cdddr x)))
                      (caddr x))
                     (else #f))))
    (if (not proc) x
        (let ((g (string->symbol
                   (string-append (symbol->string
                                    (tm-private-global (vector-ref ctx 0) n))
                                  "/macro"))))
          ;; (made at the first expansion, as Guile compiles a transformer
          ;; when it is first used: the macros which its body uses may be
          ;; defined after it)
          (define-top-level-value g
            (lambda args
              (let ((p (tm-source-eval ctx proc)))
                (set-top-level-value! g p tm-user-env)
                (apply p args)))
            tm-user-env)
          (list (car x) n g)))))

(define (tm-source-step ctx x)
  ;; the expansion of x when it uses such a macro, else #f
  (let ((h (car x)))
    (and (chez:symbol? h)
         (not (hashtable-ref (vector-ref ctx 1) h #f))
         (let ((t (chez:top-level-syntax h tm-user-env)))
           (and (procedure? t)
                (hashtable-ref tm-source-macros t #f)
                (syntax->datum (t (datum->syntax (syntax tm-source-step) x))))))))

(define (tm-source-resolve ctx x)
  ;; the expanded code x, its free variables looked up in the module of ctx
  ;; as Guile does: at the first call of each reference (a call site), its
  ;; private name if it is defined then, else the global one, and so from
  ;; then on. So a name which a load, an eval or a macro of the module
  ;; defines after a function was compiled is found by the function, and a
  ;; module reads a name of the user module until it defines its own
  ;; (define original-f f) (define (f) ... (original-f) ...). A private name
  ;; already defined when the form is compiled is read directly.
  (let ((privates (vector-ref ctx 1))
        (rev (vector-ref ctx 5))
        (sv (gensym)) (nsites 0) (inside #f))
    (define (private s)
      ;; the global of the private name s, or of the alias s of a private
      ;; name (tm-source-keywords), and the name
      (cond ((hashtable-ref privates s #f) => (lambda (g) (values g s)))
            ((hashtable-ref rev s #f) => (lambda (n) (values s n)))
            (else (values #f #f))))
    (define (global-of s)
      ;; the global which would hold s if the module defined it later
      (or (hashtable-ref (vector-ref ctx 6) s #f)
          (let ((g (tm-private-global (vector-ref ctx 0) s)))
            (hashtable-set! (vector-ref ctx 6) s g)
            g)))
    (define (free? s)
      (and (chez:symbol? s) (not (gensym? s)) (not (memq s tm-core-keywords))))
    (define (site g s expected)
      ;; a reference to s, private g, under a lambda: decided at its first
      ;; call (an entry of a vector of the form: 0 until resolved, 1 the
      ;; private name, 2 the global one, no cache while neither is defined,
      ;; the reference then raising the error of s). The expected one is
      ;; read directly, the other through tm-site-other. (A vector: Chez
      ;; folds a reference to a mutable constant.)
      (let ((i nsites))
        (set! nsites (+ nsites 1))
        `(if (#3%eq? (#3%vector-ref ,sv ,i) ,(if (eq? expected g) 1 2))
             ,expected
             (,(if (hashtable-ref tm-source-dead g #f)
                   'tm-site-other* 'tm-site-other)
              ,sv ,i ',g ',s))))
    (define (ref s)
      (if (not (free? s)) s
          (call-with-values (lambda () (private s))
            (lambda (g n)
              (cond ((and g (tm-private-bound? g)) g)
                    ;; (an alias of a keyword: the private one only)
                    ((and g (eq? (hashtable-ref (vector-ref ctx 2) n #f)
                                 'keyword))
                     g)
                    (g (site g n g))
                    ;; (outside a lambda, the reference is evaluated now,
                    ;; once: the global one, which is defined)
                    ((and (not inside) (top-level-bound? s)) s)
                    (else (let ((g (global-of s))) (site g s s))))))))
    (define (named s v)
      ;; (a procedure keeps its name)
      (if (and (pair? v) (memq (car v) '(lambda case-lambda)))
          `(let ((,s ,v)) ,s)
          v))
    (define (assign s v)
      (if (not (free? s)) `(set! ,s ,v)
          (call-with-values (lambda () (private s))
            (lambda (g n)
              (cond ((and g (or (eq? g s) (tm-private-bound? g)))
                     ;; (a definition of the private name, or an
                     ;; assignment once it is defined)
                     `(set! ,g ,(named n v)))
                    ((not inside)
                     ;; (evaluated now, once: the global one)
                     `(set! ,(or n s) ,(named (or n s) v)))
                    (else
                     ;; (a call site, as a reference: the private name if
                     ;; it is defined at its first call, else the global
                     ;; one, from then on)
                     ;; (the expected one, the private name if it is
                     ;; known, is assigned directly)
                     (let* ((private? (and g #t))
                            (g (or g (global-of s))) (n (or n s))
                            (i nsites) (t (gensym)))
                       (set! nsites (+ nsites 1))
                       `(let ((,t ,(named n v)))
                          (if (#3%eq? (#3%vector-ref ,sv ,i) ,(if private? 1 2))
                              (set! ,(if private? g n) ,t)
                              (,(if (hashtable-ref tm-source-dead g #f)
                                    'tm-site-set!* 'tm-site-set!)
                               ,sv ,i ',g ',n ,t))))))))))
    (define (under l)
      ;; the forms of the body of a lambda
      (let ((was inside))
        (set! inside #t)
        (let ((r (map walk l)))
          (set! inside was)
          r)))
    (define (walk x)
      (cond ((chez:symbol? x) (ref x))
            ((not (pair? x)) x)
            (else
             (case (car x)
               ;; (a variable of Chez which the module redefines got an
               ;; alias, tm-source-keywords: a ($primitive x) left is one
               ;; which a syntax of Chez wrote, as append for quasiquote)
               ((quote $primitive $foreign-procedure $foreign-callable) x)
               ((lambda) `(lambda ,(cadr x) ,@(under (cddr x))))
               ((case-lambda)
                (cons 'case-lambda
                      (map (lambda (c) (cons (car c) (under (cdr c))))
                           (cdr x))))
               ((let letrec letrec*)
                `(,(car x)
                  ,(map (lambda (b) (list (car b) (walk (cadr b)))) (cadr x))
                  ,@(map walk (cddr x))))
               ((set!) (assign (cadr x) (walk (caddr x))))
               ((begin if pariah profile)
                (cons (car x) (map walk (cdr x))))
               (else (map walk x))))))
    (let ((y (walk x)))
      (if (= nsites 0) y
          `(let ((,sv (#3%make-vector ,nsites 0))) ,y)))))

(define (tm-site-other v i g s)
  ;; the call site i of v, a reference to s, private g (tm-source-resolve),
  ;; not resolved yet or resolved to the name which it does not read
  ;; directly: it becomes 1 if g is defined, else 2 if s is (once and for
  ;; all); the value
  (tm-site-decide! v i g s top-level-bound?)
  (top-level-value (if (eq? (vector-ref v i) 1) g s) tm-user-env))

;; (the same for a site compiled when g was the global of a name which is no
;; longer private, tm-source-reset!: g counts only if it is private again;
;; a site compiled before keeps the private name of the old source, as Guile
;; keeps the old bindings of a module)
(define (tm-site-other* v i g s)
  (tm-site-decide! v i g s tm-private-bound?)
  (top-level-value (if (eq? (vector-ref v i) 1) g s) tm-user-env))

(define (tm-site-decide! v i g s bound?)
  (when (eq? (vector-ref v i) 0)
    (cond ((bound? g) (vector-set! v i 1))
          ((top-level-bound? s tm-user-env) (vector-set! v i 2)))))

(define (tm-site-set! v i g s x)
  ;; the call site i of v, an assignment of s, private g: as tm-site-other
  ;; (while neither is defined, the global one is assigned, not cached)
  (tm-site-decide! v i g s top-level-bound?)
  (tm-site-assign! v i g s x))
(define (tm-site-set!* v i g s x)
  (tm-site-decide! v i g s tm-private-bound?)
  (tm-site-assign! v i g s x))
(define (tm-site-assign! v i g s x)
  (if (eq? (vector-ref v i) 1)
      (set-top-level-value! g x tm-user-env)
      (set-top-level-value! s x tm-user-env)))

;; is g, the global of a private name, defined? (not if the name is no
;; longer private: a module loaded again, tm-source-reset!)
(define tm-source-dead (make-eq-hashtable))
(define (tm-private-bound? g)
  (and (top-level-bound? g tm-user-env)
       (not (hashtable-ref tm-source-dead g #f))))

;; the keywords of the code which expand writes (tm-source-resolve)
(define tm-core-keywords
  '(quote if begin set! lambda case-lambda let letrec letrec* pariah
    profile $primitive $foreign-procedure $foreign-callable $moi))

(define (tm-source-keywords ctx x)
  ;; x, where the private names which are keywords of the global environment
  ;; are those of the module (else Chez would expand the keyword), and so
  ;; the variables of Chez which the module redefines (else Chez would write
  ;; them as primitives, as it does for the code of its own syntax)
  (let ((kw (vector-ref ctx 2)))
    (if (zero? (hashtable-size kw)) x
        (let ((used '()))
          (let walk ((y x))
            (cond ((chez:symbol? y)
                   (when (and (hashtable-ref kw y #f) (not (memq y used)))
                     (set! used (cons y used))))
                  ((pair? y) (walk (car y)) (walk (cdr y)))
                  ((vector? y) (vector-for-each walk y))))
          (if (null? used) x
              `(let-syntax
                   ,(map (lambda (s)
                           ;; (the global of the private name, which
                           ;; tm-source-resolve then looks up as the name)
                           (let ((g (hashtable-ref (vector-ref ctx 1) s #f)))
                             `(,s (identifier-syntax
                                    (_ ,g) ((set! _ v) (set! ,g v))))))
                         used)
                 ,x))))))

(define (tm-source-eval ctx x)
  ;; the value of the form x, which defines no private name, in the module
  ;; of ctx
  (let ((privates (vector-ref ctx 1)))
    (cond ((chez:symbol? x)
           (let ((g (hashtable-ref privates x #f)))
             (if (and g (tm-private-bound? g))
                 (top-level-value g)
                 (eval x tm-user-env))))
          ((not (pair? x)) (eval x tm-user-env))
          (else
           (let ((x (tm-source-keywords ctx (tm-quote-eval-literals x))))
             (primitive-eval (tm-source-resolve ctx (chez:expand x tm-user-env))
                             tm-user-env))))))

(define (tm-source-toplevel ctx x)
  ;; a top-level form of the module of ctx (also of a file which it loads,
  ;; or evaluated while it is loaded): its value
  (define (each l)
    (let loop ((l l) (r (void)))
      (if (pair? l) (loop (cdr l) (tm-source-toplevel ctx (car l))) r)))
  (tm-bind-form-keywords x)
  (if (and (pair? x) (list? x) (pair? (cdr x)))
      (case (car x)
        ((begin) (each (cdr x)))
        ((if)
         (if (pair? (cddr x))
             (if (tm-source-eval ctx (cadr x))
                 (tm-source-toplevel ctx (caddr x))
                 (if (pair? (cdddr x))
                     (tm-source-toplevel ctx (cadddr x))
                     (void)))
             (tm-source-eval ctx x)))
        ((when) (if (tm-source-eval ctx (cadr x)) (each (cddr x)) (void)))
        ((unless) (if (tm-source-eval ctx (cadr x)) (void) (each (cddr x))))
        ((define) (tm-source-eval ctx (tm-source-define ctx x)))
        ((define-macro define-public-macro)
         (let ((r (tm-source-eval ctx (tm-source-macro-definition ctx x))))
           (tm-source-macro! x)
           r))
        (else
         (let ((y (tm-source-step ctx x)))
           (if y
               (begin
                 (tm-source-prescan! ctx (list y))
                 (tm-source-toplevel ctx y))
               (tm-source-eval ctx x)))))
      ;; (a macro without arguments: (def-helpers))
      (let ((y (and (pair? x) (null? (cdr x)) (tm-source-step ctx x))))
        (if y
            (begin
              (tm-source-prescan! ctx (list y))
              (tm-source-toplevel ctx y))
            (tm-source-eval ctx x)))))

(define (tm-eval-module m forms)
  ;; the forms of the module m, loaded from source
  (let ((ctx (tm-source-context m)))
    (tm-source-reset! ctx)
    (tm-source-prescan! ctx forms)
    ;; (the stack of before restored: a compiled module whose import failed
    ;; while m was loaded does not pop its name)
    (let ((saved tm-module-stack) (loading (vector-ref ctx 4)))
      (dynamic-wind
        (lambda () (tm-module-start! m) (vector-set! ctx 4 #t))
        (lambda () (for-each (lambda (x) (tm-source-toplevel ctx x)) forms))
        (lambda () (set! tm-module-stack saved) (vector-set! ctx 4 loading))))))

;; (load f) outside the module being loaded, as at start-up: the init files of
;; the plug-ins, which plugin-initialize may load while a module is loaded
(define (tm-load-global f)
  (let ((saved tm-module-stack))
    (dynamic-wind
      (lambda () (set! tm-module-stack '()))
      (lambda () (tm-load-file f))
      (lambda () (set! tm-module-stack saved)))))

;; the module loaded from source which is being loaded, if any: eval without
;; an environment and load evaluate in it, as Guile in the current module
(define (tm-source-loading)
  (and (pair? tm-module-stack)
       (let ((ctx (hashtable-ref tm-source-modules (car tm-module-stack) #f)))
         (and ctx (vector-ref ctx 4) ctx))))

;; is sym a private name of the module being loaded, already defined?
;; (defined? of chez-compat.scm, as Guile's in the current module)
(define (tm-source-private-bound? sym)
  (and (pair? tm-module-stack)
       (let ((g (hashtable-ref tm-source-privates
                               (cons (car tm-module-stack) sym) #f)))
         (and g (tm-private-bound? g) #t))))

;; The sources written for Guile: not the compiled modules, the compiler of
;; src/Scheme/Chez, nor the files of TeXmacs/progs written for Chez
(define tm-chez-sources
  '("boot-chez.scm" "chez-compat.scm" "chez-reader.scm"
    "init-texmacs-chez.scm" "init-chez-compile.scm"
    "init-texmacs-boot-file.scm"))

(define (tm-guile-source? f)
  (and (string? f)
       (let ((n (string-length f)))
         (and (> n 4) (string=? (substring f (- n 4) n) ".scm")
              (not (tm-string-contains? f "/src/Scheme/Chez/"))
              (not (member (path-last f) tm-chez-sources))))))

(define (tm-string-contains? s sub)
  (let ((n (string-length s)) (m (string-length sub)))
    (let loop ((i 0))
      (and (<= (+ i m) n)
           (or (string=? (substring s i (+ i m)) sub)
               (loop (+ i 1)))))))

(define (tm-backtrace c)
  (guard (e (else (display (list 'BT-ERR (tm-error-message e))) (newline)))
    (if (continuation-condition? c)
        (let* ((k (condition-continuation c))
               (ko (inspect/object k)))
          (let loop ((i 0))
            (guard (e (else #f))
              (let* ((link (ko 'link* i))
                     (co (guard (e (else #f)) (link 'code)))
                     (name (and co (guard (e (else #f)) (co 'name))))
                     (so (guard (e (else #f)) (link 'source)))
                     (sval (and so (guard (e (else #f)) (so 'value))))
                     (sp (guard (e (else #f))
                           (call-with-values (lambda () (link 'source-path))
                             (lambda v v)))))
                (display (list 'FRAME i 'CODE name 'SRC sval 'LOC sp))
                (newline)
                (when (< i 25) (loop (+ i 1)))))))
        (display "no continuation in condition\n"))))

;; [C++] Fixed-arity entry points for call_scheme.
;; Resolves symbols to top-level procedures and contains exceptions.
(define (tm-handle-call-error e fun args)
  (tm-count-caught-error)
  (display (list 'TM-CALL-ERROR (tm-error-message e) 'FUN: fun 'ARGS: args))
  (newline)
  (display-condition e)
  (newline)
  (tm-backtrace e)
  ;; as Guile and s7, the error comes back to C++ as (key . args)
  (cons (tm-condition-key e) (tm-condition-args e)))

(define (tm-call-0 fun)
  (guard (e (else (tm-handle-call-error e fun '())))
    (let ((proc (if (symbol? fun) (top-level-value fun (interaction-environment)) fun)))
      (proc))))

(define (tm-call-1 fun a1)
  (guard (e (else (tm-handle-call-error e fun (list a1))))
    (let ((proc (if (symbol? fun) (top-level-value fun (interaction-environment)) fun)))
      (proc a1))))

(define (tm-call-2 fun a1 a2)
  (guard (e (else (tm-handle-call-error e fun (list a1 a2))))
    (let ((proc (if (symbol? fun) (top-level-value fun (interaction-environment)) fun)))
      (proc a1 a2))))

(define (tm-call-3 fun a1 a2 a3)
  (guard (e (else (tm-handle-call-error e fun (list a1 a2 a3))))
    (let ((proc (if (symbol? fun) (top-level-value fun (interaction-environment)) fun)))
      (proc a1 a2 a3))))

(define (tm-call-4 fun a1 a2 a3 a4)
  (guard (e (else (tm-handle-call-error e fun (list a1 a2 a3 a4))))
    (let ((proc (if (symbol? fun) (top-level-value fun (interaction-environment)) fun)))
      (proc a1 a2 a3 a4))))

(define (tm-call-n fun args)
  (guard (e (else (tm-handle-call-error e fun args)))
    (let ((proc (if (symbol? fun) (top-level-value fun (interaction-environment)) fun)))
      (apply proc args))))


;;; ---------------------------------------------------------------------------
;;; The C++ glue layer
;;;
;;; The routines of the C++ glue (~1,400) are defined below, from the table of
;;; src/Scheme/Chez/glue_chez.cpp, which initialize_glue_chez() registers
;;; from custom_init(), i.e. during Sbuild_heap() and before any boot file
;;; runs: they exist for the whole life of the image, also during the
;;; evaluation of a secondary boot file.  See docs/chez/04-cpp-binding.md.
;;;
;;; ---------------------------------------------------------------------------
;;; Guile's errors: a key and arguments
;;;
;;; (throw key arg ...) and scm-error raise a condition which keeps the key,
;;; so that (catch key ...) handles only the errors of that key and its
;;; handler gets (key arg ...), as in Guile (chez-compat.scm).  A glue routine
;;; which fails returns (tm-glue-error message) from C++ (a C++ exception
;;; cannot cross Chez frames); tm-glue-check raises it, as wrong-type-arg for
;;; the type checks of the glue, like Guile.
;;; ---------------------------------------------------------------------------

(define-condition-type &tm-throw &error make-tm-throw-condition tm-throw-condition?
  (key tm-throw-condition-key)
  (args tm-throw-condition-args))

(define (tm-throw key args message)
  (raise (condition (make-tm-throw-condition key args)
                    (make-message-condition message)
                    (make-irritants-condition args))))

(define (tm-string-starts? s prefix)
  (and (string? s) (>= (string-length s) (string-length prefix))
       (string=? (substring s 0 (string-length prefix)) prefix)))

;; the key of a Chez error, as Guile would name it
(define (tm-condition-key e)
  (let ((m (and (message-condition? e) (condition-message e))))
    (cond ((tm-throw-condition? e) (tm-throw-condition-key e))
          ((not (string? m)) 'misc-error)
          ((or (tm-string-starts? m "Wrong type")
               (tm-string-starts? m "~s is not a"))
           'wrong-type-arg)
          ((tm-string-starts? m "incorrect argument count")
           'wrong-number-of-args)
          ((tm-string-starts? m "variable ~:s is not bound")
           'unbound-variable)
          (else 'misc-error))))

(define (tm-condition-args e)
  (if (tm-throw-condition? e)
      (tm-throw-condition-args e)
      (list #f
            (if (message-condition? e) (condition-message e) e)
            (if (irritants-condition? e) (condition-irritants e) '())
            '())))

(define (tm-glue-raise r)
  ;; TM_GLUE_TRACE=1: the Scheme frames of a failing glue call
  (when (getenv "TM_GLUE_TRACE")
    (call/cc
      (lambda (k)
        (tm-backtrace (condition (make-continuation-condition k)
                                 (make-message-condition (cadr r)))))))
  (let ((msg (cadr r)))
    (if (not (chez-heap-built?))
        ;; while texmacs.boot is loaded, its modules run without any view:
        ;; a call which needs one (a preference call-back of developer-menu,
        ;; which Guile and s7 load later) is reported and gives #f
        (begin
          (display (list 'GLUE-ERROR-AT-BOOT msg) (console-error-port))
          (newline (console-error-port))
          #f)
        (tm-throw (cond ((tm-string-starts? msg "Wrong type argument")
                         'wrong-type-arg)
                        ((tm-string-starts? msg "Value out of range")
                         'out-of-range)
                        ((tm-string-starts? msg "Wrong number of arguments")
                         'wrong-number-of-args)
                        (else 'misc-error))
                  (list #f msg '() #f)
                  msg))))

;; a macro: on the normal path, one pair? test around every glue call
(define-syntax tm-glue-check
  (syntax-rules ()
    ((_ expr)
     (let ((r expr))
       (if (and (pair? r) (eq? (car r) 'tm-glue-error))
           (tm-glue-raise r)
           r)))))

;; The procedure of a routine of the glue: the C++ shim at address, called
;; by the foreign procedure of its number of arguments.  Chez cannot make a
;; procedure of a C function from C, as Guile and s7 do; one foreign-procedure
;; for each number of arguments serves all the routines, where one for each
;; routine made 5 MB of compiled code (#944).  The procedure takes exactly the
;; arguments of the routine, so that its arity is right (glue-test.scm); its
;; name is given by procedure-name (tm-glue-procedures).
(define-syntax tm-glue-lambda
  (syntax-rules ()
    ((_ name address (a ...) (t ...))
     (let ((f (foreign-procedure address (t ...) scheme-object)))
       (lambda (a ...) (tm-glue-check (f a ...)))))))

(define (tm-glue-procedure name arity address)
  (case arity
    ((0) (tm-glue-lambda name address () ()))
    ((1) (tm-glue-lambda name address (a1) (scheme-object)))
    ((2) (tm-glue-lambda name address (a1 a2) (scheme-object scheme-object)))
    ((3) (tm-glue-lambda name address (a1 a2 a3)
           (scheme-object scheme-object scheme-object)))
    ((4) (tm-glue-lambda name address (a1 a2 a3 a4)
           (scheme-object scheme-object scheme-object scheme-object)))
    ((5) (tm-glue-lambda name address (a1 a2 a3 a4 a5)
           (scheme-object scheme-object scheme-object scheme-object
            scheme-object)))
    ((6) (tm-glue-lambda name address (a1 a2 a3 a4 a5 a6)
           (scheme-object scheme-object scheme-object scheme-object
            scheme-object scheme-object)))
    ((7) (tm-glue-lambda name address (a1 a2 a3 a4 a5 a6 a7)
           (scheme-object scheme-object scheme-object scheme-object
            scheme-object scheme-object scheme-object)))
    ((8) (tm-glue-lambda name address (a1 a2 a3 a4 a5 a6 a7 a8)
           (scheme-object scheme-object scheme-object scheme-object
            scheme-object scheme-object scheme-object scheme-object)))
    ((9) (tm-glue-lambda name address (a1 a2 a3 a4 a5 a6 a7 a8 a9)
           (scheme-object scheme-object scheme-object scheme-object
            scheme-object scheme-object scheme-object scheme-object
            scheme-object)))
    ((10) (tm-glue-lambda name address (a1 a2 a3 a4 a5 a6 a7 a8 a9 a10)
            (scheme-object scheme-object scheme-object scheme-object
             scheme-object scheme-object scheme-object scheme-object
             scheme-object scheme-object)))
    (else (error 'tm-glue-procedure "too many arguments" name arity))))

;; (name arity . address) for each routine (tm_glue_table, glue_chez.cpp);
;; the routines of an optional feature are there only when it is built
(define tm-glue-table
  ((foreign-procedure "tm_glue_table" () scheme-object)))

(for-each (lambda (e)
            (define-top-level-value (car e)
              (tm-glue-procedure (car e) (cadr e) (cddr e))))
          tm-glue-table)

;;; The names of the glue routines (closure?, procedure-name)
(define tm-glue-names (map car tm-glue-table))

;; Guile's closure?: a procedure written in Scheme, as opposed to a routine of
;; the glue (which Chez binds through Scheme procedures too)
(define tm-glue-procedures
  (let ((h (make-weak-eq-hashtable)))
    (for-each (lambda (n)
                (when (top-level-bound? n)
                  (hashtable-set! h (top-level-value n) n)))
              tm-glue-names)
    h))

;; the name of a glue routine, as Guile knows the names of its primitives
;; (tm-define.scm adds the names of the tm-defined functions)
(define (procedure-name p)
  (and (procedure? p)
       (or (hashtable-ref tm-glue-procedures p #f)
           ;; a procedure of Chez (system...): the name of its code, if it
           ;; is the procedure of that name
           (let ((n (guard (e (#t #f)) (((inspect/object p) 'code) 'name))))
             (and (string? n)
                  (let ((s (string->symbol n)))
                    (and (or (and (top-level-bound? s)
                                  (eq? (top-level-value s) p))
                             ;; a private name of a module loaded from
                             ;; source (tm-eval-module)
                             (exists (lambda (g)
                                       (and (top-level-bound? g)
                                            (eq? (top-level-value g) p)))
                                     (hashtable-ref tm-source-private-names
                                                    s '())))
                         s)))))))

(define (closure? f)
  (and (procedure? f) (not (hashtable-contains? tm-glue-procedures f))))

;; The version string is compiled into the C++ side (TEXMACS_VERSION); ask the
;; glue for it rather than duplicating the number here.  An unrecognised
;; selector makes texmacs_version() return TEXMACS_VERSION itself.
(define (texmacs-version)
  (texmacs-version-release "version"))


(define-top-level-value 'boot-chez-loaded? #t)

;; [C++] (tm-define-installed! name i): a routine of C++ outside the glue
;; (chez_install_procedure: the functions of the page of the browser build,
;; web-files...), the i-th one, called through chez_call_installed with the
;; list of its arguments; its errors are those of the glue (tm-glue-check).
;; Called by chez_cache_runtime_procedures below, before the modules of
;; texmacs.boot run, without eval (which compiles), as the glue is defined
(define tm-call-installed
  (foreign-procedure "chez_call_installed" (int scheme-object) scheme-object))

(define (tm-define-installed! name i)
  (define-top-level-value name
    (lambda args (tm-glue-check (tm-call-installed i args)))))

;; Notify C++ to cache runtime procedures now that boot-chez has fully defined them.
;; This enables C++ to call scheme functions properly.
((foreign-procedure "chez_cache_runtime_procedures" () void))
