
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; MODULE      : regexp-match.scm
;; DESCRIPTION : pattern matching
;; COPYRIGHT   : (C) 2002  Joris van der Hoeven
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; This module provides a powerful routine for pattern matching for
;; scheme trees, trees and strings. The patterns may either be regular
;; expressions, user defined grammars, or user defined predicates.
;; Moreover, patterns may contain wildcard variables, and the list
;; of all possible matches is returned.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; This software falls under the GNU general public license version 3 or later.
;; It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
;; in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(texmacs-module (kernel regexp regexp-match))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Intersections and unions of solution sets
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-public (bindings-add bl var val)
  "Bind variable @var to @val in @bl if possible."
  (cond ((assoc-ref bl var)
	 (if (== (assoc-ref bl var) val) bl #f))
	(else (cons (cons var val) bl))))

(define (match-any l pat bls)
  "Matches for @l == @pat under any of the bindings in @bls."
  (if (null? bls) '()
      (append (match l pat (car bls))
	      (match-any l pat (cdr bls)))))

(define-macro (match-cup expr1 expr2)
  `(let ((l1 ,expr1))
     (if (== l1 '(())) '(())
	 (let ((l2 ,expr2))
	   (if (== l2 '(())) '(())
	       (append l1 l2))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Special patterns
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (match-or l args pat bl)
  "Matches for @l == @((:or . args) . pat) under bindings @bl."
  (if (null? args) '()
      (match-cup (match l (cons (car args) pat) bl)
		 (match-or l (cdr args) pat bl))))

(define (match-and l args pat bl)
  "Matches for @l == @((:and . args) . pat) under bindings @bl."
  (if (null? args) (list bl)
      (match-any l (cons (car args) pat)
		 (match-and l (cdr args) pat bl))))

(define (match-not l args pat bl)
  "Matches for @l == @((:not . args) . pat) under bindings @bl."
  ;; WARNING: the behaviour of this routine w.r.t. bindings
  ;; has not been investigated in detail
  (if (or (null? l) (!= (length args) 1)
	  (nnull? (match l (append args pat) bl)))
      '()
      (match (cdr l) pat bl)))

(define (match-repeat l args pat bl)
  "Matches for @l == @((:repeat . args) . pat) under bindings @bl."
  (if (null? args) '()
      (match-cup (match l pat bl)
		 (match l (append args (cons (cons :repeat args) pat)) bl))))

(define (match-group l args pat bl)
  "Matches for @l == @((:group . args) . pat) under bindings @bl."
  (match l (append args pat) bl))

(define (match-quote l args pat bl)
  "Matches for @l == @((:quote . args) . pat) under bindings @bl."
  (if (or (null? l) (!= (length args) 1) (!= (car l) (car args)))
      '()
      (match (cdr l) pat bl)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Pattern matching
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-public match-term (make-ahash-table))
(define match-table (make-ahash-table))
(ahash-set! match-table :or match-or)
(ahash-set! match-table :and match-and)
(ahash-set! match-table :not match-not)
(ahash-set! match-table :repeat match-repeat)
(ahash-set! match-table :group match-group)
(ahash-set! match-table :quote match-quote)

(define-public (match l pat bl)
  "Matches for @l == @pat under bindings @bl."
  (if (null? pat) (if (== l '()) (list bl) '())
      (let ((fpat (car pat)))
	(cond ((keyword? fpat)
	       (let* ((symb (keyword->symbol fpat))
		      (n (string->number
			  (string-tail
			   (symbol->string symb) 1))))
		 (cond ((== fpat :*) (list bl))
		       (n (if (>= (length l) n)
			      (match (list-tail l n) (cdr pat) bl)
			      '()))
		       ((null? l) '())
		       ((ahash-ref match-term fpat)
			(with upat (ahash-ref match-term fpat)
			  (match l (append upat (cdr pat)) bl)))
		       ((not (apply (eval symb) (list (car l)))) '())
		       (else (match (cdr l) (cdr pat) bl)))))
	      ((and (list? fpat) (nnull? fpat))
	       (let ((ffpat (car fpat)))
		 (cond ((and (keyword? ffpat) (ahash-ref match-table ffpat))
			(apply (ahash-ref match-table ffpat)
			       (list l (cdr fpat) (cdr pat) bl)))
		       ((or (nlist? l) (null? l)) '())
		       ((== ffpat 'quote)
			(let ((new-bl (bindings-add bl (cadr fpat) (car l))))
			  (if new-bl (match (cdr l) (cdr pat) new-bl) '())))
		       ((list? (car l))
			(match-any (cdr l) (cdr pat)
				   (match (car l) fpat bl)))
		       ((compound-tree? (car l))
			(match-any (cdr l) (cdr pat)
				   (match (tree->list (car l)) fpat bl)))
		       ((string? (car l))
			(match-any (cdr l) (cdr pat)
				   (match (string->list (car l)) fpat bl)))
		       (else '()))))
	      ((null? l) '())
	      ((not (tm-equal? (car l) fpat)) '())
	      (else (match (cdr l) (cdr pat) bl))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Compiling patterns for match?
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; OPTIMIZATION: match reads its pattern again at each step (it decodes the
;; keywords from their names), and looks for all the solutions. Without
;; variables and alternatives there is one solution at most, as match? asks:
;; a pattern is compiled at its second use to a predicate on lists, which does
;; the same as match on this pattern, several times as fast. Anything else
;; goes on with match. Patterns are nearly always constants: a compiled
;; pattern is kept for the pattern itself, by its identity. So a pattern must
;; not be changed after its first use, and terms are to be added to match-term
;; with define-regexp-grammar, which forgets what was compiled.

(define (match-keyword-count fpat)
  (string->number (string-tail (symbol->string (keyword->symbol fpat)) 1)))

(define (match-compile-keyword fpat rest)
  (cond
   ((== fpat :*) (lambda (l) #t))
   ((string-null? (symbol->string (keyword->symbol fpat))) #f)
   (else
      (let ((n (match-keyword-count fpat)))
        (if (and (not n) (ahash-ref match-term fpat)) #f
            (let ((k (match-compile rest)))
              (cond ((not k) #f)
                    ((== n 1)
                     (lambda (l) (and (pair? l) (k (cdr l)))))
                    (n
                     (lambda (l)
                       (and (>= (length l) n) (k (list-tail l n)))))
                    (else
                     (with symb (keyword->symbol fpat)
                       (lambda (l)
                         (and (pair? l)
                              (apply (eval symb) (list (car l)))
                              (k (cdr l)))))))))))))

(define (match-compile-list fpat rest)
  (let ((ffpat (car fpat)))
    (and (not (and (keyword? ffpat) (ahash-ref match-table ffpat)))
         (!= ffpat 'quote)
         (let ((sub (match-compile fpat))
               (k (match-compile rest)))
           (and sub k
                (lambda (l)
                  (and (pair? l)
                       (let ((h (car l)))
                         (cond ((list? h) (sub h))
                               ((compound-tree? h) (sub (tree->list h)))
                               ((string? h) (sub (string->list h)))
                               (else #f)))
                       (k (cdr l)))))))))

;; Compiling reads all of a pattern, whereas match reads what the object asks
;; for: this bound leaves very long, very deep and cyclic patterns to match.
(define match-compile-budget 0)

(define (match-compile pat)
  ;; a predicate on lists, or #f when match has to do this pattern
  (set! match-compile-budget (- match-compile-budget 1))
  (cond ((< match-compile-budget 0) #f)
        ((null? pat) null?)
        ((not (pair? pat)) #f)
        (else
         (let ((fpat (car pat)))
           (cond ((keyword? fpat) (match-compile-keyword fpat (cdr pat)))
                 ((and (list? fpat) (nnull? fpat))
                  (match-compile-list fpat (cdr pat)))
                 (else
                  (with k (match-compile (cdr pat))
                    (and k
                         (lambda (l)
                           (and (pair? l)
                                (tm-equal? (car l) fpat)
                                (k (cdr l))))))))))))

;; Tables by identity, in Guile (hashq), in S7 and in femtolisp (a table
;; whose first use is a hashq function is an eq table there): a pattern
;; made again at each call has an entry of its own (the bound below).
(define match-hashq? (defined? 'hashq-ref))

(define (match-new-table)
  (if match-hashq? (make-hash-table 256) (make-hash-table 256 eq?)))

;; (a pattern made at each use would make the table grow without this bound)
(define match-compiled-max 4096)
(define match-compiled (match-new-table))
(define match-compiled-nr 0)

(define (match-compiled-reset)
  (set! match-compiled (match-new-table))
  (set! match-compiled-nr 0))

(define (match-compiled-set! pattern c)
  (if match-hashq?
      (hashq-set! match-compiled pattern c)
      (hash-table-set! match-compiled pattern c))
  c)

(define (match-compiled-new pattern)
  ;; a pattern made at each use is not worth compiling: only at the second use
  (if (>= match-compiled-nr match-compiled-max) (match-compiled-reset))
  (set! match-compiled-nr (+ match-compiled-nr 1))
  (match-compiled-set! pattern :once)
  #t)

(define (match-compiled-for pattern)
  ;; the predicate for a pattern, or #t for those which match has to do
  (let ((c (if match-hashq?
               (hashq-ref match-compiled pattern #f)
               (hash-table-ref match-compiled pattern))))
    (cond ((not c) (match-compiled-new pattern))
          ((== c :once)
           (set! match-compile-budget 256)
           ;; (an error here, as of a keyword such as :x1/0 which is no number
           ;; for string->number, need not be one for match: it may not get there)
           (match-compiled-set!
            pattern
            (or (catch #t
                  (lambda () (match-compile (list pattern)))
                  (lambda args #f))
                #t)))
          (else c))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; User interface
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-public (define-regexp-grammar-decls l)
  (define (insert rule)
    (if (== (length (cdr rule)) 1)
        (ahash-set! match-term (car rule) (cdr rule))
        (ahash-set! match-term (car rule) (list (cons :or (cdr rule))))))
  ;; a keyword may be a predicate in what was compiled before
  ;; (first: a rule which is wrong leaves those before it defined)
  (match-compiled-reset)
  (for-each insert l))

(define-public-macro (define-regexp-grammar . l)
  `(begin
     (define-regexp-grammar-decls ,(list 'quasiquote l))))

(define-public (match? x pattern)
  "Does @x match the pattern @pat?"
  (let ((c (match-compiled-for pattern)))
    (if (procedure? c)
        (and (c (list x)) (list '()))
        (let ((sols (match (list x) (list pattern) '())))
          (if (null? sols) #f sols)))))
