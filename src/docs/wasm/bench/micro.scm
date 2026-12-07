;; portable pure-Scheme microbenchmark for s7, femtolisp and guile_cpp in TeXmacs
;; each line: BENCH <name> <ms> <result>; the results must be the same everywhere

(define (bm-fib n) (if (< n 2) n (+ (bm-fib (- n 1)) (bm-fib (- n 2)))))

;; the same with a side effect, which defeats the recursion optimizer of s7
(define bm-calls 0)
(define (bm-cfib n)
  (set! bm-calls (+ bm-calls 1))
  (if (< n 2) n (+ (bm-cfib (- n 1)) (bm-cfib (- n 2)))))

(define (bm-range n)            ; (0 1 ... n-1)
  (let loop ((i (- n 1)) (acc '()))
    (if (< i 0) acc (loop (- i 1) (cons i acc)))))

(define (bm-filter p l)
  (let loop ((l l) (acc '()))
    (cond ((null? l) (reverse acc))
          ((p (car l)) (loop (cdr l) (cons (car l) acc)))
          (else (loop (cdr l) acc)))))

(define (bm-sum l)
  (let loop ((l l) (s 0))
    (if (null? l) s (loop (cdr l) (+ s (car l))))))

(define (bm-list)               ; build, map, filter, reverse, append, sum
  (let loop ((k 0) (tot 0))
    (if (= k 10) tot
        (let* ((l (bm-range 200000))
               (m (map (lambda (x) (+ (* 2 x) k)) l))
               (f (bm-filter (lambda (x) (= (remainder x 3) 0)) m))
               (r (reverse f))
               (a (append r (list-tail l 100000))))
          (loop (+ k 1) (+ tot (remainder (bm-sum a) 1000003) (length a)))))))

(define (bm-string)             ; number->string, string-append, substring, string=?, string->list
  (let loop ((i 0) (len 0) (hits 0) (chars 0))
    (if (= i 200000) (list len hits chars)
        (let* ((s (string-append "key-" (number->string i) "-" (number->string (* i 7))))
               (t (substring s 0 5)))
          (loop (+ i 1)
                (+ len (string-length s))
                (if (string=? t "key-1") (+ hits 1) hits)
                (+ chars (length (string->list s))))))))

(define (bm-random-list n)      ; a linear congruential sequence, small numbers only
  (let loop ((i 0) (x 1) (acc '()))
    (if (= i n) acc
        (let ((y (remainder (+ (* x 1103) 12345) 65521)))
          (loop (+ i 1) y (cons y acc))))))

(define (bm-sort)
  (let* ((l (bm-random-list 200000))
         (s (sort l <)))
    (list (length s) (car s) (list-ref s 100000) (car (last-pair s))
          (remainder (bm-sum (list-tail s 199990)) 1000003))))

(define (bm-hash)               ; integer and string keys
  (let ((h (make-ahash-table)))
    (let fill ((i 0))
      (when (< i 100000)
        (ahash-set! h i (* 2 i))
        (ahash-set! h (number->string i) i)
        (fill (+ i 1))))
    (let read ((i 0) (s 0) (n 0))
      (if (= i 100000) (list (remainder s 1000003) n)
          (let ((a (ahash-ref h i))
                (b (ahash-ref h (number->string i))))
            (read (+ i 1) (+ s a b) (if (= a (* 2 b)) (+ n 1) n)))))))

(define (bm-run name thunk)
  (let* ((t0 (texmacs-time))
         (r (thunk))
         (t1 (texmacs-time)))
    (display* "BENCH " name " " (- t1 t0) " " r "\n")
    (- t1 t0)))

(define (bm-all)
  (let* ((a (bm-run "fib30" (lambda () (bm-fib 30))))
         (f (bm-run "fib30c" (lambda () (set! bm-calls 0) (list (bm-cfib 30) bm-calls))))
         (b (bm-run "list" bm-list))
         (c (bm-run "string" bm-string))
         (d (bm-run "sort" bm-sort))
         (e (bm-run "hash" bm-hash)))
    (display* "BENCH total " (+ a f b c d e) " -\n")))

(display* "BENCH ready " (texmacs-time) " -\n")
(bm-all)
