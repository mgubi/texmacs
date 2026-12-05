
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; MODULE      : kbd-render.scm
;; DESCRIPTION : how the shortcuts of the keyboard are shown
;; COPYRIGHT   : (C) 1999  Joris van der Hoeven, 2026  Massimiliano Gubinelli
;;
;; This software falls under the GNU general public license version 3 or later.
;; It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
;; in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; A shortcut ("C-x S-a") written for the menus, the messages and the keys
;; shown on the canvas: the keys as the system writes them (the signs of
;; the Mac, or their names to translate), each in a render-key. Was
;; kbd_system_rewrite of Texmacs/Server/tm_config.cpp (docs/tau-design.md,
;; stage M).

(texmacs-module (kernel gui kbd-render))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The names of the keys
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (kbd-localize s . mod?)
  (if (and (pair? mod?) (car mod?))
      `(concat (localize ,s) "+")
      `(localize ,s)))

(define (kbd-mathop s) `(math (op ,s)))

(define section-sign (string (integer->char 159)))

(define (kbd-names-macos)
  (list (cons "S-" "<#21E7>")
        (cons "C-" "<#2303>")
        (cons "A-" "<#2325>")
        (cons "M-" "<#2318>")
        (cons "H-" (kbd-localize "Hyper"))
        (cons "windows" (kbd-localize "Windows"))
        (cons "capslock" "<#21EA>")
        (cons "return" "<#21A9>")
        (cons "delete" "<#2326>")
        (cons "backspace" "<#232B>")
        (cons "clear" "<#2327>")
        (cons "escape" "<#238B>")
        (cons "var" "<#21E5>")
        (cons "tab" "<#21E5>")
        (cons "left" "<#2190>")
        (cons "right" "<#2192>")
        (cons "up" "<#2191>")
        (cons "down" "<#2193>")
        (cons "home" "<#2196>")
        (cons "end" "<#2198>")
        (cons "pageup" "<#21DE>")
        (cons "pagedown" "<#21DF>")
        (cons "space" "<#2423>")
        (cons "section" section-sign)
        (cons "<less>" "<#3C>")
        (cons "<gtr>" "<#3E>")))

(define (kbd-names-qt)
  (list (cons "S-" (kbd-localize "Shift::keyboard" #t))
        (cons "C-" (kbd-localize "Ctrl::keyboard" #t))
        (cons "A-" (kbd-localize "Alt::keyboard" #t))
        (cons "M-" (kbd-localize "Meta::keyboard" #t))
        (cons "H-" (kbd-localize "Hyper::keyboard" #t))
        (cons "windows" (kbd-localize "Windows"))
        (cons "capslock" (kbd-localize "Capslock"))
        (cons "return" (kbd-localize "Return"))
        (cons "delete" (kbd-localize "Delete"))
        (cons "backspace" (kbd-localize "Backspace"))
        (cons "escape" (kbd-localize "Escape"))
        (cons "space" (kbd-localize "Space"))
        (cons "var" (kbd-localize "Tab"))
        (cons "tab" (kbd-localize "Tab"))
        (cons "left" (kbd-mathop "<leftarrow>"))
        (cons "right" (kbd-mathop "<rightarrow>"))
        (cons "up" (kbd-mathop "<uparrow>"))
        (cons "down" (kbd-mathop "<downarrow>"))
        (cons "home" (kbd-localize "Home"))
        (cons "end" (kbd-localize "End"))
        (cons "pageup" (kbd-localize "PageUp"))
        (cons "pagedown" (kbd-localize "PageDown"))
        (cons "section" section-sign)))

(define (kbd-names-plain)
  (list (cons "S-" "S-")
        (cons "C-" "C-")
        (cons "A-" "A-")
        (cons "M-" "M-")
        (cons "H-" "H-")
        (cons "windows" (kbd-localize "windows"))
        (cons "capslock" (kbd-localize "capslock"))
        (cons "return" (kbd-localize "return"))
        (cons "delete" (kbd-localize "delete"))
        (cons "backspace" (kbd-localize "backspace"))
        (cons "escape" (kbd-localize "escape"))
        (cons "space" (kbd-localize "space"))
        (cons "var" (kbd-localize "tab"))
        (cons "tab" (kbd-localize "tab"))
        (cons "left" (kbd-mathop "<leftarrow>"))
        (cons "right" (kbd-mathop "<rightarrow>"))
        (cons "up" (kbd-mathop "<uparrow>"))
        (cons "down" (kbd-mathop "<downarrow>"))
        (cons "home" (kbd-localize "home"))
        (cons "end" (kbd-localize "end"))
        (cons "pageup" (kbd-localize "pageup"))
        (cons "pagedown" (kbd-localize "pagedown"))
        (cons "section" section-sign)))

(define kbd-names-tables (make-ahash-table))

(define (kbd-names kind)
  ;; the names of the keys for the look of the system @kind
  (or (ahash-ref kbd-names-tables kind)
      (let ((t (make-ahash-table)))
        (for-each (lambda (p) (ahash-set! t (car p) (cdr p)))
                  (cond ((== kind "macos") (kbd-names-macos))
                        ((== kind "qt") (kbd-names-qt))
                        (else (kbd-names-plain))))
        (ahash-set! kbd-names-tables kind t)
        t)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; A shortcut as markup
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (simplify-concat l)
  ;; the items of @l, the concats in them flattened, the strings next to
  ;; each other joined, the empty ones left out (as simplify_concat)
  (let loop ((l l) (r '()))
    (cond ((null? l)
           (let ((r (reverse r)))
             (cond ((null? r) "")
                   ((null? (cdr r)) (car r))
                   (else (cons 'concat r)))))
          ((and (pair? (car l)) (== (caar l) 'concat))
           (loop (append (cdar l) (cdr l)) r))
          ((== (car l) "") (loop (cdr l) r))
          ((and (string? (car l)) (pair? r) (string? (car r)))
           (loop (cdr l) (cons (string-append (car r) (car l)) (cdr r))))
          (else (loop (cdr l) (cons (car l) r))))))

(define (kbd-render t macos-fonts? browser?)
  (cond (macos-fonts?
         `(render-key (with "font" "apple-lucida" "font-family" "rm"
                        (with "font-size" "0.7" ,t))))
        ;; The browser has no Lucida Grande: the keys are drawn in the font
        ;; of its menus, Fira Sans, and the signs of the Mac (U+2190 to
        ;; U+2423), which neither Fira nor the fonts of the documents have,
        ;; in STIX Two Math: else each font tried for a missing glyph is
        ;; downloaded first (eight fonts, 4 MB, for one command sign). The
        ;; range sends them there before the fallbacks of Fira, and the
        ;; family comes before the font, else the keys are in Fira Mono.
        (browser?
         `(render-key (with "font-family" "rm"
                        "font" "<#2190>:<#2423>=Stix Two Math,Fira Sans"
                        ,t)))
        (else `(render-key ,t))))

(define (kbd-prevails word mac?)
  ;; on a Mac, Alt and a character is typed as escape and the character
  (if (and mac? (string-starts? word "A-"))
      (let* ((ss (substring word 2 (string-length word)))
             (r (string-append "escape " ss))
             (ss* (if (string-starts? ss "S-")
                      (substring ss 2 (string-length ss))
                      ss)))
        (if (== (string-length ss*) 1) r word))
      word))

(define (ascii-lower? c) (and (char>=? c #\a) (char<=? c #\z)))
(define (ascii-upper? c) (and (char>=? c #\A) (char<=? c #\Z)))

(define (kbd-rewrite s kind case? macos-fonts? browser? mac?)
  (let* ((s (string-recompose (map (lambda (w) (kbd-prevails w mac?))
                                   (string-split s #\space))
                              " "))
         (names (kbd-names kind))
         (n (string-length s))
         (one? (and (in? kind '("macos" "qt")) (not case?))))
    (define (key ss)
      ;; the markup of one key or modifier
      (cond ((ahash-ref names ss) => (lambda (x) (list x)))
            ((and (== (string-length ss) 1) one?)
             (let ((c (string-ref ss 0)))
               (cond ((ascii-lower? c) (list (string (char-upcase c))))
                     ((ascii-upper? c) (list (ahash-ref names "S-") ss))
                     (else (list ss)))))
            (else (list ss))))
    (let loop ((i 0) (start 0) (r '()) (k '()))
      (if (or (== i n) (== (string-ref s i) #\-) (== (string-ref s i) #\space))
          (let* ((i (if (and (< i n) (== (string-ref s i) #\-)) (+ i 1) i))
                 (r (append r (key (substring s start i)))))
            (if (or (== i n) (== (string-ref s i) #\space))
                (let ((k (append k (list (kbd-render (simplify-concat r)
                                                     macos-fonts? browser?)))))
                  (if (== i n) (simplify-concat k)
                      (loop (+ i 1) (+ i 1) '() k)))
                (loop i i r k)))
          (loop (+ i 1) start r k)))))

(define kbd-rewrite-cache (make-ahash-table))

(tm-define (kbd-system-rewrite s)
  (:synopsis "The shortcut @s as the system writes it, as markup")
  (let* ((kind (cond ((use-macos-keys?) "macos")
                     ((qt-gui?) "qt")
                     (else "plain")))
         (case? (== (get-preference "case sensitive shortcuts") "on"))
         (macos-fonts? (use-macos-fonts?))
         (browser? (os-browser?))
         (laf (get-preference "look and feel"))
         (mac? (and (os-macos?) (in? laf '("default" "macos"))))
         (key (list s kind case? macos-fonts? browser? mac?)))
    (stree->tree
     (or (ahash-ref kbd-rewrite-cache key)
         (with r (kbd-rewrite s kind case? macos-fonts? browser? mac?)
           (ahash-set! kbd-rewrite-cache key r)
           r)))))
