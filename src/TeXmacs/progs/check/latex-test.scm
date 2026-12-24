;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; MODULE      : latex-test.scm
;; DESCRIPTION : tests of the conversion to and from LaTeX
;; COPYRIGHT   : (C) 2026  Massimiliano Gubinelli
;;
;; This software falls under the GNU general public license version 3 or later.
;; It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
;; in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; The LaTeX converters of convert/latex, through their registered entry
;; points (init-latex.scm):
;;
;;   - export: texmacs-stree -> latex-stree (texmacs->latex in tmtex.scm)
;;     -> latex-snippet (serialize-latex in texout.scm), and
;;     texmacs->latex-document for whole documents;
;;   - import: latex-snippet / latex-document -> texmacs-stree, through
;;     parse-latex / parse-latex-document and latex->texmacs (C++);
;;   - round trips TeXmacs -> LaTeX -> TeXmacs.
;;
;; The export options are passed explicitly (convert gives the options of
;; its caller precedence over the preferences), so that the checks do not
;; depend on the preferences of the user; no preference is set.
;;
;; The texmacs-stree -> latex-document converter is not used: it expands
;; the document in the view of its buffer (latex_expand in new_buffer.cpp)
;; and needs one; texmacs->latex-document is used instead.

(texmacs-module (check latex-test)
  (:use (check check-lib)
        (convert latex init-latex)
        (convert latex tmtex)
        (convert latex tmtex-pdflatex)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Helpers
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; the default values of the export options (init-latex.scm)
(define std-opts
  '(("texmacs->latex:encoding" . "ascii")
    ("texmacs->latex:use-macros" . "on")
    ("texmacs->latex:replace-style" . "on")
    ("texmacs->latex:expand-macros" . "on")
    ("texmacs->latex:indirect-bib" . "off")))

;; TeXmacs stree to a LaTeX snippet, with extra options before std-opts
(define (tl x . opts)
  (apply convert (cons* x "texmacs-stree" "latex-snippet"
                        (append opts std-opts))))

;; TeXmacs stree to the LaTeX stree of tmtex, before serialization
(define (ts x)
  (apply convert (cons* x "texmacs-stree" "latex-stree" std-opts)))

;; LaTeX snippet or document to a TeXmacs stree
(define (lt s) (convert s "latex-snippet" "texmacs-stree"))
(define (ld s) (convert s "latex-document" "texmacs-stree"))

;; a whole TeXmacs document to LaTeX
(define (td style body . init)
  (texmacs->latex-document
   `(document (TeXmacs "2.1") (style (tuple ,@style))
              ,@(if (null? init) '() `((initial (collection ,@init))))
              (body ,body))
   std-opts))

;; the body of an imported document
(define (body-of doc)
  (and (pair? doc)
       (with b (assoc 'body (cdr doc))
         (and b (cadr b)))))

;; the import of a block (an environment, a list) is a document with one
;; paragraph, where the export was given the block itself
(define (unblock t)
  (if (and (pair? t) (== (car t) 'document) (= (length t) 2)) (cadr t) t))

;; TeXmacs -> LaTeX -> TeXmacs
(define (round-trip x) (unblock (lt (tl x))))

;; the layout of the LaTeX output (indentation, line breaks) does not
;; matter in the larger cases: runs of white space become one space
(define (squash s)
  (let loop ((l (string->list s)) (acc '()) (space? #t))
    (cond ((null? l)
           (list->string (reverse (if (and (pair? acc) (== (car acc) #\space))
                                      (cdr acc) acc))))
          ((char-whitespace? (car l))
           (loop (cdr l) (if space? acc (cons #\space acc)) #t))
          (else (loop (cdr l) (cons (car l) acc) #f)))))

(define (tls x) (squash (tl x)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Export: text
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; the characters which are special in LaTeX are escaped; < and > are
;; the TeXmacs symbols <less> and <gtr>
(define (test-export-special)
  (check-group "export: special characters")
  (check= (tl "a%b&c_d#e$f{g}h~i^j\\k")
          "a\\%b\\&c\\_d\\#e\\$f\\{g\\}h\\~{}i\\^{}j\\textbackslash k")
  (check= (tl "100%") "100\\%")
  (check= (tl "<less>a<gtr>") "<a>")
  (check= (tl "a b") "a b")
  (check= (tl '(nbsp)) "~")
  ;; Cork quotes and dashes
  (check= (tl "\x10q\x11") "``q''")
  (check= (tl "\x15 \x16") "-- ---")
  (check= (tl "...") "..."))

;; accented letters are Cork bytes in TeXmacs strings; with the ascii
;; encoding they become accent commands, with utf-8 UTF-8 bytes and with
;; cork the Cork bytes themselves
(define (test-export-accents)
  (check-group "export: accented letters")
  (check= (tl "caf\xe9") "caf{\\'e}")
  (check= (tl "\xe0\xe8\xf6") "{\\`a}{\\`e}{\\\"o}")
  (check= (tl "\xc9") "{\\'E}")
  (check= (tl "\xff") "{\\ss}")
  (check= (tl "\xc0") "{\\`A}")
  (check= (tl "caf\xe9" '("texmacs->latex:encoding" . "utf-8"))
          "caf\xc3\xa9")
  (check= (tl "caf\xe9" '("texmacs->latex:encoding" . "cork"))
          "caf\xe9"))

;; content tags become TeXmacs macros (\tmem, defined in the preamble of
;; a document); font changes become \tmtext.. macros
(define (test-export-styles)
  (check-group "export: emphasis and fonts")
  (check= (tl '(em "x")) "{\\tmem{x}}")
  (check= (tl '(strong "x")) "{\\tmstrong{x}}")
  (check= (tl '(concat "a" (em "b") "c")) "a{\\tmem{b}}c")
  (check= (tl '(strong (em "x"))) "{\\tmstrong{{\\tmem{x}}}}")
  (check= (tl '(with "font-series" "bold" "x")) "\\tmtextbf{x}")
  (check= (tl '(with "font-shape" "italic" "x")) "\\tmtextit{x}")
  (check= (tl '(with "font-shape" "small-caps" "x")) "\\tmtextsc{x}")
  (check= (tl '(with "font-family" "tt" "x")) "\\tmtexttt{x}")
  (check= (tl '(with "font-family" "ss" "x")) "\\tmtextsf{x}")
  (check= (tl '(tt "x")) "{\\tmtt{x}}")
  (check= (tl '(with "color" "red" "x")) "\\tmcolor{red}{x}")
  (check= (tl '(small "x")) "{\\small{x}}")
  (check= (tl '(with "font-size" "1.41" "x")) "{\\Large x}")
  (check= (tl '(LaTeX)) "{\\LaTeX}")
  (check= (tl '(TeX)) "{\\TeX}")
  ;; without macros, the content tags are written in plain LaTeX
  (check= (tl '(em "x") '("texmacs->latex:use-macros" . "off"))
          "{{\\em x\\/}}")
  (check= (tl '(strong "x") '("texmacs->latex:use-macros" . "off"))
          "{\\textbf{x}}"))

(define (test-export-sections)
  (check-group "export: sections and paragraphs")
  (check= (tl '(section "Intro")) "\\section{Intro}")
  (check= (tl '(section* "Intro")) "\\section*{Intro}")
  (check= (tl '(subsection "S")) "\\subsection{S}")
  (check= (tl '(chapter "C")) "\\chapter{C}")
  (check= (tl '(paragraph "P")) "\\paragraph{P}")
  ;; paragraphs are separated by an empty line
  (check= (tl '(document "a" "b")) "a\n\nb")
  (check= (tl '(document (section "A") "text")) "\\section{A}\n\ntext")
  (check= (tl '(concat "a" (next-line) "b")) "a\\\\\nb")
  (check= (tl '(new-page)) "{\\newpage}")
  (check= (tl '(space "1em")) "\\quad"))

(define (test-export-lists)
  (check-group "export: lists")
  (check= (tl '(itemize (document (concat (item) "a") (concat (item) "b"))))
          "\\begin{itemize}\n  \\item a\n  \n  \\item b\n\\end{itemize}")
  (check= (tl '(enumerate (document (concat (item) "a"))))
          "\\begin{enumerate}\n  \\item a\n\\end{enumerate}")
  (check= (tl '(description (document (concat (item* "x") "a"))))
          "\\begin{description}\n  \\item[x] a\n\\end{description}"))

(define (test-export-references)
  (check-group "export: labels, references, notes")
  (check= (tl '(label "l")) "\\label{l}")
  (check= (tl '(concat "a" (label "x") "b")) "a\\label{x}b")
  (check= (tl '(reference "l")) "\\ref{l}")
  (check= (tl '(pageref "l")) "\\pageref{l}")
  (check= (tl '(eqref "l")) "\\eqref{l}")
  (check= (tl '(concat "a" (footnote "f"))) "a\\footnote{f}")
  (check= (tl '(cite "k")) "{\\cite{k}}")
  (check= (tl '(cite "k" "l")) "{\\cite{k,l}}")
  (check= (tl '(hlink "t" "http://x")) "\\href{http://x}{t}")
  (check= (tl '(url "http://x")) "{\\url{http://x}}")
  ;; ordinary keys are written as they are
  (check= (tl '(label "sec:a-b.c_d/e+f1")) "\\label{sec:a-b.c_d/e+f1}")
  (check= (tl '(reference "sec:a-b.c_d/e+f1")) "\\ref{sec:a-b.c_d/e+f1}")
  (check= (tl '(cite "Knuth:84" "b_c")) "{\\cite{Knuth:84,b_c}}"))

;; A key with a brace, a backslash, a comma, a percent sign, a hash, a space
;; or another special character cannot end its argument and start LaTeX (a
;; file read by \input, or a command run by \write18); the label, the
;; references and the citations write it in the same way.
(define (test-export-hostile-keys)
  (check-group "export: keys and addresses which are not plain")
  (with evil "a}\\input{/etc/passwd}\\x{"
    (with enc "a=7D=5Cinput=7B/etc/passwd=7D=5Cx=7B"
      (check= (tl `(label ,evil)) (string-append "\\label{" enc "}"))
      (check= (tl `(reference ,evil)) (string-append "\\ref{" enc "}"))
      (check= (tl `(pageref ,evil)) (string-append "\\pageref{" enc "}"))
      (check= (tl `(eqref ,evil)) (string-append "\\eqref{" enc "}"))
      (check= (tl `(cite ,evil "k")) (string-append "{\\cite{" enc ",k}}"))
      (check= (tl `(nocite ,evil)) (string-append "{\\nocite{" enc "}}"))
      (check= (tl `(hlink "t" ,(string-append "#" evil)))
              (string-append "\\hyperref[" enc "]{t}"))
      (check= (tl `(bibitem* "[1]" ,evil))
              (string-append "\\bibitem[[1]]{" enc "}"))))
  (check= (tl '(label "a b%c#d&e$f~g^h,i=j"))
          "\\label{a b=25c=23d=26e$f=7Eg=5Eh=2Ci=3Dj}")
  (check= (tl '(label "a=7D")) "\\label{a=3D7D}")
  ;; the keys of a BibTeX file keep their characters
  (check= (tl '(label "O'Neil94")) "\\label{O'Neil94}")
  (check= (tl '(cite "O'Neil94" "a@b" "key(1)" "k;1" "a_b$c"))
          "{\\cite{O'Neil94,a@b,key(1),k;1,a_b$c}}")
  (check= (tl '(label "a[1]")) "\\label{a=5B1=5D}")
  (check= (tl '(label "<#7D>x")) "\\label{=u00007Dx}")
  (check= (tl '(cite-detail "a_b#" "p")) "{\\cite[p]{a_b=23}}")
  (check= (tl '(cite-author "a}b")) "{\\citeauthor{a=7Db}}")
  (check= (tl '(cite-year "a}b")) "{\\citeyear{a=7Db}}")
  (check= (tl '(cite-raw "a}b" "c")) "{\\citealp{a=7Db,c}}")
  (check= (tl '(cite-textual "a}b")) "{\\citet{a=7Db}}")
  (check= (tl '(bibitem* "a}b")) "\\bibitem{a=7Db}")
  (check= (tl '(smart-ref "a}b" "c")) "\\Cref{a=7Db,c}")
  (check= (tl '(cite "k,l")) "{\\cite{k=2Cl}}")
  (check= (tl '(label "<#4E2D>x")) "\\label{=u004E2Dx}")
  ;; addresses
  (check= (tl '(hlink "t" "http://a/b}\\input{x}\\z{"))
          "\\href{http://a/b\\%7D\\%5Cinput\\%7Bx\\%7D\\%5Cz\\%7B}{t}")
  (check= (tl '(hlink "t" "http://a/b%20c#d?x=1&y=2_3~4"))
          "\\href{http://a/b\\%20c\\#d?x=1&y=2\\_3~4}{t}")
  (check= (tl '(href "http://a/b}\\input{x}\\z{"))
          "\\url{http://a/b\\%7D\\%5Cinput\\%7Bx\\%7D\\%5Cz\\%7B}")
  (check= (tl '(href "http://a/b%c#d_e~f"))
          "\\url{http://a/b\\%c\\#d_e~f}")
  (check= (tl '(href "http://x")) "\\url{http://x}")
  ;; in a formula, an address is written as in the text, not cut at its
  ;; operators as a formula (#821)
  (check= (tl '(with "mode" "math"
                 (concat "x+" (hlink "y" "https://example.org/a_b") "+z")))
          "$x + \\href{https://example.org/a\\_b}{y} + z$")
  (check= (tl '(math (hlink "y" "http://a/b-c?d=1,e(2)#f")))
          "$\\href{http://a/b-c?d=1,e(2)\\#f}{y}$")
  (check= (tl '(math (hlink "y" "#sec:a-b")))
          "$\\hyperref[sec:a-b]{y}$")
  (check= (tl '(math (concat "x+" (href "https://example.org/a_b-2"))))
          "$x + \\url{https://example.org/a_b-2}$")
  (check= (tl '(math (hlink "y" "https://example.org/a_b"))
              '("texmacs->latex:mathjax" . "on"))
          "\\href{https://example.org/a\\_b}{y}")
  ;; lengths, languages, names and files
  (with evil "x}\\input{/etc/hostname}\\y{"
    (check= (tls `(hspace ,evil)) "{\\hspace{xinput/etc/hostnamey}}")
    (check= (tls `(vspace ,evil)) "{\\vspace{xinput/etc/hostnamey}}")
    (check= (tl '(hspace "1cm plus 1fill")) "{\\hspace{1cm plus 1fill}}")
    (check= (tl '(hspace "1par")) "{\\hspace{1\\columnwidth}}")
    (check= (tl `(with "language" ,evil "x"))
            "\\foreignlanguage{xinputetchostnamey}{x}")
    (check= (tl `(big ,evil)) "\\bignone")
    (check= (tl `(,(string->symbol evil) "abc"))
            "{\\xinputetchostnamey{abc}}")
    (check= (ts `(tformat (cwith "1" "1" "1" "1" "cell-halign" "l}\\input{x}\\y{")
                          (table (row (cell "a")))))
            '((!begin "tabular" "l") (!table (!row "a"))))
    (check= (ts `(tformat (cwith "1" "1" "1" "1" "cell-halign" "r")
                          (table (row (cell "a")))))
            '((!begin "tabular" "r") (!table (!row "a"))))
    ;; symbols which are not converted, delimiters, theorem titles, floats
    (let ((nopwn (lambda (t) (not (string-occurs? "\\input{pwn}" (tls t)))))
          (p "x}\\input{pwn}\\y{"))
      (check-true (nopwn `(concat "a" ,(string-append "<" p ">") "b")))
      (check-true (nopwn `(with "mode" "math" (concat "a" ,(string-append "<" p ">")))))
      (check-true (nopwn `(with "mode" "math" (left ,p))))
      (check-true (nopwn `(with "mode" "math" (right ,p))))
      (check-true (nopwn `(with "mode" "math" (mid ,p))))
      (check-true (nopwn `(new-theorem "thm" ,p)))
      (check-true (nopwn `(new-remark "rem" ,p)))
      (check-true (nopwn `(float "figure" ,(string-append "h]" p) (document "x"))))
      (check-true (nopwn `(wide-float "figure" ,(string-append "h]" p) "x"))))
    (let ((nopwn (lambda (t) (not (string-occurs? "\\input{pwn}" (tls t)))))
          (p "x}\\input{pwn}\\y{"))
      (for (pre '("cal-" "bbb-" "frak-" "b-" "b-up-" "up-" "b-cal-"))
        (check-true (nopwn `(with "mode" "math" ,(string-append "<" pre p ">")))))
      (check-true (nopwn `(with "mode" "math" (around* "(" "x" ,p)))))
    (check-true (string-occurs? "\\left\\{"
                                (tls '(with "mode" "math" (around* "{" (frac "a" "b") "}")))))
    (check-true (string-occurs? "\\right\\}"
                                (tls '(with "mode" "math" (around* "{" (frac "a" "b") "}")))))
    (check-true (string-occurs? "\\left("
                                (tls '(with "mode" "math" (around* "(" (frac "a" "b") ")")))))
    (check-false (string-occurs? "input{pwn}" (tls "<#x}\\input{pwn}\\y{>")))
    (check-false (string-occurs? "input{pwn}" (tls '(concat "a" "<#x}\\input{pwn}\\y{>"))))
    (check-false (string-occurs? "input{pwn}" (tls '(|a}\\input{pwn}\\y{| "z"))))
    (check= (tls '(with "mode" "math" "<mathcal-A>")) (tls '(with "mode" "math" "<mathcal-A>")))
    (check= (tls '(wide-tabular (tformat (table (row (cell "a"))))))
            "{\\noindent}\\begin{tabularx}{1.0\\textwidth}{@{}X@{}} a \\end{tabularx}")
    (check= (tls '(new-theorem "thm" "Theorem")) "\\newtheorem{thm}{Theorem}")
    (check= (tls '(float "figure" "htb" (document "x")))
            "\\begin{figure}[htb] x \\caption{} \\end{figure}")
    (check= (tmtex-file-name-safe? "a^^5cb.png") #f)
    (check= (tmtex-file-name-safe? "a}b.png") #f)
    (check= (tmtex-file-name-safe? "a b-c_d.png") #t)
    (check= (tmtex-safe-file-names "plain") "plain")
    (check= (tmtex-safe-file-names evil) "x__input_/etc/hostname__y_")
    (check= (tex-env-name "my-env*") "myenv*")
    (check= (tex-env-name evil) "xinputetchostnamey")))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Export: mathematics
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (test-export-math)
  (check-group "export: formulas")
  (check= (tl '(math "<alpha>+<infty>")) "$\\alpha + \\infty$")
  (check= (tl '(math "a<leq>b")) "$a \\leq b$")
  (check= (tl '(math "a<cdot>b<times>c")) "$a \\cdot b \\times c$")
  (check= (tl '(math "<varepsilon><Gamma>")) "$\\varepsilon \\Gamma$")
  (check= (tl '(math "<partial>f")) "$\\partial f$")
  (check= (tl '(math "sin x")) "$\\sin x$")
  (check= (tl '(math "<bbb-R>")) "$\\mathbb{R}$")
  (check= (tl '(math "<cal-A>")) "$\\mathcal{A}$")
  (check= (tl '(math "<b-x>")) "$\\tmmathbf{x}$")
  ;; an underscore in a formula is a character, not a subscript
  (check= (tl '(math "a_b")) "$a\\_b$")
  (check= (tl '(math (frac "a" "b"))) "$\\frac{a}{b}$")
  (check= (tl '(math (frac "1" (concat "1" "+" (frac "1" "x")))))
          "$\\frac{1}{1 + \\frac{1}{x}}$")
  (check= (tl '(math (sqrt "x"))) "$\\sqrt{x}$")
  (check= (tl '(math (sqrt "x" "3"))) "$\\sqrt[3]{x}$")
  (check= (tl '(math (concat "x" (rsub "i") (rsup "2")))) "$x_i^2$")
  (check= (tl '(math (concat "x" (rsub "i+1")))) "$x_{i + 1}$")
  ;; several letters in a row are an operator name
  (check= (tl '(math (concat "x" (rsub "ij")))) "$x_{\\tmop{ij}}$")
  (check= (tl '(math (concat "x" (rprime "'")))) "$x'$")
  (check= (tl '(math (concat "a" (lsub "b")))) "$a {}_b$")
  (check= (tl '(math (binom "n" "k"))) "$\\binom{n}{k}$")
  (check= (tl '(math (concat "a" (text "if") "b"))) "$a \\text{if} b$"))

;; LaTeX's \boxed is the boxed macro; a frame is \fbox in text, but \fbox
;; typesets its argument as text, so a frame in a formula is \boxed
(define (test-export-boxes)
  (check-group "export: boxes")
  (check= (tl '(math (boxed (concat "x" (rsup "2") "+" (frac "1" "2")))))
          "$\\boxed{x^2 + \\frac{1}{2}}$")
  (check= (tl '(equation* (document (boxed (concat "y=" (frac "1" "3"))))))
          "\\[ \\boxed{y = \\frac{1}{3}} \\]")
  (check= (tl '(boxed "x")) "$\\boxed{x}$")
  (check= (tl '(frame (concat "text " (math "a")))) "\\fbox{text $a$}")
  (check= (tl '(frame (concat "x" (rsup "2")))) "\\fbox{x\\tmrsup{2}}")
  (check= (tl '(math (frame (concat "x" (rsup "2"))))) "$\\boxed{x^2}$")
  (check= (tl '(fcolorbox "red" "yellow" "warn"))
          "\\fcolorbox{red}{yellow}{warn}")
  (check= (tl '(colored-frame "yellow" "hi")) "\\colorbox{yellow}{hi}")
  (check-true (string-contains?
               (td '("generic") '(document (concat "a " (math (boxed "x")))))
               "\\usepackage{amsmath}")))

(define (test-export-big)
  (check-group "export: big operators and delimiters")
  (check= (tl '(math (concat (big "sum") (rsub "i") "x"))) "$\\sum_i x$")
  (check= (tl '(math (concat (big "int") (rsub "0") (rsup "1") "f")))
          "$\\int_0^1 f$")
  (check= (tl '(math (concat (big "prod") (rsub "i") "a"))) "$\\prod_i a$")
  (check= (tl '(math (concat (big "cup") "A"))) "$\\bigcup A$")
  ;; the big operator of uplus is pluscup in TeXmacs (#1078)
  (check= (tl '(math (concat (big "pluscup") "A"))) "$\\biguplus A$")
  (check= (tl '(math (concat (big "uplus") "A"))) "$\\biguplus A$")
  ;; delimiters which do not stretch in the source are written as such
  (check= (tl '(math (around* "(" "x" ")"))) "$(x)$")
  (check= (tl '(math (around* "[" "x" ")"))) "$[x)$")
  (check= (tl '(math (around* "<langle>" "x" "<rangle>")))
          "$\\langle x \\rangle$")
  (check= (tl '(math (around* "<lfloor>" "x" "<rfloor>")))
          "$\\lfloor x \\rfloor$")
  (check= (tl '(math (concat "f" (around* "(" "x" ")")))) "$f (x)$"))

(define (test-export-accents-math)
  (check-group "export: math accents")
  (check= (tl '(math (wide "x" "^"))) "$\\hat{x}$")
  (check= (tl '(math (wide "x" "<hat>"))) "$\\hat{x}$")
  (check= (tl '(math (wide "x" "~"))) "$\\tilde{x}$")
  (check= (tl '(math (wide "x" "<bar>"))) "$\\bar{x}$")
  (check= (tl '(math (wide "x" "<vect>"))) "$\\vec{x}$")
  (check= (tl '(math (wide "x" "<dot>"))) "$\\dot{x}$")
  (check= (tl '(math (wide "x" "<ddot>"))) "$\\ddot{x}$")
  (check= (tl '(math (wide "x" "<check>"))) "$\\check{x}$")
  (check= (tl '(math (wide "x" "<breve>"))) "$\\breve{x}$")
  (check= (tl '(math (wide* "x" "<bar>"))) "$\\underline{x}$"))

;; matrices are arrays between stretched delimiters
(define (test-export-matrices)
  (check-group "export: matrices")
  (check= (tl '(math (matrix (tformat (table (row (cell "a") (cell "b"))
                                             (row (cell "c") (cell "d")))))))
          (string-append "$\\left(\\begin{array}{cc}\n  a & b\\\\\n"
                         "  c & d\n\\end{array}\\right)$"))
  (check= (tls '(math (det (tformat (table (row (cell "a") (cell "b")))))))
          "$\\left|\\begin{array}{cc} a & b \\end{array}\\right|$")
  (check= (tls '(math (choice (tformat (table (row (cell "a") (cell "b")))))))
          "$\\left\\{\\begin{array}{ll} a & b \\end{array}\\right.$"))

;; numbered rows of eqnarray and align carry \nonumber unless they have an
;; eq-number
(define (test-export-equations)
  (check-group "export: equations")
  (check= (tl '(equation* (document "x=1"))) "\\[ x = 1 \\]")
  (check= (tl '(equation (document "x=1")))
          "\\begin{equation}\n  x = 1\n\\end{equation}")
  (check= (tls '(equation (document (concat "x=1" (label "e")))))
          "\\begin{equation} x = 1 \\label{e} \\end{equation}")
  (check= (tl '(eqnarray* (document (tformat (table
                                              (row (cell "a") (cell "=") (cell "b"))
                                              (row (cell "c") (cell "=") (cell "d")))))))
          "\\begin{eqnarray*}\n  a & = & b\\\\\n  c & = & d\n\\end{eqnarray*}")
  (check= (tls '(eqnarray (document (tformat (table
                                              (row (cell "a") (cell "=") (cell "b")))))))
          "\\begin{eqnarray} a & = & b \\nonumber \\end{eqnarray}")
  (check= (tls '(align (document (tformat (table (row (cell "a") (cell "=b")))))))
          "\\begin{align} a & = b \\nonumber \\end{align}"))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Export: tables and environments
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; tables at the level of the LaTeX stree, as in the (commented out) table
;; tests of convert/latex/test-tmtex.scm, whose expectations still hold:
;; tabular is left aligned, tabular* centered, block has rules everywhere
(define (test-export-tables)
  (check-group "export: tables")
  (with t '(table (row (cell "a")))
    (check= (ts t) '((!begin "tabular" "l") (!table (!row "a"))))
    (check= (ts `(tformat ,t)) '((!begin "tabular" "l") (!table (!row "a"))))
    (check= (ts `(tabular (tformat ,t)))
            '((!begin "tabular" "l") (!table (!row "a"))))
    (check= (ts `(tabular* (tformat ,t)))
            '((!begin "tabular" "c") (!table (!row "a"))))
    (check= (ts `(block (tformat ,t)))
            '((!begin "tabular" "|l|") (!table (hline) (!row "a") (hline))))
    (check= (ts `(block* (tformat ,t)))
            '((!begin "tabular" "|c|") (!table (hline) (!row "a") (hline)))))
  (with t '(table (row (cell "a") (cell "b")) (row (cell "c") (cell "d")))
    (check= (ts `(tabular* (tformat (cwith "1" "-1" "1" "1" "cell-halign" "r")
                                    ,t)))
            '((!begin "tabular" "rc") (!table (!row "a" "b") (!row "c" "d"))))
    (check= (ts `(tabular* (tformat (cwith "1" "-1" "1" "-1" "cell-halign" "r")
                                    ,t)))
            '((!begin "tabular" "rr") (!table (!row "a" "b") (!row "c" "d"))))
    (check= (ts `(tabular* (tformat (cwith "1" "1" "1" "-1" "cell-bborder" "1ln")
                                    ,t)))
            '((!begin "tabular" "cc")
              (!table (!row "a" "b") (hline) (!row "c" "d"))))
    (check= (ts `(tabular* (tformat (cwith "1" "-1" "1" "1" "cell-rborder" "1ln")
                                    ,t)))
            '((!begin "tabular" "c|c") (!table (!row "a" "b") (!row "c" "d"))))
    (check= (tl `(tabular (tformat ,t)))
            "\\begin{tabular}{ll}\n  a & b\\\\\n  c & d\n\\end{tabular}"))
  (check= (tls '(block (tformat (table (row (cell "a") (cell "b"))))))
          "\\begin{tabular}{|l|l|} \\hline a & b\\\\ \\hline \\end{tabular}"))

(define (test-export-environments)
  (check-group "export: theorems and environments")
  (check= (tl '(theorem (document "T")))
          "\\begin{theorem}\n  T\n\\end{theorem}")
  (check= (tls '(lemma (document "T"))) "\\begin{lemma} T \\end{lemma}")
  (check= (tls '(theorem* (document "T"))) "\\begin{theorem*} T \\end{theorem*}")
  (check= (tl '(proof (document "a" "b")))
          "\\begin{proof}\n  a\n  \n  b\n\\end{proof}")
  (check= (tls '(abstract (document "a"))) "\\begin{abstract} a \\end{abstract}")
  (check= (tls '(quote-env (document "q"))) "\\begin{quoteenv} q \\end{quoteenv}")
  (check= (tl '(center (document "c"))) "{\\center{c}}"))

;; inline verbatim escapes as text does; a verbatim block is alltt
(define (test-export-verbatim)
  (check-group "export: verbatim")
  (check= (tl '(verbatim "a%b")) "\\tmverbatim{a\\%b}")
  (check= (tl '(verbatim "a\\b{c}")) "\\tmverbatim{a\\textbackslash b\\{c\\}}")
  (check= (tl '(verbatim "$x$")) "\\tmverbatim{\\$x\\$}")
  (check= (tl '(verbatim (document "a" "b")))
          "\\begin{alltt}\na\nb\n\\end{alltt}")
  (check= (tl '(code (document "x")))
          "\\begin{tmcode}\nx\n\\end{tmcode}")
  ;; the characters with no Cork byte are kept (#824): in UTF-8 with the
  ;; ascii and utf-8 encodings, as Cork letters are, and as their LaTeX
  ;; command with the cork encoding; <less> stays <
  (check= (tl '(verbatim (document "<#430>x")))
          "\\begin{alltt}\n\xd0\xb0x\n\\end{alltt}")
  (check= (tl '(verbatim (document "<#430>x"))
              '("texmacs->latex:encoding" . "utf-8"))
          "\\begin{alltt}\n\xd0\xb0x\n\\end{alltt}")
  (check= (tl '(verbatim (document "<#430>x"))
              '("texmacs->latex:encoding" . "cork"))
          "\\begin{alltt}\n{\\cyra}x\n\\end{alltt}")
  (check= (tl '(verbatim (document "a<less>b<#4E2D>")))
          "\\begin{alltt}\na<b\xe4\xb8\xad\n\\end{alltt}")
  (check= (tl '(cpp-code (document "// <#430>")))
          "\\begin{tmcode}[cpp]\n// \xd0\xb0\n\\end{tmcode}")
  ;; with cork, a character with no LaTeX command is left out (its UTF-8
  ;; bytes would be other letters in a Cork file)
  (check= (tl '(verbatim (document "<alpha>x"))
              '("texmacs->latex:encoding" . "cork"))
          "\\begin{alltt}\nx\n\\end{alltt}")
  ;; the characters of an address are in UTF-8 percent codes, in every
  ;; encoding: a LaTeX command would break it
  (for (enc '("ascii" "cork" "utf-8"))
    (check= (tl '(href "http://e.org/<#430>_a<less>")
                (cons "texmacs->latex:encoding" enc))
            "\\url{http://e.org/\\%D0\\%B0_a\\%3C}")
    (check= (tl '(hlink "x" "http://e.org/<#430>#c")
                (cons "texmacs->latex:encoding" enc))
            "\\href{http://e.org/\\%D0\\%B0\\#c}{x}")))

;; user macros are exported as \newcommand
(define (test-export-macros)
  (check-group "export: macros")
  (check= (tl '(assign "foo" (macro "bar"))) "\\newcommand{\\foo}{bar}")
  (check= (tl '(concat (assign "foo" (macro "x" (concat "[" (arg "x") "]")))
                       (foo "y")))
          "\\newcommand{\\foo}[1]{[#1]}{\\foo{y}}"))

;; whole documents: class, babel, the preamble with the TeXmacs macros
;; and theorem environments which the body uses, the title
(define (test-export-documents)
  (check-group "export: documents")
  (with s (td '("article")
              '(document (doc-data (doc-title "T")
                                   (doc-author (author-data (author-name "A"))))
                         (section "Intro")
                         (concat "Hello " (em "w") " " (math (frac "a" "b")))
                         (theorem (document "x"))))
    (check-true (string-starts? s "\\documentclass{article}\n"))
    (check-true (string-contains? s "\\usepackage[english]{babel}"))
    (check-true (string-contains? s "\\newcommand{\\tmem}[1]{{\\em #1\\/}}"))
    (check-true (string-contains? s "\\newtheorem{theorem}{Theorem}"))
    (check-true (string-contains? s "\\title{T}"))
    (check-true (string-contains? s "\\author{A}"))
    (check-true (string-contains? s "\\maketitle"))
    (check-true (string-contains? s "\\section{Intro}"))
    (check-true (string-contains? s "Hello {\\tmem{w}} $\\frac{a}{b}$"))
    (check-true (string-contains? s "\\begin{theorem}\n  x\n\\end{theorem}"))
    (check-true (string-ends? s "\\end{document}\n")))
  ;; no macro is defined when none is used
  (check= (squash (td '("book") '(document (chapter "C") "x")))
          (string-append "\\documentclass{book} \\usepackage[english]{babel} "
                         "\\begin{document} \\chapter{C} x \\end{document}"))
  (check= (squash (td '("generic") '(document "x")
                      '(associate "language" "french")))
          (string-append "\\documentclass{article} "
                         "\\usepackage[french]{babel} "
                         "\\begin{document} x \\end{document}")))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Import: text
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (test-import-special)
  (check-group "import: special characters")
  (check= (lt "a\\%b\\&c\\_d\\#e\\$f\\{g\\}h\\~{}i\\^{}j\\textbackslash k")
          "a%b&c_d#e$f{g}h~i^j\\k")
  (check= (lt "<") "<less>")
  (check= (lt ">") "<gtr>")
  (check= (lt "~") '(nbsp))
  (check= (lt "``q''") "\x10q\x11")
  (check= (lt "--") "\x15")
  (check= (lt "---") "\x16")
  (check= (lt "\\dots") "...")
  ;; the space after a control word belongs to it
  (check= (lt "x \\ldots y") "x ...y")
  ;; accents become Cork bytes
  (check= (lt "caf\\'e") "caf\xe9")
  (check= (lt "caf{\\'e}") "caf\xe9")
  (check= (lt "\\`a\\\"o") "\xe0\xf6")
  (check= (lt "\\ss{} \\o{} \\AA") "\xff \xf8 \xc5"))

(define (test-import-styles)
  (check-group "import: emphasis and fonts")
  (check= (lt "\\emph{x}") '(em "x"))
  (check= (lt "\\textbf{x}") '(with "font-series" "bold" "x"))
  (check= (lt "{\\bf x}") '(with "font-series" "bold" "x"))
  (check= (lt "\\textit{x}") '(with "font-shape" "italic" "x"))
  (check= (lt "\\texttt{x}") '(with "font-family" "tt" "x"))
  (check= (lt "\\textsuperscript{a}") '(rsup "a"))
  ;; a space which begins the argument of a command of text is typeset
  (check= (lt "a\\textbf{ b}") '(concat "a" (with "font-series" "bold" " b")))
  (check= (lt "a\\emph{ b}") '(concat "a" (em " b")))
  (check= (lt "a\\mbox{ b }c") "a b c")
  (check= (lt "$a,\\text{ if }b$") '(math (concat "a," (text " if ") "b")))
  (check= (lt "\\section{ Intro}") '(section "Intro")))

(define (test-import-sections)
  (check-group "import: sections, paragraphs, spaces")
  (check= (lt "\\section{Intro}") '(section "Intro"))
  (check= (lt "\\section*{Intro}") '(section* "Intro"))
  (check= (lt "\\subsection{S}") '(subsection "S"))
  (check= (lt "\\section{A}\n\ntext") '(document (section "A") "text"))
  (check= (lt "a\n\nb") '(document "a" "b"))
  (check= (lt "a\\\\b") '(concat "a" (next-line) "b"))
  (check= (lt "\\noindent a") '(concat (no-indent) "a"))
  (check= (lt "\\newpage") '(new-page))
  (check= (lt "\\quad") '(space "1em"))
  (check= (lt "\\hspace{2em}") '(space "2em"))
  (check= (lt "\\vspace{1cm}") '(vspace "1cm"))
  (check= (lt "\\bigskip") '(vspace "2fn")))

;; Sources which end in the middle of a construct: the parser looked at the
;; byte after the end of the source (#561). A normal build reads a harmless
;; byte there; only a build with ASan (--enable-sanitizers=address
;; --disable-fastalloc) aborts, and only for strings whose length is a
;; multiple of 4 below 24 or a power of two, as all of these are.
(define (lt-returns? s)
  (with r (lt s) (or (string? r) (pair? r))))

(define (test-import-truncated)
  (check-group "import: sources which end too early")
  (for (s (list "abc\\" "a\n  " "$a$$" "abc\\quad" "\\def" "xyz\\def\\"
                "\\setlength{\\" "\\setlength x" "\\cmidrule[ab" "\\cmidrule(ab"
                "\\multirow{22" "x  \\multirow" " x \\category"))
    (check-true (lt-returns? s))))

(define (test-import-lists)
  (check-group "import: lists")
  (check= (lt "\\begin{itemize}\n\\item a\n\\item b\n\\end{itemize}")
          '(document (itemize (document (concat (item) "a")
                                        (concat (item) "b")))))
  (check= (lt "\\begin{enumerate}\\item a\\end{enumerate}")
          '(document (enumerate (document (concat (item) "a")))))
  (check= (lt "\\begin{description}\\item[x] a\\end{description}")
          '(document (description (document (concat (item* "x") "a")))))
  (check= (lt "\\begin{itemize}\\item[*] a\\end{itemize}")
          '(document (itemize (document (concat (item* "*") "a")))))
  ;; the options of enumitem are dropped, the lists kept
  (check= (lt "\\begin{itemize}[nosep]\n\\item a\n\\item b\n\\end{itemize}")
          '(document (itemize (document (concat (item) "a")
                                        (concat (item) "b")))))
  (check= (lt "\\begin{description}[style=nextline]\\item[x] a\\end{description}")
          '(document (description (document (concat (item* "x") "a")))))
  (check= (lt "\\begin{compactitem}[nosep]\\item a\\end{compactitem}")
          '(document (itemize (document (concat (item) "a")))))
  (check= (lt "\\begin{enumerate}[label=(\\alph*)]\\item \\href{http://x.org}{x}\\end{enumerate}")
          '(document (enumerate (document (concat (item) (hlink "x" "http://x.org")))))))

(define (test-import-references)
  (check-group "import: labels, references, notes")
  (check= (lt "\\label{l}") '(label "l"))
  (check= (lt "\\ref{l}") '(reference "l"))
  (check= (lt "\\pageref{l}") '(pageref "l"))
  (check= (lt "a\\footnote{f}") '(concat "a" (footnote "f")))
  (check= (lt "\\cite{k}") '(cite "k"))
  (check= (lt "\\cite{ab,cd}") '(cite "ab" "cd"))
  (check= (lt "\\cite{a, bc}") '(cite "a" "bc"))
  ;; keys of one character, also the last one
  (check= (lt "\\cite{ab,c}") '(cite "ab" "c"))
  (check= (lt "\\cite{a,b,c}") '(cite "a" "b" "c"))
  (check= (lt "\\cite[p. 3]{k}") '(cite-detail "k" "p. 3"))
  (check= (lt "\\href{http://x}{t}") '(hlink "t" "http://x")))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Import: mathematics
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; the importer adds the invisible multiplications and the stretched
;; delimiters (around*) of TeXmacs formulas
(define (test-import-math)
  (check-group "import: formulas")
  (check= (lt "$\\alpha+\\infty$") '(math "<alpha>+<infty>"))
  (check= (lt "$a \\leq b$") '(math "a<leq>b"))
  (check= (lt "$<$") '(math "<less>"))
  (check= (lt "$\\mathbb{R}$") '(math "<bbb-R>"))
  (check= (lt "$\\mathcal{A}$") '(math "<cal-A>"))
  (check= (lt "$\\mathbf{x}$") '(math "<b-up-x>"))
  ;; an operator name is followed by the space of application, like \sin
  (check= (lt "$\\operatorname{rank} A$")
          '(math (concat (math-up "rank") " A")))
  ;; a text separates the factors around it: no multiplication across it
  (check= (lt "$a\\text{if}b$") '(math (concat "a" (text "if") "b")))
  ;; (the space which begins the argument of \text is kept, as in LaTeX)
  (check= (lt "$x\\text{ for all }y$")
          '(math (concat "x" (text " for all ") "y")))
  (check= (lt "$ab$") '(math "a*b"))
  (check= (lt "$\\frac{a}{b}$") '(math (frac "a" "b")))
  (check= (lt "$a\\over b$") '(math (frac "a" "b")))
  (check= (lt "$\\sqrt{x}$") '(math (sqrt "x")))
  (check= (lt "$\\sqrt[3]{x}$") '(math (sqrt "x" "3")))
  (check= (lt "$x_i^2$") '(math (concat "x" (rsub "i") (rsup "2"))))
  (check= (lt "$\\sum_i x$") '(math (concat (big "sum") (rsub "i") "x")))
  (check= (lt "$\\biguplus_i x$")
          '(math (concat (big "pluscup") (rsub "i") "x")))
  (check= (lt "$\\left(x\\right)$") '(math (around* "(" "x" ")")))
  (check= (lt "$\\left[x\\right)$") '(math (around* "[" "x" ")")))
  (check= (lt "$x\\,y\\;z$")
          '(math (concat "x*" (space "0.17em") "y*" (space "0.27em") "z")))
  (check= (lt "$\\hat{x}$") '(math (wide "x" "^")))
  (check= (lt "$\\tilde x$") '(math (wide "x" "~")))
  (check= (lt "$\\overline{x}$") '(math (wide "x" "<bar>")))
  (check= (lt "$\\dot x \\ddot y$")
          '(math (concat (wide "x" "<dot>") (wide "y" "<ddot>"))))
  (check= (lt "$\\underline{u}$") '(math (wide* "u" "<bar>"))))

;; the optional width and position of \framebox and \makebox are dropped
(define (test-import-boxes)
  (check-group "import: boxes")
  (check= (lt "$\\boxed{x^2+\\frac{1}{2}}$")
          '(math (boxed (concat "x" (rsup "2") "+" (frac "1" "2")))))
  (check= (lt "\\[\\boxed{y=\\frac13}\\]")
          '(document (equation* (document (boxed (concat "y=" (frac "1" "3")))))))
  (check= (lt "\\begin{equation*}\\boxed{a=b}\\end{equation*}")
          '(document (equation* (document (boxed "a=b")))))
  (check= (lt "\\fbox{text $a$}") '(frame (concat "text " (math "a"))))
  (check= (lt "\\framebox{plain}") '(frame "plain"))
  (check= (lt "\\framebox[3cm]{w}") '(frame "w"))
  (check= (lt "\\framebox[3cm][c]{centered}") '(frame "centered"))
  (check= (lt "a \\framebox[2cm][r]{$x$} b")
          '(concat "a " (frame (math "x")) " b"))
  (check= (lt "\\makebox{mb}") "mb")
  (check= (lt "\\makebox[2cm]{mb}") "mb")
  (check= (lt "\\makebox[3cm][r]{right}") "right")
  ;; (a text ends the implicit product: no * before it, #271)
  (check= (lt "$a \\makebox[1cm][l]{t u} b$")
          '(math (concat "a" (text "t u") "b")))
  (check= (lt "\\fcolorbox{red}{yellow}{warn}")
          '(fcolorbox "red" "yellow" "warn"))
  (check= (lt "\\colorbox{yellow}{hi}") '(colored-frame "yellow" "hi")))

(define (test-import-matrices)
  (check-group "import: matrices")
  (check= (lt "$\\begin{pmatrix}a&b\\\\c&d\\end{pmatrix}$")
          '(math (matrix (tformat (table (row (cell "a") (cell "b"))
                                         (row (cell "c") (cell "d")))))))
  (check= (lt "$\\begin{matrix}a\\end{matrix}$")
          '(math (tabular* (tformat (table (row (cell "a")))))))
  (check= (lt "$\\begin{cases}a & b\\end{cases}$")
          '(math (choice (tformat (table (row (cell "a") (cell "b"))))))))

(define (test-import-equations)
  (check-group "import: equations")
  (check= (lt "\\[ x = 1 \\]") '(document (equation* (document "x=1"))))
  (check= (lt "\\begin{equation}x=1\\end{equation}")
          '(document (equation (document "x=1"))))
  (check= (lt "\\begin{equation}x=1\\label{e}\\end{equation}")
          '(document (equation (document (concat "x=1" (label "e"))))))
  (check= (lt "\\begin{eqnarray*}a&=&b\\end{eqnarray*}")
          '(document (eqnarray* (document (tformat (table
                                  (row (cell "a") (cell "=") (cell "b"))))))))
  ;; numbered align rows get an eq-number
  (check= (lt "\\begin{align}a&=b\\end{align}")
          '(document (align (document (tformat (table
                       (row (cell "a") (cell (concat "=b" (eq-number))))))))))
  (check= (lt "\\begin{align*}a&=b\\\\c&=d\\end{align*}")
          '(document (align* (document (tformat (table
                       (row (cell "a") (cell "=b"))
                       (row (cell "c") (cell "=d")))))))))

;; the column specification becomes explicit cell formats
(define (test-import-tables)
  (check-group "import: tables")
  (check= (lt "\\begin{tabular}{ll}a&b\\\\c&d\\end{tabular}")
          '(tabular* (tformat (cwith "1" "-1" "1" "1" "cell-halign" "l")
                              (cwith "1" "-1" "1" "1" "cell-lborder" "0ln")
                              (cwith "1" "-1" "2" "2" "cell-halign" "l")
                              (cwith "1" "-1" "2" "2" "cell-rborder" "0ln")
                              (cwith "1" "-1" "1" "-1" "cell-valign" "c")
                              (table (row (cell "a") (cell "b"))
                                     (row (cell "c") (cell "d"))))))
  (check= (lt "\\begin{tabular}{|c|}\\hline a\\\\\\hline\\end{tabular}")
          '(tabular* (tformat (cwith "1" "-1" "1" "1" "cell-lborder" "1ln")
                              (cwith "1" "-1" "1" "1" "cell-halign" "c")
                              (cwith "1" "-1" "1" "1" "cell-rborder" "1ln")
                              (cwith "1" "-1" "1" "-1" "cell-valign" "c")
                              (cwith "1" "1" "1" "-1" "cell-tborder" "1ln")
                              (cwith "1" "1" "1" "-1" "cell-bborder" "1ln")
                              (table (row (cell "a")))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Import: environments, macros, unknown commands, comments
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (test-import-environments)
  (check-group "import: environments")
  (check= (lt "\\begin{theorem}T\\end{theorem}")
          '(document (theorem (document "T"))))
  (check= (lt "\\begin{proof}P\\end{proof}") '(document (proof (document "P"))))
  (check= (lt "\\begin{quote}q\\end{quote}") '(quote-env "q"))
  (check= (lt "\\begin{figure}x\\caption{c}\\end{figure}")
          '(document (big-figure "x" "c")))
  (check= (lt "\\begin{verbatim}a%b\\end{verbatim}") '(verbatim "a%b"))
  (check= (lt "\\verb|a%b|") '(verbatim "a%b"))
  (check= (lt "\\begin{alltt}\na\nb\n\\end{alltt}")
          '(document (verbatim-code (document "a" "b"))))
  ;; as alltt, the line breaks after \begin{tmcode} and before \end{tmcode}
  ;; do not become empty lines, and empty lines inside are kept
  (check= (lt "\\begin{tmcode}\nx\n\\end{tmcode}") '(code (document "x")))
  (check= (lt "\\begin{tmcode}[cpp]\na\n\nb\n\\end{tmcode}")
          '(document (cpp-code (document "a" "" "b"))))
  ;; an unknown environment becomes a tag of the same name
  (check= (lt "\\begin{unknownenv}x\\end{unknownenv}") '(unknownenv "x"))
  ;; the text of a \parbox is text, also in a formula
  (check= (lt "\\parbox{3cm}{a $x$}")
          '(mini-paragraph "3cm" (concat "a " (math "x"))))
  (check= (lt "$\\parbox{3cm}{a b}$") '(math (mini-paragraph "3cm" (text "a b"))))
  (check= (lt "\\[\\parbox{3cm}{Given $x$, \\[a=b\\] for all $s$.}\\]")
          '(document
             (equation*
               (document
                 (mini-paragraph "3cm"
                   (document
                     (text (document (concat "Given " (math "x") ",")
                                     (equation* (document "a=b"))
                                     (concat "for all " (math "s") "."))))))))))

;; definitions become assign/macro and their uses macro applications
(define (test-import-macros)
  (check-group "import: macros")
  (check= (lt "\\newcommand{\\foo}{bar}\\foo")
          '(concat (assign "foo" (macro "bar")) (foo)))
  (check= (lt "\\newcommand{\\foo}[1]{<#1>}\\foo{x}")
          '(concat (assign "foo" (macro "1" (concat "<less>" (arg "1") "<gtr>")))
                   (foo "x")))
  (check= (lt "\\def\\foo{bar}\\foo") '(concat (assign "foo" (macro "bar")) (foo)))
  (check= (lt "\\renewcommand{\\emph}[1]{X#1}")
          '(assign "emph" (macro "1" (concat "X" (arg "1")))))
  (check= (lt "\\newenvironment{myenv}{[}{]}\\begin{myenv}x\\end{myenv}")
          '(concat (assign "myenv" (macro "body" (surround "[" "]"
                                                          (document (arg "body")))))
                   (myenv "x"))))

;; Macros whose definition uses themselves: the parser expands the side
;; effects of a macro (its \def's), also inside the body of a definition,
;; and expanded them again and again until the stack overflowed (#615,
;; the table environments of jthread's tables.tex)
(define (cyclic-defs n)
  ;; \zqaa defines \x as \zqab, ..., the last one defines \x as \zqaa
  (with name (lambda (i)
               (string-append "\\zq"
                              (string (integer->char (+ 97 (quotient i 26))))
                              (string (integer->char (+ 97 (remainder i 26))))))
    (apply string-append
           (append (map (lambda (i)
                          (string-append "\\def" (name i) "{\\def\\x{"
                                         (name (modulo (+ i 1) n)) "}}"))
                        (iota n))
                   (list (name 0) " z")))))

(define (test-import-recursive-macros)
  (check-group "import: macros which use themselves")
  ;; an environment which redefines a command as \end{col}\begin{col}
  (with col (string-append "\\newenvironment{col}{\\renewcommand{\\cbreak}"
                           "{\\end{col}\\begin{col}}}{}")
    (check= (lt (string-append col "\\begin{col}a\\end{col}"))
            '(concat (assign "col" (macro "body" (surround (assign "cbreak" (macro ""))
                                                           "" (document (arg "body")))))
                     (col "a")))
    (check= (lt (string-append col "\\newenvironment{X}{\\begin{col}}{\\end{col}}"))
            '(concat (assign "col" (macro "body" (surround (assign "cbreak" (macro ""))
                                                           "" (document (arg "body")))))
                     (assign "X" (macro "body" (col (document (arg "body"))))))))
  ;; two macros which use each other
  (check= (lt "\\def\\xa{\\def\\x{\\xb}}\\def\\xb{\\def\\y{\\xa}}\\xa z")
          '(concat (assign "xa" (macro (assign "x" (macro (xb)))))
                   (assign "xb" (macro (assign "y" (macro (xa)))))
                   (xa) "z"))
  ;; a cycle of 600 macros
  (with r (lt (cyclic-defs 600))
    (check-true (pair? r))
    (check= (and (pair? r) (list-tail r (- (length r) 2))) '((zqaa) "z")))
  ;; an environment which only begins another one, or changes the font:
  ;; the arity of the shortcut was read from its name (t[1][0] instead of
  ;; t[2][0] in parse_command), and crashed
  (check= (lt "\\newenvironment{X}{\\begin{center}}{\\end{center}}\\begin{X}a\\end{X}")
          '(concat (assign "X" (macro "body" (padded-center (document (arg "body")))))
                   (X "a")))
  (check= (lt "\\newenvironment{X}{\\bf}{}\\begin{X}a\\end{X}")
          '(concat (assign "X" (macro "body" (surround "" "" (document (arg "body")))))
                   (X "a")))
  ;; a skipped expansion is reported on convert-warning, once per macro,
  ;; environments by their LaTeX name
  (check= (latex-import-warnings
           "\\def\\xa{\\def\\x{\\xb}}\\def\\xb{\\def\\y{\\xa}}\\xa\\xa z")
          '("LaTeX import: \\xa not expanded, inside its own expansion"))
  (check= (latex-import-warnings
           (string-append "\\newenvironment{col}{\\renewcommand{\\cbreak}"
                          "{\\end{col}\\begin{col}}}{}"
                          "\\newenvironment{X}{\\begin{col}}{\\end{col}}"))
          '("LaTeX import: \\begin{col} not expanded, inside its own expansion"))
  (check= (latex-import-warnings (cyclic-defs 600))
          '("LaTeX import: \\zqdw not expanded, too many nested expansions"))
  (check= (latex-import-warnings "\\newcommand{\\foo}[1]{<#1>}\\foo{x}") '()))

;; \string gives the next token as text: it was imported as a tag named
;; "string", which is the label of the atomic trees, and the import gave a
;; random byte (#658, texinfo.tex). In a definition or an argument, a brace
;; after it still opens or closes a group, as TeX counted it when it read
;; that text; in a group which TeX executes, it is only a character.
(define (test-import-string)
  (check-group "import: \\string")
  (check= (lt "\\edef\\mylbrace{\\iftrue \\string{\\else}\\fi}")
          '(assign "mylbrace" (macro (concat (iftrue) "{" (else) (fi)))))
  (check= (lt "\\edef\\myrbrace{\\iffalse{\\else\\string}\\fi}x")
          '(concat (assign "myrbrace"
                           (macro (concat (iffalse (concat (else) "}")) (fi))))
                   "x"))
  (check= (lt "a\\string{b") "a{b")
  (check= (lt "a\\string}b") "a}b")
  (check= (lt "a\\string\\foo b\\string\\{") "a\\foob\\{")
  (check= (lt "a\\string&b\\string$c\\string#d\\string_e\\string<f")
          "a&b$c#d_e<less>f")
  ;; two backslashes, which were read as a command with an empty name:
  ;; the tag could not be exported
  (check= (lt "a\\string\\\\b") "a\\\\b")
  (check= (convert (lt "a\\string\\\\b") "texmacs-stree" "latex-snippet")
          "a\\textbackslash\\textbackslash b")
  ;; in math, \textbackslash gives nothing; a backslash which is not between
  ;; two operands was dropped by the homoglyphs of tree_correct.cpp
  (check= (lt "$\\string\\alpha$") '(math "<backslash>*alpha"))
  (check= (lt "$\\backslash$") '(math "<backslash>"))
  (check= (lt "$a\\backslash b$") '(math "a<setminus>b"))
  ;; in an executed group
  (check= (lt "{\\tt\\string{}rest")
          '(concat (with "font-family" "tt" "{") "rest"))
  (check= (lt "{\\ttfamily \\string}}rest")
          '(concat (with "font-family" "tt" "}") "rest"))
  ;; in an argument
  (check= (lt "\\textbf{a\\string}b") '(concat (with "font-series" "bold" "a}") "b"))
  ;; \string read as the argument of a macro (\gobble\string#1 in texinfo)
  (check= (lt "\\newcommand{\\g}[1]{}\\g\\string y")
          '(concat (assign "g" (macro "1" "")) (g "") "y"))
  ;; a tag named "string" from an environment
  (check= (lt "\\begin{string}x\\end{string}") '(string "x")))

;; groups and arguments nested very deep: the parser recursed once per
;; level and overflowed the stack (#658); the levels beyond 128 are skipped
;; commands of the examples of MathJax (#780)
(define (test-import-mathjax-commands)
  (check-group "import: commands of the MathJax examples")
  ;; \operatorname* is \operatorname (no star as an operator)
  (check= (lt "$\\operatorname*{argmax}_x f$")
          '(math (concat (math-up "argmax") (rsub "x") "f")))
  ;; \smash[t] and \smash[b]: the optional argument is not text
  (check= (lt "$\\smash[b]{x}$") '(math (smash-bottom "x")))
  (check= (lt "$\\smash[t]{x}$") '(math (smash-top "x")))
  (check= (lt "$\\smash{x}$") '(math (smash "x")))
  ;; the name of a color is not a product in a formula
  (check= (lt "$\\textcolor{green}{x}$") '(math (with "color" "green" "x")))
  (check= (lt "$a\\textcolor{red}{b}c$")
          '(math (concat "a" (with "color" "red" "b") "c")))
  ;; the multiple integrals of amsmath are big operators
  (check= (lt "$\\iint \\iiint \\idotsint \\oiint$")
          '(math (concat (big "iint") (big "iiint") (big "idotsint")
                         (big "oiint"))))
  ;; \xleftarrow[below]{above}: above first, as the export writes it
  (check= (lt "$\\xleftarrow[u]{o}$")
          '(math (long-arrow "<rubber-leftarrow>" "o" "u")))
  (check= (lt "$\\xrightarrow[u]{}$")
          '(math (long-arrow "<rubber-rightarrow>" "" "u")))
  (check= (lt (tl '(math (long-arrow "<rubber-rightarrow>" "a" "b"))))
          '(math (long-arrow "<rubber-rightarrow>" "a" "b"))))

;; the cases of #869 (a manuscript in amsart style)
(define (doc-preamble s)
  ;; the preamble of the import of a document with the preamble s
  (with b (body-of (ld (string-append "\\documentclass{article}" s
                                      "\\begin{document}x\\end{document}")))
    (and (pair? b) (pair? (cdr b)) (pair? (cadr b)) (pair? (cdadr b))
         (cadadr b))))

(define (test-import-869)
  (check-group "import: macro names, theorems, numbers, tables (#869)")
  ;; a macro name is matched whole: \pathaction is not \path with the
  ;; argument "ction+...", nor \urlx, \verbx and \hrefy \url, \verb, \href
  (check= (lt "\\newcommand{\\pathaction}{\\mathcal{A}}$\\pathaction+\\urlx$")
          '(concat (assign "pathaction" (macro "<cal-A>"))
                   (math (concat (pathaction) "+" (urlx)))))
  (check= (lt "$\\verbx\\hrefy$ \\verb*|c d| \\path|a/b|")
          '(concat (math (concat (verbx) (hrefy))) " " (verbatim "c d") " "
                   (verbatim "a/b")))
  (check= (lt "\\url|http://a| \\href{http://c}{C}")
          '(concat (slink "http://a") " " (hlink "C" "http://c")))
  ;; (\url{...} is an argument: \# is #)
  (check= (lt "\\url{http://x.org/p\\#q\\%20r}")
          '(slink "http://x.org/p#q%20r"))
  ;; (an argument which does not begin with a letter is raw)
  (check= (lt "C \\url{~/a%20b} D.") '(concat "C " (slink "~/a%20b") " D."))
  ;; (the verbatim commands of packages, as \verbcode+...+)
  (check= (lt "\\verbcode+\\usepackage{x}+ and \\verbatimfoo b")
          '(concat (verbatim "\\usepackage{x}") " and " (verbatimfoo) "b"))
  (check= (lt "Use {\\verbatimfont(}x{\\verbatimfont)} here (and) now.")
          '(concat "Use " (verbatimfont) "(x" (verbatimfont) ") here (and) now."))
  ;; (@ may delimit the argument of \verb, \url and \path)
  (check= (lt "A \\verb@\\foo@ \\url@http://x@ \\path@a/b@")
          '(concat "A " (verbatim "\\foo") " " (slink "http://x") " "
                   (verbatim "a/b")))
  (check= (lt "a\\hskip3em b\\vskip-2pt c")
          '(concat "a" (space "3em") "b" (vspace "-2pt") "c"))
  (check= (lt "$x\\sp2\\sb1$") '(math (concat "x" (rsup "2") (rsub "1"))))
  (check= (lt "$\\overx\\atopy$") '(math (concat (overx) (atopy))))
  ;; the optional title of a theorem of \newtheorem
  (check= (body-of (ld (string-append
                        "\\documentclass{article}\\newtheorem{lem}{Lemma}"
                        "\\begin{document}\\begin{lem}[Bal]Text.\\end{lem}"
                        "\\end{document}")))
          '(document (hide-preamble (document ""))
                     (lemma (document (concat (dueto "Bal") "Text.")))))
  (check= (body-of (ld (string-append
                        "\\documentclass{article}\\newtheorem{claim}{Claim}"
                        "\\begin{document}\\begin{claim}[Bal]Text.\\end{claim}"
                        "\\end{document}")))
          '(document (hide-preamble (document (new-theorem "claim" "Claim")))
                     (claim (document (concat (dueto "Bal") "Text.")))))
  ;; a proof with a title, and the proof* of the export
  (check= (lt "\\begin{proof}[Proof of Lemma 1]Done.\\end{proof}")
          '(render-proof "Proof of Lemma 1" "Done."))
  (check= (lt "\\begin{proof}[A]x\\begin{proof}y\\end{proof}\\end{proof}")
          '(document (render-proof "A" (document "x" (proof (document "y"))))))
  (check= (lt "\\begin{proof*}{T}x\\end{proof*}")
          '(document (render-proof "T" (document "x"))))
  (check= (lt "\\begin{proof}x\\end{proof}")
          '(document (proof (document "x"))))
  ;; \notag as \nonumber; multline has one number, on its last row
  (check= (lt "\\begin{align}a&=b\\notag\\\\c&=d\\label{e}\\end{align}")
          '(document (align (document (tformat (table
             (row (cell "a") (cell "=b"))
             (row (cell "c") (cell (concat "=d" (eq-number) (label "e"))))))))))
  (check= (lt "\\begin{multline}a+b\\\\+c\\end{multline}")
          '(document (multline (document (tformat (table
             (row (cell "a+b")) (row (cell (concat "+c" (eq-number))))))))))
  (check= (lt "\\begin{multline}a\\label{m}\\\\b\\end{multline}")
          '(document (multline (document (tformat (table
             (row (cell "a"))
             (row (cell (concat "b" (eq-number) (label "m"))))))))))
  (check= (lt "\\begin{multline}a\\\\b\\notag\\end{multline}")
          '(document (multline (document (tformat (table
             (row (cell "a")) (row (cell "b"))))))))
  (check= (lt "\\begin{equation}a\\notag\\end{equation}")
          '(document (equation* (document "a"))))
  ;; an environment without numbers stays so
  (check= (lt "\\begin{align*}a&=b\\notag\\\\c&=d\\end{align*}")
          '(document (align* (document (tformat (table
             (row (cell "a") (cell "=b")) (row (cell "c") (cell "=d"))))))))
  (check= (lt "\\begin{gather*}a\\nonumber\\end{gather*}")
          '(document (gather* (document (tformat (table (row (cell "a"))))))))
  ;; the tag of multline goes to its last row
  (check= (lt "\\begin{multline}a\\tag{T}\\\\b\\end{multline}")
          '(document (multline (document (tformat (table
             (row (cell "a")) (row (cell (concat "b" (eq-lab "T"))))))))))
  (check= (lt "\\begin{multline}a\\label{m}\\\\b\\tag{M}\\end{multline}")
          '(document (multline (document (tformat (table
             (row (cell "a"))
             (row (cell (concat "b" (eq-lab "M") (label "m"))))))))))
  ;; the export of multline numbers it once
  (check= (tl '(multline (document (tformat (table (row (cell "a"))
                                                   (row (cell "b")))))))
          "\\begin{multline}\n  a\\\\\n  b \\nonumber\n\\end{multline}")
  ;; counters reset by sectional units, and numbered within them
  ;; (the theorems only, not the equations, footnotes and figures which
  ;; share std-env; the section-clean of the style is kept)
  (check= (doc-preamble "\\newtheorem{theorem}{Theorem}[section]")
          '(document
            (concat (assign "latex-section-clean" (value "section-clean"))
                    (assign "section-clean"
                            (macro (concat (latex-section-clean)
                                           (if (equal (value "section-numbered") "false") ""
                                               (reset-theorem-env)))))
                    (assign "display-theorem-env"
                            (macro "nr" (concat (the-section) "."
                                                (arg "nr")))))))
  (check= (doc-preamble "\\makeatletter\\@addtoreset{equation}{subsection}")
          '(document
            (concat (assign "latex-subsection-clean" (value "subsection-clean"))
                    (assign "subsection-clean"
                            (macro (concat (latex-subsection-clean)
                                           (if (equal (value "subsection-numbered") "false") ""
                                               (reset-equation))))))))
  (check= (doc-preamble (string-append "\\numberwithin{equation}{section}"
                                       "\\numberwithin{equation}{section}"
                                       "\\numberwithin{figure}{section}"))
          '(document
            (concat (assign "latex-section-clean" (value "section-clean"))
                     (assign "section-clean"
                             (macro (concat (latex-section-clean)
                                           (if (equal (value "section-numbered") "false") ""
                                               (reset-equation)))))
                     (assign "display-equation"
                             (macro "nr" (concat (the-section) "."
                                                 (arg "nr")))))
            (concat (assign "section-clean"
                             (macro (concat (latex-section-clean)
                                           (if (equal (value "section-numbered") "false") ""
                                               (concat (reset-equation) (reset-figure))))))
                     (assign "display-figure"
                             (macro "nr" (concat (the-section) "."
                                                 (arg "nr")))))))
  ;; exercises, problems and solutions have their own counters
  (check= (doc-preamble "\\newtheorem{exercise}{Exercise}[section]")
          '(document
            (concat (assign "latex-section-clean" (value "section-clean"))
                    (assign "section-clean"
                            (macro (concat (latex-section-clean)
                                           (if (equal (value "section-numbered") "false") ""
                                               (reset-exercise)))))
                    (assign "display-exercise"
                            (macro "nr" (concat (the-section) "."
                                                (arg "nr")))))))
  ;; (\@addtoreset in a text about it keeps what follows)
  (check= (lt "the ~\\@addtoreset~ below") '(concat "the " (nbsp) (nbsp) " below"))
  (check= (lt "The \\numberwithin command") "The command")
  (check= (lt "A \\numberwithin[x B") "A [x B")
  (check= (lt "\\numberwithin%\n{equation}{part}X") "X")
  (check= (lt "B \\newcommand{\\m}{equation}\\numberwithin{\\m}{section} C")
          '(concat "B " (assign "m" (macro "equation")) " C"))
  ;; (the format of \numberwithin[\alph] is not used)
  (check= (doc-preamble "\\numberwithin[\\alph]{equation}{chapter}")
          '(document
            (concat (assign "latex-chapter-clean" (value "chapter-clean"))
                    (assign "chapter-clean"
                            (macro (concat (latex-chapter-clean)
                                           (if (equal (value "chapter-numbered") "false") ""
                                               (reset-equation)))))
                    (assign "display-equation"
                            (macro "nr" (concat (the-chapter) "."
                                                (arg "nr")))))))
  ;; (a real command with another parent than a sectional unit: nothing)
  (check= (doc-preamble "\\numberwithin{equation}{part}") '(document ""))
  (check= (doc-preamble "\\numberwithin{equation}{theorem}") '(document ""))
  (check= (doc-preamble "\\makeatletter\\@addtoreset{figure}{lecture}") '(document ""))
  (check= (lt "\\numberwithin{equation}{part}x") "x")
  ;; \ifnum<number><relation><number> ... \else ... \fi
  (check= (doc-preamble
           (string-append "\\renewcommand{\\thetheorem}{\\ifnum\\value"
                          "{subsection}=0 \\thesection\\else\\thesubsection"
                          "\\fi.\\arabic{theorem}}"))
          '(document
            (assign "the-theorem"
                    (macro (concat (if (equal (value (value-counter "subsection")) "0")
                                       (the-section) (the-subsection))
                                   "."
                                   (number (value (value-counter "theorem"))
                                           "arabic"))))))
  ;; (another conditional inside does not end it)
  (check= (doc-preamble
           "\\newcommand{\\x}{\\ifnum\\value{a}=1 \\ifx\\p\\q Y\\fi Z\\else W\\fi}")
          '(document (assign "x" (macro (if (equal (value (value-counter "a")) "1")
                                            (concat (ifx) (p) (q) "Y" (fi) "Z")
                                            "W")))))
  (check= (doc-preamble
           "\\newcommand{\\x}{\\ifnum\\value{page}<3 a\\fi}")
          '(document (assign "x" (macro (if (less (value (value-counter "page")) "3")
                                            "a")))))
  ;; the widths of p{} columns, one for each column
  (check= (lt "\\begin{tabular}{p{0.24\\textwidth}p{2cm}|l}a&b&c\\\\\\end{tabular}")
          '(tabular* (tformat
             (cwith "1" "-1" "1" "1" "cell-hyphen" "t")
             (cwith "1" "-1" "1" "1" "cell-hmode" "exact")
             (cwith "1" "-1" "1" "1" "cell-width" "0.24par")
             (cwith "1" "-1" "1" "1" "cell-lborder" "0ln")
             (cwith "1" "-1" "2" "2" "cell-hyphen" "t")
             (cwith "1" "-1" "2" "2" "cell-hmode" "exact")
             (cwith "1" "-1" "2" "2" "cell-width" "2cm")
             (cwith "1" "-1" "2" "2" "cell-rborder" "1ln")
             (cwith "1" "-1" "3" "3" "cell-halign" "l")
             (cwith "1" "-1" "3" "3" "cell-rborder" "0ln")
             (cwith "1" "-1" "1" "-1" "cell-valign" "c")
             (table (row (cell "a") (cell "b") (cell "c"))))))
  ;; @{}, >{...} and an expression as a width
  (check= (lt "\\begin{tabular}{p{2cm}@{}l>{\\bfseries}p{1cm}}a&b&c\\\\\\end{tabular}")
          '(tabular* (tformat
             (cwith "1" "-1" "1" "1" "cell-hyphen" "t")
             (cwith "1" "-1" "1" "1" "cell-hmode" "exact")
             (cwith "1" "-1" "1" "1" "cell-width" "2cm")
             (cwith "1" "-1" "1" "1" "cell-lborder" "0ln")
             (cwith "1" "-1" "2" "2" "cell-halign" "l")
             (cwith "1" "-1" "3" "3" "cell-hyphen" "t")
             (cwith "1" "-1" "3" "3" "cell-hmode" "exact")
             (cwith "1" "-1" "3" "3" "cell-width" "1cm")
             (cwith "1" "-1" "3" "3" "cell-rborder" "0ln")
             (cwith "1" "-1" "1" "-1" "cell-valign" "c")
             (table (row (cell "a") (cell "b") (cell "c"))))))
  (check= (lt "\\begin{tabular}{p{\\dimexpr0.5\\textwidth-2cm}l}a&b\\\\\\end{tabular}")
          '(tabular* (tformat
             (cwith "1" "-1" "1" "1" "cell-hyphen" "t")
             (cwith "1" "-1" "1" "1" "cell-hmode" "exact")
             (cwith "1" "-1" "1" "1" "cell-width" "0.5par")
             (cwith "1" "-1" "1" "1" "cell-lborder" "0ln")
             (cwith "1" "-1" "2" "2" "cell-halign" "l")
             (cwith "1" "-1" "2" "2" "cell-rborder" "0ln")
             (cwith "1" "-1" "1" "-1" "cell-valign" "c")
             (table (row (cell "a") (cell "b"))))))
  ;; longtable: one head and one foot, the caption outside
  (check= (lt (string-append "\\begin{longtable}{ll}\\caption{C}\\\\ h1&h2\\\\"
                             "\\endfirsthead h1&h2\\\\\\endhead a&b\\\\"
                             "\\end{longtable}"))
          '(big-table (tabular* (tformat
             (cwith "1" "-1" "1" "1" "cell-halign" "l")
             (cwith "1" "-1" "1" "1" "cell-lborder" "0ln")
             (cwith "1" "-1" "2" "2" "cell-halign" "l")
             (cwith "1" "-1" "2" "2" "cell-rborder" "0ln")
             (table (row (cell "h1") (cell "h2")) (row (cell "a") (cell "b")))))
            "C"))
  (check= (lt (string-append "\\begin{longtable}{l}h\\\\\\endhead f\\\\"
                             "\\endfoot g\\\\\\endlastfoot a\\\\"
                             "\\end{longtable}"))
          '(tabular* (tformat
             (cwith "1" "-1" "1" "1" "cell-halign" "l")
             (cwith "1" "-1" "1" "1" "cell-lborder" "0ln")
             (cwith "1" "-1" "1" "1" "cell-rborder" "0ln")
             (table (row (cell "h")) (row (cell "a")) (row (cell "g"))))))
  ;; the label of the caption, a caption at the end, \caption[short]{long}
  (check= (lt "\\begin{longtable}{l}\\caption{Cap}\\label{t}\\\\ a\\\\\\end{longtable}")
          '(big-table (tabular* (tformat
             (cwith "1" "-1" "1" "1" "cell-halign" "l")
             (cwith "1" "-1" "1" "1" "cell-lborder" "0ln")
             (cwith "1" "-1" "1" "1" "cell-rborder" "0ln")
             (table (row (cell "a")))))
            (concat "Cap" (label "t"))))
  (check= (lt "\\begin{longtable}{l}a\\\\\\caption[S]{Long}\\end{longtable}")
          '(big-table (tabular* (tformat
             (cwith "1" "-1" "1" "1" "cell-halign" "l")
             (cwith "1" "-1" "1" "1" "cell-lborder" "0ln")
             (cwith "1" "-1" "1" "1" "cell-rborder" "0ln")
             (table (row (cell "a")))))
            "Long"))
  ;; the caption of the first head, not of the heads of the other pages
  (check= (lt (string-append "\\begin{longtable}{l}\\caption{Main}\\label{t}\\\\"
                             "A\\\\\\endfirsthead \\caption*{(cont.)}\\\\A\\\\"
                             "\\endhead a\\\\\\end{longtable}"))
          '(big-table (tabular* (tformat
             (cwith "1" "-1" "1" "1" "cell-halign" "l")
             (cwith "1" "-1" "1" "1" "cell-lborder" "0ln")
             (cwith "1" "-1" "1" "1" "cell-rborder" "0ln")
             (table (row (cell "A")) (row (cell "a")))))
            (concat "Main" (label "t"))))
  ;; a mark also ends a row without \\
  (check= (lt "\\begin{longtable}{ll} Option & Usage \\endhead a & b\\\\ \\end{longtable}")
          '(tabular* (tformat
             (cwith "1" "-1" "1" "1" "cell-halign" "l")
             (cwith "1" "-1" "1" "1" "cell-lborder" "0ln")
             (cwith "1" "-1" "2" "2" "cell-halign" "l")
             (cwith "1" "-1" "2" "2" "cell-rborder" "0ln")
             (table (row (cell "Option") (cell "Usage"))
                    (row (cell "a") (cell "b"))))))
  ;; an empty $$ in a cell is not a display which takes what follows
  (check= (lt "\\begin{tabular}{ll}a & $$\\\\\\end{tabular}\n\n\\section{After}Text.")
          '(document (tabular* (tformat
                       (cwith "1" "-1" "1" "1" "cell-halign" "l")
                       (cwith "1" "-1" "1" "1" "cell-lborder" "0ln")
                       (cwith "1" "-1" "2" "2" "cell-halign" "l")
                       (cwith "1" "-1" "2" "2" "cell-rborder" "0ln")
                       (cwith "1" "-1" "1" "-1" "cell-valign" "c")
                       (table (row (cell "a") (cell "")))))
                     (section "After") "Text."))
  ;; a display in a p{} cell stays in the cell
  (check= (lt "\\begin{tabular}{p{3cm}}x\\begin{gather*}a\\\\b\\end{gather*}\\\\\\end{tabular}")
          '(document (tabular* (tformat
             (cwith "1" "-1" "1" "1" "cell-hyphen" "t")
             (cwith "1" "-1" "1" "1" "cell-hmode" "exact")
             (cwith "1" "-1" "1" "1" "cell-width" "3cm")
             (cwith "1" "-1" "1" "1" "cell-lborder" "0ln")
             (cwith "1" "-1" "1" "1" "cell-rborder" "0ln")
             (cwith "1" "-1" "1" "-1" "cell-valign" "c")
             (table (row (cell (document "x" (gather* (document (tformat (table
               (row (cell "a")) (row (cell "b"))))))))))))))
  ;; \DeclareMathOperator: upright, spaced like an operator
  (check= (lt (string-append "\\DeclareMathOperator{\\tr}{tr}"
                             "\\DeclareMathOperator*{\\Max}{Max}"
                             "$\\operatorname{Re}\\tr u+\\Max_x$"))
          '(concat (assign "tr" (macro (math-up "tr")))
                   (assign "Max" (macro (math-up "Max")))
                   (math (concat (math-up "Re") " " (tr) " u+" (Max)
                                 (rsub "x")))))
  (check= (lt "\\DeclareMathOperator*{\\argmax}{arg\\,max}$\\argmax x$")
          '(concat (assign "argmax" (macro (concat "arg" (space "0.17em")
                                                   "max")))
                   (math (concat (argmax) " x"))))
  ;; (nor before a bracket)
  (check= (lt "$\\operatorname{tr}(A)\\operatorname{Re}\\left(z\\right)$")
          '(math (concat (math-up "tr") (around "(" "A" ")") (math-up "Re")
                         (around* "(" "z" ")"))))
  ;; (no space of application before an explicit space)
  (check= (lt "$\\operatorname{tr}\\,A$")
          '(math (concat (math-up "tr") (space "0.17em") "A")))
  ;; the brackets of a macro which is a formula, when they match
  (check= (lt (string-append "\\newcommand{\\mref}[1]{m_{\\mathrm{ref}}(#1)}"
                             "\\newcommand{\\lb}{f_1(}\\newcommand{\\see}{(see)}"))
          '(concat (assign "mref" (macro "1" (concat "m" (rsub (math-up "ref"))
                                                     (around "(" (arg "1") ")"))))
                   (assign "lb" (macro (concat "f" (rsub "1") "(")))
                   (assign "see" (macro "(see)"))))
  ;; (a macro of text, with \textsuperscript, is not a formula)
  (check= (lt "\\newcommand{\\ord}[1]{#1\\textsuperscript{th} (see [1])}")
          '(assign "ord" (macro "1" (concat (arg "1") (rsup "th")
                                            " (see [1])"))))
  (check= (lt "\\newcommand{\\lw}{\\left\\langle_1}")
          '(assign "lw" (macro (concat (left "langle") (rsub "1")))))
  ;; samepage and the priorities of \pagebreak
  (check= (lt "a\\linebreak[0] b\\pagebreak c\\pagebreak[4] d")
          '(concat "a b" (page-break) "c" (page-break) "d"))
  ;; \caption* (no number): its text
  (check= (lt "\\caption*{Cap}") "Cap")
  (check= (lt "{\\samepage text}") "text")
  ;; (an optional \pagebreak in a length)
  (check-true (pair? (ld (string-append
                          "\\documentclass{article}\\makeatletter"
                          "\\def\\section{\\@startsection{section}{1}\\z@"
                          "{\\baselineskip\\pagebreak[3]}{1ex}{\\bfseries}}"
                          "\\makeatother\\begin{document}\\section{A} x"
                          "\\end{document}"))))
  (check= (lt "\\begin{samepage}\nText.\n\\end{samepage}\na\\pagebreak[3] b\\nopagebreak[1] c")
          '(concat "Text. a b" (no-page-break) "c")))

;; more commands of the examples of MathJax (#780)
(define (test-import-mathjax-more)
  (check-group "import: more commands of the MathJax examples (#780)")
  ;; \tag and \tag*
  (check= (lt "\\begin{equation}a\\tag{x}\\label{e}\\end{equation}")
          '(document (equation-lab (document (concat "a" (label "e"))) "x")))
  (check= (lt "$$a\\tag{y}$$") '(document (equation-lab (document "a") "y")))
  (check= (lt "\\begin{equation}a=b\\tag*{x}\\end{equation}")
          '(document (equation* (document (concat (set-binding "x") "a=b"
                                                  (htab "5mm") (text "x"))))))
  (check= (lt "\\begin{equation}c\\label{e}\\tag*{y}\\end{equation}")
          '(document (equation* (document (concat (set-binding "y") "c"
                                                  (label "e") (htab "5mm")
                                                  (text "y"))))))
  (check= (lt "\\begin{gather}a\\label{g}\\tag*{T}\\end{gather}")
          '(document (gather (document (tformat (table (row (cell
             (concat "a" (set-binding "T") (htab "5mm") (text "T")
                     (label "g"))))))))))

  ;; a label before the tag goes after it, which sets it
  (check= (lt "\\begin{align}a&=b\\label{la}\\tag{TA}\\end{align}")
          '(document (align (document (tformat (table
             (row (cell "a") (cell (concat "=b" (eq-lab "TA")
                                           (label "la"))))))))))
  ;; the argument of \tag is text; a label in another cell than the tag
  (check= (lt "\\begin{align}a\\tag{*}\\\\\\label{x}b&=c\\tag{T}\\end{align}")
          '(document (align (document (tformat (table
             (row (cell "a") (cell (eq-lab "*")))
             (row (cell "b") (cell (concat "=c" (eq-lab "T") (label "x"))))))))))
  ;; a tag at the start of a row goes to its end
  (check= (lt "\\begin{gather}a\\\\ \\tag{T}\\label{g} E=F\\end{gather}")
          '(document (gather (document (tformat (table
             (row (cell (concat "a" (eq-number))))
             (row (cell (concat "E=F" (eq-lab "T") (label "g"))))))))))
  (check= (lt "$\\mathop{\\lim}\\limits_{x} f$")
          '(math (concat "lim" (rsub "x") " f")))
  ;; the export writes \tag
  (check= (tl '(equation-lab (document "a") "x"))
          "\\begin{equation}\n  a\\tag{x}\n\\end{equation}")
  (check= (lt "\\begin{align}a&=b\\tag{1.2}\\\\c&=d\\tag*{$\\ast$}\\\\e&=f\\end{align}")
          '(document (align (document (tformat (table
             (row (cell "a") (cell (concat "=b" (eq-lab "1.2"))))
             (row (cell "c") (cell (concat "=d" (set-binding (math "<ast>"))
                                           (htab "5mm")
                                           (text (math "<ast>")))))
             (row (cell "e") (cell (concat "=f" (eq-number))))))))))
  ;; \mathop is an operator
  (check= (lt "$a\\mathop{\\mathrm{sn}}x$")
          '(math (concat "a" (math-up "sn") " x")))
  ;; the sizes of \big, \Big, \bigg and \Bigg; \backslash as a delimiter
  (check= (lt "$\\big(\\Big[\\bigg\\{\\Bigg\\langle x\\Biggr\\rangle\\biggr\\}\\Bigr]\\bigr) \\bigm| \\Big\\backslash$")
          '(math (concat
             (around* (left "(" "1")
                      (around* (left "[" "2")
                               (around* (left "{" "3")
                                        (around* (left "langle" "4") "x"
                                                 (right "rangle" "4"))
                                        (right "}" "3"))
                               (right "]" "2"))
                      (right ")" "1"))
             (mid "|" "1") (mid "\\" "2"))))
  (check= (lt "$\\left( x \\right)$") '(math (around* "(" "x" ")")))
  ;; (the arrows have no sizes)
  (check= (lt "$\\Big\\uparrow$") '(math (mid "uparrow")))
  ;; plain TeX matrices of MathJax, smallmatrix, Vmatrix and Bmatrix
  (check= (lt "$\\bmatrix{1\\cr2}\\Vmatrix{a}$")
          '(math (concat (around* "[" (tabular* (tformat (table (row (cell "1"))
                                                               (row (cell "2")))))
                                  "]")
                         (around* "<||>" (tabular* (tformat (table (row (cell "a")))))
                                  "<||>"))))
  (check= (lt "$\\begin{smallmatrix}a\\end{smallmatrix}\\begin{Bmatrix}a\\end{Bmatrix}$")
          '(math (concat (matrix* (tformat (table (row (cell "a")))))
                         (around* "{" (tabular* (tformat (table (row (cell "a")))))
                                  "}"))))
  ;; \sideset, \varGamma, \unicode, \brace, \brack, \mkern
  (check= (lt "$\\sideset{_1^2}{_3^4}\\sum x$")
          '(math (concat (lsub "1") (lsup "2") (big "sum") (rsub "3") (rsup "4")
                         "x")))
  (check= (lt "$\\sideset{_a}{_b}$ and $x$")
          '(concat (math (concat (lsub "a") (rsub "b"))) " and " (math "x")))
  (check= (lt "$\\varGamma\\unicode{x263A}\\unicode{65}$")
          '(math (concat (with "math-font-family" "it" "<Gamma>")
                         "<#263A>*A")))
  (check= (lt "$a\\unicode{xD800}b$") '(math "ab"))
  (check= (lt "$\\unicode{x3C}x\\unicode{x3E}$") '(math "<less>x<gtr>"))
  (check= (lt "$\\unicode{8364}\\unicode[sans-serif]{x263A}$")
          '(math "<#20AC>*<#263A>"))
  (check= (lt "${n\\brace k}{n\\brack k}$")
          '(math (concat (around* "{" (ontop "n" "k") "}")
                         (around* "[" (ontop "n" "k") "]"))))
  (check= (lt "$\\mkern-9mu b\\mskip 18mu\\mkern3pt$")
          '(math (concat (space "-0.5em") "b" (space "1em") (space "3pt"))))
  ;; \rlap and \llap; \class, \style and \cssId keep their content
  (check= (lt "$\\rlap{x}\\llap{y}\\class{c}{x}\\style{color:red}{y}\\cssId{i}{z}$")
          '(math (concat (resize "x" "" "" "1l" "") (resize "y" "1r" "" "" "")
                         "x*y*z")))
  ;; subarray and gathered
  (check= (lt "$\\sum_{\\begin{subarray}{c}i\\\\j\\end{subarray}}\\begin{gathered}a\\\\b\\end{gathered}$")
          '(math (concat (big "sum")
                         (rsub (stack (tformat (table (row (cell "i"))
                                                      (row (cell "j"))))))
                         (stack (tformat (table (row (cell "a"))
                                                (row (cell "b"))))))))
  (check= (lt "$\\begin{gathered}[t]x\\\\y\\end{gathered}\\mskip 3mu plus 1mu minus 2mu x$")
          '(math (concat (stack (tformat (table (row (cell "x"))
                                                (row (cell "y")))))
                         (space "0.166667em") "x")))
  ;; (in text, \class and \style are those of a document or a package)
  (check= (lt "the \\class{memoir} and $\\class{c}{x}$")
          '(concat "the " (class "memoir") " and " (math "x")))
  ;; a document which defines \unicode itself keeps it
  (check= (lt "\\newcommand{\\unicode}[1]{u+#1}\\unicode{2190}")
          '(concat (assign "unicode" (macro "1" (concat "u+" (arg "1"))))
                   (unicode "2190"))))

(define (test-import-deep-nesting)
  (check-group "import: deep nesting")
  (let ((b (make-string 100 #\{)) (e (make-string 100 #\})))
    (check= (lt (string-append "a" b "x" e "b")) "axb"))
  (let ((b (make-string 20000 #\{)) (e (make-string 20000 #\})))
    (check= (lt (string-append "a" b "x" e "b")) "ab")
    (check= (lt (string-append "$" b "x" e "$")) "")
    (check= (latex-import-warnings (string-append "a" b "x" e "b"))
            '("LaTeX import: groups nested more than 128 deep skipped")))
  ;; a } in a comment or \verb of a skipped group does not end it
  (let ((b (make-string 130 #\{)) (e (make-string 130 #\})))
    (check= (lt (string-append "a" b "x%}\n\\verb|}|\\verb*+}+" e "b")) "ab"))
  ;; the bodies of macros count from 0, but not without limit: a chain of 99
  ;; macros with a side effect and 120 groups each
  (with name (lambda (i)
               (string-append "\\m" (string (integer->char (+ 97 (quotient i 26))))
                              (string (integer->char (+ 97 (remainder i 26))))))
    (with chain (string-append
                 (apply string-append
                        (map (lambda (i)
                               (string-append "\\newcommand{" (name i)
                                              "}{\\newcommand{\\q}{}"
                                              (make-string 120 #\{) (name (+ i 1))
                                              (make-string 120 #\}) "}"))
                             (iota 99)))
                 "\\newcommand{" (name 99) "}{x}" (name 0) " y")
      (check= (list-tail (lt chain) 101) '((maa) "y"))
      (check= (latex-import-warnings chain)
              '("LaTeX import: groups nested more than 512 deep skipped"))))
  (with b (apply string-append (make-list 1000 "\\textbf{"))
    (check= (lt (string-append "a" b "x" (make-string 1000 #\}) "b")) "ab"))
  ;; environments too (#803): 2000 nested lists took 600 MB (20000 more
  ;; than 3 GB) and 8000 crashed; those deeper than 128 are skipped
  (let* ((env (lambda (n)
                (string-append
                 "a\n\n" (apply string-append
                               (make-list n "\\begin{itemize}\\item "))
                 "x%\\end{itemize}\n"
                 (apply string-append (make-list n "\\end{itemize}"))
                 "\n\nb")))
         (small (object->string (lt (env 100)))))
    (check-true (string-occurs? "\"x\"" small))
    (check-true (string-occurs? "\"b\"" small))
    (check= (latex-import-warnings (env 100)) '())
    (with big (env 2000)
      (check= (latex-import-warnings big)
              '("LaTeX import: environments nested more than 128 deep skipped"))
      (with r (object->string (lt big))
        (check-false (string-occurs? "\"x\"" r))
        (check-true (string-occurs? "\"b\"" r)))))
  ;; brackets (#803): they are matched pass after pass, which took minutes
  ;; for 20000 nested \left( (and 4000 crashed the typesetter), and 20000
  ;; \sum crashed; beyond 1000, they are left as they come, unmatched
  (let* ((rep (lambda (s n) (apply string-append (make-list n s))))
         (left (lambda (n) (string-append "$" (rep "\\left( a+" n) "x"
                                          (rep "\\right)" n) "$")))
         (parens (lambda (n) (string-append "$" (rep "(a+" n) "x"
                                            (rep ")" n) "$")))
         (around? (lambda (t) (string-occurs? "around" (object->string t)))))
    (check-true (around? (lt (left 100))))
    (check-true (around? (lt (parens 100))))
    (with t (lt (left 2000))
      (check-false (around? t))
      (check-true (string-occurs? "(left \"(\")" (object->string t))))
    (check-false (around? (lt (parens 2000))))
    (check= (length (cdadr (lt (string-append "$" (rep "\\sum " 1000) "x$"))))
            1001)
    (with t (lt (string-append "$" (rep "\\sum " 20000) "x$"))
      (check= (length (cdadr t)) 20001))))

(define (all-debug-messages)
  (tree-children (get-debug-messages "Debugging console" 100000000)))

(define (latex-import-warnings s)
  ;; the "LaTeX import:" convert warnings of the import of the snippet @s
  ;; (the messages before it are left in place)
  (let ((n (length (all-debug-messages))))
    (lt s)
    (map (lambda (m) (tree->string (tree-ref m 1)))
         (filter (lambda (m)
                   (and (== (tree->string (tree-ref m 0)) "convert-warning")
                        (string-starts? (tree->string (tree-ref m 1))
                                        "LaTeX import:")))
                 (list-tail (all-debug-messages) n)))))

(define (test-import-unknown)
  (check-group "import: unknown commands and comments")
  ;; an unknown command is kept as a tag, its optional argument makes
  ;; the starred variant
  (check= (lt "\\unknowncmd{x}") '(unknowncmd "x"))
  (check= (lt "\\foo[opt]{x}") '(foo* "opt" "x"))
  ;; comments disappear, with the end of their line
  (check= (lt "% only a comment") "")
  (check= (lt "a % comment\nb") "a b")
  (check= (lt "a%\nb") "ab"))

;; parse-latex gives the LaTeX tree, latex->texmacs converts it
(define (test-import-parse)
  (check-group "import: parse-latex and latex->texmacs")
  (check-true (tree? (parse-latex "\\emph{x}")))
  (check= (tree->stree (latex->texmacs (parse-latex "\\emph{x} $a_1$")))
          '(concat (em "x") " " (math (concat "a" (rsub "1")))))
  (check= (tree->stree (parse-latex "\\emph{x}")) '(concat (tuple "\\emph" "x")))
  (check= (tree->stree (parse-latex-document "x")) '(!file (concat "x")))
  ;; \parbox[pos][height][inner]{width}{text}: the options after the first
  ;; are dropped, not read as text
  (check= (lt "\\parbox[t][3cm][c]{2cm}{a b} c")
          '(concat (mini-paragraph "2cm" "a b") " c"))
  (check= (lt "\\parbox[t][3cm]{2cm}{a b} c")
          '(concat (mini-paragraph "2cm" "a b") " c"))
  (check= (lt "\\parbox{2cm}{a b} [x] c")
          '(concat (mini-paragraph "2cm" "a b") " [x] c")))

;; \begin{document}: in a snippet, the class and the body; in a document,
;; the style, the preamble definitions (hidden) and the title
(define (test-import-documents)
  (check-group "import: documents")
  (check= (lt "\\documentclass{article}\\begin{document}Hello\\end{document}")
          '(document (documentclass "article") "Hello"))
  (check= (lt "\\begin{document}x\\end{document}") '(document "x"))
  (with d (ld "\\documentclass{article}\n\\begin{document}\nHello\n\\end{document}\n")
    (check= (cadr (assoc 'style (cdr d))) '(tuple "article" "std-latex"))
    (check= (body-of d) '(document "Hello")))
  (check= (body-of (ld (string-append "\\documentclass{book}\\begin{document}"
                                     "x\n\n\\chapter{C}\n\ny\\end{document}")))
          '(document "x" (chapter "C") "y"))
  ;; a section which starts the body is a paragraph of its own, as the
  ;; later ones
  (check= (body-of (ld (string-append "\\documentclass{article}\\begin{document}"
                                     "\\section{C}\n\nx\\end{document}")))
          '(document (section "C") "x"))
  (check= (body-of (ld (string-append "\\documentclass{article}\\begin{document}"
                                     "\\section{C}\n\nx\n\n\\section{D}\n\ny"
                                     "\\end{document}")))
          '(document (section "C") "x" (section "D") "y"))
  (check= (body-of (ld (string-append
                        "\\documentclass{article}\n\\usepackage{amsmath}\n"
                        "\\newcommand{\\R}{\\mathbb{R}}\n"
                        "\\begin{document}\n$x \\in \\R$\n\\end{document}\n")))
          '(document (hide-preamble (document (assign "R" (macro "<bbb-R>"))))
                     (math (concat "x<in>" (R)))))
  ;; \maketitle without \date dates the document today
  (check= (body-of (ld (string-append
                        "\\documentclass{article}\\title{T}\\author{Ann}"
                        "\\begin{document}\\maketitle\n\nx\\end{document}")))
          '(document (doc-data (doc-title "T")
                               (doc-author (author-data (author-name "Ann")))
                               (doc-date (date "")))
                     "x"))
  ;; an author of one character is kept
  (check= (body-of (ld (string-append
                        "\\documentclass{article}\\begin{document}"
                        "\\title{T}\\author{A}\\date{D}\\maketitle x"
                        "\\end{document}")))
          '(document (doc-data (doc-title "T")
                               (doc-author (author-data (author-name "A")))
                               (doc-date "D"))
                     "x"))
  (check= (body-of (ld (string-append
                        "\\documentclass{article}\\begin{document}"
                        "\\title{T}\\author{Ann}\\date{D}\\maketitle x"
                        "\\end{document}")))
          '(document (doc-data (doc-title "T")
                               (doc-author (author-data (author-name "Ann")))
                               (doc-date "D"))
                     "x"))
  ;; the abstract goes to the front matter
  (check= (body-of (ld (string-append
                        "\\documentclass{article}\\begin{document}a % c\nb\n\n"
                        "\\begin{abstract}A\\end{abstract}\\end{document}")))
          '(document (abstract-data (abstract (document "A"))) "a b"))
  (check= (cadr (assoc 'style (cdr (ld "\\documentclass{amsart}\\begin{document}x\\end{document}"))))
          '(tuple "amsart")))

;; a source which is only text, without \begin{document}, parses to a
;; single string: it crashed in filter_preamble and finalize_sections (#608)
(define plain-text-dir
  (string-append (url->system (url-temp-dir)) "/latex-plain-text"))

(define (remove-plain-text-dir)
  (with d (system->url plain-text-dir)
    (when (url-exists? d)
      (for-each system-remove (url-read-directory d "*"))
      (system-rmdir d))))

(define (import-tex-file text)
  ;; the body of the buffer of a .tex file holding @text, opened as File >
  ;; Open does
  (let ((u (system->url (string-append plain-text-dir "/plain.tex")))
        (before (buffer-list)))
    (remove-plain-text-dir)
    (system-mkdir (system->url plain-text-dir))
    (string-save text u)
    (load-buffer u)
    (with r (and (buffer-exists? u) (tree->stree (buffer-get-body u)))
      (when (buffer-exists? u)
        (buffer-pretend-saved u)
        (buffer-close u))
      (remove-plain-text-dir)
      (list r (== (buffer-list) before)))))

(define (test-import-plain-text)
  (check-group "import: documents which are only text")
  (check= (body-of (ld "a")) '(document "a"))
  (check= (body-of (ld "ab")) '(document "ab"))
  (check= (body-of (ld "a b")) '(document "a b"))
  (check= (body-of (ld "a\n")) '(document "a"))
  (check= (body-of (ld "a\n\nb")) '(document "a" "b"))
  (check= (body-of (ld "\\documentclass{article}x")) '(document "x"))
  (check= (cadr (assoc 'style (cdr (ld "\\documentclass{article}x"))))
          '(tuple "article" "std-latex"))
  ;; the only paragraph of a document stays one paragraph
  (check= (body-of (ld "\\begin{document}a \\emph{b}\\end{document}"))
          '(document (concat "a " (em "b"))))
  (check= (body-of (ld "a \\emph{b}")) '(document (concat "a " (em "b"))))
  ;; the same through the import of a .tex file
  (check= (import-tex-file "Only some text.\n")
          '((document "Only some text.") #t)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Round trips
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; constructs which LaTeX expresses exactly come back unchanged (a block
;; comes back as the only paragraph of a document, which unblock removes)
(define round-trip-exact
  '("a%b&c_d#e$f{g}h~i^j\\k"
    "caf\xe9"
    "\xe0\xe8\xf6\xff\xc9"
    (em "x") (strong "x") (concat "a" (em "b") "c")
    (with "font-series" "bold" "x") (with "font-shape" "italic" "x")
    (with "font-shape" "small-caps" "x")
    (with "font-family" "tt" "x") (with "font-family" "ss" "x")
    (with "color" "red" "x")
    (section "Intro") (section* "Intro") (chapter "C") (paragraph "P")
    (document (section "A") "text") (document "a" "b")
    (itemize (document (concat (item) "a") (concat (item) "b")))
    (enumerate (document (concat (item) "a")))
    (description (document (concat (item* "x") "a")))
    (label "l") (reference "l") (pageref "l") (eqref "l")
    (concat "a" (footnote "f")) (cite "k") (cite "ab" "cd") (cite "k" "l")
    (hlink "t" "http://x") (new-page) (space "1em") (nbsp)
    (verbatim "a%b")
    (math "<alpha>+<infty>") (math "a<leq>b") (math "sin x")
    (math (frac "a" "b")) (math (sqrt "x")) (math (sqrt "x" "3"))
    (math (concat "x" (rsub "i") (rsup "2")))
    (math (concat (big "sum") (rsub "i") "x"))
    (math (concat (big "int") (rsub "0") (rsup "1") "f"))
    (math (binom "n" "k")) (math (op "lim"))
    (math (concat "a" (text "if") "b"))
    (math (wide "x" "^")) (math (wide "x" "~")) (math (wide "x" "<bar>"))
    (math (wide "x" "<vect>")) (math (wide* "x" "<bar>"))
    (math "<bbb-R>") (math "<cal-A>")
    (math (boxed (concat "x" (rsup "2") "+" (frac "1" "2"))))
    (equation* (document (boxed (concat "y=" (frac "1" "3")))))
    (frame (concat "text " (math "a"))) (frame "x")
    (fcolorbox "red" "yellow" "warn") (colored-frame "yellow" "hi")
    (equation* (document "x=1")) (equation (document "x=1"))
    (equation (document (concat "x=1" (label "e"))))
    (eqnarray* (document (tformat (table (row (cell "a") (cell "=") (cell "b"))
                                         (row (cell "c") (cell "=") (cell "d"))))))
    (theorem (document "T")) (lemma (document "T"))
    (definition (document "T")) (proof (document "P")) (remark (document "R"))
    (abstract (document "a")) (center (document "c"))))

;; constructs which come back changed, with what they come back as; these
;; are losses of information of the conversion, not bugs:
;;   - a non stretched delimiter is written as a plain one and read back as
;;     the plain TeXmacs around; left/right become around too;
;;   - matrices are arrays between \left( and \right), read back as such;
;;   - <hat> and ^ are both \hat;
;;   - a tabular gets its default format written out;
;;   - a left subscript is written {}_b, which is read back on the left
;;     atom;
;;   - text underline and math under-bar are both \underline;
;;   - math bold is \tmmathbf, read back as a bold letter;
;;   - a frame in a formula is \boxed, read back as boxed, and \boxed is
;;     only allowed in formulas.
(define round-trip-lossy
  '(((math (around* "(" "x" ")")) (math (around "(" "x" ")")))
    ((math (concat (left "(") "x" (right ")"))) (math (around "(" "x" ")")))
    ((math (wide "x" "<hat>")) (math (wide "x" "^")))
    ((math (concat "a" (lsub "b"))) (math (concat "a" (rsub "b"))))
    ((underline "u") (wide* "u" "<bar>"))
    ((math (with "math-font-series" "bold" "x")) (math "<b-x>"))
    ((math (frame "x")) (math (boxed "x")))
    ((boxed "x") (math (boxed "x")))
    ((verbatim (document "a" "b")) (verbatim-code (document "a" "b")))
    ((math (det (tformat (table (row (cell "a") (cell "b"))))))
     (math (around* "|" (tabular* (tformat
       (cwith "1" "-1" "1" "1" "cell-halign" "c")
       (cwith "1" "-1" "1" "1" "cell-lborder" "0ln")
       (cwith "1" "-1" "2" "2" "cell-halign" "c")
       (cwith "1" "-1" "2" "2" "cell-rborder" "0ln")
       (table (row (cell "a") (cell "b"))))) "|")))
    ((tabular (tformat (table (row (cell "a") (cell "b")))))
     (tabular* (tformat (cwith "1" "-1" "1" "1" "cell-halign" "l")
                        (cwith "1" "-1" "1" "1" "cell-lborder" "0ln")
                        (cwith "1" "-1" "2" "2" "cell-halign" "l")
                        (cwith "1" "-1" "2" "2" "cell-rborder" "0ln")
                        (cwith "1" "-1" "1" "-1" "cell-valign" "c")
                        (table (row (cell "a") (cell "b"))))))))

(define (test-round-trips)
  (check-group "round trips")
  (for-each (lambda (x)
              (check-equal (object->string x) (lambda () (round-trip x)) x))
            round-trip-exact)
  (for-each (lambda (p)
              (check-equal (object->string (car p))
                           (lambda () (round-trip (car p))) (cadr p)))
            round-trip-lossy)
  ;; LaTeX -> TeXmacs -> LaTeX on LaTeX written by the exporter
  (for-each (lambda (s)
              (check-equal s (lambda () (tl (lt s))) s))
            '("\\section{A}\n\ntext" "$\\frac{a}{b}$" "$x_i^2$" "a\\footnote{f}"
              "\\begin{theorem}\n  T\n\\end{theorem}"
              "\\begin{equation}\n  x = 1\n\\end{equation}"
              "$\\boxed{x^2 + \\frac{1}{2}}$" "\\[ \\boxed{y = \\frac{1}{3}} \\]"
              "\\fbox{text $a$}")))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Export: the packages of the symbols
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; A symbol needs at most one package (latex-needs%): with two the export
;; of the document fails. The euro sign is \euro of eurosym, as the
;; character <#20AC> and as the symbol <euro>; the symbols which LaTeX or a
;; macro of the preamble provides do not ask for unicode-math.
(define (test-export-symbol-packages)
  (check-group "export: packages of the symbols")
  (check= (list-filter (append (logic-apply-list '(latex-symbol%))
                               (logic-apply-list '(latex-big-symbol%)))
                       (lambda (x)
                         (> (length (logic-ref-list latex-needs% x)) 1)))
          '())
  (for (euro '("<#20AC>" "<euro>"))
    (with s (td '("generic") `(document ,(string-append "Price 5 " euro)))
      (check-true (string-contains? s "\\usepackage{eurosym}"))
      (check-true (string-contains? s "Price 5 {\\euro}"))
      (check-false (string-contains? s "unicode-math"))))
  (with s (td '("generic") '(document (math "5<euro>")))
    (check-true (string-contains? s "\\usepackage{eurosym}"))
    (check-true (string-contains? s "$5 \\euro$")))
  (for (x '("<lgroup>" "<rgroup>" "<dotminus>" "<dottimes>" "<btimes>"
            "<mapsup>" "<mapsdown>"))
    (with s (td '("generic") `(document (math ,(string-append "a" x "b"))))
      (check-false (string-contains? s "unicode-math"))
      (check-false (string-contains? s "nonconverted"))))
  (with s (td '("generic") '(document (math "a<dotminus>b")))
    (check-true (string-contains? s "\\newcommand{\\dotminus}")))
  (with s (td '("generic") '(document (math "a<dprime>b")))
    (check-true (string-contains? s "\\usepackage{unicode-math}"))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Struck and highlighted text, columns, colors by value
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; strike-through was \strikethrough and marked \marked, which LaTeX does
;; not define; the columns needed multicol, and a color #rrggbb was written
;; where xcolor wants a name (\colorbox{#f00})
(define (test-export-strike-marked)
  (check-group "export: struck and highlighted text")
  (check= (tl '(strike-through "x")) "\\sout{x}")
  (check= (tl '(marked "y")) "\\tmmarked{yellow}{y}")
  (check= (tl '(with "marked-color" "#ff8800" (marked "z")))
          "\\tmmarked{tmhexFF8800}{z}")
  ;; in a formula, the formula goes in \text, as ulem works in text mode
  (check= (tl '(math (concat "a+" (strike-through (concat "x" (rsup "2"))))))
          "$a + \\text{\\sout{{$x^2$}}}$")
  (check= (tl '(math (concat "b+" (marked (concat "y" (rsub "i"))))))
          "$b + \\text{\\tmmarked{yellow}{{$y_i$}}}$")
  (check= (tl '(colored-frame "#f00" "q")) "\\colorbox{tmhexFF0000}{q}")
  (check= (tl '(colored-frame "Firebrick1" "q")) "\\colorbox{tmhexFF3030}{q}")
  (check= (tl '(with "color" "#123456" "c")) "{\\color[HTML]{123456}c}")
  ;; the line goes inside groups and font commands, where ulem can break
  ;; it; a footnote is left without the line, and the items of a list get
  ;; it one by one
  (check= (tl '(strike-through (concat "a " (em "b") " c")))
          "\\sout{a }{\\tmem{\\sout{b}}}\\sout{ c}")
  (check= (tl '(strike-through (with "font-size" "1.41" "big")))
          "{\\Large \\sout{big}}")
  ;; struck and highlighted: the line over the color, in both orders
  (check= (tl '(marked (strike-through "both"))) "\\tmmarked{yellow}{\\sout{both}}")
  (check= (tl '(strike-through (marked "both"))) "\\tmmarked{yellow}{\\sout{both}}")
  (check= (tl '(strike-through (with "font-shape" "italic" "it")))
          "{\\itshape \\sout{it}}")
  (check= (tl '(strike-through (concat "a" (footnote "f") "c")))
          "\\sout{a}\\footnote{f}\\sout{c}")
  (check-true (string-contains?
               (tl '(strike-through (document "p" (itemize (document (concat (item) "a"))))))
               "\\item \\sout{a}"))
  ;; the line goes over the spaces between commands, and over the special
  ;; characters and formulas with the text around them
  (check= (tl '(strike-through "50% & #1"))  "\\sout{50\\% \\& \\#1}")
  (check= (tl '(strike-through (concat "a" (math "x") "b"))) "\\sout{a{$x$}b}")
  (check= (string-replace (tl '(marked (concat (em "b") " " (strong "c"))))
                          "\n" " ")
          (string-append "{\\tmem{\\tmmarked{yellow}{b}}}\\tmmarked{yellow}{ }"
                         "{\\tmstrong{\\tmmarked{yellow}{c}}}"))
  ;; a centered block, a description item and a verbatim block
  (check= (tl '(strike-through (center (document "a b")))) "{\\center{\\sout{a b}}}")
  (check-true (string-contains?
               (tl '(strike-through (description (document (concat (item* "key") "val")))))
               "\\item[key] \\sout{val}"))
  (check-false (string-contains?
                (tl '(strike-through (document "a" (verbatim (document "x" "y")))))
                "\\sout{\n"))
  ;; a displayed formula: each cell in \text, in display style
  (check-true (string-contains?
               (tl '(strike-through (document "a" (equation (document "x=1")))))
               "\\text{\\sout{{$\\displaystyle x = 1$}}}"))
  (check-true (string-contains?
               (tl '(marked (document (equation* (document "x=1")))))
               "\\[ \\text{\\tmmarked{yellow}{{$\\displaystyle x = 1$}}} \\]"))
  (with s (tl '(strike-through
                (align (document (table (row (cell "x") (cell "=1")))))))
    (check-true (string-contains? s "\\text{\\sout{{$\\displaystyle x$}}} &"))
    (check-true (string-contains? s "\\text{\\sout{{$\\displaystyle {}="))
    (check-false (string-contains? s "\\sout{x}")))
  (check-true (string-contains?
               (tl '(strike-through (document (equation (document (concat (label "e") "x"))))))
               "\\label{e}\\text{\\sout{{$\\displaystyle x$}}}"))
  (with s (td '("article")
              '(document (strike-through "x") (marked "y")
                         (with "marked-color" "#ff8800" (marked "z"))
                         (with "par-columns" "2" (document "a" "b"))
                         (with "ornament-color" "#dddddd" (ornamented "o"))))
    (check-true (string-contains? s "\\usepackage[normalem]{ulem}"))
    (check-true (string-contains? s "multicol}"))
    (check-true (string-contains? s "\\protected\\long\\def\\tmmarked#1#2{"))
    (check-true (string-contains?
                 s "\\pdfstringdefDisableCommands{\\def\\tmmarked#1#2{#2}}"))
    (check-true (string-contains? s "\\definecolor{tmhexFF8800}{HTML}{FF8800}"))
    (check-true (string-contains? s "\\definecolor{tmhexDDDDDD}{HTML}{DDDDDD}"))
    (check-true (string-contains? s "[backgroundcolor=tmhexDDDDDD]"))
    (check-false (string-contains? s "\\strikethrough"))
    (check-false (string-contains? s "\\marked")))
  ;; a color used twice, as #rrggbb and #rrggbbaa, is defined once
  (with s (td '("article")
              '(document (colored-frame "#8080ff" "a")
                         (colored-frame "#8080ff80" "b")))
    (check= (length (string-decompose s "\\definecolor{tmhex8080FF}")) 2)))

(define (test-import-strike-marked)
  (check-group "import: struck and highlighted text")
  (check= (lt "\\sout{x}") '(strike-through "x"))
  (check= (lt "\\tmmarked{yellow}{y}") '(marked "y"))
  (check= (lt "\\tmmarked{tmhexFF8800}{z}")
          '(with "marked-color" "#ff8800" (marked "z")))
  (check= (lt "\\colorbox{tmhexFF0000}{q}") '(colored-frame "#ff0000" "q"))
  (check= (lt "\\textcolor{tmhex123456}{c}") '(with "color" "#123456" "c"))
  (check= (lt "\\textcolor{tmhexGGGGGG}{c}") '(with "color" "tmhexGGGGGG" "c"))
  (for (x '((strike-through "x") (marked "y")
            (with "marked-color" "#ff8800" (marked "z"))
            (colored-frame "#ff0000" "q")))
    (check-equal x (lambda () (round-trip x)) x)))

;; the LaTeX of these tags is compiled by pdflatex, when it is installed:
;; the lines of struck and highlighted text break, and formulas compile
(define latex-pdf-dir
  (string-append (url->system (url-temp-dir)) "/latex-test-pdf"))

(define (latex-compile name doc)
  (let* ((dir (system->url latex-pdf-dir))
         (tex (url-append dir (string-append name ".tex")))
         (log (url-append dir (string-append name ".log")))
         (out (url-append dir (string-append name ".out"))))
    (when (not (url-exists? dir)) (system-mkdir dir))
    (string-save doc tex)
    (with r (run-pdflatex tex)
      (list r (if (url-exists? log) (string-load log) "")
            (if (url-exists? out) (string-load out) "")))))

(define (remove-latex-pdf-dir)
  (with d (system->url latex-pdf-dir)
    (when (url-exists? d)
      (for-each system-remove (url-read-directory d "*"))
      (system-rmdir d))))

(define (test-compile-strike-marked)
  (check-group "export: struck and highlighted text with pdflatex")
  (if (not (url-exists-in-path? "pdflatex"))
      (display "  (pdflatex is not installed: not compiled)\n")
      (let* ((long (string-append
                    "a long text which runs over several lines, so that "
                    "its lines have to break, as in a deleted paragraph; "
                    "a long text which runs over several lines, so that "
                    "its lines have to break, as in a deleted paragraph"))
             (doc (td '("article")
                      `(document
                         (strike-through ,long)
                         (marked ,long)
                         (with "marked-color" "#ff8800" (marked ,long))
                         (concat "x " (marked (strike-through "both")) " "
                                 (strike-through (concat "a " (marked "b")))
                                 " " (marked (concat "y" (rsub "i")))
                                 " " (strike-through (em "em"))
                                 " " (marked (strong "s")))
                         (math (concat "a+" (strike-through
                                              (concat "x" (rsup "2")))))
                         (math (concat "e" (rsup (marked (concat "y" (rsub "i"))))))
                         (equation* (document (concat "c+" (marked (frac "1" "2")))))
                         (strike-through (concat "a" (footnote "f") " c"))
                         (strike-through (with "font-size" "1" (concat "x " (with "color" "#800000" ,long))))
                         (marked (em (with "font-series" "bold" ,long)))
                         (strike-through (concat "see " (hlink ,long "https://example.org")))
                         (strike-through (tabular (table (row (cell "a") (cell "b")))))
                         (marked (concat "a" (footnote "g") " c"))
                         (strike-through (document "p" (itemize (document (concat (item) "a")))))
                         (marked (document "p" (equation* (document "x"))))
                         (marked (document "first paragraph" "second paragraph"))
                         (strike-through (document "first paragraph" "second paragraph"))
                         (section (concat "A " (strike-through "struck")
                                          " " (marked "marked") " title"))
                         (with "par-columns" "2" (document ,long))
                         (colored-frame "#f00" "q")
                         (with "ornament-color" "#dddddd" (ornamented "o"))
                         ;; displayed formulas, centered blocks, lists of
                         ;; descriptions, verbatim and code blocks
                         (strike-through
                          (document "a" (equation (document (concat (label "eq") "x=1")))
                                    (align (document (table (row (cell "x") (cell "=1"))
                                                            (row (cell "y") (cell "=2")))))
                                    (eqnarray* (document (table (row (cell "x") (cell "=") (cell "1")))))
                                    (gather (document (table (row (cell "z")))))
                                    "b"))
                         (marked (document (equation* (document (concat (frac "1" "2") "+" (big "sum") (rsub "i") "x" (rsub "i"))))
                                           (align* (document (table (row (cell "u") (cell "=v")))))))
                         (strike-through (center (document "centered" "text")))
                         (marked (center (document "centered")))
                         (strike-through (description (document (concat (item* "key") ,long))))
                         (marked (description (document (concat (item* "key") "value"))))
                         (strike-through (document "a" (verbatim (document "x_1 %" "y")) "b"))
                         (marked (document (cpp-code (document "int x;")) "b"))
                         ;; formulas with an & (matrices, cases, tables)
                         (strike-through (equation* (document (concat "f(x)=" (choice (tformat (table (row (cell "1") (cell "x<gtr>0")) (row (cell "0") (cell "x<leqslant>0")))))))))
                         (marked (equation* (document (concat "A=" (matrix (tformat (table (row (cell "1") (cell "2")) (row (cell "3") (cell "4")))))))))
                         (strike-through (align (document (table (row (cell "B") (cell (concat "=" (matrix (tformat (table (row (cell "1") (cell "2"))))))))))))
                         (marked (equation* (document (tabular (table (row (cell "a") (cell "b")))))))
                         (strike-through (concat "a " (math (concat "A=" (matrix (tformat (table (row (cell "1") (cell "2"))))))) " b"))
                         (math (concat "x+" (marked (matrix (tformat (table (row (cell "1") (cell "2"))))))))
                         (strike-through (concat "50% & #1 " (with "mode" "math" "<ldots>")
                                                 " " (em "e") " " (strong "s") " " ,long)))))
             (r (latex-compile "strike-marked" doc))
             (status (car r))
             (log (cadr r))
             (out (caddr r)))
        (check-true (and status (car status)))
        (check= (and status (cadr status)) 0)
        (check-false (string-contains? log "Overfull \\hbox"))
        (check-false (string-contains? log "Undefined control sequence"))
        ;; the PDF bookmark of a title has its text, not the color
        (check-true (string-contains?
                     out "\\000m\\000a\\000r\\000k\\000e\\000d"))
        (check-false (string-contains? out "\\000y\\000e\\000l"))
        (remove-latex-pdf-dir))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The suite
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; a whole document converted from Scheme has no view, whose editor would
;; expand its macros; it is converted without that expansion (it used to
;; crash TeXmacs in latex_expand)
(define (test-export-without-view)
  (check-group "export: documents without a view")
  (with s (convert '(document (TeXmacs "2.1.5") (style (tuple "article"))
                              (body (document (section "A") "text")))
                   "texmacs-stree" "latex-document")
    ;; NOTE: string-contains is Guile only
    (with pos (lambda (x) (string-search-forwards x 0 s))
      (check-true (string? s))
      (check-true (>= (pos "\\documentclass{article}") 0))
      (check-true (>= (pos "\\section{A}") 0))
      (check-true (>= (pos "text") 0))
      (check-true (< -1 (pos "\\begin{document}") (pos "\\section{A}")
                     (pos "\\end{document}"))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Source tracking: the TeXmacs source attached to the LaTeX file
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; The C++ converters (tracked_totex.cpp, conservative_*tex.cpp) read their
;; options from the preferences, not from the options of convert: they are
;; set in memory only, restored afterwards, and never saved.
(define (with-preferences l thunk)
  (let* ((olds (map (lambda (p)
                      (list (car p) (cpp-has-preference? (car p))
                            (get-preference (car p))))
                    l)))
    (for-each (lambda (p) (cpp-set-preference (car p) (cdr p))) l)
    (with r (check-run thunk)
      (for-each (lambda (o)
                  (if (cadr o)
                      (cpp-set-preference (car o) (caddr o))
                      (cpp-reset-preference (car o))))
                olds)
      (when (and (pair? r) (== (car r) 'error))
        (check-report #f "the group" (object->string r))))))

(define tracked-doc
  '(document (TeXmacs "2.1.5") (style (tuple "article"))
             (body (document (section "A") "Some text."))))

(define tracked-begin "%%%%%%%%%% Begin TeXmacs source")
(define tracked-end "%%%%%%%%%% End TeXmacs source")

;; the export of tracked-doc with source tracking and the given value of
;; "texmacs->latex:attach-tracking-info"
(define (tracked-export attach)
  (with r #f
    (with-preferences
     `(("texmacs->latex:source-tracking" . "on")
       ("texmacs->latex:attach-tracking-info" . ,attach))
     (lambda () (set! r (convert tracked-doc "texmacs-stree" "latex-document"))))
    r))

;; import with conservative source tracking
(define (tracked-import s)
  (with r #f
    (with-preferences
     '(("latex->texmacs:source-tracking" . "on")
       ("latex->texmacs:conservative" . "on"))
     (lambda () (set! r (ld s))))
    r))

(define (test-source-tracking)
  (check-group "source tracking: attached TeXmacs source")
  ;; NOTE: string-contains is Guile only
  (let* ((pos (lambda (x s) (string-search-forwards x 0 s)))
         (on (tracked-export "on"))
         (off (tracked-export "off")))
    (check-true (string? on))
    (check-true (string? off))
    ;; "on" (the default) keeps the block of TeXmacs source at the end
    (check-true (>= (pos tracked-begin on) 0))
    (check-true (>= (pos tracked-end on) 0))
    ;; "off" leaves it out; the LaTeX itself is the same
    (check= (pos tracked-begin off) -1)
    (check= (pos tracked-end off) -1)
    (check-true (>= (pos "\\section{A}" off) 0))
    (check= off (substring on 0 (pos (string-append "\n" tracked-begin) on)))
    ;; both import again, with or without the block
    (check= (body-of (tracked-import on)) '(document (section "A") "Some text."))
    (check= (body-of (tracked-import off))
            '(document (section "A") "Some text."))
    (check= (body-of (ld off)) '(document (section "A") "Some text."))))

(tm-define (latex-test-failures)
  (check-suite "latex")
  (test-export-special)
  (test-export-accents)
  (test-export-styles)
  (test-export-sections)
  (test-export-lists)
  (test-export-references)
  (test-export-hostile-keys)
  (test-export-math)
  (test-export-boxes)
  (test-export-big)
  (test-export-accents-math)
  (test-export-matrices)
  (test-export-equations)
  (test-export-tables)
  (test-export-environments)
  (test-export-verbatim)
  (test-export-macros)
  (test-export-documents)
  (test-export-symbol-packages)
  (test-import-special)
  (test-import-styles)
  (test-import-sections)
  (test-import-truncated)
  (test-import-lists)
  (test-import-references)
  (test-import-math)
  (test-import-boxes)
  (test-import-matrices)
  (test-import-equations)
  (test-import-tables)
  (test-import-environments)
  (test-import-macros)
  (test-import-recursive-macros)
  (test-import-string)
  (test-import-deep-nesting)
  (test-import-mathjax-commands)
  (test-import-869)
  (test-import-mathjax-more)
  (test-import-unknown)
  (test-import-parse)
  (test-import-documents)
  (test-import-plain-text)
  (test-source-tracking)
  (test-round-trips)
  (test-export-without-view)
  (test-export-strike-marked)
  (test-import-strike-marked)
  (test-compile-strike-marked)
  (check-end))
