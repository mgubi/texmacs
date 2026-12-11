
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; MODULE      : tm-modes.scm
;; DESCRIPTION : defining new TeXmacs modes and some frequently used modes
;; COPYRIGHT   : (C) 2001  Joris van der Hoeven
;;
;; This software falls under the GNU general public license version 3 or later.
;; It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
;; in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(texmacs-module (kernel texmacs tm-modes)
  (:use
    (kernel logic logic-rules) (kernel logic logic-query) (kernel logic logic-data)
    (kernel texmacs tm-plugins) (kernel texmacs tm-preferences)
    (kernel texmacs tm-program-languages)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Defining new modes
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (texmacs-mode-pred mode)
  (let* ((mode-str (symbol->string mode))
         (mode-root (substring mode-str 0 (- (string-length mode-str) 1)))
         (pred-str (string-append mode-root "?")))
    (string->symbol pred-str)))

(define-public (texmacs-mode item)
  (with (mode action . deps) item
    (let* ((pred (texmacs-mode-pred mode))
           (deps* (map list (map texmacs-mode-pred deps)))
           (l (if (== action #t) deps* (cons action deps*)))
           (test (if (null? l) #t (if (null? (cdr l)) (car l) (cons 'and l))))
           (defn (if (s7-scheme?)
                     ;; register the name: s7 procedures do not know their name
                     `(begin
                        (varlet *texmacs-module* ',pred (lambda () ,test))
                        (ahash-set! tm-defined-name ,pred ',pred))
                     `(define-public (,pred) ,test)))
           (rules (map (lambda (dep) (list dep mode)) deps))
           (logic-cmd `(logic-rules ,@rules))
           (arch1 `(set-symbol-procedure! ',mode ,pred))
           (arch2 `(set-symbol-procedure! ',pred ,pred)))
      (cond ((chez-scheme?)
             ;; in a Chez module body, no definition may follow an
             ;; expression: the side effects go into a dummy definition
             (list 'begin
                   (if (== mode 'always%)
                       `(define ,(fresh-tm-dummy) (void))
                       defn)
                   `(define ,(fresh-tm-dummy)
                      (begin ,arch1 ,arch2
                             ,@(if (== mode 'always%) '()
                                   ;; the name of the predicate (texmacs-mode-mode)
                                   `((ahash-set! tm-defined-name ,pred ',pred)))
                             ,@(if (null? deps) '() (list logic-cmd))
                             (void)))))
            (else
             (if (== mode 'always%) (set! defn '(noop)))
             (if (null? deps)
                 (list 'begin defn arch1 arch2)
                 (list 'begin defn arch1 arch2 logic-cmd)))))))

(define-public-macro (texmacs-modes . l)
  (if (or (s7-scheme?) (chez-scheme?))
      `(begin
         ,@(map texmacs-mode l))
      `(begin
         (set! temp-module ,(current-module))
         (set-current-module texmacs-user)
         ,@(map texmacs-mode l)
         (set-current-module temp-module))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Checking modes
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

; Every mode given to lazy-keyboard has its predicate here; the eval is only
; a fallback for a mode defined elsewhere, and raising and catching an error
; there at every lazy-keyboard-force is slow (#947)

(define-public (texmacs-in-mode? mode)
  (with proc (symbol-procedure mode)
    (if proc (proc)
        (catch #t (lambda () (eval (list mode))) (lambda err #f)))))

(define-public (texmacs-mode-mode pred)
  "Get drd predicate name associated to scheme predicate or symbol"
  (if (procedure? pred)
      (with name (procedure-symbol-name pred)
        (if name (texmacs-mode-mode name) 'unknown%))
      (let* ((pred-str (symbol->string pred))
             (pred-root (substring pred-str 0 (- (string-length pred-str) 1)))
             (mode-str (string-append pred-root "%")))
        (string->symbol mode-str))))

(define texmacs-submode-table (make-ahash-table))

(define-public (texmacs-submode? what* of*)
  "Test whether @what* is a sub-mode of @of*"
  (let* ((key (cons what* of*))
         (handle (ahash-get-handle texmacs-submode-table key)))
    (if handle (cdr handle)
        (let* ((what (texmacs-mode-mode what*))
               (of (texmacs-mode-mode of*))
               (result (or (== of 'always%)
                           (== what 'prevail%)
                           (nnull? (query of what)))))
          (ahash-set! texmacs-submode-table key result)
          result))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Checking whether certain features are supported
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-public (supports-chinese?)
  (!= (default-chinese-font) "roman"))

(define-public (supports-japanese?)
  (!= (default-japanese-font) "roman"))

(define-public (supports-korean?)
  (!= (default-korean-font) "roman"))

(define-public (supports-db?)
  (== (get-preference "database tool") "on"))

;; (the compact interface of Tau has the tools in its panel at the right,
;; whatever the preferences: tau-turn.scm)
(define compact-side-tools #f)
(define-public (set-compact-side-tools! on?)
  (set! compact-side-tools on?))
(define-public (compact-ui?)
  compact-side-tools)

(define-public (side-tools?)
  (or compact-side-tools
      (and (== (get-preference "side tools") "on")
           (== (get-preference "developer tool") "on"))))

(define-public (left-tools?)
  (and (== (get-preference "left tools") "on")
       (== (get-preference "developer tool") "on")))

(define-public (has-side-tools? n)
  (cond ((== n 0) (side-tools?))
        ((== n 1) (left-tools?))
        (else #f)))

(define-public (has-markup-gui?)
  (and (== (get-preference "markup gui") "on")
       (== (get-preference "developer tool") "on")))

(define-public (has-chatgpt?) #f)
(define-public (has-gemini?) #f)
(define-public (has-llama?) #f)
(define-public (has-mistral-7b?) #f)
(define-public (has-albert?) #f)
(define-public (has-claude?) #f)
(define-public (has-openrouter?) #f)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Mode related
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Versioning tool
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; With the preference "versioning tool" set to "auto", the versioning tool
;; is active for documents inside a working tree of Git or Subversion.
;; NOTE: this is tested very often (e.g. for the keyboard), hence the cache;
;; no external command is run here. Directories which are not versioned are
;; tested again after a while, for repositories created outside TeXmacs.

(define versioning-directory-table (make-ahash-table))
(define versioning-directory-delay 10000)

(define (versioning-directory-sub dir)
  (cond ((or (url-exists? (url-append dir ".git"))
             (url-exists? (url-append dir ".svn"))) dir)
        ((== (url-head dir) dir) #f)
        (else (versioning-directory-sub (url-head dir)))))

(define-public (versioning-directory u)
  "Root of the Git or Subversion working tree containing @u, or @#f"
  (and (url? u) (url-rooted? u) (not (url-rooted-tmfs? u))
       (not (url-rooted-web? u))
       (let* ((dir (url-head u))
              (key (url->system dir))
              (old (ahash-ref versioning-directory-table key)))
         (if (and old (or (url? old)
                          (< (- (texmacs-time) old) versioning-directory-delay)))
             (and (url? old) old)
             (with r (versioning-directory-sub dir)
               ;; NOTE: the time is kept for directories which are not versioned
               (ahash-set! versioning-directory-table key (or r (texmacs-time)))
               r)))))

(define-public (git-directory? u)
  "Is @u inside a Git working tree?"
  (and-with d (versioning-directory u)
    (url-exists? (url-append d ".git"))))

(define-public (git-context? u)
  "Is @u a document inside a Git working tree, or a Git page?"
  (or (git-directory? u)
      (and (url? u) (url-rooted-tmfs? u)
           (list-or (map (cut string-starts? (url->unix u) <>)
                         '("tmfs://git/" "tmfs://commit/" "tmfs://blame/"))))))

(define-public (versioning-directory-reset)
  (set! versioning-directory-table (make-ahash-table)))

(define-public (versioning-tool-active?)
  (with p (get-preference "versioning tool")
    (or (== p "on")
        (and (== p "auto")
             (with u (current-buffer)
               (or (nnot (versioning-directory u))
                   (and (url? u) (url-rooted-tmfs? u)
                        (list-or (map (cut string-starts? (url->unix u) <>)
                                      versioning-pages)))))))))

(define versioning-pages
  '("tmfs://git/" "tmfs://commit/" "tmfs://history/" "tmfs://revision/"
    "tmfs://blame/"))

(texmacs-modes
  (always% #t)
  (prevail% #t)
  (in-source% (== (get-env "mode") "src"))
  (in-text% (and (== (get-env "mode") "text") (not (in-graphics?))))
  (in-math% (and (== (get-env "mode") "math") (not (in-graphics?))))
  (in-prog% (and (== (get-env "mode") "prog") (not (in-graphics?))))
  (in-hybrid% (inside? 'hybrid))
  (in-hybrid-math% #t in-hybrid% in-math%)
  (in-math-not-hybrid% (not (inside? 'hybrid)) in-math%)
  (in-math-or-hybrid% (or (in-math?) (inside? 'hybrid)))
  (in-sem-math% (== (get-preference "semantic correctness") "on") in-math%)
  (in-table% (and (inside? 'table) (not (in-graphics?))))
  (in-session% (and (or (inside? 'session) (inside? 'program))
                    (not (in-graphics?))))
  (not-in-session% (not (inside? 'session)))
  (in-math-in-session% #t in-math% in-session%)
  (in-math-not-in-session% #t in-math% not-in-session%)
  (in-multicol-style% (!= (get-init "par-columns") "1"))
  (in-std% (style-has? "std-dtd"))
  (in-std-text% #t in-text% in-std%)
  (in-tmdoc% (style-has? "tmdoc-style"))
  (in-tmweb% (style-has? "tmweb-style") in-tmdoc%)
  (in-mmxdoc% (style-has? "mmxdoc-style") in-tmdoc%)
  (in-manual% (not (url-rooted-tmfs? (current-buffer))) in-tmdoc%)
  (in-database% (style-has? "database-style"))
  (in-bib% (style-has? "database-bib-style") in-database%)
  (in-preview-ref% (style-has? "preview-ref-package"))
  (in-smart-ref% (style-has? "smart-ref-package"))
  (in-plugin-with-converters%
   (plugin-supports-math-input-ref (get-env "prog-language")))
  (in-screens% (inside? 'screens))
  (in-active-graphics% (and (in-graphics?) (== (get-env "preamble") "false")))
  (in-article% (style-has? "header-article-package"))
  (in-book% (style-has? "header-book-package"))
  (in-letter% (style-has? "header-letter-package"))
  (in-seminar% (style-has? "header-seminar-package"))
  (in-generic% (style-has? "generic-style"))
  (in-code% (style-has? "code-style"))
  (in-browser% (style-has? "browser-style"))
  (in-beamer% (style-has? "beamer-style"))
  (in-poster% (style-has? "poster-style"))
  (in-edu% (style-has? "std-edu-dtd"))
  (in-edu-text% #t in-text% in-edu%)
  (in-edu-math% #t in-math% in-edu%)
  (in-auto% (style-has? "automate-dtd"))
  (in-comment% (style-has? "comment-dtd"))
  (with-any-selection% (selection-active-any?))
  (with-active-selection% (selection-active-normal?))
  (in-verbatim% (or (inside? 'verbatim) (inside? 'verbatim-code) 
                    (inside? 'code)) in-text%)
  (in-variants-disabled% 
   (tree-in? (tree-up (cursor-tree)) '(hlink reference pageref label))))

;; in-<name>% and in-prog-<name>% for each program language
;; (tm-program-languages.scm). On Chez the modes are made when the module is
;; compiled, like the others of this file: the public names of a module are
;; only global once it is loaded, so the eval would not find texmacs-mode.
(define-macro (program-language-modes)
  `(texmacs-modes ,@(program-language-mode-items)))
(if (chez-scheme?)
    (program-language-modes)
    (eval `(texmacs-modes ,@(program-language-mode-items))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Language related
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-public supported-languages
  '("british" "bulgarian" "chinese" "croatian" "czech"
    "danish" "dutch" "english" "esperanto" "finnish" "french" "german" "greek"
    "hungarian" "italian" "japanese" "korean" "polish"
    "portuguese" "romanian" "russian" "slovak" "slovene" "spanish"
    "swedish" "taiwanese" "ukrainian"))

(define-public (supported-language? lan)
  (and (in? lan supported-languages)
       (cond ((== lan "chinese") (supports-chinese?))
             ((== lan "japanese") (supports-japanese?))
             ((== lan "korean") (supports-korean?))
             ((== lan "taiwanese") (supports-chinese?))
             (else #t))))

(texmacs-modes
  (in-cyrillic% (in? (get-env "language")
                     '("bulgarian" "russian" "ukrainian")) in-text%)
  (in-oriental% (in? (get-env "language")
                     '("chinese" "japanese" "korean" "taiwanese")) in-text%)
  (in-english% (in? (get-env "language")
                    '("british" "english")) in-text%)
  (in-american% (== (get-env "language") "english") in-text%)
  (in-british% (== (get-env "language") "british") in-text%)
  (in-bulgarian% (== (get-env "language") "bulgarian") in-cyrillic%)
  (in-chinese% (== (get-env "language") "chinese") in-oriental%)
  (in-croatian% (== (get-env "language") "croatian") in-text%)
  (in-czech% (== (get-env "language") "czech") in-text%)
  (in-danish% (== (get-env "language") "danish") in-text%)
  (in-dutch% (== (get-env "language") "dutch") in-text%)
  (in-esperanto% (== (get-env "language") "esperanto") in-text%)
  (in-finnish% (== (get-env "language") "finnish") in-text%)
  (in-french% (== (get-env "language") "french") in-text%)
  (in-german% (== (get-env "language") "german") in-text%)
  (in-greek% (== (get-env "language") "greek") in-text%)
  (in-hungarian% (== (get-env "language") "hungarian") in-text%)
  (in-italian% (== (get-env "language") "italian") in-text%)
  (in-japanese% (== (get-env "language") "japanese") in-oriental%)
  (in-korean% (== (get-env "language") "korean") in-oriental%)
  (in-polish% (== (get-env "language") "polish") in-text%)
  (in-portuguese% (== (get-env "language") "portuguese") in-text%)
  (in-romanian% (== (get-env "language") "romanian") in-text%)
  (in-russian% (== (get-env "language") "russian") in-cyrillic%)
  (in-slovak% (== (get-env "language") "slovak") in-text%)
  (in-slovene% (== (get-env "language") "slovene") in-text%)
  (in-spanish% (== (get-env "language") "spanish") in-text%)
  (in-swedish% (== (get-env "language") "swedish") in-text%)
  (in-taiwanese% (== (get-env "language") "taiwanese") in-oriental%)
  (in-ukrainian% (== (get-env "language") "ukrainian") in-cyrillic%)

  (in-math-english% (in? (get-env "language")
                         '("british" "english")) in-math%)
  (in-math-american% (== (get-env "language") "english") in-math%)
  (in-math-british% (== (get-env "language") "british") in-math%)
  (in-math-dutch% (== (get-env "language") "dutch") in-math%)
  (in-math-french% (== (get-env "language") "french") in-math%)
  (in-math-german% (== (get-env "language") "german") in-math%)
  (in-math-italian% (== (get-env "language") "italian") in-math%)
  (in-math-portuguese% (== (get-env "language") "portuguese") in-math%)
  (in-math-spanish% (== (get-env "language") "spanish") in-math%))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Keyboard related
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-public remote-control-flag? #f)
(define-public remote-control-remap (make-ahash-table))

(define-public (cyrillic-input-method? what)
  (== (get-preference "cyrillic input method") what))

(texmacs-modes
  (like-emacs% (has-look-and-feel? "emacs"))
  (like-gnome% (has-look-and-feel? "gnome"))
  (like-kde% (has-look-and-feel? "kde"))
  (like-macos% (has-look-and-feel? "macos"))
  (like-windows% (has-look-and-feel? "windows"))
  (like-std% (has-look-and-feel? "std"))
  (simple-menus% (== (get-preference "detailed menus") "simple"))
  (detailed-menus% (== (get-preference "detailed menus") "detailed"))
  (place-per-buffer% (== (get-preference "buffer management") "separate"))
  (buffers-share-place% (== (get-preference "buffer management") "shared"))
  (with-database-tool% (== (get-preference "database tool") "on"))
  (with-debugging-tool% (== (get-preference "debugging tool") "on"))
  (with-developer-tool% (== (get-preference "developer tool") "on"))
  (with-linking-tool% (== (get-preference "linking tool") "on"))
  (with-presentation-tool% (== (get-preference "presentation tool") "on"))
  (with-remote-tool% (== (get-preference "remote tool") "on"))
  (with-source-tool% (== (get-preference "source tool") "on"))
  (with-versioning-tool% (versioning-tool-active?))
  (with-keyboard-tool% (== (get-preference "keyboard tool") "on"))
  (in-presentation% (or (style-has? "beamer-style")
                        (== (get-preference "presentation tool") "on")
                        (inside? 'screens)) in-beamer%)
  (search-mode% (== (get-input-mode) 1))
  (replace-mode% (== (get-input-mode) 2))
  (spell-mode% (== (get-input-mode) 3))
  (complete-mode% (== (get-input-mode) 4))
  (remote-control-mode% (== remote-control-flag? #t))
  (in-cyrillic-jcuken% (cyrillic-input-method? "jcuken") in-cyrillic%)
  (in-cyrillic-translit% (cyrillic-input-method? "translit") in-cyrillic%)
  (in-cyrillic-yawerty% (cyrillic-input-method? "yawerty") in-cyrillic%)
  (in-cyrillic-koi8% (cyrillic-input-method? "koi8") in-cyrillic%)
  (in-cyrillic-cp1251% (cyrillic-input-method? "cp1251") in-cyrillic%)
  (in-math-like-macos% #t in-math% like-macos%))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Lazy initializations
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-public lazy-initialize-id 0)
(define-public lazy-initialize-pending '())

(define-public (lazy-initialize-impl id pred? module)
  (set! lazy-initialize-pending
        (cons (list id pred? module) lazy-initialize-pending)))

(define-public (lazy-initialize-do l id)
  (cond ((null? l) l)
        ((or (== (caar l) id) (and (== id #t) ((cadar l))))
         ((caddar l))
         (lazy-initialize-do (cdr l) id))
        (else (cons (car l) (lazy-initialize-do (cdr l) id)))))

(define-public-macro (lazy-initialize module pred?)
  `(with id lazy-initialize-id
     (set! lazy-initialize-id (+ id 1))
     (lazy-initialize-impl id
       (lambda ()
         ,pred?)
       (lambda ()
         (import-from ,module)))
     (delayed
       (:idle 5000)
       (set! lazy-initialize-pending
             (lazy-initialize-do lazy-initialize-pending id))
       (import-from ,module))))

(define-public (lazy-initialize-force)
  (set! lazy-initialize-pending
        (lazy-initialize-do lazy-initialize-pending #t)))
