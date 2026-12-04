
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; MODULE      : init-ai.scm
;; DESCRIPTION : placeholder for various AI plugins
;; COPYRIGHT   : (C) 2025  Joris van der Hoeven
;;
;; This software falls under the GNU general public license version 3 or later.
;; It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
;; in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Ollama command line tools
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; in a web browser there is no ollama program to ask: the models are those
;; which its server gave (ai-update-models, a button of the preferences)
(tm-define (ollama-models)
  (if (defined? 'web-javascript) (ai-models-downloaded "ollama")
      (ollama-models-listed)))

(define (ollama-models-listed)
  (let* ((ret (eval-system "ollama list"))
         (lines** (string-decompose ret "\n"))
         (lines* (if (null? lines**) lines** (cdr lines**)))
         (lines (if (and (nnull? lines*) (== (cAr lines*) ""))
                    (cDr lines*) lines*))
         (models (map (lambda (l) (car (string-decompose l " "))) lines)))
    (sort models string<=?)))

(tm-define (ollama-model-variants model)
  (with models (ollama-models)
    (append-map (lambda (m)
                  (if (string-starts? m model) (list m) (list)))
                models)))

(tm-define (ollama-default-model)
  (let* ((l (ollama-models))
         (llama (ollama-model-variants "llama")))
    (cond ((nnull? llama) (car llama))
          ((nnull? l) (car l))
          (else "llama3"))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Preferences
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-preferences
  ("ollama server" "localhost" noop)
  ("ollama port" "11434" noop)
  ("ollama model" "default" noop)
  ("ollama-text-input" "on" noop)
  ("chatgpt-text-input" "on" noop)
  ("gemini-text-input" "on" noop)
  ("open-mistral-7b-text-input" "on" noop)
  ("claude-text-input" "on" noop)
  ("openrouter-text-input" "on" noop)
  ("ai raw answer" "on" noop)
  ("ai show reasoning" "on" noop)
  ("ai show usage" "on" noop)
  ("ai tikz compile" "ask" noop)
  ("chatgpt model" "gpt-5-mini" noop)
  ("gemini model" "gemini-2.5-flash" noop)
  ("open-mistral-7b model" "mistral-small-latest" noop)
  ("claude model" "claude-sonnet-5-5" noop)
  ("openrouter model" "openrouter/auto" noop)
  ("albert api key" "" noop)
  ("albert-text-input" "on" noop)
  ("albert ai-agents corrector" "default" noop)
  ("albert ai-agents interlocutor" "default" noop)
  ("albert ai-agents translator" "default" noop)
  ("albert model" "openweight-large" noop))

(tm-define (albert-env-key?)
  (and (ai-clean-key (getenv "ALBERT_API_KEY")) #t))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; API keys: in the wallet when it is on, else a preference, else the
;; environment. A key given while the wallet is on goes to the wallet (and
;; the preference is emptied), so that it is only kept encrypted; the plug-ins
;; are set up again when a key changes or the wallet is turned on, since
;; which engines are there depends on their keys.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (ai-key-entry engine) (list "ai" engine "api key"))

;; a key without the spaces and line breaks around it, #f when nothing is
;; left: a key pasted or read from a file often ends with a line break, which
;; breaks the Authorization header of the requests, and the engines then
;; answer with misleading errors (#1007). Applies to every source of a key
;; (wallet, preferences, environment) and to a key which is stored
(tm-define (ai-clean-key k)
  (and (string? k)
       (with t (tm-string-trim-both k)
         (and (!= t "") t))))

(define (ai-wallet-key engine)
  (and (supports-wallet?) (wallet-on?)
       (ai-clean-key (wallet-get (ai-key-entry engine)))))

;; the key of the preferences ("default" when there is none)
(define (ai-preference-key engine)
  (with p (ai-clean-key (get-preference (string-append engine " api key")))
    (and p (!= p "default") p)))

(tm-define (ai-api-key engine env)
  (or (ai-wallet-key engine)
      (ai-preference-key engine)
      (ai-clean-key (getenv env))
      ""))

(define ai-in-wallet "(in the wallet)")

(tm-define (ai-api-key-shown engine)
  (if (ai-wallet-key engine) ai-in-wallet
      (or (ai-preference-key engine) "")))

;; the field of a key: a password field, the key is never shown in clear.
;; A key in the wallet is said so next to the field, which stays empty: an
;; empty answer keeps it (Delete entries of the wallet removes it)
(tm-define (ai-api-key-typed engine answer)
  (let ((key (and (string? answer) (or (ai-clean-key answer) ""))))
    (cond ((not key) (noop))
          ((ai-wallet-key engine)
           (when (!= key "")
             (ai-set-api-key engine key)
             (ai-key-status-set engine "saved")))
          ((!= key (or (ai-preference-key engine) ""))
           (ai-set-api-key engine key)
           (ai-key-status-set engine (if (== key "") "removed" "saved")))
          ((!= key "") (ai-key-status-set engine "saved")))))

;; what became of the key last typed, next to its field: a key is saved as
;; soon as it is typed (Return, or leaving the field), which nothing else
;; shows, the window staying as it was (#455). (The table outlives the
;; loads of this file, as ai-wallet-hook-added? below: a key given loads it
;; again)
(define ai-key-status
  (if (defined? 'ai-key-status) ai-key-status (make-ahash-table)))

(define (ai-key-status-set engine status)
  (ahash-set! ai-key-status engine status)
  (refresh-now "ai-key-status"))

(tm-widget (ai-api-key-input engine width)
  (hlist
    (input (ai-api-key-typed engine answer)
           "password"
           (list (if (ai-wallet-key engine) ""
                     (or (ai-preference-key engine) "")))
           width)
    (assuming (ai-wallet-key engine)
      // (text ai-in-wallet))
    ;; (if, not assuming: only if is evaluated again at a refresh)
    (refreshable "ai-key-status"
      (if (== (ahash-ref ai-key-status engine) "saved")
          // (text "saved"))
      (if (== (ahash-ref ai-key-status engine) "removed")
          // (text "removed")))))

(define (ai-store-api-key engine key)
  (if (and (supports-wallet?) (wallet-on?))
      (begin
        (if (== key "")
            (wallet-delete (ai-key-entry engine))
            (wallet-set (ai-key-entry engine) key))
        (set-preference (string-append engine " api key") ""))
      (set-preference (string-append engine " api key") key))
  (reinit-plugin-single "ai"))

;; a wallet which is there but closed: it may hold the keys
(define (ai-wallet-closed?)
  (and (supports-wallet?) (wallet-initialized?) (wallet-off?)))

;; a key given while the wallet is closed: it is opened first, to keep the
;; key there (if it is not opened, the key is kept in the preferences)
(tm-define (ai-set-api-key engine given)
  (let ((key (or (ai-clean-key given) "")))
    (when (!= key ai-in-wallet)
      (if (and (!= key "") (ai-wallet-closed?))
          (wallet-dialogue-turn-on
           (lambda (r)
             (when (!= r "Ok")
               (set-message "The key is kept in the preferences, not encrypted"
                            (string-append "Key of " (session-name engine))))
             (ai-store-api-key engine key)))
          (ai-store-api-key engine key)))))

;; (once: this file is loaded again when a key is given or the wallet is
;; turned on, and each load added a hook, which loads it again, so that the
;; hooks doubled each time; the flag outlives the loads)
(define ai-wallet-hook-added?
  (and (defined? 'ai-wallet-hook-added?) ai-wallet-hook-added?))
(when (and (supports-wallet?) (not ai-wallet-hook-added?))
  (set! ai-wallet-hook-added? #t)
  (wallet-add-on-hook (lambda () (reinit-plugin-single "ai"))))

(tm-define (ai-models)
  (list "chatgpt" "claude" "gemini" "open-mistral-7b" "openrouter" "albert"
        "ollama"))

;; the engines which are asked with a key, its environment variable, and the
;; models proposed in the preferences ("" for another one)
(define ai-keyed-engines
  '(("chatgpt" "OPENAI_API_KEY" "gpt-5-mini" "gpt-5" "gpt-5-nano" "")
    ("claude" "ANTHROPIC_API_KEY"
     "claude-sonnet-5-5" "claude-opus-5-5" "claude-haiku-4-5" "")
    ("gemini" "GEMINI_API_KEY"
     "gemini-2.5-flash" "gemini-2.5-pro" "gemini-2.5-flash-lite" "")
    ("open-mistral-7b" "MISTRAL_API_KEY" "mistral-small-latest"
     "mistral-medium-latest" "mistral-large-latest" "open-mistral-7b" "")
    ;; the models of many providers, named provider/model; openrouter/auto
    ;; chooses one for each question
    ("openrouter" "OPENROUTER_API_KEY" "openrouter/auto" "openai/gpt-5-mini"
     "anthropic/claude-sonnet-4.5" "google/gemini-2.5-flash"
     "deepseek/deepseek-chat" "google/gemini-2.5-flash-image" "")))

(define (ai-key-env name)
  (with e (assoc name ai-keyed-engines) (if e (cadr e) "")))

;; the models proposed: those which the engine gave last (ai-update-models),
;; else a few known ones; "" for another one
(define (ai-model-variants name)
  (with l (ai-models-downloaded name)
    (if (nnull? l) (append l (list ""))
        (with e (assoc name ai-keyed-engines) (if e (cddr e) (list ""))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The models which an engine has, asked to it (with its key)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; a GET request, its answer as text ("" when there is none): http-get
;; (web_files.cpp), made by the browser in a web browser, by Qt, by libcurl
;; or else by the curl program; the headers (the key) stay out of any
;; command line but with the curl program
(define (ai-http-get url headers)
  (http-get url (append-map (lambda (h) (list (car h) (cdr h))) headers)))

;; a value of a JSON object (as json->tree reads it)
(define (json-ref t key)
  (and (pair? t) (== (car t) 'attr)
       (let loop ((l (cdr t)))
         (cond ((or (null? l) (null? (cdr l))) #f)
               ((== (car l) key) (cadr l))
               (else (loop (cddr l)))))))

(define (json-items t)
  (if (and (pair? t) (== (car t) 'tuple)) (cdr t) (list)))

(define (json-string t) (if (string? t) t ""))

(define (ai-models-request name)
  (with key (ai-api-key name (ai-key-env name))
    (cond ((== name "chatgpt")
           (list "https://api.openai.com/v1/models"
                 (list (cons "Authorization" (string-append "Bearer " key)))))
          ((== name "claude")
           (list "https://api.anthropic.com/v1/models?limit=100"
                 (list (cons "x-api-key" key)
                       (cons "anthropic-version" "2023-06-01")
                       (cons "anthropic-dangerous-direct-browser-access"
                             "true"))))
          ((== name "gemini")
           (list "https://generativelanguage.googleapis.com/v1beta/models?pageSize=1000"
                 (list (cons "x-goog-api-key" key))))
          ((== name "openrouter")
           (list "https://openrouter.ai/api/v1/models"
                 (list (cons "Authorization" (string-append "Bearer " key)))))
          ((== name "open-mistral-7b")
           (list "https://api.mistral.ai/v1/models"
                 (list (cons "Authorization" (string-append "Bearer " key)))))
          ((== name "albert")
           (list "https://albert.api.etalab.gouv.fr/v1/models"
                 (list (cons "Authorization"
                             (string-append "Bearer "
                                            (ai-api-key "albert"
                                                        "ALBERT_API_KEY"))))))
          ((== name "ollama")
           (list (string-append "http://" (get-preference "ollama server")
                                ":" (get-preference "ollama port")
                                "/api/tags")
                 (list)))
          (else #f))))

;; the models of the answer which can chat
(define (ai-models-of name t)
  (cond ((== name "gemini")
         (map (lambda (m)
                (with n (json-string (json-ref m "name"))
                  (if (string-starts? n "models/") (string-drop n 7) n)))
              (list-filter
               (json-items (json-ref t "models"))
               (lambda (m)
                 (in? "generateContent"
                      (json-items (json-ref m "supportedGenerationMethods")))))))
        ((== name "ollama")
         (map (lambda (m) (json-string (json-ref m "name")))
              (json-items (json-ref t "models"))))
        (else
         (with l (map (lambda (m) (cons (json-string (json-ref m "id")) m))
                      (json-items (json-ref t "data")))
           (map car
                (list-filter
                 l
                 (lambda (p)
                   (let ((id (car p)) (m (cdr p)))
                     (cond ((== id "") #f)
                           ((and (== name "chatgpt")
                                 (or (string-starts? id "gpt-image")
                                     (string-starts? id "dall-e-3")))
                            #t) ; they draw pictures
                           ((== name "chatgpt")
                            (and (or (string-starts? id "gpt-")
                                     (and (string-starts? id "o")
                                          (> (string-length id) 1)
                                          (char-numeric? (string-ref id 1))))
                                 (not (list-or
                                       (map (lambda (w) (string-contains? id w))
                                            '("audio" "realtime" "tts"
                                              "transcribe" "image" "search"
                                              "embedding" "instruct"))))))
                           ((== name "openrouter")
                            ;; those which write, or draw
                            (with o (json-items
                                     (json-ref (json-ref m "architecture")
                                               "output_modalities"))
                              (or (null? o) (in? "text" o) (in? "image" o))))
                           ((== name "open-mistral-7b")
                            (with c (json-ref m "capabilities")
                              (or (not c)
                                  (== (json-ref c "completion_chat") "true"))))
                           (else #t))))))))))

(define (ai-models-downloaded name)
  (with s (get-preference (string-append name " models"))
    (if (or (not (string? s)) (== s "") (== s "default")) (list)
        (string-decompose s " "))))

;; The list of the models of OpenRouter has their prices, also those of the
;; models of OpenAI, Anthropic, Google and Mistral: it is kept in the home,
;; where ai.cpp finds it to estimate the cost of the answers of the engines
;; which do not give it (ai_estimate_cost). It is asked only here, when the
;; list of the models of OpenRouter is updated.
(define (ai-keep-prices ans)
  (with dir (string->url "$TEXMACS_HOME_PATH/system/ai")
    (when (not (url-exists? dir)) (system-mkdir dir))
    (string-save ans (url-append dir "openrouter-models.json"))
    (cpp-ai-set-prices ans)))

;; asks the engine its models, keeps them in the preferences; the number of
;; models, or a text which says why there are none
(tm-define (ai-update-models name)
  (with r (ai-models-request name)
    (if (not r) "this engine gives no list of its models"
        (let* ((ans (ai-http-get (car r) (cadr r)))
               (t (if (== ans "") #f
                      (catch #t (lambda () (tree->stree (json->tree ans)))
                        (lambda args #f))))
               (l (if t (sort (ai-models-of name t) string<=?) (list)))
               ;; (the model which chooses one, not in the list)
               (l (if (and (== name "openrouter") (nnull? l))
                      (cons "openrouter/auto" l) l)))
          (cond ((nnull? l)
                 (set-preference (string-append name " models")
                                 (string-recompose l " "))
                 (when (== name "openrouter") (ai-keep-prices ans))
                 (length l))
                ((== ans "") "no answer (network, key, or the site refuses the page)")
                ((and t (json-ref t "error"))
                 (with e (json-ref t "error")
                   (or (and (pair? e) (json-string (json-ref e "message")))
                       (json-string e))))
                (else "no models in the answer"))))))

;; the model which a session of the engine asks (as ai.cpp chooses it)
(define (ai-default-model name)
  (let* ((pref (cond ((== name "ollama") "ollama model")
                     (else (string-append name " model"))))
         (m (get-preference pref))
         (known (with e (assoc name ai-keyed-engines)
                  (and e (pair? (cddr e)) (caddr e)))))
    (cond ((and (string? m) (!= m "") (!= m "default")) m)
          ((== name "ollama") (ollama-default-model))
          ((== name "albert") name)
          (known known)
          (else ""))))

;; The model of a session: in the document, as (with "ai-model" m session)
;; around it, else the one of the preferences of the engine (which the
;; sessions without a model of their own, and the folds, ask)
(define (ai-session-with s)
  ;; the with which holds the variables of the session s (its last child)
  (with w (and s (tree-up s))
    (and w (tree-is? w 'with) (odd? (tree-arity w))
         (== (tree-index s) (- (tree-arity w) 1))
         w)))

(define (ai-session-var-index w var)
  (let loop ((i 0))
    (cond ((>= (+ i 1) (tree-arity w)) #f)
          ((and (tree-atomic? (tree-ref w i))
                (== (tree->string (tree-ref w i)) var)) i)
          (else (loop (+ i 2))))))

;; a variable of a session (ai-model, ai-document), #f when it has none
(define (ai-session-var s var)
  (let* ((w (ai-session-with s))
         (i (and w (ai-session-var-index w var))))
    (and i (tree-atomic? (tree-ref w (+ i 1)))
         (tree->string (tree-ref w (+ i 1))))))

(define (ai-set-session-var s var val)
  (let* ((w (ai-session-with s))
         (i (and w (ai-session-var-index w var))))
    (cond (i (tree-assign (tree-ref w (+ i 1)) val))
          (w (tree-insert! w (- (tree-arity w) 1) (list var val)))
          (else (tree-insert-node! s 2 `(with ,var ,val))))))

;; (for tools/ai/ai-folds.scm)
(tm-define (ai-tree-var s var) (ai-session-var s var))
(tm-define (ai-tree-set-var! s var val) (ai-set-session-var s var val))

(define (ai-tree-model s name)
  (or (ai-session-var s "ai-model") (ai-default-model name)))

;; the session of the engine at the cursor, or its executable fold, if any
;; (both have their model and their settings: ai-session-var)
(define (ai-cursor-session name)
  (with s (tree-innermost (lambda (t) (tree-in? t '(session script-input
                                                     script-output))))
    (and s (tree-atomic? (tree-ref s 0))
         (== (tree->string (tree-ref s 0)) name)
         s)))

(define (ai-session-model name)
  (ai-tree-model (ai-cursor-session name) name))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The instructions of the engines (their system prompt): a text file of the
;; user for each engine, which the preferences open, else the default one,
;; which tells how to write LaTeX which TeXmacs takes well
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define ai-default-instructions-text
  (string-append
   "You are a chatbot inside GNU TeXmacs, a scientific editor. Your answer "
   "is converted from LaTeX into a TeXmacs document: it is not compiled by "
   "LaTeX, so only its structure and its mathematics count.\n"
   "\n"
   "Write the answer as one complete LaTeX document: \\documentclass{article}, "
   "the preamble, \\begin{document}, the answer, \\end{document}. No Markdown, "
   "and no code fences around the document.\n"
   "\n"
   "- Structure: \\section*, \\subsection*, \\paragraph, the environments "
   "itemize, enumerate and description (without options in brackets), "
   "tabular, quote, and verbatim for code.\n"
   "- Mathematics: $...$, \\[...\\], and the environments of amsmath "
   "(equation, align, gather, cases, pmatrix...), with the symbols of "
   "amssymb.\n"
   "- Text: \\emph, \\textbf, \\textit, \\texttt, \\footnote, \\href.\n"
   "- Leave out what only matters for printing: the packages geometry, "
   "fontenc, inputenc, lmodern, microtype, enumitem; \\setlength, \\vspace, "
   "\\hfill, \\newpage, minipage, the placement of figures.\n"
   "- Pictures: in TikZ, a tikzpicture (or tikzcd, circuitikz), with "
   "pgfplots for the graphs of functions and data; put \\usepackage{pgfplots}, "
   "\\usetikzlibrary, \\usepgfplotslibrary and \\pgfplotsset in the preamble. "
   "The packages for pictures are pgfplots, tikz-cd, circuitikz and chemfig. "
   "Or in SVG: a complete svg element, with its xmlns attribute, inside "
   "\\begin{verbatim}...\\end{verbatim}.\n"
   "- Images in PNG or JPEG (an artistic rendition, a painting, a "
   "photograph): if you can make images, make one; it is shown with the "
   "answer. An image you have as data goes in "
   "\\includegraphics{data:image/png;base64,...} (or image/jpeg). Do not "
   "write the data of an image which you did not make.\n"
   "- Do not define new commands, and use no other packages than those "
   "above.\n"
   "- Answer in the language of the question.\n"))

(tm-define (ai-default-instructions name)
  ai-default-instructions-text)

(define (ai-instructions-file name)
  (string-append "$TEXMACS_HOME_PATH/system/ai/" name "-instructions.txt"))

;; the instructions of an engine (text in UTF-8), for ai.cpp
(tm-define (ai-instructions name)
  (with u (ai-instructions-file name)
    (if (url-exists? u) (string-load u) (ai-default-instructions name))))

;; the file of the instructions, in a new tab (made from the default ones
;; the first time): saving it changes them
(tm-define (ai-edit-instructions name)
  (with u (ai-instructions-file name)
    (when (not (url-exists? u))
      (with d "$TEXMACS_HOME_PATH/system/ai"
        (when (not (url-exists? d)) (system-mkdir d)))
      (string-save (ai-default-instructions name) u))
    (load-buffer-in-new-window u)))

(tm-define (ai-reset-instructions name)
  (with u (ai-instructions-file name)
    (when (url-exists? u) (system-remove u))
    (set-message "The default instructions are used" (session-name name))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The conversation of a session, sent with a question as its context
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define ai-io-tags
  '(unfolded-io folded-io unfolded-io-text folded-io-text
    unfolded-io-math folded-io-math))

(define (ai-context-size name)
  (with s (get-preference (string-append name " context size"))
    (if (and (string? s) (string->number s)) (string->number s) 10)))

;; the text of a field (as the input is sent: LaTeX, in UTF-8); an answer
;; is in text mode (ai_latex_output), which would be \text{...}
(define (ai-unwrap x)
  (cond ((and (tm-func? x 'document 1)) (ai-unwrap (cadr x)))
        ((and (tm-func? x 'with 3) (== (cadr x) "mode") (== (caddr x) "text"))
         (ai-unwrap (cadddr x)))
        (else x)))

;; the answer as it came, if it is kept in the field (ai.cpp, ai_raw_fold)
(define (ai-raw-text x)
  (cond ((not (pair? x)) #f)
        ((and (tm-func? x 'with 3) (== (cadr x) "ai-raw"))
         (with code (select (cadddr x) '(:* verbatim-code 0))
           (and (nnull? code)
                (with d (car code)
                  ;; (each line converted: a newline is a character of Cork;
                  ;; as source code, which keeps ... as it is)
                  (string-recompose
                   (map (lambda (l) (if (string? l) (cork->sourcecode l) ""))
                        (if (tm-func? d 'document) (cdr d) (list d)))
                   "\n")))))
        (else (list-or (map ai-raw-text (cdr x))))))

(define (ai-field-text name t)
  (let* ((x (tm->stree t))
         (raw (ai-raw-text x)))
    (or raw
        (with s (ai-serialize name (ai-unwrap (ai-answer-only x)))
          (if (string? s) s "")))))

;; an answer without what ai.cpp puts around it: its reasoning, its tokens,
;; the answer as it came
(define (ai-extra? x)
  (or (and (tm-func? x 'with 3) (string? (cadr x))
           (in? (cadr x) '("ai-raw" "ai-usage" "ai-reasoning")))
      (tm-func? x 'errput)))

(define (ai-answer-only x)
  (if (tm-func? x 'document)
      (with l (list-filter (cdr x) (lambda (y) (not (ai-extra? y))))
        (cons 'document (if (null? l) (list "") l)))
      x))

;; The questions and answers of the fields of the session above the one
;; which is evaluated, the last ones (ai-context-size), as a list (question
;; answer ...); #f when the evaluation is not in a session (a fold): the
;; engine then has the last exchanges kept in memory (ai.cpp)
;; the field of the session which is evaluated (its output is where the
;; answer goes), #f for a fold
(define (ai-pending-field name chat)
  (let* ((l (pending-ref name chat))
         (item (and (nnull? l) (car l)))
         (p (and item (>= (length item) 4) (third item))))
    (and p (not (tree? p))
         (let ((out (catch #t (lambda () (tree-pointer->tree p))
                      (lambda args #f))))
           (and (tree? out) (tree-up out))))))

;; The fold which asks (ai-request-prepare), #f for a field of a session:
;; the files attached to its question go with it
(define ai-fold-of-request #f)

;; The model of a request: that of the session of the field which is
;; evaluated (ai-request sets it while ai.cpp makes the request, and
;; ai_model_name asks it), else the one of the preferences
(define ai-model-of-request "")
(tm-define (ai-model-override) ai-model-of-request)

;; The executable folds of the engines (tools/ai/ai-folds.scm): each asks
;; its question alone (no context but the document, when the fold sends
;; it), with its model and its settings (as a session: ai-session-var), and
;; keeps its answer, which is the answer alone (its tokens on the status
;; bar). ai-fold-pop gives the fold of a request which is not in a session.
(tm-define (ai-request-prepare name chat)
  (let* ((field (ai-pending-field name chat))
         (doc (and field (tree-up field)))
         (s (and doc (tree-up doc)))
         (s (if field
                (and s (tree-is? s 'session) s)
                (and (defined? 'ai-fold-pop) (ai-fold-pop name chat)))))
    (set! ai-fold-of-request (and (not field) s))
    (set! ai-model-of-request (or (and s (ai-session-var s "ai-model")) ""))
    (set! ai-document-of-request
          (if (and s (== (ai-session-var s "ai-document") "true"))
              (ai-document-latex s) ""))))

(tm-define (ai-request-done)
  (set! ai-fold-of-request #f)
  (set! ai-model-of-request "")
  (set! ai-document-of-request ""))

;; The document as the context of a session (its variable ai-document): the
;; document which holds the session, as LaTeX, without the sessions of the
;; chatbots; ai.cpp gives it after the instructions (to Claude as a block of
;; its system prompt which it caches)
(define ai-document-of-request "")
(tm-define (ai-document-override) ai-document-of-request)

(define ai-document-max 400000) ; characters

(define (ai-buffer-body t)
  (if (or (not (tree-up t)) (tree-is-buffer? t)) t (ai-buffer-body (tree-up t))))

(define (ai-session-stree? x)
  (or (and (pair? x) (in? (car x) '(session script-input script-output))
           (>= (length x) 2) (in? (cadr x) (ai-models)))
      (and (pair? x) (== (car x) 'with) (ai-session-stree? (cAr x)))))

(define (ai-strip-sessions x)
  (cond ((not (pair? x)) x)
        ((ai-session-stree? x) "")
        ((== (car x) 'document)
         (with l (map ai-strip-sessions
                      (list-filter (cdr x) (lambda (y) (not (ai-session-stree? y)))))
           (cons 'document (if (null? l) (list "") l))))
        (else (cons (car x) (map ai-strip-sessions (cdr x))))))

(define (ai-document-latex s)
  (let* ((body (ai-buffer-body s))
         (x (ai-strip-sessions (tree->stree body)))
         (l (catch #t
              (lambda () (convert (stree->tree x) "texmacs-tree" "latex-snippet"))
              (lambda args ""))))
    (if (> (string-length l) ai-document-max)
        (string-append (substring l 0 ai-document-max) "\n[...]")
        l)))

(tm-define (ai-session-document? lan)
  (with s (ai-cursor-session lan)
    (and s (== (ai-session-var s "ai-document") "true"))))

(tm-define (ai-toggle-session-document lan)
  (with s (ai-cursor-session lan)
    (when s
      (with on? (== (ai-session-var s "ai-document") "true")
        (ai-set-session-var s "ai-document" (if on? "false" "true"))
        (set-message (if on? "The questions are sent without the document"
                         "The questions are sent with the document")
                     (session-name lan))))))

;; the fields above the one which is evaluated whose question and answer
;; go with it (the last ones, ai-context-size), as (field question answer);
;; #f when the field is not in a document, '() for a fold
(define (ai-context-fields name chat field)
  (with doc (and field (tree-up field))
    (cond ((not field) '())
          ((not (and doc (tm-func? doc 'document))) #f)
          (else
           (let* ((i (tree-index field))
                  (l (append-map
                      (lambda (j)
                        (with f (tree-ref doc j)
                          (if (not (tree-in? f ai-io-tags)) (list)
                              (let ((q (ai-field-text name (tree-ref f 1)))
                                    (a (ai-field-text name (tree-ref f 2))))
                                (if (or (== q "") (== a "")
                                        (string-starts? a "Error:"))
                                    (list)
                                    (list (list f q a)))))))
                      (.. 0 i)))
                  (n (ai-context-size name)))
             (if (> (length l) n) (list-tail l (- (length l) n)) l))))))

(tm-define (ai-session-context name chat)
  (with l (ai-context-fields name chat (ai-pending-field name chat))
    (and l (append-map cdr l))))

;; the files of the questions (attachments, tools/ai/ai-attachments.scm)
;; which ai.cpp sends as parts of their messages: "i<tab>mime<tab>name<tab>
;; file", i the question (0 the first of the context, the last the one
;; which is asked)
(define (ai-question-files q)
  (ai-stree-attachments (tree->stree q)))

;; the question which is asked: the input of the field of the session, or
;; the question of the fold (ai-fold-of-request)
(define (ai-asked-question name chat)
  (with field (ai-pending-field name chat)
    (cond (field (tree-ref field 1))
          ((and ai-fold-of-request (tree? ai-fold-of-request))
           (tree-ref ai-fold-of-request 2))
          (else #f))))

(tm-define (ai-session-attachments name chat)
  (let* ((field (ai-pending-field name chat))
         (l (or (ai-context-fields name chat field) '()))
         (qs (append (map (lambda (x) (tree-ref (car x) 1)) l)
                     (with q (ai-asked-question name chat)
                       (if q (list q) '())))))
    (append-map (lambda (i)
                  (map (lambda (a) (string-append (number->string i)
                                                  (ai-attachment-separator) a))
                       (ai-binary-attachments
                        (ai-question-files (list-ref qs i)))))
                (.. 0 (length qs)))))

;; the files which a question would send: those of the questions of its
;; context, and its own
(define (ai-sent-files name chat)
  (let* ((field (ai-pending-field name chat))
         (l (or (ai-context-fields name chat field) '()))
         (q (ai-asked-question name chat)))
    (append (append-map (lambda (x) (ai-question-files (tree-ref (car x) 1))) l)
            (if q (ai-question-files q) '()))))

(define (ai-file-list l)
  (string-recompose
   (map (lambda (a) (string-append (car a) " (" (cadr a) ")")) l) ", "))

;; why the files of the question cannot be sent, or #f (ai-request): files
;; which came with the document and were not allowed yet (a dialog asks),
;; else what keeps the files of the request (those of the question and of
;; its context) from being sent
(tm-define (ai-request-attachment-problem name chat)
  (let* ((new (ai-files-not-allowed (ai-sent-files name chat))))
    (cond ((nnull? new)
           (delayed
             (:idle 10)
             (user-confirm
              (string-append "Send these files, which came with the document, "
                             "to " (session-name name) "? "
                             (utf8->cork (ai-file-list new)))
              #f
              (lambda (yes?)
                (when yes?
                  (ai-allow-files new)
                  (set-message "The files are allowed: ask the question again"
                               (session-name name))))))
           (string-append
            "The question would send files which came with the document, "
            "not attached here: " (ai-file-list new)
            ". Allow them in the dialog, then ask again."))
          (else
           ;; (the files of the questions of the context are sent again:
           ;; checked as those of the question)
           (let* ((model (if (!= ai-model-of-request "") ai-model-of-request
                             (get-preference (string-append name " model"))))
                  (p (ai-attachments-problem name (ai-sent-files name chat)
                                             (if (string? model) model ""))))
             (and p (string-append (upcase-first p) ".")))))))

;; the first line of a session: the engine and its model
(define (ai-banner lan)
  (when (and (or (assoc lan ai-keyed-engines) (== lan "albert"))
             (not (ai-has-key? lan)))
    (ai-ask-key lan))
  (with m (ai-session-model lan)
    `(document
       (concat (strong ,(session-name lan))
               ,(if (== m "") "" `(concat ", model " (verbatim ,m)))))))

(for-each (lambda (name) (set-request-banner! name ai-banner)) (ai-models))

(define (ai-update-models-message name)
  (with r (ai-update-models name)
    (set-message (if (number? r)
                     (string-append (number->string r) " models")
                     (string-append "No models: " r))
                 (string-append "Models of " (session-name name)))
    (refresh-now "ai-model-list")))

(define (ai-key-env* name)
  (if (== name "albert") "ALBERT_API_KEY" (ai-key-env name)))

(define (ai-has-key? name)
  (!= (ai-api-key name (ai-key-env* name)) ""))

;; An engine without a key is there all the same (in the submenu AI of
;; Insert > Session): a session of it asks for the key when it starts, and
;; when a question is asked without one (ai-key-missing in ai-batch.scm):
;; the wallet is opened if it is closed (it may hold the key), else the
;; preferences of the engine, where the key is given.
(define (ai-available? name) #t)

(define ai-asking-key? #f)

(define (ai-ask-key name)
  (when (not ai-asking-key?)
    (set! ai-asking-key? #t)
    (delayed
      (:idle 10)
      (set! ai-asking-key? #f)
      (if (ai-wallet-closed?)
          (wallet-dialogue-turn-on
           (lambda (r)
             (when (not (ai-has-key? name))
               (open-plugin-preferences name))))
          (open-plugin-preferences name)))))

;; the message of a question asked without a key (and the key asked for),
;; #f when there is one
(tm-define (ai-key-missing name)
  (and (or (assoc name ai-keyed-engines) (== name "albert"))
       (not (ai-has-key? name))
       (begin
         (ai-ask-key name)
         (string-append
          "No API key for " (session-name name) ": "
          (if (ai-wallet-closed?)
              "open the wallet, which may hold it"
              "give it in the preferences of the session")
          ", then ask again."))))

;; the reasoning asked of the models of an engine (ai.cpp, ai_reasoning_effort)
(define ai-reasoning-engines '("chatgpt" "claude" "gemini" "openrouter" "ollama"))
(define ai-reasoning-levels '("default" "low" "medium" "high"))

(define (ai-reasoning-pref name) (string-append name " reasoning"))

(tm-define (ai-reasoning name)
  (with e (get-preference (ai-reasoning-pref name))
    (if (in? e ai-reasoning-levels) e "default")))

(tm-define (albert-variants)
  (list "openweight-large" "openweight-medium" "openweight-small" ""))

(tm-widget (plugin-preferences-widget name)
  (:require (in? name (ai-models)))
  (assuming (assoc name ai-keyed-engines)
    (with model (string-append name " model")
      (aligned
        (item (text "API key")
          (dynamic (ai-api-key-input name "16em")))
        (item (text "Model")
          (refreshable "ai-model-list"
            (enum (set-preference model answer)
                  (ai-model-variants name)
                  (get-preference model) "16em")))
        (item (text "")
          (explicit-buttons
            ("Update the list of models"
             (ai-update-models-message name))))
        (item (text "Context")
          (enum (set-preference (string-append name " context size") answer)
                '("10" "5" "20" "50" "0" "")
                (number->string (ai-context-size name)) "5em"))
        (assuming (in? name ai-reasoning-engines)
          (item (text "Reasoning")
            (enum (set-preference (ai-reasoning-pref name) answer)
                  ai-reasoning-levels (ai-reasoning name) "8em")))
        (item (text "Instructions")
          (explicit-buttons
            ("Edit" (ai-edit-instructions name)) // //
            ("Default" (ai-reset-instructions name))))))
    === === ===)
  (assuming (== name "ollama")
    (aligned
      (item (text "Ollama server")
        (enum (set-preference "ollama server" answer) '("localhost" "")
              (get-preference "ollama server") "16em"))
      (item (text "Ollama port")
        (enum (set-preference "ollama port" answer) '("11434" "")
              (get-preference "ollama port") "16em"))
      (item (text "Ollama model")
        (refreshable "ai-model-list"
          (enum (set-preference "ollama model" answer)
                (append (ollama-models) (list ""))
                (get-preference "ollama model") "16em")))
      (item (text "")
        (explicit-buttons
          ("Update the list of models"
           (ai-update-models-message "ollama"))))
      (item (text "Context")
        (enum (set-preference "ollama context size" answer)
              '("10" "5" "20" "50" "0" "")
              (number->string (ai-context-size "ollama")) "5em"))
      (item (text "Reasoning")
        (enum (set-preference (ai-reasoning-pref "ollama") answer)
              ai-reasoning-levels (ai-reasoning "ollama") "8em"))
      (item (text "Instructions")
        (explicit-buttons
          ("Edit" (ai-edit-instructions "ollama")) // //
          ("Default" (ai-reset-instructions "ollama")))))
    === === ===)
  (assuming (== name "albert")
    (with model (string-append name " model")
      (aligned
        (assuming (albert-env-key?)
          (item (text "API key")
            (text "from ALBERT_API_KEY")))
        (assuming (not (albert-env-key?))
          (item (text "API key")
            (dynamic (ai-api-key-input "albert" "11em"))))
        (item (text model)
          (enum (set-preference model answer)
		(albert-variants)
                (get-preference model) "11em"))
        (assuming (nnull? (ai-agents-correctors))
	  (item (text "Corrector agent")
	    (enum (set-preference "albert ai-agents corrector" answer)
		  (cons "default" (ai-agents-correctors))
		  (get-preference "albert ai-agents corrector") "11em")))
        (assuming (nnull? (ai-agents-interlocutors))
	  (item (text "Interlocutor agent")
	    (enum (set-preference "albert ai-agents interlocutor" answer)
		  (cons "default" (ai-agents-interlocutors))
		  (get-preference "albert ai-agents interlocutor") "11em")))
	(assuming (nnull? (ai-agents-translators))
	  (item (text "Translator agent")
	    (enum (set-preference "albert ai-agents translator" answer)
		  (cons "default" (ai-agents-translators))
		  (get-preference "albert ai-agents translator") "11em")))
        (item (text "Context")
          (enum (set-preference "albert context size" answer)
                '("10" "5" "20" "50" "0" "")
                (number->string (ai-context-size "albert")) "6em"))
	(item (text "Chat history size")
	  (enum (set-preference "albert chat history size" answer)
		'("10" "5" "4" "3" "2" "1" "0" "")
		(get-preference "albert chat history size") "6em"))
        (item (text "Instructions")
          (explicit-buttons
            ("Edit" (ai-edit-instructions "albert")) // //
            ("Default" (ai-reset-instructions "albert"))))))
    === === ===)
  (with textual-input (string-append name "-text-input")
    (aligned
      (meti (hlist // (text "Textual input"))
	(toggle (set-boolean-preference textual-input answer)
		(get-boolean-preference textual-input)))
      (meti (hlist // (text "Show the answer as it came"))
	(toggle (set-boolean-preference "ai raw answer" answer)
		(get-boolean-preference "ai raw answer")))
      (meti (hlist // (text "Show the reasoning"))
	(toggle (set-boolean-preference "ai show reasoning" answer)
		(get-boolean-preference "ai show reasoning")))
      (meti (hlist // (text "Show the tokens and the cost"))
	(toggle (set-boolean-preference "ai show usage" answer)
		(get-boolean-preference "ai show usage")))))
  ;; (the code of a picture comes from the model: ai-tikz-policy)
  (assuming (not (defined? 'web-javascript))
    ===
    (aligned
      (item (text "Compile the TikZ pictures")
        (enum (set-preference "ai tikz compile" answer)
              '("ask" "always" "never")
              (get-preference "ai tikz compile") "8em")))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ChatGPT
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; All the engines are asked by HTTP requests (ai.cpp), with a key of the
;; wallet, of the preferences or of the environment (ai-api-key)

(tm-define (has-chatgpt?)
  (ai-available? "chatgpt"))

(plugin-configure chatgpt
  ;; before :require, so that its key can be given in its preferences
  (:preferences #t)
  (:session "ChatGPT")
  (:require (has-chatgpt?))
  (:request ,ai-request ,ai-result)
  (:serializer ,ai-serialize))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Gemini
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; OpenRouter
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(tm-define (has-openrouter?)
  (ai-available? "openrouter"))

(plugin-configure openrouter
  ;; before :require, so that its key can be given in its preferences
  (:preferences #t)
  (:session "OpenRouter")
  (:require (has-openrouter?))
  (:request ,ai-request ,ai-result)
  (:serializer ,ai-serialize))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Claude
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(tm-define (has-claude?)
  (ai-available? "claude"))

(plugin-configure claude
  ;; before :require, so that its key can be given in its preferences
  (:preferences #t)
  (:session "Claude")
  (:require (has-claude?))
  (:request ,ai-request ,ai-result)
  (:serializer ,ai-serialize))

(tm-define (has-gemini?)
  (ai-available? "gemini"))

(plugin-configure gemini
  ;; before :require, so that its key can be given in its preferences
  (:preferences #t)
  (:session "Gemini")
  (:require (has-gemini?))
  (:request ,ai-request ,ai-result)
  (:serializer ,ai-serialize))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Ollama
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; in a web browser Ollama is asked where the preferences say (localhost by
;; default), if it lets the page do it (OLLAMA_ORIGINS)
(tm-define (has-ollama?)
  (or (defined? 'web-javascript)
      (url-exists-in-path? "ollama")))

(plugin-configure ollama
  (:require (has-ollama?))
  (:request ,ai-request ,ai-result)
  (:preferences #t)
  (:session "Ollama")
  (:serializer ,ai-serialize))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Mistral
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(tm-define (has-open-mistral-7b?)
  (ai-available? "open-mistral-7b"))

(plugin-configure open-mistral-7b
  ;; before :require, so that its key can be given in its preferences
  (:preferences #t)
  (:session "Mistral")
  (:require (has-open-mistral-7b?))
  (:request ,ai-request ,ai-result)
  (:serializer ,ai-serialize))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The model, in the focus bar of a session: a menu which shows it and
;; changes it (the preference of the engine, which the next questions ask)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (ai-focus-models lan)
  (let* ((l (list-filter (cond ((== lan "ollama") (ollama-models))
                               ((== lan "albert") (albert-variants))
                               (else (ai-model-variants lan)))
                         (lambda (m) (and (string? m) (!= m "")))))
         (m (ai-session-model lan)))
    ;; with the current one, which may not be in the list
    (if (or (== m "") (in? m l)) l (cons m l))))

;; the model in the first line of a session (ai-banner), while it has no
;; answer yet: after one, it stays the model with which it began (each
;; answer says the model which gave it, in the fold of the answer as it
;; came)
(define (ai-update-banner s m)
  (let* ((body (tree-ref s 2))
         (n (if (tree-is? body 'document) (tree-arity body) 0)))
    (when (and (> n 0) (tree-is? (tree-ref body 0) 'output)
               (list-and (map (lambda (i)
                                (not (tree-in? (tree-ref body i) ai-io-tags)))
                              (.. 1 n))))
      (with v (tree-search (tree-ref body 0) (lambda (t) (tree-is? t 'verbatim)))
        (when (and (pair? v) (tree-atomic? (tree-ref (car v) 0)))
          (tree-assign (tree-ref (car v) 0) m))))))

(tm-define (ai-set-session-model lan m)
  ;; the session at the cursor, else the default model of the engine
  (with s (ai-cursor-session lan)
    (if (not s)
        (set-preference (string-append lan " model") m)
        (begin
          (when (tree-is? s 'session) (ai-update-banner s m))
          (ai-set-session-var s "ai-model" m))))
  (set-message (string-append "The next questions ask " m)
               (string-append "Model of " (session-name lan)))
  (refresh-now "ai-model-list"))

;; provider/model: the provider of a model of OpenRouter
(define (ai-model-provider m)
  (with i (string-index m #\/)
    (if i (substring m 0 i) "")))

;; the model chosen, and with start? a new session of it, which asks it
(define (ai-choose-model lan m start?)
  (when start? (make-session lan "default"))
  (ai-set-session-model lan m))

(tm-menu (focus-ai-model-items lan l start?)
  (for (m l)
    ((check (eval m) "v" (== (ai-session-model lan) m))
     (ai-choose-model lan m start?))))

;; A long list in alphabetical ranges, n at most, as (label item ...):
;; cut between the first letters of the names ("A - C", "D - G"...) when
;; this gives ranges which are not too long, else in ranges of equal sizes,
;; named by their first and last names ("gpt-3.5-turbo - gpt-4o"). The
;; signs before a name are not counted (~anthropic, an alias of OpenRouter).
(define (ai-sort-key s)
  (let loop ((i 0))
    (cond ((>= i (string-length s)) "")
          ((or (char-alphabetic? (string-ref s i)) (char-numeric? (string-ref s i)))
           (locase-all (substring s i (string-length s))))
          (else (loop (+ i 1))))))

(define (ai-first-letter s)
  (with k (ai-sort-key s)
    (if (== k "") "" (upcase-all (substring k 0 1)))))

(define (ai-runs l key)
  ;; the consecutive items of l with the same key, as lists
  (if (null? l) '()
      (let loop ((l (cdr l)) (cur (list (car l))) (acc '()))
        (cond ((null? l) (reverse (cons (reverse cur) acc)))
              ((== (key (car l)) (key (car cur)))
               (loop (cdr l) (cons (car l) cur) acc))
              (else (loop (cdr l) (list (car l)) (cons (reverse cur) acc)))))))

(define (ai-pack groups n)
  ;; the groups in n chunks at most, of about the same number of items
  (let* ((total (apply + (map length groups)))
         (target (max 1 (quotient (+ total n -1) n))))
    (let loop ((gs groups) (cur '()) (size 0) (acc '()))
      (cond ((null? gs)
             (reverse (if (null? cur) acc (cons (apply append (reverse cur)) acc))))
            ((>= (+ size (length (car gs))) target)
             (loop (cdr gs) '() 0
                   (cons (apply append (reverse (cons (car gs) cur))) acc)))
            (else (loop (cdr gs) (cons (car gs) cur)
                        (+ size (length (car gs))) acc))))))

(define (ai-range-label a b)
  (if (== a b) a (string-append a " - " b)))

;; a name as the end of a range: without its variant (":free"), short
(define (ai-label-name s)
  (let* ((i (string-index s #\:))
         (s (if i (substring s 0 i) s)))
    (if (<= (string-length s) 22) s
        (string-append (substring s 0 20) "..."))))

(define (ai-name-labels chunks name)
  (map (lambda (c) (ai-range-label (ai-label-name (name (car c)))
                                   (ai-label-name (name (cAr c)))))
       chunks))

(define (ai-ranges l name n)
  (let* ((l (sort l (lambda (a b) (string<=? (ai-sort-key (name a))
                                             (ai-sort-key (name b))))))
         (letter (lambda (x) (ai-first-letter (name x))))
         (packs (ai-pack (ai-runs l letter) n))
         (limit (max 30 (quotient (* 3 (length l)) (* 2 n)))))
    (if (and (> (length packs) 1)
             (list-and (map (lambda (c) (<= (length c) limit)) packs)))
        (map (lambda (c) (cons (ai-range-label (letter (car c)) (letter (cAr c))) c))
             packs)
        (with chunks (ai-pack (map list l) n)
          (map cons (ai-name-labels chunks name) chunks)))))

(define (ai-model-short m)
  ;; the name of a model without its provider
  (with i (string-index m #\/)
    (if i (substring m (+ i 1) (string-length m)) m)))

;; models, in ranges when they are many
(tm-menu (ai-model-items-ranged lan l start?)
  (if (<= (length l) 25)
      (dynamic (focus-ai-model-items lan l start?)))
  (if (> (length l) 25)
      (for (r (ai-ranges l ai-model-short 5))
        (-> (eval (car r))
            (dynamic (focus-ai-model-items lan (cdr r) start?))))))

(define (ai-provider-models l p)
  (list-filter l (lambda (m) (== (ai-model-provider m) p))))

(tm-menu (ai-provider-items lan l provs start?)
  (for (p provs)
    (-> (eval (if (== p "") "Others" p))
        (dynamic (ai-model-items-ranged lan (ai-provider-models l p) start?)))))

(tm-menu (ai-model-choices lan start?)
  (with l (ai-focus-models lan)
    (if (<= (length l) 30)
        (dynamic (focus-ai-model-items lan l start?)))
    (if (> (length l) 30)
        ;; many models (OpenRouter): by provider, the providers in
        ;; alphabetical ranges (a few entries at the top)
        (with provs (list-remove-duplicates (map ai-model-provider l))
          (if (<= (length provs) 1)
              (dynamic (ai-model-items-ranged lan l start?)))
          (if (and (> (length provs) 1) (<= (length provs) 8))
              (dynamic (ai-provider-items lan l provs start?)))
          (if (> (length provs) 8)
              (for (r (ai-ranges provs (lambda (p) p) 5))
                (-> (eval (car r))
                    (dynamic (ai-provider-items lan l (cdr r) start?))))))))
  ---
  ("Other model"
   (interactive (lambda (m) (when (!= m "") (ai-choose-model lan m start?)))
     (list "Model" "string" (ai-session-model lan)))))

(tm-menu (focus-ai-model-menu lan)
  (dynamic (ai-model-choices lan #f))
  (if (and (!= lan "albert") (ai-models-request lan))
      ("Update the list of models" (ai-update-models-message lan)))
  ---
  ((check "Send the document as context" "v" (ai-session-document? lan))
   (ai-toggle-session-document lan))
  (let* ((u (ai-session-usage-text lan))
         (d (ai-document-usage-text)))
    (if (or u d) ---)
    (if u ((eval u) (noop)))
    (if (and d (or (not u) (!= (ai-usage-numbers d) (ai-usage-numbers u))))
        ((eval d) (noop))))
  ("Preferences" (open-plugin-preferences lan)))

;; the reasoning asked of the models of the engine (a preference of the
;; engine, ai_reasoning_effort in ai.cpp)
(define (ai-reasoning-label lan)
  (with e (ai-reasoning lan)
    (if (== e "default") "Reasoning"
        (string-append "Reasoning: " e))))

(tm-menu (focus-ai-reasoning-menu lan)
  (for (e ai-reasoning-levels)
    ((check (eval (upcase-first e)) "v" (== (ai-reasoning lan) e))
     (set-preference (ai-reasoning-pref lan) e))))

(tm-menu (focus-ai-icons lan)
  (mini #t
    (if (== lan "albert")
      //
      (=> (eval (get-preference "albert ai-agents interlocutor"))
          (dynamic (focus-ai-agents-interlocutor lan))))
    //
    (=> (balloon (eval (ai-session-model lan)) "Model of the session")
        (dynamic (focus-ai-model-menu lan)))
    (if (in? lan ai-reasoning-engines)
        //
        (=> (balloon (eval (ai-reasoning-label lan))
                     "How much the model reasons before it answers")
            (dynamic (focus-ai-reasoning-menu lan))))
    //
    ((balloon "Attach" "Attach a file to the question: a text, an image or a PDF file")
     (ai-attach-file))
    (if (ai-answer-field lan)
        //
        ((balloon "Insert answer" "Insert the answer after the session")
         (ai-insert-answer lan)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The tokens of a session, its answers in the document
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; the tokens of the answers and their cost ("in out cached reasoning
;; cost", then "estimated" for a cost from the prices of the model): the
;; lines of the answers of the sessions (ai_usage_line in ai.cpp), and the
;; variable ai-usage around a fold (its answer alone)
(define (ai-usage-data x)
  (cond ((not (pair? x)) '())
        ((and (== (car x) 'with) (odd? (length (cdr x))))
         (let loop ((l (cdr x)) (acc '()))
           (if (or (null? l) (null? (cdr l)))
               (append (reverse acc) (if (null? l) '() (ai-usage-data (car l))))
               (loop (cddr l)
                     (if (and (== (car l) "ai-usage") (string? (cadr l)))
                         (with w (string-tokenize-by-char (cadr l) #\space)
                           (cons (append (map string->number
                                              (list-head w (min 5 (length w))))
                                         (if (in? "estimated" w) '(#t) '()))
                                 acc))
                         acc)))))
        (else (append-map ai-usage-data (cdr x)))))

(define (ai-usage-text what x)
  (let* ((l (ai-usage-data x))
         (l (list-filter l (lambda (u) (and (>= (length u) 5)
                                            (list-and (map number? (list-head u 5))))))))
    (and (nnull? l)
         (let* ((in (apply + (map car l)))
                (out (apply + (map cadr l)))
                (costs (list-filter (map (cut list-ref <> 4) l)
                                    (lambda (c) (>= c 0))))
                (cost (apply + costs))
                (estimated? (list-or (map (lambda (u) (> (length u) 5)) l))))
           (string-append what ": " (number->string in) " tokens in, "
                          (number->string out) " out"
                          (if (null? costs) ""
                              (string-append (if estimated? ", about $" ", $")
                                             (ai-cost-string cost))))))))

;; those of the session or the fold at the cursor (with its with), and those
;; of the answers of the document
(define (ai-session-usage-text lan)
  (with s (ai-cursor-session lan)
    (and s (ai-usage-text (if (tree-is? s 'session) "This session" "This answer")
                          (tree->stree (or (ai-session-with s) s))))))

(define (ai-usage-numbers s)
  (with i (string-search-forwards ": " 0 s)
    (if (>= i 0) (substring s i (string-length s)) s)))

(define (ai-document-usage-text)
  (ai-usage-text "The answers of this document" (tree->stree (buffer-tree))))

(define (ai-cost-string c)
  (let* ((n (inexact->exact (round (* c 10000))))
         (d (number->string (remainder n 10000))))
    (string-append (number->string (quotient n 10000)) "."
                   (make-string (- 4 (string-length d)) #\0) d)))

;; the field of the answer which goes to the document: the one at the
;; cursor, else the last one of the session which has an answer
(define (ai-field-answered? f)
  (and (tree-in? f ai-io-tags) (>= (tree-arity f) 3)
       (with o (tree->stree (tree-ref f 2))
         (and (not (in? o '("" (document) (document ""))))
              (not (ai-error-answer? o))))))

(define (ai-error-answer? o)
  (with x (if (and (tm-func? o 'document) (nnull? (cdr o))) (cadr o) o)
    (and (string? x) (string-starts? x "Error:"))))

(define (ai-answer-field lan)
  (let* ((s (ai-cursor-session lan))
         (f (tree-innermost ai-io-tags)))
    (cond ((not s) #f)
          ((and f (ai-field-answered? f)) f)
          (else
           (with body (tree-ref s 2)
             (with l (list-filter (if (tree-compound? body)
                                      (tree-children body) '())
                                  ai-field-answered?)
               (and (nnull? l) (cAr l))))))))

;; the answer, without its reasoning, its tokens, the answer as it came,
;; as paragraphs after the session
(tm-define (ai-insert-answer lan)
  (let* ((s (ai-cursor-session lan))
         (f (ai-answer-field lan)))
    (when (and s f)
      (let* ((x (ai-unwrap (ai-answer-only (tree->stree (tree-ref f 2)))))
             (x (if (tm-func? x 'document) x `(document ,x)))
             (w (or (ai-session-with s) s)))
        (go-to (append (tree->path w) '(1)))
        (insert-return)
        (insert (stree->tree x))))))

;; (in the focus bar of the sessions of the engines: tools/ai/ai-sessions.scm)

;; Ask about the selection: a session of the engine after the paragraph of
;; the selection, whose input holds the selection, for the question which is
;; typed after it
(tm-define (ai-ask-about-selection lan)
  (when (selection-active-any?)
    (with t (tree-copy (selection-tree))
      (selection-cancel)
      (go-end-paragraph)
      (insert-return)
      (make-session lan "default")
      (insert t)
      (insert-return))))

;; Ask about the document: a session at the cursor which sends the document
(tm-define (ai-ask-about-document lan)
  (make-session lan "default")
  (with s (ai-cursor-session lan)
    (when s (ai-set-session-var s "ai-document" "true"))))

;; the answer in a fold: the answer alone, its tokens on the status bar and
;; around the fold (ai-usage); the fold of the answer is the one of the
;; pending request (ai-fold-result-pop, tools/ai/ai-folds.scm)

(define (ai-usage-fields x)
  ;; the data of the line of the tokens (ai_usage_line in ai.cpp)
  (cond ((not (pair? x)) '())
        ((and (tm-func? x 'with 3) (== (cadr x) "ai-usage") (string? (caddr x)))
         (list (caddr x)))
        (else (append-map ai-usage-fields (cdr x)))))

(tm-define (ai-result-filter name chat t)
  (if (ai-pending-field name chat) t
      (let* ((x (tm->stree t))
             (u (ai-usage-strings x))
             (data (ai-usage-fields x))
             ;; (the plug-in may give an empty result first)
             (f (and (not (in? x '("" (document) (document ""))))
                     (defined? 'ai-fold-result-pop)
                     (ai-fold-result-pop name chat))))
        (when (nnull? u)
          (set-message (car u) (session-name name)))
        (when (and f (nnull? data))
          (ai-set-session-var f "ai-usage" (car data)))
        (if (pair? x)
            (stree->tree (ai-unwrap (ai-answer-only x)))
            t))))

(define (ai-usage-strings x)
  ;; the text of the line of the tokens (ai_usage_line in ai.cpp)
  (cond ((not (pair? x)) '())
        ((and (tm-func? x 'with 3) (== (cadr x) "ai-usage"))
         (with in (cadddr x)
           (if (and (pair? in) (string? (cAr in))) (list (cAr in)) '())))
        (else (append-map ai-usage-strings (cdr x)))))

;; the focus bar of a fold: its model, the reasoning, and Ask again
(tm-menu (ai-fold-icons lan t)
  (mini #t
    //
    (=> (balloon (eval (ai-session-model lan)) "Model of the fold")
        (dynamic (focus-ai-model-menu lan)))
    //
    ((balloon "Attach" "Attach a file to the question: a text, an image or a PDF file")
     (ai-attach-file))
    (if (in? lan ai-reasoning-engines)
        //
        (=> (balloon (eval (ai-reasoning-label lan))
                     "How much the model reasons before it answers")
            (dynamic (focus-ai-reasoning-menu lan))))
    //
    (if (ai-fold-stale? t)
        (inert ("Question changed" (noop))))
    ((balloon "Ask again" "Ask the question of the fold again")
     (ai-fold-ask-again t))))

;; the focus bars of the sessions and the folds, and what the folds do:
;; modules loaded once (this file is loaded again when a key is given)
(use-modules (tools ai ai-sessions) (tools ai ai-folds))

;; the chatbots in a submenu AI of Insert > Session, each starting a session
;; of its default model (the model is then chosen in the focus bar)
(for-each (lambda (name) (set-session-group! name "AI"))
          (ai-models))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Albert
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(tm-menu (focus-ai-agents-interlocutor ai)
  (with pref (string-append ai " ai-agents interlocutor")
    (for (s (cons "default" (ai-agents-interlocutors)))
      ((check (eval s) "v" (== (get-preference pref) s))
       (set-preference pref s)))))


(tm-define (has-albert?)
  (ai-available? "albert"))

(plugin-configure albert
  ;; before :require, so that its key can be given in its preferences
  (:preferences #t)
  (:session "Albert")
  (:require (has-albert?))
  (:request ,ai-request ,ai-result)
  (:serializer ,ai-serialize))
