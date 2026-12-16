
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; MODULE      : tm-server.scm
;; DESCRIPTION : server wide properties and resource management
;; COPYRIGHT   : (C) 2001  Joris van der Hoeven
;;
;; This software falls under the GNU general public license version 3 or later.
;; It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
;; in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(texmacs-module (texmacs texmacs tm-server)
  (:use (generic document-edit)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Preferences
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (get-default-interactive-questions)
  (if (or (like-gnome?) (like-macos?) (like-windows?)) "popup" "footer"))

(define (get-default-buffer-management)
  ;; in Tau the documents are the tabs of a pane of the page, and a window
  ;; is one more pane: a new document does not ask for one
  "shared")

(define (notify-buffer-management var val)
  (when (== val (get-default-buffer-management))
    (reset-preference "buffer management")))

(define (get-default-show-table-cells)
  ;; (the lines between the cells of the table at the cursor: the Vue and
  ;; Cocoa ports, the browser included, show them as Qt does)
  (if (or (qt-gui?) (vue-gui?) (ns-gui?)) "on" "off"))

(define (get-default-gui-density)
  (if (os-android?) "large" "normal"))

(define (get-default-responsive-tab-mode)
  (if (os-android?) "mobile" "side"))

(define (notify-look-and-feel var val)
  (set-message "Restart in order to let the new look and feel take effect"
               "configure look and feel"))

(define (notify-gui-theme var val)
  ;; the Cocoa interface follows the theme at once (ns_follow_theme)
  (when (not (ns-gui?))
    (set-message "Restart in order to let the new theme take effect"
                 "graphical interface theme")))

(define (notify-icon-set var val)
  ;; the Vue and Cocoa interfaces follow the icon set at once
  ;; (vue_follow_icon_set, ns_follow_icon_set), and so does the page of Tau
  ;; (tau-follow-icon-set); the others at their next start
  (cond ((== (gui-version) "tau") (tau-follow-icon-set))
        ((not (or (vue-gui?) (ns-gui?))) (notify-restart var val))))

(define (notify-dark-paper var val)
  (when (defined? 'tau-dark-paper-follow) (tau-dark-paper-follow)))

(define (notify-gui-scaling var val)
  ;; the Vue interface follows the scaling at once
  ;; (vue_follow_interface_scale); Qt reads it at its start
  (when (not (vue-gui?)) (notify-restart var val)))

(define (notify-window-tabs var val)
  ;; the tabs of the windows of the browser (misc/wasm/frame.js): in a
  ;; column at the left of the page, or above it
  (when (defined? 'web-javascript)
    (web-javascript (string-append "tmFrame.setTabsPosition ('"
                                   (if (== val "top") "top" "left") "')"))))

(define (notify-language var val)
  (set-output-language val)
  (if (and (current-view) (== (buffer-tree) (stree->tree '(document ""))))
      (set-document-language val))
  (cond ((or (== val "bulgarian") (== val "russian") (== val "ukrainian"))
         (notify-preference "cyrillic input method"))))

(define (notify-scripting-language var val)
  (if (current-view)
      (if (== val "none")
          (init-default "prog-scripts")
          (init-env "prog-scripts" val))))

(define (notify-security var val)
  (cond ((== val "accept no scripts") (set-script-status 0))
        ((== val "prompt on scripts") (set-script-status 1))
        ((== val "accept all scripts") (set-script-status 2))))

(define (notify-latex-command var val)
  (set-latex-command val))

(define (notify-bibtex-command var val)
  (set-bibtex-command val))

(define (notify-tool var val)
  ;; FIXME: the menus sometimes don't get updated,
  ;; but the fix below does not work
  (if (current-view) (notify-change 1)))

(define (notify-new-fonts var val)
  (set-new-fonts (== val "on")))

(define (notify-hand-tuned-math-fonts var val)
  (set-hand-tuned-math-fonts (== val "on")))

(define (notify-fast-environments var val)
  (set-fast-environments (== val "on")))

(define (notify-continuous-spell-checking var val)
  (if (current-view) (notify-change 2048)))

(define (notify-new-page-breaking var val)
  (noop))

(define (get-default-native-menubar)
  (if (qt4-gui?) "on" "off"))

(define (get-default-unified-toolbar)
  (if (qt4-gui?) "on" "off"))

(define (notify-restart var val)
  (set-message "Restart in order to let the new setting take effect"
               "configure graphical interface"))

;; the font of source files (programs open as code, not documents with
;; code in them): the master of a monospaced text font (font-short-menu),
;; or roman, the typewriter font of TeXmacs; new_buffer.cpp sets it in
;; the initial environment of a source file which is opened, and a change
;; reaches the open ones (which stay unmodified: their text is the same)
(define (notify-code-font var val)
  (with font (if (in? val '("" "default")) "Inconsolatazi4" val)
    (for (u (buffer-list))
      (with-buffer u
        (when (and (== (get-style-list) '("code"))
                   (!= (get-init "prog-font") font))
          (with modified? (buffer-modified? u)
            (init-env "prog-font" font)
            (when (not modified?) (buffer-pretend-saved u))))))))

(define (notify-code-tab-width var val)
  ;; (the open source files take the new width, as the font)
  (with w (if (string->number val) val "8")
    (for (u (buffer-list))
      (with-buffer u
        (when (and (== (get-style-list) '("code"))
                   (!= (get-init "prog-tab-width") w))
          (with modified? (buffer-modified? u)
            (init-env "prog-tab-width" w)
            (when (not modified?) (buffer-pretend-saved u))))))))

(define-preferences
  ("profile" "beginner" (lambda args (noop)))
  ("editor:code font" "Inconsolatazi4" notify-code-font)
  ;; the columns between the tab stops of source files (prog-tab-width,
  ;; also those which are open), and the indentation of the new lines of the
  ;; files which have none yet (a file indented by tabs or by spaces keeps
  ;; its own, source-indent: prog-edit.scm)
  ("editor:code tab width" "8" notify-code-tab-width)
  ("editor:code indent" "spaces" noop)
  ;; the source files and the texts typeset as lines of code (code-lines:
  ;; verbatim.cpp, when they are opened)
  ("code lines" "on" noop)
  ("look and feel" "default" notify-look-and-feel)
  ("case sensitive shortcuts" "default" noop)
  ("detailed menus" "detailed" noop)
  ("buffer management" (get-default-buffer-management) notify-buffer-management)
  ("new toolbar" "on" notify-restart)
  ("disable texmacs window positioning" "off" noop)
  ("use experimental keyboard patches" "off" noop)
  ("complex actions" "popups" noop)
  ("interactive questions" (get-default-interactive-questions) noop)
  ("language" (get-locale-language) notify-language)
  ("gui theme" "default" notify-gui-theme)
  ("icon set" "neo-classical" notify-icon-set)
  ;; (Tau: the paper of the documents dark on the screen in the dark)
  ("dark paper" "on" notify-dark-paper)
  ;; the Vue interface reads it at each layout; at the left by default in
  ;; a web browser, above the document on the desktop
  ("icon bars" (if (in-desktop?) "top" "left") noop)
  ("window tabs" "left" notify-window-tabs)
  ("gui density" (get-default-gui-density) noop)
  ("gui scaling" "default" notify-gui-scaling)
  ;; the glyphs drawn by the GPU renderer of the Vue interface, which
  ;; follows them at once (vue_gpu_follow_glyph_settings)
  ("gpu glyphs" "freetype" noop)
  ;; (0 in Tau, whose core draws its glyphs made bolder much slower: see
  ;; mupdf_renderer.cpp, GLYPH_BOLD_DEFAULT)
  ("gpu glyph boldness" (if (== (gui-version) "tau") "0" "0.22") noop)
  ("gpu glyph hinting" "light" noop)
  ;; the emoji: the shipped Twemoji, or those of the system (smart_font.cpp)
  ("emoji font" "default" noop)
  ("gui:responsive tab mode" (get-default-responsive-tab-mode) noop)
  ("interactive footer" "off" noop)
  ("typographic palette set" "Classical" noop)
  ("page medium" "paper" (lambda args (noop)))
  ("fast environments" "on" notify-fast-environments)
  ("continuous spell checking" "off" notify-continuous-spell-checking)
  ("grammar checking" "off" (lambda args (noop)))
  ("show full context" "on" (lambda args (noop)))
  ("show table cells" (get-default-show-table-cells) (lambda args (noop)))
  ("show focus" "on" (lambda args (noop)))
  ("show only semantic focus" "on" (lambda args (noop)))
  ("semantic editing" "off" (lambda args (noop)))
  ("semantic selections" "on" (lambda args (noop)))
  ("semantic correctness" "off" (lambda args (noop)))
  ("remove superfluous invisible" "off" (lambda args (noop)))
  ("insert missing invisible" "off" (lambda args (noop)))
  ("zealous invisible correct" "off" (lambda args (noop)))
  ("homoglyph correct" "off" (lambda args (noop)))
  ("manual remove superfluous invisible" "on" (lambda args (noop)))
  ("manual insert missing invisible" "on" (lambda args (noop)))
  ("manual zealous invisible correct" "off" (lambda args (noop)))
  ("manual homoglyph correct" "on" (lambda args (noop)))
  ("security" "prompt on scripts" notify-security)
  ("latex command" "pdflatex" notify-latex-command)
  ("bibtex command" "bibtex" notify-bibtex-command)
  ("scripting language" "none" notify-scripting-language)
  ("speech" "off" noop)
  ("database tool" "off" notify-tool)
  ("debugging tool" "off" notify-tool)
  ("developer tool" "off" notify-tool)
  ("linking tool" "off" notify-tool)
  ("presentation tool" "off" notify-tool)
  ("remote tool" "off" notify-tool)
  ("source tool" "off" notify-tool)
  ("versioning tool" "auto" notify-tool)
  ("experimental alpha" "on" notify-tool)
  ("new style fonts" "on" notify-new-fonts)
  ("hand tuned math fonts" "on" notify-hand-tuned-math-fonts)
  ("bitmap effects" "on" notify-tool)
  ("new style page breaking" "on" notify-new-page-breaking)
  ("open console on errors" "on" noop)
  ;; (Tau: the warnings of a document which is being typeset, hundreds for a
  ;; manual, do not open a dialog; errors do)
  ("open console on warnings" "off" noop)
  ("gui:line-input:autocommit" "on" noop)
  ("use native menubar" (get-default-native-menubar) noop))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Startup validation
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (validate-boolean-preference pref)
  (when (nin? (get-preference pref) '("on" "off"))
    (reset-preference pref)))

(for (pref '("new toolbar" "disable texmacs window positioning"
             "use experimental keyboard patches" "fast environments"
             "show full context" "show table cells" "show focus"
             "show only semantic focus" "semantic editing" "semantic selections"
             "semantic correctness" "remove superfluous invisible"
             "insert missing invisible" "zealous invisible correct"
             "homoglyph correct" "manual remove superfluous invisible"
             "manual insert missing invisible" "manual zealous invisible correct"
             "manual homoglyph correct" "speech" "database tool" "debugging tool"
             "developer tool" "linking tool" "presentation tool" "remote tool"
             "source tool" "versioning tool" "experimental alpha" "new style fonts"
             "bitmap effects" "new style page breaking" "open console on errors"
             "open console on warnings" "gui:line-input:autocommit"
             "use native menubar"))
  (validate-boolean-preference pref))

(define (validate-enum-preference pref allowed-values)
  (when (nin? (get-preference pref) allowed-values)
    (reset-preference pref)))

(validate-enum-preference "look and feel" '("default" "emacs" "gnome" "kde" "macos" "windows"))
(validate-enum-preference "complex actions" '("menus" "popups"))
(validate-enum-preference "interactive questions" '("footer" "popup"))
(validate-enum-preference "detailed menus" '("simple" "detailed"))
(validate-enum-preference "buffer management" '("separate" "shared"))
(validate-enum-preference "security" '("accept no scripts" "prompt on scripts" "accept all scripts"))
(validate-enum-preference "autosave" '("0" "5" "30" "120" "300"))
(validate-enum-preference "document update times" '("1" "2" "3"))
(validate-enum-preference "updater:interval" '("0" "24" "168" "720"))
(validate-enum-preference "gui theme" '("default" "light" "dark" ""))
(validate-enum-preference "icon set" '("classical" "monochrome" "neo-classical" "lucide"))
(validate-enum-preference "icon bars" '("top" "left" "right"))
(validate-enum-preference "window tabs" '("top" "left"))
(validate-enum-preference "gui density" '("compact" "normal" "large"))
(validate-enum-preference "gui:responsive tab mode" '("top" "side" "mobile" "grid"))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Properties of some built-in routines
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(tm-property (system cmd)
  (:argument cmd "System command"))

(tm-property (footer-eval cmd)
  (:argument cmd "Scheme command"))

(define (symbol<=? s1 s2)
  (string<=? (symbol->string s1) (symbol->string s2)))

(define (get-function-list)
  (list-sort (map car (ahash-table->list tm-defined-table)) symbol<=?))

(define (get-interactive-function-list)
  (let* ((funs (get-function-list))
         (pred? (lambda (fun) (not (not (property fun :arguments))))))
    (list-filter funs pred?)))

(tm-define (exec-interactive-command cmd)
  (:argument  cmd "Interactive command")
  (:proposals cmd (cons "" (map symbol->string
                                (get-interactive-function-list))))
  (interactive (eval (string->symbol cmd))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Killing buffers, windows and TeXmacs
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; The buffers whose typesetting failed, and whose document was replaced by
;; an empty one (typeset-failure-recover in tm-files.scm)
(define typeset-failed-buffers (make-ahash-table))

(tm-define (typeset-failure-flag name)
  (ahash-set! typeset-failed-buffers (url->string name) #t))

(tm-define (typeset-failure-forget name)
  (ahash-remove! typeset-failed-buffers (url->string name)))

(tm-define (typeset-failed-buffer? name)
  (ahash-ref typeset-failed-buffers (url->string name)))

;; Shared files (utils relate shared-files, see tm-files.scm): set when a
;; file is first shared, so that the hooks cost nothing before
(define shared-files-in-use #f)

(tm-define (shared-files-in-use?)
  shared-files-in-use)

(tm-define (set-shared-files-in-use! flag)
  (set! shared-files-in-use flag))

;; The buffers whose file nested too deep: the reader left parts of it out
;; (an error "nesting too deep" in their place, #813), which a save loses.
;; Set or cleared at each load, revert or rescue of the buffer
;; (buffer-nesting-update), cleared when it is closed.
(define nesting-skipped-buffers (make-ahash-table))

(tm-define (buffer-nesting-skipped? name)
  (ahash-ref nesting-skipped-buffers (url->string name)))

(tm-define (buffer-nesting-update name skipped?)
  (if skipped?
      (ahash-set! nesting-skipped-buffers (url->string name) #t)
      (ahash-remove! nesting-skipped-buffers (url->string name))))

(tm-define (buffer-close name)
  (typeset-failure-forget name)
  (buffer-nesting-update name #f)
  (when (shared-files-in-use?) (shared-file-leave name))
  (buffer-kill name))

(tm-define (buffers-modified?)
  (list-or (map buffer-modified? (buffer-list))))

(tm-define (buffer-close-question buf)
  ;; the question when closing the modified buffer @buf
  "The document has not been saved. Really close it?")

(tm-define (safely-kill-buffer)
  ;; (Tau: a field of a bar or a tool is in no window, and stays)
  (cond ((buffer-in-field? (current-buffer))
         (alt-windows-delete (alt-window-search (current-buffer))))
        ((buffer-modified? (current-buffer))
         (user-confirm (buffer-close-question (current-buffer)) #f
           (lambda (answ)
             (when answ (buffer-close (current-buffer))))))
        (else (buffer-close (current-buffer)))))

(define (close-buffer-if-no-place buf confirmed?)
  ;; a buffer may be shown at several places (a file loaded or imported
  ;; twice): close it with its last place only. A modified buffer whose
  ;; closing was not confirmed (another place showed it, and switched to
  ;; another buffer in the meantime) stays open, at no place
  (when (and (null? (buffer->places buf))
             (or confirmed? (not (buffer-modified? buf))))
    (buffer-close buf)))

(define (last-place-on-modified-buffer? buf)
  ;; ask about unsaved changes only when the buffer will be closed
  (and (buffer-modified? buf)
       (<= (length (buffer->places buf)) 1)))

(define (do-kill-place confirmed?)
  (with buf (current-buffer)
    (kill-place (current-place))
    (delayed
      (:idle 100)
      (close-buffer-if-no-place buf confirmed?))))

(define (do-kill-place* u confirmed?)
 (with buf (place->buffer u)
   (kill-place u)
   (delayed
     (:idle 100)
     (close-buffer-if-no-place buf confirmed?))))

(define (place-exists? u)
  (and (list-find (place-list) (lambda (w) (== w u))) #t))

(tm-define (safely-kill-place . opt-name)
  (cond ((and (nnull? opt-name) (not (place-exists? (car opt-name))))
         ;; the place is gone already (a close request queued by the
         ;; interface which ran after the window was killed): nothing to
         ;; do, and above all no quit when one place is left (#970)
         (noop))
        ((and (buffer-in-field? (current-buffer)) (null? opt-name))
         (alt-windows-delete (alt-window-search (current-buffer))))
        ((<= (places-number) 1)
         ;; Tau: the last place stays, the page has nothing else to show
         (noop))
        ((nnull? opt-name)
         (if (last-place-on-modified-buffer? (place->buffer (car opt-name)))
             (user-confirm
                 (buffer-close-question (place->buffer (car opt-name))) #f
               (lambda (answ)
                 (when (and answ (place-exists? (car opt-name)))
                   (do-kill-place* (car opt-name) #t))))
             (do-kill-place* (car opt-name) #f)))
        ((last-place-on-modified-buffer? (current-buffer))
         (user-confirm (buffer-close-question (current-buffer)) #f
           (lambda (answ)
             (when answ (do-kill-place #t)))))
        (else (do-kill-place #f))))

(tm-define (safely-quit-TeXmacs)
  (let* ((m (filter buffer-modified? (buffer-list)))
	 (l (filter (non buffer-aux?) m)))
    (if (null? l)
        (quit-TeXmacs)
        (begin
          (when (nin? (current-buffer) l)
            ;; FIXME: focus on window with buffer, if any
            (switch-to-buffer (car l)))
          (user-confirm "There are unsaved documents. Really quit?" #f  
            (lambda (answ) (when answ (quit-TeXmacs))))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; System dependent conventions for buffer management
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(tm-define (new-document)
  (if (place-per-buffer?) (open-place) (new-buffer)))

(tm-define (new-document*)
  (if (place-per-buffer?) (new-buffer) (open-place)))

(tm-define (close-document)
  (delayed (:idle 1)
    (if (place-per-buffer?) (safely-kill-place) (safely-kill-buffer))))

(tm-define (close-document*)
  (if (place-per-buffer?) (safely-kill-buffer) (safely-kill-place)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; When to show the versioning tool
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(tm-define (versioning-tool-is? what)
  (== (get-preference "versioning tool") what))

(tm-define (set-versioning-tool what)
  (:synopsis "When to show the versioning tool")
  (:check-mark "*" versioning-tool-is?)
  (set-preference "versioning tool" what))
