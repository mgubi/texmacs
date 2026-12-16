
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; MODULE      : init-texmacs.scm
;; DESCRIPTION : This is the standard TeXmacs initialization file
;; COPYRIGHT   : (C) 1999  Joris van der Hoeven
;;
;; This software falls under the GNU general public license version 3 or later.
;; It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
;; in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Loaded by init-s7.scm or init-guile.scm, after init-kernel.scm; common
;; to both interpreters. The initialization file that TeXmacs loads first
;; is the one of the Scheme backend (scheme_init_file in C++).

;(display* "time: " (- (texmacs-time) boot-start) "\n")
;(display* "memory: " (texmacs-memory) " bytes\n")

;(display "Booting utilities\n")
(use-modules (utils library cpp-wrap))
(lazy-define (utils library cursor) notify-cursor-moved notify-undo-redo)
(lazy-define (treesit ts-highlight)
             treesit-highlighter-request treesit-schedule-updates)
(lazy-define (utils library cursor) notify-buffer-changed)
;; the features of program code (src/docs/code-features.md): the folds
(lazy-define (code code-fold) code-cursor-in-fold code-fold code-unfold
             code-fold-all code-unfold-all code-folds code-fold-lines
             code-unfold-lines code-hidden? code-can-fold? code-cursor-lines)
(lazy-define (code code-navigate) code-go-to-definition code-outline
             code-outline-entries code-go-to)
(lazy-menu (code code-navigate) code-definitions-menu)
(lazy-define (code code-diagnostics) code-next-diagnostic code-set-diagnostics
             code-clear-diagnostics code-diagnostics code-check-syntax)
(lazy-define (utils library cursor) notify-buffer-closed)
(lazy-define (utils edit variants) make-inline-tag-list make-wrapped-tag-list)
(lazy-define (utils cas cas-out) cas->stree)
(lazy-define (utils plugins plugin-cmd) pre-serialize verbatim-serialize)
(lazy-define (utils test test-convert) delayed-quit
             build-manual build-ref-suite run-test-suite)
(use-modules (utils library smart-table))
(use-modules (utils plugins plugin-convert))
(use-modules (utils misc markup-funcs))
(use-modules (utils misc artwork))
(use-modules (utils misc tooltip))
(use-modules (utils handwriting handwriting))
(lazy-tmfs-handler (utils automate auto-tmfs) automate)
(lazy-define (utils automate auto-tmfs) auto-load-help)
(lazy-define (utils misc gui-keyboard) get-keyboard)
(lazy-define (utils misc file-chooser) open-file-chooser)
(lazy-keyboard (utils automate auto-kbd) in-auto?)
(define supports-email? (url-exists-in-path? "mmail"))
(if supports-email? (use-modules (utils email email-tmfs)))
;(display* "time: " (- (texmacs-time) boot-start) "\n")
;(display* "memory: " (texmacs-memory) " bytes\n")

;(display "Booting BibTeX style modules\n")
(use-modules (bibtex bib-utils))
(lazy-define (bibtex bib-complete) current-bib-file citekey-completions)
(lazy-menu (bibtex bib-widgets) open-bibliography-inserter)
(lazy-define (csl csl-bib) csl-style-name? csl-available-styles
             csl-bib-process csl-cite-details csl-textual-authors)
(lazy-define (csl csl-style) csl-style-file csl-language->locale)
(lazy-define (bibtex zotero) zotero-update-bibliography zotero-status
             zotero-before-update zotero-managed-file?
             zotero-completion-suffixes zotero-citation-entry
             zotero-show-item zotero-update-citations
             zotero-with-retry zotero-pending? zotero-asking?
             zotero-waiting?
             zotero-search-opened)
(lazy-define (bibtex zotero-db) zotero-db-entries zotero-sync-database
             zotero-import-items zotero-in-database? zotero-search-entries
             zotero-database-renames
             zotero-rename-database-entries zotero-database-entry-info
             zotero-adopt-entries zotero-in-database-search?
             zotero-mark-results zotero-file-search-results
             zotero-open-search-tool zotero-search-sources-text
             zotero-import-citations zotero-import-entry zotero-can-import?
             zotero-imported? zotero-searching-results zotero-cited
             zotero-conflict-fields zotero-merge-entries)
(lazy-menu (bibtex zotero-widgets) zotero-synchronize
           open-zotero-check open-zotero-settings zotero-key-dialog)
;(display* "time: " (- (texmacs-time) boot-start) "\n")
;(display* "memory: " (texmacs-memory) " bytes\n")

;(display "Booting main TeXmacs functionality\n")
(use-modules (texmacs texmacs tm-server) (texmacs texmacs tm-view)
             (texmacs texmacs tm-files) (texmacs texmacs tm-print))
(lazy-define (texmacs texmacs tm-files)
             buffer-missing-style? buffer-set-default-style)
(use-modules (texmacs keyboard config-kbd))
(lazy-keyboard (texmacs keyboard prefix-kbd) always?)
(lazy-keyboard (texmacs keyboard latex-kbd) always?)
(lazy-menu (texmacs menus file-menu)
           file-menu go-menu buffer-go-menu
           new-file-menu load-menu save-menu
           print-menu print-menu-inline close-menu)
(lazy-menu (texmacs menus edit-menu) edit-menu)
(lazy-menu (texmacs menus view-menu) view-menu texmacs-bottom-toolbars)
(lazy-menu (texmacs menus footer-menu)
           texmacs-footer-environment texmacs-footer-path)
(lazy-menu (texmacs menus tools-menu) tools-menu)
(lazy-menu (texmacs menus preferences-menu) preferences-menu page-setup-menu)
(lazy-menu (texmacs menus preferences-widgets)
           open-preferences open-plugin-preferences open-plugins-preferences)
(use-modules (texmacs menus main-menu))
(lazy-menu (texmacs menus compact-menu) tau-compact-strip tau-compact-panel tau-compact-popup
           tau-compact-footer)
(lazy-define (texmacs menus file-menu) recent-file-list recent-directory-list)
(lazy-define (texmacs menus view-menu) set-bottom-bar test-bottom-bar?)
(lazy-tool (texmacs menus preferences-tools) preferences-tool)
(tm-define (notify-set-attachment name key val) (noop))
;(display* "time: " (- (texmacs-time) boot-start) "\n")
;(display* "memory: " (texmacs-memory) " bytes\n")

;(display "Booting generic mode\n")
(lazy-keyboard (generic generic-kbd) always?)
(lazy-keyboard (generic generic-speech-en) always?)
(lazy-keyboard (generic generic-speech-fr) always?)
(lazy-menu (generic generic-menu) focus-menu texmacs-focus-icons)
(lazy-menu (generic format-menu) format-menu
           font-size-menu color-menu horizontal-space-menu
           transform-menu specific-menu
           text-font-effects-menu text-effects-menu
           vertical-space-menu indentation-menu line-break-menu
           page-header-menu page-footer-menu page-numbering-menu
           page-break-menu)
(lazy-menu (generic document-menu) document-menu
           cite-texmacs-menu cite-texmacs-short-menu
           project-menu document-style-menu global-language-menu)
(lazy-menu (generic document-part)
           preamble-menu document-part-menu project-manage-menu)
(lazy-menu (generic insert-menu) insert-menu texmacs-insert-menu
           texmacs-insert-icons insert-link-menu insert-image-menu)
(lazy-define (generic document-edit) update-document set-document-language
             get-init-page-rendering init-page-rendering)
(lazy-define (generic generic-edit) notify-activated notify-disactivated
             wheel-capture? canvas-scroll-set)
(lazy-define (generic generic-doc) focus-help)
(lazy-define (generic search-widgets) search-toolbar replace-toolbar
             open-search toolbar-search-start interactive-search
             open-replace toolbar-replace-start interactive-replace
             search-next-match)
(lazy-define (generic spell-widgets) spell-toolbar
             open-spell toolbar-spell-start interactive-spell)
(lazy-define (generic format-widgets) open-paragraph-format open-page-format)
(lazy-define (generic pattern-selector) open-pattern-selector
             open-gradient-selector open-background-picture-selector)
(lazy-define (generic document-widgets) open-source-tree-preferences
             open-document-paragraph-format open-document-page-format
             open-document-metadata open-document-colors)
(lazy-tool (generic format-tools)
           format-paragraph-tool format-page-tool
           document-paragraph-tool document-page-tool
           sections-tool subsections-tool)
(lazy-tool (generic document-tools)
           source-tree-preferences-tool
           document-metadata-tool document-colors-tool)
(lazy-tool (generic pattern-tools)
           color-tool pattern-tool gradient-tool picture-tool)
(tm-property (open-search) (:interactive #t))
(tm-property (open-replace) (:interactive #t))
(tm-property (open-paragraph-format) (:interactive #t))
(tm-property (open-page-format) (:interactive #t)
                                (:applicable (not (selection-active?))))
(tm-property (open-source-tree-preferences) (:interactive #t))
(tm-property (open-document-paragraph-format) (:interactive #t))
(tm-property (open-document-page-format) (:interactive #t))
(tm-property (open-document-metadata) (:interactive #t))
(tm-property (open-document-colors) (:interactive #t))
(tm-property (open-pattern-selector cmd w) (:interactive #t))
(tm-property (open-gradient-selector cmd) (:interactive #t))
(tm-property (open-background-picture-selector cmd) (:interactive #t))
;(display* "time: " (- (texmacs-time) boot-start) "\n")
;(display* "memory: " (texmacs-memory) " bytes\n")

;(display "Booting text mode\n")
(lazy-keyboard (text text-kbd) in-text?)
(lazy-keyboard (text text-speech-en) in-text?)
(lazy-keyboard (text text-speech-fr) in-text?)
(lazy-keyboard (text chinese chinese) in-chinese?)
(lazy-menu (text text-menu) text-format-menu text-format-icons
	   text-menu text-block-menu text-inline-menu
           text-icons text-block-icons text-inline-icons)
;(display* "time: " (- (texmacs-time) boot-start) "\n")
;(display* "memory: " (texmacs-memory) " bytes\n")
(lazy-define (text text-drd) tm-register-new-list-tag)

;(display "Booting math mode\n")
(lazy-keyboard (math math-kbd) in-math?)
(lazy-keyboard (math math-sem-edit) in-sem-math?)
(lazy-keyboard (math math-speech-en) in-math?)
(lazy-keyboard (math math-adjust-en) in-math?)
(lazy-keyboard (math math-speech-fr) in-math?)
(lazy-keyboard (math math-adjust-fr) in-math?)
(lazy-menu (math math-menu) math-format-menu math-format-icons
	   math-menu math-insert-menu
           math-icons math-insert-icons
           math-correct-menu semantic-math-preferences-menu
           context-preferences-menu insert-math-menu)
(lazy-initialize (math math-menu) (in-math?))
(lazy-define (math math-edit) brackets-refresh)
(lazy-define (math math-symbol-tools)
             open-math-symbols open-math-symbols-tool)
(lazy-tool (math math-symbol-tools) math-symbols-tool)
;(display* "time: " (- (texmacs-time) boot-start) "\n")
;(display* "memory: " (texmacs-memory) " bytes\n")

;(display "Booting programming modes\n")
(lazy-format (prog prog-format) scheme)
(lazy-format (code-format) c cpp julia scala java javascript dot json csv
             go lean lua rust typescript css toml yaml ocaml haskell shell)
(lazy-format (mathemagix-format) mathemagix)
(lazy-format (caas-format) caas)
(lazy-format (python-format) python)
(lazy-format (octave-format) octave)
(lazy-format (scilab-format) scilab)
(lazy-keyboard (prog prog-kbd) in-prog?)
;; the language servers follow the source files (preference "lsp"), when
;; they are part of the build (their glue)
(when (defined? 'lsp-start)
  (lazy-keyboard (lsp lsp-kbd) in-prog?)
  (lazy-menu (lsp lsp-kbd) lsp-menu)
  (when (!= (get-preference "lsp") "off")
    (delayed (:idle 1000) (module-provide '(lsp lsp-kbd)))))
(lazy-menu (prog prog-menu) prog-format-menu prog-format-icons prog-icons)
;(display* "time: " (- (texmacs-time) boot-start) "\n")
;(display* "memory: " (texmacs-memory) " bytes\n")

;(display "Booting source mode\n")
(lazy-keyboard (source source-kbd) always?)
(lazy-menu (source source-menu) source-macros-menu source-menu source-icons
           source-transformational-menu source-executable-menu)
(lazy-define (source macro-edit)
             has-macro-source? edit-macro-source edit-focus-macro-source)
(lazy-menu (source macro-menu) insert-macro-menu)
(lazy-define (source macro-widgets)
             editable-macro? open-macros-editor
	     open-macro-editor create-table-macro
             edit-focus-macro edit-previous-macro)
(lazy-define (source shortcut-edit) init-user-shortcuts has-user-shortcut?)
(lazy-define (source shortcut-widgets) open-shortcuts-editor)
(tm-property (open-macro-editor l mode) (:interactive #t))
(tm-property (create-table-macro l mode) (:interactive #t))
(tm-property (open-macros-editor mode) (:interactive #t))
(tm-property (edit-focus-macro) (:interactive #t))
(tm-property (open-shortcuts-editor . opt) (:interactive #t))
(when (url-exists? "$TEXMACS_HOME_PATH/system/shortcuts.scm")
  (delayed (:idle 100) (init-user-shortcuts)))
;(display* "time: " (- (texmacs-time) boot-start) "\n")
;(display* "memory: " (texmacs-memory) " bytes\n")

;(display "Booting table mode\n")
(lazy-keyboard (table table-kbd) in-table?)
(lazy-menu (table table-menu) insert-table-menu)
(lazy-define (table table-edit) table-resize-notify)
(lazy-define (table table-widgets) open-cell-properties open-table-properties)
(lazy-tool (table table-tools) cell-properties-tool table-properties-tool)
(tm-property (open-cell-properties) (:interactive #t))
(tm-property (open-table-properties) (:interactive #t))
;(display* "time: " (- (texmacs-time) boot-start) "\n")
;(display* "memory: " (texmacs-memory) " bytes\n")

;(display "Booting graphics mode\n")
(lazy-keyboard (graphics graphics-kbd) in-active-graphics?)
(lazy-define (graphics graphics-kbd) graphics-wheel)
(lazy-menu (graphics graphics-menu) graphics-icons
           graphics-focus-icons)
(lazy-define (graphics graphics-object)
             graphics-reset-state graphics-decorations-update)
(lazy-menu (graphics graphics-menu) graphics-insert-menu graphics-focus-menu)
(lazy-define (graphics graphics-group) graphics-selection-active?)
(lazy-define (graphics graphics-utils) make-graphics)
(lazy-define (graphics graphics-edit)
             graphics-busy?
             graphics-reset-context graphics-undo-enabled
             graphics-release-left graphics-release-middle
             graphics-release-right graphics-start-drag-left
             graphics-dragging-left graphics-end-drag-left)
(lazy-define (graphics graphics-main) graphics-update-proviso
             graphics-get-proviso graphics-set-proviso)
(lazy-define (graphics graphics-markup) arrow-with-text arrow-with-text*)
(define-secure-symbols arrow-with-text arrow-with-text*)
;(display* "time: " (- (texmacs-time) boot-start) "\n")
;(display* "memory: " (texmacs-memory) " bytes\n")

;(display "Booting formal and natural languages\n")
(lazy-language (language minimal) minimal)
(lazy-language (language std-math) std-math)
(lazy-define (language natural) replace)
;(display* "time: " (- (texmacs-time) boot-start) "\n")
;(display* "memory: " (texmacs-memory) " bytes\n")

;(display "Booting educational features\n")
(lazy-keyboard (education edu-kbd) in-edu-text?)
(lazy-menu (education edu-menu) edu-insert-menu)
;(display* "time: " (- (texmacs-time) boot-start) "\n")
;(display* "memory: " (texmacs-memory) " bytes\n")

;(display "Booting dynamic features\n")
(lazy-keyboard (dynamic fold-kbd) always?)
(lazy-keyboard (dynamic scripts-kbd) always?)
(lazy-keyboard (dynamic calc-kbd) always?)
(lazy-menu (dynamic fold-menu) insert-fold-menu dynamic-menu dynamic-icons
           graphics-overlays-menu graphics-screens-menu
           graphics-focus-overlays-menu graphics-focus-overlays-icons)
(lazy-menu (dynamic session-menu) insert-session-menu session-help-icons)
(lazy-menu (dynamic scripts-menu) scripts-eval-menu scripts-plot-menu)
(lazy-menu (dynamic calc-menu) calc-table-menu calc-insert-menu
           calc-icourse-menu)
(lazy-menu (dynamic animate-menu) insert-animation-menu animate-toolbar)
(lazy-define (dynamic fold-edit)
             screens-switch-to dynamic-make-slides overlays-context?
             screens-buffer? presentation-screen-number presentation-overflows
             presentation-check-overflows)
(lazy-define (dynamic session-edit) scheme-eval)
(lazy-define (dynamic calc-edit) calc-ready? calc-table-renumber)
(lazy-define (dynamic scripts-plot) open-plots-editor)
(lazy-initialize (dynamic session-menu) (in-session?))
;(display* "time: " (- (texmacs-time) boot-start) "\n")
;(display* "memory: " (texmacs-memory) " bytes\n")

;(display "Booting documentation\n")
(lazy-keyboard (doc tmdoc-kbd) in-manual?)
(when developer-mode? (lazy-keyboard (doc apidoc-kbd) always?))
(lazy-menu (doc tmdoc-menu) tmdoc-menu tmdoc-icons)
(lazy-menu (doc help-menu) help-menu)
;; (they were found only once the help menu had been built, which the whole
;; menu bar was at the start; in Tau the menus are built when they open)
(lazy-define (doc help-funcs) load-help-buffer load-help-article)
(lazy-define (texmacs texmacs tau-files) tau-choose-file tau-file-chosen tau-files
             tau-say-preferences
             tau-download tau-download-buffer tau-saved tau-close-buffer
             tau-paste web-open-pdf tau-tooltip-show tau-tooltip-hide
             tau-rescue tau-rescued-reopen)
(lazy-define (doc tmdoc) tmdoc-expand-help tmdoc-expand-help-manual
             tmdoc-expand-this tmdoc-include)
(lazy-define (doc docgrep) docgrep-in-doc docgrep-in-src
             docgrep-in-texts docgrep-in-recent)
(lazy-define (doc help-funcs) help-caches-update)
(lazy-define (doc tmdoc-search) tmdoc-search-style tmdoc-search-tag
             tmdoc-search-parameter tmdoc-search-scheme)
(lazy-define (doc tmweb) youtube-select
             tmweb-convert-dir tmweb-update-dir
             tmweb-convert-dir-keep-texmacs tmweb-update-dir-keep-texmacs
             tmweb-interactive-build tmweb-interactive-update
             open-website-builder)
(lazy-define (doc apidoc) apidoc-all-modules apidoc-all-symbols)
(lazy-define (doc source-links) open-source-link)
(lazy-menu (doc source-links) source-links-menu)
(lazy-menu (doc apidoc-menu) apidoc-menu)
(lazy-tmfs-handler (doc docgrep) grep)
(lazy-tmfs-handler (doc tmdoc) help)
(lazy-tmfs-handler (doc apidoc) apidoc)
(define-secure-symbols tmdoc-include youtube-select open-source-link)
(tm-property (open-website-builder) (:interactive #t))
;(display* "time: " (- (texmacs-time) boot-start) "\n")
;(display* "memory: " (texmacs-memory) " bytes\n")

;(display "Booting converters\n")
(lazy-format (convert rewrite init-rewrite) texmacs verbatim)
(lazy-format (convert tmml init-tmml) tmml)
(lazy-format (convert latex init-latex) latex)
(lazy-format (convert html init-html) html)
(lazy-format (convert markdown init-markdown) markdown)
(lazy-format (convert office init-office) docx odt)
(lazy-format (convert bibtex init-bibtex) bibtex)
(lazy-format (convert images init-images)
             postscript pdf xfig xmgrace svg xpm jpeg ppm gif png pnm)
(lazy-define (convert images tmimage)
             export-selection-as-graphics clipboard-copy-image)
(lazy-define (convert rewrite init-rewrite) texmacs->code texmacs->verbatim)
(lazy-define (convert html tmhtml) ext-tmhtml-eqnarray*)
(define-secure-symbols ext-tmhtml-eqnarray*)
(lazy-define (convert html tmhtml-expand) tmhtml-env-patch)
(lazy-define (convert markdown tmmarkdown-expand) tmmarkdown-env-patch)
(lazy-define (convert office tmoffice-expand) tmoffice-env-patch)
(lazy-define (convert latex latex-drd) latex-arity latex-type)
(lazy-define (convert latex tmtex) tmtex-env-patch)
(lazy-define (convert latex latex-tools) latex-set-virtual-packages
             latex-has-style? latex-has-package?
             latex-has-texmacs-style? latex-has-texmacs-package?)
(lazy-menu (convert latex tmtex-widgets) tmtex-menu)
;(display* "time: " (- (texmacs-time) boot-start) "\n")
;(display* "memory: " (texmacs-memory) " bytes\n")

;(display "Booting shared files\n")
(lazy-define (utils relate shared-files) shared-file-try-join shared-file-opened
             shared-file-leave shared-file-participant? shared-file-save-request
             shared-file-saved shared-file-reverted shared-file? shared-file-info shared-files-list
             shared-set-interactive! shared-poll shared-pause! shared-stat shared-entry shared-entry-path shared-test-bad-base! shared-test-resend-last! shared-test-reset! shared-lock-path shared-files-in-use shared-set-agent! shared-agent? shared-agent-id? shared-file-stat shared-collect-mark shared-collect-restore!
             shared-agent-mode shared-set-agent-mode! shared-file-agents shared-proposals shared-proposal-resolve! shared-file-send-withdraw shared-file-verdict shared-changed-blocks shared-file-gate-stats shared-treat-as-person! shared-file-save-refused shared-file-not-joined shared-file-not-joined-stale? shared-file-held-elsewhere? shared-file-save-guard shared-file-footer-text shared-agents-focus? shared-agent-short shared-agent-connection shared-agent-connection-text shared-agents-focus-text shared-agent-check-connection shared-agent-check-report shared-agent-last-check shared-file-pending-count shared-proposal-at-cursor shared-proposal-go! shared-proposal-resolve-all! shared-proposal-resolve-here! shared-file-agent-info shared-sanitize-patch shared-test-send-peers! shared-body-patch shared-patch-acceptable?)
(lazy-define (version version-compare) compare-versions version-normalize)
;(display "Booting the MCP server\n")
(lazy-define (agents mcp-server) mcp-server-start mcp-handle-line mcp-filter-unknown-names mcp-host-check mcp-stree-arity-ok?)
;(display "Booting partial document facilities\n")
(lazy-define (part part-shared) buffer-initialize buffer-notify)
(lazy-menu (part part-menu) document-master-menu)
(lazy-tmfs-handler (part part-tmfs) part)
;(display* "time: " (- (texmacs-time) boot-start) "\n")
;(display* "memory: " (texmacs-memory) " bytes\n")

;(display "Booting database facilities\n")
(lazy-define (database db-widgets) open-db-chooser)
(lazy-define (database db-menu) db-show-toolbar)
(lazy-define (database db-convert) db-url?)
(lazy-define (database bib-db) zealous-bib-import zealous-bib-export)
(lazy-define (database bib-manage)
             bib-import-bibtex bib-compile bib-attach open-bib-chooser
             bib-entries-as-bibtex)
(lazy-define (database bib-local) open-biblio)
(lazy-define (database ai-agents-db) ai-agents-get-corrector
	     ai-agents-get-interlocutor ai-agents-get-translator
	     ai-agents-correctors ai-agents-interlocutors
	     ai-agents-translators)
(lazy-define (database ai-agents-menu) open-ai-agents in-ai-agents?)
(lazy-menu (database db-menu) db-menu db-toolbar)
(lazy-tmfs-handler (database db-tmfs) db)
(lazy-tmfs-handler (database bib-local) biblio)
(lazy-keyboard (database bib-kbd) in-bib?)
(tm-property (open-biblio) (:interactive #t))
;(display* "time: " (- (texmacs-time) boot-start) "\n")
;(display* "memory: " (texmacs-memory) " bytes\n")

;(display "Booting security tools\n")
(lazy-define (security wallet wallet-menu) expand-with-wallet)
(tm-define-macro (with-wallet . body) (expand-with-wallet body))
(lazy-define (security wallet wallet-base)
	     supports-wallet? wallet-initialized?
	     wallet-on? wallet-off? wallet-get wallet-set wallet-delete
	     wallet-add-on-hook)
(lazy-menu (security wallet wallet-menu) wallet-preferences-widget)
(lazy-define (security gpg gpg-edit) tree-export-encrypted
	     tm-gpg-dialogue-passphrase-decrypt-buffer)
(lazy-define (security gpg gpg-widgets) open-gpg-key-manager)
(lazy-define (security gpg gpg-base) supports-gpg?)
(lazy-menu (security gpg gpg-menu) gpg-menu document-encryption-menu)
(lazy-menu (security gpg gpg-widgets) gpg-preferences-widget)

;(display* "time: " (- (texmacs-time) boot-start) "\n")
;(display* "memory: " (texmacs-memory) " bytes\n")

;(display "Booting remote facilities\n")
(lazy-define (client client-base) client-login-then)
(lazy-define (client client-remote-config) client-public-preferences-then)
(lazy-define (client client-tmfs) remote-home-directory)
(lazy-menu (server server-menu) server-start-menu server-menu)
(lazy-menu (client client-menu) client-start-menu client-menu
           remote-menu remote-icons compact-remote-icons)
(lazy-tmfs-handler (client client-tmfs) remote-file)
;(display* "time: " (- (texmacs-time) boot-start) "\n")
;(display* "memory: " (texmacs-memory) " bytes\n")
(lazy-define (client client-notifications)
             notifiable-icon notifiable-entry notif-count-label
             client-sync-remote-notifications)
(lazy-define (notification notification-base)
             has-notifications? add-notification notification-count)

;(display "Booting linking facilities\n")
(lazy-menu (link link-menu) link-menu)
(lazy-keyboard (link link-kbd) with-linking-tool?)
(lazy-define (link link-edit) create-unique-id)
(lazy-define (link link-navigate) link-active-upwards link-active-ids
             link-follow-ids link-mouse-ids link-wildcard-candidates)
(lazy-define (link link-extern) get-constellation
             get-link-locations register-link-locations)
(lazy-menu (link ref-menu) ref-menu)
(lazy-define (link ref-edit) preview-reference)
(define-secure-symbols preview-reference)
;(display* "time: " (- (texmacs-time) boot-start) "\n")
;(display* "memory: " (texmacs-memory) " bytes\n")

;(display "Booting versioning facilities\n")
(lazy-menu (version version-menu) version-menu)
(lazy-keyboard (version version-kbd) with-versioning-tool?)
(lazy-keyboard (tools spell spell-kbd) always?)
(lazy-define (version version-tmfs) update-buffer commit-buffer)
(lazy-tmfs-handler (version version-tmfs) history revision)
(lazy-tmfs-handler (version version-git) git commit)
(lazy-tmfs-handler (version git-blame) blame)
(lazy-define (version git-drivers) git-merge-driver)
(lazy-tool (version git-widgets) git-tool version-review-tool)
(lazy-define (version git-widgets) git-interactive-init git-interactive-clone)
(lazy-define (version git-base) git-footer)
(with previous footer-hook
  ;; NOTE: the Git modules are only loaded for documents inside a working tree
  (set! footer-hook
        (lambda (t)
          (with t* (previous t)
            (if (and (versioning-tool-active?)
                     (versioning-directory (current-buffer))
                     (url-exists? (url-append (versioning-directory
                                               (current-buffer)) ".git")))
                (git-footer t*)
                t*)))))
;; The footer says that the file is shared (nothing is computed while no file
;; is: shared-files-in-use? is a flag)
(with previous footer-hook
  (set! footer-hook
        (lambda (t)
          (with t* (previous t)
            (if (shared-files-in-use?)
                (with s (shared-file-footer-text (current-buffer))
                  (if s
                      (stree->tree `(concat ,(tree->stree t*) "     " ,s))
                      t*))
                t*)))))
;; The footer says that the content of a slide is taller than the screen (page
;; medium beamer), which the editor shows as a taller page and a presentation
;; hides (#819): by how much, at the last typesetting
(define (beamer-overflow-footer-text)
  (and (== (get-init "page-medium") "beamer")
       (with over (get-page-overflow)
         (and (> over 0)
              (with cm (/ (floor (+ 0.5 (* 10.0 (/ over (length-decode "1cm")))))
                          10.0)
                (with n (presentation-screen-number)
                  (if n
                      (replace "slide %1 overflows the screen by %2 cm"
                               (number->string n) (number->string cm))
                      (replace "the slide overflows the screen by %1 cm"
                               (number->string cm)))))))))
(with previous footer-hook
  (set! footer-hook
        (lambda (t)
          (with t* (previous t)
            (with s (beamer-overflow-footer-text)
              (if s
                  (stree->tree `(concat ,(tree->stree t*) "     " ,s))
                  t*))))))
;; The footer says that the file of the document was changed on disk by
;; another program, as long as it is (#818)
(with previous footer-hook
  (set! footer-hook
        (lambda (t)
          (with t* (previous t)
            (with s (disk-change-footer-text)
              (if s
                  (stree->tree `(concat ,(tree->stree t*) "     " ,s))
                  t*))))))
;(display* "time: " (- (texmacs-time) boot-start) "\n")
;(display* "memory: " (texmacs-memory) " bytes\n")

;(display "Booting debugging and developer facilities\n")
(lazy-menu (debug debug-menu) debug-menu)
(lazy-menu (texmacs menus developer-menu)
           developer-menu custom-keyboard-toolbar)
(lazy-define (debug debug-widgets) notify-debug-message
             open-debug-console open-error-messages)
;(display* "time: " (- (texmacs-time) boot-start) "\n")
;(display* "memory: " (texmacs-memory) " bytes\n")

;(display "Booting editing modes for various special styles\n")
(lazy-menu (tools poster poster-menu) poster-block-menu)
(lazy-menu (tools theme theme-menu) basic-theme-menu)
(lazy-define (tools theme theme-edit) current-basic-theme)
(lazy-define (tools theme theme-menu) basic-theme-name)
(lazy-define (tools spell spell-edit) spell-user-words continuous-spell-check)
(lazy-define (tools spell spell-lantool) lantool-server supports-lantool?
	     lantool-check)
(lazy-define (tools spell correct-widgets) update-correct-widget open-correct)
(define-secure-symbols update-correct-widget)
(use-modules (tools ai ai-batch))
(lazy-define (tools ai ai-translate) ai-translate* ai-abort-translate)
(lazy-define (tools ai ai-compress) with-compress-table compress-table-callback)
;(display* "time: " (- (texmacs-time) boot-start) "\n")
;(display* "memory: " (texmacs-memory) " bytes\n")

;(display "Booting plugins\n")
(for-each lazy-plugin-initialize (plugin-list))
;(display* "time: " (- (texmacs-time) boot-start) "\n")
;(display* "memory: " (texmacs-memory) " bytes\n")

;(display "Booting fonts\n")
(use-modules (fonts fonts-alphabets) (fonts fonts-truetype)
             (fonts fonts-opentype))
(lazy-define (fonts font-old-menu)
	     text-font-menu math-font-menu prog-font-menu)
(lazy-menu (fonts font-short-menu) document-short-design-font-menu)
(lazy-define (fonts font-design) open-font-design font-design-apply
             font-design-parse)
(lazy-define (fonts font-custom) font-design-label font-design-menu-label)
(lazy-menu (fonts font-custom) document-custom-font-menu)
(lazy-tmfs-handler (fonts font-design) font-design)
(lazy-menu (fonts font-features)
           text-font-features-menu document-font-features-menu)
(lazy-define (fonts font-features)
             font-features-here font-feature-on? font-features-toggle)
(lazy-define (fonts font-new-widgets)
             open-font-selector open-document-font-selector
             open-document-other-font-selector)
(lazy-define (fonts font-debug)
             open-font-inspector toggle-font-colours-by-origin
             open-font-report)
(tm-property (open-font-selector) (:interactive #t))
(tm-property (open-document-font-selector) (:interactive #t))
;(display* "time: " (- (texmacs-time) boot-start) "\n")
;(display* "memory: " (texmacs-memory) " bytes\n")

;(display "Booting regression testing\n")
(lazy-define (check check-master) check-all run-checks run-all-tests
             run-integration-tests run-regression-suite test-suite-names)
(lazy-define (utils test test-latex-export) run-latex-export-suite)
;(display* "time: " (- (texmacs-time) boot-start) "\n")
;(display* "memory: " (texmacs-memory) " bytes\n")

;(display "Booting autoupdater\n")
(when (updater-supported?) 
  (use-modules (utils misc updater))
  (delayed (:idle 2000) (updater-initialize)))
;(display* "time: " (- (texmacs-time) boot-start) "\n")
;(display* "memory: " (texmacs-memory) " bytes\n")

;(display "------------------------------------------------------\n")
(delayed (:idle 10000) (autosave-delayed))
(texmacs-banner)
;(display "Initialization done\n")

;; Benchmarks for developers (not run at boot):
;;   (benchmark-menu-expand), or texmacs.bin -x "(benchmark-manual)"

(tm-define (benchmark-menu-expand)
  (display "------------------------------------------------------\n")
  (display "Benchmark menu-expand\n")
  (let ((start (texmacs-time)))
  (display (menu-expand '(horizontal (link texmacs-main-icons))))
  (newline)
  (display "Time: ") (display (- (texmacs-time) start)) (newline))
  (display "------------------------------------------------------\n")
)


(tm-define (benchmark-manual)
(exec-delayed (lambda ()
(let ((root (url-resolve (url-unix "$TEXMACS_DOC_PATH" "main/man-manual.en.tm") "r"))
      (start-time (texmacs-time))
      (update (lambda (cont)
                (generate-all-aux)
                (update-current-buffer)
                (exec-delayed cont))))
  (tmdoc-expand-help root "book")
  (exec-delayed
    (lambda ()
      (update
        (lambda ()
          (update
            (lambda ()
              (update
                (lambda ()
                  (buffer-pretend-saved (current-buffer))
                  (display "Timing:") (display (- (texmacs-time) start-time)) (newline)
                  ;(quit-TeXmacs)
                  ))))))))))))

