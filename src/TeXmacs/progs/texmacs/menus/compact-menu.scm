
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; MODULE      : compact-menu.scm
;; DESCRIPTION : the strip of the compact interface of Tau
;; COPYRIGHT   : (C) 2026  the authors of TeXmacs Upsilon
;;
;; This software falls under the GNU general public license version 3 or later.
;; It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
;; in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(texmacs-module (texmacs menus compact-menu)
  (:use (texmacs menus main-menu)
        (texmacs texmacs tm-tools)))

;; The compact interface of the page (?ui=compact; docs/tau-design.md, "A
;; compact interface") has one strip above the views in the place of the
;; main and the mode icon bars: the things kept in view (2026-12-11), for
;; the mode at the cursor. Each button is an icon whose balloon is a short
;; name, which the page shows beside it. What is not here is in the menus
;; (the button at the top left), Insert at the end of the strip, and the
;; command search; the properties of what is at the cursor are in the panel.

;; (the menus of the strips which are in modules loaded when first used)
(lazy-menu (graphics graphics-menu) graphics-mode-menu graphics-grids-menu
           graphics-global-menu)
(lazy-menu (dynamic session-menu) session-evaluate-menu session-session-menu
           session-input-menu session-output-menu)
(lazy-menu (source source-menu) source-macro-menu source-define-menu
           source-flow-menu source-quote-menu source-arithmetic-menu
           source-text-menu source-tuple-menu source-condition-menu)

(menu-bind compact-common-icons
  ((balloon (icon "tm_undo.xpm") "Undo") (undo 0))
  ((balloon (icon "tm_redo.xpm") "Redo") (redo 0))
  ((balloon (icon "tm_save.xpm") "Save") (save-buffer)))

(menu-bind compact-text-icons
  (if (and (style-has? "section-base-dtd")
           (not (style-has? "header-exam-dtd")))
      (=> (balloon (icon "tm_section.xpm") "Section")
          (link section-menu)))
  (if (style-has? "env-theorem-dtd")
      (=> (balloon (icon "tm_theorem.xpm") "Theorem")
          (link enunciation-menu)))
  (if (style-has? "std-list-dtd")
      (=> (balloon (icon "tm_list.xpm") "List")
          (link list-menu)))
  /
  (if (style-has? "std-markup-dtd")
      ((balloon (icon "tm_emphasize.xpm") "Emphasize") (make 'em))
      ((balloon (icon "tm_strong.xpm") "Strong") (make 'strong)))
  (if (not (style-has? "std-markup-dtd"))
      ((balloon (icon "tm_italic.xpm") "Italic")
       (make-with "font-shape" "italic"))
      ((balloon (icon "tm_bold.xpm") "Bold")
       (make-with "font-series" "bold")))
  /
  (=> (balloon (icon "tm_math.xpm") "Formula")
      (link insert-math-menu))
  (=> (balloon (icon "tm_table.xpm") "Table")
      (link insert-table-menu))
  (=> (balloon (icon "tm_image.xpm") "Image")
      (link insert-image-menu))
  (=> (balloon (icon "tm_link.xpm") "Link")
      (link insert-link-menu))
  (if (style-has? "env-float-dtd")
      (=> (balloon (icon "tm_pageins.xpm") "Note")
          (link note-menu)))
  /
  (=> "Insert" (link insert-menu)))

(menu-bind compact-math-icons
  (=> (balloon (icon "tm_fraction.xpm") "Fraction")
      ("Standard fraction" (make-fraction))
      ("Small inline fraction" (make 'tfrac))
      ("Large displayed fraction" (make 'dfrac))
      ("Slashed fraction" (make 'frac*)))
  (=> (balloon (icon "tm_root.xpm") "Root")
      ("Square root" (make-sqrt))
      ("Multiple root" (make-var-sqrt)))
  (=> (balloon (icon "tm_subsup.xpm") "Script")
      ("Subscript" (make-script #f #t))
      ("Superscript" (make-script #t #t))
      ("Subscript below" (make-below))
      ("Superscript above" (make-above)))
  /
  (=> (balloon (icon "tm_bigop.xpm") "Operator")
      (tile 6 (link big-operator-menu)))
  (=> (balloon (icon "tm_binrel.xpm") "Relation")
      (tile 8 (link binary-relation-menu-1))
      ---
      (tile 8 (link binary-relation-menu-2)))
  (=> (balloon (icon "tm_arrow.xpm") "Arrow")
      (tile 9 (link horizontal-arrow-menu))
      ---
      (tile 8 (link vertical-arrow-menu)))
  ((balloon (icon "tm_miscsymb.xpm") "Symbols") (open-math-symbols))
  /
  ((balloon (icon "tm_textual.xpm") "Text") (make 'text))
  (=> (balloon (icon "tm_table.xpm") "Table")
      (link insert-table-menu))
  /
  (=> "Insert" (link insert-menu)))

;; In a drawing: the shapes used most, the others in Shapes; then the
;; editing of what is drawn, the canvas, and the way out. (The colours, the
;; widths and the snapping of the mode are in the panel.)
(menu-bind compact-graphics-icons
  ((check (balloon (icon "tm_line_mode.xpm") "Line")
          "v" (== (graphics-mode) '(edit line)))
   (graphics-set-mode '(edit line)))
  ((check (balloon (icon "tm_cline_mode.xpm") "Polygon")
          "v" (== (graphics-mode) '(edit cline)))
   (graphics-set-mode '(edit cline)))
  ((check (balloon (icon "tm_spline_mode.xpm") "Curve")
          "v" (== (graphics-mode) '(edit spline)))
   (graphics-set-mode '(edit spline)))
  ((check (balloon (icon "tm_carc_mode.xpm") "Circle")
          "v" (== (graphics-mode) '(edit carc)))
   (graphics-set-mode '(edit carc)))
  ((check (balloon (icon "tm_textat_mode.xpm") "Text")
          "v" (== (graphics-mode) '(edit text-at)))
   (graphics-set-mode '(edit text-at)))
  (=> (balloon (icon "tm_cell_special.xpm") "Shapes")
      (link graphics-mode-menu))
  /
  ((check (balloon (icon "tm_edit_props.xpm") "Select")
          "v" (== (graphics-mode) '(group-edit edit-props)))
   (graphics-set-mode '(group-edit edit-props)))
  (=> (balloon (icon "tm_group_move.xpm") "Arrange")
      ((check "Move" "v" (== (graphics-mode) '(group-edit move)))
       (graphics-set-mode '(group-edit move)))
      ((check "Resize" "v" (== (graphics-mode) '(group-edit zoom)))
       (graphics-set-mode '(group-edit zoom)))
      ((check "Rotate" "v" (== (graphics-mode) '(group-edit rotate)))
       (graphics-set-mode '(group-edit rotate)))
      ((check "Group or ungroup" "v"
              (== (graphics-mode) '(group-edit group-ungroup)))
       (graphics-set-mode '(group-edit group-ungroup)))
      (if (not (tree-innermost user-anim-context?))
          ((check "Animate" "v" (== (graphics-mode) '(group-edit animate)))
           (graphics-set-mode '(group-edit animate)))))
  /
  (=> (balloon (icon "tm_graphics_grid.xpm") "Grid")
      (link graphics-grids-menu))
  (=> (balloon (icon "tm_graphics_geometry.xpm") "Canvas")
      (link graphics-global-menu)
      ---
      (-> "Overlays" (link graphics-overlays-menu)))
  ((balloon (icon "tm_exit_image.xpm") "Done") (graphics-exit-right)))

;; In a session: running the fields, stopping the program, the commands of
;; the session and its options
(menu-bind compact-session-icons
  ((balloon (icon "tm_go.xpm") "Run all") (session-evaluate-all))
  (if (!= (get-env "prog-language") "scheme")
      ((balloon (icon "tm_stop.xpm") "Stop") (plugin-interrupt)))
  (=> (balloon (icon "tm_session_session.xpm") "Session")
      (link session-evaluate-menu)
      ---
      (link session-session-menu))
  (=> (balloon (icon "tm_plugin_input.xpm") "Options")
      (group "Input")
      (link session-input-menu)
      ---
      (group "Output")
      (link session-output-menu)))

;; In a program (a block of code, or the input of a session)
(menu-bind compact-prog-icons
  (=> (balloon (icon "tm_math.xpm") "Formula")
      (link insert-math-menu))
  (=> (balloon (icon "tm_table.xpm") "Table")
      (link insert-table-menu))
  (=> (balloon (icon "tm_image.xpm") "Image")
      (link insert-image-menu))
  (=> (balloon (icon "tm_link.xpm") "Link")
      (link insert-link-menu))
  /
  (=> "Insert" (link insert-menu)))

;; In the source of a style or a macro: the macros and the variables, the
;; flow, the operations, then showing the source active
(menu-bind compact-source-icons
  (=> (balloon (icon "tm_lambda.xpm") "Macro")
      (link source-macro-menu))
  (=> (balloon (icon "tm_assign.xpm") "Variable")
      (link source-define-menu))
  (=> (balloon (icon "tm_ctrl_flow.xpm") "Flow")
      (link source-flow-menu)
      ---
      (-> "Evaluation" (link source-quote-menu)))
  (=> (balloon (icon "tm_three.xpm") "Operation")
      (-> "Numerical" (link source-arithmetic-menu))
      (-> "Textual" (link source-text-menu))
      (-> "Tuples" (link source-tuple-menu))
      (-> "Conditions" (link source-condition-menu)))
  /
  ((balloon (icon "tm_activate.xpm") "Activate")
   (make-mod-active 'active*))
  (=> (balloon (icon "tm_stretch.xpm") "Layout")
      ("Stretched" (make-style-with "src-compact" "none"))
      ("Compact" (make-style-with "src-compact" "all")))
  /
  (=> "Insert" (link insert-menu)))

(menu-bind tau-compact-strip
  (link compact-common-icons)
  /
  (if (in-session?) (link compact-session-icons) /)
  (if (in-graphics?) (link compact-graphics-icons))
  (if (in-source?) (link compact-source-icons))
  (if (and (in-text?) (not (in-source?))) (link compact-text-icons))
  (if (in-math?) (link compact-math-icons))
  (if (in-prog?) (link compact-prog-icons))
  (if (with-remote-tool?) / (link compact-remote-icons)))

;; The panel of the properties at the right of the views: the sections,
;; which open the tools of TeXmacs below them (the dialogs of the format
;; open there too: side-tools?, tm-modes.scm), then the Focus menu of the
;; tag at the cursor, its entries named.
(menu-bind tau-compact-panel
  (horizontal
    ("Font" (open-font-selector))
    ("Paragraph" (tool-select :right 'format-paragraph-tool))
    ("Page" (tool-select :right 'document-page-tool))
    (if (inside? 'table)
        ("Cell" (tool-select :right 'cell-properties-tool))
        ("Table" (tool-select :right 'table-properties-tool))))
  ---
  (if (in-graphics?) (link graphics-focus-menu))
  (if (not (in-graphics?)) (link focus-menu)))

;; The right click: the clipboard, then the Focus menu of the tag, then
;; the panel of its properties
(menu-bind tau-compact-popup
  (when (selection-active-any?)
    ("Cut" (kbd-cut))
    ("Copy" (kbd-copy)))
  ("Paste" (tau-paste))
  ---
  (link focus-menu))
;; The end of the footer: the words of the document (or of the selection),
;; and the zoom. The words are counted when the core has nothing else to
;; do (a document is made into text for that), and only when the document,
;; the selection or the buffer changed since the last count; the label says
;; the last count until then.
(define words-count #f)
(define words-key #f)
(define words-pending? #f)

(define (words-key-now)
  ;; (typing joins the undo step before it: the cursor says it too)
  (list (current-buffer) (undo-possibilities) (redo-possibilities)
        (cursor-path)
        (and (selection-active-any?)
             (list (selection-get-start) (selection-get-end)))))

(define (words-recount)
  (set! words-pending? #f)
  (with key (words-key-now)
    (when (!= key words-key)
      (set! words-key key)
      (set! words-count
            (list (count-words (if (selection-active-any?)
                                   (selection-tree)
                                   (buffer-tree)))
                  (selection-active-any?)))
      (tau-footer-doc))))

(tm-define (compact-words-label)
  (when (and (not words-pending?) (!= (words-key-now) words-key))
    (set! words-pending? #t)
    (delayed (:idle 700) (words-recount)))
  (if (not words-count) "Words"
      (let* ((n (car words-count))
             (w (if (== n 1) " word" " words")))
        (string-append (number->string n) w
                       (if (cadr words-count) " selected" "")))))

(tm-define (compact-zoom-label)
  (string-append
   (number->string (inexact->exact (round (* 100 (get-place-zoom-factor)))))
   "%"))

(menu-bind tau-compact-footer
  ((balloon (eval (compact-words-label)) "Count the words of the document")
   (show-word-count))
  ((balloon "-" "Zoom out") (zoom-out (sqrt (sqrt 2.0))))
  (=> (balloon (eval (compact-zoom-label)) "Zoom")
      ("Fit to screen width" (fit-to-screen-width))
      ("Fit to screen" (fit-to-screen))
      ---
      ("50%" (change-zoom-factor 0.5))
      ("71%" (change-zoom-factor (sqrt 0.5)))
      ("100%" (change-zoom-factor 1.0))
      ("141%" (change-zoom-factor (sqrt 2.0)))
      ("200%" (change-zoom-factor 2.0)))
  ((balloon "+" "Zoom in") (zoom-in (sqrt (sqrt 2.0)))))
