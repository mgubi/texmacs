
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
  (:use (texmacs menus main-menu)))

;; The compact interface of the page (?ui=compact; docs/tau-design.md, "A
;; compact interface") has one strip above the views in the place of the
;; main and the mode icon bars: the things kept in view (2026-12-11), for
;; the mode at the cursor. Each button is an icon whose balloon is a short
;; name, which the page shows beside it. Graphics, programs and the source
;; keep their own bars; what is not here is in the menus (the button at
;; the top left), Insert at the end of the strip, and the command search.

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

(menu-bind tau-compact-strip
  (link compact-common-icons)
  /
  (if (in-source?) (link source-icons))
  (if (and (in-text?) (not (in-source?))) (link compact-text-icons))
  (if (in-math?) (link compact-math-icons))
  (if (in-prog?) (link prog-icons))
  (if (in-graphics?) (link graphics-icons)))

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
  (link focus-menu))

;; The right click: the clipboard, then the Focus menu of the tag, then
;; the panel of its properties
(menu-bind tau-compact-popup
  (when (selection-active-any?)
    ("Cut" (kbd-cut))
    ("Copy" (kbd-copy)))
  ("Paste" (tau-paste))
  ---
  (link focus-menu))
