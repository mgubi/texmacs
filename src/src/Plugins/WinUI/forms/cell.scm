;; WinUI presentation of cell properties. Loaded in (table table-widgets).
;; Distributed under the GNU General Public License, version 3 or later.

(define-widget (winui-cell-choice var options decode encode width)
  ;; Disambiguate e.g. "Top" for vertical alignment and for the upper edge
  ;; of text. The original TeXmacs property encoders still receive "Top".
  (let* ((label (lambda (value) (string-append value "::" var)))
         (labels (map label options))
         (values (map cons labels options)))
    (enum (cell-set-format* var (encode (assoc-ref values answer)))
          labels (label (decode (cell-get-format var))) width)))

(define-widget (winui-cell-size mode length)
  ;; Editing a length in automatic mode selects an exact size. Changing
  ;; the mode back to automatic clears the length in the document.
  (horizontal
    (enum (begin (cell-set-format* mode (encode-mode answer))
                 (refresh-now "winui-cell-dimensions"))
          '("Auto" "Exact" "Minimal" "Maximal")
          (decode-mode (cell-get-format mode)) "8em")
    ///
    (input (begin (cell-set-format* length answer)
                  (refresh-now "winui-cell-dimensions"))
           "string" (list (cell-get-format length)) "7em")))

(define-widget (winui-cell-common)
  (bold (text "Text alignment"))
  ===
  (aligned
    (item (text "Horizontal alignment:")
      (dynamic (winui-cell-choice "cell-halign"
                 '("Left" "Center" "Right" "Decimal dot" "Decimal comma")
                 decode-halign encode-halign "12em")))
    (item (text "Vertical alignment:")
      (dynamic (winui-cell-choice "cell-valign" '("Top" "Center" "Bottom" "Baseline")
                 decode-valign encode-valign "12em")))
    (item (text "Line wrapping:")
      (enum (cell-set-format* "cell-hyphen" (encode-hyphen answer))
            '("Off" "Top" "Center" "Bottom")
            (decode-hyphen (cell-get-format "cell-hyphen")) "12em")))
  === ===
  (bold (text "Cell dimensions"))
  ===
  (refreshable "winui-cell-dimensions"
    (aligned
      (item (text "Width:")
        (dynamic (winui-cell-size "cell-hmode" "cell-width")))
      (item (text "Height:")
        (dynamic (winui-cell-size "cell-vmode" "cell-height"))))))

(define-widget (winui-cell-edge-input var presets)
  (input (cell-set-format* var answer) "string"
         (cons (cell-get-format var) presets) "7em"))

(define-widget (winui-cell-edges)
  (horizontal
    (vertical
      (bold (text "Border width"))
      ===
      (aligned
        (item (text "Left:") (dynamic (winui-cell-edge-input "cell-lborder" '("0ln" "1ln"))))
        (item (text "Right:") (dynamic (winui-cell-edge-input "cell-rborder" '("0ln" "1ln"))))
        (item (text "Top:") (dynamic (winui-cell-edge-input "cell-tborder" '("0ln" "1ln"))))
        (item (text "Bottom:") (dynamic (winui-cell-edge-input "cell-bborder" '("0ln" "1ln"))))))
    /// ///
    (vertical
      (bold (text "Cell padding"))
      ===
      (aligned
        (item (text "Left:") (dynamic (winui-cell-edge-input "cell-lsep" '("1spc"))))
        (item (text "Right:") (dynamic (winui-cell-edge-input "cell-rsep" '("1spc"))))
        (item (text "Top:") (dynamic (winui-cell-edge-input "cell-tsep" '("1sep"))))
        (item (text "Bottom:") (dynamic (winui-cell-edge-input "cell-bsep" '("1sep"))))))))

(define-widget (winui-cell-advanced)
  (bold (text "Size adjustments"))
  ===
  (aligned
    (item (text "Horizontal stretch:")
      (input (cell-set-format* "cell-hpart" answer) "string"
             (list (cell-get-format "cell-hpart")) "10em"))
    (item (text "Vertical stretch:")
      (input (cell-set-format* "cell-vpart" answer) "string"
             (list (cell-get-format "cell-vpart")) "10em"))
    (item (text "Text height correction:")
      (dynamic (winui-cell-choice "cell-vcorrect" '("Off" "Bottom" "Top" "Both")
                 decode-vcorrect encode-vcorrect "10em"))))
  === ===
  (bold (text "Cell content"))
  ===
  (aligned
    (item (text "Block layout:")
      (enum (cell-set-format* "cell-block" (encode-block answer))
            '("Never" "When wrapping" "Always")
            (decode-block (cell-get-format "cell-block")) "10em"))))

(tm-widget (cell-properties-widget quit)
  (padded
    (tabs
      (tab (text "Common settings")
        (padded (refreshable "cell-properties" (dynamic (winui-cell-common)))))
      (tab (text "Borders and padding")
        (padded (refreshable "cell-properties" (dynamic (winui-cell-edges)))))
      (tab (text "Advanced")
        (padded (refreshable "cell-properties" (dynamic (winui-cell-advanced))))))))
