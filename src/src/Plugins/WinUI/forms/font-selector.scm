;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Native Windows font selector layout. Loaded in (fonts font-new-widgets).
;; Distributed under the GNU General Public License, version 3 or later.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (winui-font-label value context)
  (if (== (get-output-language) "chinese")
      (translate (string-append value "::" context))
      value))

;; Font files may declare arbitrary names, including two styles that translate
;; to the same label. Keep the original string as the value sent to the editor.
(define (winui-font-style-options specs)
  (let* ((styles (selected-styles specs (selector-get specs :family)))
         (labels (map (lambda (s) (winui-font-label s "font-style")) styles)))
    (map (lambda (label style)
           (cons (if (or (== label style)
                         (== (length (list-filter labels (cut == <> label))) 1))
                     label (string-append label " (" style ")"))
                 style))
         labels styles)))

(define (winui-font-matched-style specs actual styles)
  (with family (selector-get specs :family)
    (list-find styles (lambda (s) (== actual (string-append family " " s))))))

(define (winui-font-style-selection specs opts)
  (let* ((raw (selector-get specs :style))
         (styles (map cdr opts))
         (style (if (and (!= raw "") (in? raw styles)) raw
                    (winui-font-matched-style specs (caddr (selector-font-simulate-data specs))
                                              styles)))
         (entry (list-find opts (lambda (o) (== (cdr o) style)))))
    (if entry (car entry) raw)))

(define-widget (winui-font-styles specs)
  (with opts (winui-font-style-options specs)
    (vertical
      (bold (text "Font style")) ===
      (resize "184px" "264px"
        (scrollable
          (choice (and-with style (assoc-ref opts answer)
                    (selector-set specs :style style))
                  (map car opts)
                  (winui-font-style-selection specs opts)))))))

(define-widget (winui-font-style-combo specs)
  (with opts (winui-font-style-options specs)
    (hlist
      (bold (text "Font style")) // //
      (enum (and-with style (assoc-ref opts answer) (selector-set specs :style style))
            (map car opts) (winui-font-style-selection specs opts) "10em"))))

(tm-widget (font-style-selector* specs)
  (promise (menu-dynamic (dynamic (winui-font-style-combo specs)))))

(tm-widget (font-effect-selector specs which)
  (enum (selector-customize-set! specs which answer)
        (font-effect-defaults which)
        (selector-customize-get specs which (font-effect-default which)) "106px"))

(define-widget (winui-font-filter specs var values)
  (with label (lambda (s) (winui-font-label s "font-filter"))
    (with opts (map (lambda (v) (cons (label v) v)) values)
      (enum (and-with value (assoc-ref opts answer) (selector-set* specs var value))
            (map car opts) (label (selector-get specs var)) "156px"))))

(tm-widget (font-properties-selector* specs)
  (aligned
    (item (text "Weight:")
      (dynamic (winui-font-filter specs :weight '("Any" "Thin" "Light" "Medium" "Bold" "Black"))))
    (item (text "Slant:")
      (dynamic (winui-font-filter specs :slant '("Any" "Normal" "Italic" "Oblique"))))
    (item (text (if (== (get-output-language) "chinese") "Font width:" "Stretch:"))
      (dynamic (winui-font-filter specs :stretch '("Any" "Condensed" "Unextended" "Wide"))))
    (item (text "Case:")
      (dynamic (winui-font-filter specs :case '("Any" "Mixed" "Small Capitals"))))
    (item (text "Serif:")
      (dynamic (winui-font-filter specs :serif '("Any" "Serif" "Sans Serif"))))
    (item (text "Spacing:")
      (dynamic (winui-font-filter specs :spacing '("Any" "Proportional" "Monospaced"))))
    (item (text "Device:")
      (dynamic (winui-font-filter specs :device
                 '("Any" "Print" "Typewriter" "Digital" "Pen" "Art Pen" "Chalk" "Marker"))))
    (item (text "Category:")
      (dynamic (winui-font-filter specs :category
                 '("Any" "Ancient" "Attached" "Calligraphic" "Comic" "Decorative"
                   "Distorted" "Gothic" "Handwritten" "Initials" "Medieval"
                   "Miscellaneous" "Outline" "Retro" "Scifi" "Title"))))
    (item (text "Glyphs:")
      (dynamic (winui-font-filter specs :glyphs
                 '("Any" "ASCII" "Latin" "Greek" "Cyrillic" "CJK" "Hangul"
                   "Math Symbols" "Math Extra" "Math Letters"))))))

(define winui-font-samples
  '("Standard" "Mathematics" "Selection" "ASCII" "Latin" "Greek" "Cyrillic"
    "CJK" "Hangul" "Math Symbols" "Math Extra" "Math Letters" "Unicode 0000-0fff"
    "Unicode 1000-1fff" "Unicode 2000-2fff" "Unicode 3000-3fff" "Unicode 4000-4fff"))

(define (winui-math-sample-labels t)
  (cond ((and (tm-is? t 'concat) (string? (cadr t)))
         (cons* 'concat (translate (cadr t)) (cddr t)))
        ((pair? t) (map winui-math-sample-labels t))
        (else t)))

(define (winui-preview-text)
  (cond ((!= (get-output-language) "chinese") sample-text)
        ((== sample-kind "Mathematics") (winui-math-sample-labels sample-text))
        ((== sample-kind "Standard")
         `(with "par-par-sep" "0.35em"
         (document
           ,(utf8->cork "山川湖海，日月星辰。")
           "TeXmacs  Aa Bb Cc  0123456789"
           ,(utf8->cork "中文标点：，。！？《》")
           (math "f(x)=<alpha>x+<beta>"))))
        (else sample-text)))

(define (winui-font-preview-caption specs)
  (if (!= (get-output-language) "chinese") (selector-font-simulate-comment specs)
      (let* ((family (selector-get specs :family))
             (actual (caddr (selector-font-simulate-data specs)))
             (requested (selector-get specs :style))
             (style (winui-font-matched-style specs actual (selected-styles specs family))))
        (if (and style (or (== requested "") (== requested style)))
            (string-append family "  " (winui-font-label style "font-style"))
            (string-append (translate "Substitute font:") " " actual)))))

(define-widget (winui-font-preview specs)
  (hlist (bold (text "Sample text")) // (text (winui-font-preview-caption specs)) >>>)
  ===
  (resize "622px" "136px"
    (scrollable
      (texmacs-output
        `(with "bg-color" "white"
           ,(with-global sample-text (winui-preview-text) (selector-font-demo-text specs)))
        '(style "generic")))))

(tm-widget ((font-selector specs global?) quit)
  (padded
    (horizontal
      (vertical
        (bold (text "Font family")) ===
        (resize "286px" "306px"
          (scrollable
            (refreshable "font-family-selector"
              (promise
                (menu-dynamic
                  (choice (selector-set specs :family answer)
                          (selected-families specs) (selector-get specs :family))))))))
      ///
      (tabs
        (tab (text "Style and size")
          (padded
            (horizontal
              (refreshable "font-style-selector"
                (promise (menu-dynamic (dynamic (winui-font-styles specs)))))
              ///
              (vertical
                (bold (text "Font size")) ===
                (resize "82px" "264px"
                  (scrollable
                    (refreshable "font-size-selector"
                      (choice (selector-set specs :size answer)
                              (font-default-sizes) (selector-get specs :size)))))))))
        (tab (text "Filters")
          (padded
            (refreshable "winui-font-filters"
              (promise (menu-dynamic (dynamic (font-properties-selector* specs)))))))))
    ===
    (refreshable "font-selector-demo"
      (promise (menu-dynamic (dynamic (winui-font-preview specs)))))
    (refreshable "font-customized-selector"
      (promise (menu-dynamic (dynamic (font-customized-selector specs)))))
    ===
    (explicit-buttons
      (hlist
        (enum (begin (set-font-sample-kind answer) (refresh-now "font-selector-demo"))
              winui-font-samples (get-font-sample-kind) "10em")
        >>>
        (assuming (not (selector-customize?))
          ("Advanced" (dialogue-window (font-customization-dialog specs) noop "Advanced font selector"))
          // //)
        ("Import" (choose-file font-import "Import font" "")) // //
        (if global?
            ("Reset" (selector-restore specs global?) (refresh-now "winui-font-filters")) // //
            ("Ok" (quit (selector-get-changes specs get-init))))
        (if (not global?)
            ("Ok" (quit (selector-get-changes specs get-env))))))))
