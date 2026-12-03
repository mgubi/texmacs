;; WinUI presentation of the local and document paragraph formatters.
;; Loaded in (generic format-widgets), which owns the document edits and reset.
;; Distributed under the GNU General Public License, version 3 or later.

(define (winui-paragraph-field get set var options)
  (if (== var "par-mode")
      (let* ((labels (map (lambda (val) (string-append val "::paragraph")) options))
             (display-values (map cons options labels))
             (raw-values (map cons labels options)))
        (menu-dynamic
          (enum (set var (or (assoc-ref raw-values answer) answer))
                labels (or (assoc-ref display-values (get var)) (get var)) "12em")))
      (menu-dynamic
        (enum (set var answer) (cons-new (get var) options) (get var) "12em"))))

(define-widget (winui-paragraph-common get set local?)
  (bold (text "Alignment and indentation"))
  ===
  (aligned
    (item (text "Paragraph alignment:")
      (dynamic (winui-paragraph-field get set "par-mode"
                 '("left" "center" "right" "justify"))))
    (item (text "First indentation:")
      (dynamic (winui-paragraph-field get set "par-first"
                 '("0tab" "1tab" "-1tab" ""))))
    (assuming local?
      (item (text "Left margin:")
        (dynamic (winui-paragraph-field get set "par-left" '("0tab" "1tab" "2tab" ""))))
      (item (text "Right margin:")
        (dynamic (winui-paragraph-field get set "par-right" '("0tab" "1tab" "2tab" ""))))))
  === ===
  (bold (text "Paragraph spacing"))
  ===
  (aligned
    (item (text "Line spacing:")
      (dynamic (winui-paragraph-field get set "par-sep" '("0fn" "0.2fn" "0.5fn" "1fn" ""))))
    (item (text "Space between paragraphs:")
      (dynamic (winui-paragraph-field get set "par-par-sep"
                 '("0fn" "0.3333fn" "0.5fn" "0.6666fn" "1fn" "0.5fns" ""))))))

(define-widget (winui-paragraph-flow get set)
  (bold (text "Columns::paragraph"))
  ===
  (refreshable "paragraph-formatter-columns-sep"
    (aligned
      (item (text "Number of columns:")
        (enum (begin (set "par-columns" answer)
                     (refresh-now "paragraph-formatter-columns-sep"))
              '("1" "2" "3" "4" "5" "6") (get "par-columns") "12em"))
      (item (if (!= (get "par-columns") "1") (text "Column separation:"))
        (if (!= (get "par-columns") "1")
          (dynamic (winui-paragraph-field get set "par-columns-sep" '("1fn" "2fn" "3fn" "")))))))
  === ===
  (bold (text "Line layout"))
  ===
  (aligned
    (item (text "Line breaking:")
      (dynamic (winui-paragraph-field get set "par-hyphen" '("normal" "professional"))))
    (item (text "CJK punctuation spacing:")
      (dynamic (winui-paragraph-field get set "par-spacing"
                 '("plain" "quanjiao" "banjiao" "hangmobanjiao" "kaiming"))))
    (item (text "Extra interline space:")
      (dynamic (winui-paragraph-field get set "par-line-sep"
                 '("0fn" "0.025fns" "0.05fns" "0.1fns" "0.2fns" "0.5fns" "1fns" ""))))
    (item (text "Minimal line separation:")
      (dynamic (winui-paragraph-field get set "par-ver-sep"
                 '("0fn" "0.1fn" "0.2fn" "0.5fn" "1fn" ""))))
    (item (text "Horizontal collapse distance:")
      (dynamic (winui-paragraph-field get set "par-hor-sep"
                 '("0.1fn" "0.2fn" "0.5fn" "1fn" "2fn" "5fn" "10fn" "100fn" ""))))))

(define-widget (winui-paragraph-typography get set)
  (bold (text "Word and character spacing"))
  ===
  (aligned
    (item (text "Space stretchability:")
      (dynamic (winui-paragraph-field get set "par-flexibility" '("1" "2" "4" "1000" ""))))
    (item (text "Intercharacter stretching:")
      (dynamic (winui-paragraph-field get set "par-kerning-stretch"
                 '("auto" "tolerant" "0" "0.02" "0.05" "0.1" "0.2" "0.5" "1" ""))))
    (item (text "Intercharacter compression:")
      (dynamic (winui-paragraph-field get set "par-kerning-reduce"
                 '("auto" "0" "0.01" "0.02" "0.03" "0.05" "0.1" "0.2" "")))))
  === ===
  (bold (text "Glyph shape and margins"))
  ===
  (aligned
    (item (text "Character expansion:")
      (dynamic (winui-paragraph-field get set "par-expansion"
                 '("auto" "tolerant" "0" "0.01" "0.02" "0.05" "0.1" "0.2" ""))))
    (item (text "Character contraction:")
      (dynamic (winui-paragraph-field get set "par-contraction"
                 '("auto" "tolerant" "0" "0.01" "0.02" "0.05" "0.1" "0.2" ""))))
    (meti (text "Use margin kerning (protrusion)")
      (toggle (set "par-kerning-margin" (if answer "true" "false"))
              (== (get "par-kerning-margin") "true")))))

(tm-widget ((paragraph-formatter old new fun u flag?) quit)
  (let ((get (lambda (var) (ahash-ref new var)))
        (set (lambda (var val) (change var val old new fun u))))
    (padded
      (refreshable "paragraph-formatter"
        (tabs
          (tab (text "Common settings")
            (padded (dynamic (winui-paragraph-common get set (not flag?)))))
          (tab (text "Columns and line breaks")
            (padded (dynamic (winui-paragraph-flow get set))))
          (tab (text "Advanced")
            (padded (dynamic (winui-paragraph-typography get set))))))
      (assuming flag?
        === ===
        (explicit-buttons
          (hlist >>>
            ("Reset"
             (apply init-default paragraph-parameters)
             (with t (get-init-table paragraph-parameters)
               (for (key (map car (ahash-table->list t)))
                 (ahash-set! old key (ahash-ref t key))
                 (ahash-set! new key (ahash-ref t key))))
             (refresh-now "paragraph-formatter"))))))))
