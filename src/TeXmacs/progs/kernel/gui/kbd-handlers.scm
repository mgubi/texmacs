
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; MODULE      : kbd-handlers.scm
;; DESCRIPTION : Default keyboard handlers
;; COPYRIGHT   : (C) 2010  Joris van der Hoeven
;;
;; This software falls under the GNU general public license version 3 or later.
;; It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
;; in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(texmacs-module (kernel gui kbd-handlers)
  (:use (kernel texmacs tm-define)))

(tm-define ShiftMask     256)
(tm-define LockMask      512)
(tm-define ControlMask  1024)
(tm-define Mod1Mask     2048)
(tm-define Mod2Mask     4096)
(tm-define Mod3Mask     8192)
(tm-define Mod4Mask    16384)
(tm-define Mod5Mask    32768)

(tm-define (keyboard-press key time)
  (key-press key))

(tm-define (keyboard-focus has-focus? time)
  (noop))

(tm-define (mouse-event key x y mods time data)
  ;;(display* "mouse-event " key ", " x ", " y ", " mods ", " time ", " data "\n")
  (mouse-any key x y mods (+ time 0.0) data))

(tm-define (mouse-drop-event x y obj)
  ;;(display* "mouse-drop-event " x ", " y ", " (tm->stree obj) "\n")
  ;; (a drop which gives nothing is not an editing step)
  (with t (dropped-object obj)
    (when (!= (tm->stree t) "") (insert t))))

(tm-define (dropped-text s)
  (:synopsis "The tree of the plain text @s (UTF-8) dropped on a document")
  ;; The interfaces give a dropped text (TMView, QTMWidget, the SDL drops
  ;; of Vue) to this function, which reads it as a pasted plain text is
  ;; read (verbatim-snippet): the lines become paragraphs, the tabs spaces,
  ;; and a dot accent, macron or breve of the text stays a character
  ;; (#866, #918), instead of the newline, tab and backspace of Cork.
  (convert s "verbatim-snippet" "texmacs-tree"))

(define (html-header-offset s key)
  ;; the number after @key in the header of an HTML of the Windows
  ;; clipboard (Version:, StartHTML:, EndHTML:...), or #f
  (with i (string-search-forwards key 0 s)
    (and (>= i 0)
         (let* ((b (+ i (string-length key)))
                (e (let loop ((e b))
                     (if (and (< e (string-length s))
                              (char-numeric? (string-ref s e)))
                         (loop (+ e 1)) e))))
           (string->number (substring s b e))))))

(define (dropped-html-source s)
  ;; the HTML of @s as the clipboard reads it (correct_buggy_paste and
  ;; correct_buggy_html_paste of post_convert.cpp): without the zeros at
  ;; its end, and without the header of the Windows clipboard
  (let* ((n (let loop ((n (string-length s)))
              (if (and (> n 0) (== (string-ref s (- n 1)) (integer->char 0)))
                  (loop (- n 1)) n)))
         (s (substring s 0 n)))
    (if (not (forall? (cut string-occurs? <> s)
                      '("Version:" "StartHTML:" "EndHTML:"
                        "StartFragment:" "EndFragment:")))
        s
        (let* ((b (or (html-header-offset s "StartHTML:") 0))
               (e (+ (or (html-header-offset s "EndHTML:") n) 1))
               (b (if (> b n) 0 b))
               (e (min e n)))
          (if (<= e b) s (substring s b e))))))

(define (dropped-html-simplify t)
  ;; default_with_simplify of post_convert.cpp, as a paste of HTML does:
  ;; the black color and the font series which the HTML gives everywhere
  (cond ((not (pair? t)) t)
        ((and (== (car t) 'with) (== (length t) 4)
              (== (cadr t) "color") (== (caddr t) "black"))
         (dropped-html-simplify (cadddr t)))
        ((or (in? (car t) '(document concat itemize enumerate description))
             (and (== (car t) 'with) (== (length t) 4)
                  (== (cadr t) "font-series")))
         (cons (car t) (map dropped-html-simplify (cdr t))))
        (else t)))

(tm-define (dropped-html s text)
  (:synopsis "The tree of the HTML @s (UTF-8) dropped on a document")
  ;; The interfaces give the HTML of a drop, from a web page or a word
  ;; processor, to this function, which reads it as a paste of the same
  ;; HTML (get_selection with the format "html-snippet", then
  ;; selection_paste): the links, emphasis, lists... are kept (#927).
  ;; The plain text @text of the drop is read by dropped-text when the
  ;; HTML gives nothing.
  (let* ((h (convert (dropped-html-source s) "html-snippet" "texmacs-tree"))
         (t (dropped-html-simplify (tree->stree h)))
         (t (if (and (func? t 'document 1) (!= (cadr t) "")) (cadr t) t)))
    (cond ((not (dropped-blank? t)) (stree->tree t))
          ((!= text "") (dropped-text text))
          (else (stree->tree "")))))

(define (dropped-blank? t)
  ;; an HTML which shows nothing: spaces, empty paragraphs, line breaks
  (cond ((string? t) (forall? char-whitespace? (string->list t)))
        ((pair? t)
         (or (in? (car t) '(next-line new-line line-break))
             (and (in? (car t) '(document concat))
                  (forall? dropped-blank? (cdr t)))))
        (else #f)))

(define (dropped-plain-mode?)
  ;; code, sessions and verbatim take the plain text of a drop: in code, as
  ;; a paste there imports the text (kbd-paste of prog-edit.scm), not the
  ;; HTML; in sessions and verbatim, where a paste reads the HTML, so that
  ;; a drop keeps the lines of the text too
  (or (in-prog?) (in-session?) (in-verbatim?)))

(define (dropped-plain-text html text)
  ;; the plain text of a drop, else the text of its HTML (UTF-8)
  (if (!= text "") text
      (convert (dropped-html html "") "texmacs-tree" "verbatim-snippet"
               (cons "texmacs->verbatim:encoding" "utf-8"))))

(tm-define (dropped-plain x)
  (:synopsis "The stree @x of a drop, its plain text read when it has no HTML")
  ;; (the Vue port gives a plain text as (dropped-html "" text), read when
  ;; the editor takes the drop: the handlers of mouse-drop-event which look
  ;; at the names of files, dropped-documents and ai-dropped-files, read it
  ;; as the other ports give it, the tree of dropped-text)
  ;; (only a text short enough to be names of files: absolute or relative,
  ;; one or several lines; the handlers act only when all are files which
  ;; exist, so that an ordinary text stays a text. A longer text is
  ;; converted once, by dropped-object: in Vue, a list of names dragged as
  ;; a text longer than this is inserted, where Qt opens them; files from
  ;; a file manager come as files, not as a text)
  (if (and (func? x 'dropped-html 2) (string? (cadr x)) (string? (caddr x))
           (dropped-blank? (cadr x))
           (<= (string-length (caddr x)) dropped-names-max))
      (tm->stree (dropped-text (caddr x)))
      x))

(define dropped-names-max 16384)

(tm-define (dropped-object obj)
  (:synopsis "The tree which the payload @obj of a drop inserts")
  ;; The interfaces give a drop with HTML as (dropped-html html text), the
  ;; UTF-8 of both: which one is read depends on the mode where it is
  ;; dropped, which the interface does not know (#927). Other drops are
  ;; already trees.
  (with t (tm->stree obj)
    (if (and (func? t 'dropped-html 2) (string? (cadr t)) (string? (caddr t)))
        (if (dropped-plain-mode?)
            (dropped-text (dropped-plain-text (cadr t) (caddr t)))
            (dropped-html (cadr t) (caddr t)))
        obj)))

(tm-define (kbd-insert s)
  (insert s))

;; The pre-edit waiting to be pressed, (key time), and the end of a pre-edit
;; ("pre-edit:") which it superseded and which is pressed just before it.
(define delayed-keyboard-pending #f)
(define delayed-keyboard-end #f)
(define delayed-keyboard-serial 0)

(define (pre-edit-end? x)
  ;; the empty pre-edit which ends a composition ("pre-edit:")
  (with s (substring x 9 (string-length x))
    (or (== s "")
        (and (string-ends? s ":")
             (string->number (substring s 0 (- (string-length s) 1)))
             #t))))

(define (delayed-keyboard-flush)
  ;; press the pending pre-edit now, after the end it superseded; its
  ;; delayed command stops at its next poll
  (let ((pending delayed-keyboard-pending) (end delayed-keyboard-end))
    (set! delayed-keyboard-pending #f)
    (set! delayed-keyboard-end #f)
    (when pending
      (set! delayed-keyboard-serial (+ delayed-keyboard-serial 1))
      (if (and end (not (pre-edit-end? (car pending))))
          (keyboard-press (car end) (cadr end)))
      (keyboard-press (car pending) (cadr pending)))))

(tm-define (delayed-keyboard-press x t)
  (:synopsis "Press the pre-edit @x once the user has been idle for 100 ms")
  ;; Only the last pre-edit is pressed: the command of an earlier one which
  ;; has not run yet stops at its next poll. The pre-edits are numbered,
  ;; since several can come at the same time @t: a dead key typed after
  ;; another one ends the first pre-edit and starts the next one in the
  ;; same event (#870).
  ;; The end of a pre-edit is never skipped, since it resets the state of
  ;; the editor (pre_edit_skip, edit_keyboard.cpp): when a newer pre-edit
  ;; comes, the end is pressed just before it. A committed key flushes
  ;; them first (committed-keyboard-press).
  (set! delayed-keyboard-serial (+ delayed-keyboard-serial 1))
  (if (pre-edit-end? x) (set! delayed-keyboard-end (list x t)))
  (set! delayed-keyboard-pending (list x t))
  (with serial delayed-keyboard-serial
    (delayed
      (:while (== serial delayed-keyboard-serial))
      (:idle 100)
      (delayed-keyboard-flush))))

(tm-define (committed-keyboard-press key t)
  (:synopsis "Press the key @key, which is not a pre-edit, at once")
  ;; The pending pre-edits are pressed first, so that the key is read in
  ;; the state they leave, as when the user types slowly (#955). Else a key
  ;; typed less than 100 ms after the end of the pre-edit of an accent
  ;; inserted at once (math) was still read as its commit: a letter
  ;; composed after a dead caron was lost, the commit of a second dead
  ;; tilde dropped. The order of the interfaces is kept: the end of a
  ;; pre-edit comes after the commit in Qt, before it in Cocoa and SDL.
  (delayed-keyboard-flush)
  (keyboard-press key t))
