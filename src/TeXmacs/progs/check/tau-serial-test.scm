;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; MODULE      : tau-serial-test.scm
;; DESCRIPTION : tests of what the core of Tau says to the page
;; COPYRIGHT   : (C) 2026  Massimiliano Gubinelli
;;
;; This software falls under the GNU general public license version 3 or later.
;; It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
;; in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; The tests cover the messages which Scheme writes for the page of Tau
;; (docs/tau-design.md, "The protocol"):
;;
;;   - kernel/gui/menu-serial.scm: the JSON of a menu, the outbox;
;;   - kernel/gui/tau-json.scm: the writer of JSON;
;;   - kernel/gui/tau-turn.scm: the state of the buffers and the places,
;;     the bars which are shown, the parts of the interface.
;;
;; The numbers of the actions and of the submenus depend on what was
;; described before: they are replaced by N in the strings compared.
;; Only in Tau (gui-version "tau"): elsewhere the suite checks nothing.

(texmacs-module (check tau-serial-test)
  (:use (check check-lib) (kernel gui tau-json) (kernel gui menu-serial)
        (kernel gui tau-turn)))

(define (tau?) (== (gui-version) "tau"))

(define (numbers->N s)
  "@s with the numbers of the actions and of the contents as N"
  (with r s
    (for (key '("\"action\":" "\"contents\":" "\"number\":"))
      (set! r (string-replace-numbers r key)))
    r))

(define (string-replace-numbers s key)
  (let loop ((s s) (acc ""))
    (with i (string-search-forwards key 0 s)
      (if (< i 0) (string-append acc s)
          (let* ((j (+ i (string-length key)))
                 (k (let skip ((k j))
                      (if (and (< k (string-length s))
                               (char-numeric? (string-ref s k)))
                          (skip (+ k 1)) k))))
            (loop (substring s k (string-length s))
                  (string-append acc (substring s 0 j) "N")))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; JSON
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (test-json)
  (check-group "JSON")
  (check= (json-write "a\"b\\c\nd") "\"a\\\"b\\\\c\\nd\"")
  (check= (json-write 3) "3")
  (check= (json-write 1/2) "0.5")
  (check= (json-write #t) "true")
  (check= (json-write 'sym) "\"sym\"")
  (check= (json-write #(1 "x" #f)) "[1,\"x\",false]")
  (check= (json-write '((a . 1) (b . #()))) "{\"a\":1,\"b\":[]}")
  (check= (json-write (list (tree 'x))) "null"))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Menus and the outbox
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define test-menu
  '(vertical ("Hello" (noop)) --- (-> "Sub" ("X" (noop)))))

(define (test-menus)
  (check-group "menus")
  (check= (numbers->N (tau-serialize-part "tau-test" test-menu))
          (string-append
           "{\"items\":[{\"kind\":\"vertical\",\"items\":["
           "{\"kind\":\"entry\",\"label\":\"Hello\",\"shortcut\":\"\","
           "\"check\":\"\",\"enabled\":true,\"action\":N},"
           "{\"kind\":\"separator\"},"
           "{\"kind\":\"submenu\",\"pull\":\"right\",\"label\":\"Sub\","
           "\"enabled\":true,\"contents\":N}]}]}"))
  ;; a balloon: a text is the help
  (check= (numbers->N
           (tau-serialize-part "tau-test"
             '((balloon "Plain" "A help") (noop))))
          (string-append
           "{\"items\":[{\"kind\":\"entry\",\"label\":\"Plain\","
           "\"shortcut\":\"\",\"check\":\"\",\"enabled\":true,"
           "\"help\":\"A help\",\"action\":N}]}"))
  ;; (a symbol: its help is the text; the picture of the core is its balloon
  ;; only in a page, which has the pictures)
  (with r (tau-serialize-part "tau-test" '(symbol "<alpha>"))
    (check-true (>= (string-search-forwards "\"help\":" 0 r) 0))
    (check-true (< (string-search-forwards "\"tip\":" 0 r) 0)))
  ;; (what waits is said once, then nothing)
  (tau-outbox)
  (tau-post "visible" "tau-test" '((visible . #t)))
  (check= (tau-outbox)
          "{\"msgs\":[{\"t\":\"visible\",\"part\":\"tau-test\",\"visible\":true}]}")
  (check= (tau-outbox) ""))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The state of the buffers, the bars, the parts
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (assoc-ref l k) (and-with p (assoc k l) (cdr p)))

(define (test-state)
  (check-group "buffers and places")
  (let* ((st (tau-state))
         (bufs (vector->list (assoc-ref st 'buffers)))
         (wins (vector->list (assoc-ref st 'windows)))
         (cur (url->string (current-buffer))))
    (check-true (string? (assoc-ref st 'bars)))
    ;; the current buffer, at a place, with the number of its view
    (check-true (list-or (map (lambda (b) (== (assoc-ref b 'name) cur)) bufs)))
    (check-true (list-or (map (lambda (w) (== (assoc-ref w 'buffer) cur)) wins)))
    (check-true (list-and (map (lambda (w) (integer? (assoc-ref w 'view))) wins)))
    (check-true (list-and (map (lambda (b) (boolean? (assoc-ref b 'modified)))
                               bufs))))
  ;; said only when it changed
  (tau-outbox)
  (tau-state-changed)
  (tau-outbox)
  (tau-state-changed)
  (check= (tau-outbox) ""))

(define (test-visible)
  (check-group "bars")
  (tau-outbox)
  (with old (tau-get-visible "icons-1")
    (check-true old)
    (check-false (tau-get-visible "side-0"))
    (tau-set-visible "icons-1" #f)
    (check-false (tau-get-visible "icons-1"))
    (check= (tau-outbox)
            "{\"msgs\":[{\"t\":\"visible\",\"part\":\"icons-1\",\"visible\":false}]}")
    (tau-set-visible "icons-1" old)
    (tau-outbox))
  (check= (tau-part-name -1) "menu")
  (check= (tau-part-name 2) "icons-2")
  (check= (tau-part-name 11) "side-1")
  (check= (tau-part-name 23) "bottom-3"))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The windows of Scheme, shown by the page as dialogs
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (has? what s)
  (>= (string-search-forwards what 0 s) 0))

(define (test-windows)
  ;; a window made of a menu (alt-window-create-quit, as the font inspector
  ;; and the documentation window) is a dialog of the page, whose field is
  ;; made once; the user closing it runs the command of the window, which
  ;; deletes it, and its field ends
  (check-group "windows of Scheme")
  (let* ((old (current-buffer))
         (u (string->url "tmfs://aux/tau-serial-window"))
         (quit? #f)
         (win (alt-window-handle)))
    (tau-outbox)
    (window-build win
      (lambda ()
        (let* ((menu `(vertical (text "w")
                                (texmacs-input
                                 ,(lambda () '(document "x"))
                                 ,(lambda () '(style "generic"))
                                 ,(lambda () u))))
               (wid (make-menu-widget menu 0))
               (quit (object->command
                      (lambda () (set! quit? #t) (alt-window-delete win)))))
          (alt-window-create-quit win wid "tau-serial window" quit))))
    (alt-window-show win)
    (with s (tau-outbox)
      (check-true (has? "\"t\":\"dialog\"" s))
      (check-true (has? "\"title\":\"tau-serial window\"" s))
      (check-true (has? "\"kind\":\"view\"" s)))
    (check-true (buffer-exists? u))
    (check= (length (buffer->views u)) 1)
    (check= (alt-window-search u) (list win))
    (with-global exec-delayed (lambda (c) (c))
      (tau-dialog-closed win))
    (check-true quit?)
    (check-false (buffer-exists? u))
    (check= (alt-window-search u) '())
    (check-true (has? "\"t\":\"close\"" (tau-outbox)))
    (check-restore-buffer old)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The clipboard: what is copied is text and HTML, which carries the document
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (json-field s name)
  ;; the string of the field @name in the JSON @s (without escapes)
  (let* ((key (string-append "\"" name "\":\""))
         (i (string-search-forwards key 0 s)))
    (and (>= i 0)
         (let loop ((j (+ i (string-length key))) (r '()))
           (cond ((>= j (string-length s)) #f)
                 ((char=? (string-ref s j) #\\)
                  (loop (+ j 2) (cons (string-ref s (+ j 1)) r)))
                 ((char=? (string-ref s j) #\") (list->string (reverse r)))
                 (else (loop (+ j 1) (cons (string-ref s j) r))))))))

(define (test-clipboard)
  (check-group "the clipboard")
  (let* ((t (stree->tree '(concat "a " (strong "b<c>") " 100% & \"d\"")))
         (tm (convert t "texmacs-tree" "texmacs-snippet")))
    (tau-outbox)
    ;; (what the core copies: format, content, mode, language)
    (tau-clipboard-post (tree 'tuple "texmacs" t "text" "english")
                        "a b<c> 100% & \"d\"")
    (let* ((s (tau-outbox))
           (html (json-field s "html")))
      (check-true (has? "\"t\":\"clipboard\"" s))
      (check= (json-field s "text") "a b<c> 100% & \"d\"")
      (check-true (string? html))
      (when (string? html)
        ;; the HTML of TeXmacs for other programs
        (check-true (or (has? "<strong" html) (has? "<b>" html)))
        ;; and the document, as it was, for Tau
        (check= (tau-paste-convert "a b<c> 100% & \"d\"" html) tm))))
  ;; HTML of another program is converted, text is text
  (with r (tau-paste-convert "x" "<b>x</b>")
    (check-true (or (has? "strong" r) (has? "bold" r))))
  (with r (tau-paste-convert "x" "")
    (check-false (or (has? "strong" r) (has? "bold" r)))))

(define (run-group thunk)
  (catch #t thunk
    (lambda err
      (check-report #f "the group ended by an error" (object->string err)))))

(tm-define (tau-serial-test-failures)
  (check-suite "tau-serial")
  (when (tau?)
    (run-group test-json)
    (run-group test-menus)
    (run-group test-state)
    (run-group test-visible)
    (run-group test-windows)
    (run-group test-clipboard))
  (check-end))
