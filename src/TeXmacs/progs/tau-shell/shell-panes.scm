
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; MODULE      : shell-panes.scm
;; DESCRIPTION : the panes and the tabs of the shell of Tau
;; COPYRIGHT   : (C) 2026  Massimiliano Gubinelli
;;
;; This software falls under the GNU general public license version 3 or later.
;; It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
;; in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; The windows of the core (View -> New window) are panes of the one
;; window of the shell, side by side with a line between them which is
;; dragged, as in the page: each has a view (a canvas of
;; src/Tau/tau_shell_view.cpp), and the bars are those of the view which
;; has the keyboard, as the core says them. The main place is the first.
;;
;; The documents are tabs over the view: the one which is shown is
;; pressed, a click shows another one, the cross closes one (the core asks
;; first when it is not saved). One document: no tabs. They are in the
;; place of the fourth icon bar (the icons of the user), just above the
;; view, which the core seldom uses.

(texmacs-module (tau-shell shell-panes)
  (:use (tau-shell shell-menus)))

(define panes (make-ahash-table)) ; number of a place -> its canvas
(define pane-order '())           ; the places, from left to right
(define main-place 0)
(define current-place 0)          ; the one which has the keyboard
(define the-view #f)              ; the canvas of the main place
(define last-buffers #f)          ; the documents and the places, as last told

(define (same-view? a b)
  (and a b (== (shell-view-serial a) (shell-view-serial b))))

(define (current-view)
  (or (ahash-ref panes current-place) the-view))

(define (current-changed)
  (shell-current-view! (current-view)))

(define-public (current-view-number)
  "The number of the view of the core which has the keyboard, or 0"
  (or (and-with v (current-view) (shell-view-number v)) 0))

(define (show-panes)
  (let ((w #f))
    (for (place pane-order)
      (and-with v (ahash-ref panes place)
        (set! w (if w (widget-hsplit w v) v))))
    (when w (shell-frame-set "main" w))
    (current-changed)
    (shell-focus-view)))

(tm-define (shell-start v)
  ;; the canvas which the window was made with, which it shows
  (set! the-view v)
  (current-changed))

(tm-define (shell-place-view place)
  ;; the canvas of the pane of a place of the core, made when the place is
  ;; new: the first takes the canvas which the window shows
  (or (ahash-ref panes place)
      (let ((shown? #t) (v #f))
        (if (and (== main-place 0) the-view)
            (begin
              (set! main-place place)
              (set! current-place place)
              (set! v the-view))
            (begin
              (set! v (shell-view-new 0 #f #t 0 0))
              (set! shown? #f)
              (when (== main-place 0)
                ;; (all the panes went: this one is the first again)
                (set! main-place place)
                (set! current-place place)
                (set! the-view v))))
        (ahash-set! panes place v)
        (set! pane-order (append pane-order (list place)))
        ;; (a new pane takes the keyboard, as in the page: the core made its
        ;; window the current one)
        (when (not shown?) (set! current-place place))
        (current-changed)
        (when (or (> (length pane-order) 1) (not shown?)) (show-panes))
        (when (and (not shown?) last-buffers) (set-tabs last-buffers))
        v)))

(define (drop-panes desc)
  ;; the places which the core has no more
  (let* ((places (map (lambda (w) (jnum w 'window)) (jlist desc 'windows)))
         (kept (list-filter pane-order (lambda (p) (in? p places))))
         (gone (list-filter pane-order (lambda (p) (not (in? p places))))))
    (when (nnull? gone)
      (for (place gone)
        (when (same-view? (ahash-ref panes place) the-view) (set! the-view #f))
        (ahash-remove! panes place))
      (set! pane-order kept)
      (if (null? kept)
          ;; (the places which come next start again; the window keeps
          ;; showing what it showed until then)
          (begin
            (set! main-place 0)
            (set! current-place 0)
            (current-changed))
          (let ((first (ahash-ref panes (car kept))))
            (when (and (not the-view) first)
              (set! the-view first)
              (set! main-place (car kept)))
            (when (not (in? current-place kept))
              (set! current-place (car kept)))
            (show-panes))))))

(define (buffer-command what place name)
  (object->command
    (lambda args
      (shell-say* "buffer " what " " place " " (shell-escape name)))))

(define (times-button cmd)
  (widget-menu-button (widget-text "<times>" widget-style-grey
                                   (color "black") #f)
                      cmd "" "" 0))

(define (set-tabs desc)
  (when (nnull? (jlist desc 'windows))
    (set-tabs* desc)))

(define (set-tabs* desc)
  (let* ((windows (jlist desc 'windows))
         (buffers (jlist desc 'buffers))
         (win (or (list-find windows
                             (lambda (w) (== (jnum w 'window) current-place)))
                  (car windows)))
         (place (jnum win 'window))
         (l '()))
    (when (> (length buffers) 1)
      (for (b buffers)
        (let* ((current? (== (jstr b 'name) (jstr win 'buffer)))
               (title (string-append (jtext b 'title)
                                     (if (jtruth b 'modified) " *" "")))
               (st (logior widget-style-button
                           (if current? widget-style-pressed 0)))
               ;; (the one which the current pane shows: in bold and in
               ;; blue, the others in grey; the whole name of its file
               ;; when the pointer rests)
               (label (widget-text title (if current? widget-style-bold 0)
                                   (color (if current? "#0040a0" "#606060"))
                                   #f))
               (tab (widget-menu-button
                     label (buffer-command "switch" place (jstr b 'name))
                     "" "" st)))
          (set! l (append l
                          (list (widget-balloon
                                 tab (widget-text (jtext b 'name) 0
                                                  (color "black") #f))
                                (times-button
                                 (buffer-command "close" place (jstr b 'name)))
                                (widget-glue #f #f (* 6 256) 0)))))))
    (when (> (length windows) 1)
      ;; more than one pane: each can be closed
      (set! l (append l (list (widget-glue #t #f 0 0))))
      (with nr 0
        (for (p pane-order)
          (set! nr (+ nr 1))
          (set! l (append l
                          (list (widget-text
                                 (string-append "Pane " (number->string nr))
                                 (if (== p current-place)
                                     widget-style-bold widget-style-grey)
                                 (color "black") #f)
                                (times-button
                                 (buffer-command "close-window" p "-"))
                                (widget-glue #f #f (* 8 256) 0)))))))
    (when (nnull? l)
      (when (<= (length windows) 1)
        (set! l (append l (list (widget-glue #t #f 0 0)))))
      (shell-frame-set "icons-3" (widget-hmenu l)))
    (shell-frame-visible "icons-3" (nnull? l))))

(define-public (set-buffers desc)
  "The documents and the places of the core"
  (with windows (jlist desc 'windows)
    (when (nnull? windows)
      (drop-panes desc)
      (set! last-buffers desc)
      (set-tabs desc)
      ;; the title of the window: the document of the pane with the keyboard
      (for (w windows)
        (when (== (jnum w 'window) current-place)
          (for (b (jlist desc 'buffers))
            (when (== (jstr b 'name) (jstr w 'buffer))
              (shell-title (string-append (jtext b 'title)
                                          (if (jtruth b 'modified)
                                              " * - Tau" " - Tau"))))))))))

(tm-define (shell-view-focused serial)
  ;; a canvas got the keyboard: its place is the current one, whose
  ;; documents the tabs show
  (for (place pane-order)
    (and-with v (ahash-ref panes place)
      (when (and (== (shell-view-serial v) serial) (!= place current-place))
        (set! current-place place)
        (current-changed)
        (when last-buffers (set-tabs last-buffers))))))
