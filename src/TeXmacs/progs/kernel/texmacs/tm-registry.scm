
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; MODULE      : tm-registry.scm
;; DESCRIPTION : the places, the views shown there and their history
;; COPYRIGHT   : (C) 2026  Massimiliano Gubinelli
;;
;; This software falls under the GNU general public license version 3 or later.
;; It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
;; in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; The registry of the buffers and of their views (Texmacs/Data) keeps the
;; objects, the buffers and the views with their editors, and finds them
;; from their names; what is kept about them, and the rules, are here
;; (docs/tau-design.md, stage K).
;;
;; A view is shown at a place, a number (Texmacs/tm_window.hpp): a pane of
;; the page (1, 2, 3...), or a field of a dialog (-1, -2...), which is not
;; in the list of the places. Scheme names a place tmfs://place/N.

(texmacs-module (kernel texmacs tm-registry))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The places
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define last-place 0)
(define last-embedded-place 0)
(define places '())                     ; the panes, in the order of creation
(define place-zooms (make-ahash-table)) ; of each place, panes and fields
(define place-properties (make-ahash-table))

(tm-define (place-number->url place)
  (:synopsis "The url of the place @place (as place_url, tm_window.hpp)")
  (if (== place 0) (url-none)
      (string->url (string-append "tmfs://place/" (number->string place)))))

(tm-define (place-url->number u)
  (:synopsis "The number of the place @u, or 0")
  (let ((s (url->string u)))
    (if (not (string-starts? s "tmfs://place/")) 0
        (let ((n (string->number (substring s 13 (string-length s)))))
          (if (and (integer? n) (place? n)) n 0)))))

(tm-define (place-new embedded? zoom)
  (:synopsis "A new place, a pane or a field of a dialog, at the zoom @zoom")
  (let ((place (if embedded?
                   (begin (set! last-embedded-place (- last-embedded-place 1))
                          last-embedded-place)
                   (begin (set! last-place (+ last-place 1))
                          last-place))))
    (when (not embedded?) (set! places (append places (list place))))
    (ahash-set! place-zooms place zoom)
    place))

(tm-define (place-delete place)
  (:synopsis "The place @place is no longer")
  (set! places (list-filter places (lambda (p) (!= p place))))
  (ahash-remove! place-zooms place)
  (ahash-remove! place-properties place))

(tm-define (place? place)
  (:synopsis "Whether the number @place is that of a place")
  (and (!= place 0) (ahash-ref place-zooms place) #t))

(tm-define (place-zoom place)
  (:synopsis "The zoom of the place @place")
  (or (ahash-ref place-zooms place) 1.0))

(tm-define (place-set-zoom place zoom)
  (:synopsis "Set the zoom of the place @place")
  (when (place? place) (ahash-set! place-zooms place zoom)))

(define (normal-zoom zoom)
  ;; the zoom whose inverse is a whole number of 320ths (normal_zoom,
  ;; Graphics/Renderer/renderer.cpp), so that the shrinking is exact
  (/ 320.0 (ceiling (- (/ 320.0 zoom) 0.01))))

(tm-define (place-zoom-bounded zoom old far)
  (:synopsis "The zoom @zoom as it can be applied to a view")
  ;; between 0.04 and 25, rounded; @old: the zoom of the view, @far: its
  ;; farthest extent (0 when not known). The coordinates of a view are those
  ;; of the document times the magnification, in 32 bits: in a long document
  ;; (a full manual) a large zoom made them overflow far from its start, and
  ;; the view, the scrolls and the drawing went wrong. The extents grow as
  ;; the zoom: they stay below 2^30 (half of the limit, for the sums of two
  ;; coordinates)
  (let ((z (normal-zoom (max 0.04 (min 25.0 zoom)))))
    (if (and (> old 0.0) (> far 0.0))
        (min z (/ (* old 1073741824.0) far))
        z)))

(tm-define (place-numbers)
  (:synopsis "The numbers of the panes, in the order of their creation")
  places)

(tm-define (place-list)
  (:synopsis "The panes, as urls")
  (map place-number->url places))

(tm-define (places-number)
  (:synopsis "The number of the panes")
  (length places))

;; what is kept for the current place
(tm-define (place-set-property what val)
  (:synopsis "Set the property @what of the current place to @val")
  (let ((place (place-url->number (current-place))))
    (when (!= place 0)
      (with t (or (ahash-ref place-properties place) (make-ahash-table))
        (ahash-set! t what val)
        (ahash-set! place-properties place t)))))

(tm-define (place-get-property what)
  (:synopsis "The property @what of the current place")
  (let* ((place (place-url->number (current-place)))
         (t (and (!= place 0) (ahash-ref place-properties place))))
    (and t (ahash-ref t what))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The history of the views
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; the views which were shown, the last one first
(define view-history '())

(define (same-url? u v) (== (url->string u) (url->string v)))

(define (history-without u)
  (list-filter view-history (lambda (v) (not (same-url? v u)))))

(tm-define (view-history-add u)
  (:synopsis "The view @u is shown: it is the most recent")
  (set! view-history (cons u (history-without u))))

(tm-define (view-history-remove u)
  (:synopsis "The view @u is no longer")
  (set! view-history (history-without u)))

(tm-define (view-list)
  (:synopsis "The views which were shown, the most recent first")
  view-history)

(tm-define (view-recent* name same? other? active? passive?)
  (:synopsis "The most recent view, of the buffer @name or not, shown or not")
  ;; same?: of the buffer @name; other?: of another buffer; active?: shown
  ;; at a place; passive?: shown nowhere
  (let loop ((l view-history))
    (if (null? l) (url-none)
        (let* ((v (car l))
               (b (view->buffer v)))
          (if (or (url-none? b)
                  (and same? (not (same-url? b name)))
                  (and other? (same-url? b name))
                  (and active? (url-none? (view->place-url v)))
                  (and passive? (not (url-none? (view->place-url v)))))
              (loop (cdr l))
              v)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The views of the buffers and the places which show them
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; The C++ keeps the views and does what is decided here: cpp-view-attach
;; shows a view at a place, cpp-view-detach takes it away, cpp-view-delete
;; destroys it, cpp-view-set-current makes it the current one.

(define (view-exists? v) (not (url-none? (view->buffer v))))

(define (view-place v)
  ;; the number of the place which shows the view @v, or 0
  (place-url->number (view->place-url v)))

(define (view-shown? v) (not (url-none? (view->place-url v))))

(define (current-view-of? v) (same-url? (current-view-url) v))

(define (first-view l pred?)
  (cond ((null? l) (url-none))
        ((pred? (car l)) (car l))
        (else (first-view (cdr l) pred?))))

(define (or-view . thunks)
  ;; the first view which the thunks give, or none
  (if (null? thunks) (url-none)
      (let ((v ((car thunks))))
        (if (url-none? v) (apply or-view (cdr thunks)) v))))

(tm-define (view-passive name)
  (:synopsis "A view of the buffer @name shown nowhere, made if needed")
  (if (not (cpp-buffer-insist name)) (url-none)
      (or-view (lambda () (first-view (buffer->views name)
                                      (lambda (v) (not (view-shown? v)))))
               (lambda () (view-new name)))))

(tm-define (view-recent name)
  (:synopsis "The most recent view of the buffer @name")
  ;; the current view if it is one, else a view shown at a place
  (let ((vs (buffer->views name)))
    (if (null? vs) (view-new name)
        (or-view (lambda ()
                   (with u (current-view-url)
                     (if (same-url? (view->buffer u) name) u (url-none))))
                 (lambda () (view-recent* name #t #f #t #f))
                 (lambda () (view-recent* name #t #f #f #f))
                 (lambda () (car vs))))))

(define (view-replacement u name)
  ;; what a place shows when its view @u of the buffer @name goes: a view of
  ;; the same buffer shown nowhere, else a view of another buffer shown
  ;; nowhere, else a new view of the most recent other buffer
  (or-view (lambda () (view-recent* name #t #f #f #t))
           (lambda () (first-view (buffer->views name)
                                  (lambda (v) (and (not (same-url? v u))
                                                   (not (view-shown? v))))))
           (lambda () (view-recent* name #f #t #f #t))
           (lambda ()
             (with ob (view->buffer (view-recent* name #f #t #f #f))
               (if (url-none? ob) ob (view-passive ob))))))

(tm-define (view-delete u)
  (:synopsis "The view @u goes; the place which showed it shows another view")
  (when (view-exists? u)
    (let ((name (view->buffer u))
          (place (view-place u)))
      ;; the place of an embedded editor (texmacs-input) goes with its
      ;; dialog and is deleted with its buffer: it is left alone
      (when (and (!= place 0) (not (buffer-in-field? name)))
        (with other (view-replacement u name)
          (if (url-none? other) (cpp-view-detach u)
              (place-set-view (place-number->url place) other
                              (or (current-view-of? u)
                                  (url-none? (current-view-url)))))))
      (let ((was-current? (current-view-of? u)))
        (cpp-view-delete u)
        (when was-current?
          (with other (or-view
                        (lambda () (view-recent* (url-none) #f #f #t #f))
                        (lambda () (view-recent* (url-none) #f #f #f #f)))
            (when (not (url-none? other))
              (cpp-view-set-current other))))))))

(tm-define (place-set-view win u focus?)
  (:synopsis "The place @win shows the view @u; with @focus?, it is current")
  (let ((place (place-url->number win)))
    (when (and (!= place 0) (view-exists? u) (!= (view-place u) place))
      (when (view-shown? u)
        (texmacs-error "place-set-view" "view shown at another place"))
      (let ((old (place->view win)))
        (when (not (url-none? old)) (cpp-view-detach old))
        (cpp-view-attach win u)
        (when (or focus? (same-url? (current-view-url) old))
          (cpp-view-set-current u))))))

(tm-define (switch-to-buffer name)
  (:synopsis "The current place shows the buffer @name, at its own zoom")
  (let ((u (view-passive name)))
    (when (and (view-exists? u) (!= (place-url->number (current-place)) 0))
      (place-set-view (current-place) u #t)
      (cpp-place-apply-zoom (view-place u)))))

(tm-define (place-set-buffer win name)
  (:synopsis "The place @win shows the buffer @name")
  (let ((old (place->view win)))
    (when (and (not (url-none? old))
               (not (same-url? (view->buffer old) name)))
      (place-set-view win (view-passive name) #f))))

(tm-define (place-focus win)
  (:synopsis "The view of the place @win becomes the current view")
  (when (not (same-url? win (current-place)))
    (let ((old (place->view win)))
      (when (not (url-none? old))
        (cpp-view-set-current old)))))

(define (buffer-view-to-focus name)
  (or-view (lambda () (view-recent* name #t #f #t #f))
           (lambda () (view-recent* name #t #f #f #f))
           (lambda () (with vs (buffer->views name)
                        (if (null? vs) (url-none) (car vs))))))

(tm-define (buffer-focus name)
  (:synopsis "The most recent view of the buffer @name becomes current")
  ;; preferably one shown at a place; #f if the buffer has no view
  (or (same-url? (view->buffer (current-view-url)) name)
      (with r (buffer-view-to-focus name)
        (and (not (url-none? r))
             (begin (cpp-view-set-current r) #t)))))

(tm-define (buffer-focus* name)
  (:synopsis "As buffer-focus, and the view gets the keyboard")
  (or (same-url? (view->buffer (current-view-url)) name)
      (with r (buffer-view-to-focus name)
        (and (not (url-none? r))
             (begin (cpp-view-take-focus r) #t)))))

(tm-define (open-buffer-in-place name doc geom)
  (:synopsis "A new place, which shows the buffer @name (made from @doc)")
  ;; the place is made at once, so that the commands which follow find the
  ;; buffer there, and the page shows it as it wants (@geom is not used)
  (when (not (buffer-exists? name)) (buffer-set name doc))
  (let ((win (place-number->url (cpp-place-new))))
    (place-set-view win (view-passive name) #t)
    win))

(tm-define (new-buffer)
  (:synopsis "A new buffer, shown at the current place")
  (with name (buffer-new)
    (switch-to-buffer name)
    name))

(tm-define (open-place-geometry geom)
  (:synopsis "A new place, which shows a new buffer")
  (open-buffer-in-place (buffer-new) '(document) geom))

(tm-define (open-place)
  (:synopsis "A new place, which shows a new buffer")
  (open-place-geometry ""))

(tm-define (clone-place)
  (:synopsis "A second place on the current buffer, at its cursor and zoom")
  (let* ((old (current-view-url))
         (old-place (place-url->number (current-place)))
         (place (cpp-place-new))
         (win (place-number->url place)))
    (when (!= old-place 0) (place-set-zoom place (place-zoom old-place)))
    (with u (view-passive (current-buffer-url))
      (place-set-view win u #t)
      (cpp-view-copy-cursor old u))))

(tm-define (buffer-kill name)
  (:synopsis "The buffer @name goes; the places which showed it show another")
  ;; a view in a dialog (a negative place, texmacs-input) goes with its
  ;; dialog and is not given another buffer (#775)
  (for-each
    (lambda (v)
      (let ((place (view-place v)))
        (when (> place 0)
          (with prev (or-view
                       (lambda () (view-recent* name #f #t #f #t))
                       (lambda ()
                         (with r (view-recent* name #f #t #f #f)
                           (if (url-none? r) r (view-new (view->buffer r))))))
            (when (not (url-none? prev))
              (place-set-view (place-number->url place) prev #f))))))
    (buffer->views name))
  (buffer-remove name))

(define (place-close win)
  ;; the view is kept: at least one is needed for buffer_modified
  (let ((place (place-url->number win)))
    (when (!= place 0)
      (with v (place->view win)
        (when (not (url-none? v)) (cpp-view-detach v)))
      (place-delete place))))

(tm-define (kill-place win)
  (:synopsis "The place @win goes; another one takes the keyboard")
  ;; the last place stays: the page has nothing else to show
  (with v (first-view (view-list)
                      (lambda (v)
                        (let ((w (view->place-url v)))
                          (and (not (url-none? w)) (not (same-url? w win))
                               (> (place-url->number w) 0)))))
    (when (not (url-none? v))
      (cpp-view-set-current v)
      (place-close win))))

(tm-define (kill-current-place-and-buffer)
  (:synopsis "The current place goes, and its buffer if shown nowhere else")
  (let* ((name (current-buffer-url))
         (win (current-place))
         (kill? (not (list-or (map (lambda (v)
                                     (not (same-url? (view->place-url v) win)))
                                   (buffer->views name))))))
    (when (> (places-number) 1)
      (kill-place win)
      (when kill? (buffer-remove name)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The life of the buffers
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; The C++ keeps the buffers: cpp-buffer-forget takes one away,
;; cpp-buffer-set-name renames it, its views keeping their numbers.

(tm-define (buffer-remove name)
  (:synopsis "The buffer @name goes, with its views")
  (when (buffer-exists? name)
    ;; (the programs which follow the buffer: language servers)
    (notify-buffer-closed (url->string name))
    (for-each view-delete (buffer->views name))
    ;; TeXmacs ends with its last buffer, unless it serves others
    (when (and (== (length (buffer-list)) 1) (== (cpp-servers-number) 0))
      (quit-TeXmacs))
    (cpp-buffer-forget name)))

(tm-define (buffer-rename name new-name)
  (:synopsis "The buffer @name is named @new-name")
  ;; a buffer which had the name @new-name goes
  (when (and (not (same-url? new-name name)) (buffer-exists? name))
    (buffer-kill new-name)
    (when (buffer-exists? name)
      (notify-buffer-closed (url->string name))
      (cpp-buffer-set-name name new-name)
      ;; (the page shows the names and the titles of the buffers, also when
      ;; the title stays the same: kernel/gui/tau-turn.scm)
      (buffer-set-title new-name
                        (buffer-propose-title (buffer-get-title new-name)
                                              new-name
                                              (buffer-get-body new-name))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Windows and openings
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; A window is a number: one which Scheme asks for (alt-window-handle) or a
;; dialog of the page (tau-dialog-new, menu-serial.scm). While a window is
;; built, it is the current opening, and the fields (texmacs-input) made then
;; are its own (#776): they edit their buffers in it once it is made
;; (alt-window-create-..., a dialog shown), and they go with it (the window
;; deleted, its build failed). The page shows the dialogs, and a window made
;; of a menu (make-menu-widget) as a dialog; the other windows only keep
;; their fields (Texmacs/Window/tm_window.cpp).

(define window-next 1)
(define current-opening 0)
(define opening-parents (make-ahash-table)) ;; window -> opening before it
(define windows-made (make-ahash-table))    ;; window -> #t once it is made
(define windows-ended (make-ahash-table))   ;; window -> #t once it is gone
(define window-menus (make-ahash-table))    ;; window -> its menu, if it has one
(define window-handles (make-ahash-table))  ;; window -> #t if alt-window-handle

(tm-define (window-new)
  (:synopsis "A number for a new window")
  (with win window-next
    (set! window-next (+ win 1))
    win))

(tm-define (opening-begin win)
  (:synopsis "The window @win is built: its opening is the current one")
  (ahash-set! opening-parents win current-opening)
  (set! current-opening win))

(define (opening-end win)
  ;; the window @win is built (or gone): the opening before it is current
  (when (== current-opening win)
    (set! current-opening (or (ahash-ref opening-parents win) 0)))
  (ahash-remove! opening-parents win))

(tm-define (window-handle-new)
  (:synopsis "A new window, whose opening is current until it is made")
  (with win (window-new)
    (ahash-set! window-handles win #t)
    (opening-begin win)
    win))

(tm-define (window-menu-only? menu)
  (:synopsis "Whether a widget of @menu is only the menu of a window")
  ;; while a window of alt-window-handle is built, a widget made of a menu
  ;; is that of the window: the page shows the menu (window-made), and the
  ;; widget is not made, nor the fields in it (they are made once, by the
  ;; description of the dialog)
  (and (ahash-ref window-handles current-opening)
       (begin (ahash-set! window-menus current-opening menu) #t)))

(tm-define (window-made win . opt)
  (:synopsis "The window @win is made: its fields are in it")
  ;; @opt: the title of a window made by Scheme (alt-window-create-...),
  ;; and the command which the closing of the window runs
  (ahash-set! windows-made win #t)
  (opening-end win)
  ;; a window made of a menu is shown by the page as a dialog
  (and-with menu (ahash-ref window-menus win)
    (when (pair? opt)
      (ahash-remove! window-menus win)
      (let* ((name (car opt))
             (quit (and (pair? (cdr opt)) (cadr opt)))
             (qui (lambda ()
                    (if quit (command-eval quit) (window-delete win)))))
        (tau-dialog-show win menu name qui)))))

(tm-define (window-hide win)
  (:synopsis "The window @win is hidden")
  ;; the page keeps nothing of a dialog it does not show: the window ends,
  ;; and who would show it again makes it again (the documentation window
  ;; does, apidoc-widgets.scm)
  (window-delete win))

(tm-define (window-end win)
  (:synopsis "The window @win is gone (deleted, or its build failed)")
  ;; its fields end with it, now, as when its widgets go in the other ports
  (for (place (ahash-table->list fields))
    (when (== (caddr (cdr place)) win)
      (field-close (car place))))
  (ahash-remove! windows-made win)
  (ahash-remove! window-menus win)
  (ahash-remove! window-handles win)
  (ahash-set! windows-ended win #t)
  (opening-end win))

(tm-define (window-has-fields? win)
  (:synopsis "Whether the window @win has fields (texmacs-input) which live")
  (nnull? (list-filter (ahash-table->list fields)
                       (lambda (place) (== (caddr (cdr place)) win)))))

(tm-define (window-delete win)
  (:synopsis "Delete the window @win (alt-window-delete)")
  (window-end win)
  (tau-dialog-close win))

(tm-define (opening-current)
  (:synopsis "The current opening (embedded-opening)")
  current-opening)

(tm-define (opening-set win)
  (:synopsis "Make @win the current opening; whether it still lives")
  (set! current-opening win)
  (or (== win 0) (not (ahash-ref windows-ended win))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The buffers edited in dialogs (texmacs-input, Texmacs/Window/tm_window.cpp)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; the fields which live: the place of each -> (name focus window), where
;; name is the buffer edited, focus the place which had the keyboard when
;; it was made, window its opening (0 for none)
(define fields (make-ahash-table))

(define (view-place-number v)
  ;; the number of the place of @v, also of a place which is no longer
  (let ((s (url->string (view->place-url v))))
    (if (not (string-starts? s "tmfs://place/")) 0
        (or (string->number (substring s 13 (string-length s))) 0))))

(tm-define (embedded-open name place foc)
  (:synopsis "A field at @place edits the buffer @name")
  (ahash-set! fields place (list name foc current-opening)))

(define (field-windows name)
  ;; the windows, made, of the fields which edit the buffer @name
  (let loop ((l (ahash-table->list fields)) (r '()))
    (cond ((null? l) (sort r <))
          ((and (same-url? (cadr (car l)) name)
                (ahash-ref windows-made (caddr (cdr (car l))))
                (nin? (caddr (cdr (car l))) r))
           (loop (cdr l) (cons (caddr (cdr (car l))) r)))
          (else (loop (cdr l) r)))))

(tm-define (buffer-in-field? name)
  (:synopsis "Whether a field of a dialog, a bar or a tool edits @name")
  (list-or (map (lambda (x) (same-url? (cadr x) name))
                (ahash-table->list fields))))

(tm-define (buffer-embedded? name)
  (:synopsis "Whether the buffer @name is edited in a window")
  (nnull? (field-windows name)))

(tm-define (alt-window-search name)
  (:synopsis "The windows in which the buffer @name is edited")
  (field-windows name))

(tm-define (embedded-view name)
  (:synopsis "The view of the buffer @name which a new field shows")
  ;; the view of a field made before with the same name (a texmacs-input
  ;; made again: an editor in a tool which is refreshed) is taken over, so
  ;; that its editor keeps its history; its former place goes with the
  ;; former widget (embedded-close). Otherwise a view of its own: the views
  ;; which Scheme made are left alone
  (with v (first-view (buffer->views name)
                      (lambda (v) (< (view-place-number v) 0)))
    (cond ((not (url-none? v)) (cpp-view-detach v) v)
          ((cpp-buffer-insist name) (view-new name))
          (else (url-none)))))

(define (field-close place)
  ;; the field at @place is gone: the keyboard goes back to the place which
  ;; opened it, or to any place, and its buffer is closed, unless a later
  ;; field took its view
  (and-with x (ahash-ref fields place)
    (ahash-remove! fields place)
    (let* ((name (car x))
           (v (first-view (buffer->views name)
                          (lambda (v) (== (view-place-number v) place))))
           (places (place-list))
           (foc (cadr x))
           (foc (if (or (url-none? foc)
                        (not (list-or (map (lambda (p) (same-url? p foc))
                                           places))))
                    (if (null? places) (url-none) (car places))
                    foc)))
      (when (and (not (url-none? foc))
                 (not (same-url? foc (place-number->url place))))
        (place-focus foc))
      (when (not (url-none? v))
        (cpp-view-detach v)
        (buffer-remove name))
      (place-delete place))))

(tm-define (embedded-close name place foc)
  (:synopsis "The widget of the field at @place, which edited @name, is gone")
  ;; (nothing when its window ended it before)
  (field-close place))
