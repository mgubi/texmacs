;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; MODULE      : editing-test.scm
;; DESCRIPTION : tests of editing in a buffer, without a window
;; COPYRIGHT   : (C) 2026  Massimiliano Gubinelli
;;
;; This software falls under the GNU general public license version 3 or later.
;; It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
;; in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; The suite drives TeXmacs the way a user or a plugin does: it opens
;; buffers, types, moves the cursor, selects, cuts and pastes, makes
;; structure, changes the environment, undoes and redoes, saves and exports,
;; all through the editing commands and without a window.
;;
;; Without a window, three things which the event loop does are missing,
;; and the suite does them itself (see edit-step):
;;
;;   - a key press or a menu action is wrapped in archive-state,
;;     start-editing and end-editing; the last one confirms the changes
;;     to the undo history, without which nothing can be undone and the
;;     buffer does not count as modified;
;;   - nothing typesets the buffer, so update-forced is called after each
;;     step (the environment at the cursor, get-env, needs it);
;;   - the changes are never applied to a view (apply_changes runs only for
;;     views with a window), so that the editor keeps believing that the
;;     tree has changed since the last typesetting, and the cursor
;;     movements which go through the boxes (go-left, go-right, go-up,
;;     go-down, go-start-line, go-end-line, kbd-left...) do nothing. They
;;     need a window and are left out; the movements which go through the
;;     tree (go-start, go-end, go-to-next-word, go-end-paragraph,
;;     tree-go-to...) are checked. For the same reason get-env does not see
;;     a change of the initial environment (init-env), nor the initial
;;     environment of a loaded file, which only apply_changes merges in;
;;     get-env is checked on the tags around the cursor.
;;
;; switch-to-buffer always shows a view of the buffer which is not in a
;; window, and makes a new one when there is none: switching to the buffer
;; which is already shown (as new-buffer and load-buffer leave it) makes a
;; second view, with its own undo history, and the buffer is modified as
;; soon as one of its views is. The suite uses switch-to-buffer*, which does
;; nothing for the current buffer.
;;
;; Paths are absolute: the root tree holds all buffers, and a path in the
;; current buffer starts with (buffer-path). The clipboards used are private
;; ones, never "primary", which is the clipboard of the system.

(texmacs-module (check editing-test)
  (:use (check check-lib) (utils library cursor) (utils misc file-chooser)
        (part part-tmfs)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Helpers
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; the temporary files go to editing-tmp in the temporary directory
(define editing-dir
  (string-append (url->system (url-temp-dir)) "/editing-tmp"))

(define (tmp-file name)
  (system->url (string-append editing-dir "/" name)))

(define editing-files '())

(define (tmp-file* name)
  ;; a temporary file which the suite removes at the end
  (with u (tmp-file name)
    (set! editing-files (cons u editing-files))
    u))

(define (remove-tmp-files)
  (for-each (lambda (u) (when (url-exists? u) (system-remove u)))
            editing-files)
  (set! editing-files '())
  ;; the directory goes as well, if nothing else is left in it
  (when (null? (url-read-directory (system->url editing-dir) "*"))
    (system-rmdir (system->url editing-dir))))

(define (edit-step thunk)
  ;; one user action, as the event loop wraps a key press or a menu action
  (archive-state)
  (start-editing)
  (with r (thunk)
    (end-editing)
    (update-forced)
    r))

(define-macro (edit . body)
  `(edit-step (lambda () ,@body)))

(define (body) (tree->stree (buffer-get-body (current-buffer))))

(define (at . l)
  ;; the absolute path of @l in the current buffer
  (append (buffer-path) l))

(define (rel p)
  ;; the path @p relative to the current buffer
  (list-tail p (length (buffer-path))))

(define (cursor) (rel (cursor-path)))

(define (with-buffer-body doc thunk)
  ;; run @thunk in a new buffer holding @doc, then close the buffers it
  ;; opened, also when it renamed the new buffer (save-buffer-as)
  (let* ((old (current-buffer))
         (before (buffer-list))
         (u (new-buffer)))
    ;; new-buffer shows the buffer in the current window; switching to it
    ;; again would make a second view (see test-buffers)
    (switch-to-buffer* u)
    (buffer-set-body u (stree->tree doc))
    (go-start)
    (update-forced)
    (with r (check-run thunk)
      (when (and (pair? r) (== (car r) 'error))
        (check-report #f "the group" (object->string r)))
      (for (b (buffer-list))
        (when (nin? b before) (buffer-close b)))
      (check-restore-buffer old))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Buffers
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; A new buffer is empty, becomes the current buffer, is listed among the
;; buffers and is unmodified; its body can be read in the various ways
;; (buffer-get-body, buffer-tree, the subtree of the root tree) and set;
;; closing it removes it from the list.
(define (test-buffers)
  (check-group "buffers")
  (let* ((old (current-buffer))
         (u (new-buffer)))
    (check-true (url? u))
    (check-true (buffer-exists? u))
    (check-true (in? u (buffer-list)))
    (check-false (== u old))
    (check= (current-buffer) u)
    (check= (length (buffer->views u)) 1)
    (switch-to-buffer* u)
    (check= (length (buffer->views u)) 1)
    (switch-to-buffer old)
    (check= (current-buffer) old)
    ;; the view which old left is reused
    (switch-to-buffer u)
    (check= (current-buffer) u)
    (check= (length (buffer->views u)) 1)
    (check= (tree->stree (buffer-get-body u)) '(document ""))
    (check= (tree->stree (buffer-tree)) '(document ""))
    (check-false (buffer-modified? u))
    (buffer-set-body u (stree->tree '(document "one" "two")))
    (check= (tree->stree (buffer-get-body u)) '(document "one" "two"))
    (check= (tree->stree (buffer-tree)) '(document "one" "two"))
    (check= (tree->stree (path->tree (buffer-path))) '(document "one" "two"))
    (check= (tree->stree (tree-ref (root-tree) (car (buffer-path))))
            '(document "one" "two"))
    (check= (tree->path (buffer-tree)) (buffer-path))
    (check-true (tree-is-buffer? (buffer-tree)))
    (check-false (tree-is-buffer? (tree-ref (buffer-tree) 0)))
    ;; buffer-pretend-modified and buffer-pretend-saved set the flag
    (buffer-pretend-modified u)
    (check-true (buffer-modified? u))
    (buffer-pretend-saved u)
    (check-false (buffer-modified? u))
    (buffer-close u)
    (check-false (buffer-exists? u))
    (check-false (in? u (buffer-list)))
    (check-restore-buffer old)
    (check= (current-buffer) old)))

;; A buffer which has a view can be renamed to a relative name, and to a
;; name such as "/dir/doc.tm" (relative on Windows): its views still belong
;; to it and edit it. On Windows, the name in the url of a view decoded a
;; relative name as an absolute one, so that the views of the renamed
;; buffer were lost and the rename overflowed the stack (#432: decode_url
;; of new_view.cpp).
(define (test-rename-relative)
  (check-group "renaming to a relative name")
  (for (name (list (url-append "tm-editing-test-relative" "doc.tm")
                   (system->url "/tm-editing-test-relative/doc.tm")))
    (with-buffer-body '(document "a")
      (lambda ()
        (let* ((u (current-buffer))
               (n (length (buffer->views u))))
          (check-true (> n 0))
          (buffer-rename u name)
          (check-true (buffer-exists? name))
          (check= (current-buffer) name)
          (check= (length (buffer->views name)) n)
          (for (v (buffer->views name))
            (check= (view->buffer v) name))
          (edit (go-end) (insert "b"))
          (check= (tree->stree (buffer-get-body name)) '(document "ab"))
          (with v (view-new name)
            (check= (view->buffer v) name)
            (check= (length (buffer->views name)) (+ n 1))
            (view-delete v))
          (check= (length (buffer->views name)) n)
          (buffer-pretend-saved name))))))

;; Deleting a view of a buffer removes it from the views of the buffer and
;; leaves the others, which still show and edit the buffer. delete_view
;; went on reading the views after removing one, one past the end of the
;; shortened array when the view was not the last one (#547: new_view.cpp);
;; the read is caught only under ASan (with NO_FAST_ALLOC).
(define (test-delete-view)
  (check-group "deleting a view")
  (with-buffer-body '(document "a")
    (lambda ()
      (let* ((u (current-buffer))
             (v0 (current-view-url))
             (v1 (view-new u))
             (v2 (view-new u)))
        (check= (buffer->views u) (list v0 v1 v2))
        ;; the window shows v1, so that the first view is not in a window
        (window-set-view (current-window) v1 #t)
        (check= (current-view-url) v1)
        (check-true (url-none? (view->window-url v0)))
        (view-delete v0)
        (check= (buffer->views u) (list v1 v2))
        (check-false (in? v0 (view-list)))
        (check= (view->buffer v1) u)
        (check= (view->buffer v2) u)
        ;; both views edit the buffer
        (edit (go-end) (insert "b"))
        (check= (body) '(document "ab"))
        (window-set-view (current-window) v2 #t)
        (check= (current-view-url) v2)
        (check= (current-buffer) u)
        (check= (body) '(document "ab"))
        (edit (go-end) (insert "c"))
        (check= (tree->stree (buffer-get-body u)) '(document "abc"))
        (check= (buffer->views u) (list v1 v2))
        ;; deleting the current view, which the window shows: the window
        ;; shows another view of the buffer, which becomes the current one;
        ;; before, both kept the deleted view (#559: delete_view of new_view.cpp)
        (with win (current-window)
          (view-delete v2)
          (check= (buffer->views u) (list v1))
          (check= (current-view-url) v1)
          (check= (window->view win) v1)
          (check= (view->window-url v1) win)
          (check= (current-window) win))
        (edit (go-end) (insert "d"))
        (check= (body) '(document "abcd"))
        ;; also with a view which was never in a window
        (with v3 (view-new u)
          (view-delete v1)
          (check= (buffer->views u) (list v3))
          (check= (current-view-url) v3)
          (check= (window->view (current-window)) v3))
        (edit (go-end) (insert "e"))
        (check= (body) '(document "abcde")))))
  ;; the views of a renamed buffer keep their numbers, and a new view does
  ;; not take one of them, nor the number of a view deleted after the
  ;; rename (#560: two views had the same url, and Clone window after Save
  ;; as aborted)
  (with-buffer-body '(document "a")
    (lambda ()
      (let* ((u (current-buffer))
             (new-name (tmp-file "renamed-views.tm")))
        (view-new u)
        (buffer-rename u new-name)
        (let ((gone (car (list-filter (buffer->views new-name)
                                      (lambda (v)
                                        (url-none? (view->window-url v)))))))
          (view-delete gone)
          (let* ((vs (buffer->views new-name))
                 (v2 (view-new new-name))
                 (vs* (buffer->views new-name)))
            (check= (length vs*) (+ (length vs) 1))
            (check-false (in? v2 vs))
            (check-false (== v2 gone))
            (check= (view->buffer v2) new-name)
            (view-delete v2)
            (check= (buffer->views new-name) vs)))))))

;; A tree pointer or a position which is collected while it is still
;; attached to a tree (a process whose callback was never called, a
;; position-new without position-delete after an error) is held by the
;; list of the observers of the tree alone; when the tree is detached, by
;; replacing the body of its buffer or closing it, the observer moves to
;; the closest tree, and it was freed while it did so (#537: set_tree of
;; tree_pointer.cpp and tree_addendum.cpp, set_position of
;; tree_position.cpp). A use of freed memory does not always crash: on the
;; Guile/Qt build of macOS these checks aborted without the fix, but they
;; are reliable only under ASan (with NO_FAST_ALLOC).
(define (attach-forgotten-pointer)
  ;; (in a function of its own, so that nothing on the stack keeps it)
  (tree->tree-pointer (tree-ref (buffer-tree) 0))
  #t)

(define (attach-forgotten-position)
  (position-new-path (append (buffer-path) '(0 0 1)))
  #t)

(define (forgotten-observers-collected)
  (do ((i 0 (+ i 1))) ((= i 20000)) (make-vector 50 i))
  (gc)
  #t)

(define (test-tree-pointers)
  (check-group "tree pointers")
  ;; replacing the body
  (with-buffer-body '(document (concat "a " (em "b")) "c")
    (lambda ()
      (attach-forgotten-pointer)
      (forgotten-observers-collected)
      (buffer-set-body (current-buffer) (stree->tree '(document "d")))
      (check= (tree->stree (buffer-tree)) '(document "d"))))
  ;; closing the buffer (with-buffer-body closes it)
  (with-buffer-body '(document (concat "e " (em "f")))
    (lambda ()
      (attach-forgotten-pointer)
      (forgotten-observers-collected)
      (check= (tree->stree (buffer-tree)) '(document (concat "e " (em "f"))))))
  (forgotten-observers-collected)
  ;; a position, the body replaced twice, then the buffer closed
  (with-buffer-body '(document (concat "ab " (em "b")) "c")
    (lambda ()
      (attach-forgotten-position)
      (forgotten-observers-collected)
      (buffer-set-body (current-buffer) (stree->tree '(document "d")))
      (forgotten-observers-collected)
      (buffer-set-body (current-buffer) (stree->tree '(document "e" "f")))
      (check= (tree->stree (buffer-tree)) '(document "e" "f"))))
  (forgotten-observers-collected)
  ;; a pointer which is detached is still fine
  (with-buffer-body '(document "g" "h")
    (lambda ()
      (with tp (tree->tree-pointer (tree-ref (buffer-tree) 1))
        (check= (tree->stree (tree-pointer->tree tp)) "h")
        (tree-pointer-detach tp)))))

;; The buffer of an embedded TeXmacs widget (texmacs-input) is embedded in an
;; alternative window when the widget is made while that window is being
;; built, between alt-window-handle and alt-window-create, as the dialogues
;; do: alt-window-search then finds the window to close. A widget made at
;; another time, as those of the side tools of a main window, is in no
;; alternative window, whatever windows are open. (The widgets are not put
;; into the windows here: the window of an embedded widget is only freed in
;; the event loop.)
(define (test-embedded)
  (check-group "embedded buffers")
  (let* ((old (current-buffer))
         (w1 (alt-window-handle))
         (wid1 (make-menu-widget '(vertical (text "x")) 0))
         (u1 (string->url "tmfs://aux/editing-test-embedded-1"))
         (u2 (string->url "tmfs://aux/editing-test-embedded-2")))
    (alt-window-create-plain w1 wid1 "editing-test-1")
    (with in1 (widget-texmacs-input '(document "a") '(style "generic") u1)
      (check-true (buffer-exists? u1))
      (check-false (buffer-embedded? u1))
      (check= (alt-window-search u1) '())
      (let* ((w2 (alt-window-handle))
             (in2 (widget-texmacs-input '(document "b") '(style "generic") u2))
             (wid2 (make-menu-widget '(vertical (text "y")) 0)))
        ;; (the window does not exist yet)
        (check-false (buffer-embedded? u2))
        (alt-window-create-plain w2 wid2 "editing-test-2")
        (check-true (buffer-embedded? u2))
        (check= (alt-window-search u2) (list w2))
        (check-false (buffer-embedded? u1))
        (alt-windows-delete (alt-window-search u2))
        (check-false (buffer-embedded? u2))
        (check= (alt-window-search u2) '())))
    (alt-window-delete w1)
    (buffer-close u1)
    (buffer-close u2)
    (check-false (buffer-exists? u1))
    (check-false (buffer-exists? u2))
    (check-restore-buffer old)
    (check= (current-buffer) old)))

;; Closing an embedded TeXmacs widget (the console, a dialog with a
;; texmacs-input) deletes its buffer and so its view, which is shown in the
;; window of the widget. That window is not in the window table: deleting
;; the view tried to detach it from that window when no other view was free,
;; and aborted with "widget should be attached" when its widget was out of
;; any window, as in the Cocoa port when the dialog closes (#619). Here the
;; widget is put in no window, and the free views are deleted first.
(define (test-embedded-close)
  (check-group "closing an embedded buffer")
  (let* ((old (current-buffer))
         (u (string->url "tmfs://aux/editing-test-embedded-close")))
    (widget-texmacs-input '(document "a") '(style "generic") u)
    (check-true (buffer-exists? u))
    (for (v (view-list))
      (when (url-none? (view->window-url v)) (view-delete v)))
    (check-false (list-find (view-list)
                            (lambda (v) (url-none? (view->window-url v)))))
    (buffer-close u)
    (check-false (buffer-exists? u))
    (check= (current-buffer) old)
    (check= (view->buffer (window->view (current-window))) old)))

;; One editor per opening of a named texmacs-input (#776). A field made
;; outside a dialog or a tool, as here, is made again in the live opening of
;; its name (a menu made again): it keeps its view, with its editor and its
;; undo history, and a new content is an edit which can be undone, unless
;; nothing was typed since the former content (a field which shows
;; results). The views made by Scheme are not those of a field: they are
;; left alone. (The dialogs and the tools, whose openings begin and end in
;; the event loop, are checked in tests/startup/check.sh.)
(define (test-embedded-history)
  (check-group "the history of a named texmacs-input made again")
  (let* ((w (string->url "tmfs://aux/editing-test-embedded-history"))
         (build (lambda (doc)
                  (widget-texmacs-input doc '(style "generic") w)))
         (build-other (lambda (u doc)
                        (widget-texmacs-input doc '(style "generic") u)))
         (old (current-buffer))
         (original '(document "original")))
    (with r (check-run
              (lambda ()
                (build original)
                (with-buffer w
                  (go-to (list (car (cursor-path)) 0 0))
                  (edit (insert "typed "))
                  (check-true (> (undo-possibilities) 0)))
                ;; made again with its former content: what was typed is
                ;; kept, and can be undone
                (build original)
                (check= (length (buffer->views w)) 1)
                (with-buffer w
                  (check-true (> (undo-possibilities) 0))
                  (edit (undo 0))
                  (check= (tree->stree (buffer-get-body w))
                          '(document "typed original")))
                ;; made again with the content it has: no new step, only
                ;; the typing is left to undo (the steps are counted by
                ;; undoing them: undo-possibilities is at most 1)
                (build (tree->stree (buffer-get-body w)))
                (with-buffer w
                  (archive-state) (start-editing) (end-editing)
                  (let loop ((n 0))
                    (if (> (undo-possibilities) 0)
                        (begin (edit (undo 0)) (loop (+ n 1)))
                        (check= n 1)))
                  (check= (tree->stree (buffer-get-body w))
                          '(document "original")))
                ;; a field with the name of a buffer which has a view made
                ;; by Scheme: that view keeps its history
                (with p (string->url "tmfs://aux/editing-test-embedded-new")
                  (buffer-set-body p (stree->tree '(document "p")))
                  (view-passive p)
                  (buffer-focus p)
                  (check= (current-buffer) p)
                  (edit (insert "typed "))
                  (check= (undo-possibilities) 1)
                  (build-other p '(document "typed p"))
                  (check= (current-buffer) p)
                  (check= (length (buffer->views p)) 2)
                  (check= (undo-possibilities) 1)
                  (buffer-focus old)
                  (check= (current-buffer) old)
                  (buffer-close p)
                  (check-false (buffer-exists? p)))
                ;; a field which shows results: its contents do not pile up
                ;; in its history while nothing is typed in it
                (with g (string->url "tmfs://aux/editing-test-embedded-results")
                  (for (k (.. 0 6))
                    (build-other g `(document ,(number->string k)))
                    (with-buffer g
                      (archive-state) (start-editing) (end-editing)
                      (check= (undo-possibilities) 0)))
                  (check= (length (buffer->views g)) 1)
                  (check= (tree->stree (buffer-get-body g)) '(document "5"))
                  (buffer-close g)
                  (check-false (buffer-exists? g)))
                ;; typed, then two new contents: the second one, with
                ;; nothing typed since the first, adds no step, and what
                ;; was typed can still be undone
                (with t (string->url "tmfs://aux/editing-test-embedded-typed")
                  (build-other t '(document "o"))
                  (with-buffer t
                    (go-to (list (car (cursor-path)) 0 0))
                    (edit (insert "T")))
                  (build-other t '(document "y"))
                  (build-other t '(document "z"))
                  (with-buffer t
                    (archive-state) (start-editing) (end-editing)
                    (edit (undo 0))
                    (check= (tree->stree (buffer-get-body t))
                            '(document "To"))
                    (edit (undo 0))
                    (check= (tree->stree (buffer-get-body t))
                            '(document "o"))
                    (check= (undo-possibilities) 0))
                  (buffer-close t)
                  (check-false (buffer-exists? t)))))
      (when (and (pair? r) (== (car r) 'error))
        (check-report #f "the group" (object->string r))))
    (buffer-close w)
    (check-false (buffer-exists? w))
    (check-restore-buffer old)
    (check= (current-buffer) old)))

;; What was typed in a named texmacs-input stays reachable by undo whatever
;; the builds which follow (#776): a build which changes nothing after a
;; typing, or a typing after an undo, is not taken for "nothing typed since
;; the last build", whose step the next build would take over.
(define (test-embedded-history-typed)
  (check-group "the typing in a named texmacs-input made again")
  (let* ((build (lambda (u doc)
                  (widget-texmacs-input doc '(style "generic") u)))
         (type (lambda (u s)
                 (with-buffer u
                   (go-to (list (car (cursor-path)) 0 0))
                   (edit (insert s)))))
         (body (lambda (u) (tree->stree (buffer-get-body u))))
         (undo1 (lambda (u)
                  (with-buffer u
                    (archive-state) (start-editing) (end-editing)
                    (edit (undo 0)))))
         (old (current-buffer))
         (g (string->url "tmfs://aux/editing-test-typed-same"))
         (h (string->url "tmfs://aux/editing-test-typed-branch")))
    (with r (check-run
              (lambda ()
                ;; built, typed, built again with what it shows, then with
                ;; a new content: undo gives back what was typed
                (build g '(document "G"))
                (type g "w")
                (check= (body g) '(document "wG"))
                (build g '(document "wG"))
                (build g '(document "H"))
                (check= (body g) '(document "H"))
                (undo1 g)
                (check= (body g) '(document "wG"))
                (undo1 g)
                (check= (body g) '(document "G"))
                ;; typed, built, undone, typed again (a new step where the
                ;; build's was), built: undo gives back the second typing
                (build h '(document "a"))
                (type h "x")
                (build h '(document "b"))
                (undo1 h)
                (check= (body h) '(document "xa"))
                (type h "y")
                (check= (body h) '(document "yxa"))
                (build h '(document "c"))
                (undo1 h)
                (check= (body h) '(document "yxa"))
                (undo1 h)
                (check= (body h) '(document "xa"))))
      (when (and (pair? r) (== (car r) 'error))
        (check-report #f "the group" (object->string r))))
    (for (u (list g h))
      (when (buffer-exists? u) (buffer-close u))
      (check-false (buffer-exists? u)))
    (check-restore-buffer old)
    (check= (current-buffer) old)))

;; A dialog whose build fails ends its opening at once, with the
;; texmacs-input made in it, and the window and the opening built before it
;; are current again (#776): nothing made afterwards goes into its opening,
;; also when it was built while another window was.
(define (test-embedded-failed-build)
  (check-group "a dialog whose build fails")
  (let* ((field (lambda (u doc)
                  (widget-texmacs-input doc '(style "generic") u)))
         (views (lambda (u)
                  (if (buffer-exists? u) (length (buffer->views u)) 0)))
         (old (current-buffer))
         (op0 (embedded-opening))
         (d (string->url "tmfs://aux/editing-test-failed-dialog"))
         (a (string->url "tmfs://aux/editing-test-failed-after"))
         (o (string->url "tmfs://aux/editing-test-failed-outer"))
         (i (string->url "tmfs://aux/editing-test-failed-inner"))
         (l (string->url "tmfs://aux/editing-test-failed-later"))
         (keep '()))
    (with r (check-run
              (lambda ()
                ;; a dialog whose widget raises after a field was made
                (check= (catch #t
                          (lambda ()
                            (dialogue-window
                              (lambda (cmd)
                                (set! keep (cons (field d '(document "d"))
                                                 keep))
                                (error "editing-test: failed build"))
                              noop "editing-test-failed")
                            'built)
                          (lambda args 'failed))
                        'failed)
                (check= (embedded-opening) op0)
                (check= (views d) 0)
                ;; a field made by hand afterwards is in an opening of its
                ;; own, which the next window leaves alone
                (set! keep (cons (field a '(document "a")) keep))
                (check= (views a) 1)
                (let* ((w (alt-window-handle))
                       (wid (make-menu-widget '(vertical (text "x")) 0)))
                  (alt-window-create-plain w wid "editing-test-next")
                  (check= (embedded-opening) op0)
                  (check= (views a) 1)
                  (alt-window-delete w))
                (check= (views a) 1)
                ;; a window whose build fails while another one is built
                (let* ((w (alt-window-handle))
                       (op (embedded-opening)))
                  (set! keep (cons (field o '(document "o")) keep))
                  (check= (catch #t
                            (lambda ()
                              (let ((w2 (alt-window-handle)))
                                (window-build w2
                                  (lambda ()
                                    (set! keep (cons (field i '(document "i"))
                                                     keep))
                                    (error "editing-test: inner build")))))
                            (lambda args 'failed))
                          'failed)
                  (check= (embedded-opening) op)
                  (check= (views i) 0)
                  (set! keep (cons (field l '(document "l")) keep))
                  (alt-window-create-plain w (make-menu-widget
                                              '(vertical (text "y")) 0)
                                           "editing-test-outer")
                  (check= (embedded-opening) op0)
                  ;; the fields of the outer window are in its window and
                  ;; its opening, and live until it is deleted
                  (check= (alt-window-search l) (list w))
                  (check= (views o) 1)
                  (check= (views l) 1)
                  (let* ((w3 (alt-window-handle))
                         (wid3 (make-menu-widget '(vertical (text "z")) 0)))
                    (alt-window-create-plain w3 wid3 "editing-test-third")
                    (alt-window-delete w3))
                  (check= (views o) 1)
                  (check= (views l) 1)
                  (alt-window-delete w)
                  (check= (views o) 0)
                  (check= (views l) 0))))
      (when (and (pair? r) (== (car r) 'error))
        (check-report #f "the group" (object->string r))))
    (embedded-opening-set op0)
    (set! keep '())
    (for (u (list d a o i l))
      (when (buffer-exists? u) (buffer-close u))
      (check-false (buffer-exists? u)))
    (check-restore-buffer old)
    (check= (current-buffer) old)))

;; A document written to a .tm file and loaded: the body, the style and the
;; initial environment of the file are those of the buffer, which is not
;; modified by loading.
(define (test-load)
  (check-group "load")
  (let ((f (tmp-file* "load.tm"))
        (old (current-buffer)))
    (string-save
     (string-append
      "<TeXmacs|2.1>\n\n<style|generic>\n\n<\\body>\n"
      "  Hello <em|world>.\n\n  <section|Title>\n\n"
      "  <\\theorem>\n    Statement.\n  </theorem>\n</body>\n\n"
      "<initial|<\\collection>\n<associate|font-base-size|12>\n"
      "</collection>>\n")
     (url->system f))
    ;; load-buffer shows the buffer in the current window
    (load-buffer f)
    (check= (current-buffer) f)
    (switch-to-buffer* f)
    (update-forced)
    (check= (current-buffer) f)
    (check= (length (buffer->views f)) 1)
    (check-true (buffer-exists? f))
    (check-false (buffer-modified? f))
    (check= (body)
            '(document (concat "Hello " (em "world") ".")
                       (section "Title")
                       (theorem (document "Statement."))))
    (check= (get-style-list) '("generic"))
    (check= (get-init "font-base-size") "12")
    (check-true (init-has? "font-base-size"))
    (check-false (init-has? "par-width"))
    ;; the cursor starts at the beginning of the document
    (check= (cursor) '(0 0 0))
    (buffer-close f)
    (check-false (buffer-exists? f))
    (check-restore-buffer old))
  ;; a long document: loading it does not go through all its subtrees (the
  ;; test for an encrypted document, in load-buffer-open, overflowed the
  ;; Guile stack from a few thousand paragraphs on, #418)
  (let ((f (tmp-file* "load-long.tm"))
        (old (current-buffer))
        (n 20000))
    (string-save
     (apply string-append
            "<TeXmacs|2.1>\n\n<style|generic>\n\n<\\body>\n"
            (append
             (map (lambda (i)
                    (string-append "  Paragraph " (number->string i)
                                   " with <hlink|a link|https://example.org/"
                                   (number->string i) ">.\n\n"))
                  (iota n))
             (list "</body>\n")))
     (url->system f))
    (load-buffer f)
    (check= (current-buffer) f)
    (check= (tree-arity (buffer-get-body f)) n)
    (check= (tree->stree (tree-ref (buffer-get-body f) (- n 1)))
            `(concat ,(string-append "Paragraph " (number->string (- n 1))
                                     " with ")
                     (hlink "a link" ,(string-append "https://example.org/"
                                                     (number->string (- n 1))))
                     "."))
    (check-false (buffer-modified? f))
    (buffer-close f)
    (check-false (buffer-exists? f))
    (check-restore-buffer old)))

;; The question before a large source file (#710): a source-code or
;; plain-text file of 5 MB or more. The predicate is tested at the threshold
;; and for the formats; a call with :confirm-large from a script (no window,
;; headless) loads a small file at once, without any question.
(define (test-load-large)
  (check-group "load-large")
  (let ((n large-source-file-size))
    (check= n (* 5 1024 1024))
    (check-false (large-source-file? 0 "cpp"))
    (check-false (large-source-file? (- n 1) "cpp"))
    (check-true (large-source-file? n "cpp"))
    (check-true (large-source-file? (+ n 1) "cpp"))
    (check-true (large-source-file? (* 20 n) "cpp"))
    (check-false (large-source-file? (- n 1) "generic"))
    (check-true (large-source-file? n "generic"))
    (check-true (large-source-file? (+ n 1) "verbatim"))
    (check-true (large-source-file? n "python"))
    (check-true (large-source-file? n "scheme"))
    ;; not the converted formats, nor the documents
    (check-false (large-source-file? (* 100 n) "texmacs"))
    (check-false (large-source-file? (* 100 n) "latex"))
    (check-false (large-source-file? (* 100 n) "html"))
    (check-false (large-source-file? (* 100 n) "pdf"))
    (check-false (large-source-file? (* 100 n) "stm"))
    (check-false (large-source-file? #f "cpp"))
    ;; the formats of the files by their suffix
    (for-each
     (lambda (name)
       (check-true (large-source-file? n (url-format (string->url name)))))
     '("a.c" "a.h" "a.cpp" "a.hpp" "a.txt" "a.py" "a.scm" "a.js" "a.java"
       "a.json" "a.csv" "a.rs" "a.go" "a.sh" "a.yaml" "a.hs" "a.ml" "a.lua"
       "a.css" "Makefile" "a"))
    (check-false (large-source-file? n (url-format (string->url "a.tm"))))
    (check-false (large-source-file? n (url-format (string->url "a.tex"))))
    (check-false (large-source-file? n (url-format (string->url "a.pdf")))))
  ;; a sparse file of 3 GiB: file_size saturates instead of wrapping around
  (let ((f (tmp-file* "sparse.c")))
    (when (and (not (os-mingw?)) (not (os-win32?)))
      (system (string-append "truncate -s 3G " (raw-quote (url->system f))))
      (when (url-exists? f)
        (check= (url-size f) 2147483647)
        (check-true (large-source-file? (url-size f) (url-format f)))
        (system-remove f))))
  (let ((f (tmp-file* "load-large.c"))
        (old (current-buffer)))
    (string-save "int main () { return 0; }\n" (url->system f))
    (load-buffer f :confirm-large)
    (check= (current-buffer) f)
    (check-true (buffer-exists? f))
    (buffer-close f)
    (check-restore-buffer old)))

;; The files of the system (load-buffer-from-system) ask before the startup
;; buffer is taken or a window is made, with the question stubbed to keep its
;; continuation (a footer prompt, or Vue, answers later): no changes nothing
;; (the startup buffer is still free for the next file), yes goes on.
(define (test-load-from-system-large)
  (check-group "load-from-system-large")
  (let* ((f (tmp-file* "sys-large.c"))
         (g (tmp-file* "sys-small.c"))
         (old (current-buffer))
         (u (new-buffer))
         (calls '())
         (pending #f)
         (asked 0)
         (line (apply string-append (make-list 40 "int x = 1111111111111111;   "))))
    (string-save (apply string-append
                        (map (lambda (i) (string-append line "\n"))
                             (iota (+ 1 (quotient large-source-file-size
                                                  (string-length line))))))
                 (url->system f))
    (string-save "int x;\n" (url->system g))
    (switch-to-buffer* u)
    (set-large-load-test-interactive!
     (lambda (prompt default cont)
       (set! asked (+ asked 1))
       (set! pending cont)))
    (begin
      (with-global load-buffer
          (lambda (name . opts) (set! calls (rcons calls (list 'current name))))
        (with-global load-buffer-in-new-window
            (lambda (name . opts) (set! calls (rcons calls (list 'new name))))
          ;; the startup buffer, no: nothing happens, it stays free
          (startup-buffer-release)
          (load-buffer-from-system f)
          (check= asked 1)
          (check= calls '())
          (pending #f)
          (check= calls '())
          (check-true (startup-buffer?))
          (load-buffer-from-system g)
          (check= asked 1)
          (check= calls (list (list 'current g)))
          ;; the startup buffer, yes (after the question, not before)
          (set! calls '())
          (startup-buffer-release)
          (load-buffer-from-system f)
          (check= calls '())
          (check= (pending #t) (noop))
          (check= asked 2)
          (check= calls (list (list 'current f)))
          ;; another buffer than the startup one: a window of its own
          (set! calls '())
          (startup-buffer-release)
          (buffer-pretend-modified u)
          (load-buffer-from-system f)
          (check= asked 3)
          (pending #f)
          (check= calls '())
          (load-buffer-from-system f)
          (check= calls '())
          (pending #t)
          (check= asked 4)
          (check= calls (list (list 'new f))))))
    (set-large-load-test-interactive! #f)
    (buffer-pretend-saved u)
    (startup-buffer-release)
    (buffer-close u)
    (check-restore-buffer old)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Inserting
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; insert puts text or markup at the cursor and leaves the cursor after it,
;; or at the given path inside it; make makes a tag with empty arguments
;; and puts the cursor in the first one; insert-go-to puts the cursor at an
;; explicit path; key-press types as a user does.
(define (test-insert)
  (check-group "insert")
  (with-buffer-body '(document "")
    (lambda ()
      (edit (insert "hello"))
      (check= (body) '(document "hello"))
      (check= (cursor) '(0 5))
      (check-true (buffer-modified? (current-buffer)))
      (edit (insert " world"))
      (check= (body) '(document "hello world"))
      (check= (cursor) '(0 11))
      (edit (go-to (at 0 5)) (insert ","))
      (check= (body) '(document "hello, world"))
      (check= (cursor) '(0 6))
      ;; markup: the cursor goes after the inserted tree, at position 1
      ;; of the em tag in the concat
      (edit (go-end) (insert '(em "x")))
      (check= (body) '(document (concat "hello, world" (em "x"))))
      (check= (cursor) '(0 1 1))
      ;; insert with a path inside the inserted tree
      (edit (insert '(frac "a" "b") 1 0))
      (check= (body) '(document (concat "hello, world" (em "x") (frac "a" "b"))))
      (check= (cursor) '(0 2 1 0))
      ;; make: empty arguments, cursor in the first one
      (edit (go-end) (make 'sqrt))
      (check= (body) '(document (concat "hello, world" (em "x")
                                        (frac "a" "b") (sqrt ""))))
      (check= (cursor) '(0 3 0 0))
      (edit (insert "2"))
      (check= (cursor) '(0 3 0 1))
      ;; insert-go-to with an explicit path
      (edit (go-end) (insert-go-to '(strong "ab") '(0 1)))
      (check= (tree->stree (tree-ref (buffer-tree) 0 4)) '(strong "ab"))
      (check= (cursor) '(0 4 0 1))
      ;; a new paragraph
      (edit (go-end) (insert-return))
      (check= (tm-arity (buffer-tree)) 2)
      (check= (cursor) '(1 0))
      ;; typing
      (edit (key-press "a") (key-press "b") (key-press "c"))
      (check= (tree->stree (tree-ref (buffer-tree) 1)) "abc")
      (check= (cursor) '(1 3))
      (key-press "backspace")
      (update-forced)
      (check= (tree->stree (tree-ref (buffer-tree) 1)) "ab"))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The cursor
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; The movements which follow the tree: go-to, go-start, go-end, by words,
;; to the ends of a paragraph and of a tag, tree-go-to on a subtree. The
;; movements by characters and lines go through the boxes and need a window
;; (see the head of the file).
(define (test-cursor)
  (check-group "cursor")
  (with-buffer-body '(document "hello world foo" "second line"
                               (concat "x" (frac "a" "b") "y"))
    (lambda ()
      (check= (cursor) '(0 0))
      (edit (go-end))
      (check= (cursor) '(2 2 1))
      (edit (go-start))
      (check= (cursor) '(0 0))
      (edit (go-to (at 1 3)))
      (check= (cursor) '(1 3))
      (check= (cursor-path) (at 1 3))
      (check= (tree->stree (cursor-tree)) "second line")
      ;; by words
      (edit (go-start) (go-to-next-word))
      (check= (cursor) '(0 5))
      (edit (go-to-next-word))
      (check= (cursor) '(0 11))
      (edit (go-to-previous-word))
      (check= (cursor) '(0 6))
      ;; to the ends of a paragraph
      (edit (go-to (at 0 3)) (go-end-paragraph))
      (check= (cursor) '(0 15))
      (edit (go-start-paragraph))
      (check= (cursor) '(0 0))
      ;; tree-go-to on a subtree
      (with t (tree-ref (buffer-tree) 2 1)
        (edit (tree-go-to t 1 :end))
        (check= (cursor) '(2 1 1 1))
        (check-true (cursor-inside? t))
        ;; the position before the fraction is written as the end of the
        ;; string before it
        (edit (tree-go-to t :start))
        (check= (cursor) '(2 0 1))
        (edit (tree-go-to t 0 :start))
        (check= (cursor) '(2 1 0 0))
        ;; go-start-of and go-end-of the innermost tag
        (edit (go-end-of 'frac))
        (check= (cursor) '(2 1 1))
        (edit (tree-go-to t 0 :end) (go-start-of 'frac))
        (check= (cursor) '(2 0 1)))
      (edit (go-to (at 0 3)))
      (check-true (cursor-accessible?))
      ;; the box movements need a window: (go-right) from (0 3) would give
      ;; (0 4) and (go-down) would reach paragraph 1, but here they do not
      ;; move (see the head of the file)
      (edit (go-right))
      (check= (cursor) '(0 3)))))

;; The cursor goes up and down in a document taller than 2^31 units (some
;; 350m, 1300 pages of A4): the distances to the boxes are not cut to 32 bits
;; (box_rep::distance), and the start and the end of the document are not
;; taken in its middle (go_up, go_down)
(define (test-far-cursor)
  (check-group "cursor in a very tall document")
  ;; (400 lines 100cm apart: a gap is not larger than the steps of the
  ;; search of cursor_move_sub, DELTA)
  (with-buffer-body
    (cons 'document
          (map (lambda (i) `(concat ,(number->string i) (vspace "100cm")))
               (.. 0 400)))
    (lambda ()
      (let ((step (lambda (thunk)
                    (thunk) (update-forced) (apply-changes)))
            (from (lambda (i move)
                    (go-to (at i 0)) (update-forced) (apply-changes)
                    (move) (update-forced) (apply-changes)
                    (car (cursor)))))
        ;; (pages of 20m: the pages are chosen by their distances)
        (init-env "page-medium" "paper")
        (init-env "page-type" "user")
        (init-env "page-width" "21cm")
        (init-env "page-height" "2000cm")
        (step (lambda () #t))
        (check-true (> (get-page-count) 15))
        (check= (from 0 kbd-down) 1)
        (check= (from 10 kbd-down) 11)
        (check= (from 250 kbd-down) 251)
        (check= (from 250 kbd-up) 249)
        ;; at the end, down does not move; at the start, up does not
        (check= (from 399 kbd-down) 399)
        (check= (from 399 kbd-up) 398)
        (check= (from 0 kbd-up) 0)))))

;; Clicks and a drag (mouse-any, as the events of the window) at the left
;; or at the right of the lines. Outside paper mode, the lines of a
;; document are merged by chunks (chunk_lines in Typeset/Bridge/bridge.cpp)
;; when it has 512 paragraphs or more, or when a line carries a footnote, a
;; float or several columns; each chunk is a group box with the path of the
;; whole document, and a point out of its extents put the cursor at the
;; start or at the end of the document (#584, #585). The cursor position in
;; pixels needs apply-changes (see the head of the file). The events need
;; increasing times: mouse_any drops those older than the last one.
(define mouse-time 1000.0)

(define (mouse key x y mods)
  (set! mouse-time (+ mouse-time 100.0))
  (mouse-any key x y mods mouse-time '()))

(define (mouse-point-at . p)
  ;; the position on the screen of the cursor at @p
  (edit (go-to (apply at p)))
  (apply-changes)
  (list (get-cursor-x) (get-cursor-y)))

(define (mouse-update)
  (update-forced)
  (apply-changes))

(define (mouse-click x y)
  (mouse "press-left" x y 1)
  (mouse "release-left" x y 0)
  (mouse-update)
  (cursor))

(define (mouse-drag x0 y0 x y)
  ;; the selection made by a drag from (@x0, @y0) to (@x, @y)
  (mouse "press-left" x0 y0 1)
  (mouse "start-drag-left" x0 y0 1)
  (mouse "dragging-left" x y 1)
  (mouse "end-drag-left" x y 0)
  (mouse-update)
  (list (rel (selection-get-start)) (rel (selection-get-end))))

;; A cursor path which is not in the document (go-to from a script with a
;; wrong path: below a string, a negative or out of range index, more
;; children than a tag has) used to be kept as the cursor: the report of
;; the error raised when the changes were applied shifted it and looped
;; (#592), and the next insert crashed TeXmacs (#599). go-to now corrects
;; such a path to the closest cursor inside the document. The insert is
;; only done when the cursor is in the document, and the buffer is closed
;; with a sane cursor, so that a regression fails these checks instead of
;; crashing the whole suite.
(define (path-in-stree? t p)
  ;; whether @p is a cursor position inside the stree @t (as is_inside of
  ;; tree_cursor.cpp, without the Cork characters)
  (cond ((null? p) #f)
        ((string? t)
         (and (null? (cdr p)) (>= (car p) 0) (<= (car p) (string-length t))))
        ((null? (cdr p)) (in? (car p) '(0 1)))
        (else (and (>= (car p) 0) (< (car p) (length (cdr t)))
                   (path-in-stree? (list-ref (cdr t) (car p)) (cdr p))))))

(define (check-bad-go-to doc bad expected after)
  ;; go to the path @bad of @doc, which is not in it: the cursor goes to
  ;; @expected, and an insert there gives the body @after
  (with-buffer-body doc
    (lambda ()
      (edit (go-to (apply at bad)))
      (check= (cursor) expected)
      (check= (rel (cursor-path*)) expected)
      (if (not (path-in-stree? (body) (cursor)))
          (begin
            (check-report #f "insert after (go-to bad path)"
                          "the cursor is not in the document")
            ;; closing the buffer with that cursor crashes as well
            (edit (go-start)))
          (begin
            (edit (insert "X"))
            (check= (body) after)
            (check-true (path-in-stree? (body) (cursor))))))))

(define (test-bad-cursor)
  (check-group "a cursor path outside the document")
  (let* ((table '(document (tabular (table (row (cell "a") (cell "b"))))))
         (table-x (lambda (a b)
                    `(document (tabular (table (row (cell ,a) (cell ,b))))))))
    ;; below a string
    (check-bad-go-to '(document "abc") '(0 0 0) '(0 0) '(document "Xabc"))
    (check-bad-go-to '(document "abc") '(0 2 5 1) '(0 2) '(document "abXc"))
    ;; below the string of a table cell (a bus error)
    (check-bad-go-to table '(0 0 0 1 0 0 0) '(0 0 0 1 0 0)
                     (table-x "a" "Xb"))
    ;; a negative index
    (check-bad-go-to table '(0 0 -1 0) '(0 0 0 0 0 0) (table-x "Xa" "b"))
    (check-bad-go-to '(document "abc") '(0 -2) '(0 0) '(document "Xabc"))
    ;; out of range: a paragraph, a position in a string
    (check-bad-go-to '(document "abc") '(5 0) '(0 3) '(document "abcX"))
    (check-bad-go-to '(document "abc") '(0 9) '(0 3) '(document "abcX"))
    ;; more children than the tag has (a row of a one-row table)
    (check-bad-go-to table '(0 0 7 0 0) '(0 0 0 1 0 1) (table-x "a" "bX"))
    ;; the path of the buffer itself, the node of the document
    (check-bad-go-to '(document "abc") '() '(0 0) '(document "Xabc")))
  ;; the empty path is not in the buffer: go-to ignores it
  (with-buffer-body '(document "abc")
    (lambda ()
      (edit (go-to (at 0 2)))
      (edit (go-to '()))
      (check= (cursor) '(0 2))
      (edit (insert "X"))
      (check= (body) '(document "abXc"))))
  ;; a path in the document is kept
  (with-buffer-body '(document "abc" (frac "x" "y"))
    (lambda ()
      (edit (go-to (at 0 2)))
      (check= (cursor) '(0 2))
      (edit (go-to (at 1 1 1)))
      (check= (cursor) '(1 1 1))
      (edit (insert "X"))
      (check= (body) '(document "abc" (frac "x" "yX"))))))

(define (test-mouse-long)
  (check-group "mouse in a long document")
  (with-buffer-body
      `(document ,@(map (lambda (i) (string-append "line " (number->string i)))
                        (.. 0 600)))
    (lambda ()
      (edit (init-env "page-medium" "papyrus"))
      (with (x y) (mouse-point-at 300 8)
        (check= (mouse-click x y) '(300 8))
        ;; at the right of the line: its end, not the end of the document
        (check= (mouse-click (+ x 300000) y) '(300 8))
        ;; a drag upwards to the left of line 290 (#585): from its start,
        ;; not from the start of the document
        (with (x1 y1) (mouse-point-at 290 0)
          (check= (mouse-drag x y (- x1 20000) y1) '((290 0) (300 8)))))
      (with (x y) (mouse-point-at 300 0)
        ;; at its left: its start, not the start of the document
        (check= (mouse-click (- x 20000) y) '(300 0)))))
  ;; a footnote makes chunks in a short document too
  (with-buffer-body
      `(document ,@(map (lambda (i)
                          (if (== i 5) '(concat "f" (footnote "a note"))
                              (string-append "line " (number->string i))))
                        (.. 0 40)))
    (lambda ()
      (edit (init-env "page-medium" "papyrus"))
      (with (x y) (mouse-point-at 20 0)
        (check= (mouse-click x y) '(20 0)))
      (with (x y) (mouse-point-at 1 0)
        (check= (mouse-click (+ x 150000) y) '(1 6))))))

;; The arrow keys over a line ending in an incomplete Cork character (a "<#"
;; without its ">", which a .tm file or a Scheme edit can make). The text
;; box stepped over "<..." up to the ">" and one byte further, past the end
;; of the string when the ">" is missing, so that the cursor went to (0 4)
;; in "a<#" and correcting it threw "bad path" (#823, find_box_path in
;; Typeset/Boxes/Basic/text_boxes.cpp). The unterminated "<#" is one
;; character, as for tm_char_forwards. The box movements need the changes
;; applied (see the head of the file).
(define (arrow-key key)
  (edit (key))
  (apply-changes)
  (cursor))

(define (test-incomplete-cork)
  (check-group "arrow keys over an incomplete Cork character")
  (with-buffer-body '(document "a<#" "b")
    (lambda ()
      (edit (go-to (at 0 0)))
      (apply-changes)
      (check= (arrow-key kbd-right) '(0 1))
      (check= (arrow-key kbd-right) '(0 3))
      (check= (arrow-key kbd-right) '(1 0))
      (check= (arrow-key kbd-left) '(0 3))
      (check= (arrow-key kbd-left) '(0 1))
      (check= (arrow-key kbd-left) '(0 0))
      (check= (body) '(document "a<#" "b"))))
  ;; in the middle of a line, the rest of the line is the character
  (with-buffer-body '(document "x" "a<#b")
    (lambda ()
      (edit (go-to (at 1 0)))
      (apply-changes)
      (check= (arrow-key kbd-right) '(1 1))
      (check= (arrow-key kbd-right) '(1 4))
      (check= (arrow-key kbd-left) '(1 1)))))

;; Several paragraphs inserted at the border of a tag which has no cursor
;; position there (an inner border, as hidden): the editor corrected the
;; cursor into the tag while it made the new paragraph, then refused, and
;; the paragraphs were lost; Return did nothing either (#675)
(define (test-insert-paragraphs)
  (check-group "insert paragraphs")
  (let* ((by '(document "P" "Q"))
         (check-at
          (lambda (how doc p res)
            (with-buffer-body doc
              (lambda ()
                (edit (go-to (apply at p)))
                (edit (how))
                (check= (body) res)
                ;; (nothing changed: nothing to undo)
                (when (!= res doc)
                  (edit (undo 0))
                  (check= (body) doc)))))))
    (for-each
      (lambda (how)
        (for-each
          (lambda (tag)
            (check-at how `(document "u" ,tag "v") '(1 0)
                      `(document "u" "P" (concat "Q" ,tag) "v"))
            (check-at how `(document "u" ,tag "v") '(1 1)
                      `(document "u" (concat ,tag "P") "Q" "v"))
            (check-at how `(document (concat ,tag "z")) '(0 0 0)
                      `(document "P" (concat "Q" ,tag "z")))
            (check-at how `(document (concat "z" ,tag)) '(0 1 1)
                      `(document (concat "z" ,tag "P") "Q")))
          '((hidden "b") (freeze "b") (hidden (document "b" "c")) (strong "b")))
        ;; no place for paragraphs: nothing changes
        (for-each
          (lambda (x)
            (check-at how `(document ,(car x)) (cdr x) `(document ,(car x))))
          '(((concat "t " (strong "ab")) 0 1 0 1)
            ((concat "t " (math "ab")) 0 1 0 1)
            ((tabular (tformat (table (row (cell "ab")))))
             0 0 0 0 0 0 1))))
      (list (lambda () (insert by))
            (lambda ()
              (clipboard-set "editing-test" (stree->tree by))
              (clipboard-paste "editing-test"))))
    (clipboard-clear "editing-test")
    ;; a block goes before or after the tag, not into it
    (let* ((block '(quotation (document "P" "Q"))))
      (for-each
        (lambda (tag)
          (check-at (lambda () (insert block))
                    `(document "u" ,tag "v") '(1 0)
                    `(document "u" ,block ,tag "v"))
          (check-at (lambda () (insert block))
                    `(document "u" ,tag "v") '(1 1)
                    `(document "u" ,tag ,block "v")))
        '((hidden "b") (hidden (document "b" "c")) (strong "b"))))
    ;; Return
    (for-each
      (lambda (tag)
        (check-at kbd-return `(document "u" ,tag "v") '(1 0)
                  `(document "u" "" ,tag "v"))
        (check-at kbd-return `(document "u" ,tag "v") '(1 1)
                  `(document "u" ,tag "" "v")))
      '((hidden "b") (hidden (document "b" "c")) (strong "b")))
    ;; a refused insertion does not remove the selection
    (with-buffer-body '(document (concat "t " (strong "abc")))
      (lambda ()
        (edit (selection-set (at 0 1 0 1) (at 0 1 0 2)))
        (edit (insert by))
        (check= (body) '(document (concat "t " (strong "abc"))))
        (check-true (selection-active-any?))
        (edit (selection-cancel))))
    ;; where it is possible, a selection is replaced
    (with-buffer-body '(document "abc")
      (lambda ()
        (edit (selection-set (at 0 1) (at 0 2)))
        (edit (insert by))
        (check= (body) '(document "aP" "Qc"))))
    ;; a selection cut up to a tag with an inner border (it starts right
    ;; after the tag, or ends right before it): the cut leaves the cursor in
    ;; the tag, the paragraphs go at the border of the tag (#711)
    (let* ((block '(quotation (document "P" "Q")))
           (try (lambda (how doc a b res)
                  (with-buffer-body doc
                    (lambda ()
                      (clipboard-set "editing-test" (stree->tree by))
                      (edit (selection-set (apply at a) (apply at b)))
                      (edit (how))
                      (check= (body) res)
                      (edit (undo 0))
                      (check= (body) doc))))))
      (for-each
        (lambda (tag)
          (for-each
            (lambda (how)
              (try how `(document (concat "z" ,tag "abc")) '(0 2 0) '(0 2 3)
                   `(document (concat "z" ,tag "P") "Q"))
              (try how `(document (concat "z" ,tag "abc")) '(0 2 0) '(0 2 2)
                   `(document (concat "z" ,tag "P") "Qc"))
              (try how `(document (concat "abc" ,tag "z")) '(0 0 0) '(0 0 3)
                   `(document "P" (concat "Q" ,tag "z")))
              (try how `(document (concat "z" ,tag "abc")) '(0 0 0) '(0 0 1)
                   `(document "P" (concat "Q" ,tag "abc"))))
            (list (lambda () (insert by))
                  (lambda () (clipboard-paste "editing-test"))))
          (try (lambda () (insert block))
               `(document (concat "z" ,tag "abc")) '(0 2 0) '(0 2 3)
               `(document (concat "z" ,tag) ,block))
          (try (lambda () (insert block))
               `(document (concat "abc" ,tag "z")) '(0 0 0) '(0 0 3)
               `(document ,block (concat ,tag "z"))))
        '((hidden "b") (freeze "b") (unfreeze "b") (ignore "b") (shown "b")
          (table (row (cell "b"))) (expand* "foo" "b"))))
    ;; a selection of cells: the cut empties the cells, which then have no
    ;; place for paragraphs; nothing changes, and the selection is kept
    (let* ((cells '(document (tabular (tformat (table (row
                      (cell (document "ef" "gh")) (cell (strong "ij"))))))))
           (a '(0 0 0 0 0 0 0 0)) (b '(0 0 0 0 1 0 0 2)))
      (for-each
        (lambda (how)
          (with-buffer-body cells
            (lambda ()
              (buffer-pretend-saved (current-buffer))
              (clipboard-set "editing-test" (stree->tree by))
              (let ((n (undo-possibilities)))
                (edit (selection-set (apply at a) (apply at b)))
                (edit (how))
                (check= (body) cells)
                (check-true (selection-active-any?))
                ;; (no undo entry, and not modified)
                (check= (undo-possibilities) n)
                (check-false (buffer-modified? (current-buffer))))
              (edit (selection-cancel)))))
        (list (lambda () (insert by))
              (lambda () (insert '(quotation (document "P" "Q"))))
              (lambda () (clipboard-paste "editing-test"))))
      ;; text still replaces the cells
      (with-buffer-body cells
        (lambda ()
          (edit (selection-set (apply at a) (apply at b)))
          (edit (insert "xx"))
          (check= (body) '(document (tabular (tformat (table (row
                                       (cell "xx"))))))))))
    ;; the refusal cancels the cut only: changes made earlier in the same
    ;; editing step, here and in another buffer, stay and can be undone;
    ;; the redo list is kept
    (let* ((doc '(document "hello" (tabular (tformat (table (row
                   (cell (document "ef" "gh")) (cell (strong "ij"))))))))
           (typed (cons 'document (cons "helloXY" (cddr doc))))
           (ca '(1 0 0 0 0 0 0 0)) (cb '(1 0 0 0 1 0 0 2)))
      (for-each
        (lambda (how)
          (with-buffer-body doc
            (lambda ()
              (clipboard-set "editing-test" (stree->tree by))
              (edit (go-to (at 0 5))
                    (insert "XY")
                    (selection-set (apply at ca) (apply at cb))
                    (how))
              (check= (body) typed)
              (check-true (selection-active-table?))
              (edit (selection-cancel))
              (edit (undo 0))
              (check= (body) doc))))
        (list (lambda () (insert by))
              (lambda () (insert '(quotation (document "P" "Q"))))
              (lambda () (clipboard-paste "editing-test"))))
      (with-buffer-body doc
        (lambda ()
          (let* ((a (current-buffer)) (b (new-buffer)))
            (switch-to-buffer* b)
            (buffer-set-body b (stree->tree '(document "bee")))
            (go-start)
            (update-forced)
            (switch-to-buffer* a)
            (update-forced)
            (clipboard-set "editing-test" (stree->tree by))
            (edit (switch-to-buffer* b)
                  (go-to (append (buffer-path) '(0 3)))
                  (insert "ZZ")
                  (switch-to-buffer* a)
                  (selection-set (apply at ca) (apply at cb))
                  (insert by))
            (check= (body) doc)
            (switch-to-buffer* b)
            (check= (body) '(document "beeZZ"))
            (switch-to-buffer* a)
            (edit (selection-cancel)))))
      ;; no earlier change: nothing to undo, redo kept, a saved buffer stays
      ;; saved and the selection is the same
      (with-buffer-body doc
        (lambda ()
          (clipboard-set "editing-test" (stree->tree by))
          (edit (go-to (at 0 5)) (insert "XY"))
          (edit (undo 0))
          (buffer-pretend-saved (current-buffer))
          (let ((n (undo-possibilities)) (r (redo-possibilities)))
            (edit (selection-set (apply at ca) (apply at cb)))
            (let ((s (list (selection-get-start) (selection-get-end))))
              (edit (insert by))
              (check= (body) doc)
              (check= (undo-possibilities) n)
              (check= (redo-possibilities) r)
              (check-false (buffer-modified? (current-buffer)))
              (check= (list (selection-get-start) (selection-get-end)) s))
            (edit (selection-cancel))))))
    ;; block cells (hyphenated cells, wide-tabular): the cleared first cell
    ;; holds paragraphs again, so they go in when it was a document; with a
    ;; plain first cell nothing changes
    (let* ((rows (lambda (c1) `(table (row (cell ,c1) (cell "cd"))
                                      (row (cell "ef") (cell "gh")))))
           ;; (all the cells are made documents)
           (done (lambda (c1) `(table (row (cell ,c1) (cell (document "")))
                                      (row (cell (document "ef"))
                                           (cell (document "gh"))))))
           (hy (lambda (m c1) `(document (tabular (tformat
                  (cwith "1" "-1" "1" "-1" "cell-hyphen" ,m) ,c1)))))
           (wide (lambda (c1) `(document (wide-tabular (tformat ,c1)))))
           (tried (lambda (doc a b how res)
                    (with-buffer-body doc
                      (lambda ()
                        (clipboard-set "editing-test" (stree->tree by))
                        (let ((before (body)))
                          (edit (selection-set (apply at a) (apply at b)))
                          (edit (how))
                          (check= (body) (or res before))
                          (when res
                            (edit (undo 0))
                            (check= (body) before))
                          (when (not res)
                            (check-true (selection-active-any?)))
                          (edit (selection-cancel))))))))
      (for-each
        (lambda (how)
          (for-each
            (lambda (m)
              (tried (hy m (rows '(document "ab" "a2"))) '(0 0 1 0 0 0 0 0)
                     '(0 0 1 0 1 0 1) how
                     (hy m (done '(document "P" "Q"))))
              (tried (hy m (rows "ab")) '(0 0 1 0 0 0 0) '(0 0 1 0 1 0 1)
                     how #f))
            '("t" "b" "c"))
          (tried (wide (rows '(document "ab" "a2"))) '(0 0 0 0 0 0 0 0)
                 '(0 0 0 0 1 0 1) how (wide (done '(document "P" "Q"))))
          (tried (wide (rows "ab")) '(0 0 0 0 0 0 0) '(0 0 0 0 1 0 1)
                 how #f))
        (list (lambda () (insert by))
              (lambda () (clipboard-paste "editing-test")))))
    (clipboard-clear "editing-test")
    ;; a selection which starts inside a tag and ends outside it: the cut
    ;; starts before the tag, where paragraphs can go
    ;; (setting a clipboard cancels the selection)
    (clipboard-set "editing-test" (stree->tree by))
    (for-each
      (lambda (x)
        (let* ((how (car x)) (res (cdr x)))
          (with-buffer-body '(document (concat "some " (strong "bold")
                                               " text after"))
            (lambda ()
              (edit (selection-set (at 0 1 0 1) (at 0 2 4)))
              (edit (how))
              (check= (body) (car res))))
          (with-buffer-body '(document (concat "some " (strong "bold") " t")
                                       "next")
            (lambda ()
              (edit (selection-set (at 0 1 0 1) (at 1 2)))
              (edit (how))
              (check= (body) (cadr res))))))
      (list (list (lambda () (clipboard-paste "editing-test"))
                  '(document "some P" "Qt after")
                  '(document "some P" "Qxt"))
            (list (lambda () (insert '(quotation (document "P" "Q"))))
                  '(document "some " (quotation (document "P" "Q")) "t after")
                  '(document "some " (quotation (document "P" "Q")) "xt"))))
    (clipboard-clear "editing-test")
    ;; a block after text, before a tag which holds paragraphs: not in the tag
    (let* ((block '(quotation (document "P" "Q"))))
      (for-each
        (lambda (tag)
          (check-at (lambda () (insert block))
                    `(document (concat "w" ,tag)) '(0 0 1)
                    `(document "w" ,block ,tag)))
        '((hidden (document "b" "c")) (ignore (document "b" "c"))
          (freeze (document "b" "c")) (shown (document "b" "c"))
          (hidden "b") (strong "b")))
      (for-each
        (lambda (tag)
          (check-at (lambda () (insert block))
                    `(document (concat "w" ,tag "z")) '(0 0 1)
                    `(document "w" ,block (concat ,tag "z"))))
        '((hidden (document "b" "c")) (freeze (document "b" "c")) (strong "b"))))
    ;; before the table format of a tabular, a position of scripts only:
    ;; nothing there, and no stray concat
    (check-at (lambda () (insert by))
              '(document (tabular (tformat (table (row (cell "a")))))) '(0 0 0)
              '(document (tabular (tformat (table (row (cell "a")))))))
    (check-at kbd-return
              '(document (tabular (tformat (table (row (cell "a")))))) '(0 0 0)
              '(document (tabular (tformat (table (row (cell "a")))))))
    ;; can-insert-at?
    (with-buffer-body '(document (concat "t " (strong "ab"))
                                 (tabular (tformat (table (row (cell "c"))))))
      (lambda ()
        (check-true (can-insert-at? (stree->tree by) (at 0 0 1)))
        (check-false (can-insert-at? (stree->tree by) (at 0 1 0 1)))
        (check-false (can-insert-at? (stree->tree by) (at 1 0 0 0 0 0 1)))
        (check-true (can-insert-at? (stree->tree "x") (at 0 1 0 1)))
        ;; (a path which is not in the document)
        (check-false (can-insert-at? (stree->tree by) (at 7 7)))))))

;; The start of a line which begins with a tag with an inner border (hidden)
;; is the position just after the tag, and the keyboard reaches it: go-start,
;; go-left from the next character. Return there, and the paragraphs and
;; blocks inserted there, aborted TeXmacs (#712): the line was split in the
;; string, which put an empty string beside the tag, and the cursor was then
;; corrected into the tag. A crash aborts the whole suite, so the group is
;; run just after test-insert-paragraphs.
(define (test-insert-line-start)
  (check-group "insert at the start of a line")
  (let* ((by '(document "P" "Q"))
         (block '(quotation (document "P" "Q")))
         ;; the action and the document it makes from the tag
         (cases
          (list (cons (lambda () (kbd-return))
                      (lambda (tag) `(document ,tag "z")))
                (cons (lambda () (insert-raw-return))
                      (lambda (tag) `(document ,tag "z")))
                (cons (lambda () (insert by))
                      (lambda (tag) `(document (concat ,tag "P") "Qz")))
                (cons (lambda () (insert block))
                      (lambda (tag) `(document ,tag ,block "z")))
                (cons (lambda () (make 'itemize))
                      (lambda (tag)
                        `(document ,tag (itemize (document "")) "z"))))))
    (for-each
      (lambda (tag)
        (for-each
          (lambda (x)
            (with-buffer-body `(document (concat ,tag "z"))
              (lambda ()
                ;; the position is reached by the keyboard: applying the
                ;; changes to the view puts the cursor of go-start there
                (edit (go-start))
                (apply-changes)
                (check= (cursor) '(0 1 0))
                (edit ((car x)))
                (check= (body) ((cdr x) tag))
                (edit (undo 0))
                (check= (body) `(document (concat ,tag "z"))))))
          cases))
      '((hidden "b") (hidden (document "b" "c"))))))

;; A selection which ends at the border of the table, in the table (a path
;; which is the prefix of the start of the selection) made raw_cut index
;; past the end of the path and abort TeXmacs (#712). The cut goes to the
;; end of the table; what an insertion of paragraphs does to such a
;; selection is the business of the check of the selected cells.
(define (test-selection-table-border)
  (check-group "selection ending at a table border")
  (let* ((tab '(tabular (tformat (table (row (cell "ab") (cell "cd"))
                                        (row (cell (document "ef" "gh"))
                                             (cell (strong "ij")))))))
         (cleared '(document (tabular (tformat (table
                      (row (cell "ab") (cell "cd"))
                      (row (cell "") (cell ""))))))))
    (with-buffer-body `(document ,tab)
      (lambda ()
        (edit (selection-set (at 0 0 0 1 0 0 0 0) (at 0 0 0 1)))
        (edit (clipboard-cut "editing-test"))
        (check= (body) cleared)
        (edit (undo 0))
        (check= (body) `(document ,tab))))
    ;; the other border: the cut starts at the start of the table
    (with-buffer-body `(document ,tab)
      (lambda ()
        (edit (selection-set (at 0 0 0 0) (at 0 0 0 0 1 0 0)))
        (edit (clipboard-cut "editing-test"))
        (check-true (tm-func? (cadr (body)) 'tabular))
        (edit (undo 0))
        (check= (body) `(document ,tab))))
    ;; an insertion of paragraphs on such a selection does not abort, and
    ;; leaves a table
    (with-buffer-body `(document ,tab)
      (lambda ()
        (edit (selection-set (at 0 0 0 1 0 0 0 0) (at 0 0 0 1)))
        (edit (insert '(document "P" "Q")))
        (check-true (tm-func? (cadr (body)) 'tabular))))
    (clipboard-clear "editing-test")))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Selection and clipboard
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; select-all, a selection set by paths and read back, copy, cut and paste
;; through a private clipboard, the removal of a selection by backspace.
(define (test-selection)
  (check-group "selection")
  (with-buffer-body '(document "hello world" "second")
    (lambda ()
      (check-false (selection-active-any?))
      (edit (select-all))
      (check-true (selection-active-any?))
      (check= (tree->stree (selection-tree)) '(document "hello world" "second"))
      (edit (selection-cancel))
      (check-false (selection-active-any?))
      ;; a selection inside a string
      (edit (selection-set (at 0 6) (at 0 11)))
      (check-true (selection-active-normal?))
      (check-true (selection-active-small?))
      (check= (tree->stree (selection-tree)) "world")
      (check= (selection-get-start) (at 0 6))
      (check= (selection-get-end) (at 0 11))
      ;; copy and paste; the selection stays after a copy, and go-to does
      ;; not cancel it (a paste would replace it), so it is cancelled first
      ;; (the clipboard has the language of the document, which follows the
      ;; locale: british in en_GB)
      (edit (clipboard-copy "editing-test"))
      (check= (tree->stree (clipboard-get "editing-test"))
              `(tuple "texmacs" "world" "text" ,(get-init "language")))
      (check= (body) '(document "hello world" "second"))
      (check-true (selection-active-any?))
      (edit (selection-cancel) (go-to (at 1 6)) (clipboard-paste "editing-test"))
      (check= (body) '(document "hello world" "secondworld"))
      (check= (cursor) '(1 11))
      ;; cut
      (edit (selection-set (at 0 0) (at 0 6)) (clipboard-cut "editing-test"))
      (check= (body) '(document "world" "secondworld"))
      (check-false (selection-active-any?))
      (check= (tree->stree (clipboard-get "editing-test"))
              `(tuple "texmacs" "hello " "text" ,(get-init "language")))
      (edit (go-end) (clipboard-paste "editing-test"))
      (check= (body) '(document "world" "secondworldhello "))
      ;; a paste replaces the selection
      (edit (selection-set (at 0 0) (at 0 3))
            (clipboard-paste "editing-test"))
      (check= (body) '(document "hello ld" "secondworldhello "))
      ;; backspace removes the selection
      (edit (selection-set (at 1 6) (at 1 11)) (kbd-backspace))
      (check= (body) '(document "hello ld" "secondhello "))
      ;; a selection across paragraphs
      (edit (selection-set (at 0 2) (at 1 3)))
      (check= (tree->stree (selection-tree)) '(document "llo ld" "sec"))
      (edit (clipboard-cut "editing-test"))
      (check= (body) '(document "heondhello "))
      (edit (clipboard-clear "editing-test"))
      (check= (tree->stree (clipboard-get "editing-test")) "none"))))

;; A part of a formula, copied and pasted into a text, stays a formula
;; (#1099), and pasted into a formula, it is not wrapped. The copy keeps the
;; mode it was made in; the TeXmacs format of the clipboard of the system
;; has no room for it, so that the Vue build pasted the copy as text when
;; it came back from there. That path is checked with the clipboard of the
;; system emulated inside TeXmacs (TEXMACS_VUE_CLIPBOARD=emulated, which
;; never touches the clipboard of the user).
(define (check-clipboard-math key)
  (with-buffer-body '(document (math "g(x)+1") "text ")
    (lambda ()
      (edit (selection-set (at 0 0 0) (at 0 0 4)) (clipboard-copy key))
      (check= (tree->stree (tm-ref (clipboard-get key) 1)) "g(x)")
      (check= (tree->stree (tm-ref (clipboard-get key) 2)) "math")
      (edit (selection-cancel) (go-to (at 1 5)) (clipboard-paste key))
      (check= (body) '(document (math "g(x)+1") (concat "text " (math "g(x)"))))
      (edit (go-to (at 0 0 6)) (clipboard-paste key))
      (check= (body) '(document (math "g(x)+1g(x)")
                                (concat "text " (math "g(x)"))))
      (edit (clipboard-clear key)))))

(define (test-clipboard-math)
  (check-group "clipboard math")
  (check-clipboard-math "editing-test")
  (when (vue-gui?)
    (check-group "clipboard math, the system clipboard emulated")
    (let ((old (or (getenv "TEXMACS_VUE_CLIPBOARD") "")))
      (system-setenv "TEXMACS_VUE_CLIPBOARD" "emulated")
      (check-run (lambda () (check-clipboard-math "primary")))
      ;; a paste as verbatim (and the input fields, which paste so) gets the
      ;; text of the clipboard, not the kept tree
      (with-buffer-body '(document (math "g(x)+1") "text ")
        (lambda ()
          (edit (selection-set (at 0 0 0) (at 0 0 4))
                (clipboard-copy "primary"))
          (edit (selection-cancel) (go-to (at 1 5))
                (clipboard-paste-import "verbatim" "primary"))
          (check= (body) '(document (math "g(x)+1") "text g(x)"))
          (edit (clipboard-clear "primary"))))
      ;; an export (Copy to > LaTeX) is pasted back as the text it is
      (with-buffer-body '(document (math "g(x)+1") "text ")
        (lambda ()
          (edit (selection-set (at 0 0 0) (at 0 0 4))
                (clipboard-copy-export "latex" "primary"))
          (edit (selection-cancel) (go-to (at 1 5)) (clipboard-paste "primary"))
          (check= (body) '(document (math "g(x)+1") "text $g (x)$"))
          (edit (clipboard-clear "primary"))))
      (system-setenv "TEXMACS_VUE_CLIPBOARD" old))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Structured editing
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Removing text forwards and backwards (kbd-backspace, kbd-delete,
;; remove-text), and a tag around the cursor (remove-structure-upwards).
(define (test-remove)
  (check-group "remove")
  (with-buffer-body '(document "abcdef" (concat "x" (em "yz") "w"))
    (lambda ()
      (edit (go-to (at 0 3)) (kbd-backspace))
      (check= (tree->stree (tree-ref (buffer-tree) 0)) "abdef")
      (check= (cursor) '(0 2))
      (edit (kbd-delete))
      (check= (tree->stree (tree-ref (buffer-tree) 0)) "abef")
      (check= (cursor) '(0 2))
      (edit (remove-text #t))
      (check= (tree->stree (tree-ref (buffer-tree) 0)) "abf")
      (edit (remove-text #f))
      (check= (tree->stree (tree-ref (buffer-tree) 0)) "af")
      ;; backspace at the start of a paragraph joins it to the previous one
      (edit (go-to (at 1 0 0)) (kbd-backspace))
      (check= (body) '(document (concat "afx" (em "yz") "w")))
      ;; the em around the cursor is removed, its content is kept
      (edit (tree-go-to (tree-ref (buffer-tree) 0 1) 0 1)
            (remove-structure-upwards))
      (check= (body) '(document "afxyzw")))))

;; Making structure: fractions, square roots, scripts, mathematics,
;; sections (make-section), environments (make with a selection wraps it),
;; numbered/unnumbered toggles and variants (numbered-toggle,
;; variant-circulate).
(define (test-structure)
  (check-group "structure")
  (with-buffer-body '(document "")
    (lambda ()
      (edit (make 'math))
      (check= (body) '(document (math "")))
      (check= (get-env "mode") "math")
      (edit (insert "x") (make-fraction) (insert "1"))
      (check= (body) '(document (math (concat "x" (frac "1" "")))))
      (check= (cursor) '(0 0 1 0 1))
      (edit (tree-go-to (tree-ref (buffer-tree) 0 0 1) 1 :start) (insert "2"))
      (check= (body) '(document (math (concat "x" (frac "1" "2")))))
      (edit (tree-go-to (tree-ref (buffer-tree) 0 0 1) :end)
            (make-script #t #t) (insert "n"))
      (check= (body) '(document (math (concat "x" (frac "1" "2") (rsup "n")))))
      (edit (tree-go-to (tree-ref (buffer-tree) 0) :end) (make-sqrt))
      (check= (tree->stree (tree-ref (buffer-tree) 0))
              '(concat (math (concat "x" (frac "1" "2") (rsup "n"))) (sqrt "")))
      ;; the fraction becomes a text fraction and back: variants
      (with t (tree-ref (buffer-tree) 0 0 0 1)
        (edit (variant-circulate t #t))
        (check= (tree->stree (tree-ref (buffer-tree) 0 0 0 1))
                '(tfrac "1" "2"))
        (edit (variant-circulate (tree-ref (buffer-tree) 0 0 0 1) #f))
        (check= (tree->stree (tree-ref (buffer-tree) 0 0 0 1))
                '(frac "1" "2")))))
  (with-buffer-body '(document "Intro" "body text")
    (lambda ()
      ;; a section made on an empty paragraph
      (edit (go-to (at 0 5)) (insert-return) (make-section 'section)
            (insert "Title"))
      (check= (body) '(document "Intro" (section "Title") "body text"))
      (with t (tree-ref (buffer-tree) 1)
        (check-true (numbered-context? t))
        (check-true (numbered-numbered? t))
        (edit (numbered-toggle t))
        (check= (tree->stree (tree-ref (buffer-tree) 1)) '(section* "Title"))
        (check-false (numbered-numbered? (tree-ref (buffer-tree) 1)))
        (edit (numbered-toggle (tree-ref (buffer-tree) 1)))
        (check= (tree->stree (tree-ref (buffer-tree) 1)) '(section "Title"))
        (edit (variant-circulate (tree-ref (buffer-tree) 1) #t))
        (check= (tree->stree (tree-ref (buffer-tree) 1)) '(subsection "Title"))
        (edit (variant-circulate (tree-ref (buffer-tree) 1) #f))
        (check= (tree->stree (tree-ref (buffer-tree) 1)) '(section "Title")))
      ;; an environment around a selected paragraph
      (edit (selection-set (at 2 0) (at 2 9)) (make 'theorem))
      (check= (tree->stree (tree-ref (buffer-tree) 2))
              '(theorem (document "body text")))
      (with t (tree-ref (buffer-tree) 2)
        (edit (numbered-toggle t))
        (check= (tree->stree (tree-ref (buffer-tree) 2))
                '(theorem* (document "body text")))
        (edit (variant-circulate (tree-ref (buffer-tree) 2) #t))
        (check-true (tree-in? (tree-ref (buffer-tree) 2)
                              (variants-of 'theorem*)))
        (check= (tree->stree (tree-ref (buffer-tree) 2 0))
                '(document "body text"))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The environment
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; The initial environment of the document (init-env, get-init, init-has?,
;; init-default), the environment at the cursor (get-env) and with on the
;; selection (make-with).
(define (test-environment)
  (check-group "environment")
  (with-buffer-body '(document (concat "plain " (em "italic") " "
                                       (strong "bold")))
    (lambda ()
      (check-false (init-has? "font-base-size"))
      (with def (get-init "font-base-size")
        (edit (init-env "font-base-size" "12"))
        (check= (get-init "font-base-size") "12")
        (check-true (init-has? "font-base-size"))
        ;; get-env does not see the change: the environment of the
        ;; document is recomputed (typeset_invalidate_env) only when the
        ;; changes are applied to a view with a window
        (check-true (buffer-modified? (current-buffer)))
        (check= (tree->stree (get-init-tree "font-base-size")) "12")
        (edit (init-env-tree "par-first" (stree->tree "2fn")))
        (check= (get-init "par-first") "2fn")
        (edit (init-default "font-base-size" "par-first"))
        (check-false (init-has? "font-base-size"))
        (check-false (init-has? "par-first"))
        (check= (get-init "font-base-size") def))
      ;; the environment at the cursor
      (edit (go-to (at 0 0 2)))
      (check= (get-env "font-shape") "right")
      (check= (get-env "mode") "text")
      (edit (tree-go-to (tree-ref (buffer-tree) 0 1) 0 2))
      (check= (get-env "font-shape") "italic")
      (edit (tree-go-to (tree-ref (buffer-tree) 0 3) 0 2))
      (check= (get-env "font-series") "bold")
      ;; with on a selection
      (edit (selection-set (at 0 0 0) (at 0 0 5)) (make-with "color" "red"))
      (check= (tree->stree (tree-ref (buffer-tree) 0 0))
              '(with "color" "red" "plain"))
      (edit (tree-go-to (tree-ref (buffer-tree) 0 0) 2 2))
      (check= (get-env "color") "red")
      ;; with at the cursor, without a selection: an empty with
      (edit (go-end) (make-with "font-series" "bold") (insert "B"))
      (check= (tree->stree (cAr (tree-children (tree-ref (buffer-tree) 0))))
              '(with "font-series" "bold" "B"))
      (check= (get-env "font-series") "bold"))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Undo and redo
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Each step can be undone and redone, restoring the exact trees and the
;; cursor; undoing back to the saved state makes the buffer unmodified.
(define (test-undo)
  (check-group "undo")
  (with-buffer-body '(document "")
    (lambda ()
      (let* ((s0 (body))
             (s1 (begin (edit (insert "abc")) (body)))
             (c1 (cursor))
             (s2 (begin (edit (make 'frac) (insert "x")) (body)))
             (s3 (begin (edit (go-end) (insert-return) (insert "d")) (body)))
             (s4 (begin (edit (go-to (at 0 0 1)) (kbd-backspace)) (body))))
        (check= s1 '(document "abc"))
        (check= s2 '(document (concat "abc" (frac "x" ""))))
        (check= s3 '(document (concat "abc" (frac "x" "")) "d"))
        (check= s4 '(document (concat "bc" (frac "x" "")) "d"))
        (check-true (> (undo-possibilities) 0))
        (check= (redo-possibilities) 0)
        (edit (undo 0))
        (check= (body) s3)
        (edit (undo 0))
        (check= (body) s2)
        (check-true (> (redo-possibilities) 0))
        (edit (undo 0))
        (check= (body) s1)
        (check= (cursor) c1)
        (edit (redo 0))
        (check= (body) s2)
        (edit (redo 0))
        (check= (body) s3)
        (edit (redo 0))
        (check= (body) s4)
        (check= (redo-possibilities) 0)
        ;; back to the start
        (edit (undo 0)) (edit (undo 0)) (edit (undo 0)) (edit (undo 0))
        (check= (body) s0)
        (check= (undo-possibilities) 0)
        ;; nothing more to undo: no change
        (edit (undo 0))
        (check= (body) s0)
        ;; a new edit after an undo forgets the redo
        (edit (redo 0))
        (check= (body) s1)
        (edit (insert "z"))
        (check= (body) '(document "abcz"))
        (check= (redo-possibilities) 0)
        ;; several changes in one step are undone together
        (edit (insert "1") (insert "2") (insert-return) (insert "3"))
        (check= (body) '(document "abcz12" "3"))
        (edit (undo 0))
        (check= (body) '(document "abcz"))
        ;; the initial environment is not part of the undo history:
        ;; init-env changes a table of the editor, not the document tree
        (edit (init-env "font-base-size" "14"))
        (edit (undo 0))
        (check= (body) '(document "abc"))
        (check= (get-init "font-base-size") "14")))))

;; A note (tree-set-note) goes with its node, not with a plain copy; a node
;; which an undo or a redo puts back has its note again, also when the whole
;; body was replaced (#957)
(define (test-undo-notes)
  (check-group "notes through undo and redo")
  (with-buffer-body '(document "a" "b" "c")
    (lambda ()
      (let* ((b (lambda () (buffer-get-body (current-buffer))))
             (notes (lambda () (map tree-note (tree-children (b))))))
        (tree-set-note (tree-ref (b) 1) "n1")
        (check= (notes) '("" "n1" ""))
        (check= (tree-note (tree-copy (tree-ref (b) 1))) "")
        (edit (tree-remove (b) 1 1))
        (check= (body) '(document "a" "c"))
        (edit (undo 0))
        (check= (body) '(document "a" "b" "c"))
        (check= (notes) '("" "n1" ""))
        (edit (redo 0))
        (check= (body) '(document "a" "c"))
        (edit (undo 0))
        (check= (notes) '("" "n1" ""))
        ;; the body replaced, then put back
        (edit (tree-assign (b) '(document "x" "y")))
        (check= (notes) '("" ""))
        (edit (undo 0))
        (check= (body) '(document "a" "b" "c"))
        (check= (notes) '("" "n1" ""))
        ;; a node assigned loses its note, which comes back with an undo
        (edit (tree-assign (tree-ref (b) 1) "B"))
        (check= (notes) '("" "" ""))
        (edit (undo 0))
        (check= (notes) '("" "n1" ""))
        ;; and the note set on the result of a change is redone with it
        (edit (tree-assign (tree-ref (b) 2) "C"))
        (tree-set-note (tree-ref (b) 2) "n2")
        (edit (undo 0))
        (check= (notes) '("" "n1" ""))
        (edit (redo 0))
        (check= (body) '(document "a" "b" "C"))
        (check= (notes) '("" "n1" "n2"))
        ;; removed
        (tree-set-note (tree-ref (b) 1) "")
        (check= (notes) '("" "" "n2"))))))

;; Saving and undo: after a save the buffer is unmodified, an edit makes it
;; modified, and undoing the edit makes it unmodified again.
(define (test-undo-save)
  (check-group "undo after save")
  (with-buffer-body '(document "")
    (lambda ()
      (let ((f (tmp-file* "undo-save.tm")))
        (edit (insert "saved text"))
        (check-true (buffer-modified? (current-buffer)))
        (edit (save-buffer-as f))
        (check= (current-buffer) f)
        (check-false (buffer-modified? f))
        (edit (insert " more"))
        (check-true (buffer-modified? f))
        (edit (undo 0))
        (check= (body) '(document "saved text"))
        (check-false (buffer-modified? f))
        (edit (redo 0))
        (check-true (buffer-modified? f))
        (edit (undo 0))
        ;; undoing past the save makes it modified again
        (edit (undo 0))
        (check= (body) '(document ""))
        (check-true (buffer-modified? f))
        (edit (redo 0))
        (check-false (buffer-modified? f))))))

;; Each view has its own author, and undo takes back the last step of the
;; author of the view. After an edit in another buffer, the cursor which
;; archive-state records before start-editing still belongs to the author of
;; that buffer; the step which follows belongs to the author of the view all
;; the same. Before, it kept the owner of the cursor: undo then took back the
;; step before it (or, in a buffer whose body a script had set, everything).
(define (test-undo-authors)
  (check-group "undo after editing another buffer")
  (with-buffer-body '(document "")
    (lambda ()
      (let ((a (current-buffer)))
        (edit (insert "a"))
        ;; the body of the new buffer is set under the author of a
        (with-buffer-body '(document "x")
          (lambda ()
            (let ((b (current-buffer)))
              (edit (go-end) (insert '(strong "S")))
              (edit (undo 0))
              (check= (body) '(document "x"))
              (edit (go-end) (insert '(strong "S")))
              (with s (body)
                (switch-to-buffer* a)
                (edit (insert "a"))
                (switch-to-buffer* b)
                (edit (go-end) (insert '(em "W")))
                (check-true (!= (body) s))
                (edit (undo 0))
                (check= (body) s)
                (edit (undo 0))
                (check= (body) '(document "x"))))))))))

;; Clearing the undo history concerns the current buffer only, and a buffer
;; which was saved remains unmodified.
(define (test-undo-clear)
  (check-group "clear undo history")
  (with-buffer-body '(document "")
    (lambda ()
      (let* ((b1 (current-buffer))
             (b2 #f))
        (edit (insert "one"))
        (buffer-pretend-saved b1)
        (check= (undo-possibilities) 1)
        (set! b2 (new-buffer))
        (switch-to-buffer* b2)
        (edit (insert "two"))
        (check-true (buffer-modified? b2))
        (edit (clear-undo-history))
        (check= (undo-possibilities) 0)
        (check= (body) '(document "two"))
        ;; not saved before, not saved after
        (check-true (buffer-modified? b2))
        (check-false (buffer-modified? b1))
        ;; saved before, saved after, and modified by the next change
        (edit (insert "!"))
        (buffer-pretend-saved b2)
        (edit (clear-undo-history))
        (check-false (buffer-modified? b2))
        (edit (insert "?"))
        (check-true (buffer-modified? b2))
        (edit (undo 0))
        (check= (body) '(document "two!"))
        (check-false (buffer-modified? b2))
        ;; the history of the other buffer is still there
        (switch-to-buffer* b1)
        (check= (undo-possibilities) 1)
        (edit (undo 0))
        (check= (body) '(document ""))
        (check-true (buffer-modified? b1))
        (buffer-pretend-saved b1)))))

;; Closing a buffer empties its place in the root tree, and that change
;; belongs to no history: a cancel-editing in another buffer (as after an
;; error in a key press or a menu action) leaves that place as it is,
;; whether it is still free or already holds the body of a newer buffer,
;; here one without a view. It used to put the closed body back there.
(define (test-cancel-closed)
  (check-group "cancel after closing a buffer")
  (with-buffer-body '(document "here")
    (lambda ()
      (let* ((b (current-buffer))
             (a (new-buffer))
             (x (string->url "tmfs://aux/editing-test-cancel-closed"))
             (i #f))
        (switch-to-buffer* a)
        (buffer-set-body a (stree->tree '(document "closed")))
        (update-forced)
        (clear-undo-history)
        (set! i (car (buffer-path)))
        (switch-to-buffer* b)
        (buffer-close a)
        (check= (tree-label (tree-ref (root-tree) i)) 'uninit)
        (buffer-set-body x (stree->tree '(document "newer")))
        (with before (tree->stree (tree-ref (root-tree) i))
          (start-editing)
          (cancel-editing)
          (end-editing)
          (check= (tree->stree (tree-ref (root-tree) i)) before))
        (check= (tree->stree (buffer-get-body x)) '(document "newer"))
        (check= (body) '(document "here"))
        (buffer-close x)))))

;; The changes between mark-start and mark-end are one step of the history;
;; mark-cancel undoes those made since mark-start. A marker which is not in
;; the history, or which cannot be removed, leaves the history and the
;; document as they are.
(define (test-undo-markers)
  (check-group "undo markers")
  ;; several changes between the markers, after a save
  (with-buffer-body '(document "")
    (lambda ()
      (let ((b (current-buffer))
            (m (mark-new)))
        (edit (insert "one"))
        (buffer-pretend-saved b)
        (mark-start m)
        (edit (insert "a"))
        (edit (insert-return))
        (edit (insert "b"))
        (mark-end m)
        (check= (body) '(document "onea" "b"))
        (check= (undo-possibilities) 1)
        (check-true (buffer-modified? b))
        (edit (undo 0))
        (check= (body) '(document "one"))
        (check-false (buffer-modified? b))
        (edit (redo 0))
        (check= (body) '(document "onea" "b"))
        (check-true (buffer-modified? b))
        (edit (undo 0))
        (check-false (buffer-modified? b))
        (edit (undo 0))
        (check= (body) '(document ""))
        (check-true (buffer-modified? b))
        (buffer-pretend-saved b))))
  ;; mark-cancel
  (with-buffer-body '(document "")
    (lambda ()
      (let ((b (current-buffer))
            (m (mark-new)))
        (edit (insert "one"))
        (buffer-pretend-saved b)
        (mark-start m)
        (edit (insert "a"))
        (edit (insert-return))
        (mark-cancel m)
        (check= (body) '(document "one"))
        (check= (undo-possibilities) 1)
        (check-false (buffer-modified? b)))))
  ;; markers which are not in the history
  (for (end (list mark-end mark-cancel))
    (with-buffer-body '(document "")
      (lambda ()
        (let ((b (current-buffer)))
          (edit (insert "one"))
          (edit (insert-return))
          (edit (insert "two"))
          (buffer-pretend-saved b)
          (with n (undo-possibilities)
            (check-true (> n 0))
            (end (mark-new))
            (check= (undo-possibilities) n)
            (check= (body) '(document "one" "two"))
            (check-false (buffer-modified? b)))
          (edit (undo 0))
          (check-true (buffer-modified? b))
          (buffer-pretend-saved b)))))
  ;; a marker under a change which was undone cannot be removed
  (with-buffer-body '(document "")
    (lambda ()
      (let ((b (current-buffer))
            (m (mark-new)))
        (edit (insert "one"))
        (mark-start m)
        (edit (insert "a"))
        (edit (undo 0))
        (check= (body) '(document "one"))
        (check= (redo-possibilities) 1)
        (mark-end m)
        (check= (redo-possibilities) 1)
        (edit (redo 0))
        (check= (body) '(document "onea"))
        (edit (undo 0))
        (check= (body) '(document "one"))
        (check-true (> (undo-possibilities) 0))
        (buffer-pretend-saved b)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Saving and exporting
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (string-contains? s what)
  (and (string? s) (string-search-forwards what 0 s) #t))

(define (doc-part doc tag)
  ;; the part of a document read from a file, such as (body ...)
  (list-find (cdr doc) (lambda (x) (and (pair? x) (== (car x) tag)))))

(define saved-doc
  '(document (section "Results")
             (concat "Some " (em "emphasized") " text and "
                     (math (frac "a" "b")) ".")
             (itemize (document (concat (item) "first")
                                (concat (item) "second")))
             (theorem (document "A statement."))))

;; save-buffer-as renames the buffer and writes the file; the file loads
;; back into the same tree; save-buffer writes later changes; export-buffer
;; writes LaTeX, HTML and plain text holding the text of the document.
(define (test-save)
  (check-group "save")
  (with-buffer-body saved-doc
    (lambda ()
      (let ((f (tmp-file* "save.tm")))
        (edit (init-env "font-base-size" "11"))
        (check-true (buffer-modified? (current-buffer)))
        (edit (save-buffer-as f))
        (check= (current-buffer) f)
        (check-true (url-exists? f))
        (check-false (buffer-modified? f))
        (check-true (string-contains? (string-load f) "emphasized"))
        ;; the file read back
        (with doc (tree->stree (tree-import f "texmacs"))
          (check= (doc-part doc 'body) `(body ,saved-doc))
          ;; the style, followed by the language package of the locale
          ;; (none for English: the style is then "generic" alone)
          (with st (cadr (doc-part doc 'style))
            (check= (if (pair? st) (cadr st) st) "generic"))
          (check-true (string-contains? (object->string (doc-part doc 'initial))
                                        "font-base-size")))
        ;; save-buffer after a change
        (edit (go-end) (insert-return) (insert "Appended."))
        (check-true (buffer-modified? f))
        (edit (save-buffer))
        (check-false (buffer-modified? f))
        (check-true (string-contains? (string-load f) "Appended."))
        ;; reload in a new buffer: the same body and initial environment
        (let ((b (body))
              (g (tmp-file* "save-copy.tm")))
          (system-copy f g)
          (load-buffer g)
          (switch-to-buffer* g)
          (update-forced)
          (check= (body) b)
          (check= (get-init "font-base-size") "11")
          (check-false (buffer-modified? g))
          (buffer-close g)
          (switch-to-buffer f))))))

;; A file changed on disk by another program after it was saved (#818): the
;; buffer knows it (buffer-changed-on-disk?, the same test as the save), the
;; footer says it, with or without changes in the buffer, and a revert takes
;; the version of the disk, after which the buffer is that file again.
(define (rewrite-later f doc)
  ;; write @doc into @f until its date is later than the last save of the
  ;; buffer (the dates of files are in seconds), at most 3 s
  (let ((start (texmacs-time))
        (t (stree->tree `(document (TeXmacs "2.1")
                                   (style (tuple "generic"))
                                   (body ,doc)))))
    (let loop ()
      (tree-export t f "texmacs")
      (when (and (<= (url-last-modified f) (buffer-last-save f))
                 (< (- (texmacs-time) start) 3000))
        (let wait ((t0 (texmacs-time)))
          (when (< (- (texmacs-time) t0) 200) (wait t0)))
        (loop)))))

;; The watch of the file of the current buffer (#818): a change is told
;; when the file has been the same for two looks, once; "Keep mine" forgets
;; it until the file changes again; a reload keeps the cursor and first saves
;; the changes of the buffer in the recovered folder; with the preference,
;; a buffer without changes is reloaded by the watch; a removed file is said,
;; and Save writes it again. (The watch is a timer of the event loop: here
;; its look, disk-watch-tick, is called by hand.)
(define (recovered-files)
  (with dir (url->url "$TEXMACS_HOME_PATH/system/recovered")
    (if (url-exists? dir)
        (map url->string (url-read-directory dir "*.tm"))
        '())))

(define (test-disk-watch)
  (check-group "the watch of a file changed on disk")
  (with-buffer-body '(document "one" "two three")
    (lambda ()
      (let ((f (tmp-file* "watch.tm")))
        (edit (save-buffer-as f :overwrite))
        (disk-check-forget)
        ;; nothing changed: nothing to say, the menu is not there
        (check-false (disk-watch-tick))
        (check-false (disk-watch-tick))
        (check-false (buffer-disk-change f))
        (check-false (current-buffer-disk-change))
        ;; a change: told at the second look, once
        (rewrite-later f '(document "one" "two three four"))
        (check= (buffer-disk-change f) 'changed)
        (check-false (disk-watch-tick))
        (check= (disk-watch-tick) 'told)
        (check-false (disk-watch-tick))
        (with s (disk-change-footer-text)
          (check-true (and (string? s) (string-contains? s "changed on disk"))))
        ;; Keep mine: no notice, the watch forgets what it told
        (disk-change-keep f)
        (check-false (buffer-disk-change f))
        (check-false (disk-change-footer-text))
        (check= (disk-watch-tick) 'cleared)
        (check-false (disk-watch-tick))
        ;; (the save still asks, as before)
        (check-true (buffer-changed-on-disk? f))
        ;; until the file changes again
        (rewrite-later* f '(document "one" "two three four five"))
        (check= (buffer-disk-change f) 'changed)
        ;; Reload: the version of the disk, the cursor where it was
        (go-to-path (at 1 4))
        (check= (disk-change-reload f) #t)
        (update-forced)
        (check= (body) '(document "one" "two three four five"))
        (check-false (buffer-modified? f))
        (check-false (buffer-disk-change f))
        (check= (cursor) '(1 4))
        ;; Reload with changes in the buffer: they go to the recovered
        ;; folder first
        (rewrite-later f '(document "x"))
        (edit (go-to-path (at 1 4)) (insert "MINE"))
        (let* ((before (recovered-files))
               (copy (disk-change-reload f))
               (after (recovered-files)))
          (update-forced)
          (check= (body) '(document "x"))
          (check-false (buffer-modified? f))
          ;; the cursor was beyond the new document: as near as it can be
          (check= (cursor) '(0 1))
          (check-true (url? copy))
          (check= (length after) (+ (length before) 1))
          (when (and (url? copy) (url-exists? copy))
            (with t (tree-import copy "texmacs")
              (check-true (string-contains? (object->string (tree->stree t))
                                            "twoMINE")))
            (system-remove copy)))
        ;; the preference: a buffer without changes is reloaded by the watch,
        ;; one with changes is not
        (with-global disk-auto-reload? (lambda () #t)
          (rewrite-later f '(document "auto"))
          (check-false (disk-watch-tick))
          (check= (disk-watch-tick) 'reloaded)
          (update-forced)
          (check= (body) '(document "auto"))
          (check-false (buffer-disk-change f))
          (rewrite-later f '(document "auto again"))
          (edit (go-end) (insert "!"))
          (check-false (disk-watch-tick))
          (check= (disk-watch-tick) 'told)
          (check= (body) '(document "auto!")))
        (edit (disk-change-reload f))
        (let ((l (recovered-files)))
          ;; (the copy of "auto!")
          (for (x l)
            (when (string-contains? x "watch")
              (system-remove (system->url x)))))
        ;; a file removed on disk: said, Save writes it again
        (system-remove f)
        (check= (buffer-disk-change f) 'removed)
        (disk-check-forget)
        (with s (disk-change-footer-text)
          (check-true (and (string? s) (string-contains? s "removed from disk"))))
        (check-false (disk-watch-tick))
        (check= (disk-watch-tick) 'told)
        (edit (go-end) (insert "?"))
        (save-buffer f)
        (check-true (url-exists? f))
        (check-false (buffer-disk-change f))
        ;; (the save forgot what the watch had told: nothing to clear)
        (check-false (disk-watch-tick))
        ;; with changes here too: the footer says both
        (rewrite-later f '(document "one" "two"))
        (edit (go-end) (insert "!"))
        (disk-check-forget)
        (with s (disk-change-footer-text)
          (check-true (and (string? s) (string-contains? s "and here"))))
        ;; Compare: the file as it is now is the newer version; a second
        ;; change is read again (not the copy kept for the inclusions)
        (edit (disk-change-reload f))
        (rewrite-later f '(document "one" "two" "three"))
        (edit (disk-change-compare f))
        (check= (body) '(document "one" "two"
                                  (version-both (document (version-suppressed))
                                                (document "three"))))
        (edit (disk-change-reload f))
        (check= (body) '(document "one" "two" "three"))
        (rewrite-later f '(document "one" "four"))
        (edit (disk-change-compare f))
        (check-true (string-contains? (object->string (body)) "four"))
        (edit (disk-change-reload f))
        (check= (body) '(document "one" "four"))
        (for (x (recovered-files))
          (when (string-contains? x "watch")
            (system-remove (system->url x))))
        ;; the cursor before an inline tag, which is still there: kept
        (rewrite-later f '(document (concat "ab" (strong "cd") "ef")))
        (edit (disk-change-reload f))
        (go-to-path (at 0 1 0))
        (rewrite-later f '(document (concat "ab" (strong "cd") "efgh")))
        (edit (disk-change-reload f))
        (check= (cursor) '(0 1 0))
        ;; a removed file and a buffer without changes: Save writes it
        (system-remove f)
        (check= (buffer-disk-change f) 'removed)
        (check-false (buffer-modified? f))
        (disk-change-save f)
        (check-true (url-exists? f))
        (check-false (buffer-modified? f))
        (check-false (buffer-disk-change f))
        ;; removed again after that save: said again, even after a Keep
        ;; mine of the first removal; plain Save writes it
        (system-remove f)
        (disk-change-keep f)
        (check-false (buffer-disk-change f))
        (disk-change-save f)
        (check-true (url-exists? f))
        (check-false (buffer-disk-change f))
        (system-remove f)
        (check= (buffer-disk-change f) 'removed)
        ;; (a plain Save of a buffer without changes writes nothing)
        (save-buffer f)
        (check-false (url-exists? f))
        (disk-change-save f)
        (check-true (url-exists? f))
        (check-false (buffer-modified? f))
        ;; a read-only buffer cannot be marked modified: nothing, at once
        (system-remove f)
        (buffer-set-read-only f #t)
        (disk-change-save f)
        (check-false (url-exists? f))
        (buffer-set-read-only f #f)
        (disk-change-save f)
        (check-true (url-exists? f))
        ;; the host of a shared file whose participants made changes: the
        ;; buffer is not modified, but it has changes (shared-files.scm)
        (rewrite-later f '(document "theirs"))
        (disk-check-forget)
        (check-false (buffer-has-changes? f))
        ;; (an edit of its own which was undone is no change, also in the
        ;; host of a shared file, which this buffer may be)
        (edit (go-end) (insert "z"))
        (edit (undo 0))
        (check-false (buffer-modified? f))
        (check-false (buffer-has-changes? f))
        (with-global shared-files-in-use? (lambda () #t)
          (with-global shared-file-dirty? (lambda (u) #t)
            (check-true (buffer-has-changes? f))
            (disk-check-forget)
            (with s (disk-change-footer-text)
              (check-true (and (string? s) (string-contains? s "and here"))))
            (with-global disk-auto-reload? (lambda () #t)
              (check-false (disk-watch-tick))
              (check= (disk-watch-tick) 'told)
              (check-false (buffer-modified? f)))))
        (edit (disk-change-reload f))
        (for (x (recovered-files))
          (when (string-contains? x "watch")
            (system-remove (system->url x))))
        ;; a file which cannot be read: Compare and Reload do nothing
        (when (and (not (os-mingw?)) (not (os-win32?)))
          (rewrite-later f '(document "unreadable"))
          (with b (body)
            (eval-system (string-append "chmod 000 " (raw-quote (url->system f))))
            (check-false (disk-change-reload f))
            (disk-change-compare f)
            (check= (body) b)
            (eval-system (string-append "chmod 644 " (raw-quote (url->system f))))))
        ;; an encrypted document is not reloaded (Revert would show its
        ;; cipher text) nor compared, without asking anything
        (rewrite-later f '(document "plain"))
        (init-env "encryption" "gpg-passphrase")
        (let ((b (body)))
          (check-false (disk-change-reload f))
          (disk-change-compare f)
          (check= (body) b))
        (init-default "encryption")
        (buffer-pretend-saved f)
        ;; a new document with a name that is not a file yet: not removed
        (check-false (buffer-removed-on-disk? (tmp-file "none.tm")))))))

(define (rewrite-later* f doc)
  ;; as rewrite-later, but later than the date of the file as well
  (let ((t0 (url-last-modified f)))
    (let loop ((k 0))
      (rewrite-later f doc)
      (when (and (<= (url-last-modified f) t0) (< k 15))
        (let wait ((s (texmacs-time)))
          (when (< (- (texmacs-time) s) 200) (wait s)))
        (loop (+ k 1))))))

;; The watch of the system (System/Files/file_watch.hpp; kqueue on macOS,
;; inotify on Linux, ReadDirectoryChangesW on Windows): a write, a file put
;; in place by a rename (as editors and git save), a removal and a new file
;; are told by the thread of the watch, which file-watch-drain gives (a GUI
;; is woken and calls file-watch-notify: here the drain is called by hand);
;; the buffers of the files are then looked at, also those which are not
;; shown, and reloaded where they are (the preference)
(define (drain-within ms)
  ;; the files told within @ms milliseconds
  (let ((t0 (texmacs-time)))
    (let loop ()
      (with l (file-watch-drain)
        (if (or (nnull? l) (> (- (texmacs-time) t0) ms)) l
            (let wait ((t1 (texmacs-time)))
              (if (< (- (texmacs-time) t1) 50) (wait t1) (loop))))))))

(define (wait-ms ms)
  (let ((t0 (texmacs-time)))
    (let wait () (when (< (- (texmacs-time) t0) ms) (wait)))))

(define (test-disk-system-watch)
  (check-group "the watch of the system")
  (let ((backend (file-watch-backend))
        (f (tmp-file* "sys.tm"))
        (g (tmp-file* "sys-tmp.tm"))
        (doc (lambda (s) (stree->tree `(document (TeXmacs "2.1")
                                                 (style (tuple "generic"))
                                                 (body (document ,s)))))))
    (tree-export (doc "first") f "texmacs")
    (cond
      ((== backend "none")
       ;; (the browser, Android: the files are polled)
       (check-false (file-watch f)))
      (else
       (when (os-macos?) (check= backend "kqueue"))
       (file-watch-drain)
       (check-true (file-watch f))
       (with s (url->system f)
         (tree-export (doc "second") f "texmacs")
         (check-true (in? s (drain-within 3000)))
         ;; saved through a temporary file and a rename
         (tree-export (doc "third") g "texmacs")
         (system-move g f)
         (check-true (in? s (drain-within 3000)))
         ;; removed, then written again
         (system-remove f)
         (check-true (in? s (drain-within 3000)))
         (tree-export (doc "fourth") f "texmacs")
         (check-true (in? s (drain-within 3000)))
         ;; written again after the rename (the new file is watched)
         (wait-ms 100)
         (file-watch-drain)
         (tree-export (doc "fifth") f "texmacs")
         (check-true (in? s (drain-within 3000)))
         ;; no longer watched: nothing
         (file-unwatch f)
         (tree-export (doc "sixth") f "texmacs")
         (check-false (in? s (drain-within 500))))
       ;; the buffers: a buffer which is not shown is looked at too, and
       ;; reloaded where it is, the current buffer staying current
       (with-buffer-body '(document "shown")
         (lambda ()
           (let ((cur (current-buffer))
                 (before (buffer-list)))
             (tree-export (doc "hidden one") f "texmacs")
             (load-buffer f)
             (switch-to-buffer* cur)
             (check= (current-buffer) cur)
             (with-global file-watch-available? (lambda () #t)
               (disk-watch-sync))
             (file-watch-drain)
             (tree-export (doc "hidden two") f "texmacs")
             (check-true (in? (url->system f) (drain-within 3000)))
             ;; (a file written more than 2 s ago is stable at once)
             (wait-ms 2100)
             (tree-export (doc "hidden three") f "texmacs")
             (wait-ms 2100)
             (disk-watch-pause #f)
             (with-global disk-auto-reload? (lambda () #t)
               (file-watch-notify))
             (disk-watch-pause)
             (check= (current-buffer) cur)
             (check= (tree->stree (buffer-get-body f))
                     '(document "hidden three"))
             (check-false (buffer-modified? f))
             (buffer-close f)
             (check-restore-buffer cur)
             ;; the file of a closed buffer is no longer watched
             (disk-watch-sync)
             (file-watch-drain)
             (tree-export (doc "closed") f "texmacs")
             (check-false (in? (url->system f) (drain-within 500)))
             (disk-watch-reset)
             (check= (length (buffer-list)) (length before)))))
       ;; while the watch is paused, a notice takes the names all the same
       ;; (else no other notice would come) and drops them
       (check-true (file-watch f))
       (file-watch-drain)
       (tree-export (doc "paused") f "texmacs")
       (wait-ms 300)
       (file-watch-notify)
       (check= (file-watch-drain) '())
       (file-unwatch f)))))

;; The files of which a part view is made (its own file, the style of its
;; master, the files which it includes), and the files which the documents
;; include (the cache of the inclusions), watched with those of the buffers
;; (#818, phase 5). The sizes of the versions differ: the dates of the files
;; are in seconds.
(define (test-disk-dependencies)
  (check-group "the files of part views and included files")
  (let* ((m (tmp-file* "dep-master.tm"))
         (c (tmp-file* "dep-one.tm"))
         (c2 (tmp-file* "dep-two.tm"))
         (doc (lambda (style body)
                (stree->tree `(document (TeXmacs "2.1") (style (tuple ,style))
                                        (body ,body)))))
         (write (lambda (u style body) (tree-export (doc style body) u "texmacs")))
         (master '(document (include "dep-one.tm") (include "dep-two.tm") "end"))
         (sys (lambda (l) (map url->system l)))
         (old (current-buffer))
         (before (buffer-list)))
    (write m "book" master)
    (write c "book" '(document (chapter "One") "first"))
    (write c2 "book" '(document (chapter "Two") "two"))
    ;; a part view of the first chapter: its file and the master
    (with pv (string->url (part-url m c))
      (load-buffer pv)
      (check= (sys (buffer-dependencies pv)) (sys (list c m)))
      (check-false (buffer-dependencies-changed? pv))
      (check-false (buffer-disk-change pv))
      ;; a change of its file: told at the second look, as for a file
      (write c "book" '(document (chapter "One") "second one"))
      (check-true (buffer-dependencies-changed? pv))
      (check= (buffer-disk-change pv) 'changed)
      (check-false (disk-look pv))
      (check= (disk-look pv) 'told)
      ;; Reload makes the view again from the files
      (check= (disk-change-reload pv) #t)
      (check-true (string-contains? (object->string (tree->stree (buffer-get-body pv)))
                                    "second one"))
      (check-false (buffer-modified? pv))
      (check-false (buffer-disk-change pv))
      ;; (the reload forgot what the watch had told)
      (check-false (disk-look pv))
      ;; the file written again as it is (another date): not a change
      (write c "book" '(document (chapter "One") "second one"))
      (check-false (buffer-disk-change pv))
      ;; Keep mine: until the files change again
      (write c "book" '(document (chapter "One") "third, longer"))
      (check= (buffer-disk-change pv) 'changed)
      (disk-change-keep pv)
      (check-false (buffer-disk-change pv))
      (write c "book" '(document (chapter "One") "fourth, longer still"))
      (check= (buffer-disk-change pv) 'changed)
      ;; with changes in the view: they go to the recovered folder first
      (edit (go-end) (insert "MINE"))
      (let* ((r0 (recovered-files))
             (copy (disk-change-reload pv)))
        (check-true (url? copy))
        (check= (length (recovered-files)) (+ (length r0) 1))
        (when (and (url? copy) (url-exists? copy)) (system-remove copy)))
      (check-true (string-contains? (object->string (tree->stree (buffer-get-body pv)))
                                    "fourth"))
      ;; Compare is not offered for a part view
      (disk-change-compare pv)
      (check-false (buffer-modified? pv))
      ;; the style of the master changed; the rest of the master is not
      ;; shown in the view
      (write m "article" master)
      (check= (buffer-disk-change pv) 'changed)
      (disk-change-reload pv)
      (check-false (buffer-disk-change pv))
      (write m "article" (append master '("more")))
      (check-false (buffer-disk-change pv))
      ;; the same text as the view shows, written by another program: no
      ;; change (nothing to read again)
      (edit (tree-go-to (tree-ref (buffer-get-body pv) 0 2 1) :end)
            (insert "!"))
      (with t (tm->stree (buffer-get-body pv))
        (check-true (string-contains? (object->string t) "fourth, longer still!")))
      (write c "book" '(document (chapter "One") "fourth, longer still!"))
      (check-false (buffer-disk-change pv))
      ;; and when the view comes to show it after a look said it changed
      (write c "book" '(document (chapter "One") "fourth, longer still!?"))
      (check= (buffer-disk-change pv) 'changed)
      (edit (tree-go-to (tree-ref (buffer-get-body pv) 0 2 1) :end)
            (insert "?"))
      (check-false (buffer-disk-change pv))
      ;; its file removed: Save writes it again
      (system-remove c)
      (check= (buffer-disk-change pv) 'removed)
      (disk-change-save pv)
      (check-true (url-exists? c))
      (check-false (buffer-disk-change pv))
      (buffer-close pv))
    ;; a part view of the master: the files which it includes
    (with pv (string->url (part-url m m))
      (load-buffer pv)
      (check= (sys (buffer-dependencies pv)) (sys (list m c c2)))
      (check-false (buffer-disk-change pv))
      (write c2 "book" '(document (chapter "Two") "two, changed"))
      (check= (buffer-disk-change pv) 'changed)
      (check= (disk-change-reload pv) #t)
      (check-false (buffer-disk-change pv))
      ;; its save writes the files: not a change
      (edit (go-start) (insert "S"))
      (save-buffer pv)
      (check-false (buffer-modified? pv))
      (check-false (buffer-disk-change pv))
      ;; the style of the master (its own file) changed
      (write m "article" master)
      (check= (buffer-disk-change pv) 'changed)
      (disk-change-reload pv)
      (check-false (buffer-disk-change pv))
      ;; a file moved by another program (git mv), the master including it
      ;; under its new name, with changes in the view: Reload keeps them in
      ;; the recovered folder, and the old file is no longer one of the view
      (let ((c3 (tmp-file* "dep-three.tm"))
            (r0 (recovered-files)))
        (edit (go-end) (insert "MYEDIT"))
        (system-move c2 c3)
        (write m "article" '(document (include "dep-one.tm")
                                      (include "dep-three.tm") "end"))
        (check= (buffer-disk-change pv) 'changed)
        (with copy (disk-change-reload pv)
          (check-true (url? copy))
          (check= (length (recovered-files)) (+ (length r0) 1))
          (when (and (url? copy) (url-exists? copy))
            (check-true (string-contains?
                         (object->string (tree->stree (tree-import copy "texmacs")))
                         "MYEDIT"))
            (system-remove copy)))
        (check= (sys (buffer-dependencies pv)) (sys (list m c c3)))
        (check-false (buffer-disk-change pv))
        ;; an included file removed: Reload keeps the include
        (system-remove c3)
        (check= (buffer-disk-change pv) 'changed)
        (check= (disk-change-reload pv) #t)
        (check-false (buffer-disk-change pv)))
      (buffer-close pv))
    (write m "book" master)
    (write c2 "book" '(document (chapter "Two") "two, changed"))
    ;; a document which includes files: the cache of the inclusions is read
    ;; again when one changes, without a question
    (load-buffer m)
    (update-forced)
    (with l (sys (inclusion-files))
      (check-true (and (in? (url->system c) l) (in? (url->system c2) l))))
    ;; (the first look asks the cache, which has the file as it is)
    (check-false (disk-inclusion-look c2))
    (check-false (disk-inclusion-look c2))
    (write c2 "book" '(document (chapter "Two") "two, changed again"))
    ;; (told when the file is the same for two looks)
    (check-false (disk-inclusion-look c2))
    (check= (disk-inclusion-look c2) 'updated)
    (check-true (string-contains? (object->string (tree->stree (tree-load-inclusion c2)))
                                  "changed again"))
    (check-false (disk-inclusion-look c2))
    ;; an included document which includes another one: its name is
    ;; relative to the document which is typeset (dep-b.tm is next to the
    ;; master, not in dep-sub), and that file is the one watched
    (let* ((sub (tmp-file "dep-sub"))
           (n (tmp-file* "dep-nest.tm"))
           (a (tmp-file* "dep-sub/dep-a.tm"))
           (b (tmp-file* "dep-b.tm"))
           (wrong (tmp-file* "dep-sub/dep-b.tm")))
      (when (not (url-exists? sub)) (system-mkdir sub))
      (write n "book" '(document (include "dep-sub/dep-a.tm") "end"))
      (write a "book" '(document "a" (include "dep-b.tm")))
      (write b "book" '(document "b"))
      (load-buffer n)
      (update-forced)
      (check-true (in? (url->string b) (map url->string (inclusion-files))))
      (with-global file-watch-available? (lambda () #t)
        (disk-watch-sync))
      (when (!= (file-watch-backend) "none")
        (file-watch-drain)
        (write b "book" '(document "b, changed"))
        (check-true (in? (url->system b) (drain-within 3000))))
      (check-false (url-exists? wrong))
      ;; a removed included file is said as such
      (system-remove b)
      (with msg #f
        (with-global set-message (lambda (x . l) (set! msg x))
          (disk-inclusion-look b)
          (disk-inclusion-look b))
        (check-true (string-contains? (object->string msg) "removed")))
      (buffer-close n)
      (system-remove a)
      (system-rmdir sub))
    ;; watched with the files of the buffers, and no longer once the
    ;; buffers are closed (the cache of the inclusions keeps them)
    (with-global file-watch-available? (lambda () #t)
      (disk-watch-sync))
    (when (!= (file-watch-backend) "none")
      (file-watch-drain)
      (write c "book" '(document (chapter "One") "watched by the system"))
      (check-true (in? (url->system c) (drain-within 3000))))
    (buffer-close m)
    (check-restore-buffer old)
    (with-global file-watch-available? (lambda () #t)
      (disk-watch-sync))
    (check-true (in? (url->string c) (map url->string (inclusion-files))))
    (when (!= (file-watch-backend) "none")
      (file-watch-drain)
      (write c "book" '(document (chapter "One") "no longer watched"))
      (check-false (in? (url->system c) (drain-within 500))))
    (inclusions-gc)
    (disk-watch-reset)
    (file-watch-drain)
    (check= (length (buffer-list)) (length before))))

(define (test-disk-change)
  (check-group "a file changed on disk")
  ;; a new document without a name, written by its autosave: no notice
  (let ((old (current-buffer))
        (u #f))
    (check-false
     (check-run
      (lambda ()
        (new-buffer)
        (set! u (current-buffer))
        (insert "hello")
        (buffer-pretend-modified u)
        (autosave-buffer u)
        (disk-check-forget)
        (check-false (buffer-changed-on-disk? u))
        (check-false (disk-change-footer-text))
        #f)))
    ;; (closing a buffer without a name leaves its file in texts/scratch)
    (when (and u (url-scratch? u))
      (buffer-pretend-saved u)
      (when (url-exists? u) (system-remove u))
      (buffer-close u))
    (check-restore-buffer old))
  (with-buffer-body '(document "mine")
    (lambda ()
      (let ((f (tmp-file* "disk.tm")))
        (edit (save-buffer-as f :overwrite))
        (disk-check-forget)
        (check-false (buffer-changed-on-disk? f))
        (check-false (disk-change-footer-text))
        (rewrite-later f '(document "theirs"))
        (check-true (buffer-changed-on-disk? f))
        (disk-check-forget)
        (with s (disk-change-footer-text)
          (check-true (and (string? s) (string-contains? s "changed on disk"))))
        ;; with changes in the buffer too
        (edit (go-end) (insert " more"))
        (disk-check-forget)
        (with s (disk-change-footer-text)
          (check-true (and (string? s) (string-contains? s "and here"))))
        ;; a revert: the version of the disk, not modified, not changed
        (revert-buffer-revert f)
        (update-forced)
        (check= (body) '(document "theirs"))
        (check-false (buffer-modified? f))
        (check-false (buffer-changed-on-disk? f))
        (disk-check-forget)
        (check-false (disk-change-footer-text))
        ;; our own save, "Really save?" answered yes: the footer at once
        ;; forgets the notice it had
        (rewrite-later f '(document "theirs again"))
        (disk-check-forget)
        (check-true (string? (disk-change-footer-text)))
        (edit (go-end) (insert " ours"))
        (let* ((asked 0)
               (yes (lambda (prompt default cont)
                      (set! asked (+ asked 1))
                      (cont #t))))
          (with-global user-confirm yes
            (save-buffer-main f))
          (check= asked 1))
        (check-false (buffer-modified? f))
        (check-false (buffer-changed-on-disk? f))
        (check-false (disk-change-footer-text))
        ;; a file replaced by one with an older date (cp -p, a backup) is a
        ;; change too
        (when (and (not (os-mingw?)) (not (os-win32?)))
         (let ((old (tmp-file* "older.tm")))
          (tree-export (stree->tree `(document (TeXmacs "2.1")
                                               (style (tuple "generic"))
                                               (body (document "older"))))
                       old "texmacs")
          (eval-system (string-append "touch -t 202001010000 "
                                      (raw-quote (url->system old))
                                      " && mv " (raw-quote (url->system old))
                                      " " (raw-quote (url->system f))))
          (check-true (< (url-last-modified f) (buffer-last-save f)))
          (check-true (buffer-changed-on-disk? f))
          (revert-buffer-revert f)
          (update-forced)
          (check= (body) '(document "older"))
          (check-false (buffer-changed-on-disk? f))))
        ;; a buffer without a file, and one which is not open
        (check-false (buffer-changed-on-disk? (tmp-file "none.tm")))))))

;; Save as tells the window of the buffer its new url (its file in the
;; title bar, the proxy icon of macOS), also when the file keeps its name in
;; another folder and the title of the buffer does not change: the url was
;; only sent with a new title (set_title_buffer, new_buffer.cpp).
(define (test-save-as-window)
  (check-group "save as: the url of the window")
  (with-buffer-body '(document "a")
    (lambda ()
      (let* ((sub (string-append editing-dir "/sub2"))
             (f (tmp-file* "d.tm"))
             (g (tmp-file* "sub2/d.tm"))
             (h (tmp-file* "sub2/e.tm")))
        (system-mkdir (system->url sub))
        (edit (save-buffer-as f :overwrite))
        (check= (current-buffer) f)
        (check= (window->file (current-window)) f)
        (with title (buffer-get-title f)
          ;; the same file name in another folder: the same title
          (edit (save-buffer-as g :overwrite))
          (check= (current-buffer) g)
          (check= (buffer-get-title g) title)
          (check= (window->file (current-window)) g))
        ;; another file name: another title
        (edit (save-buffer-as h :overwrite))
        (check= (current-buffer) h)
        (check= (window->file (current-window)) h)
        (for-each (lambda (u) (when (url-exists? u) (system-remove u)))
                  (list g h))
        (system-rmdir (system->url sub))))))

;; A file given by the system (the Finder, the Dock, open) replaces the buffer
;; of the current window only while that is the untitled, unmodified buffer
;; of the startup; else it gets a window of its own (#739). Files given at
;; once go one after the other: the first takes the startup buffer, the
;; others new windows. The loaders are replaced by recorders, as opening a
;; real window does not follow headless.
(define (test-open-from-system)
  (check-group "files from the system: the startup buffer or a new window")
  (let* ((old (current-buffer))
         (before (buffer-list))
         (u (new-buffer))
         (a (tmp-file* "sys-a.tm"))
         (b (tmp-file* "sys-b.tm"))
         (c (tmp-file* "sys-c.tm"))
         (calls '())
         (pending '())
         (wait? #f)
         (in-window #f)
         (open-all
          (lambda (names)
            (set! calls '())
            (startup-buffer-release)
            (with-global load-buffer
                (lambda (name . opts)
                  (set! calls (rcons calls (list 'current name)))
                  ;; the file takes the place of the buffer, at once or
                  ;; later (an autosave question waits for an answer)
                  (if wait?
                      (set! pending (rcons pending name))
                      (begin (buffer-rename u name) (set! u name))))
              (with-global load-buffer-in-new-window
                  (lambda (name . opts)
                    (set! calls (rcons calls (list 'new name))))
                (with-global buffer->window
                    (lambda (name) (and (== name in-window) 'win))
                  (for-each load-buffer-from-system names)))))))
    (switch-to-buffer* u)
    ;; the buffer of the startup: untitled and unmodified
    (check-true (startup-buffer?))
    ;; modified, it is not; unmodified again, it is
    (buffer-pretend-modified u)
    (check-false (startup-buffer?))
    (buffer-pretend-saved u)
    (check-true (startup-buffer?))
    ;; a file which is already in a window is not loaded in the startup
    ;; buffer (load-buffer-in-new-window switches to its window)
    (set! in-window a)
    (open-all (list a))
    (check= calls `((new ,a)))
    (set! in-window #f)
    ;; a file which is loaded but hidden (no window) takes the startup buffer
    (open-all (list c))
    (check= calls `((current ,c)))
    ;; several files at once: the first takes the startup buffer, the
    ;; others get windows
    (buffer-close u)
    (set! u (new-buffer))
    (switch-to-buffer* u)
    (open-all (list a b c))
    (check= calls `((current ,a) (new ,b) (new ,c)))
    ;; later, a file never replaces the document of the window
    (open-all (list b))
    (check= calls `((new ,b)))
    (buffer-close u)
    ;; the first file waits for an answer (autosave): the second one,
    ;; arriving before, must not take the same buffer
    (set! u (new-buffer))
    (switch-to-buffer* u)
    (set! wait? #t)
    (open-all (list a b))
    (check= calls `((current ,a) (new ,b)))
    (set! wait? #f)
    (buffer-close u)
    ;; nor does it replace an untitled buffer which was modified
    (set! u (new-buffer))
    (switch-to-buffer* u)
    (buffer-pretend-modified u)
    (open-all (list a))
    (check= calls `((new ,a)))
    (buffer-pretend-saved u)
    (for (x (buffer-list))
      (when (nin? x before) (buffer-close x)))
    (startup-buffer-release)
    (check-restore-buffer old)))

;; A file given by the system (the Finder, the command line, the dialogs of
;; files) is named as it is, by system-literal->url (#905): a star is not a
;; wildcard (a*b.tm did not open when another file matched it), a colon
;; does not separate a list of paths (a:b.tm, shown as a/b.tm by the Finder,
;; opened the file a), and ~ or $x are names. The buffer of such a file is
;; found from the names of its views, never another buffer (a folder named
;; $X next to the folder which $X names). Windows forbids a star or a colon
;; in a name: the group is left out there, and the next one runs instead.
(define (test-open-from-system-literal)
  (check-group "files from the system: names with a star or a colon")
  (unless (or (os-mingw?) (os-win32?))
    (test-open-from-system-literal*)))

;; On Windows, a ; separates a list of paths in system->url, and ~ or $x are
;; expanded; a name of the system (C:\x\a;b.png, a folder $Recycle.Bin)
;; keeps them, with its drive or its server (\\server\share) (#1030). The
;; parse of Windows only exists on Windows (MinGW): the group runs there.
(define (test-open-from-system-literal-windows)
  (check-group "files from the system on Windows: names with ; ~ or $")
  (when (os-mingw?)
    (test-open-from-system-literal-windows*)))

(define (test-open-from-system-literal-windows*)
  (let* ((old (current-buffer))
         (before (buffer-list))
         (sys (lambda (s) (url->system (system-literal->url s))))
         (lit (lambda (name)
                (with u (system-literal->url
                         (string-append editing-dir "\\" name))
                  (set! editing-files (cons u editing-files))
                  u)))
         (doc (lambda (s)
                (string-append "<TeXmacs|2.1>\n\n<\\body>\n  " s
                               "\n</body>\n")))
         ;; e acute, in UTF-8
         (eacute (string (integer->char 195) (integer->char 169))))
    ;; the drive, the server and the separators are those of url_system
    (check= (sys "C:\\x\\a;b.png") "C:\\x\\a;b.png")
    (check= (sys "C:/x/a;b.png") "C:\\x\\a;b.png")
    (check= (sys "C:\\x\\~\\$Recycle.Bin\\a b.tm")
            "C:\\x\\~\\$Recycle.Bin\\a b.tm")
    (check= (sys "C:\\") (url->system (system->url "C:\\")))
    (check= (sys "C:\\x\\") "C:\\x")
    (check= (sys "\\\\srv\\share\\a;b.tm") "\\\\srv\\share\\a;b.tm")
    (check= (url->unix (system-literal->url "//srv/share/a;b.tm"))
            "//srv/share/a;b.tm")
    (check= (sys "d\\a;b.tm") "d\\a;b.tm")
    (check= (sys "C:\\x\\a.tm") (url->system (system->url "C:\\x\\a.tm")))
    ;; the same trees as system->url (the command line compares them)
    (check-true (== (system-literal->url "C:\\x\\a.tm")
                    (system->url "C:\\x\\a.tm")))
    (check-true (== (system-literal->url "\\\\srv\\share\\a.tm")
                    (system->url "\\\\srv\\share\\a.tm")))
    (check-true (== (system-literal->url "//srv/share/a.tm")
                    (system->url "//srv/share/a.tm")))
    (check-true (== (system-literal->url "d\\a.tm") (system->url "d\\a.tm")))
    (check-true (url-rooted? (system-literal->url "C:\\x\\a;b.png")))
    (check-true (url-rooted? (system-literal->url "\\\\srv\\share\\a")))
    (check-false (url-rooted? (system-literal->url "d\\a;b.tm")))
    (check-false (url-or? (system-literal->url "C:\\x\\a;b.png")))
    (check= (url->system (url-tail (system-literal->url "C:\\x\\a;b.png")))
            "a;b.png")
    (check= (url->system (url-tail (system-literal->url "C:\\x\\~"))) "~")
    (check= (url->system (url-tail (system-literal->url "C:\\x\\$HOME")))
            "$HOME")
    (check= (url-suffix (system-literal->url "C:\\x\\a;b.png")) "png")
    ;; files with such names are found, and open in a buffer of their name;
    ;; the recent files (stored by url->unix) give them back
    (recent-file-list 0)  ; (loads the menus of files, and recent->url)
    (for (x (list "lit-a;b.tm" "~" "$TEMP" "lit a b.tm"
                  (string-append "lit-" eacute ";.tm")))
      (with u (lit x)
        (string-save (doc "w") u)
        (check-true (url-exists? u))
        (check= (url->system (url-tail u)) x)
        (check= (recent->url (url->unix u)) u)
        (load-buffer u)
        (check= (current-buffer) u)
        (check= (tree->stree (buffer-get-body u)) '(document "w"))
        (buffer-close u)))
    (check= (recent->url (url->unix (system->url "C:\\x\\a.tm")))
            (system->url "C:\\x\\a.tm"))
    (for (x (buffer-list))
      (when (nin? x before) (buffer-close x)))
    (check-restore-buffer old)))

(define (test-open-from-system-literal*)
  (let* ((old (current-buffer))
         (before (buffer-list))
         (lit (lambda (name)
                (with u (system-literal->url
                         (string-append editing-dir "/" name))
                  (set! editing-files (cons u editing-files))
                  u)))
         (doc (lambda (s)
                (string-append "<TeXmacs|2.1>\n\n<\\body>\n  " s
                               "\n</body>\n"))))
    (for (x '("lit-a*b.tm" "lit-a-other-b.tm" "lit-c:d.tm" "lit-c"))
      (string-save (doc x) (lit x)))
    ;; the urls are plain names
    (check-false (url-wildcard? (lit "lit-a*b.tm")))
    (check-false (url-or? (lit "lit-c:d.tm")))
    (check= (url->system (lit "lit-c:d.tm"))
            (string-append editing-dir "/lit-c:d.tm"))
    (check-true (url-exists? (lit "lit-a*b.tm")))
    (check-true (url-exists? (lit "lit-c:d.tm")))
    (check= (url->system (url-tail (system-literal->url "/d/~"))) "~")
    (check= (url->system (url-tail (system-literal->url "/d/$HOME"))) "$HOME")
    (check= (url->system (system-literal->url "d/a*b.tm")) "d/a*b.tm")
    (check-false (url-rooted? (system-literal->url "d/a*b.tm")))
    (check= (url->system (system-literal->url "/")) "/")
    ;; the files open, each in a buffer of its own name, which its views name
    (for (x '("lit-a*b.tm" "lit-c:d.tm"))
      (with u (lit x)
        (load-buffer u)
        (check= (current-buffer) u)
        (check= (tree->stree (buffer-get-body u)) `(document ,x))
        (check= (map view->buffer (buffer->views u)) (list u))
        (buffer-close u)))
    ;; a folder named $X, next to the folder which $X names: the views of
    ;; its file are not those of the other file, which is open too
    (let* ((var "TM_EDITING_LITV")
           (dir (lambda (name)
                  (system-literal->url (string-append editing-dir "/" name))))
           (dollar (string-append "$" var)))
      (system-setenv var (string-append editing-dir "/lit-other"))
      (system-mkdir (dir "lit-other"))
      (system-mkdir (dir dollar))
      (string-save (doc "other") (lit "lit-other/x.tm"))
      (string-save (doc "dollar") (lit (string-append dollar "/x.tm")))
      (with v (lit (string-append dollar "/x.tm"))
        (check= (url->system (url-tail (url-head v))) dollar)
        (load-buffer (lit "lit-other/x.tm"))
        (load-buffer v)
        (check= (current-buffer) v)
        (check= (tree->stree (buffer-get-body v)) '(document "dollar"))
        (check= (map view->buffer (buffer->views v)) (list v))
        (check= (map view->buffer (buffer->views (lit "lit-other/x.tm")))
                (list (lit "lit-other/x.tm"))))
      (for (x (buffer-list))
        (when (nin? x before) (buffer-close x)))
      (for (f (list (lit "lit-other/x.tm") (lit (string-append dollar "/x.tm"))))
        (when (url-exists? f) (system-remove f)))
      (system-rmdir (dir "lit-other"))
      (system-rmdir (dir dollar))
      (system-setenv var ""))
    (for (x (buffer-list))
      (when (nin? x before) (buffer-close x)))
    (check-restore-buffer old)))

;; The file chooser of TeXmacs (utils/misc/file-chooser.scm: Vue without a
;; dialog of the system) lists the names of a folder and makes paths of
;; them as they are (#922): a:b.tm was listed as a, and a click on it gave
;; the list of a and b.tm; a*b.tm was a pattern. Windows forbids these
;; names: the group is left out there.
(define (test-file-chooser-literal)
  (check-group "the file chooser: names with a star or a colon")
  (unless (or (os-mingw?) (os-win32?))
    (test-file-chooser-literal*)))

(define (test-file-chooser-literal*)
  (let* ((dir (string-append editing-dir "/chooser"))
         (home (or (getenv "HOME") ""))
         (lit (lambda (name)
                (system-literal->url (string-append dir "/" name))))
         (files '("ch-a" "ch-a*b.tm" "ch-a-x-b.tm" "ch-a:b.tm" "~"))
         (dirs '("ch-c:d" "~x")))
    (system-mkdir (system-literal->url editing-dir))
    (system-mkdir (lit ""))
    (for (d dirs) (system-mkdir (lit d)))
    (for (f files) (string-save f (lit f)))
    ;; the entries of the folder, by their names (~ is not the home)
    (check= (file-chooser-entries dir '() #f) (cons (cons ".." dirs) files))
    (check= (map (lambda (x) (url->system (url-tail x)))
                 (url-read-directory (lit "") "ch-a:*"))
            '("ch-a:b.tm"))
    ;; the path of a name clicked, as it is
    (check= (file-chooser-path dir "ch-a:b.tm")
            (string-append dir "/ch-a:b.tm"))
    (check= (file-chooser-path dir "ch-a*b.tm")
            (string-append dir "/ch-a*b.tm"))
    (check= (file-chooser-path dir "~") (string-append dir "/~"))
    (check= (string-load (system-literal->url (file-chooser-path dir "~")))
            "~")
    (check= (string-load (system-literal->url (file-chooser-path dir "ch-a:b.tm")))
            "ch-a:b.tm")
    ;; the path of a name typed: also absolute, ~ or ~/...
    (check= (file-chooser-typed-path dir "ch-a:b.tm")
            (string-append dir "/ch-a:b.tm"))
    (check= (file-chooser-typed-path dir "/abs/x.tm") "/abs/x.tm")
    (check= (file-chooser-typed-path "/" "x.tm") "/x.tm")
    (check= (file-chooser-typed-path dir "~/x.tm")
            (string-append home "/x.tm"))
    (check= (file-chooser-typed-path dir "~") home)
    (check= (file-chooser-typed-path dir "~x") (string-append dir "/~x"))
    ;; a folder clicked is entered; one typed may be ~ or ~/..., not ~x
    (check= (file-chooser-directory (file-chooser-path dir "ch-c:d") dir)
            (string-append dir "/ch-c:d"))
    (check= (file-chooser-directory (file-chooser-path dir "~x") dir)
            (string-append dir "/~x"))
    (check= (file-chooser-directory "ch-c:d" dir)
            (string-append dir "/ch-c:d"))
    (check= (file-chooser-directory "~x" dir) (string-append dir "/~x"))
    (check= (file-chooser-directory "~" dir)
            (url->system (system-literal->url home)))
    (check= (file-chooser-entries (string-append dir "/ch-c:d") '() #f)
            '(("..")))
    (for (f files) (system-remove (lit f)))
    (for (d dirs) (system-rmdir (lit d)))
    (system-rmdir (lit ""))))

;; The initial environment belongs to the buffer (#528): a change made in
;; one view of it (init-env, init-default) is in its other views, in
;; buffer-get and in the saved file, and in a view made after it; the
;; buffer stays modified until it is saved. The variables of the window
;; (zoom-factor, page-screen-width) stay those of each view.
(define (initial-value doc var)
  ;; the value of @var in the initial environment of @doc (a document read
  ;; from a file, as an stree), or #f
  (with init (doc-part doc 'initial)
    (and init (pair? (cdr init))
         (with a (list-find (cdadr init)
                            (lambda (x) (and (pair? x) (pair? (cdr x))
                                             (== (cadr x) var))))
           (and a (caddr a))))))

(define (buffer-init-value u var)
  (initial-value (tree->stree (buffer-get u)) var))

(define (file-init-value u var)
  (initial-value (tree->stree (tree-import u "texmacs")) var))

(define (test-views-init)
  (check-group "initial environment in the views of a buffer")
  (let ((old (current-buffer))
        (before (buffer-list))
        (f (tmp-file* "views-init.tm")))
    (tree-export (stree->tree
                  '(document (TeXmacs "2.1") (style (tuple "generic"))
                             (body (document "one"))
                             (initial (collection
                                       (associate "font-base-size" "12")))))
                 f "texmacs")
    (with r (check-run
             (lambda ()
               (load-buffer f)
               (update-forced)
               (let ((v1 (current-view-url))
                     (z1 (get-init "zoom-factor"))
                     (w1 (get-init "page-screen-width")))
                 ;; switching to the buffer shown makes a second view, and
                 ;; switching again goes back to the first one
                 (switch-to-buffer f)
                 (with v2 (current-view-url)
                   (check= (length (buffer->views f)) 2)
                   (check-false (== v1 v2))
                   ;; the variables of the window stay in their view, and
                   ;; do not modify the buffer
                   (edit (init-env "zoom-factor" "1.7"))
                   (edit (init-env "page-screen-width" "123tmpt"))
                   (check= (get-init "zoom-factor") "1.7")
                   (check-false (buffer-modified? f))
                   (switch-to-buffer f)
                   (check= (current-view-url) v1)
                   (check= (get-init "zoom-factor") z1)
                   (check= (get-init "page-screen-width") w1)
                   ;; init-env in the first view reaches the second one
                   (edit (init-env "par-indent" "4fn"))
                   (check-true (buffer-modified? f))
                   (switch-to-buffer f)
                   (check= (current-view-url) v2)
                   (check= (get-init "par-indent") "4fn")
                   (check= (buffer-init-value f "par-indent") "4fn")
                   (check-true (buffer-modified? f))
                   ;; and init-default in the second view the first one
                   (edit (init-default "font-base-size"))
                   (check= (get-init "font-base-size") "10")
                   (switch-to-buffer f)
                   (check= (current-view-url) v1)
                   (check= (get-init "font-base-size") "10")
                   (check= (get-init "par-indent") "4fn")
                   (check-false (buffer-init-value f "font-base-size"))
                   (check= (buffer-init-value f "par-indent") "4fn")
                   (check-true (buffer-modified? f))
                   ;; a view made after the changes has them
                   (with v3 (view-new f)
                     (window-set-view (current-window) v3 #t)
                     (check= (current-view-url) v3)
                     (check= (get-init "par-indent") "4fn")
                     (check= (get-init "font-base-size") "10"))
                   ;; the file saved has them, and not the variables of
                   ;; the window
                   (check-true (buffer-modified? f))
                   (buffer-save f)
                   (check-false (buffer-modified? f))
                   (check= (file-init-value f "par-indent") "4fn")
                   (check-false (file-init-value f "font-base-size"))
                   (check-false (file-init-value f "zoom-factor"))
                   (check-false (file-init-value f "page-screen-width"))
                   ;; a change made after the save, in another view, is
                   ;; saved from this one
                   (switch-to-buffer f)
                   (edit (init-env "par-indent" "2fn"))
                   (switch-to-buffer f)
                   (check= (get-init "par-indent") "2fn")
                   (check-true (buffer-modified? f))
                   (buffer-save f)
                   (check-false (buffer-modified? f))
                   (check= (file-init-value f "par-indent") "2fn")
                   ;; the source mode (preamble) is a setting of the document
                   (edit (init-env "preamble" "true"))
                   (switch-to-buffer f)
                   (check= (get-init "preamble") "true")
                   (edit (init-default "preamble"))
                   (switch-to-buffer f)
                   (check= (get-init "preamble") "false")))))
      (when (and (pair? r) (== (car r) 'error))
        (check-report #f "the group" (object->string r))))
    (for (b (buffer-list))
      (when (nin? b before)
        (buffer-pretend-saved b)
        (buffer-close b)))
    (check-restore-buffer old)))

;; The style belongs to the buffer too (#535): a change of the style made
;; in one view (set-style-tree, add-style-package, remove-style-package) is
;; in its other views, in buffer-get and in the saved file, and in a view
;; made after it; the buffer stays modified until it is saved.
(define (style-of doc)
  ;; the style of @doc (a document as an stree), or #f
  (with st (doc-part doc 'style)
    (and st (pair? (cdr st)) (cadr st))))

(define (test-views-style)
  (check-group "style in the views of a buffer")
  (let ((old (current-buffer))
        (before (buffer-list))
        (f (tmp-file* "views-style.tm")))
    (tree-export (stree->tree
                  '(document (TeXmacs "2.1") (style (tuple "generic"))
                             (body (document "one"))))
                 f "texmacs")
    (with r (check-run
             (lambda ()
               (load-buffer f)
               (update-forced)
               (with v1 (current-view-url)
                 (switch-to-buffer f)
                 (with v2 (current-view-url)
                   (check= (length (buffer->views f)) 2)
                   (check-false (== v1 v2))
                   ;; a style set in the second view reaches the first one
                   (edit (set-style-tree (stree->tree
                                          '(tuple "article" "number-us"))))
                   (check-true (buffer-modified? f))
                   (switch-to-buffer f)
                   (check= (current-view-url) v1)
                   (check= (tree->stree (get-style-tree))
                           '(tuple "article" "number-us"))
                   (check= (style-of (tree->stree (buffer-get f)))
                           '(tuple "article" "number-us"))
                   (check= (tree->stree (buffer-get-style f))
                           '(tuple "article" "number-us"))
                   ;; and the file saved from the first view has it
                   (buffer-save f)
                   (check-false (buffer-modified? f))
                   (check= (style-of (tree->stree (tree-import f "texmacs")))
                           '(tuple "article" "number-us"))
                   ;; a package added in the first view, after the save, is
                   ;; in the second view and saved from it
                   (edit (add-style-package "comment"))
                   (check-true (buffer-modified? f))
                   (switch-to-buffer f)
                   (check= (current-view-url) v2)
                   (check= (get-style-list)
                           '("article" "number-us" "comment"))
                   (check-true (buffer-modified? f))
                   (buffer-save f)
                   (check-false (buffer-modified? f))
                   (check= (style-of (tree->stree (tree-import f "texmacs")))
                           '(tuple "article" "number-us"
                                   "comment"))
                   ;; a package removed in the second view
                   (edit (remove-style-package "number-us"))
                   (switch-to-buffer f)
                   (check= (current-view-url) v1)
                   (check= (get-style-list)
                           '("article" "comment"))
                   ;; a view made after the changes has them
                   (with v3 (view-new f)
                     (window-set-view (current-window) v3 #t)
                     (check= (current-view-url) v3)
                     (check= (get-style-list)
                             '("article" "comment")))
                   (buffer-save f)
                   (check= (style-of (tree->stree (tree-import f "texmacs")))
                           '(tuple "article" "comment"))))))
      (when (and (pair? r) (== (car r) 'error))
        (check-report #f "the group" (object->string r))))
    (for (b (buffer-list))
      (when (nin? b before)
        (buffer-pretend-saved b)
        (buffer-close b)))
    (check-restore-buffer old)))

(define (test-export)
  (check-group "export")
  (with-buffer-body saved-doc
    (lambda ()
      (let ((tex (tmp-file* "export.tex"))
            (html (tmp-file* "export.html"))
            (txt (tmp-file* "export.txt"))
            ;; the HTML export writes the formula as an image
            (img (tmp-file* "export-1.png")))
        (edit (export-buffer tex))
        (check-true (url-exists? tex))
        (with s (string-load tex)
          (check-true (string-contains? s "\\section{Results}"))
          (check-true (string-contains? s "emphasized"))
          (check-true (string-contains? s "\\frac{a}{b}"))
          (check-true (string-contains? s "\\begin{itemize}"))
          (check-true (string-contains? s "\\begin{document}")))
        (edit (export-buffer html))
        (check-true (url-exists? html))
        (with s (string-load html)
          (check-true (string-contains? s "<html"))
          (check-true (string-contains? s "Results"))
          (check-true (string-contains? s "emphasized"))
          (check-true (string-contains? s "<li")))
        (edit (export-buffer txt))
        (check-true (url-exists? txt))
        (with s (string-load txt)
          (check-true (string-contains? s "Results"))
          (check-true (string-contains? s "Some emphasized text"))
          (check-true (string-contains? s "A statement.")))
        ;; exporting does not rename the buffer or change it (the body was
        ;; set by buffer-set-body, which does not modify the buffer)
        (check-false (== (current-buffer) tex))
        (check-false (buffer-modified? (current-buffer)))
        (check= (body) saved-doc)))))

;; The text which a copy gives to the other programs (verbatim-snippet, as
;; selection_set makes it): in code (a verbatim-code, the font tt), ... and
;; the backquote are kept as they are, in UTF-8 where the conversion makes
;; an ellipsis and a quote of them in text.
(define (test-copy-as-text)
  (check-group "copy as text")
  (with-buffer-body '(document (verbatim-code (document "x in {0,...,5} `a`")))
    (lambda ()
      (tree-go-to (tree-ref (buffer-tree) 0 0 0) 3)
      (check= (get-env "font-family") "tt")
      (with r (convert (stree->tree "x in {0,...,5} `a`")
                       "texmacs-tree" "verbatim-snippet"
                       (cons "texmacs->verbatim:encoding" "utf-8"))
        (check= r "x in {0,...,5} `a`")))))

;; A plain text dropped in a paragraph (#918): the interfaces give it to
;; dropped-text and the payload to mouse-drop-event, which inserts it at
;; the cursor as a paste would, its lines as paragraphs and its tabs as
;; spaces. It was inserted in one line, with a dot accent for each newline.
(define (test-drop-text)
  (check-group "dropped plain text")
  (with-buffer-body '(document "xy")
    (lambda ()
      (edit (go-to (at 0 1)))
      (edit (mouse-drop-event 0 0 (dropped-text "a\nb\tc")))
      (check= (body) '(document "xa" "b       cy"))))
  ;; a text which is not the name of a file is inserted, also on one line
  (with-buffer-body '(document "xy")
    (lambda ()
      (edit (go-to (at 0 1)))
      (edit (mouse-drop-event 0 0 (dropped-text "/no/such/file.tm")))
      (check= (body) '(document "x/no/such/file.tmy"))))
  ;; an HTML keeps its links and emphasis (#927)
  (with-buffer-body '(document "xy")
    (lambda ()
      (edit (go-to (at 0 1)))
      (edit (mouse-drop-event 0 0 (dropped-html
                                   "<em>a</em> <a href=\"http://x.org\">b</a>"
                                   "a b")))
      (check= (body) '(document (concat "x" (em "a") " "
                                        (hlink "b" "http://x.org") "y")))))
  ;; the interfaces give a drop with HTML as (dropped-html html text):
  ;; its HTML in a text, its plain text in code, as a paste does (#927)
  (with drop '(dropped-html "<span>def f():\n    return 1</span>"
                            "def f():\n    return 1")
    (with-buffer-body '(document "xy")
      (lambda ()
        (edit (go-to (at 0 1)))
        (edit (mouse-drop-event 0 0 (stree->tree drop)))
        (check= (body) '(document "xdef f(): return 1y"))))
    (with-buffer-body '(document (cpp-code (document "xy")))
      (lambda ()
        (edit (go-to (at 0 0 0 1)))
        (update-forced)
        (edit (mouse-drop-event 0 0 (stree->tree drop)))
        (check= (body) '(document (cpp-code (document "xdef f():"
                                                      "    return 1y")))))))
  ;; a drop with HTML only: in code, the text of its HTML
  (with-buffer-body '(document (cpp-code (document "xy")))
    (lambda ()
      (edit (go-to (at 0 0 0 1)))
      (update-forced)
      (edit (mouse-drop-event 0 0 (stree->tree
                                   '(dropped-html "<b>q</b>z" ""))))
      (check= (body) '(document (cpp-code (document "xqzy"))))))
  ;; a drop which gives nothing is not an editing step
  (with-buffer-body '(document "xy")
    (lambda ()
      (edit (go-to (at 0 1)))
      (with m (buffer-modified? (current-buffer))
        (edit (mouse-drop-event 0 0 (stree->tree
                                     '(dropped-html "<p></p>" ""))))
        (check= (body) '(document "xy"))
        (check= (buffer-modified? (current-buffer)) m)))))

;; Tab in the input of a Scheme session completes the symbol before the
;; cursor (#1100). cursor-word took the end of the word counted from the
;; cursor for an index in the input, so that inside parentheses, a
;; delimiter after the cursor, (scheme-|), it asked for a substring which
;; ends before it starts, and Tab did nothing.
(define (scheme-session-input text)
  `(document (session "scheme" "default"
               (document (input "Scheme] " (document ,text))))))

(define (check-scheme-session-tab text pos expected)
  ;; Tab pressed with the cursor at @pos of @text gives @expected
  (with-buffer-body (scheme-session-input text)
    (lambda ()
      (with t (tree-ref (buffer-tree) 0 2 0 1 0)
        (tree-go-to t pos)
        (update-forced)
        (check= (cursor-word) "scheme-completions-rebui")
        (edit (keyboard-press "tab" 0))
        (check= (tree->stree t) expected)))))

(define (test-scheme-session-completion)
  (check-group "Tab completion in a Scheme session")
  ;; inside parentheses, before the closing one
  (check-scheme-session-tab "(scheme-completions-rebui)" 25
                            "(scheme-completions-rebuild)")
  ;; before a closing parenthesis and something else
  (check-scheme-session-tab "(f (scheme-completions-rebui) 1)" 28
                            "(f (scheme-completions-rebuild) 1)")
  ;; after an opening parenthesis without the closing one
  (check-scheme-session-tab "(scheme-completions-rebui" 25
                            "(scheme-completions-rebuild")
  ;; at the top level
  (check-scheme-session-tab "scheme-completions-rebui" 24
                            "scheme-completions-rebuild")
  ;; a prefix of several symbols: the first Tab starts the completion,
  ;; the next ones go through the symbols, the parenthesis kept after them
  (with-buffer-body (scheme-session-input "(scheme-completions-)")
    (lambda ()
      (with t (tree-ref (buffer-tree) 0 2 0 1 0)
        (tree-go-to t 20)
        (update-forced)
        (check= (cursor-word) "scheme-completions-")
        (edit (keyboard-press "tab" 0))
        (check-true (complete-mode?))
        (edit (keyboard-press "tab" 0))
        (with s (tree->stree t)
          (check-true (string-starts? s "(scheme-completions-"))
          (check-true (> (string-length s) 21))
          (check-true (string-ends? s ")")))
        (edit (keyboard-press "escape" 0))))))

;; The word under the cursor ends at the next delimiter after the cursor,
;; counted in the whole line: it was counted from the cursor, which cut
;; (abc def) at the cursor after a or gave an error (#1100).
(define (check-cursor-word text pos expected)
  (with-buffer-body `(document (scheme-code (document ,text)))
    (lambda ()
      (tree-go-to (tree-ref (buffer-tree) 0 0 0) pos)
      (update-forced)
      (check= (cursor-word) expected))))

(define (test-cursor-word)
  (check-group "the word under the cursor")
  (check-cursor-word "abc def" 1 "abc")
  (check-cursor-word "abc def" 0 "abc")
  (check-cursor-word "abc def" 3 "abc")
  (check-cursor-word "abc def" 4 "def")
  (check-cursor-word "abc def" 7 "def")
  (check-cursor-word "(f (abc-d) 1)" 5 "abc-d")
  (check-cursor-word "(f (abc-d) 1)" 9 "abc-d")
  (check-cursor-word "(f (abc-d) 1)" 4 "abc-d")
  (check-cursor-word "(f (abc-d) 1)" 3 "")
  (check-cursor-word "" 0 ""))

;; select-word selects the word @w found from about the column @col on,
;; and returns its index, or #f when it is not there: the search gives -1
;; then, which was taken for an index, and the selection went to -1
;; (#1100); an empty word was found after the end of the line.
;; Navigation to a definition and the API documentation use it.
(define (test-select-word)
  (check-group "select-word")
  (with-buffer-body '(document "foo bar foo")
    (lambda ()
      (with t (tree-ref (buffer-tree) 0)
        (check= (select-word "bar" t 7) 4)
        (check-true (selection-active-any?))
        (check= (list (rel (selection-get-start)) (rel (selection-get-end)))
                '((0 4) (0 7)))
        (check= (select-word "foo" t 11) 8)
        (check= (list (rel (selection-get-start)) (rel (selection-get-end)))
                '((0 8) (0 11)))
        (check= (select-word "foo" t 2) 0)
        (selection-cancel)
        (tree-go-to t 5)
        (check-false (select-word "zz" t 5))
        (check-false (select-word "bar" t 10))
        ;; an empty word, as link-navigate gives, after the end of the line
        (check-false (select-word "" t 50))
        (check-false (selection-active-any?))
        (check= (cursor) '(0 5))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The suite
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(tm-define (editing-test-failures)
  (:synopsis "Run the tests of editing and return the number of failures")
  (check-suite "editing")
  (system-mkdir (system->url editing-dir))
  (test-buffers)
  (test-rename-relative)
  (test-delete-view)
  (test-tree-pointers)
  (test-embedded)
  (test-embedded-close)
  (test-embedded-history)
  (test-embedded-history-typed)
  (test-embedded-failed-build)
  (test-load)
  (test-load-large)
  (test-load-from-system-large)
  (test-insert)
  (test-insert-paragraphs)
  (test-insert-line-start)
  (test-selection-table-border)
  (test-cursor)
  (test-bad-cursor)
  (test-mouse-long)
  (test-incomplete-cork)
  (test-selection)
  (test-clipboard-math)
  (test-remove)
  (test-structure)
  (test-environment)
  (test-undo)
  (test-undo-notes)
  (test-undo-save)
  (test-undo-authors)
  (test-undo-clear)
  (test-undo-markers)
  (test-cancel-closed)
  (test-save)
  (test-save-as-window)
  (test-disk-change)
  (test-disk-watch)
  (test-disk-system-watch)
  (test-disk-dependencies)
  (test-open-from-system)
  (test-open-from-system-literal)
  (test-open-from-system-literal-windows)
  (test-file-chooser-literal)
  (test-views-init)
  (test-views-style)
  (test-export)
  (test-copy-as-text)
  (test-far-cursor)
  (test-drop-text)
  (test-scheme-session-completion)
  (test-cursor-word)
  (test-select-word)
  (remove-tmp-files)
  (check-end))
