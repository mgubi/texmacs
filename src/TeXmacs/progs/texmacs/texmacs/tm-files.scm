
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; MODULE      : files.scm
;; DESCRIPTION : file handling
;; COPYRIGHT   : (C) 2001-2021  Joris van der Hoeven
;;
;; This software falls under the GNU general public license version 3 or later.
;; It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
;; in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(texmacs-module (texmacs texmacs tm-files)
  (:use (texmacs texmacs tm-server)
        (texmacs texmacs tm-print)
        (utils library cursor)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Supplementary routines on urls, taking into account the TeXmacs file system
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define cpp-url-last-modified url-last-modified)
(define cpp-url-newer? url-newer?)
(define cpp-buffer-last-save buffer-last-save)

(tm-define (url-last-modified u)
  (if (url-rooted-tmfs? u)
      (tmfs-date u)
      (cpp-url-last-modified u)))

(tm-define (url-newer? u1 u2)
  (if (or (url-rooted-tmfs? u1) (url-rooted-tmfs? u2))
      (let* ((d1 (url-last-modified u1))
             (d2 (url-last-modified u2)))
        (or (and d1 d2 (> d1 d2))
            (and d1 (not d2))))
      (cpp-url-newer? u1 u2)))

(tm-define (url-remove u)
  (if (url-rooted-tmfs? u)
      (tmfs-remove u)
      (system-remove u)))

(tm-define (url-autosave u suf)
  (if (url-rooted-tmfs? u)
      (tmfs-autosave u suf)
      (and (or (url-scratch? u)
               (url-test? u "fw")
               (and (not (url-exists? u))
                    (url-test? u "c")))
           (url-glue u suf))))

(tm-define (url-wrap u)
  (and (url-rooted-tmfs? u)
       (tmfs-wrap u)))

(tm-define (buffer-last-save u)
  (with base (url-wrap u)
    (cond ((not base)
           (cpp-buffer-last-save u))
          ((buffer-exists? base)
           (buffer-last-save base))
          (else (url-last-modified base)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Files changed on disk by another program (#818)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (file-changed-since-save? u)
  ;; the date of the file of the buffer @u is not that of its last load,
  ;; save or revert (buffer-last-save, which is always a date of the file):
  ;; another program wrote it, also with an older date (cp -p, a backup)
  (and-with mod-t (url-last-modified u)
    (and-with save-t (buffer-last-save u)
      (!= mod-t save-t))))

;; The files on disk of which a buffer is made (phase 5 of #818): the file of
;; an ordinary buffer; a part view of a master (part/part-tmfs.scm) is made
;; of its own file, of the master (its style) and of the files which it
;; includes, and says itself whether one of them changed since it read or
;; wrote it (buffer-dependencies-changed?). Other buffers of the TeXmacs
;; file system have no file.
(tm-define (buffer-dependencies u)
  (:synopsis "The files on disk of which the buffer @u is made")
  (if (url-rooted-tmfs? u) (list) (list u)))

(tm-define (buffer-dependencies-changed? u)
  (:synopsis "Did a file of the buffer @u of the TeXmacs file system change?")
  #f)

(tm-define (buffer-dependencies-removed? u)
  (:synopsis "Was a main file of the buffer @u of the TeXmacs file system removed?")
  #f)

(define (file-state u)
  ;; what the file @u is now: (date . size), or removed
  (if (url-exists? u)
      (cons (url-last-modified u) (url-size u))
      'removed))

(tm-define (buffer-changed-on-disk? u)
  (:synopsis "Was the file of the buffer @u changed on disk since it was read?")
  ;; the same test as the save (save-buffer-check-permissions): the date of
  ;; the file is not that of the last load, save or revert of the buffer,
  ;; which our own saves keep up to date.
  ;; A participant of a shared file (docs/shared-files.md) never reads nor
  ;; writes the file and never makes this test at its save (the host does):
  ;; the host's saves reach it only later, by the message (saved), and its
  ;; Revert would read the file and send it to everybody. The host, which
  ;; writes the file and whose saves are its own, says it alone.
  ;; (no stat for a web address: url-test? could download it again)
  ;; A new document without a name has no file of its own: its autosave
  ;; writes one (autosave-buffer) without making it a save, so that the
  ;; date of the last save would never match it.
  (and (url? u)
       (not (url-scratch? u))
       (not (url-rooted-tmfs? u))
       (not (url-rooted-web? u))
       (buffer-exists? u)
       (not (shared-participant? u))
       (url-test? u "fr")
       (file-changed-since-save? u)))

(tm-define (buffer-has-changes? u)
  (:synopsis "Has the buffer @u changes which its file has not?")
  ;; in the host of a shared file, the changes of the participants are
  ;; applied in place, and the modified flag is not to be relied on for
  ;; them (docs/shared-files.md)
  (or (buffer-modified? u)
      (and (shared-files-in-use?) (shared-file-dirty? u))))

;; A file which was there and is no longer (removed or renamed by another
;; program): the buffer had a file (its last save is a date: a new document
;; given a name that is not a file yet has none) which is not there now.
(tm-define (buffer-removed-on-disk? u)
  (:synopsis "Was the file of the buffer @u removed from disk since it was read?")
  (and (url? u)
       (not (url-scratch? u))
       (not (url-rooted-tmfs? u))
       (not (url-rooted-web? u))
       (buffer-exists? u)
       (not (shared-participant? u))
       (and-with save-t (buffer-last-save u)
         (> save-t 0))
       (not (url-exists? u))))

;; "Keep mine": the state of the file the person chose to ignore
;; (disk-state), by buffer; the notice comes back when the file changes
;; again. The save still asks "Really save?" (save-buffer-check-permissions).
(define disk-kept (make-ahash-table))

(define (disk-state u)
  ;; what the file of @u is now: (date . size), or (removed . date of the
  ;; last save of the buffer), so that a removal after a later save is a
  ;; new one; for a part view, the states of its files
  (cond ((url-rooted-tmfs? u) (map file-state (buffer-dependencies u)))
        ((url-exists? u) (cons (url-last-modified u) (url-size u)))
        (else (cons 'removed (buffer-last-save u)))))

(tm-define (buffer-disk-change u)
  (:synopsis "'changed or 'removed when the file of @u changed on disk, else #f")
  ;; and the person did not choose to keep the version of the buffer
  (let ((kept (ahash-ref disk-kept (url->string u))))
    (cond ((url-rooted-tmfs? u)
           ;; (a part view: its own file or its master removed, or one of
           ;; its files changed, #818)
           (and (!= kept (disk-state u))
                (cond ((buffer-dependencies-removed? u) 'removed)
                      ((buffer-dependencies-changed? u) 'changed)
                      (else #f))))
          ((buffer-changed-on-disk? u)
           (and (!= kept (disk-state u)) 'changed))
          ((buffer-removed-on-disk? u)
           (and (!= kept (disk-state u)) 'removed))
          (else #f))))

;; the last check, kept for a second: the footer asks at each update, and a
;; file is looked at (stat) at most once a second
(define disk-check-buffer #f)
(define disk-check-time 0)
(define disk-check-result #f)

(tm-define (current-buffer-disk-change)
  ;; buffer-disk-change of the current buffer, kept for a second
  (with u (current-buffer)
    (when (or (!= u disk-check-buffer)
              (> (- (texmacs-time) disk-check-time) 1000))
      (set! disk-check-buffer u)
      (set! disk-check-time (texmacs-time))
      (set! disk-check-result (and u (buffer-disk-change u))))
    disk-check-result))

(tm-define (current-buffer-changed-on-disk?)
  (== (current-buffer-disk-change) 'changed))

(tm-define (disk-change-footer-text)
  ;; what the footer says while the file of the current buffer was changed
  ;; or removed on disk since the buffer read or wrote it, or #f
  (with ch (current-buffer-disk-change)
    (cond ((== ch 'removed)
           (translate "removed from disk: File > Changed on disk > Save"))
          ((not ch) #f)
          ((buffer-has-changes? (current-buffer))
           (translate "changed on disk (and here): see File > Changed on disk"))
          (else
           (translate "changed on disk: File > Changed on disk > Reload")))))

(tm-define (disk-change-forget u)
  ;; the file of @u is that of the buffer again (a save, a reload)
  (ahash-remove! disk-kept (url->string u))
  (ahash-remove! disk-told (url->string u)))

(tm-define (disk-check-forget)
  ;; the next footer looks at the file again
  (set! disk-check-buffer #f))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; What can be done about a file changed on disk (#818): the menu
;; File > Changed on disk, and the watch
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (cursor-path-valid? p)
  ;; a position in a string (0 to its length) or before or after a tree
  (and (pair? p)
       (path-exists? (cDr p))
       (with t (path->tree (cDr p))
         (if (tree-atomic? t)
             (<= 0 (cAr p) (string-length (tree->string t)))
             (in? (cAr p) '(0 1))))))

(define (go-to-path-near p)
  ;; the end of the deepest subtree on the way to @p
  (cond ((path-exists? (cDr p))
         (tree-go-to (path->tree (cDr p)) :end))
        ((<= (length p) (length (buffer-path)))
         (go-to-path (append (buffer-path) (list 0 0))))
        (else (go-to-path-near (cDr p)))))

(define (go-to-path-clamped p)
  ;; the cursor at @p, or as near as the new document allows
  (if (cursor-path-valid? p)
      (go-to-path p)
      (go-to-path-near p)))

(tm-define (buffer-encrypted? u)
  ;; a document encrypted with a passphrase (security gpg): Revert would
  ;; show its cipher text, and a copy of it elsewhere asks for a passphrase
  (with e (with-buffer u (get-init "encryption"))
    (and (string? e) (!= e ""))))

(tm-define (disk-change-reload . l)
  (:synopsis "Read the buffer again from its file, which changed on disk")
  ;; the changes of the buffer which are thrown away are first saved in the
  ;; recovered folder ($TEXMACS_HOME_PATH/system/recovered), as a reset of a
  ;; shared file does; the cursor stays where it was when it can. Returns
  ;; the copy, #t without one, or #f when nothing was reloaded
  (let* ((u (if (null? l) (current-buffer) (car l)))
         (copy #f)
         (save-recovered-copy* (lambda (u)
                                 (set! copy (save-recovered-copy u))
                                 copy)))
    (cond
      ((buffer-encrypted? u)
       (set-message "An encrypted document is not reloaded: close it and open it again"
                    "Changed on disk")
       #f)
      ((and (buffer-has-changes? u) (not (save-recovered-copy* u)))
       (set-message "The changes of the document could not be saved: not reloaded"
                    "Changed on disk")
       #f)
      (else
        (let ((p (and (== u (current-buffer)) (cursor-path))))
          ;; (not shown if it was not: the watch reloads any buffer)
          (if (if (url-rooted-tmfs? u)
                  ;; (a part view is read from several files)
                  (not (revert-buffer-from-file u))
                  (begin
                    (revert-buffer-from-file u)
                    (or (not (url-test? u "fr")) (buffer-changed-on-disk? u))))
              ;; the file could not be read (revert-buffer-from-file said why):
              ;; the buffer keeps its changes, the copy is not needed
              (begin
                (when (and copy (url-exists? copy)) (system-remove copy))
                #f)
              (begin
                (disk-change-forget u)
                (when (and p (== u (current-buffer)))
                  (catch #t (lambda () (go-to-path-clamped p))
                    (lambda args #f)))
                (with what (if (== u (current-buffer)) "Reloaded from disk"
                               `(concat "Reloaded from disk: "
                                        (verbatim ,(url->system u))))
                  (if copy
                      (set-message
                       `(concat ,what "; your changes were saved in "
                                (verbatim ,(url->system copy)))
                       "Changed on disk")
                      (set-message what "Changed on disk")))
                (or copy #t))))))))

(tm-define (disk-change-keep . l)
  (:synopsis "Keep the version of the buffer: forget this change on disk")
  (with u (if (null? l) (current-buffer) (car l))
    (ahash-set! disk-kept (url->string u) (disk-state u))
    (disk-check-forget)))

(tm-define (disk-change-save . l)
  (:synopsis "Write the buffer to its file, which was removed on disk")
  ;; (a plain Save says that there are no changes to save: the buffer is
  ;; marked as modified first; a read-only buffer, or one without a view,
  ;; which cannot be, is left alone)
  (with u (if (null? l) (current-buffer) (car l))
    (when (not (buffer-modified? u))
      (buffer-pretend-modified u))
    (cond ((and (url-rooted-tmfs? u)
                (with l (buffer-dependencies u)
                  ;; (the first is its own file, which the save writes)
                  (and (pair? l) (not (list-and (map url-exists? (cdr l)))))))
           ;; (a part view whose master or an included file is gone)
           (set-message "A file of this part of a document was removed: it cannot be saved"
                        "Changed on disk"))
          ((buffer-modified? u) (save-buffer u))
          (else (set-message "The document cannot be saved" "Changed on disk")))))

(tm-define (disk-change-compare . l)
  (:synopsis "Compare the buffer with its file, which changed on disk")
  ;; the differences are marked in the buffer and reviewed with the version
  ;; tool, as Version > Compare does (version-compare.scm)
  (with u (if (null? l) (current-buffer) (car l))
    (cond ((buffer-encrypted? u)
           (set-message "An encrypted document is not compared" "Changed on disk"))
          ((url-rooted-tmfs? u)
           ;; (a part view is made of several files)
           (set-message "A part of a document is not compared" "Changed on disk"))
          (else (compare-with-file-on-disk u)))))

;; The watch of the files of the open buffers. The system tells when one
;; of them, or its folder, changes (file-watch, System/Files/file_watch.hpp:
;; kqueue on macOS, inotify on Linux, ReadDirectoryChangesW on Windows, the
;; GUI woken from the thread of the watch), and the buffer of the file is
;; looked at (disk-look). Where the system cannot watch (the browser, a file
;; system without notifications, a GUI which is not woken), the files are
;; looked at by a timer instead: the current buffer every 1.5 s, the others
;; every 3 s; the files the system watches are looked at too, less often
;; (3 s, 6 s), for what it does not tell (disk-safety-look). A change is told when the file has been the same for two
;; looks (0.7 s apart after a notification), which leaves a program that
;; writes it in several steps (a temporary file and a rename, a git
;; checkout) the time to finish: the footer and the File menu are made
;; again then, without a keystroke. With the preference "reload documents
;; changed on disk", a buffer without changes is reloaded instead. Our own
;; saves are not changes: they update the date of the last save of the
;; buffer. Nothing runs in a TeXmacs without a window (-headless), nor
;; while the test suites run (disk-watch-pause); nothing asks anything.
(define-preferences
  ("reload documents changed on disk" "off" noop))

(tm-define (disk-auto-reload?)
  (== (get-preference "reload documents changed on disk") "on"))

(define disk-prev (make-ahash-table))    ; name -> state at the last look
(define disk-told (make-ahash-table))    ; name -> state told
(define disk-watch-paused? #f)

(tm-define (disk-look u)
  (:synopsis "Look at the file of the buffer @u; what was done")
  ;; 'reloaded, 'told, 'cleared, or #f (nothing, or not stable yet)
  (let* ((ch (and u (buffer-exists? u) (buffer-disk-change u)))
         (key (and u (url->string u)))
         (now (and ch (disk-state u)))
         ;; (a file dated 2 s before now or earlier, in whole seconds, is not
         ;; being written: so after
         ;; a switch to a buffer whose file changed earlier)
         (stable? (and now
                       (or (== now (ahash-ref disk-prev key))
                           (and (pair? now) (number? (car now))
                                (<= (car now) (- (current-time) 2))))))
         (current? (and u (== u (current-buffer))))
         (refresh (lambda ()
                    (disk-check-forget)
                    (when current? (notify-change 256)))))
    (if now (ahash-set! disk-prev key now) (when key (ahash-remove! disk-prev key)))
    (cond ((not key) #f)
          ((and (not ch) (ahash-ref disk-told key))
           ;; no longer: the footer and the menu forget it
           (ahash-remove! disk-told key)
           (refresh)
           'cleared)
          ((not stable?) #f)
          ((== (ahash-ref disk-told key) now) #f)
          ((and (== ch 'changed) (not (buffer-has-changes? u))
                (disk-auto-reload?))
           (if (disk-change-reload u)
               (begin
                 (ahash-remove! disk-told key)
                 (ahash-remove! disk-prev key)
                 (refresh)
                 'reloaded)
               ;; (not readable yet, or encrypted: said once, not tried
               ;; again until the file changes again)
               (begin
                 (ahash-set! disk-told key now)
                 (refresh)
                 'told)))
          (else
           (ahash-set! disk-told key now)
           (refresh)
           'told))))

(tm-define (disk-watch-tick)
  ;; one look at the file of the current buffer
  (disk-look (current-buffer)))

;; the files which are watched: name -> 'system (told by the system) or
;; 'poll (looked at by the timer): those of the open buffers (for a part
;; view, the files of which it is made, buffer-dependencies) and the files
;; which the documents include (the cache of the inclusions)
(define disk-watched (make-ahash-table))
;; name -> the url given to file-watch, which file-unwatch is given back:
;; the name read again as an url may give another name of the system (on
;; Windows, it did: the file stayed watched after its buffer was closed)
(define disk-watched-url (make-ahash-table))
(define disk-notified (make-ahash-table)) ; buffer name -> time of the last notice

(define (disk-watchable? u)
  (and (url? u)
       (not (url-scratch? u))
       (not (url-rooted-web? u))
       (buffer-exists? u)
       (or (not (url-rooted-tmfs? u))
           (nnull? (buffer-dependencies u)))))

(define (disk-files u)
  ;; the files of the buffer @u which are watched
  (list-filter (buffer-dependencies u)
               (lambda (f) (not (or (url-rooted-tmfs? f) (url-rooted-web? f))))))

(define (disk-inclusions)
  ;; the files which the open documents include (their tags include, and
  ;; those of the included files which the cache of the inclusions holds),
  ;; on disk; not the other files of the cache, which keeps those of the
  ;; documents closed since
  (let* ((cached (map url->string (inclusion-files)))
         (seen (make-ahash-table))
         (r (list)))
    (define (add! base name)
      (let* ((f (url-relative base name))
             (key (url->string f)))
        (when (and (not (ahash-ref seen key))
                   (not (url-rooted-tmfs? f)) (not (url-rooted-web? f)))
          (ahash-set! seen key #t)
          (set! r (cons f r))
          (when (in? key cached)
            ;; (the includes of an included document are relative to the
            ;; document which is typeset, as the typesetter reads them:
            ;; base_file_name, the master of the buffer)
            (for (n (tree-includes (tree-load-inclusion f)))
              (add! base n))))))
    (for (u (buffer-list))
      (when (and (disk-watchable? u) (not (url-rooted-tmfs? u)))
        (with base (or (buffer-get-master u) u)
          (for (n (tree-includes (buffer-get-body u)))
            (add! base n)))))
    (reverse r)))

(define (disk-watch-file f)
  (with key (url->string f)
    (when (not (ahash-ref disk-watched key))
      (ahash-set! disk-watched-url key f)
      (ahash-set! disk-watched key
                  (if (and (file-watch-available?) (file-watch f))
                      'system 'poll)))))

(define (disk-unwatch-file key)
  (when (== (ahash-ref disk-watched key) 'system)
    (file-unwatch (ahash-ref disk-watched-url key)))
  (ahash-remove! disk-watched key)
  (ahash-remove! disk-watched-url key)
  (ahash-remove! incl-prev key)
  (ahash-remove! incl-done key))

(tm-define (disk-watch-sync)
  (:synopsis "Watch the files of the open buffers and their inclusions, and only those")
  (let* ((l (filter disk-watchable? (buffer-list)))
         (names (map url->string l))
         (files (append (append-map disk-files l) (disk-inclusions)))
         (keys (map url->string files)))
    (for (f files) (disk-watch-file f))
    (for (key (map car (ahash-table->list disk-watched)))
      (when (nin? key keys)
        (disk-unwatch-file key)))
    ;; (what was said of the buffers which were closed)
    (for (t (list disk-prev disk-told disk-kept))
      (for (key (map car (ahash-table->list t)))
        (when (nin? key names)
          (ahash-remove! t key))))))

(define disk-relook (make-ahash-table)) ; name -> #t while a look is due

(define (disk-look-until-stable u n)
  ;; a look now, and again 0.7 s later while the file is still changing
  ;; (and not told yet)
  (with r (disk-look u)
    (with key (url->string u)
      (when (and (not r) (> n 0) (ahash-ref disk-prev key)
                 (!= (ahash-ref disk-prev key) (ahash-ref disk-told key))
                 (not (ahash-ref disk-relook key)))
        (ahash-set! disk-relook key #t)
        (delayed
          (:pause 700)
          (ahash-remove! disk-relook key)
          (when (and (not disk-watch-paused?) (buffer-exists? u))
            (disk-look-until-stable u (- n 1))))))))

;; An included file which changed on disk: the inclusions are read again
;; (inclusions-gc: only the files which changed, whose includes are typeset
;; again), when the file has been the same for two looks, as for the
;; buffers; a short message says it. Nothing is asked: an included file is
;; not edited in the document which includes it.
(define incl-prev (make-ahash-table))  ; name -> state at the last look
(define incl-done (make-ahash-table))  ; name -> state read last

(tm-define (disk-inclusion-look f)
  (:synopsis "Look at the included file @f; 'updated when it was read again")
  (if (nin? (url->string f) (map url->string (inclusion-files)))
      ;; (not read by the cache yet: nothing to read again)
      #f
      (disk-inclusion-look* f)))

(define (disk-inclusion-look* f)
  (let* ((key (url->string f))
         (now (file-state f))
         (prev (ahash-ref incl-prev key))
         (done (ahash-ref incl-done key))
         (stable? (or (== now prev)
                      (and (pair? now) (number? (car now))
                           (<= (car now) (- (current-time) 2))))))
    (ahash-set! incl-prev key now)
    ;; (at the first look, the date of the reading by the cache is not
    ;; known here: the cache is asked, which reads only a file which changed
    ;; since, and costs a stat of each of its files otherwise)
    (cond ((or (== now done) (not stable?)) #f)
          (else
           (ahash-set! incl-done key now)
           (let ((before (tree-load-inclusion f)))
             (inclusions-gc)
             (if (and (in? (url->string f) (map url->string (inclusion-files)))
                      (tree-eq? before (tree-load-inclusion f)))
                 #f
                 (let ((say set-message))
                   (say `(concat ,(if (== now 'removed)
                                      "Included document removed: "
                                      "Included document read again: ")
                                 (verbatim ,(url->system f)))
                        "Changed on disk")
                   'updated)))))))

(define (disk-inclusion-look-until-stable f n)
  (with r (disk-inclusion-look f)
    (let* ((key (url->string f))
           ;; (a file may be a buffer too, with a look of its own)
           (rkey (string-append "include:" key)))
      (when (and (not r) (> n 0)
                 (!= (ahash-ref incl-prev key) (ahash-ref incl-done key))
                 (not (ahash-ref disk-relook rkey)))
        (ahash-set! disk-relook rkey #t)
        (delayed
          (:pause 700)
          (ahash-remove! disk-relook rkey)
          (when (and (not disk-watch-paused?) (ahash-ref disk-watched key))
            (disk-inclusion-look-until-stable f (- n 1))))))))

(tm-define (file-watch-notify)
  ;; the system told that watched files changed (file_watch_dispatch); the
  ;; names are always taken (else no other notice would come), and dropped
  ;; while the watch is paused
  (with l (file-watch-drain)
    (when (not disk-watch-paused?)
      (for (u (filter disk-watchable? (buffer-list)))
        (when (list-or (map (lambda (f) (in? (url->system f) l)) (disk-files u)))
          (ahash-set! disk-notified (url->string u) (texmacs-time))
          (catch #t
            (lambda () (disk-look-until-stable u 10))
            (lambda args (noop)))))
      (for (f (disk-inclusions))
        (when (and (in? (url->system f) l)
                   (ahash-ref disk-watched (url->string f)))
          (catch #t
            (lambda () (disk-inclusion-look-until-stable f 10))
            (lambda args (noop))))))))

(tm-define (disk-watch-reset)
  ;; no file watched any more (the test suites, after they synced)
  (for (key (map car (ahash-table->list disk-watched)))
    (when (== (ahash-ref disk-watched key) 'system)
      (file-unwatch (ahash-ref disk-watched-url key))))
  (set! disk-watched (make-ahash-table))
  (set! disk-watched-url (make-ahash-table))
  (set! incl-prev (make-ahash-table))
  (set! incl-done (make-ahash-table)))

(tm-define (disk-watch-pause . l)
  ;; the watch acts no more (the test suites, check-lib.scm: they call
  ;; disk-look themselves, on their own buffers); (disk-watch-pause #f)
  ;; lets it act again
  (set! disk-watch-paused? (or (null? l) (car l))))

(define disk-watch-started? #f)
(define disk-watch-count 0)

(define (disk-system? f)
  (== (ahash-ref disk-watched (url->string f)) 'system))

(define (disk-rewatch f)
  ;; (a file whose watch was lost: watched again, or polled)
  (with key (url->string f)
    (file-unwatch (or (ahash-ref disk-watched-url key) f))
    (ahash-set! disk-watched-url key f)
    (when (not (file-watch f))
      (ahash-set! disk-watched key 'poll))))

(define (disk-safety-look u)
  ;; a look by the timer at a buffer whose files the system watches: a
  ;; change it did not tell (a network file system, whose changes by other
  ;; machines the system does not see; a folder removed and made again,
  ;; which loses its watch) is found all the same, and the files are
  ;; watched again
  (let* ((key (url->string u))
         (before (ahash-ref disk-prev key))
         (r (disk-look u))
         (after (ahash-ref disk-prev key))
         (heard (ahash-ref disk-notified key)))
    (when (and (or r (and after (!= after before)))
               (or (not heard) (> (- (texmacs-time) heard) 3000)))
      (for (f (disk-files u))
        (when (ahash-ref disk-watched (url->string f))
          (disk-rewatch f))))))

(define (disk-inclusion-safety-look f)
  (let* ((key (url->string f))
         (before (ahash-ref incl-prev key))
         (r (disk-inclusion-look f)))
    (when (or r (and before (!= (ahash-ref incl-prev key) before)))
      (disk-rewatch f))))

(define (disk-watch-timer)
  ;; every 1.5 s: the current buffer if the system does not watch its
  ;; files; every 3 s: the files of the buffers opened or closed meanwhile,
  ;; the other buffers and the included files which the system does not
  ;; watch, and the current buffer if it does; every 6 s, the other buffers
  ;; and included files which the system watches (a look costs a few stats:
  ;; what the system does not tell is found all the same, later)
  (set! disk-watch-count (+ disk-watch-count 1))
  (with cur (current-buffer)
    (with sys? (lambda (u) (list-and (map disk-system? (disk-files u))))
      (when (and cur (disk-watchable? cur))
        (cond ((not (sys? cur)) (disk-look cur))
              ((even? disk-watch-count) (disk-safety-look cur))))
      (when (even? disk-watch-count)
        (disk-watch-sync)
        (for (u (filter disk-watchable? (buffer-list)))
          (when (!= u cur)
            (cond ((not (sys? u)) (disk-look u))
                  ((== (modulo disk-watch-count 4) 0)
                   (disk-safety-look u)))))
        (for (f (disk-inclusions))
          (when (ahash-ref disk-watched (url->string f))
            (cond ((not (disk-system? f)) (disk-inclusion-look f))
                  ((== (modulo disk-watch-count 4) 0)
                   (disk-inclusion-safety-look f)))))))))

(tm-define (disk-watch-start)
  ;; at the start of a TeXmacs with windows (init-texmacs.scm)
  (when (and (not disk-watch-started?) (not (headless?)))
    (set! disk-watch-started? #t)
    (exec-delayed-pause
     (lambda ()
       (when (not disk-watch-paused?)
         (catch #t disk-watch-timer
           (lambda args (noop))))
       1500))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Miscellaneous subroutines
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(tm-define (buffer-missing-style?)
  (with t (tree->stree (get-style-tree))
    (and (pair? t) (== (car t) 'tuple) (null? (cdr t)))))

(tm-define (buffer-set-default-style)
  (with mod? (buffer-modified? (current-buffer))
    (init-style "generic")
    (with lan (get-preference "language")
      (if (!= lan "english") (set-document-language lan)))
    (with psz (get-printer-paper-type)
      (if (!= psz "a4") (init-page-type psz)))
    (with type (get-preference "page medium")
      (if (!= type "papyrus") (init-env "page-medium" type)))
    (when (!= (get-preference "scripting language") "none")
      (lazy-plugin-force)
      (init-env "prog-scripts" (get-preference "scripting language")))
    (when (not mod?)
      (buffer-pretend-saved (current-buffer)))))

(tm-define (propose-name-buffer)
  (with name (url->unix (current-buffer))
    (cond ((not (url-scratch? name)) name)
          ((os-win32?) "")
          (else (string-append (var-eval-system "pwd") "/")))))

(tm-property (choose-file fun text type)
  (:interactive #t))

(tm-define (open-auxiliary aux body . opt-master)
  (let* ((name (aux-name aux))
         (master (if (null? opt-master) (buffer-master) (car opt-master))))
    (aux-set-document aux body)
    (aux-set-master aux master)
    (switch-document name)))

(define-public-macro (with-aux u . prg)
  `(let* ((u ,u)
          (t (tree-import u "texmacs"))
          (name (current-buffer))
          (aux "* Aux *"))
     (aux-set-document aux t)
     (aux-set-master aux u)
     (switch-to-buffer (aux-name aux))
     (with r (begin ,@prg)
       (switch-to-buffer name)
       r)))

(tm-define (buffer-copy buf u)
  (:synopsis "Creates a copy of @buf in @u and return @u")
  (with-buffer buf
    (let* ((styles (get-style-list))
           (init (get-all-inits))
           (refl (list-references))
           (refs (map get-reference refl))
           (body (tree-copy (buffer-get-body buf))))
      (view-new u) ; needed by buffer-focus, used in with-buffer
      (buffer-set-body u body) 
      (with-buffer u
        (set-style-list styles)
        (init-env "global-title" (buffer-get-metadata buf "title"))
        (init-env "global-author" (buffer-get-metadata buf "author"))
        (init-env "global-subject" (buffer-get-metadata buf "subject"))
        (for-each
         (lambda (t)
           (if (tree-func? t 'associate)
               (with (var val) (list (tree-ref t 0) (tree-ref t 1))
                 (init-env-tree (tree->string var) val))))
         (tree-children init))
        (for-each set-reference refl refs))
      u)))

(tm-define (switch-to-buffer* buf)
  (cond ((== buf (current-buffer)) (noop))
        ((nnull? (buffer->windows buf))
         (switch-to-window (car (buffer->windows buf))))
        (else (switch-to-buffer buf))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Saving buffers
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(tm-define current-save-source (url-none))
(tm-define current-save-target (url-none))

;; The document which is being converted and the file which is being written:
;; set by buffer_export and export_tree in C++ for the time of the conversion,
;; none otherwise (a conversion for the clipboard writes no file)

(tm-define (save-source-swap u)
  (with old current-save-source
    (set! current-save-source u)
    old))

(tm-define (save-target-swap u)
  (with old current-save-target
    (set! current-save-target u)
    old))

(tm-define (save-source-url)
  (if (url-none? current-save-source) (current-buffer) current-save-source))

(tm-define (save-target-url)
  (if (url-none? current-save-target) (save-source-url) current-save-target))

(tm-define (url-drop-suffix u)
  (with suf (url-suffix u)
    (if (== suf "") u (url-unglue u (+ (string-length suf) 1)))))

;; The images of a conversion which writes no file are not for the user (the
;; text for an AI, the MathJax of a formula, a label): they go to the temporary
;; folder, under the absolute name. Only a copy to the clipboard keeps them, for
;; the pasted text: next to the document, when it is a file in a folder of the
;; user which can be written, where the bare name will do, otherwise in a folder
;; of the home, which remains after TeXmacs as the pasted text does. The name
;; comes from the document and the content, so that the same copy uses the same
;; file instead of leaving a new one each time.

(tm-define copying-to-clipboard? #f)

(tm-define (copying-to-clipboard-swap flag)
  (with old copying-to-clipboard?
    (set! copying-to-clipboard? flag)
    old))

(tm-define (folder-writable? dir)
  ;; really writing: (url-test? dir "w") only looks at the permission bits,
  ;; which it finds on /etc as well
  (with u (url-append dir (string-append ".texmacs-write-test-"
                                         (number->string (texmacs-time))))
    (string-save "" u)
    (and (url-exists? u)
         (begin (system-remove u) #t))))

(define (document-folder)
  (let* ((b (current-buffer))
         (dir (url-head b)))
    (and (not (url-none? b))
         (not (url-scratch? b))
         (not (url-rooted-web? b))
         (not (url-rooted-tmfs? b))
         (url-exists? b)
         (not (url-descends? dir (get-texmacs-path)))
         (folder-writable? dir)
         dir)))

(tm-define (slashes-of-name s)
  (string-replace s "\\" "/"))

(tm-define (image-name-for-program u)
  ;; the absolute name of @u for LaTeX (and HTML), with slashes on Windows too;
  ;; url->unix would drop the colon of the drive (/D/a/b)
  (slashes-of-name (url->system u)))

(define (clipboard-image-names key suffix)
  (let* ((dir (document-folder))
         (folder (or dir (string->url "$TEXMACS_HOME_PATH/system/images")))
         (id (list 'tuple (url->string (current-buffer)) key))
         (name (string-append "image-" (tree-hash (tm->tree id)) suffix))
         (u (url-append folder name))
         (s (if dir name (image-name-for-program u))))
    (when (not (url-exists? folder)) (system-mkdir folder))
    (set-message `(concat "Image of the copy: " (verbatim ,(url->system u)))
                 "Copy")
    (values u s)))

(define loose-image-serial 0)

(tm-define (loose-image-names key suffix)
  ;; the url and the name in the text of an image with the given @suffix, for
  ;; a conversion without target; @key identifies the content
  (if copying-to-clipboard?
      (clipboard-image-names key suffix)
      (begin
        (set! loose-image-serial (+ loose-image-serial 1))
        (with u (url-append (url-temp-dir)
                            (string-append "image-"
                                           (number->string loose-image-serial)
                                           suffix))
          (if (url-exists? u)
              (loose-image-names key suffix)
              (values u (image-name-for-program u)))))))

(define (buffer-notify-recent name)
  (learn-interactive 'recent-buffer (list (cons "0" (url->unix name)))))

(define (has-faithful-format? name)
  (in? (url-suffix name) '("tm" "ts" "tp" "stm" "tmml" "scm" "")))

(tm-define (version-notify-saved name)
  (:synopsis "Hook for versioning tools, called after saving @name")
  (noop))

(define (save-buffer-post name opts)
  ;;(display* "save-buffer-post " name "\n")
  (version-notify-saved name)
  (cond ((in? :update opts)
         (update-buffer name))
        ((in? :commit opts)
         (commit-buffer name))))

(define (save-buffer-save name opts)
  ;;(display* "save-buffer-save " name "\n")
  (save-buffer-save* name opts)
  ;; (the footer looks at the file again: it is ours now, and what was
  ;; kept or told of it no longer holds, #818)
  (disk-check-forget)
  (disk-change-forget name)
  (when (shared-files-in-use?) (shared-file-saved name)))

(define (save-buffer-save* name opts)
  (with vname `(verbatim ,(utf8->cork (url->system name)))
    (if (buffer-save name)
        (begin
          (buffer-pretend-modified name)
          (set-message `(concat "Could not save " ,vname) "Save file"))
        (begin
          (if (== (url-suffix name) "ts") (style-clear-cache))
          (typeset-failure-forget name)
          (autosave-remove name)
          (buffer-notify-recent name)
          (set-message `(concat "Saved " ,vname) "Save file")
          (save-buffer-post name opts)))))

(define (save-buffer-check-nesting name thunk)
  ;; a buffer whose file nested too deep (buffer-nesting-skipped?, #813)
  (if (not (buffer-nesting-skipped? name)) (thunk)
      (user-confirm (string-append "Parts of this document were nested too "
                                   "deep to be loaded; saving loses them. "
                                   "Really proceed?") #f
        (lambda (answ) (when answ (thunk))))))

(define (save-buffer-check-faithful name opts)
  ;;(display* "save-buffer-check-faithful " name "\n")
  (save-buffer-check-nesting name
    (lambda ()
      (if (has-faithful-format? name)
          (save-buffer-save name opts)
          (user-confirm "Save requires data conversion. Really proceed?" #f
            (lambda (answ)
              (when answ
                (save-buffer-save name opts))))))))

(define (cannot-write? name action)
  (with vname `(verbatim ,(url->system name))
    (cond ((and (not (url-test? name "f")) (not (url-test? name "c")))
           (with msg `(concat "The file " ,vname " cannot be created")
             (set-message msg action))
           #t)
          ((and (url-test? name "f") (not (url-test? name "w")))
           (with msg `(concat "You do not have write access for " ,vname)
             (set-message msg action))
           #t)
          (else #f))))

;; Shared files (utils relate shared-files): when the preference "share-open-files"
;; is on, a file open in another TeXmacs process of the user is joined instead
;; of read, and only the host of a shared file writes it. The module is loaded
;; when a file is first shared; until then these hooks cost nothing.
(define-preferences
  ("share-open-files" "on" noop))

(define (shared-participant? name)
  (and (shared-files-in-use?) (shared-file-participant? name)))

;; The typesetting of a buffer which failed (edit_typeset_rep::typeset_sub):
;; the document was replaced by an empty one, and a copy of it saved in
;; $TEXMACS_HOME_PATH/system/recovered (a copy is never overwritten). Saving
;; the buffer over its file would replace the file by what is left, so that
;; it is asked first (the flag, see typeset-failed-buffer? in tm-server.scm).

(define (recovered-file-name dir tail)
  ;; names of ASCII letters and digits only (a name of the buffer with
  ;; accents is a string of bytes, of which some are letters and some not),
  ;; of at most 80 characters for the buffer
  (let* ((ok? (lambda (c)
                (and (< (char->integer c) 128)
                     (or (char-alphabetic? c) (char-numeric? c)
                         (in? c '(#\. #\-))))))
         (clean (lambda (str)
                  (list->string
                   (map (lambda (c) (if (ok? c) c #\_))
                        (string->list str)))))
         (short (lambda (str)
                  (if (> (string-length str) 80) (substring str 0 80) str)))
         (base (string-append (clean (pretty-time (current-time))) "-"
                              (let* ((t (short (clean tail))))
                                (if (== t "") "buffer" t))))
         (base (if (== (url-suffix base) "tm") base (string-append base ".tm"))))
    (let try ((k 1))
      (let* ((name (if (== k 1) base
                       (string-append (substring base 0 (- (string-length base) 3))
                                      "-" (number->string k) ".tm")))
             (file (url-append dir name)))
        (if (url-exists? file) (try (+ k 1)) file)))))

(tm-define (save-recovered-copy name)
  (:synopsis "Save the document of the buffer @name in the recovered folder")
  ;; returns the file, or #f when it could not be written
  (let* ((dir (url->url "$TEXMACS_HOME_PATH/system/recovered"))
         (export (lambda (tail)
                   (with file (recovered-file-name dir tail)
                     (and (catch #t
                            (lambda ()
                              (system-mkdir dir)
                              (not (buffer-export name file "texmacs")))
                            (lambda args #f))
                          file)))))
    ;; (if the name of the buffer is not accepted, a plain one)
    (or (export (url->string (url-tail name))) (export "buffer"))))

(tm-define (typeset-failure-recover name msg)
  (:synopsis "Save the document of a buffer whose typesetting failed")
  (typeset-failure-flag name)
  (with file (save-recovered-copy name)
    (set-message
     `(concat "The document could not be typeset (" ,msg "), and was "
              "replaced by an empty one. "
              ,(if file
                   `(concat "A copy was saved in " (verbatim ,(url->system file)) ".")
                   "Its copy could not be saved: close it without saving."))
     "Typesetting failure")
    (and file (url->system file))))

(define (save-buffer-check-permissions name opts)
  ;;(display* "save-buffer-check-permissions " name "\n")
  (with vname `(verbatim ,(url->system name))
    (cond ((url-scratch? name)
           (choose-file
	    (lambda (x) (apply save-buffer-as-main
		(cons x (if (x-gui?) opts (cons :overwrite opts)))))
	      "Save TeXmacs file" "texmacs"))
          ((not (buffer-exists? name))
           (with msg `(concat "The buffer " ,vname " does not exist")
             (set-message msg "Save file")))
          ((not (buffer-modified? name))
           (with msg "No changes need to be saved"
             (set-message msg "Save file"))
           (save-buffer-post name opts))
          ((cannot-write? name "Save file")
           (noop))
          ((and (typeset-failed-buffer? name) (nin? :typeset-failed opts))
           (user-confirm "The document could not be typeset and was replaced by an empty one. Really save it over the file?" #f
             (lambda (answ)
               (when answ
                 ;; (the flag is cleared by the save)
                 (save-buffer-check-permissions
                  name (cons :typeset-failed opts))))))
          ((and (url-test? name "fr")
                (file-changed-since-save? name))
           (user-confirm "The file has changed on disk. Really save?" #f
             (lambda (answ)
               (when answ
                 (save-buffer-check-faithful name opts)))))
          (else (save-buffer-check-faithful name opts)))))

(tm-define (save-buffer-main . args)
  ;;(display* "save-buffer-main\n")
  (let* ((name (if (or (null? args) (not (url? (car args))))
                   (current-buffer)
                   (car args)))
         (opts (if (or (null? args) (not (url? (car args)))) args (cdr args))))
    (cond ((and (shared-files-in-use?) (shared-file-save-request name))
           ;; another process hosts the file: it writes it
           (noop))
          ((shared-file-save-guard name)
           ;; a live TeXmacs holds the file and this buffer is not its participant
           (noop))
          (else (save-buffer-check-permissions name opts)))))

(tm-define (save-buffer . l)
  (apply save-buffer-main l))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Saving buffers under a new name
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (save-buffer-as-save new-name name opts)
  ;;(display* "save-buffer-as-save " new-name ", " name "\n")
  (when (shared-files-in-use?) (shared-file-leave name))
  (if (and (url-scratch? name) (url-exists? name)) (system-remove name))
  (buffer-rename name new-name)
  (when (buffer-nesting-skipped? name)
    (buffer-nesting-update name #f)
    (buffer-nesting-update new-name #t))
  (buffer-pretend-modified new-name)
  (save-buffer-save new-name opts))

(define (save-buffer-as-check-faithful new-name name opts)
  ;;(display* "save-check-as-check-faithful " new-name ", " name "\n")
  (if (or (== (url-suffix new-name) (url-suffix name))
          (has-faithful-format? new-name))
      (save-buffer-as-save new-name name opts)
      (user-confirm "Save requires data conversion. Really proceed?" #f
        (lambda (answ)
          (when answ
            (save-buffer-as-save new-name name opts))))))

(define (save-buffer-as-check-other new-name name opts)
  ;;(display* "save-buffer-as-check-other " new-name ", " name "\n")
  (cond ((buffer-exists? new-name)
         (with s (string-append "The file " (url->system new-name)
                                " is being edited. Discard edits?")
           (user-confirm s #f
             (lambda (answ)
               (when answ (save-buffer-as-save new-name name opts))))))
        (else (save-buffer-as-save new-name name opts))))

(define (save-buffer-as-check-permissions new-name name opts)
  ;;(display* "save-buffer-as-check-permissions " new-name ", " name "\n")
  (cond ((os-android?)
         (save-buffer-as-check-other new-name name opts))
        ((shared-file-save-guard new-name)
         (noop))
        ((cannot-write? new-name "Save file")
         (noop))
        ((and (url-test? new-name "f") (nin? :overwrite opts))
         (user-confirm "File already exists. Really overwrite?" #f
           (lambda (answ)
             (when answ (save-buffer-as-check-other new-name name opts)))))
        (else (save-buffer-as-check-other new-name name opts))))

(define (save-name-with-suffix new-name name)
  ;; a document of TeXmacs saved under a name without a suffix is given .tm:
  ;; it was saved as plain text, the format which a name without a suffix
  ;; has (#400); a source file keeps the name it is given (a Makefile)
  (let ((u (if (url? new-name) new-name (system->url new-name))))
    (if (and (== (url-suffix u) "") (== (url-format name) "texmacs")
             (not (url-directory? u)))
        (url-glue u ".tm")
        new-name)))

(define (save-as-check-suffixed new-name name opts)
  ;; the file dialog asked about replacing the file it gave (:overwrite),
  ;; not the one with the suffix added: that one is asked about here
  (with u (save-name-with-suffix new-name name)
    (save-buffer-as-check-permissions
     u name (if (== u new-name) opts (list-difference opts (list :overwrite))))))

(tm-define (save-buffer-as-main new-name . args)
  ;;(display* "save-buffer-as-main " new-name "\n")
  (let ((name (if (or (null? args) (not (url? (car args))))
                  (current-buffer) (car args)))
        (opts (if (or (null? args) (not (url? (car args))))
                  args (cdr args))))
    (save-buffer-check-nesting name
      (lambda () (save-as-check-suffixed new-name name opts)))))

(tm-define (save-buffer-as new-name . args)
  (:argument new-name texmacs-file "Save as")
  (:default  new-name (propose-name-buffer))
  (when (string? new-name)
    (set! new-name (string-replace new-name ":" "-"))
    (set! new-name (string-replace new-name ";" "-")))
  (with opts (if (x-gui?) args (cons :overwrite args))
    (apply save-buffer-as-main (cons new-name opts))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Exporting buffers
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (export-buffer-export name to fm opts)
  ;;(display* "export-buffer-export " name ", " to ", " fm "\n")
  (with vto `(verbatim ,(url->system to))
    (image-write-failures-reset)
    (let* ((failed? (buffer-export name to fm))
           (images (image-write-failures)))
      (image-write-failures-reset)
      (cond (failed?
             (set-message `(concat "Could not save " ,vto) "Export file"))
            ((nnull? images)
             ;; the text is there, but it names images which are not (#705)
             (with vim `(verbatim ,(url->system (car images)))
               (set-message `(concat "Exported to " ,vto
                                     ", but an image could not be written: "
                                     ,vim)
                            "Export file")))
            (else
             (set-message `(concat "Exported to " ,vto) "Export file"))))))

(define (export-buffer-check-permissions name to fm opts)
  ;;(display* "export-buffer-check-permissions " name ", " to ", " fm "\n")
  (cond ((shared-file-save-guard to)
         (noop))
        ((cannot-write? to "Export file")
         (noop))
        ((and (url-test? to "f") (nin? :overwrite opts))
         (user-confirm "File already exists. Really overwrite?" #f
           (lambda (answ)
             (when answ (export-buffer-export name to fm opts)))))
        (else (export-buffer-export name to fm opts))))

(tm-define (export-buffer-main name to fm opts)
  ;;(display* "export-buffer-main " name ", " to ", " fm "\n")
  (when (string? to)
    (set! to (string-replace to ":" "-"))
    (set! to (string-replace to ";" "-"))
    (set! to (url-relative (buffer-get-master name) to)))
  (export-buffer-check-permissions name to fm opts))

(tm-define (export-buffer to)
  (with fm (url-format to)
    (if (== fm "generic") (set! fm "verbatim"))
    (export-buffer-main (current-buffer) to fm (list :overwrite))))

(tm-define (buffer-exporter fm)
  (with opts (if (x-gui?) (list) (list :overwrite))
    (lambda (s) (export-buffer-main (current-buffer) s fm opts))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Autosave
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (more-recent file suffix1 suffix2)
  (and (url-exists? (url-glue file suffix1))
       (url-exists? (url-glue file suffix2))
       (url-newer? (url-glue file suffix1) (url-glue file suffix2))))

(define (most-recent-suffix file)
  (if (more-recent file "~" "")
      (if (not (more-recent file "#" "")) "~"
          (if (more-recent file "#" "~") "#" "~"))
      (if (more-recent file "#" "") "#" "")))

(define (autosave-eligible? name)
  (and (not (url-rooted-web? name))
       (or (not (url-rooted-tmfs? name))
           (tmfs-autosave name "~"))))

(define (autosave-propose name)
  (if (url-rooted-tmfs? name)
      (and-with u (tmfs-autosave name "~")
        (and (url-exists? u)
             (url-newer? u name)
             u))
      (and (autosave-eligible? name)
           (with s (most-recent-suffix name)
             (and (!= s "")
                  (url-glue name s))))))

(define (autosave-rescue? name) 
  (and (autosave-eligible? name)
       (== (most-recent-suffix name) "#")))

(define (autosave-remove name)
  ;;(display* "autosave-remove " name "\n")
  (when (and (url-rooted-tmfs? name) (tmfs-can-autosave? name))
    (url-remove (tmfs-autosave name "~")))
  (when (url-exists? (url-glue name "~"))
    (url-remove (url-glue name "~")))
  (when (url-exists? (url-glue name "#"))
    (url-remove (url-glue name "#"))))

(tm-define (autosave-buffer name)
  ;;(display* "autosave-buffer " name "\n")
  (when (and (buffer-modified-since-autosave? name)
             (not (shared-participant? name))
             (not (typeset-failed-buffer? name))
             (url-autosave name "~"))
    ;;(display* "Autosave " name "\n")
    ;; FIXME: incorrectly autosaves after cursor movements only
    (let* ((vname `(verbatim ,(url->system name)))
           (suffix (if (rescue-mode?) "#" "~"))
           (aname (url-autosave name suffix))
           (fm (url-format name)))
      (if (url-scratch? name) (set! aname name))
      (cond ((nin? fm (list "texmacs" "stm"))
             (when (not (rescue-mode?))
               (set-message `(concat "Warning: " ,vname " not auto-saved")
                            "Auto-save file")))
            ((buffer-export name aname fm)
             (when (not (rescue-mode?))
               (set-message `(concat "Failed to auto-save " ,vname)
                            "Auto-save file")))
            (else
             (when (not (rescue-mode?))
               (buffer-pretend-autosaved name)
               (set-temporary-message `(concat "Auto-saved " ,vname)
                                      "Auto-save file" 2500)))))))

(tm-define (autosave-all)
  (for-each autosave-buffer (buffer-list)))

(tm-define (autosave-now)
  (autosave-all)
  (autosave-delayed))

(tm-define (autosave-delayed)
  (let* ((pref (get-preference "autosave"))
         (len (if (and (string? pref) (integer? (string->number pref)))
                  (* (string->number pref) 1000) 120000)))
    (if (> len 0)
        (delayed
          (:pause len)
          (autosave-now)))))

(define (notify-autosave var val)
  (if (current-view) ; delayed-autosave would crash at initialization time
      (autosave-delayed)))

(define-preferences
  ("autosave" "120" notify-autosave))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Opening files using external tools
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(tm-define (buffer-external? u)
  (or (and (url-rooted-web? u)
           ;; FIXME: Use HTTP HEADERS to determine the real file format
           (!= (file-format u) "texmacs-file"))
      ;; (url-directory? u)
      ;; we want to open links to directories via the default OS handler,
      ;; but we need a silent test which does not call concretize
      (url-rooted-protocol? u "mailto")
      (file-of-format? u "image")
      (file-of-format? u "pdf")
      (file-of-format? u "postscript")
      (file-of-format? u "generic")))

(tm-define (default-open)
  (cond ((os-macos?) "open")
        ((or (os-mingw?) (os-win32?)) "start")
        (else "xdg-open")))

(tm-define (load-external u)
  (when (not (url-rooted? u))
    (set! u (url-relative (current-buffer) u)))
  (cond ((url-rooted-protocol? u "doi")
         (with u* (url-append (root->url "https")
                              (url-append (string->url "www.doi.org")
                                          (url-unroot u)))
           (load-external u*)))
        ((defined? 'web-open-external)
         ;; in the browser (TeXmacs Upsilon): a page of the web or a mail
         ;; address in the browser, a file of the page in its viewer
         (if (or (url-rooted-web? u) (url-rooted-protocol? u "mailto"))
             (web-open-external (url->string u) #f "")
             (web-open-external (url->system u) #t
                                (url->string (url-tail u)))))
        ((url-rooted-protocol? u "mailto")
         (system (string-append (default-open) " " (url->string u))))
        ((not (url-rooted-web? u))
         (system-1 (default-open) u))
        ((os-mingw64?)
         (eval-system (url->system u)))
        ((or (os-mingw?) (os-win32?))
         (system (string-append (default-open) " " (url->system u))))
        (else
         (system (string-append (default-open) " "
                                (raw-quote (url->system u)))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Loading buffers
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(tm-define (encrypted-buffer-body? b)
  (:synopsis "Is @b the body of a document encrypted with a passphrase?")
  ;; the body is (document (gpg-passphrase-encrypted-buffer enc)), see
  ;; tree-export-encrypted and encrypted-buffer? in security/gpg/gpg-edit.scm
  ;; (a lazy module, not loaded here). Only the first child is tested: a
  ;; search of the whole document took seconds on long documents, and its
  ;; recursion overflowed the Guile stack (#418).
  (and (tree? b)
       (== (tree-label b) 'document)
       (> (tree-arity b) 0)
       (== (tree-label (tree-ref b 0)) 'gpg-passphrase-encrypted-buffer)))

;; Large source files (#710). Opening a source-code or plain-text file costs
;; about 7 KB of memory per line and a long first display: measured on
;; Linux, Qt 5 offscreen, s7, upsilon with tree-sitter, the 19.8 MB parser.c
;; (677,603 lines) peaks at 4.45 GB and takes 122 s to be displayed; the same
;; text as .txt peaks at 3.2 GB and takes 72 s; a 1.5 MB minified JavaScript
;; file takes 830 MB. From 5 MB the user is asked before the file is read.
(tm-define large-source-file-size (* 5 1024 1024))

;; The formats loaded as text: plain text ("generic" is also what a file with
;; an unknown suffix gets) and source code. These are the formats of
;; prog/prog-format.scm, of the plugins code, python, mathemagix, caas,
;; octave and scilab (see the lazy-format lines of init-texmacs.scm), those
;; which a branch does not have are ignored. A new source-code format must be
;; added here. Not texmacs, latex, html, pdf, images... which are converted,
;; and whose cost is not that of the lines of a text.
(define large-source-formats
  '("generic" "verbatim" "code" "scheme" "python" "mathemagix" "caas"
    "octave" "scilab" "c" "cpp" "julia" "scala" "java" "javascript" "dot"
    "json" "csv" "go" "lean" "lua" "rust" "typescript" "css" "toml" "yaml"
    "ocaml" "haskell" "shell"))

(tm-define (large-source-file? size fm)
  (:synopsis "Is a file of @size bytes in the format @fm a large source file?")
  (and (integer? size) (string? fm)
       (>= size large-source-file-size)
       (in? fm large-source-formats)))

;; Set while the thunk of an answered question runs, so that the loads inside
;; it do not ask again
(define large-load-confirmed? #f)

;; Set by the tests, which run without a window, to be asked as if there
;; was one: #t, or the procedure (prompt default cont) which asks in place of
;; user-confirm. (A first version stubbed user-confirm itself with with-global
;; in the editing checks; on the Vue/s7 binary that run hung in the group, the
;; stub apparently not reached; the hook does not depend on that.)
(tm-define large-load-test-interactive? #f)
(tm-define (set-large-load-test-interactive! flag)
  (set! large-load-test-interactive? flag))

(define (load-buffer-ask-large? name opts)
  ;; only for the calls which ask for it (:confirm-large, from the menus,
  ;; the dialog of File > Open, the links and the files opened by the
  ;; system), never in a script, with -x, -c, in headless mode or when there
  ;; is no window to ask in
  (and (in? :confirm-large opts)
       (not large-load-confirmed?)
       (or large-load-test-interactive?
           (and (not (headless?)) (> (windows-number) 0)))
       (not (url-rooted-web? name))
       (not (url-rooted-tmfs? name))
       (not (buffer-exists? name))
       (url-test? name "f")
       (large-source-file? (url-size name) (url-format name))))

(tm-define (load-buffer-resolve-name name)
  (if (and (not (url-exists? name))
           (url-exists? (url-append "$TEXMACS_FILE_PATH" name)))
      (set! name (url-resolve (url-append "$TEXMACS_FILE_PATH" name) "f")))
  (if (not (url-rooted? name))
      (if (current-buffer)
          (set! name (url-relative (current-buffer) name))
          (set! name (url-append (url-pwd) name))))
  name)

(tm-define (large-load-question? name)
  (:synopsis "Is the question of a large source file asked for @name?")
  (and name (load-buffer-ask-large? (load-buffer-resolve-name name)
                                    '(:confirm-large))))

(tm-define (confirm-large-load name thunk)
  (:synopsis "Call @thunk, after the question for a large source file @name")
  ;; thunk runs at once when no question is needed (@name is not a large
  ;; source file, or #f, or the call is not interactive), otherwise only in
  ;; the answer yes: the question may be answered later (a footer prompt),
  ;; so what has to follow the load belongs in the thunk. The loads in the
  ;; thunk do not ask again.
  (if (and name (load-buffer-ask-large? (load-buffer-resolve-name name)
                                        '(:confirm-large)))
      (let* ((name (load-buffer-resolve-name name))
             (mb (quotient (+ (url-size name) 524288) 1048576))
             (msg (replace "The file %1 is large (%2 MB). Opening it may take a long time and a lot of memory. Open it anyway?"
                           (url->system name) (number->string mb))))
        ;; answering no (or escape) leaves everything as it was
        ((if (procedure? large-load-test-interactive?)
             large-load-test-interactive?
             user-confirm)
         msg #f
          (lambda (answ)
            (when answ
              (dynamic-wind
                (lambda () (set! large-load-confirmed? #t))
                thunk
                (lambda () (set! large-load-confirmed? #f))))
            ;; no value: the footer prints what the continuation returns
            (noop))))
      (thunk)))

(define (load-buffer-confirm-large name opts k)
  (if (in? :confirm-large opts)
      (confirm-large-load name k)
      (k)))

(define (load-buffer-open name opts)
  ;;(display* "load-buffer-open " name ", " opts "\n")
  (cond ((in? :background opts) (noop))
        ((in? :new-window opts)
         (open-buffer-in-window name (buffer-get name) ""))
        (else
          (switch-to-buffer name)))
  (buffer-notify-recent name)
  (when (shared-files-wanted? opts) (shared-file-opened name))
  (when (encrypted-buffer-body? (buffer-get-body name))
    (tm-gpg-dialogue-passphrase-decrypt-buffer name))
  (and-with master (and (url-rooted-tmfs? name) (tmfs-master name))
    (when (!= master name)
      (buffer-set-master name master)))
  (noop))

(define (import-failed? t)
  ;; the result of tree-import for a file which could not be read ("error")
  ;; or converted ((error "bad format or data"), generic->texmacs): never
  ;; a document, which would be empty
  (or (== t (tm->tree "error")) (tm-func? t 'error)))

(define (load-buffer-openable? name)
  ;; the files of tmfs have formats of their own (tmfs-format)
  (or (url-rooted-tmfs? name)
      (format-openable? (url-format name))))

(define (load-buffer-load name opts)
  ;;(display* "load-buffer-load " name ", " opts "\n")
  (with vname `(verbatim ,(url->system name))
    (cond ((buffer-exists? name)
           (load-buffer-open name opts))
          ((not (load-buffer-openable? name))
           ;; no converter to TeXmacs (an image, a pdf, a converter whose
           ;; program is missing): a message, not an empty document (nor a
           ;; new one, when the file does not exist)
           (set-message (replace "Could not load %1: no converter from %2 to TeXmacs"
                                 (url->system name)
                                 (or (format-get-name (url-format name))
                                     (url-format name)))
                        "Load file"))
          ((url-exists? name)
           (with skipped (texmacs-skipped-nestings)
             (if (buffer-load name)
                 (set-message `(concat "Could not load " ,vname) "Load file")
                 (begin
                   (typeset-failure-forget name)
                   (load-buffer-open name opts)
                   (buffer-nesting-update
                    name (> (texmacs-skipped-nestings) skipped))
                   (when (buffer-nesting-skipped? name)
                     (set-message `(concat "Parts of " ,vname " are nested "
                                           "too deep and were not loaded")
                                  "Load file"))))))
          (else
            (with uname (if (string? name) (string->url name) name)
              (buffer-set-body name '(document ""))
              (load-buffer-open name opts)
              (buffer-set-default-style)
              (set-message `(concat "Could not load " ,vname
                                    ". Created new document")
                           "Load file"))))))

(define (load-buffer-check-permissions name opts)
  ;;(display* "load-buffer-check-permissions " name ", " opts "\n")
  (with vname `(verbatim ,(url->system name))
    (cond ((and (not (url-test? name "f")) (not (url-test? name "c")))
           (with msg `(concat "The file " ,vname
                              " cannot be loaded or created")
             (set-message msg "Load file")))
          ((and (url-test? name "f") (not (url-test? name "r")))
           (with msg `(concat "You do not have read access to " ,vname)
             (set-message msg "Load file")))
          (else (load-buffer-load name opts)))))

(define (load-buffer-check-autosave name opts)
  ;;(display* "load-buffer-check-autosave " name ", " opts "\n")
  (cond ((and (shared-files-wanted? opts) (shared-file-try-join name))
         ;; another process has the file open: its document, not the file
         (load-buffer-open name opts))
        (else (load-buffer-check-autosave* name opts))))

;; (:strict is the load of a batch conversion, texmacs -c: it converts the file
;; on the disk and neither hosts nor joins)
(define (shared-files-wanted? opts)
  (and (== (get-preference "share-open-files") "on")
       (nin? :strict opts)))

(define (load-buffer-check-autosave* name opts)
  (if (and (autosave-propose name) (nin? :strict opts))
      (with question (if (autosave-rescue? name)
                         "Rescue file from crash?"
                         "Load more recent autosave file?")
        (user-confirm question #t
          (lambda (answ)
            (if answ
                (let* ((autosave-name (autosave-propose name))
                       (format (url-format name))
                       (skipped (texmacs-skipped-nestings))
                       (doc (tree-import autosave-name format)))
                  (if (import-failed? doc)
                      ;; (the converter failed: the file itself, not an
                      ;; empty document marked as the autosave)
                      (begin
                        (set-message "Could not load the autosave file"
                                     "Load file")
                        (load-buffer-check-permissions name opts))
                      (begin
                        (buffer-set name doc)
                        (buffer-nesting-update
                         name (> (texmacs-skipped-nestings) skipped))
                        (load-buffer-open name opts)
                        (buffer-pretend-modified name))))
                (load-buffer-check-permissions name opts)))))
      (load-buffer-check-permissions name opts)))

(define (stree-wildcard? t)
  (and (pair? t)
       (or (== (car t) 'wildcard)
           (list-or (map stree-wildcard? (cdr t))))))

(tm-define (url-wildcard? u)
  (:synopsis "Does the url @u contain a wildcard, a pattern like in a*.scm?")
  ;; a name with a star which comes from a directory is a plain name, not
  ;; a wildcard: a file a*b.scm can be loaded
  (stree-wildcard? (url->stree (if (string? u) (string->url u) u))))

(define (load-buffer-wildcard name opts)
  ;; A wildcard is not the name of a buffer (url-glue, for the names of the
  ;; autosave files, can't glue to it, #790): the files which it matches are
  ;; the candidates. None, or several, give a message and load nothing (a
  ;; script which calls load-buffer can't answer a page of disambiguation);
  ;; one is loaded as if it had been named. Nothing is resolved before: the
  ;; wildcards of the other roots (tmfs, web) are never completed.
  (with l (link-wildcard-candidates name #f)
    (cond ((null? l)
           ;; the name of a file is UTF-8, a message Cork (#905)
           (set-message (replace "No file matches %1"
                                 (utf8->cork (url->system name)))
                        "Load file"))
          ((null? (cdr l))
           (apply load-buffer-main (cons (car l) opts)))
          (else
            (set-message (replace "%1 files match %2, none is loaded"
                                  (number->string (length l))
                                  (utf8->cork (url->system name)))
                         "Load file")))))

(tm-define (load-buffer-main name . opts)
  ;;(display* "load-buffer-main " name ", " opts "\n")
  (if (url-wildcard? name)
      (load-buffer-wildcard name opts)
      (begin
        (set! name (load-buffer-resolve-name name))
        (load-buffer-confirm-large name opts
          (lambda () (load-buffer-check-autosave name opts))))))

(tm-define (load-buffer name . opts)
  (:argument name smart-file "File name")
  (:default  name (propose-name-buffer))
  ;;(display* "load-buffer " name ", " opts "\n")
  (apply load-buffer-main (cons name opts)))

(tm-define (load-buffer-in-new-window name . opts)
  (:argument name smart-file "File name")
  (:default  name (propose-name-buffer))
  (if (buffer->window name)
      (switch-to-window (buffer->window name))
      (apply load-buffer-main (cons name (cons :new-window opts)))))

;; The startup buffer which a file of the system is being loaded into: the
;; load may wait for an answer (the autosave question, load-buffer-check-
;; autosave), and a second file arriving meanwhile must not take the same
;; buffer: the first would lose its window (#739).
(define startup-reserved #f)

;; only for the tests, which make many untitled buffers
(define-public (startup-buffer-release)
  (set! startup-reserved #f))

(tm-define (startup-buffer? . l)
  (:synopsis "Is the buffer still the untitled, unmodified one of the startup?")
  (with b (if (null? l) (current-buffer) (car l))
    (and b (buffer-exists? b)
         (not (buffer-has-name? b))
         (not (buffer-modified? b)))))

(tm-define (load-buffer-from-system name)
  (:synopsis "Load a file given by the system (the Finder, the Dock, open)")
  ;; a large source file asks first (#710), before the startup buffer is
  ;; taken or a window is made: no is the end, with nothing changed
  (confirm-large-load name (lambda () (load-buffer-from-system* name))))

(define (load-buffer-from-system* name)
  ;; the untitled, unmodified buffer of the startup is replaced by the first
  ;; file, as the user did not touch it; any other file gets a window of its
  ;; own, not the one the user is working in (#739). The test is made when
  ;; the command runs, so several files given at once go one after the other:
  ;; the first takes the startup buffer, which it reserves for the rest
  ;; of the session (even if its load fails), the others get new windows.
  ;; A file of a format which cannot be opened does not reserve it.
  (with b (current-buffer)
    (if (and (startup-buffer?) (!= b startup-reserved)
             (not (buffer->window name))
             ;; (a file which cannot be opened only gives a message)
             (load-buffer-openable? (load-buffer-resolve-name name)))
        (begin
          (set! startup-reserved b)
          (load-buffer name))
        (load-buffer-in-new-window name))))

;; The files dropped on a document are inserted, by their names or as images
;; (mouse-drop-event in kbd-handlers.scm); documents which TeXmacs opens
;; (document-formats: TeXmacs, Markdown, LaTeX, Html, BibTeX, Word...) are
;; opened instead, as when the Finder or the Dock gives them. The interfaces
;; give the files by their full names (TMView, QTMWidget), and a text which
;; is dropped as a plain string: only full names of local files count, so
;; that a dropped word is never taken for a file next to the document, and
;; no web address is fetched (a dropped text whose lines are each the full
;; name of a document opens them, as their files would).

(define (dropped-file-name? s)
  ;; a full local name: /a/b, or c:/a, c:\a (Windows)
  (let* ((n (string-length s)))
    (or (and (> n 1) (== (string-ref s 0) #\/))
        (and (> n 2) (char-alphabetic? (string-ref s 0))
             (== (string-ref s 1) #\:)
             (in? (string-ref s 2) (list #\/ #\\))))))

(tm-define (dropped-documents x)
  (:synopsis "The files of the drop @x when all are documents, or #f")
  (let* ((x (dropped-plain x))
         (l (cond ((string? x) (list x))
                  ((tm-func? x 'concat) (cdr x))
                  ;; (a dropped text of several lines: one name a line)
                  ((tm-func? x 'document) (cdr x))
                  (else (list x))))
         ;; (several files are separated by spaces; the names are in the
         ;; Cork encoding, as strings of the document)
         (l (list-filter l (lambda (y)
                             (not (and (string? y)
                                       (== (tm-string-trim-both y) ""))))))
         (sufs (document-format-suffixes))
         (files (map (lambda (y)
                       (and (string? y)
                            (let* ((name (cork->utf8 y)))
                              (and (dropped-file-name? name)
                                   ;; the name as it is: a*b.tm, a:b.tm (#905)
                                   (with u (system-literal->url name)
                                     (and (in? (locase-all (url-suffix u)) sufs)
                                          (url-exists? u)
                                          (not (url-directory? u))
                                          u))))))
                     l)))
    (and (nnull? files) (list-and files) files)))

(tm-define (mouse-drop-event x y obj)
  (with l (dropped-documents (tm->stree obj))
    (if l
        ;; (after the event: the drop is handled inside the event of an
        ;; editor)
        (exec-delayed (lambda () (for-each load-buffer-from-system l)))
        (former x y obj))))

(define (convert-file-source in)
  ;; the buffer which (load-buffer in) loads, as load-buffer-main finds it:
  ;; the one file which a wildcard matches (#790), or #f
  (if (url-wildcard? in)
      (with l (link-wildcard-candidates in #f)
        (and (= (length l) 1) (load-buffer-resolve-name (car l))))
      (load-buffer-resolve-name in)))

(tm-define (convert-file in out)
  (:synopsis "Convert the file @in to @out (texmacs -c), #f if it can't")
  ;; the load succeeded when the buffer of @in is current and is a file of
  ;; the disk (it may have been loaded already, by an earlier -c of the
  ;; same file); a file which could not be read gives no buffer, and one
  ;; which does not exist a new document, neither of which is converted
  (with src (convert-file-source in)
    (load-buffer in :strict)
    ;; (src may be a string, as the name given: compared as file names)
    (and src (current-buffer)
         (== (url->system (current-buffer)) (url->system src))
         (buffer-exists? src) (url-exists? src)
         (begin (export-buffer out) #t))))

(tm-define (load-browse-buffer name)
  (:synopsis "Load a buffer or switch to it if already open")
  (cond ((url-rooted-protocol? name "mailto") (load-external name))
        ((buffer-exists? name) (switch-to-buffer name))
        ((buffer-external? name) (load-external name))
        ((url-rooted-web? (current-buffer)) (load-buffer name :confirm-large))
        (else (load-buffer name :confirm-large))))

(tm-define (open-buffer)
  (:synopsis "Open a new file")
  (choose-file (lambda (u) (load-buffer u :confirm-large)) "Load file" ""))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Reverting buffers
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(tm-define (revert-buffer-revert . l)
  (with name (if (null? l) (current-buffer) (car l))
    (if (not (buffer-exists? name))
        (load-buffer name)
        (begin
          (when (!= name (current-buffer))
            (switch-to-buffer name))
          (revert-buffer-from-file name)))))

(tm-define (revert-buffer-from-file name)
  (:synopsis "Read the buffer @name again from its file, where it is")
  ;; (without showing it: a buffer of another window or not shown, #818)
  (when (buffer-exists? name)
    (begin
          (url-cache-invalidate name)
          (let* ((skipped (texmacs-skipped-nestings))
                 (t (tree-import name (url-format name))))
            (if (import-failed? t)
                ;; (set-message is read here, at the call: under s7, a call
                ;; of a glue function in a closure is bound to the function
                ;; when the closure is optimized, so that with-global of
                ;; set-message, as the test suites do, would not reach it)
                (let ((say set-message))
                  (say (if (url-exists? name)
                           (replace "Could not load %1" (url->system name))
                           "Error: file not found")
                       "Revert buffer")
                  #f)
                (begin
                  (typeset-failure-forget name)
                  (buffer-set name t)
                  (buffer-nesting-update
                   name (> (texmacs-skipped-nestings) skipped))
                  ;; (buffer-set marks it saved at the date of the file:
                  ;; the footer looks at the file again, #818)
                  (disk-check-forget)
                  ;; in the host of a shared file, the participants get the
                  ;; date of the file, as after a save (docs/shared-files.md)
                  (when (shared-files-in-use?)
                    (shared-file-reverted name))
                  ;; (#t: read again)
                  #t))))))

(tm-define (revert-buffer . l)
  (with name (if (null? l) (current-buffer) (car l))
    (if (and (buffer-exists? name) (buffer-modified? name))
        (user-confirm "Buffer has been modified. Really revert?" #f
          (lambda (answ)
            (when answ (apply revert-buffer-revert l))))
        (apply revert-buffer-revert l))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Importing buffers
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (import-buffer-import name fm opts)
  ;;(display* "import-buffer-import " name ", " fm "\n")
  (if (== fm (url-format name))
      (apply load-buffer-main (cons name opts))
      (let* ((s (url->tmfs-string name))
             (u (string-append "tmfs://import/" fm "/" s)))
        (apply load-buffer-main (cons u opts)))))

(define (import-buffer-check-permissions name fm opts)
  ;;(display* "import-buffer-check-permissions " name ", " fm "\n")
  (with vname `(verbatim ,(url->system name))
    (cond ((not (url-test? name "f"))
           (with msg `(concat "The file " ,vname " does not exist")
             (set-message msg "Import file")))
          ((not (url-test? name "r"))
           (with msg `(concat "You do not have read access to " ,vname)
             (set-message msg "Import file")))
          (else (import-buffer-import name fm opts)))))

(tm-define (import-buffer-main name fm opts)
  ;;(display* "import-buffer-main " name ", " fm "\n")
  (if (and (not (url-exists? name))
           (url-exists? (url-append "$TEXMACS_FILE_PATH" name)))
      (set! name (url-resolve (url-append "$TEXMACS_FILE_PATH" name) "f")))
  (import-buffer-check-permissions name fm opts))

(tm-define (import-buffer name fm . opts)
  (if (window-per-buffer?)
      (import-buffer-main name fm (cons :new-window opts))
      (import-buffer-main name fm opts)))

(tm-define (buffer-importer fm)
  (lambda (s) (import-buffer s fm)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; System dependent conventions for buffer management
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(tm-define (open-in-window)
  (choose-file (lambda (u) (load-buffer-in-new-window u :confirm-large))
               "Load file" ""))

(tm-define (open-document)
  (if (window-per-buffer?) (open-in-window) (open-buffer)))

(tm-define (open-document*)
  (if (window-per-buffer?) (open-buffer) (open-in-window)))

(tm-define (load-document u)
  (:argument u smart-file "File name")
  (:default  u (propose-name-buffer))
  (when (not (url-none? u))
    (if (window-per-buffer?) (load-buffer-in-new-window u) (load-buffer u))))

(tm-define (load-document* u)
  (:argument u smart-file "File name")
  (:default  u (propose-name-buffer))
  (when (not (url-none? u))
    (if (window-per-buffer?) (load-buffer u) (load-buffer-in-new-window u))))

(tm-define (switch-document u)
  (:argument u smart-file "File name")
  (:default  u (propose-name-buffer))
  (when (not (url-none? u))
    (if (window-per-buffer?)
        (if (buffer->window u)
            (switch-to-window (buffer->window u))
            (open-buffer-in-window u (buffer-get u) ""))
        (load-buffer u))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Printing buffers
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(tm-define (printer-file-suffix)
  (if (and (supports-native-pdf?)
	   (get-boolean-preference "native pdf"))
      "pdf" "ps"))

(tm-define (printer-file-format)
  (if (and (supports-native-pdf?)
	   (get-boolean-preference "native pdf"))
      "pdf" "postscript"))

(tm-define (interactive-page-setup)
  (:synopsis "Specify the page setup")
  (:interactive #t)
  (set-message "Not yet implemented" "Printer setup"))

(tm-define (direct-print-buffer)
  (:synopsis "Print the current buffer")
  (print))

(tm-define (interactive-print-buffer)
  (:synopsis "Print the current buffer")
  (:interactive #t)
  (with file (string-append "$TEXMACS_HOME_PATH/system/tmp/tmpprint."
			    (printer-file-suffix))
    (print-to-file file)
    (interactive-print '() file)))

(tm-define (print-buffer)
  (:synopsis "Print the current buffer")
  (:interactive (use-print-dialog?))
  (cond ((defined? 'web-open-pdf)
         ;; in the browser: the PDF in a tab, whose viewer prints it
         (preview-buffer))
        ((use-print-dialog?)
         (interactive-print-buffer))
        (else (direct-print-buffer))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Important files to which the buffer is linked (e.g. bibliographies)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (linked-files-inside t)
  (cond ((tree-atomic? t) (list))
        ((tree-is? t 'document)
         (append-map linked-files-inside (tree-children t)))
        ((tree-in? t '(with with-bib))
         (linked-files-inside (tm-ref t :last)))
        ((or (tree-func? t 'bibliography 4)
             (tree-func? t 'bibliography* 5))
         (with name (tm->stree (tm-ref t 2))
           (if (or (== name "") (nstring? name)) (list)
               (with s (if (string-ends? name ".bib") name
                           (string-append name ".bib"))
                 (list (url-relative (current-buffer) s))))))
        (else (list))))

(tm-define (linked-file-list)
  (linked-files-inside (buffer-tree)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Deprecated functionality
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(tm-define (set-abbr-buffer name abbr)
  (deprecated-function "set-abbr-buffer" "buffer-set-title")
  (buffer-set-title (current-buffer) abbr))

(tm-define (get-abbr-buffer name)
  (deprecated-function "get-abbr-buffer" "buffer-get-title")
  (buffer-get-title (current-buffer)))

(tm-define (set-buffer name doc)
  (deprecated-function "set-buffer" "buffer-set")
  (buffer-set name doc))

(tm-define (set-buffer-tree name doc)
  (deprecated-function "set-buffer-tree" "buffer-set")
  (set-buffer-tree name doc))

(tm-define (get-buffer-tree name)
  (deprecated-function "get-buffer-tree" "buffer-get-body")
  (get-buffer-tree name))

(tm-define (get-name-buffer-path p)
  (deprecated-function "get-name-buffer-path" "path->buffer")
  (path->buffer p))

(tm-define (get-name-buffer)
  (deprecated-function "get-name-buffer" "current-buffer")
  (current-buffer))

(tm-define (set-name-buffer name)
  (deprecated-function "set-name-buffer" "buffer-rename")
  (buffer-rename (current-buffer) name))

(tm-define (pretend-save-buffer)
  (deprecated-function "pretend-save-buffer" "buffer-pretend-saved")
  (buffer-pretend-saved (current-buffer)))

(tm-define (buffer-unsaved?)
  (deprecated-function "buffer-unsaved?" "buffer-modified?")
  (buffer-modified? (current-buffer)))

(tm-define (no-name?)
  (deprecated-function "no-name?" "buffer-has-name?")
  (not (buffer-has-name? (current-buffer))))

(tm-define (kill-buffer)
  (deprecated-function "kill-buffer" "buffer-close")
  (buffer-close (current-buffer)))
