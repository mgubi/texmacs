
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; MODULE      : check-lib.scm
;; DESCRIPTION : checks which count their failures, for test suites
;; COPYRIGHT   : (C) 2026  Massimiliano Gubinelli
;;
;; This software falls under the GNU general public license version 3 or later.
;; It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
;; in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; A test suite written with these checks runs all of them, reports each
;; failure with the expression which failed, and returns the number of
;; failures, where regression-test-group stops at the first one:
;;
;;   (tm-define (lists-test-failures)
;;     (check-suite "lists")
;;     (check-group "sublists")
;;     (check= (sublist '(a b c d) 1 3) '(b c))
;;     (check-true (list-find '(1 2 3) even?))
;;     (check-error (car '()) #t)
;;     (check-end))
;;
;; By convention the suite of foo-test.scm is foo-test-failures, which
;; tests/scheme/check.sh can run from the file itself or, once the suite is
;; listed in check-master.scm, by its name.

(texmacs-module (check check-lib))

(define check-suite-name "")
(define check-group-name "")
(define check-count 0)
(define check-failure-count 0)

;; Tests must not write preferences, but each window notes its geometry in
;; them when it is placed, and any update or saved preference then writes them
;; to the disk. At the end of a suite, the geometry of all the windows goes back
;; to what the file said when the suite started, and a file which did not exist
;; and has nothing else in it is removed. Any other preference which a suite
;; leaves behind stays in the file, where it can be seen. A file which does not
;; read as pairs gets its contents back, and it never stops a suite.
(define preferences-file "$TEXMACS_HOME_PATH/system/preferences.scm")
(define preferences-contents #f)
(define preferences-pairs #f)

(define (preference-pair? x)
  (and (list? x) (== (length x) 2) (string? (car x)) (string? (cadr x))))

(define (preferences-read s)
  ;; the pairs written in @s, #f if it is anything else
  (catch #t
    (lambda ()
      (with l (string->object (string-append "(" s "\n)"))
        (and (list? l)
             (not (list-find l (lambda (x) (not (preference-pair? x)))))
             l)))
    (lambda args #f)))

(define (preferences-load)
  (if (url-exists? preferences-file) (string-load preferences-file) ""))

(define (preferences-note-start)
  (catch #t
    (lambda ()
      (set! preferences-contents
            (and (url-exists? preferences-file) (preferences-load)))
      (set! preferences-pairs
            (if preferences-contents (preferences-read preferences-contents) '())))
    (lambda args
      (set! preferences-contents #f)
      (set! preferences-pairs #f))))

(define (window-preference? x)
  (list-or (map (lambda (what) (string-starts? (car x) what))
                '("abscissa " "ordinate " "width " "height "))))

(define (preferences-restore-windows now)
  ;; @now are the pairs which were just saved
  (for-each (lambda (x)
              (when (and (window-preference? x)
                         (not (assoc (car x) preferences-pairs)))
                (cpp-reset-preference (car x))))
            now)
  (for-each (lambda (x)
              (when (window-preference? x)
                (cpp-set-preference (car x) (cadr x))))
            preferences-pairs)
  (save-preferences)
  (when (and (not preferences-contents)
             (url-exists? preferences-file)
             (== (string-load preferences-file) ""))
    (system-remove preferences-file)))

(define (preferences-restore)
  (catch #t
    (lambda ()
      (save-preferences)
      (if preferences-pairs
          (with now (preferences-read (preferences-load))
            (when now (preferences-restore-windows now)))
          (when preferences-contents
            (string-save preferences-contents preferences-file))))
    (lambda args (noop))))

(tm-define (check-suite name)
  (:synopsis "Start the test suite @name")
  (set! check-suite-name name)
  (set! check-group-name "")
  (set! check-count 0)
  (set! check-failure-count 0)
  (preferences-note-start)
  ;; (the watch of the files on disk does not act on the buffers of the
  ;; tests behind their back, tm-files.scm)
  (disk-watch-pause)
  (display* "Test suite of " name "\n")
  (force-output))

(tm-define (check-root)
  (:synopsis "The root of the absolute file names of the checks")
  ;; a name which starts with / is relative on Windows, whose absolute
  ;; names start with a drive
  (if (or (os-mingw?) (os-win32?)) "c:/" "/"))

(tm-define (check-abs s)
  (:synopsis "The absolute file name @s (without its first /) of the checks")
  (string-append (check-root) s))

(tm-define (check-unix-abs s)
  (:synopsis "The absolute name @s (without its first /) in the syntax of urls")
  ;; the syntax of string->url, that of Unix: /c/a is c:/a on Windows (as
  ;; in MSYS), where c:/a would be the alternatives c and /a
  (string-append (if (or (os-mingw?) (os-win32?)) "/c/" "/") s))

(tm-define (check-unix s)
  (:synopsis "The name @s given back by TeXmacs, written as on Unix")
  ;; with / between the parts of a name and : between alternatives, which
  ;; are \ and ; on Windows
  (if (or (os-mingw?) (os-win32?))
      (string-replace (string-replace s "\\" "/") ";" ":")
      s))

(tm-define (check-group name)
  (:synopsis "Start the group @name of checks")
  ;; the output is flushed, so that a crash shows the group it was in
  (set! check-group-name name)
  (display* "  group " name "\n")
  (force-output)
  (check-free-closed-views))

(tm-define (check-report ok? what detail)
  (:synopsis "Count a check of @what, a failure with @detail unless @ok?")
  (set! check-count (+ check-count 1))
  (when (not ok?)
    (set! check-failure-count (+ check-failure-count 1))
    (display* "  FAILED [" check-group-name "] " what ": " detail "\n")
    (force-output))
  ok?)

(tm-define (check-run thunk)
  (:synopsis "The value of @thunk, or (error key) when it raises an error")
  (catch #t
    (lambda () (thunk))
    (lambda (key . args) (list 'error key))))

(tm-define (check-equal what thunk expected)
  (let ((result (check-run thunk)))
    (check-report (equal? result expected) what
                  (string-append "expected " (object->string expected)
                                 ", got " (object->string result)))))

(tm-define (check-predicate what thunk pred? pred-name)
  (let ((result (check-run thunk)))
    (check-report (and (not (and (pair? result) (== (car result) 'error)))
                       (pred? result))
                  what
                  (string-append "got " (object->string result)
                                 ", which is not " pred-name))))

(tm-define (check-raises what thunk key)
  ;; key #t accepts any error
  (let ((result (check-run thunk)))
    (check-report (and (pair? result) (== (car result) 'error)
                       (or (== key #t) (== (cadr result) key)))
                  what
                  (string-append "expected the error "
                                 (object->string key) ", got "
                                 (object->string result)))))

(define-public-macro (check= expr expected)
  `(check-equal ,(object->string expr) (lambda () ,expr) ,expected))

(define-public-macro (check-true expr)
  `(check-predicate ,(object->string expr) (lambda () ,expr)
                    (lambda (x) x) "true"))

(define-public-macro (check-false expr)
  `(check-equal ,(object->string expr) (lambda () ,expr) #f))

(define-public-macro (check-error expr key)
  `(check-raises ,(object->string expr) (lambda () ,expr) ,key))

(tm-define (check-isolate-git)
  (:synopsis "Ignore the global and system configurations of Git")
  ;; NOTE: tests/scheme/check.sh sets them for all suites already; they
  ;; cannot be unset afterwards (the empty value also means no global
  ;; configuration), so that they stay for the rest of the process.
  ;; GIT_CONFIG_GLOBAL needs Git 2.32 or newer.
  (system-setenv "GIT_CONFIG_GLOBAL" "/dev/null")
  (system-setenv "GIT_CONFIG_NOSYSTEM" "1")
  ;; (without a shell, which eval-system does not use on Windows)
  (with v (string->list (cadr (evaluate-system (list "git" "--version")
                                               '() '() '(1 2))))
    (with n (map string->number
                 (string-tokenize-by-char
                  (list->string (list-filter v (lambda (c)
                                                 (or (char-numeric? c)
                                                     (== c #\.)))))
                  #\.))
      (when (and (>= (length n) 2) (car n) (cadr n)
                 (or (< (car n) 2) (and (== (car n) 2) (< (cadr n) 32))))
        (display* "  warning: Git older than 2.32 reads the global "
                  "configuration of the user\n")))))

;; The widget of a view which a window no longer shows (a buffer closed,
;; another buffer shown) is deleted by Qt once its event loop runs again,
;; and keeps the editor of the view alive until then, with its boxes and its
;; history (about 1 MB each). The suites run before the event loop starts:
;; without this, each buffer they open stays in memory, and a run of all
;; the suites in one process goes over 2 GB (#967)
(tm-define (check-free-closed-views)
  (:synopsis "Delete the widgets of the views which were closed")
  (delete-deferred-widgets))

;; The buffer which was current before a check opened its own: buffer-close
;; of the check's buffer already shows the most recent view of another one
;; in the window, often that of @buf, and switch-to-buffer to the buffer
;; shown makes a second view and hides the first (#925); switch-to-buffer*
;; does nothing for the current buffer, goes to the window of a buffer
;; shown elsewhere, and otherwise shows a view of @buf not in a window.
(tm-define (check-restore-buffer buf)
  (:synopsis "Make @buf current again without giving it a new view")
  (when (buffer-exists? buf) (switch-to-buffer* buf))
  (check-free-closed-views))

;; The views of a buffer, to compare before and after a suite: a suite
;; leaves the buffer where it started with the views it had
(tm-define (check-buffer-views buf)
  (:synopsis "The views of @buf, as sorted strings")
  (if (buffer-exists? buf)
      (sort (map url->string (buffer->views buf)) string<?)
      '()))

;; A window which is killed keeps its views, hidden: a check which made one
;; of @buf (a new window, or the deletion of a view, which shows another
;; buffer) deletes it afterwards
(tm-define (check-delete-new-views buf views)
  (:synopsis "Delete the views of @buf not among @views and not in a window")
  (when (buffer-exists? buf)
    (for (v (buffer->views buf))
      (when (and (nin? v views) (url-none? (view->window-url v)))
        (view-delete v)))))

(tm-define (check-end)
  (:synopsis "End the test suite and return its number of failures")
  (preferences-restore)
  (display* "Total: " (number->string check-count) " checks, "
            (number->string check-failure-count) " failed\n")
  (force-output)
  check-failure-count)
