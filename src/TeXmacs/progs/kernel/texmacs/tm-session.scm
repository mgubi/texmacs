
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; MODULE      : tm-session.scm
;; DESCRIPTION : what TeXmacs does when it starts
;; COPYRIGHT   : (C) 1999  Joris van der Hoeven, 2026  Massimiliano Gubinelli
;;
;; This software falls under the GNU general public license version 3 or later.
;; It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
;; in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; The start of a session, which TeXmacs_main of Texmacs/Texmacs/texmacs.cpp
;; asks once Scheme is loaded, with the command line as data: the files to
;; open, the commands of -x (the user's code) and the conversions, in the
;; order given; the manual or the test suite to make; whether TeXmacs was
;; just installed or upgraded; the options which decide whether to quit at
;; the end (docs/tau-design.md, stage M).

(texmacs-module (kernel texmacs tm-session))

(define (session-item->code item new-window?)
  ;; the code of an item of the command line: the user's own (-x) as it was
  ;; typed, the others written from their data
  (let ((kind (car item)) (args (cdr item)))
    (if (== kind "code") (car args)
        (object->string
         (cond ((== kind "file")
                `(load-buffer ,(car args) ,@(if new-window? '(:new-window) '())))
               ((== kind "literal")
                ;; an existing file named as it is (a*b.tm, a:b.tm: #905)
                `(load-buffer (system-literal->url ,(car args))
                              ,@(if new-window? '(:new-window) '())))
               ((== kind "convert")
                ;; a file which could not be loaded is not converted (the
                ;; current buffer would be exported in its place); the next
                ;; commands still run
                `(when (not (convert-file ,(car args) ,(cadr args)))
                   (display* "TeXmacs] could not load " ,(car args) "\n")))
               ((== kind "build-website")
                `(tmweb-convert-dir ,(car args) ,(cadr args)))
               ((== kind "update-website")
                `(tmweb-update-dir ,(car args) ,(cadr args)))
               ((== kind "mcp")
                ;; MCP on the standard input and output (agents/mcp-server)
                '(mcp-server-start))
               (else '(noop)))))))

(define (session-command-line items)
  ;; the items of the command line as one command, in their order: the code
  ;; of -x is evaluated by the C++ as before (one body, where a definition
  ;; is seen by the next commands, and an error stops the rest)
  (let loop ((l items) (new-window? #f) (r ""))
    (if (null? l)
        (cons r new-window?)
        (let ((file? (in? (caar l) '("file" "literal"))))
          (loop (cdr l) (or new-window? file?)
                (string-append r " " (session-item->code (car l) new-window?)))))))

(define (session-task task)
  ;; the manual, the reference suite or the test suite, which quit when done
  (let ((kind (car task)) (dir (cadr task)))
    (cond ((== kind "build-manual") (build-manual dir delayed-quit))
          ((== kind "reference-suite") (build-ref-suite dir delayed-quit))
          ((== kind "test-suite") (run-test-suite dir delayed-quit)))))

(define (session-messages install new-window?)
  ;; the welcome page after an install, the recent changes after an upgrade
  (cond ((== install 1)
         (load-help-article "about/welcome/new-welcome"))
        ((== install 2)
         (with u "tmfs://help/plain/tm/doc/about/changes/changes-recent.en.tm"
           (if new-window? (load-buffer u :new-window) (load-buffer u))))))

(define (session-line line)
  ;; the items and the tasks of @line, (tuple (tuple items) (tuple tasks))
  (let ((line (tree->stree line)))
    (cons (map cdr (cdr (cadr line))) (map cdr (cdr (caddr line))))))

(tm-define (session-code line)
  (:synopsis "The commands and the files of the command line @line, as code")
  ;; one body, which the C++ evaluates (from its loop, not from here) as it
  ;; evaluates the -x code: a definition of a -x is seen by the next command
  ;; and an error stops the rest
  (with code (car (session-command-line (car (session-line line))))
    (if (== code "") "" (string-append "(begin" code ")"))))

(define (session-quit? items tasks quit-asked? headless? keep? server?)
  ;; whether to quit after the commands and the files: when -q asks it, and
  ;; in headless mode unless -X asks to stay, a server runs, MCP is served
  ;; (it ends with its input) or the manual or a suite is made (they quit
  ;; when done)
  (or quit-asked?
      (and headless? (not keep?) (not server?) (null? tasks)
           (not (assoc "mcp" items)))))

(tm-define (session-start line install arguments? quit-asked? headless?
                          keep? server?)
  (:synopsis "Start the session of the command line")
  ;; @line: (tuple items tasks); @items: the files and the commands of the
  ;; command line, tuples (file url), (literal path), (code string),
  ;; (convert in out), (build-website in out), (update-website in out),
  ;; (mcp), which the C++ has queued already (session-code); @tasks: the
  ;; tuples (build-manual dir), (reference-suite dir), (test-suite dir);
  ;; @install: 1 after an install, 2 after an upgrade, else 0;
  ;; @arguments?: whether the command line has arguments; @quit-asked?: -q;
  ;; @headless?: -headless and the like; @keep?: -X; @server?: -server
  (let* ((l (session-line line))
         (tasks (cdr l))
         (quit? (session-quit? (car l) tasks quit-asked? headless? keep?
                               server?))
         (new-window? (cdr (session-command-line (car l))))
         ;; Tau: the home directory is new at each visit, until the page
         ;; keeps it: no welcome message over a document which was asked for
         (install (if (and arguments? (== (gui-version) "tau")) 0 install)))
    (when (null? (buffer-list))
      (open-place-geometry (stree->tree "")))
    (exec-delayed
     (lambda ()
       (for-each session-task tasks)
       ;; no messages before quitting
       (when (not quit?) (session-messages install new-window?))
       (delayed (:idle 500) (keyboard-focus-on "canvas"))))
    ;; quit after the commands and the files of the command line
    (when quit? (exec-delayed (lambda () (quit-TeXmacs))))))
