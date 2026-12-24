;; A file whose name has a colon, odd:f.tm: string->url would read the name
;; as the list of odd and f.tm (on Windows every name, C:\a\f.tm, was such a
;; list). Its buffer removed by C++ (notify-buffer-closed gets the name as a
;; string) leaves the sharing: B takes over. (Coverage of #1080: on Unix the
;; old code passed too, url->system gives the list back as the same name;
;; the shared files are not on Windows.)
(load (string-append (getenv "SH_DIR") "/lib.scm"))

(define (the-name) (system-literal->url FILE))

(define (A-steps)
  (list
   (act "load" (check "the name is not a list" (not (url-or? (the-name))))
        (load-buffer (the-name)))
   (step "A hosts" (== (role-of) 'host))
   (act "go" (sync-set! "a-loaded"))
   (wait-sync "b-joined")
   (act "A closes with the C++ call" (cpp-buffer-close (the-name))
        (check "A left" (not (shared-file? (the-name))))
        (sync-set! "a-gone"))
   (wait-sync "b-done")))

(define (B-steps)
  (list
   (wait-sync "a-loaded")
   (act "load" (load-buffer (the-name)))
   (step "B joins" (== (role-of) 'participant))
   (act "edit" (insert-text! 1 0 "Odd"))
   (step "the edit reached the host" (== (pending-count) 0))
   (act "joined" (sync-set! "b-joined"))
   (wait-sync "a-gone")
   (step "B hosts" (== (role-of) 'host))
   (act "check" (check "B has its edit" (string-starts? (para-text 1) "Odd")))
   (act "done" (sync-set! "b-done"))))

(run-steps (if (== ROLE "A") (A-steps) (B-steps)))
