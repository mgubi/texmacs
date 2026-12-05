
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; MODULE      : part-shared.scm
;; DESCRIPTION : shared documents or parts of documents (active linking)
;; COPYRIGHT   : (C) 2015  Joris van der Hoeven
;;
;; This software falls under the GNU general public license version 3 or later.
;; It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
;; in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(texmacs-module (part part-shared)
  (:use (utils plugins plugin-eval)))

;; TODO: better undo in case of several mirrors in one document
;; TODO: nested mirror don't work appropriately (due to unique identifier
;; separation, which should not be enforced in this case).

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Useful subroutines
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (mirror-context? t)
  (and (or (tree-func? t 'mirror 3)
           (tree-func? t 'shared 3)
           (tree-func? t 'folded-comment 7)
           (tree-func? t 'unfolded-comment 7)
           (tree-func? t 'mirror-comment 7)
           (tree-func? t 'carbon-comment 7))
       (tree-atomic? (tree-ref t 0))
       (tree-atomic? (tree-ref t 1))))

(define (mirror-body? t)
  (and (tree->path t)
       (mirror-context? (tree-up t))
       (== (tree-index t) (- (tree-arity (tree-up t)) 1))))

(define (mirror-unique-id t)
  (or (and (mirror-context? t) (tree->string (tree-ref t 0)))
      (and (mirror-body? t) (mirror-unique-id (tree-up t)))))

(define (mirror-id t)
  (or (and (mirror-context? t) (tree->string (tree-ref t 1)))
      (and (mirror-body? t) (mirror-id (tree-up t)))))

(define (mirror-list t)
  (cond ((mirror-body? t)
         (with other? (lambda (u) (!= (tree->path t) (tree->path u)))
           (list-filter (id->trees (mirror-id t)) other?)))
        ((mirror-context? t)
         (mirror-list (tree-ref t (- (tree-arity t) 1))))
        (else (list))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Scheduling the delayed treatments
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; The changes of the mirrors, of the comments and of the shared buffers are
;; treated in delayed commands, one at a time: a change schedules a treatment
;; when none is queued. A queued treatment which did not start after a few
;; seconds is taken as lost (a delayed command which was dropped), and the
;; next change schedules another: one lost treatment no longer stops the
;; synchronization for the rest of the session (#915). Each treatment says
;; when it starts (treatment-done), and one which runs when there is nothing
;; left to treat does nothing.

(define treatment-queued (make-ahash-table)) ;; name -> time when queued
(define treatment-lost-after 5000)           ;; milliseconds

(define (treatment-queue name cmd)
  (with since (ahash-ref treatment-queued name)
    (when (or (not since) (> (- (texmacs-time) since) treatment-lost-after))
      (ahash-set! treatment-queued name (texmacs-time))
      (delayed (:idle 1) (cmd)))))

(define (treatment-done name)
  (ahash-remove! treatment-queued name))

(define (with-treatment-error what thunk . opt-failed)
  ;; run @thunk; an error is reported (on the standard error) and does not
  ;; stop the treatment of the other copies; then @opt-failed runs
  (catch #t thunk
    (lambda args
      (display-err* "TeXmacs] error in the treatment of " what ": " args "\n")
      (when (nnull? opt-failed) ((car opt-failed))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Inserting new mirrors
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(tm-define (make-mirror name)
  (:argument name "Channel")
  (let* ((l (id->trees name))
         (id (create-unique-id)))
    (if (and (nnull? l) (mirror-body? (car l)))
        (let* ((doc (tm->stree (car l)))
               (p (path-start doc '())))
          (insert-go-to `(mirror ,id ,name ,doc) (cons 2 p)))
        (insert-go-to `(mirror ,id ,name "") (list 2 0)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Initialization and expensive synchronization
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define mirror-author (new-author))
(define mirror-initialized (make-ahash-table))
(define mirror-black-list (make-ahash-table))

(define (mirror-white-listed? t)
  (not (ahash-ref mirror-black-list (mirror-unique-id t))))

(define (mirror-in-sync? t wrt)
  (and (mirror-white-listed? t) (== t wrt)))

(define (mirror-up-to-date? t)
  (list-and (map (cut mirror-in-sync? <> t) (mirror-list t))))

(define (mirror-invalidate t)
  ;;(display* "Invalidate " (mirror-id t) ", " (mirror-unique-id t)
  ;;", " (tm->stree t) "\n")
  (when (and (tree->path t) (mirror-body? t) (mirror-unique-id t))
    ;; an invalidation schedules a synchronization when none is queued
    (treatment-queue 'mirror-synchronize
      (lambda ()
        ;; (the synchronization also follows a separation which failed)
        (dynamic-wind
          (lambda () (noop))
          (lambda () (mirror-separate))
          (lambda () (delayed (:idle 1) (mirror-synchronize))))))
    (ahash-set! mirror-black-list (mirror-unique-id t) #t)))

(define (mirror-separate)
  (with-author mirror-author
    (with-global mirror-idle? #f
      (for (uid (ahash-set->list mirror-black-list))
        (with l (id->trees uid)
          (when (>= (length l) 2)
            ;;(display* "Separating " uid "\n")
            (ahash-remove! mirror-black-list uid)
            (for (t l)
              (when (mirror-body? t)
                (with nid (create-unique-id)
                  (tree-set (tree-ref t :up 0) nid)
                  (ahash-set! mirror-black-list nid #t))))))))))

(define (mirror-synchronize)
  ;; the black list is emptied and the next invalidation schedules a
  ;; synchronization also after an error
  (dynamic-wind
    (lambda () (noop))
    mirror-synchronize-sub
    (lambda ()
      (set! mirror-black-list (make-ahash-table))
      (treatment-done 'mirror-synchronize))))

(define (mirror-synchronize-sub)
  (with-author mirror-author
    (with-global mirror-idle? #f
      (with failed (make-ahash-table)
        (for (uid (ahash-set->list mirror-black-list))
          (for (t (id->trees uid))
            (when (not (mirror-up-to-date? t))
              (with l (list-filter (mirror-list t) mirror-white-listed?)
                (when (null? l)
                  (ahash-set! failed (mirror-id t) #t))
                (when (nnull? l)
                  (tree-set! t (tree-copy (car l))))))))
        (for (id (ahash-set->list failed))
          ;;(display* "Forcefully synchronize " id "\n")
          (with l (id->trees id)
            (when (>= (length l) 2)
              (for (t (cdr l))
                (tree-set! t (tree-copy (car l)))))))))))

(tm-define (mirror-initialize t)
  (:secure #t)
  (when (mirror-body? t)
    (with key (cons (mirror-id t) (mirror-unique-id t))
      (when (not (ahash-ref mirror-initialized key))
        ;;(display* "Initializing " key "\n")
        (when (not (mirror-up-to-date? t))
          (mirror-invalidate t))
        (ahash-set! mirror-initialized key #t))
      (when (>= (length (id->trees (mirror-unique-id t))) 2)
        (mirror-invalidate t))))
  "")

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Updating
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define mirror-idle? #t)
(define mirror-pending (make-ahash-table))
(define mirror-announced (make-ahash-table)) ;; unique id -> #t, until done

(define (mirror-treat-pending)
  ;; the changes are taken first, as in live-treat-pending: an error in the
  ;; treatment of one copy neither leaves them in the table nor stops the
  ;; treatment of the next changes (#915); the copy is then synchronized
  ;; (and a change whose end was not seen does not hide the next ones)
  (let ((pending (ahash-table->list mirror-pending)))
    (set! mirror-pending (make-ahash-table))
    (set! mirror-announced (make-ahash-table))
    (treatment-done 'mirror-treat-pending)
    (with-author mirror-author
      (with-global mirror-idle? #f
        (for (key-im pending)
          (with-treatment-error "a mirror"
            (lambda () (mirror-treat-copy key-im))))))))

(define (mirror-treat-copy key-im)
  ;; the changes of a copy (or the copy synchronized when they fail)
  (when (not (ahash-ref mirror-black-list (car key-im)))
    (let* ((l (id->trees (car key-im)))
           (ok? (== (length l) 1))
           (t (and (nnull? l) (car l))))
      (with-treatment-error "a mirror"
        (lambda ()
          (for (mod (reverse (cdr key-im)))
            (when ok?
              (if (modification-applicable? t mod)
                  (begin
                    ;;(display* "Applying " (modification->scheme mod)
                    ;;" to " (tm->stree t) "\n")
                    (modification-apply! t mod))
                  (set! ok? #f)))))
        (lambda () (set! ok? #f)))
      (when (and t (not ok?))
        (mirror-invalidate t)))))

(define (mirror-list-notify l mod)
  (for (m l)
    (with uid (mirror-unique-id m)
      (when uid
        (treatment-queue 'mirror-treat-pending mirror-treat-pending)
        (with old (or (ahash-ref mirror-pending uid) (list))
          (ahash-set! mirror-pending uid
                      (cons (modification-copy mod) old)))))))

(tm-define (mirror-notify event t mod)
  (:secure #t)
  ;; A change of a mirror is announced to each observer of its body, all
  ;; before the change is made, and then done to each: when the buffer has
  ;; several views, each editor has its observer (#833, as #796 for live
  ;; documents), and only the first announcement is kept, until the change
  ;; is done.
  (when (and (== event 'done) (mirror-body? t))
    (and-with uid (mirror-unique-id t)
      (ahash-remove! mirror-announced uid)))
  (when (and mirror-idle?
             ;;(not (busy-versioning?))
             (== event 'announce)
             (!= (modification-type mod) 'set-cursor)
             (mirror-body? t)
             (not (ahash-ref mirror-announced (mirror-unique-id t))))
    (and-with uid (mirror-unique-id t)
      (ahash-set! mirror-announced uid #t))
    ;;(display* event ", " (tree->path t) ", "
    ;;(modification->scheme mod) "\n")
    (and-with p (tree-up t)
      (when (tree-func? p 'shared)
        (buffer-initialize-shared (mirror-id p) t)
        (buffer-notify-shared (mirror-id p) mod)))
    (with l (mirror-list t)
      (mirror-list-notify l mod))))
      
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Sharing entire buffers
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; A buffer of an included file which is also shown in a part view
;; (part-tmfs.scm) is kept in sync with the copy of the part view: its
;; changes are applied to the copy, those of the copy to it. The copy is
;; made from the buffer when the part view is loaded; if the two differ
;; when the copy is changed for the first time and the buffer has unsaved
;; changes, the buffer is not synchronized ("diverged", until it is closed
;; or the part view is saved): copying one over the other would lose
;; changes. Saving the part view then refuses to write that file while the
;; buffer has unsaved changes.

;; The tables are keyed by the identifiers of the buffers, the url->unix of
;; their names (attach_notifier, new_buffer.cpp), which are also those of
;; the copies (make-shared, part-tmfs.scm). An identifier is turned back
;; into the name of its buffer with unix->url: given as a string where a
;; url is expected, it would be read as a path of the system, and on
;; Windows "/C/dir/a.tm" is then the relative "C/dir/a.tm", the name of no
;; buffer.

(define buffer-shared-list (make-ahash-table))
(define buffer-pending (make-ahash-table))
(define buffer-black-list (make-ahash-table))
(define buffer-diverged (make-ahash-table))

(tm-define (buffer-initialize id t buf)
  (ahash-set! buffer-shared-list id #t))

(tm-define (buffer-notify event t mod)
  (when (and mirror-idle?
             ;;(not (busy-versioning?))
             (== event 'announce)
             (!= (modification-type mod) 'set-cursor))
    (with ids (list-filter (tree->ids t)
                           (cut ahash-ref buffer-shared-list <>))
      (when (== (length ids) 1)
        (let* ((other? (lambda (u) (!= (tree->path t) (tree->path u))))
               (l (list-filter (id->trees (car ids)) other?)))
          (mirror-list-notify l mod))))))

(tm-define (buffer-initialize-shared id . opt-copy)
  ;; @opt-copy: the copy of the part view, before its first change
  (with buf (unix->url id)
    ;;(when (not (buffer-exists? buf))
    ;;  (delayed
    ;;    (:idle 1)
    ;;    (load-buffer buf :background)))
    (if (not (ahash-ref buffer-shared-list id))
        (when (buffer-exists? buf)
          (if (and (nnull? opt-copy)
                   (or (buffer-modified? buf)
                       (ahash-ref buffer-diverged id))
                   (!= (tm->stree (buffer-get-body buf))
                       (tm->stree (car opt-copy))))
              (ahash-set! buffer-diverged id #t)
              (begin
                (buffer-attach-notifier buf)
                (ahash-remove! buffer-diverged id)
                (ahash-set! buffer-shared-list id #t)
                (ahash-set! buffer-black-list id #t))))
        (when (not (buffer-exists? buf))
          (ahash-remove! buffer-shared-list id)))
    (when (not (buffer-exists? buf))
      (ahash-remove! buffer-diverged id))))

(define (buffer-restore id)
  (with-author mirror-author
    (with-global mirror-idle? #f
      (let* ((t (buffer-get-body (unix->url id)))
             (other? (lambda (u) (!= (tree->path t) (tree->path u))))
             (l (list-filter (id->trees id) other?)))
        (when (nnull? l)
          (tree-set! t (tree-copy (car l))))
        (ahash-remove! buffer-black-list id)))))

(define (buffer-treat-pending)
  ;; (the changes are taken first, as in mirror-treat-pending, #915)
  (let ((pending (ahash-table->list buffer-pending)))
    (set! buffer-pending (make-ahash-table))
    (treatment-done 'buffer-treat-pending)
    (with-author mirror-author
      (with-global mirror-idle? #f
        (for (key-im pending)
          (with-treatment-error "a shared buffer"
            (lambda ()
              (let* ((id (car key-im))
                     (ok? (not (ahash-ref buffer-black-list id)))
                     (t #f))
                (with-treatment-error "a shared buffer"
                  (lambda ()
                    (set! t (buffer-get-body (unix->url id)))
                    (for (mod (reverse (cdr key-im)))
                      (when ok?
                        (if (modification-applicable? t mod)
                            (begin
                              ;;(display* "Applying " (modification->scheme mod)
                              ;;" to " (tm->stree t) "\n")
                              (modification-apply! t mod))
                            (set! ok? #f)))))
                  (lambda () (set! ok? #f)))
                (when (and t (not ok?))
                  (buffer-restore id))))))))))

;; Saving a part view: the pending changes are applied first, and the
;; body of a buffer which was not synchronized is replaced by the copy.

(tm-define (buffer-shared-flush)
  (when (> (ahash-size buffer-pending) 0)
    (buffer-treat-pending)))

(tm-define (buffer-shared-set-body buf body)
  (with-author mirror-author
    (with-global mirror-idle? #f
      ;; (tree-set, not the macro tree-set!, which needs a variable)
      (tree-set (buffer-get-body buf) (tm->tree body))))
  (with id (url->unix buf)
    (ahash-remove! buffer-diverged id)
    (ahash-remove! buffer-pending id)
    (ahash-remove! buffer-black-list id)))

(tm-define (buffer-notify-shared id mod)
  (when (ahash-ref buffer-shared-list id)
    (treatment-queue 'buffer-treat-pending buffer-treat-pending)
    (with old (or (ahash-ref buffer-pending id) (list))
      (ahash-set! buffer-pending id
                  (cons (modification-copy mod) old)))))
