;; The person (the host A, interactive) edits the markup of a pending proposal
;; of an agent (B) by hand before resolving it, then undoes (#963, #957):
;; a difference edited inside (a typo fixed in its new version) is still the
;; proposal's own markup, so that the undo of its Keep makes it pending again
;; in its block, and the undo of another proposal's Keep that made the body
;; again leaves it pending in its block; a choice of the Version tools that an
;; undo took back is forgotten at once, so that typing over that difference
;; afterwards makes the outcome "resolved", not "accepted".
(load (string-append (getenv "SH_DIR") "/lib.scm"))

(define (has-version? st)
  (and (pair? st)
       (or (and (memq (car st) '(version-both version-old version-new)) #t)
           (list-or (map has-version? (cdr st))))))
(define (version-in-doc?) (has-version? (body-stree)))
(define (sync-n n s) (string-append "r" (number->string n) "-" s))
(define (insert-block! i st)
  (tree-var-insert (body) i (stree->tree (list 'document st))))

(define (entry-of id)
  (with l (list-filter (or (shared-proposals (the-name)) '()) (lambda (e) (== (short-id (car e)) id)))
    (and (nnull? l) (car l))))
(define (index-of id) (and-with e (entry-of id) (caddr e)))
(define (status-of id) (and-with e (entry-of id) (cadr e)))

(define (first-version t)
  (cond ((tree-atomic? t) #f)
        ((version-context? t) t)
        (else (list-or (map first-version (tree-children t))))))
(define (versions t)
  (cond ((tree-atomic? t) '())
        ((version-context? t) (list t))
        (else (apply append (map versions (tree-children t))))))
(define (first-leaf t)
  (cond ((tree-atomic? t) t)
        ((> (tree-arity t) 0) (first-leaf (tree-ref t 0)))
        (else #f)))

(define (keep-step! id which . opt-nth)
  ;; the Review bar, as a step of its own: the cursor in the first (or the
  ;; @opt-nth) difference of the block of @id, Keep Old (0) or New (1)
  (with-buffer (the-name)
    (archive-state)
    (let* ((i (index-of id))
           (l (if (and i (>= i 0)) (versions (para i)) '()))
           (n (if (pair? opt-nth) (car opt-nth) 0))
           (vt (and (> (length l) n) (list-ref l n))))
      (and vt
           (begin
             (tree-go-to vt (if (tree-is? vt 'version-old) 0 1) :end)
             (and (inside-version?)
                  (begin (start-editing) (version-retain which) (end-editing) #t)))))))

(define (person-step! edit!)
  ;; an edit of the person, a step of its own
  (with-buffer (the-name) (archive-state) (start-editing) (edit!) (end-editing))
  #t)

(define (edit-in-difference! id)
  ;; the person fixes a typo inside the new version of the first difference
  ;; of @id (the same node, another content)
  (let* ((i (index-of id))
         (vt (and i (>= i 0) (first-version (para i))))
         (side (and vt (if (tree-is? vt 'version-both) (tree-ref vt 1) (tree-ref vt 0))))
         (leaf (and side (first-leaf side))))
    (and leaf (person-step! (lambda () (tree-insert leaf 0 "X"))))))

(define (type-over-difference! id s)
  ;; the person types @s over the first difference of @id (no choice)
  (let* ((i (index-of id))
         (vt (and i (>= i 0) (first-version (para i)))))
    (and vt (person-step! (lambda () (tree-assign vt s))))))

(define (step-redo!)
  (person-step! (lambda () (redo 0))))

(define (step-undo!)
  ;; an undo as the event loop makes it: a step of its own
  (person-step! (lambda () (undo 0))))

(define (find-para s)
  (let loop ((i 0))
    (cond ((>= i (para-count)) #f)
          ((== (version-normalize (para-text i)) s) i)
          (else (loop (+ i 1))))))
(define (holds-markup? id)
  ;; the proposal @id is pending in a block with version markup
  (and (== (status-of id) "pending")
       (with i (index-of id)
         (and i (>= i 0) (has-version? (para-text i))))))

(define (person! n edit!)
  ;; an edit of the person, then the agent may go on
  (list (act (sync-n n "person") (with-buffer (the-name) (edit!)) (sync-set! (sync-n n "p")))))

(define (A-steps)
  (append
   (list
    (act "interactive" (shared-set-interactive! #t))
    (act "load" (load-buffer FILE))
    (act "host" (check "A hosts" (== (role-of) 'host)))
    (act "go" (switch-to-buffer (the-name)) (sync-set! "a-loaded"))
    (wait-sync "b-joined")
    (step "agent listed" (= (length (shared-file-agents (the-name))) 1)))
   ;; 1. a word inserted, pending; the person fixes a typo in it, Keep New:
   ;; accepted; undo: pending again in its block (#963); Keep New: accepted
   (list
    (wait-sync (sync-n 1 "b"))
    (step "p1" (== (status-of "p1") "pending"))
    (act "edit 1" (check "p1: a typo fixed inside" (edit-in-difference! "p1")))
    (timed-wait 300)
    (act "check 1" (check "p1: still pending after the edit, in its block" (holds-markup? "p1")))
    (act "keep 1" (check "p1: Keep New" (keep-step! "p1" 1)))
    (step "settled 1" (== (status-of "p1") "accepted"))
    (act "undo 1" (step-undo!))
    (timed-wait 600)
    (act "check 1b" (check "p1: pending again after undo, in its block" (holds-markup? "p1")))
    (act "keep 1b" (check "p1: Keep New again" (keep-step! "p1" 1)))
    (step "settled 1b" (and (not (version-in-doc?)) (!= (status-of "p1") "pending")))
    (act "check 1c" (check "p1: accepted" (== (status-of "p1") "accepted"))
         (check "p1: the text, with the fix" (find-para "Hello Xbig world."))
         (sync-set! (sync-n 1 "a"))))
   ;; 2. a word change and an insertion pending; the person fixes a typo in
   ;; the word change, Keep New on the insertion (the body is made again),
   ;; undo: both pending in their blocks (#963); Keep Old on both: rejected
   (list
    (wait-sync (sync-n 2 "b"))
    (step "p2 p3" (and (== (status-of "p2") "pending") (== (status-of "p3") "pending")))
    (act "edit 2" (check "p2: a typo fixed inside" (edit-in-difference! "p2")))
    (timed-wait 300)
    (act "keep 2" (check "p3: Keep New" (keep-step! "p3" 1)))
    (step "settled 2" (== (status-of "p3") "accepted"))
    (timed-wait 300)
    (act "check 2" (check "p2: still pending after the Keep, in its block" (holds-markup? "p2")))
    (act "undo 2" (step-undo!))
    (timed-wait 600)
    (act "check 2b" (check "p2: still pending after undo, in its block" (holds-markup? "p2"))
         (check "p3: pending again after undo, in its block" (holds-markup? "p3"))
         (check "p3: after p2" (> (index-of "p3") (index-of "p2"))))
    (act "keep 2b" (check "p2: Keep Old" (keep-step! "p2" 0)))
    (step "settled 2b" (!= (status-of "p2") "pending"))
    (act "keep 2c" (check "p3: Keep Old" (keep-step! "p3" 0)))
    (step "settled 2c" (and (not (version-in-doc?)) (!= (status-of "p3") "pending")))
    (act "check 2c" (check "p2: rejected" (== (status-of "p2") "rejected"))
         (check "p3: rejected" (== (status-of "p3") "rejected"))
         (check "the text" (find-para "Second paragraph."))
         (check "no insertion" (not (find-para "Inserted.")))
         (sync-set! (sync-n 2 "a"))))
   ;; 3. two differences; Keep New on the first, undo (the choice is taken
   ;; back), the person types over that difference, Keep New on the second:
   ;; resolved, not accepted (#957)
   (person! 3 (lambda () (tree-assign (para (find-para "Third one.")) "one two three.")))
   (list
    (wait-sync (sync-n 3 "b"))
    (step "p4" (== (status-of "p4") "pending"))
    (act "keep 3" (check "p4: Keep New on the first" (keep-step! "p4" 1)))
    (timed-wait 300)
    (act "undo 3" (step-undo!))
    (timed-wait 600)
    (act "check 3" (check "p4: pending, both differences back" (holds-markup? "p4")))
    (act "type 3" (check "p4: the first difference typed over" (type-over-difference! "p4" "uno")))
    (timed-wait 300)
    (act "keep 3b" (check "p4: Keep New on the second" (keep-step! "p4" 1)))
    (step "settled 3" (and (not (version-in-doc?)) (!= (status-of "p4") "pending")))
    (act "check 3b" (check "p4: resolved (a difference typed over)" (== (status-of "p4") "resolved"))
         (check "the text" (list-or (map (lambda (st) (and (string? st) (string-starts? st "uno")
                                                           (string-ends? st "THREE.")))
                                         (map version-normalize (cdr (body-stree))))))
         (sync-set! (sync-n 3 "a"))))
   ;; 4. two equal differences (teh -> the); Keep New on the first, Keep
   ;; Old on the second, two undos, one redo (the Keep New again), Accept:
   ;; accepted, the choice redone is the newest one undone
   (person! 4 (lambda () (tree-assign (para (find-para "Second paragraph.")) "a teh b teh c.")))
   (list
    (wait-sync (sync-n 4 "b"))
    (step "p5" (== (status-of "p5") "pending"))
    (act "two 4" (check "p5: two equal differences"
                        (with l (map tm->stree (versions (para (index-of "p5"))))
                          (and (== (length l) 2) (== (car l) (cadr l))))))
    (act "keep 4" (check "p5: Keep New on the first" (keep-step! "p5" 1)))
    (timed-wait 300)
    (act "keep 4b" (check "p5: Keep Old on the second" (keep-step! "p5" 0)))
    (timed-wait 300)
    (act "undo 4" (step-undo!))
    (timed-wait 300)
    (act "undo 4b" (step-undo!))
    (timed-wait 300)
    (act "redo 4" (step-redo!))
    (timed-wait 600)
    (act "check 4" (check "p5: pending, one difference left" (holds-markup? "p5"))
         (check "p5: Accept" (shared-proposal-resolve! (the-name) (prop-id "p5") 'new)))
    (step "settled 4" (not (version-in-doc?)))
    (act "check 4b" (check "p5: accepted" (== (status-of "p5") "accepted"))
         (check "the text" (find-para "a the b the c."))
         (sync-set! (sync-n 4 "a"))))
   ;; 5. two equal differences; Keep New on the first, undo, the first typed
   ;; over, an unrelated edit undone, Accept: resolved (the undone choice
   ;; is not made again by an undo that does not concern it)
   (person! 5 (lambda () (tree-assign (para (find-para "Hello Xbig world.")) "d teh e teh f.")))
   (list
    (wait-sync (sync-n 5 "b"))
    (step "p6" (== (status-of "p6") "pending"))
    (act "keep 5" (check "p6: Keep New on the first" (keep-step! "p6" 1)))
    (timed-wait 300)
    (act "undo 5" (step-undo!))
    (timed-wait 600)
    (act "check 5" (check "p6: pending, both back" (holds-markup? "p6")))
    (act "type 5" (check "p6: the first typed over" (type-over-difference! "p6" "uno")))
    (timed-wait 300)
    (act "other 5" (person-step! (lambda () (insert-text! (find-para "a the b the c.") 0 "Z"))))
    (timed-wait 300)
    (act "undo 5b" (step-undo!))
    (timed-wait 600)
    (act "accept 5" (check "p6: Accept" (shared-proposal-resolve! (the-name) (prop-id "p6") 'new)))
    (step "settled 5" (not (version-in-doc?)))
    (act "check 5b" (check "p6: resolved (a difference typed over)" (== (status-of "p6") "resolved"))
         (sync-set! (sync-n 5 "a"))))
   ;; 6. two equal differences; Keep New on the second, then on the first:
   ;; accepted; undo: pending; the first typed over, that typing undone (the
   ;; difference is back, without its choice), Accept: accepted (the choice
   ;; of the second is still made)
   (person! 6 (lambda () (tree-assign (para (find-para "a the b the c.")) "g teh h teh i.")))
   (list
    (wait-sync (sync-n 6 "b"))
    (step "p7" (== (status-of "p7") "pending"))
    (act "keep 6" (check "p7: Keep New on the second" (keep-step! "p7" 1 1)))
    (timed-wait 300)
    (act "keep 6b" (check "p7: Keep New on the first" (keep-step! "p7" 1)))
    (step "settled 6" (== (status-of "p7") "accepted"))
    (act "undo 6" (step-undo!))
    (timed-wait 600)
    (act "check 6" (check "p7: pending again" (holds-markup? "p7")))
    (act "type 6" (check "p7: the first typed over" (type-over-difference! "p7" "uno")))
    (timed-wait 300)
    (act "undo 6b" (step-undo!))
    (timed-wait 600)
    (act "accept 6" (check "p7: Accept" (shared-proposal-resolve! (the-name) (prop-id "p7") 'new)))
    (step "settled 6b" (not (version-in-doc?)))
    (act "check 6b" (check "p7: accepted" (== (status-of "p7") "accepted"))
         (check "the text" (find-para "g the h the i."))
         (sync-set! (sync-n 6 "a"))))
   ;; 7. two equal differences, Accept in Tools > Agents (its block is
   ;; replaced), undo: pending again, the block found with both differences
   (person! 7 (lambda () (tree-assign (para (find-para "g the h the i.")) "j teh k teh l.")))
   (list
    (wait-sync (sync-n 7 "b"))
    (step "p8" (== (status-of "p8") "pending"))
    (act "two 7" (check "p8: two equal differences"
                        (with l (map tm->stree (versions (para (index-of "p8"))))
                          (and (== (length l) 2) (== (car l) (cadr l))))))
    (act "accept 7" (with-buffer (the-name) (archive-state))
         (check "p8: Accept" (shared-proposal-resolve! (the-name) (prop-id "p8") 'new)))
    (step "settled 7" (not (version-in-doc?)))
    (act "check 7" (check "p8: accepted" (== (status-of "p8") "accepted")))
    (act "undo 7" (step-undo!))
    (timed-wait 600)
    (act "check 7b" (check "p8: pending again after the undo of its Accept" (holds-markup? "p8")))
    (act "clean 7" (with-buffer (the-name) (archive-state) (start-editing) (version-retain-all 1) (end-editing)))
    (step "settled 7b" (not (version-in-doc?)))
    (act "check 7c" (check "p8: accepted again" (== (status-of "p8") "accepted"))
         (sync-set! (sync-n 7 "a"))))
   ;; 8. two equal differences (p9) and an insertion (p10); Keep New on the
   ;; insertion (the body is made again), undo: both pending in their blocks
   (person! 8 (lambda () (tree-assign (para (find-para "j the k the l.")) "m teh n teh o.")))
   (list
    (wait-sync (sync-n 8 "b"))
    (step "p9 p10" (and (== (status-of "p9") "pending") (== (status-of "p10") "pending")))
    (act "keep 8" (check "p10: Keep New" (keep-step! "p10" 1)))
    (step "settled 8" (== (status-of "p10") "accepted"))
    (timed-wait 300)
    (act "check 8" (check "p9: pending after the Keep" (holds-markup? "p9")))
    (act "undo 8" (step-undo!))
    (timed-wait 600)
    (act "check 8b" (check "p9: still pending after undo, in its block" (holds-markup? "p9"))
         (check "p10: pending again after undo" (holds-markup? "p10")))
    (act "clean 8" (with-buffer (the-name) (archive-state) (start-editing) (version-retain-all 1) (end-editing)))
    (step "settled 8b" (not (version-in-doc?)))
    (act "check 8c" (check "p9: accepted" (== (status-of "p9") "accepted"))
         (check "p10: accepted" (== (status-of "p10") "accepted"))
         (sync-set! (sync-n 8 "a"))))
   (list
    (wait-sync "b-done")
    (act "A out" (publish-body!) (sync-set! "a-done")))))

(define (verdict-kind) (let ((v (shared-file-verdict (the-name)))) (and v (car v))))
(define rb0 0)

(define (propose-and-wait n edit!)
  ;; edit, wait for the host's verdict (proposed: the edit is taken back) and
  ;; for the markup
  (list (act (sync-n n "edit") (set! rb0 (shared-stat 'rolled-back)) (edit!))
        (step (sync-n n "verdict") (and (> (shared-stat 'rolled-back) rb0) (eq? (verdict-kind) 'proposed)))
        (step (sync-n n "markup") (version-in-doc?))
        (act (sync-n n "b") (sync-set! (sync-n n "b")))))

(define (propose-and-wait* n edit1! edit2!)
  ;; two proposals pending at once
  (list (act (sync-n n "edit1") (set! rb0 (shared-stat 'rolled-back)) (edit1!))
        (step (sync-n n "verdict1") (and (> (shared-stat 'rolled-back) rb0) (eq? (verdict-kind) 'proposed)))
        (step (sync-n n "markup1") (version-in-doc?))
        (act (sync-n n "edit2") (set! rb0 (shared-stat 'rolled-back)) (edit2!))
        (step (sync-n n "verdict2") (and (> (shared-stat 'rolled-back) rb0) (eq? (verdict-kind) 'proposed)))
        (act (sync-n n "b") (sync-set! (sync-n n "b")))))

(define (agent-hears n id status)
  (list (wait-sync (sync-n n "a"))
        (step (sync-n n "hear") (== (status-of id) status))
        (act (sync-n n "heard") (check (string-append "the agent hears: " id " " status) #t))))

(define (round n edit! id status)
  (append (propose-and-wait n edit!) (agent-hears n id status)))

(define (B-steps)
  (append
   (list
    (wait-sync "a-loaded")
    (act "agent" (shared-set-agent! #t))
    (act "load" (load-buffer FILE))
    (act "participant" (check "B participates" (== (role-of) 'participant)))
    (step "mode" (eq? (shared-agent-mode (the-name)) 'propose))
    (act "sig" (sync-set! "b-joined")))
   (round 1 (lambda () (insert-text! 1 6 "big ")) "p1" "accepted")
   (propose-and-wait* 2 (lambda () (insert-text! 2 7 "new ")) (lambda () (insert-block! 3 "Inserted.")))
   (agent-hears 2 "p2" "rejected")
   (list (wait-sync (sync-n 3 "p")) (step "3 there" (find-para "one two three.")))
   (round 3 (lambda () (tree-assign (para (find-para "one two three.")) "ONE two THREE.")) "p4" "resolved")
   (list (wait-sync (sync-n 4 "p")) (step "4 there" (find-para "a teh b teh c.")))
   (round 4 (lambda () (tree-assign (para (find-para "a teh b teh c.")) "a the b the c.")) "p5" "accepted")
   (list (wait-sync (sync-n 5 "p")) (step "5 there" (find-para "d teh e teh f.")))
   (round 5 (lambda () (tree-assign (para (find-para "d teh e teh f.")) "d the e the f.")) "p6" "resolved")
   (list (wait-sync (sync-n 6 "p")) (step "6 there" (find-para "g teh h teh i.")))
   (round 6 (lambda () (tree-assign (para (find-para "g teh h teh i.")) "g the h the i.")) "p7" "accepted")
   (list (wait-sync (sync-n 7 "p")) (step "7 there" (find-para "j teh k teh l.")))
   (round 7 (lambda () (tree-assign (para (find-para "j teh k teh l.")) "j the k the l.")) "p8" "accepted")
   (list (wait-sync (sync-n 8 "p")) (step "8 there" (find-para "m teh n teh o.")))
   (propose-and-wait* 8 (lambda () (tree-assign (para (find-para "m teh n teh o.")) "m the n the o."))
                      (lambda () (insert-block! (para-count) "Inserted again.")))
   (agent-hears 8 "p10" "accepted")
   (list
    (act "out" (publish-body!) (sync-set! "b-done"))
    (wait-sync "a-done"))))

(run-steps (if (== ROLE "A") (A-steps) (B-steps)))
