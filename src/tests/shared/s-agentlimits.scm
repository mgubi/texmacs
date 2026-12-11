;; The person (the host A, interactive) resolves the proposals of an agent
;; (B), edits by hand and undoes and redoes (#957, the known limits left by
;; #960 and #1024): the differences of a proposal are known by their
;; identity (a note on each, which the copies kept by the history have), not
;; by their content, so that
;; 1. a resolved block edited in place still stands for its proposal: the
;;    undo of that edit, then of the Keep, makes it pending again;
;; 2. a copy of the proposal's own difference pasted into its resolved block
;;    is not its markup: an unrelated undo leaves it accepted;
;; 3. a difference edited and typed over in steps that no poll saw comes
;;    back by an undo as the proposal's own markup;
;; 4. 5. the undo of the Keep (or of the Accept in Tools > Agents) of a
;;    difference edited by hand makes it pending again; the redo gives the
;;    outcome found from its block: "resolved" (a known limit: the outcome
;;    after a change of the history never comes from choices made again);
;; 6. the undo of Retain all over an inline and a block proposal (the body
;;    made again) makes both pending; after the redo the block one is
;;    "accepted" from its block, the inline one "resolved" (known limit);
;; 7. the differences of a pending proposal keep their notes when another
;;    proposal's Keep makes the body again;
;; 8. 9. the undo of a Keep Old or a Reject that removed the block of an
;;    insertion makes it pending; the redo gives "resolved" (no block with
;;    its note: known limit);
;; 10. 11. Edit > Redo > Branch, and an undo and a plain redo after it, give
;;    the outcome found from the block: a hand deletion replayed is
;;    "resolved", a Keep Old "rejected", a Keep New "accepted";
;; 12. a Keep whose version is a tag makes the paragraph again: the copy
;;    gets the notes, and the undo of a later Retain all makes the proposal
;;    pending again;
;; 13. 14. 15. a hand edit that gives the document of a Keep undone (the
;;    difference typed over with its new version) is not that Keep: with
;;    the typing undone and redone, or an unrelated edit undone, the Keep
;;    New of the other difference gives "resolved"; a corrected difference
;;    typed over by hand after the undo of its Keep, then an unrelated word
;;    undone: "resolved";
;; 16. 17. 18. a pending difference replaced by a plain copy of itself (a
;;    cut and paste, an italic wrap) is not the proposal's own (a known
;;    limit; base matched it by content): after the undo of Retain all New,
;;    or of Accept, the markup is back in the block, plain version markup,
;;    and the proposal stays "accepted" (Tools > Agents cannot accept it);
;; 19. the same cut and paste, then another proposal's Keep that makes the
;;    body again, undone: the markup is back, but not the proposal's, which
;;    is "resolved" (known limit).
;; 20. two differences in a concat nested in a tag: the Keep New of the
;;    first makes that concat again (tree-normalize), the second keeps its
;;    note in the copy; Keep New on it, undo: pending again; Retain all Old:
;;    "resolved" (new, then old).
;; 21. copies of a pending difference pasted by the person into the blocks
;;    before and after its block, then its block deleted: the pointer of the
;;    proposal goes to a block next to it, which is not its block (neither
;;    its note nor a note of its differences, #1085): the proposal is not
;;    pending there ("resolved": other version markup is in the document),
;;    Tools > Agents does not resolve the copy; the undo of the deletion makes
;;    it pending again in its block; Keep New: "accepted", the copies stay.
;; 22. the whole block of a pending proposal made bold (a new node at its
;;    place, copies of the differences without their notes): its block is
;;    lost, "resolved" (a known limit, #1085: not told from a block joined
;;    there); the undo makes it pending again in its block; Tools > Agents
;;    accepts it.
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

(define (keep-step! id which)
  ;; the Review bar, as a step of its own: the cursor in the first
  ;; difference of the block of @id, Keep Old (0) or New (1)
  (with-buffer (the-name)
    (archive-state)
    (let* ((i (index-of id))
           (vt (and i (>= i 0) (first-version (para i)))))
      (and vt
           (begin
             (tree-go-to vt (if (tree-is? vt 'version-old) 0 1) :end)
             (and (inside-version?)
                  (begin (start-editing) (version-retain which) (end-editing) #t)))))))

(define (person-step! edit!)
  ;; an edit of the person, a history step of its own
  (with-buffer (the-name) (archive-state) (start-editing) (edit!) (end-editing))
  #t)
(define (step-undo!) (person-step! (lambda () (undo 0))))
(define (step-redo!) (person-step! (lambda () (redo 0))))

(define (difference-leaf id)
  ;; the first leaf of the new version of the first difference of @id
  (let* ((i (index-of id))
         (vt (and i (>= i 0) (first-version (para i))))
         (side (and vt (if (tree-is? vt 'version-both) (tree-ref vt 1) (tree-ref vt 0)))))
    (and side (first-leaf side))))
(define (edit-in-difference! id)
  ;; the person fixes a typo inside the first difference of @id (the same
  ;; node, another content)
  (with leaf (difference-leaf id)
    (and leaf (person-step! (lambda () (tree-insert leaf 0 "X"))))))
(define (type-over-difference! id s)
  ;; the person types @s over the first difference of @id (no choice)
  (let* ((i (index-of id))
         (vt (and i (>= i 0) (first-version (para i)))))
    (and vt (person-step! (lambda () (tree-assign vt s))))))
(define (type-in-block! id s)
  ;; the person types @s at the start of the block of @id, in place
  (let* ((i (index-of id)) (leaf (and i (>= i 0) (first-leaf (para i)))))
    (and leaf (tree-atomic? leaf) (person-step! (lambda () (tree-insert leaf 0 s))))))
(define (copy-difference! id)
  (with-buffer (the-name)
    (tree-select (first-version (para (index-of id))))
    (clipboard-copy "primary")
    (selection-cancel))
  #t)
(define (paste-at-end! id)
  (with-buffer (the-name)
    (archive-state)
    (tree-go-to (para (index-of id)) :end)
    (start-editing) (clipboard-paste "primary") (end-editing))
  #t)
(define (keep-nth! id n which)
  ;; Keep on the @n-th difference of the block of @id
  (with-buffer (the-name)
    (archive-state)
    (let* ((i (index-of id))
           (vs (and i (>= i 0) (versions (para i))))
           (vt (and vs (> (length vs) n) (list-ref vs n))))
      (and vt
           (begin
             (tree-go-to vt (if (tree-is? vt 'version-old) 0 1) :end)
             (and (inside-version?)
                  (begin (start-editing) (version-retain which) (end-editing) #t)))))))
(define (type-new-over! id n)
  ;; the person types, over the @n-th difference of @id, exactly its new
  ;; version (no choice)
  (let* ((i (index-of id))
         (vs (and i (>= i 0) (versions (para i))))
         (vt (and vs (> (length vs) n) (list-ref vs n))))
    (and vt (with nw (tm->stree (if (tree-is? vt 'version-both) (tree-ref vt 1) (tree-ref vt 0)))
              (tree-assign vt (stree->tree nw)) #t))))
(define (type-z!) (tree-insert (first-leaf (para 0)) 0 "Z"))
(define (two-diff-start n id)
  ;; Keep New on the first of two differences, undo
  (list
   (wait-sync (sync-n n "b"))
   (step (string-append id " there") (== (status-of id) "pending"))
   (act (sync-n n "two") (check (string-append id ": two differences") (== (length (versions (para (index-of id)))) 2)))
   (act (sync-n n "keep") (check (string-append id ": Keep New on the first") (keep-nth! id 0 1)))
   (timed-wait 600)
   (act (sync-n n "undo") (step-undo!))
   (timed-wait 600)
   (act (sync-n n "c1") (check (string-append id ": pending, both back")
                               (and (holds-markup? id) (== (length (versions (para (index-of id)))) 2))))))
(define (cut-paste-first! id)
  ;; the person cuts the first difference of @id and pastes it back
  (with-buffer (the-name)
    (archive-state)
    (start-editing)
    (tree-select (first-version (para (index-of id))))
    (clipboard-cut "primary")
    (clipboard-paste "primary")
    (end-editing))
  #t)
(define (wrap-first! id)
  ;; the person makes the first difference of @id italic
  (with-buffer (the-name)
    (archive-state)
    (start-editing)
    (tree-select (first-version (para (index-of id))))
    (make-with "font-shape" "italic")
    (selection-cancel)
    (end-editing))
  #t)
(define (copy-round n id prep! prep-name resolve!)
  ;; (a known limit: the copy is not the proposal's difference)
  (list
   (wait-sync (sync-n n "b"))
   (step (sync-n n "pending") (== (status-of id) "pending"))
   (act (sync-n n "prep") (check (string-append id ": " prep-name) (prep! id)))
   (timed-wait 600)
   (act (sync-n n "after") (check (string-append id ": pending, two differences, after " prep-name)
                                  (and (holds-markup? id) (== (length (versions (para (index-of id)))) 2))))
   (act (sync-n n "resolve") (resolve! id))
   (step (sync-n n "settled") (and (not (version-in-doc?)) (== (status-of id) "accepted")))
   (act (sync-n n "undo") (step-undo!))
   (timed-wait 800)
   (act (sync-n n "undone")
        (check (string-append id ": the markup back after the undo (" prep-name ")") (version-in-doc?))
        (check (string-append id ": still accepted, the copy is not its markup (limit)")
               (== (status-of id) "accepted"))
        (with-buffer (the-name) (archive-state))
        (check (string-append id ": Tools > Agents cannot accept it again")
               (not (shared-proposal-resolve! (the-name) (prop-id id) 'new))))
   (act (sync-n n "old") (keep-all! 0))
   (step (sync-n n "settled2") (not (version-in-doc?)))
   (timed-wait 600)
   (act (sync-n n "end") (check (string-append id ": still accepted (" prep-name ")") (== (status-of id) "accepted"))
        (sync-set! (sync-n n "a")))))
(define (keep-all! which)
  (person-step! (lambda () (version-retain-all which))))
(define (paste-at-end-of! i)
  ;; the person pastes the clipboard at the end of the block @i
  (with-buffer (the-name)
    (archive-state)
    (tree-go-to (para i) :end)
    (start-editing) (clipboard-paste "primary") (end-editing))
  #t)
(define (version-para-count)
  (length (list-filter (.. 0 (para-count)) (lambda (i) (has-version? (para-text i))))))
(define at21 #f)
(define (leaf-path leaf pos) (append (tree->path leaf) (list pos)))
(define (last-leaf t)
  (cond ((tree-atomic? t) t)
        ((> (tree-arity t) 0) (last-leaf (tree-ref t (- (tree-arity t) 1))))
        (else #f)))
(define (bold-block! i)
  ;; the person selects the whole block @i and makes it bold
  (with t (para i)
    (person-step!
     (lambda ()
       (selection-set (leaf-path (first-leaf t) 0)
                      (leaf-path (last-leaf t) (string-length (tree->string (last-leaf t)))))
       (make-with "font-series" "bold")
       (selection-cancel)))))
(define at22 #f)

;; round 20: a paragraph with a concat nested in a tag, and the agent's change
(define NEST-OLD '(concat "S " (with "font-shape" "italic" "alpha beta gamma delta") " e."))
(define NEST-NEW '(concat "S " (with "font-shape" "italic" (concat "ALPHA " (strong "beta") " gamma DELTA")) " e."))
(define (find-stree st)
  (let loop ((i 0))
    (cond ((>= i (para-count)) #f)
          ((== (para-text i) st) i)
          (else (loop (+ i 1))))))
(define (find-para s)
  (let loop ((i 0))
    (cond ((>= i (para-count)) #f)
          ((== (version-normalize (para-text i)) s) i)
          (else (loop (+ i 1))))))
;; the first block whose version markup has @s in a new version
(define (find-version-para s)
  (let loop ((i 0))
    (cond ((>= i (para-count)) 0)
          ((and (has-version? (para-text i))
                (string-contains? (object->string (para-text i)) s)) i)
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
   ;; 1. a word inserted, Keep New: accepted; a word typed in place in the
   ;; resolved block; undo the typing, undo the Keep: pending again in its
   ;; block; Keep New: accepted
   (list
    (wait-sync (sync-n 1 "b"))
    (step "p1" (== (status-of "p1") "pending"))
    (act "keep 1" (check "p1: Keep New" (keep-step! "p1" 1)))
    (step "settled 1" (== (status-of "p1") "accepted"))
    (act "type 1" (check "p1: a word typed in its resolved block" (type-in-block! "p1" "Oh ")))
    (timed-wait 300)
    (act "undo 1" (step-undo!))
    (timed-wait 300)
    (act "undo 1b" (step-undo!))
    (timed-wait 600)
    (act "check 1" (check "p1: pending again after the undo of the edit and of the Keep" (holds-markup? "p1")))
    (act "keep 1b" (check "p1: Keep New again" (keep-step! "p1" 1)))
    (step "settled 1b" (and (not (version-in-doc?)) (!= (status-of "p1") "pending")))
    (act "check 1b" (check "p1: accepted" (== (status-of "p1") "accepted"))
         (check "p1: the text" (find-para "Hello big world."))
         (sync-set! (sync-n 1 "a"))))
   ;; 2. a word inserted; its difference copied, Keep New: accepted; the
   ;; copy pasted into the resolved block (markup equal to its own), a word
   ;; typed elsewhere and undone: still accepted, Tools > Agents cannot
   ;; accept it again
   (list
    (wait-sync (sync-n 2 "b"))
    (step "p2" (== (status-of "p2") "pending"))
    (act "copy 2" (copy-difference! "p2"))
    (act "keep 2" (check "p2: Keep New" (keep-step! "p2" 1)))
    (step "settled 2" (== (status-of "p2") "accepted"))
    (act "paste 2" (check "p2: its difference pasted back into its block" (paste-at-end! "p2")))
    (timed-wait 600)
    (act "check 2" (check "p2: the pasted markup is there" (has-version? (para-text (index-of "p2")))))
    (act "type 2" (person-step! (lambda () (tree-insert (first-leaf (para (find-para "Hello big world."))) 0 "Z"))))
    (timed-wait 300)
    (act "undo 2" (step-undo!))
    (timed-wait 600)
    (act "check 2b" (check "p2: still accepted after the undo" (== (status-of "p2") "accepted"))
         (check "p2: Tools > Agents does not accept it" (not (shared-proposal-resolve! (the-name) (prop-id "p2") 'new))))
    (act "clean 2" (keep-all! 1))
    (step "settled 2b" (not (version-in-doc?)))
    (act "check 2c" (check "p2: accepted" (== (status-of "p2") "accepted"))
         (sync-set! (sync-n 2 "a"))))
   ;; 3. two differences; in two steps that no poll sees, a typo fixed in
   ;; the first, then the first typed over; undo the typing over: the
   ;; difference is back (with the typo fixed), pending in its block;
   ;; Retain all New: accepted
   (person! 3 (lambda () (tree-assign (para (find-para "Third one.")) "one two three.")))
   (list
    (wait-sync (sync-n 3 "b"))
    (step "p3" (== (status-of "p3") "pending"))
    (act "edit 3" (check "p3: a typo fixed in the first difference" (edit-in-difference! "p3"))
         (check "p3: then typed over" (type-over-difference! "p3" "uno")))
    (timed-wait 300)
    (act "undo 3" (step-undo!))
    (timed-wait 600)
    (act "check 3" (check "p3: pending after the undo, in its block" (holds-markup? "p3"))
         (check "p3: both differences back" (== (length (versions (para (index-of "p3")))) 2))
         (check "p3: the first with its typo fixed"
                (== (tm->stree (tree-ref (first-version (para (index-of "p3"))) 1)) "XONE ")))
    (act "keep 3" (keep-all! 1))
    (step "settled 3" (and (not (version-in-doc?)) (!= (status-of "p3") "pending")))
    (act "check 3b" (check "p3: accepted" (== (status-of "p3") "accepted"))
         (sync-set! (sync-n 3 "a"))))
   ;; 4. a word change; a typo fixed inside it, Keep New: accepted; undo:
   ;; pending; redo: accepted (the choice redone), not resolved
   (person! 4 (lambda () (tree-assign (para (find-para "Hello big world.")) "Fourth para.")))
   (list
    (wait-sync (sync-n 4 "b"))
    (step "p4" (== (status-of "p4") "pending"))
    (act "edit 4" (check "p4: a typo fixed inside" (edit-in-difference! "p4")))
    (timed-wait 300)
    (act "keep 4" (check "p4: Keep New" (keep-step! "p4" 1)))
    (step "settled 4" (== (status-of "p4") "accepted"))
    (act "undo 4" (step-undo!))
    (timed-wait 600)
    (act "check 4" (check "p4: pending after the undo" (holds-markup? "p4")))
    (act "redo 4" (step-redo!))
    (timed-wait 600)
    (act "check 4b" (check "p4: resolved after the redo (found from its block)" (== (status-of "p4") "resolved"))
         (check "p4: no markup" (not (version-in-doc?)))
         (sync-set! (sync-n 4 "a"))))
   ;; 5. the same with Accept in Tools > Agents
   (person! 5 (lambda () (tree-assign (para (find-para "Fourth Xnew para.")) "Fifth para.")))
   (list
    (wait-sync (sync-n 5 "b"))
    (step "p5" (== (status-of "p5") "pending"))
    (act "edit 5" (check "p5: a typo fixed inside" (edit-in-difference! "p5")))
    (timed-wait 300)
    (act "accept 5" (with-buffer (the-name) (archive-state))
         (check "p5: Accept" (shared-proposal-resolve! (the-name) (prop-id "p5") 'new)))
    (step "settled 5" (== (status-of "p5") "accepted"))
    (act "undo 5" (step-undo!))
    (timed-wait 600)
    (act "check 5" (check "p5: pending after the undo" (holds-markup? "p5")))
    (act "redo 5" (step-redo!))
    (timed-wait 600)
    (act "check 5b" (check "p5: resolved after the redo (found from its block)" (== (status-of "p5") "resolved"))
         (check "p5: no markup" (not (version-in-doc?)))
         (sync-set! (sync-n 5 "a"))))
   ;; 6. a word change and an inserted block pending; Retain all New (the
   ;; body is made again): both accepted; undo: both pending; redo: both
   ;; accepted
   (person! 6 (lambda () (tree-assign (para (find-para "Fifth Xnew para.")) "Sixth para.")))
   (list
    (wait-sync (sync-n 6 "b"))
    (step "p6 p7" (and (== (status-of "p6") "pending") (== (status-of "p7") "pending")))
    (act "keep 6" (keep-all! 1))
    (step "settled 6" (and (== (status-of "p6") "accepted") (== (status-of "p7") "accepted")))
    (timed-wait 300)
    (act "undo 6" (step-undo!))
    (timed-wait 600)
    (act "check 6" (check "p6: pending after the undo" (holds-markup? "p6"))
         (check "p7: pending after the undo" (holds-markup? "p7")))
    (act "redo 6" (step-redo!))
    (timed-wait 600)
    (act "check 6b" (check "p6: resolved after the redo (no block with its note)" (== (status-of "p6") "resolved"))
         (check "p7: accepted after the redo" (== (status-of "p7") "accepted"))
         (check "the text" (and (find-para "Sixth new para.") (find-para "Inserted.")))
         (sync-set! (sync-n 6 "a"))))
   ;; 7. a word change and an inserted block pending; Keep New on the block
   ;; (the body is made again: the word change is in a copy of its block),
   ;; then Keep New on the word change: accepted; undo: pending again in its
   ;; block (its difference has its note in the copy); Keep Old: rejected
   (person! 7 (lambda () (tree-assign (para (find-para "Sixth new para.")) "Seventh para.")))
   (list
    (wait-sync (sync-n 7 "b"))
    (step "p8 p9" (and (== (status-of "p8") "pending") (== (status-of "p9") "pending")))
    (act "keep 7" (check "p9: Keep New" (keep-step! "p9" 1)))
    (step "settled 7" (== (status-of "p9") "accepted"))
    (timed-wait 300)
    (act "check 7" (check "p8: pending after the Keep, in its block" (holds-markup? "p8")))
    (act "keep 7b" (check "p8: Keep New" (keep-step! "p8" 1)))
    (step "settled 7b" (== (status-of "p8") "accepted"))
    (act "undo 7" (step-undo!))
    (timed-wait 600)
    (act "check 7b" (check "p8: pending again after the undo, in its block" (holds-markup? "p8"))
         (check "p9: still accepted" (== (status-of "p9") "accepted")))
    (act "keep 7c" (check "p8: Keep Old" (keep-step! "p8" 0)))
    (step "settled 7c" (and (not (version-in-doc?)) (!= (status-of "p8") "pending")))
    (act "check 7c" (check "p8: rejected" (== (status-of "p8") "rejected"))
         (check "the text" (and (find-para "Seventh para.") (find-para "Inserted again.")))
         (sync-set! (sync-n 7 "a"))))
   ;; 8. an inserted block kept Old (its block removed): rejected; undo:
   ;; pending; redo: rejected (the choice redone with its block), not
   ;; resolved; the same with Reject in Tools > Agents
   (list
    (wait-sync (sync-n 8 "b"))
    (step "p10" (== (status-of "p10") "pending"))
    (act "keep 8" (check "p10: Keep Old" (keep-step! "p10" 0)))
    (step "settled 8" (== (status-of "p10") "rejected"))
    (act "undo 8" (step-undo!))
    (timed-wait 600)
    (act "check 8" (check "p10: pending after the undo" (holds-markup? "p10")))
    (act "redo 8" (step-redo!))
    (timed-wait 600)
    (act "check 8b" (check "p10: resolved after the redo (its block removed)" (== (status-of "p10") "resolved"))
         (check "no insertion" (not (find-para "Inserted twice."))))
    (act "sig 8" (sync-set! (sync-n 8 "a"))))
   (list
    (wait-sync (sync-n 9 "b"))
    (step "p11" (== (status-of "p11") "pending"))
    (act "reject 9" (with-buffer (the-name) (archive-state))
         (check "p11: Reject" (shared-proposal-resolve! (the-name) (prop-id "p11") 'old)))
    (step "settled 9" (== (status-of "p11") "rejected"))
    (act "undo 9" (step-undo!))
    (timed-wait 600)
    (act "check 9" (check "p11: pending after the undo" (holds-markup? "p11")))
    (act "redo 9" (step-redo!))
    (timed-wait 600)
    (act "check 9b" (check "p11: resolved after the redo (its block removed)" (== (status-of "p11") "resolved"))
         (check "no insertion" (not (find-para "Inserted thrice."))))
    (act "sig 9" (sync-set! (sync-n 9 "a"))))
   ;; 10. Redo > Branch replaying a hand deletion: a word change; its block
   ;; deleted by hand, undo: pending; Keep New, undo: pending; Edit > Redo
   ;; > Branch 2 (the deletion): not accepted (the Keep is not the step
   ;; replayed)
   (person! 10 (lambda () (insert-block! (para-count) "Tenth para.")))
   (list
    (wait-sync (sync-n 10 "b"))
    (step "p12" (== (status-of "p12") "pending"))
    (act "delete 10" (check "p12: its block deleted by hand"
                            (person-step! (lambda () (tree-remove (body) (index-of "p12") 1)))))
    (step "settled 10" (!= (status-of "p12") "pending"))
    (act "undo 10" (step-undo!))
    (timed-wait 600)
    (act "check 10" (check "p12: pending after the undo of the deletion" (holds-markup? "p12")))
    (act "keep 10" (check "p12: Keep New" (keep-step! "p12" 1)))
    (step "settled 10b" (== (status-of "p12") "accepted"))
    (act "undo 10b" (step-undo!))
    (timed-wait 600)
    (act "check 10b" (check "p12: pending after the undo of the Keep" (holds-markup? "p12")))
    (act "branch 10" (person-step! (lambda () (redo 1))))
    (timed-wait 600)
    (act "check 10c" (check "p12: the deletion replayed" (not (find-para "Tenth new para.")))
         (check "p12: not accepted after the replay of the deletion" (== (status-of "p12") "resolved")))
    (act "undo 10c" (step-undo!))
    (timed-wait 600)
    (act "check 10d" (check "p12: pending after the undo of the replayed deletion" (holds-markup? "p12")))
    (act "redo 10" (step-redo!))
    (timed-wait 600)
    (act "check 10e" (check "p12: the deletion redone" (not (find-para "Tenth new para.")))
         (check "p12: resolved after the redo of the deletion" (== (status-of "p12") "resolved")))
    (act "sig 10" (sync-set! (sync-n 10 "a"))))
   ;; 11. Redo > Branch replaying an older choice: a word change kept Old,
   ;; undo, kept New, undo, Edit > Redo > Branch 2 (the Keep Old):
   ;; rejected, found from its block (not the newest choice undone)
   (person! 11 (lambda () (insert-block! (para-count) "Eleventh para.")))
   (list
    (wait-sync (sync-n 11 "b"))
    (step "p13" (== (status-of "p13") "pending"))
    (act "keep 11" (check "p13: Keep Old" (keep-step! "p13" 0)))
    (step "settled 11" (== (status-of "p13") "rejected"))
    (act "undo 11" (step-undo!))
    (timed-wait 600)
    (act "keep 11b" (check "p13: Keep New" (keep-step! "p13" 1)))
    (step "settled 11b" (== (status-of "p13") "accepted"))
    (act "undo 11b" (step-undo!))
    (timed-wait 600)
    (act "check 11" (check "p13: pending after the undos" (holds-markup? "p13")))
    (act "branch 11" (person-step! (lambda () (redo 1))))
    (timed-wait 600)
    (act "check 11b" (check "p13: the Keep Old replayed" (find-para "Eleventh para."))
         (check "p13: rejected after the replay of the Keep Old" (== (status-of "p13") "rejected")))
    (act "undo 11c" (step-undo!))
    (timed-wait 600)
    (act "check 11c" (check "p13: pending after the undo of the replayed Keep Old" (holds-markup? "p13")))
    (act "redo 11" (step-redo!))
    (timed-wait 600)
    (act "check 11d" (check "p13: rejected after the redo of the Keep Old" (== (status-of "p13") "rejected")))
    (act "undo 11d" (step-undo!))
    (timed-wait 600)
    (act "redo 11b" (person-step! (lambda () (redo 1))))
    (timed-wait 600)
    (act "check 11e" (check "p13: accepted after the replay of the Keep New" (== (status-of "p13") "accepted")))
    (act "sig 11" (sync-set! (sync-n 11 "a"))))
   ;; 12. a difference whose new version is a tag: its Keep New makes the
   ;; paragraph again (tree-normalize of a nested concat); the notes go to
   ;; the copy: a word typed elsewhere and undone, still pending; Retain
   ;; all New: accepted; undo: pending again; Retain all Old: resolved
   ;; (the first difference was kept New)
   (person! 12 (lambda () (insert-block! (para-count) "Twelfth paragraph.")))
   (list
    (wait-sync (sync-n 12 "b"))
    (step "p14" (== (status-of "p14") "pending"))
    (act "two 12" (check "p14: two differences" (== (length (versions (para (index-of "p14")))) 2)))
    (act "keep 12" (check "p14: Keep New on the first" (keep-step! "p14" 1)))
    (timed-wait 600)
    (act "check 12" (check "p14: pending after the Keep, in its block" (holds-markup? "p14")))
    (act "type 12" (person-step! (lambda () (tree-insert (first-leaf (para 0)) 0 "Z"))))
    (timed-wait 300)
    (act "undo 12" (step-undo!))
    (timed-wait 600)
    (act "check 12b" (check "p14: still pending after an unrelated undo" (holds-markup? "p14")))
    (act "keep 12b" (keep-all! 1))
    (step "settled 12" (== (status-of "p14") "accepted"))
    (act "undo 12b" (step-undo!))
    (timed-wait 600)
    (act "check 12c" (check "p14: pending again after the undo of Retain all" (holds-markup? "p14")))
    (act "keep 12c" (keep-all! 0))
    (step "settled 12c" (and (not (version-in-doc?)) (!= (status-of "p14") "pending")))
    (act "check 12d" (check "p14: resolved (New then Old)" (== (status-of "p14") "resolved"))
         (sync-set! (sync-n 12 "a"))))
   ;; 13. two differences; Keep New on the first, undo; the first typed
   ;; over by hand with its new version; that typing undone and redone;
   ;; Keep New on the second: resolved (the first was typed over)
   (person! 13 (lambda () (insert-block! (para-count) "alpha beta gamma.")))
   (two-diff-start 13 "p15")
   (list
    (act "type 13" (check "p15: the first typed over" (person-step! (lambda () (type-new-over! "p15" 0)))))
    (timed-wait 600)
    (act "undo 13" (step-undo!))
    (timed-wait 600)
    (act "redo 13" (step-redo!))
    (timed-wait 600)
    (act "keep 13" (check "p15: Keep New on the other" (keep-step! "p15" 1)))
    (step "settled 13" (!= (status-of "p15") "pending"))
    (act "check 13" (check "p15: resolved (typed over, undone, redone)" (== (status-of "p15") "resolved"))
         (sync-set! (sync-n 13 "a"))))
   ;; 14. the same with an unrelated word typed and undone after the typing
   (person! 14 (lambda () (insert-block! (para-count) "red green blue.")))
   (two-diff-start 14 "p16")
   (list
    (act "type 14" (check "p16: the first typed over" (person-step! (lambda () (type-new-over! "p16" 0)))))
    (timed-wait 600)
    (act "z 14" (person-step! type-z!))
    (timed-wait 600)
    (act "undo 14" (step-undo!))
    (timed-wait 600)
    (act "keep 14" (check "p16: Keep New on the other" (keep-step! "p16" 1)))
    (step "settled 14" (!= (status-of "p16") "pending"))
    (act "check 14" (check "p16: resolved (typed over, an unrelated undo)" (== (status-of "p16") "resolved"))
         (sync-set! (sync-n 14 "a"))))
   ;; 15. one difference corrected by hand, Keep New: accepted; undo:
   ;; pending; the corrected new version typed over it and a word typed
   ;; elsewhere in one step: resolved; the word undone: still resolved
   (person! 15 (lambda () (insert-block! (para-count) "Fifteenth para.")))
   (list
    (wait-sync (sync-n 15 "b"))
    (step "p17" (== (status-of "p17") "pending"))
    (act "edit 15" (check "p17: a typo fixed inside" (edit-in-difference! "p17")))
    (timed-wait 600)
    (act "keep 15" (check "p17: Keep New" (keep-step! "p17" 1)))
    (step "settled 15" (== (status-of "p17") "accepted"))
    (act "undo 15" (step-undo!))
    (timed-wait 600)
    (act "check 15" (check "p17: pending after the undo" (holds-markup? "p17")))
    (act "type 15" (person-step! (lambda () (type-new-over! "p17" 0))) (person-step! type-z!))
    (timed-wait 600)
    (act "check 15b" (check "p17: resolved (typed over)" (== (status-of "p17") "resolved")))
    (act "undo 15b" (step-undo!))
    (timed-wait 600)
    (act "check 15c" (check "p17: still resolved after an unrelated undo" (== (status-of "p17") "resolved"))
         (sync-set! (sync-n 15 "a"))))
   (person! 16 (lambda () (insert-block! (para-count) "six seven eight.")))
   (copy-round 16 "p18" cut-paste-first! "a difference cut and pasted" (lambda (id) (keep-all! 1)))
   (person! 17 (lambda () (insert-block! (para-count) "delta epsilon zeta.")))
   (copy-round 17 "p19" cut-paste-first! "a difference cut and pasted, Accept"
               (lambda (id) (with-buffer (the-name) (archive-state))
                       (shared-proposal-resolve! (the-name) (prop-id id) 'new)))
   (person! 18 (lambda () (insert-block! (para-count) "cyan magenta yellow.")))
   (copy-round 18 "p20" wrap-first! "a difference made italic" (lambda (id) (keep-all! 1)))
   (person! 19 (lambda () (insert-block! (para-count) "nine ten eleven.")))
   (list
    (wait-sync (sync-n 19 "b"))
    (step "p21 p22" (and (== (status-of "p21") "pending") (== (status-of "p22") "pending")))
    (act "cut 19" (check "p21: a difference cut and pasted" (cut-paste-first! "p21")))
    (timed-wait 600)
    (act "keep 19" (check "p22: Keep New (the body made again)" (keep-step! "p22" 1)))
    (step "settled 19" (== (status-of "p22") "accepted"))
    (timed-wait 600)
    (act "check 19" (check "p21: pending after the other Keep" (holds-markup? "p21")))
    (act "undo 19" (step-undo!))
    (timed-wait 800)
    (act "check 19b" (check "p22: pending after the undo of its Keep" (holds-markup? "p22"))
         (check "p21: resolved after the undo of the other Keep, the copy is not its markup (limit)"
                (== (status-of "p21") "resolved"))
         (check "p21: its markup is in the document" (has-version? (para-text (find-version-para "NINE ")))))
    (act "clean 19" (keep-all! 1))
    (step "settled 19c" (and (not (version-in-doc?)) (== (status-of "p22") "accepted")))
    (act "sig 19" (check "p21: still resolved" (== (status-of "p21") "resolved"))
         (sync-set! (sync-n 19 "a"))))
   (person! 20 (lambda () (insert-block! (para-count) NEST-OLD)))
   (list
    (wait-sync (sync-n 20 "b"))
    (step "p23" (== (status-of "p23") "pending"))
    (act "two 20" (check "p23: two differences in the nested concat" (== (length (versions (para (index-of "p23")))) 2)))
    (act "keep 20" (check "p23: Keep New on the first difference" (keep-nth! "p23" 0 1)))
    (timed-wait 600)
    (act "check 20" (check "p23: still pending with one difference"
                           (and (holds-markup? "p23") (= (length (versions (para (index-of "p23")))) 1)))
         (check "p23: the difference left keeps its note"
                (string-starts? (tree-note (car (versions (para (index-of "p23"))))) "agent-diff ")))
    (act "keep 20b" (check "p23: Keep New on the second" (keep-nth! "p23" 0 1)))
    (step "settled 20" (and (not (version-in-doc?)) (!= (status-of "p23") "pending")))
    (act "check 20b" (check "p23: accepted" (== (status-of "p23") "accepted")))
    (act "undo 20" (step-undo!))
    (timed-wait 800)
    (act "check 20c" (check "p23: pending again after the undo of the second Keep" (holds-markup? "p23")))
    (act "old 20" (keep-all! 0))
    (step "settled 20c" (not (version-in-doc?)))
    (timed-wait 600)
    (act "sig 20" (check "p23: resolved (new, then old)" (== (status-of "p23") "resolved"))
         (sync-set! (sync-n 20 "a"))))
   (person! 21 (lambda () (insert-block! (para-count) "Before twenty-one.")
                          (insert-block! (para-count) "Target twenty-one.")
                          (insert-block! (para-count) "After twenty-one.")))
   (list
    (wait-sync (sync-n 21 "b"))
    (step "p24" (== (status-of "p24") "pending"))
    (act "copy 21" (set! at21 (index-of "p24"))
         (check "p24: its difference copied" (copy-difference! "p24"))
         (check "p24: pasted into the block before" (paste-at-end-of! (- at21 1)))
         (check "p24: pasted into the block after" (paste-at-end-of! (+ at21 1))))
    (timed-wait 600)
    (act "check 21" (check "p24: pending in its block, with the copies around"
                           (and (holds-markup? "p24") (== (index-of "p24") at21)
                                (== (version-para-count) 3))))
    (act "delete 21" (person-step! (lambda () (tree-remove (body) at21 1))))
    (timed-wait 800)
    (act "check 21b"
         (check "p24: the copies stay" (== (version-para-count) 2))
         (check "p24: not pending in a block next to its block" (!= (status-of "p24") "pending"))
         (check "p24: resolved (other version markup)" (== (status-of "p24") "resolved"))
         (check "p24: told the index of its block" (== (index-of "p24") at21))
         (with-buffer (the-name) (archive-state))
         (check "p24: Tools > Agents does not resolve a copy"
                (and (not (shared-proposal-resolve! (the-name) (prop-id "p24") 'new))
                     (== (version-para-count) 2))))
    (act "undo 21" (step-undo!))
    (timed-wait 800)
    (act "check 21c" (check "p24: pending again in its block after the undo"
                            (and (holds-markup? "p24") (== (index-of "p24") at21))))
    (act "keep 21" (check "p24: Keep New" (keep-step! "p24" 1)))
    (step "settled 21" (== (status-of "p24") "accepted"))
    (act "check 21d" (check "p24: the copies are still there" (== (version-para-count) 2)))
    (act "clean 21" (keep-all! 1))
    (step "settled 21b" (not (version-in-doc?)))
    (timed-wait 600)
    (act "sig 21" (check "p24: still accepted" (== (status-of "p24") "accepted"))
         (sync-set! (sync-n 21 "a"))))
   (person! 22 (lambda () (insert-block! (para-count) "Bold twenty-two one two.")))
   (list
    (wait-sync (sync-n 22 "b"))
    (step "p25" (== (status-of "p25") "pending"))
    (act "bold 22" (set! at22 (index-of "p25"))
         (check "p25: the block made bold" (bold-block! at22)))
    (timed-wait 600)
    (act "check 22" (check "p25: the block is bold" (tm-is? (para at22) 'with))
         (check "p25: its block lost, resolved (limit)" (== (status-of "p25") "resolved"))
         (check "p25: told the index of its block" (== (index-of "p25") at22)))
    (act "undo 22" (step-undo!))
    (timed-wait 800)
    (act "check 22b" (check "p25: pending after the undo" (and (holds-markup? "p25") (== (index-of "p25") at22)))
         (with-buffer (the-name) (archive-state))
         (check "p25: Tools > Agents accepts it" (shared-proposal-resolve! (the-name) (prop-id "p25") 'new)))
    (step "settled 22" (not (version-in-doc?)))
    (act "sig 22" (check "p25: accepted" (== (status-of "p25") "accepted"))
         (sync-set! (sync-n 22 "a"))))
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
   (round 2 (lambda () (insert-text! 2 7 "new ")) "p2" "accepted")
   (list (wait-sync (sync-n 3 "p")) (step "3 there" (find-para "one two three.")))
   (round 3 (lambda () (tree-assign (para (find-para "one two three.")) "ONE two THREE.")) "p3" "accepted")
   (list (wait-sync (sync-n 4 "p")) (step "4 there" (find-para "Fourth para.")))
   (round 4 (lambda () (tree-assign (para (find-para "Fourth para.")) "Fourth new para.")) "p4" "resolved")
   (list (wait-sync (sync-n 5 "p")) (step "5 there" (find-para "Fifth para.")))
   (round 5 (lambda () (tree-assign (para (find-para "Fifth para.")) "Fifth new para.")) "p5" "resolved")
   (list (wait-sync (sync-n 6 "p")) (step "6 there" (find-para "Sixth para.")))
   (propose-and-wait* 6 (lambda () (tree-assign (para (find-para "Sixth para.")) "Sixth new para."))
                      (lambda () (insert-block! (para-count) "Inserted.")))
   (agent-hears 6 "p6" "resolved")
   (list (step "p7 heard" (== (status-of "p7") "accepted"))
         (act "p7 heard" (check "the agent hears: p7 accepted" #t)))
   (list (wait-sync (sync-n 7 "p")) (step "7 there" (find-para "Seventh para.")))
   (propose-and-wait* 7 (lambda () (tree-assign (para (find-para "Seventh para.")) "Seventh new para."))
                      (lambda () (insert-block! (para-count) "Inserted again.")))
   (agent-hears 7 "p8" "rejected")
   (round 8 (lambda () (insert-block! (para-count) "Inserted twice.")) "p10" "resolved")
   (round 9 (lambda () (insert-block! (para-count) "Inserted thrice.")) "p11" "resolved")
   (list (wait-sync (sync-n 10 "p")) (step "10 there" (find-para "Tenth para.")))
   (round 10 (lambda () (tree-assign (para (find-para "Tenth para.")) "Tenth new para.")) "p12" "resolved")
   (list (wait-sync (sync-n 11 "p")) (step "11 there" (find-para "Eleventh para.")))
   (round 11 (lambda () (tree-assign (para (find-para "Eleventh para.")) "Eleventh new para.")) "p13" "accepted")
   (list (wait-sync (sync-n 12 "p")) (step "12 there" (find-para "Twelfth paragraph.")))
   (round 12 (lambda () (tree-assign (para (find-para "Twelfth paragraph."))
                                     (stree->tree '(concat (with "font-shape" "italic" "First") " paragraph. More words.")))) "p14" "resolved")
   (list (wait-sync (sync-n 13 "p")) (step "13 there" (find-para "alpha beta gamma.")))
   (round 13 (lambda () (tree-assign (para (find-para "alpha beta gamma.")) "ALPHA beta GAMMA.")) "p15" "resolved")
   (list (wait-sync (sync-n 14 "p")) (step "14 there" (find-para "red green blue.")))
   (round 14 (lambda () (tree-assign (para (find-para "red green blue.")) "RED green BLUE.")) "p16" "resolved")
   (list (wait-sync (sync-n 15 "p")) (step "15 there" (find-para "Fifteenth para.")))
   (round 15 (lambda () (tree-assign (para (find-para "Fifteenth para.")) "Fifteenth new para.")) "p17" "resolved")
   (list (wait-sync (sync-n 16 "p")) (step "16 there" (find-para "six seven eight.")))
   (round 16 (lambda () (tree-assign (para (find-para "six seven eight.")) "SIX seven EIGHT.")) "p18" "accepted")
   (list (wait-sync (sync-n 17 "p")) (step "17 there" (find-para "delta epsilon zeta.")))
   (round 17 (lambda () (tree-assign (para (find-para "delta epsilon zeta.")) "DELTA epsilon ZETA.")) "p19" "accepted")
   (list (wait-sync (sync-n 18 "p")) (step "18 there" (find-para "cyan magenta yellow.")))
   (round 18 (lambda () (tree-assign (para (find-para "cyan magenta yellow.")) "CYAN magenta YELLOW.")) "p20" "accepted")
   (list (wait-sync (sync-n 19 "p")) (step "19 there" (find-para "nine ten eleven.")))
   (propose-and-wait* 19 (lambda () (tree-assign (para (find-para "nine ten eleven.")) "NINE ten ELEVEN."))
                      (lambda () (insert-block! (para-count) "Inserted at last.")))
   (agent-hears 19 "p21" "resolved")
   (list (wait-sync (sync-n 20 "p")) (step "20 there" (find-stree NEST-OLD)))
   (round 20 (lambda () (tree-assign (para (find-stree NEST-OLD)) (stree->tree NEST-NEW))) "p23" "resolved")
   (list (wait-sync (sync-n 21 "p")) (step "21 there" (find-para "Target twenty-one.")))
   (round 21 (lambda () (tree-assign (para (find-para "Target twenty-one.")) "Target new twenty-one.")) "p24" "accepted")
   (list (wait-sync (sync-n 22 "p")) (step "22 there" (find-para "Bold twenty-two one two.")))
   (round 22 (lambda () (tree-assign (para (find-para "Bold twenty-two one two.")) "Bold twenty-two ONE two.")) "p25" "accepted")
   (list
    (act "out" (publish-body!) (sync-set! "b-done"))
    (wait-sync "a-done"))))

(run-steps (if (== ROLE "A") (A-steps) (B-steps)))
