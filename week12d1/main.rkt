#lang racket

(require "parser.rkt")
(require "util.rkt")
(require "interpreter.rkt")
(require "heap.rkt")

; ==========================================
; HELPER FUNCTIONS
; ==========================================

; Display section headings.

(define (section title)
  (newline)
  (displayln "========================================")
  (displayln title)
  (displayln "========================================"))

; Execute a program without displaying
; the interpreter's final return value.

(define (run program)
  (void (process (parse program))))

; Display errors without stopping
; the rest of the test program.

(define (show_error test)

  (with-handlers
      ([exn:fail?
        (lambda (e)
          (displayln (exn-message e)))])

    (void (test))))

; ==========================================
; SECTION 1: VARIABLES AND LITERALS
; ==========================================

(section "SECTION 1: VARIABLES AND LITERALS")

(run '(
  main

  (fire a)        ; Expected: 1
  (fire "hello")  ; Expected: hello
  (fire True)     ; Expected: True
))

; ==========================================
; SECTION 2: MATH AND REUSING RESULTS
; ==========================================

(section "SECTION 2: MATH AND REUSING RESULTS")

(run '(
  main

  (fire (a + b))        ; Expected: 3
  (fire ((a + b) * 2))  ; Expected: 6

  (n = ((a + b) * 2))

  (fire (n - 1))        ; Expected: 5
))

; ==========================================
; SECTION 3: COMPARISON AND LOGIC
; ==========================================

(section "SECTION 3: COMPARISON AND LOGIC")

(run '(
  main

  (fire (a < b))   ; Expected: True

  (g = (a < b))

  (fire (g && e))  ; Expected: True
  (fire (! e))     ; Expected: False
))

; ==========================================
; SECTION 4: STRINGS AND EQUALITY
; ==========================================

(section "SECTION 4: STRINGS AND EQUALITY")

(run '(
  main

  (s = "abc")

  (fire s)            ; Expected: abc
  (fire (s == "abc"))  ; Expected: True
  (fire (a === c))     ; Expected: False
))

; ==========================================
; SECTION 5: BOOLEAN CONDITIONS
; ==========================================

(section "SECTION 5: BOOLEAN CONDITIONS")

(run '(
  main

  (ask f
    ((fire "wrong"))
    ((fire "right"))
  )                    ; Expected: right

  (running = True)
  (k = 0)

  (while running (

    (k = (k + 1))

    (ask (k == 3)
      ((running = False))
      ()
    )
  ))

  (fire k)             ; Expected: 3

  (more = False)
  (m = 0)

  (do-while
    ((m = (m + 1)))
    more
  )

  (fire m)             ; Expected: 1
))

; ==========================================
; SECTION 6: FUNCTIONS
; ==========================================

(section "SECTION 6: FUNCTIONS")

(run '(
  main

  (func add (x y) (
    (z = (x + y))
    (return z)
  ))

  (fire (call add (3 4)))   ; Expected: 7

  (func is_big (x) (

    (ask (x > 10)
      ((return True))
      ((return False))
    )
  ))

  (fire (call is_big (20))) ; Expected: True

  (func nothing () (
    (z = 1)
  ))

  (fire (call nothing ()))  ; Expected: void
))

; ==========================================
; SECTION 7: GREATEST COMMON DIVISOR
; ==========================================

(section "SECTION 7: GREATEST COMMON DIVISOR")

; Loop version

(displayln "GCD Loop Version:")

(run '(
  main

  (func gcd_loop (x y) (

    (while (y > 0) (

      (temp = y)
      (y = (x % y))
      (x = temp)

    ))

    (return x)
  ))

  (fire (call gcd_loop (48 18)))   ; Expected: 6
  (fire (call gcd_loop (17 5)))    ; Expected: 1
  (fire (call gcd_loop (100 75)))  ; Expected: 25
))

; Recursive version

(newline)
(displayln "GCD Recursive Version:")

(run '(
  main

  (func gcd_rec (x y) (

    (ask (y == 0)

      (
        (return x)
      )

      (
        (return
          (call gcd_rec (y (x % y))))
      )
    )
  ))

  (fire (call gcd_rec (48 18)))   ; Expected: 6
  (fire (call gcd_rec (17 5)))    ; Expected: 1
  (fire (call gcd_rec (100 75)))  ; Expected: 25
))

; ==========================================
; SECTION 8: ENVIRONMENT
; ==========================================

(section "SECTION 8: ENVIRONMENT")

(displayln "Complete Environment:")

(displayln environment)

(newline)

(displayln "Individual Environment Values:")

(for-each
 (lambda (current-scope)
   (for-each
    (lambda (variable)
      (displayln variable))
    current-scope))
 environment)

; Check that all stored values are tagged.

(newline)

(displayln
 (if
  (andmap
   (lambda (current-scope)
     (andmap
      (lambda (variable)
        (tagged_value? (cadr variable)))
      current-scope))
   environment)

  "All environment values are tagged."

  "ERROR: Untagged environment value found."))

; ==========================================
; SECTION 9: CREATE ITEM
; ==========================================

(section "SECTION 9: CREATE ITEM")

(define p (create-item '(num 3)))
(define q (create-item '(str "abc")))
(define r (create-item '(bool #t)))

(displayln p)  ; Expected: #1
(displayln q)  ; Expected: #2
(displayln r)  ; Expected: #3

; ==========================================
; SECTION 10: READ ITEM
; ==========================================

(section "SECTION 10: READ ITEM")

(displayln (read-item p))  ; Expected: (num 3)
(displayln (read-item q))  ; Expected: (str abc)
(displayln (read-item r))  ; Expected: (bool #t)

; ==========================================
; SECTION 11: UPDATE ITEM
; ==========================================

(section "SECTION 11: UPDATE ITEM")

(update-item p '(num 10))
(update-item q '(str "xyz"))

(displayln (read-item p))  ; Expected: (num 10)
(displayln (read-item q))  ; Expected: (str xyz)
(displayln (read-item r))  ; Expected: (bool #t)

; ==========================================
; SECTION 12: DELETE ITEM
; ==========================================

(section "SECTION 12: DELETE ITEM")

(delete-item q)

(displayln heap)

; Expected:
; ((#3 (bool #t)) (#2 #empty) (#1 (num 10)))

; Create another item to demonstrate
; that deleted IDs are not reused.

(define new_id (create-item '(num 7)))

(displayln new_id)  ; Expected: #4

(displayln heap)

; Expected:
; ((#4 (num 7)) (#3 (bool #t))
;  (#2 #empty) (#1 (num 10)))

; ==========================================
; SECTION 13: ERROR HANDLING
; ==========================================

(section "SECTION 13: ERROR HANDLING")

; Attempt to read a deleted item.

(show_error
 (lambda ()
   (read-item q)))

; Expected: Heap error: #2 has been deleted

; Attempt to update a nonexistent item.

(show_error
 (lambda ()
   (update-item '|#99| '(num 1))))

; Expected: Heap error: #99 does not exist

; Attempt to delete an already deleted item.

(show_error
 (lambda ()
   (delete-item q)))

; Expected: Heap error: #2 has been deleted

; ==========================================
; END OF TEST PROGRAM
; ==========================================

(section "END OF ALL 13 SECTIONS")
