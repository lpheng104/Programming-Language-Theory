#lang racket

(require "parser.rkt")
(require "util.rkt")
(require "interpreter.rkt")
(require "heap.rkt")

; ==========================================
; HELPER FUNCTIONS
; ==========================================

(define (section title)
  (newline)
  (displayln "========================================")
  (displayln title)
  (displayln "========================================"))

(define (run program)
  (void (process (parse program))))

(define (show_error test)
  (with-handlers
      ([exn:fail?
        (lambda (e)
          (displayln (exn-message e)))])
    (void (test))))

; ==========================================
; CLASS SUPPORT TESTS
; ==========================================

(section "CLASS SUPPORT TESTS")

(run '(
  main

  ; Define a class.

  (cls rectangle
    (width height)
    (
      (func size () (
        (return
          ((this -> width) * (this -> height)))
      ))

      (func setWidth (newWidth) (
        ((this -> width) = newWidth)
      ))

      (func doubleSize () (
        (return
          ((call (this --> size) ()) * 2))
      ))
    )
  )

  ; Create an object with starting values.

  (rect = (new rectangle (4 3)))

  (fire "Starting width:")
  (fire (rect -> width))
  ; Expected: 4

  (fire "Starting area:")
  (fire (call (rect --> size) ()))
  ; Expected: 12

  ; Change a property from outside.

  ((rect -> width) = 5)

  (fire "Area after outside property change:")
  (fire (call (rect --> size) ()))
  ; Expected: 15

  ; Change a property through this.

  (call (rect --> setWidth) (6))

  (fire "Area after method property change:")
  (fire (call (rect --> size) ()))
  ; Expected: 18

  ; Call another method through this.

  (fire "Double area:")
  (fire (call (rect --> doubleSize) ()))
  ; Expected: 36

  ; Shared object test.

  (rectAlias = rect)

  ((rectAlias -> height) = 4)

  (fire "Area through original shared object:")
  (fire (call (rect --> size) ()))
  ; Expected: 24

  ; Ordinary function test.

  (func size (width height) (
    (return (width * height))
  ))

  (fire "Ordinary function:")
  (fire (call size (4 3)))
  ; Expected: 12
))

; ==========================================
; DEFINE CACHE AND MATH CLASSES
; ==========================================

(run '(
  main

  ; A cache node stores:
  ; index    = Fibonacci index
  ; value    = Fibonacci result
  ; previous = reference to previous node

  (cls CacheNode
    (index value previous)
    ()
  )

  ; Math properties:
  ;
  ; cache      = newest cache node
  ; highest    = highest cached index
  ; slowWork   = number of recursive calls
  ; cachedWork = number of new cache entries

  (cls Math
    (cache highest slowWork cachedWork)
    (

      ; ====================================
      ; RESET SLOW WORK COUNTER
      ; ====================================

      (func resetSlow () (

        ((this -> slowWork) = 0)

      ))

      ; ====================================
      ; SLOW RECURSIVE FIBONACCI
      ; ====================================

      (func fibSlow (n) (

        ; Count every method invocation.

        ((this -> slowWork) =
          ((this -> slowWork) + 1))

        (ask (n <= 1)

          (
            (return n)
          )

          (
            (return
              (
                (call (this --> fibSlow)
                      ((n - 1)))

                +

                (call (this --> fibSlow)
                      ((n - 2)))
              )
            )
          )
        )
      ))

      ; ====================================
      ; ADD A NEW CACHE ENTRY
      ; ====================================

      (func addCache (indexValue fibValue) (

        ; Create a new node linked to the
        ; previous newest node.

        (newNode =
          (new CacheNode
            (indexValue
             fibValue
             (this -> cache))))

        ; Update the Math object's cache.

        ((this -> cache) = newNode)

        ((this -> highest) = indexValue)

        ; Count only newly created entries.

        ((this -> cachedWork) =
          ((this -> cachedWork) + 1))

        (return fibValue)

      ))

      ; ====================================
      ; FIND A CACHED VALUE
      ; ====================================

      (func findCache (wantedIndex) (

        (currentNode = (this -> cache))

        ; Follow previous references until
        ; the requested index is found.

        (while (!(currentNode === None)) (

          (ask
            ((currentNode -> index) == wantedIndex)

            (
              (return (currentNode -> value))
            )

            (
              (currentNode =
                (currentNode -> previous))
            )
          )
        ))

        ; This should not happen for a valid
        ; index already stored in the cache.

        (return None)

      ))

      ; ====================================
      ; CACHED FIBONACCI
      ; ====================================

      (func fibCached (n) (

        ; If the value already exists,
        ; return it without adding work.

        (ask (n <= (this -> highest))

          (
            (return
              (call (this --> findCache) (n)))
          )

          ()
        )

        ; Initialize Fibonacci 0 if necessary.

        (ask ((this -> highest) < 0)

          (
            (call (this --> addCache) (0 0))
          )

          ()
        )

        ; Initialize Fibonacci 1 if needed.

        (ask
          (((this -> highest) == 0) && (n >= 1))

          (
            (call (this --> addCache) (1 1))
          )

          ()
        )

        ; Extend the existing cache.
        ; Do not start over.

        (while ((this -> highest) < n) (

          (lastNode = (this -> cache))

          (previousNode =
            (lastNode -> previous))

          (nextValue =
            ((lastNode -> value) +
             (previousNode -> value)))

          (nextIndex =
            ((this -> highest) + 1))

          (call (this --> addCache)
                (nextIndex nextValue))

        ))

        ; Return the requested cached value.

        (return
          (call (this --> findCache) (n)))

      ))
    )
  )

  ; Start with an empty cache.
  ; Highest index is -1.
  ; Both work counters start at zero.

  (math = (new Math (None -1 0 0)))

))

; ==========================================
; RESULT 1: SLOW FIBONACCI
; ==========================================

(section "RESULT 1: SLOW FIBONACCI")

(run '(
  main

  (call (math --> resetSlow) ())

  (fire "Slow fib(10):")
  (fire (call (math --> fibSlow) (10)))
  ; Expected: 55

  (fire "Recursive calls:")
  (fire (math -> slowWork))
  ; Expected: 177

  (call (math --> resetSlow) ())

  (fire "Slow fib(15):")
  (fire (call (math --> fibSlow) (15)))
  ; Expected: 610

  (fire "Recursive calls:")
  (fire (math -> slowWork))
  ; Expected: 1973

  (call (math --> resetSlow) ())

  (fire "Slow fib(20):")
  (fire (call (math --> fibSlow) (20)))
  ; Expected: 6765

  (fire "Recursive calls:")
  (fire (math -> slowWork))
  ; Expected: 21891

))

; ==========================================
; RESULT 2: FIRST CACHED CALCULATION
; ==========================================

(section "RESULT 2: FIRST CACHED CALCULATION")

(run '(
  main

  (beforeWork = (math -> cachedWork))

  (fire "Cached fib(10):")
  (fire (call (math --> fibCached) (10)))
  ; Expected: 55

  (fire "New cache entries:")
  (fire ((math -> cachedWork) - beforeWork))
  ; Expected: 11

  (fire "Total cache work:")
  (fire (math -> cachedWork))
  ; Expected: 11

))

; ==========================================
; RESULT 3: READING FROM THE CACHE
; ==========================================

(section "RESULT 3: READING FROM THE CACHE")

(run '(
  main

  (beforeWork = (math -> cachedWork))

  (fire "Cached fib(10) again:")
  (fire (call (math --> fibCached) (10)))
  ; Expected: 55

  (fire "New cache entries:")
  (fire ((math -> cachedWork) - beforeWork))
  ; Expected: 0

  (beforeWork = (math -> cachedWork))

  (fire "Cached fib(5):")
  (fire (call (math --> fibCached) (5)))
  ; Expected: 5

  (fire "New cache entries:")
  (fire ((math -> cachedWork) - beforeWork))
  ; Expected: 0

  (fire "Total cache work:")
  (fire (math -> cachedWork))
  ; Expected: 11

))

; ==========================================
; RESULT 4: EXTENDING THE CACHE
; ==========================================

(section "RESULT 4: EXTENDING THE CACHE")

(run '(
  main

  (beforeWork = (math -> cachedWork))

  (fire "Cached fib(30):")
  (fire (call (math --> fibCached) (30)))
  ; Expected: 832040

  (fire "New cache entries:")
  (fire ((math -> cachedWork) - beforeWork))
  ; Expected: 20

  (fire "Total cache work:")
  (fire (math -> cachedWork))
  ; Expected: 31

  (beforeWork = (math -> cachedWork))

  (fire "Cached fib(50):")
  (fire (call (math --> fibCached) (50)))
  ; Expected: 12586269025

  (fire "New cache entries:")
  (fire ((math -> cachedWork) - beforeWork))
  ; Expected: 20

  (fire "Total cache work:")
  (fire (math -> cachedWork))
  ; Expected: 51

))

; ==========================================
; RESULT 5: SHARED MATH OBJECT
; ==========================================

(section "RESULT 5: SHARED MATH OBJECT")

(run '(
  main

  ; Both variables hold the same object ID.

  (mathAlias = math)

  (fire "Original object ID:")
  (fire math)

  (fire "Shared object ID:")
  (fire mathAlias)

  (fire "Same object:")
  (fire (math === mathAlias))
  ; Expected: True

  (beforeWork = (mathAlias -> cachedWork))

  (fire "Shared object fib(50):")
  (fire (call (mathAlias --> fibCached) (50)))
  ; Expected: 12586269025

  (fire "New cache entries:")
  (fire ((mathAlias -> cachedWork) - beforeWork))
  ; Expected: 0

  (beforeWork = (mathAlias -> cachedWork))

  (fire "Shared object fib(55):")
  (fire (call (mathAlias --> fibCached) (55)))
  ; Expected: 139583862445

  (fire "New cache entries:")
  (fire ((mathAlias -> cachedWork) - beforeWork))
  ; Expected: 5

  ; The original object sees the new cache.

  (fire "Original object's highest index:")
  (fire (math -> highest))
  ; Expected: 55

  (fire "Original object's total cache work:")
  (fire (math -> cachedWork))
  ; Expected: 56

  (beforeWork = (math -> cachedWork))

  (fire "Original object fib(55):")
  (fire (call (math --> fibCached) (55)))
  ; Expected: 139583862445

  (fire "New cache entries:")
  (fire ((math -> cachedWork) - beforeWork))
  ; Expected: 0

))

; ==========================================
; RESULT 6: ERROR HANDLING
; ==========================================

(section "RESULT 6: ERROR HANDLING")

(displayln "Test 1: Read nonexistent property")

(show_error
 (lambda ()
   (run '(
     main
     (fire (math -> missingProperty))
   ))))

; Expected:
; Object error: property missingProperty does not exist

(newline)

(displayln "Test 2: Change nonexistent property")

(show_error
 (lambda ()
   (run '(
     main
     ((math -> missingProperty) = 100)
   ))))

; Expected:
; Object error: property missingProperty does not exist

(newline)

(displayln "Test 3: Call nonexistent method")

(show_error
 (lambda ()
   (run '(
     main
     (call (math --> missingMethod) ())
   ))))

; Expected:
; Object error: method missingMethod does not exist

(newline)

(displayln "Test 4: Wrong constructor arguments")

(show_error
 (lambda ()
   (run '(
     main
     (badMath = (new Math (0 0)))
   ))))

; Expected:
; Object error: expected 4 property values, received 2

; ==========================================
; FINAL ENVIRONMENT CHECK
; ==========================================

(section "FINAL ENVIRONMENT CHECK")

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

(displayln "Total heap items:")
(displayln (length heap))

(section "END OF ALL TESTS")
