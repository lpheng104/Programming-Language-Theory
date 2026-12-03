#lang racket

(require "util.rkt")

; ==========================================
; HEAP MEMORY
; ==========================================

(define heap '())

(define heap_counter 0)

; ==========================================
; GENERATE-ID
; ==========================================

; Increase the counter and return a unique ID.

(define (generate-id)

  (set! heap_counter (+ heap_counter 1))

  (string->symbol
   (string-append
    "#"
    (number->string heap_counter))))

; ==========================================
; CREATE-ITEM
; ==========================================

; Add a new item to the front of the heap.
; Return the ID of the new item.

(define (create-item value)

  (unless (tagged_value? value)
    (error "Heap error: value must be tagged"))

  (let ([id (generate-id)])

    (set! heap
          (cons
           (list id value)
           heap))

    id))

; ==========================================
; READ-ITEM
; ==========================================

; Return the value stored under an ID.
; Report an error if the ID does not exist
; or if the item has been deleted.

(define (read-item id)

  (define value
    (resolve heap id))

  (cond

    [(void? value)
     (error
      (format
       "Heap error: ~a does not exist"
       id))]

    [(eq? value '|#empty|)
     (error
      (format
       "Heap error: ~a has been deleted"
       id))]

    [else value]))

; ==========================================
; UPDATE-ITEM
; ==========================================

; Replace the value stored under an ID.

(define (update-item id value)

  ; Validate the ID first.
  (read-item id)

  (unless (tagged_value? value)
    (error "Heap error: value must be tagged"))

  ; Replace the old value.
  (set! heap
        (update_pair
         '()
         heap
         id
         value)))

; ==========================================
; DELETE-ITEM
; ==========================================

; Replace an item's value with #empty.
; Keep the ID in the heap permanently.

(define (delete-item id)

  ; Validate the ID first.
  (read-item id)

  ; Mark the item as deleted.
  (set! heap
        (update_pair
         '()
         heap
         id
         '|#empty|)))

(provide (all-defined-out))
