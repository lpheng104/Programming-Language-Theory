#lang racket

(require "util.rkt")

; ==========================================
; HEAP MEMORY
; ==========================================

(define heap '())

(define heap_counter 0)

; ==========================================
; GENERATE ID
; ==========================================

(define (generate-id)
  (set! heap_counter (+ heap_counter 1))

  (string->symbol
   (string-append
    "#"
    (number->string heap_counter))))

; ==========================================
; CREATE HEAP ITEM
; ==========================================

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
; READ HEAP ITEM
; ==========================================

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
; UPDATE HEAP ITEM
; ==========================================

(define (update-item id value)

  (read-item id)

  (unless (tagged_value? value)
    (error "Heap error: value must be tagged"))

  (set! heap
        (update_pair
         '()
         heap
         id
         value)))

; ==========================================
; DELETE HEAP ITEM
; ==========================================

(define (delete-item id)

  (read-item id)

  (set! heap
        (update_pair
         '()
         heap
         id
         '|#empty|)))

; ==========================================
; ALTERNATIVE HEAP FUNCTION NAMES
; ==========================================

(define generate_new_id generate-id)

(define create_heap_item create-item)

(define read_heap_item read-item)

(define update_heap_item update-item)

(define delete_heap_item delete-item)

; ==========================================
; OBJECT REFERENCES
; ==========================================

(define (get-object-id object)

  (define id
    (check_type 'obj object))

  (when (eq? id '|#none|)
    (error "Object error: no object reference"))

  id)

; Retrieve the object's heap data.
;
; Object format:
; (instance (class-definition properties))

(define (get-object-data object)

  (check_type
   'instance
   (read-item (get-object-id object))))

; ==========================================
; CREATE OBJECT
; ==========================================

(define (create-object class-value values)

  (define class-data
    (check_type 'cls class-value))

  (define property-names
    (car class-data))

  (unless
      (= (length property-names)
         (length values))
    (error
     (format
      "Object error: expected ~a property values, received ~a"
      (length property-names)
      (length values))))

  (let* ([properties
          (map list property-names values)]

         [object-data
          (list
           'instance
           (list class-value properties))]

         [id
          (create-item object-data)])

    (make_obj id)))

; ==========================================
; READ OBJECT PROPERTY
; ==========================================

(define (get-object-property object property-name)

  (define object-data
    (get-object-data object))

  (define properties
    (cadr object-data))

  (define value
    (resolve properties property-name))

  (if (void? value)

      (error
       (format
        "Object error: property ~a does not exist"
        property-name))

      value))

; ==========================================
; UPDATE OBJECT PROPERTY
; ==========================================

(define (set-object-property object
                             property-name
                             value)

  (define id
    (get-object-id object))

  (define object-data
    (get-object-data object))

  (define class-value
    (car object-data))

  (define properties
    (cadr object-data))

  ; Validate the property before updating it.

  (when
      (void? (resolve properties property-name))
    (error
     (format
      "Object error: property ~a does not exist"
      property-name)))

  (let ([new-properties
         (update_pair
          '()
          properties
          property-name
          value)])

    (update-item
     id
     (list
      'instance
      (list class-value new-properties)))

    value))

; ==========================================
; FIND OBJECT METHOD
; ==========================================

(define (get-object-method object method-name)

  (define object-data
    (get-object-data object))

  (define class-value
    (car object-data))

  (define class-data
    (check_type 'cls class-value))

  (define methods
    (cadr class-data))

  (define method
    (resolve methods method-name))

  (if (void? method)

      (error
       (format
        "Object error: method ~a does not exist"
        method-name))

      method))

; ==========================================
; STARTER PROPERTY FUNCTION COMPATIBILITY
; ==========================================

(define (get_obj_property obj_name property_name)

  (get-object-property
   (resolve_env environment obj_name)

   (if (list? property_name)
       (cadr property_name)
       property_name)))

(define (set_obj_property obj_name
                          property_name
                          property_value)

  (set-object-property
   (resolve_env environment obj_name)

   (if (list? property_name)
       (cadr property_name)
       property_name)

   property_value))

(provide (all-defined-out))
