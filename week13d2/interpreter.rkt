#lang racket

(require "util.rkt")
(require "heap.rkt")

; ==========================================
; RETURN VALUES
; ==========================================

(define no_return
  (list 'none #f))

(define (has_returned)

  (define ret
    (resolve_env environment '|#return|))

  (and
   (not (void? ret))
   (not (equal? ret no_return))))

; ==========================================
; SCOPE MANAGEMENT
; ==========================================

(define (with-scope new_scope thunk)

  (dynamic-wind

   (lambda ()
     (push_scope_to_environment new_scope))

   thunk

   (lambda ()
     (pop_scope_from_environment))))

; ==========================================
; EXECUTE STATEMENT LIST
; ==========================================

(define (execute-list statements)

  (cond

    [(null? statements)
     (make_void)]

    [(has_returned)
     (make_void)]

    [else
     (process (car statements))

     (if (has_returned)
         (make_void)
         (execute-list (cdr statements)))]))

; ==========================================
; EXECUTE FUNCTION OR METHOD
; ==========================================

(define (execute-function parameters
                          arguments
                          body
                          [receiver #f])

  (unless
      (= (length parameters)
         (length arguments))
    (error
     "INTERPRETER ERROR: wrong number of arguments."))

  (define parameter-scope
    (map list parameters arguments))

  ; Every method receives its own this reference.

  (define function-scope
    (if receiver

        (cons
         (list 'this receiver)
         parameter-scope)

        parameter-scope))

  (with-scope

   (cons
    (list '|#return| no_return)
    function-scope)

   (lambda ()

     (process body)

     (let ([ret
            (resolve_env
             environment
             '|#return|)])

       (if (equal? ret no_return)
           (make_void)
           ret)))))

; ==========================================
; EXECUTE FUNCTION CALL
; ==========================================

(define (execute-call parsed-exp)

  (define callable
    (process (cadr parsed-exp)))

  (define arguments
    (map process (caddr parsed-exp)))

  (cond

    ; Normal function call
    [(eq? (car callable) 'func)

     (define definition
       (check_type 'func callable))

     (execute-function
      (car definition)
      arguments
      (cadr definition))]

    ; Object method call
    [(eq? (car callable) 'method)

     (define method-data
       (check_type 'method callable))

     (define receiver
       (car method-data))

     (define definition
       (check_type 'func (cadr method-data)))

     (execute-function
      (car definition)
      arguments
      (cadr definition)
      receiver)]

    [else
     (error
      "INTERPRETER ERROR: not a function or method.")]))

; ==========================================
; WHILE LOOP
; ==========================================

(define (execute-while condition body)

  (let loop ()

    (cond

      [(has_returned)
       (make_void)]

      [(check_type 'bool (process condition))

       (with-scope
        '()
        (lambda ()
          (process body)))

       (if (has_returned)
           (make_void)
           (loop))]

      [else
       (make_void)])))

; ==========================================
; DO-WHILE LOOP
; ==========================================

(define (execute-do-while body condition)

  (let loop ()

    (with-scope
     '()
     (lambda ()
       (process body)))

    (cond

      [(has_returned)
       (make_void)]

      [(check_type 'bool (process condition))
       (loop)]

      [else
       (make_void)])))

; ==========================================
; FOR LOOP
; ==========================================

(define (execute-for initialization
                     condition
                     increment
                     body)

  (with-scope
   '()

   (lambda ()

     (process initialization)

     (let loop ()

       (cond

         [(has_returned)
          (make_void)]

         [(check_type 'bool (process condition))

          (with-scope
           '()
           (lambda ()
             (process body)))

          (unless (has_returned)
            (process increment))

          (if (has_returned)
              (make_void)
              (loop))]

         [else
          (make_void)])))))

; ==========================================
; FIRE STATEMENT
; ==========================================

(define (print-value value)

  (unless (tagged_value? value)
    (error "INTERPRETER ERROR: untagged value."))

  (case (car value)

    [(bool)
     (displayln
      (if (check_type 'bool value)
          "True"
          "False"))]

    [(void)
     (displayln "void")]

    [(obj)
     (displayln
      (if (eq? (cadr value) '|#none|)
          "None"
          (cadr value)))]

    [else
     (displayln (cadr value))])

  (make_void))

; ==========================================
; MAIN INTERPRETER
; ==========================================

(define (process parsed-exp)

  (cond

    [(or (void? parsed-exp)
         (null? parsed-exp))
     (make_void)]

    ; Variable
    [(eq? (car parsed-exp) 'var-exp)

     (define result
       (resolve_env
        environment
        (cadr parsed-exp)))

     (if (void? result)

         (error
          (format
           "ERROR: undefined variable ~a"
           (cadr parsed-exp)))

         result)]

    ; Number
    [(eq? (car parsed-exp) 'num-exp)
     (cadr parsed-exp)]

    ; String
    [(eq? (car parsed-exp) 'string-exp)
     (cadr parsed-exp)]

    ; Other tagged literals
    [(eq? (car parsed-exp) 'literal-exp)
     (cadr parsed-exp)]

    ; Assignment
    [(eq? (car parsed-exp) 'assign-exp)

     (define target
       (car (cadr parsed-exp)))

     (define value
       (process (cadr (cadr parsed-exp))))

     (cond

       ; Variable assignment
       [(eq? (car target) 'var-exp)

        (wolf_env
         environment
         (cadr target)
         value)]

       ; Object property assignment
       [(eq? (car target) 'property-exp)

        (set-object-property
         (process (cadr target))
         (caddr target)
         value)]

       [else
        (error
         "INTERPRETER ERROR: invalid assignment.")])]

    ; Read object property
    [(eq? (car parsed-exp) 'property-exp)

     (get-object-property
      (process (cadr parsed-exp))
      (caddr parsed-exp))]

    ; Resolve object method
    [(eq? (car parsed-exp) 'method-exp)

     (define receiver
       (process (cadr parsed-exp)))

     (define method
       (get-object-method
        receiver
        (caddr parsed-exp)))

     (list
      'method
      (list receiver method))]

    ; Class definition
    [(eq? (car parsed-exp) 'new-class-exp)

     (define property-names
       (cadr parsed-exp))

     (define methods
       (map
        (lambda (method)
          (list
           (car method)
           (process (cadr method))))
        (caddr parsed-exp)))

     (list
      'cls
      (list property-names methods))]

    ; Object constructor
    [(eq? (car parsed-exp) 'constructor-exp)

     (create-object
      (process (cadr parsed-exp))
      (map process (caddr parsed-exp)))]

    ; Mathematical expressions
    [(eq? (car parsed-exp) 'math-exp)

     (do_math
      (cadr parsed-exp)
      (process (caddr parsed-exp))
      (process (cadddr parsed-exp)))]

    ; Boolean expressions
    [(eq? (car parsed-exp) 'boolean-exp)

     (define operator
       (cadr parsed-exp))

     (cond

       [(eq? operator 'True)
        (make_bool #t)]

       [(eq? operator 'False)
        (make_bool #f)]

       [(eq? operator '!)

        (make_bool
         (not
          (check_type
           'bool
           (process (caddr parsed-exp)))))]

       [else

        (calculate_boolean
         operator
         (process (caddr parsed-exp))
         (process (cadddr parsed-exp)))])]

    ; Function definition
    [(eq? (car parsed-exp) 'new-func-exp)

     (list
      'func
      (list
       (cadr parsed-exp)
       (caddr parsed-exp)))]

    ; Function or method call
    [(eq? (car parsed-exp) 'call-exp)

     (execute-call parsed-exp)]

    ; Anonymous function
    [(eq? (car parsed-exp) 'func-exp)

     (execute-function
      (cadr parsed-exp)
      (map process (cadddr parsed-exp))
      (caddr parsed-exp))]

    ; Return statement
    [(eq? (car parsed-exp) 'return-exp)

     (when
         (void?
          (resolve_env environment '|#return|))
       (error
        "INTERPRETER ERROR: return outside function."))

     (let ([value
            (process (cadr parsed-exp))])

       (wolf_env
        environment
        '|#return|
        value)

       value)]

    ; Conditional statement
    [(eq? (car parsed-exp) 'ask-exp)

     (if
      (check_type
       'bool
       (process (cadr parsed-exp)))

      (process (caddr parsed-exp))

      (process (cadddr parsed-exp)))]

    ; Statement list
    [(eq? (car parsed-exp) 'list-exp)

     (execute-list (cdr parsed-exp))]

    ; Bulk expressions
    [(eq? (car parsed-exp) 'bulk-exp)

     (let loop
         ([statements (cdr parsed-exp)]
          [result (make_void)])

       (if
        (or (null? statements)
            (has_returned))

        result

        (loop
         (cdr statements)
         (process (car statements)))))]

    ; While loop
    [(eq? (car parsed-exp) 'while-exp)

     (execute-while
      (cadr parsed-exp)
      (caddr parsed-exp))]

    ; Do-while loop
    [(eq? (car parsed-exp) 'do-while-exp)

     (execute-do-while
      (cadr parsed-exp)
      (caddr parsed-exp))]

    ; For loop
    [(eq? (car parsed-exp) 'for-exp)

     (execute-for
      (cadr parsed-exp)
      (caddr parsed-exp)
      (cadddr parsed-exp)
      (list-ref parsed-exp 4))]

    ; Fire statement
    [(eq? (car parsed-exp) 'fire-exp)

     (print-value
      (process (cadr parsed-exp)))]

    [else
     (error
      "INTERPRETER ERROR: unsupported expression.")]))

(provide (all-defined-out))
