#lang racket

(require "util.rkt")

; ==========================================
; RETURN SLOT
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
; EXECUTE STATEMENTS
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
; EXECUTE FUNCTION
; ==========================================

(define (execute-function parameters
                          arguments
                          body)

  (unless
      (= (length parameters)
         (length arguments))
    (error
     "INTERPRETER ERROR: wrong number of arguments."))

  (define new_scope
    (map list parameters arguments))

  (with-scope

   (cons
    (list '|#return| no_return)
    new_scope)

   (lambda ()

     (process body)

     (let ((ret
            (resolve_env
             environment
             '|#return|)))

       (if (equal? ret no_return)
           (make_void)
           ret)))))

; ==========================================
; NAMED FUNCTION CALL
; ==========================================

(define (execute-call parsed-exp)

  (define function_name
    (cadr (cadr parsed-exp)))

  (define function_value
    (resolve_env
     environment
     function_name))

  (unless
      (and (tagged_value? function_value)
           (eq? (car function_value) 'func))
    (error
     "INTERPRETER ERROR: not a function."))

  (define definition
    (check_type 'func function_value))

  (define parameters
    (car definition))

  (define body
    (cadr definition))

  (define arguments
    (map process (caddr parsed-exp)))

  (execute-function
   parameters
   arguments
   body))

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

    [else
     (displayln (cadr value))])

  (make_void))

; ==========================================
; MAIN INTERPRETER
; ==========================================

(define (process parsed-exp)

  (cond

    ; Empty expressions
    [(or (void? parsed-exp)
         (null? parsed-exp))
     (make_void)]

    ; Variables
    [(eq? (car parsed-exp) 'var-exp)

     (define result
       (resolve_env
        environment
        (cadr parsed-exp)))

     (if (void? result)
         (make_void)
         result)]

    ; Numbers
    [(eq? (car parsed-exp) 'num-exp)
     (cadr parsed-exp)]

    ; Strings
    [(eq? (car parsed-exp) 'string-exp)
     (cadr parsed-exp)]

    ; Assignment
    [(eq? (car parsed-exp) 'assign-exp)

     (define variable_name
       (cadr (car (cadr parsed-exp))))

     (define variable_value
       (process (cadr (cadr parsed-exp))))

     (wolf_env
      environment
      variable_name
      variable_value)

     variable_value]

    ; Mathematical expressions
    [(eq? (car parsed-exp) 'math-exp)

     (define left_operand
       (process (caddr parsed-exp)))

     (define right_operand
       (process (cadddr parsed-exp)))

     (do_math
      (cadr parsed-exp)
      left_operand
      right_operand)]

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
       (map cadr (cadr parsed-exp))
       (caddr parsed-exp)))]

    ; Named function call
    [(eq? (car parsed-exp) 'call-exp)
     (execute-call parsed-exp)]

    ; Anonymous function
    [(eq? (car parsed-exp) 'func-exp)

     (define pairs
       (cadr parsed-exp))

     (define parameters
       (map
        (lambda (pair)
          (cadr (car pair)))
        pairs))

     (define arguments
       (map
        (lambda (pair)
          (process (cadr pair)))
        pairs))

     (execute-function
      parameters
      arguments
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

    ; Ask statement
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

     (let loop ((statements (cdr parsed-exp))
                (result (make_void)))

       (if (or (null? statements)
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
