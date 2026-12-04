#lang racket

(require "util.rkt")

(define (parse-statements statements)
  (cons 'list-exp (map parse statements)))

(define (parse-method exp)
  (list
   (cadr exp)
   (list 'new-func-exp
         (caddr exp)
         (parse-statements (cadddr exp)))))

(define (parse exp)
  (cond

    ; Boolean literals
    [(or (eq? exp 'True) (eq? exp #t))
     (list 'boolean-exp 'True)]

    [(or (eq? exp 'False) (eq? exp #f))
     (list 'boolean-exp 'False)]

    ; Empty object reference
    [(eq? exp 'None)
     (list 'literal-exp (list 'obj '|#none|))]

    ; Variables
    [(symbol? exp)
     (list 'var-exp exp)]

    ; Numbers
    [(number? exp)
     (list 'num-exp (list 'num exp))]

    ; Strings
    [(string? exp)
     (list 'string-exp (list 'str exp))]

    [(or (not (list? exp)) (null? exp))
     (error "PARSER ERROR: invalid expression.")]

    ; Main program
    [(eq? (car exp) 'main)
     (parse-statements (cdr exp))]

    ; Assignment
    [(and (= (length exp) 3)
          (eq? (cadr exp) '=))
     (list 'assign-exp
           (list
            (parse (car exp))
            (parse (caddr exp))))]

    ; Object property
    [(and (= (length exp) 3)
          (eq? (cadr exp) '->))
     (list 'property-exp
           (parse (car exp))
           (caddr exp))]

    ; Object method
    [(and (= (length exp) 3)
          (eq? (cadr exp) '-->))
     (list 'method-exp
           (parse (car exp))
           (caddr exp))]

    ; Class definition
    [(eq? (car exp) 'cls)
     (list
      'assign-exp
      (list
       (list 'var-exp (cadr exp))
       (list
        'new-class-exp
        (caddr exp)
        (map parse-method (cadddr exp)))))]

    ; Object constructor
    [(eq? (car exp) 'new)
     (list
      'constructor-exp
      (parse (cadr exp))
      (if (= (length exp) 3)
          (map parse (caddr exp))
          '()))]

    ; Function definition
    [(eq? (car exp) 'func)
     (list
      'assign-exp
      (list
       (list 'var-exp (cadr exp))
       (list
        'new-func-exp
        (caddr exp)
        (parse-statements (cadddr exp)))))]

    ; Function or method call
    [(eq? (car exp) 'call)
     (list 'call-exp
           (parse (cadr exp))
           (map parse (caddr exp)))]

    ; Return statement
    [(eq? (car exp) 'return)
     (list 'return-exp
           (parse (cadr exp)))]

    ; Anonymous function
    [(eq? (car exp) 'function)
     (list
      'func-exp
      (cadr exp)
      (parse-statements (caddr exp))
      (map parse (cadddr exp)))]

    ; Conditional statement
    [(eq? (car exp) 'ask)
     (list 'ask-exp
           (parse (cadr exp))
           (parse-statements (caddr exp))
           (parse-statements (cadddr exp)))]

    ; While loop
    [(eq? (car exp) 'while)
     (list 'while-exp
           (parse (cadr exp))
           (parse-statements (caddr exp)))]

    ; Do-while loop
    [(eq? (car exp) 'do-while)
     (list 'do-while-exp
           (parse-statements (cadr exp))
           (parse (caddr exp)))]

    ; For loop
    [(eq? (car exp) 'for)
     (list 'for-exp
           (parse-statements (cadr exp))
           (parse (caddr exp))
           (parse-statements (cadddr exp))
           (parse-statements (list-ref exp 4)))]

    ; Print statement
    [(eq? (car exp) 'fire)
     (list 'fire-exp
           (parse (cadr exp)))]

    ; Boolean NOT
    [(and (= (length exp) 2)
          (eq? (car exp) '!))
     (list 'boolean-exp
           '!
           (parse (cadr exp)))]

    ; Mathematical expressions
    [(and (= (length exp) 3)
          (is_valid_math_op (cadr exp)))
     (list 'math-exp
           (cadr exp)
           (parse (car exp))
           (parse (caddr exp)))]

    ; Boolean expressions
    [(and (= (length exp) 3)
          (is_valid_boolean_op (cadr exp)))
     (list 'boolean-exp
           (cadr exp)
           (parse (car exp))
           (parse (caddr exp)))]

    [else
     (error
      (format "PARSER ERROR: unsupported expression ~a"
              exp))]))

(provide (all-defined-out))
