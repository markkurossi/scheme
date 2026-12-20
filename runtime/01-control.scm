;;;
;;; Copyright (c) 2022-2026 Markku Rossi
;;;
;;; All rights reserved.
;;;

;; Syntax: (let <bindings> <body>) where <bindings> must have the form
;; ((<variable1> <init1>) ...), where each ⟨init⟩ is an expression,
;; and <body> is consists of zero or more definitions followed by one
;; or more expressions.3. Any variable must not appear than more once
;; in the <variable>s.
;;
;; Semantics: The <init>s are evaluated in the current environment (in
;; some unspecified order), the <variable>s are bound to fresh
;; locations holding the results, the <body> is evaluated in the
;; extended environment, and the values of the last expression of
;; ⟨body⟩ are returned. Each binding of a <variable> has <body> as its
;; region.
(define-syntax let
  (syntax-rules ()
    ((let ((var init) ...)
       body ...)
     (scheme::let ((var init) ...)
       body ...))
    ((let name ((var init) ...)
       body ...)
     (letrec ((name (lambda (var ...)
                      body ...)))
       (name init ...)))
    ))

;; Rest-args must be a list. Proc should accept n arguments, where n
;; is number of args plus the length of rest-args.  The apply
;; procedure calls proc with the elements of the list (append (list
;; arg1 ...) rest-args) as the actual arguments.
;;
;; If a call to apply occurs in a tail context, the call to proc
;; is also in a tail context.
(define-constant (apply proc arg . rest-args)
  (if (null? rest-args)
      (scheme::apply proc arg)
      (scheme::apply proc (append (list arg) rest-args))))

;; Returns a list containing the first element of each list in lists.
(define (scheme::list-heads lists)
  (letrec ((heads
            (lambda (head tail lists)
              (if (null? lists)
                  head
                  (let ((p (cons (caar lists) '())))
                    (if (null? tail)
                        (set! head p)
                        (set-cdr! tail p))
                    (set! tail p)
                    (heads head tail (cdr lists)))))))
    (heads '() '() lists)))

;; Returns a list containing the tail of each list in lists.
(define (scheme::list-tails lists)
  (letrec ((tails
            (lambda (head tail lists)
              (if (null? lists)
                  head
                  (let ((p (cons (cdar lists) '())))
                    (if (null? tail)
                        (set! head p)
                        (set-cdr! tail p))
                    (set! tail p)
                    (tails head tail (cdr lists)))))))
    (tails '() '() lists)))

;; The lists should all have the same length. Proc should accept as
;; many arguments as there are lists and return a single value. Proc
;; should not mutate any of the lists.
;;
;; The map procedure applies proc element-wise to the elements of the
;; lists and returns a list of the results, in order. Proc is always
;; called in the same dynamic environment as map itself. The order in
;; which proc is applied to the elements of the lists is
;; unspecified. If multiple returns occur from map, the values
;; returned by earlier returns are not mutated.
(define (map f . lists)
  (letrec ((turtle '())
           (iter
            (lambda (even head tail lists)
              (cond
               ((null? (car lists)) head)
               ((or (not (pair? (car lists)))
                    (eq? turtle (car lists)))
                (error 'map "not a list" lists))
               (else
                (if even
                    (if (null? turtle)
                        (set! turtle (car lists))
                        (set! turtle (cdr turtle))))
                (let ((p (cons (apply f (scheme::list-heads lists)) '())))
                  (if (null? tail)
                      (set! head p)
                      (set-cdr! tail p))
                  (set! tail p)
                  (iter (not even)
                        head tail
                        (scheme::list-tails lists))))))))
    (iter #t '() '() lists)))

;; The lists should all have the same length. Proc should accept as
;; many arguments as there are lists. Proc should not mutate any of
;; the lists.
;;
;; The for-each procedure applies proc element-wise to the elements of
;; the lists for its side eﬀects, in order from the first elements to
;; the last. Proc is always called in the same dynamic environment as
;; for-each
(define (for-each f . lists)
  (letrec ((turtle '())
           (iter
            (lambda (even lists)
              (cond
               ((null? (car lists)) #t)
               ((or (not (pair? (car lists)))
                    (eq? turtle (car lists)))
                (error 'for-each "not a list" lists))
               (else
                (if even
                    (if (null? turtle)
                        (set! turtle (car lists))
                        (set! turtle (cdr turtle))))
                (apply f (scheme::list-heads lists))
                (iter (not even) (scheme::list-tails lists)))))))
    (iter #t lists)))

;; Syntax: (when <test> <expression1> <expression2> ...) where <test>
;; must be an expression.
;;
;; Semantics: A when expression is evaluated by evaluating the <test>
;; expression. If <test> evaluates to a true value, the remaining
;; <expression>s are evaluated in order, and the results of the last
;; <expression> are returned as the results of the entire when
;; expression. Otherwise, the when expression returns unspecified
;; values.
;;
;; The final <expression> is in tail context if the when or unless
;; form is itself in tail context.
(define-syntax when
  (syntax-rules ()
    ((when test expr1 exprn ...)
     (if test
         (begin expr1 exprn ...)))))

;; Syntax: (unless <test> <expression1> <expression2> ...) where
;; <test> must be an expression.
;;
;; Semantics: An unless expression is evaluated by evaluating the
;; <test> expression. If <test> evaluates to #f, the remaining
;; <expression>s are evaluated in order,and the results of the last
;; <expression> are returned as the results of the entire unless
;; expression. Otherwise, the unless expression returns unspecified
;; values.
;;
;; The final <expression> is in tail context if the when or unless
;; form is itself in tail context.
(define-syntax unless
  (syntax-rules ()
    ((unless test expr1 exprn ...)
     (if (not test)
         (begin expr1 exprn ...)))))

;; Syntax: The <init>s, <step>s, <test>s, and <command>s must be
;; expressions. The <variable>s must be pairwise distinct variables.
;;
;; Semantics: The do expression is an iteration construct. It
;; specifies a set of variables to be bound, how they are to be
;; initialized at the start, and how they are to be updated on each
;; iteration.
;;
;; A do expression is evaluated as follows: The <init> expressions are
;; evaluated (in some unspecified order), the <variable>s are bound to
;; fresh locations, the results of the <init> expressions are stored
;; in the bindings of the <variable>s, and then the iteration phase
;; begins.
;;
;; Each iteration begins by evaluating <test>; if the result is #f,
;; then the <command>s are evaluated in order for effect,the <step>
;; expressions are evaluated in some unspecified order, the
;; <variable>s are bound to fresh locations holding the results, and
;; the next iteration begins.
;;
;; If <test> evaluates to a true value, the <expression>s are
;; evaluated from left to right and the values of the last
;; <expression> are returned. If no <expression>s are present,then the
;; do expression returns unspecified values.
;;
;; The region of the binding of a <variable> consists of the entire do
;; expression except for the <init>s.
;;
;; A <step> may be omitted, in which case the eﬀect is the same as if
;; (<variable> <init> <variable>) had been written instead of
;; (<variable> <init>).
;;
;; If a do expression appears in a tail context, the <expression>s are
;; a <tail sequence> i.e., the last <expression> is also in a tail
;; context.
(define-syntax do
  (syntax-rules ()
    ((do ((var init step ...) ...)
         (test expr ...)
       command ...)
     (letrec
         ((loop
           (lambda (var ...)
             (if test
                 (begin
                   #f ; avoid empty begin
                   expr ...)
                 (begin
                   command
                   ...
                   (loop (do "step" var step ...)
                         ...))))))
       (loop init ...)))
    ((do "step" x)
     x)
    ((do "step" x y)
     y)))

;; Syntax: Each <cond clause> is as in the specification of cond. The
;; -> and else are the same as in the (rnrs base (6)) library.
;;
;; Semantics: Evaluating a guard form evaluates <body> with an
;; exception handler that binds the raised object to <variable> and
;; within the scope of that binding evaluates the clauses as if they
;; were the clauses of a cond expression. That implicit cond
;; expression is evaluated with the continuation and dynamic
;; environment of the guard expression.
;;
;; If every <cond clause>’s <test> evaluates to #f and there is no
;; else clause, then raise is re-invoked on the raised object within
;; the dynamic environment of the original call to raise except that
;; the current exception handler is that of the guard expression.
;;
;; The final expression in a <cond> clause is in a tail context if the
;; guard expression itself is.
(define-syntax guard
  (syntax-rules (else)
    ((guard (var
                condClause ...
                (else elseBody ...))
               body ...)
     (with-exception-handler
      (lambda (var)
        (cond
         condClause ...
         (else elseBody ...)))
      (lambda ()
        body ...)))
    ((guard (var
                condClause ...)
               body ...)
     (with-exception-handler
      (lambda (var)
        (cond
         condClause ...
         (else (raise var))))
      (lambda ()
        body ...)))
    ))
