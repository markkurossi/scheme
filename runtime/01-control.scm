;;;
;;; Copyright (c) 2022-2026 Markku Rossi
;;;
;;; All rights reserved.
;;;

;; Syntax:
;;
;;   (let <bindings> <body>)
;;
;;   <bindings> must have the form:
;;
;;     ((<variable1> <init1>) ...)
;;
;; Each <init> is an expression. The <body> consists of zero or more
;; definitions followed by one or more expressions.  No variable may
;; appear more than once in <bindings>.
;;
;; Semantics: The <init>s are evaluated in the current environment, in
;; some unspecified order. The <variables> are bound to fresh
;; locations holding the results. The <body> is evaluated in the
;; extended environment, and the values of the last expression in
;; <body> are returned. Each binding of a <variable> has <body> as its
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

;; Syntax:
;;
;;   (when <test> <expression1> <expression2> ...)
;;
;;   <test> must be an expression.
;;
;; The <test> expression is evaluated. If it evaluates to a true
;; value, the remaining <expression>s are evaluated in order, and the
;; values of the last <expression> are returned as the values of the
;; entire when expression. Otherwise, the when expression returns
;; unspecified values.
;;
;; The final <expression> is in tail context if the when or unless
;; form is itself in tail context.
(define-syntax when
  (syntax-rules ()
    ((when test expr1 exprn ...)
     (if test
         (begin expr1 exprn ...)))))

;; Syntax:
;;
;;   (unless <test> <expression1> <expression2> ...)
;;
;;   <test> must be an expression.
;;
;; The <test> expression is evaluated. If it evaluates to #f,the
;; remaining <expression>s are evaluated in order, and the values of
;; the last <expression> are returned as the values of the entire
;; unless expression. Otherwise, the unless expression returns
;; unspecified values.
;;
;; The final <expression> is in tail context if the when or unless
;; form is itself in tail context.
(define-syntax unless
  (syntax-rules ()
    ((unless test expr1 exprn ...)
     (if (not test)
         (begin expr1 exprn ...)))))

;; Syntax:
;;
;;  (do ((<variable1> <init1> <step1>)
;;       ...)
;;      (<test> <expression> ...)
;;    <command> ...)
;;
;; The <init>s, <step>s, <test>s, and <command>s must be
;; expressions. The <variable>s must be pairwise distinct variables.
;;
;; Semantics: The do expression is an iteration construct. It
;; specifies a set of variables to be bound, how they are initialized
;; at the start, and how they are updated on each iteration.
;;
;; A do expression is evaluated as follows:
;;
;; The <init> expressions are evaluated in some unspecified order. The
;; <variable>s are bound to fresh locations, and the results of the
;; <init> expressions are stored in those locations. The iteration
;; phase then begins.
;;
;; Each iteration begins by evaluating <test>.
;;
;; If <test> evaluates to #f, the <command>s are evaluated in order
;; for effect. The <step> expressions are then evaluated in some
;; unspecified order, and the <variable>s are rebound to fresh
;; locations holding the results. The next iteration then begins.
;;
;; If <test> evaluates to a true value, the <expression>s are
;; evaluated from left to right, and the values of the last
;; <expression> are returned. If no <expression>s are present,the do
;; expression returns unspecified values.
;;
;; The region of the binding of a <variable> consists of the entire do
;; expression, except for the <init>s.
;;
;; A <step> may be omitted, in which case the effect is the same as if
;; (<variable> <init> <variable>) had been written instead of
;; (<variable> <init>).
;;
;; If a do expression appears in a tail context, the <expression>s
;; form a tail sequence, meaning that the last <expression> is also in
;; a tail context.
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

;; Syntax:
;;
;;   (guard (<variable>
;;         <cond clause1> <cond clause2> ...)
;;       <body>)
;;
;; Each <cond clause> is as in the specification of cond.
;;
;; Semantics: Evaluating a guard form evaluates <body> with an
;; exception handler installed.
;;
;; When an exception is raised, the raised object is bound to
;; <variable>, and the <cond clause>s are evaluated as clauses of an
;; implicit cond expression within the scope of that binding. The
;; implicit cond expression is evaluated with the continuation and
;; dynamic environment of the guard expression.
;;
;; If every <cond clause>'s <test> evaluates to #f and there is no
;; else clause, raise is invoked again on the raised object. This
;; invocation takes place in the dynamic environment of the original
;; call to raise, except that the current exception handler is the
;; handler of the guard expression.
;;
;; The final expression in a <cond> clause is in tail context if the
;; guard expression itself is in tail context.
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
