;;;
;;; Copyright (c) 2022-2026 Markku Rossi
;;;
;;; All rights reserved.
;;;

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

(define-syntax when
  (syntax-rules ()
    ((when test expr1 exprn ...)
     (if test
         (begin expr1 exprn ...)))))

(define-syntax unless
  (syntax-rules ()
    ((unless test expr1 exprn ...)
     (if (not test)
         (begin expr1 exprn ...)))))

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
