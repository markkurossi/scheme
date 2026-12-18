;;;
;;; Copyright (c) 2026 Markku Rossi
;;;
;;; All rights reserved.
;;;

(define (eval expr env) ((scheme::eval expr env)))

(define (environment . specs)
  (letrec ((make
               (lambda (env specs)
                 (if (null? specs)
                     env
                     (make (handle-spec env scheme::libraries (car specs))
                       (cdr specs)))))
           (handle-spec
            (lambda (env libraries spec)
              (if (null? libraries)
                  env
                  ;; XXX check the spec type
                  (let ((lib (car libraries)))
                    (if (match? (car lib) spec)
                        ;; Import symbols from this library.
                        (begin
                          (display "lib: ") (display (car lib))
                          (newline)
                          (import-symbols env (caddr lib))
                          (scheme::import-builtins env (car lib))
                          ))
                    (handle-spec env (cdr libraries) spec)))))
           (match?
            (lambda (name spec)
              (cond
               ((null? spec) #t)
               ((null? name) #f)
               ((string=? (to-string (car name)) (to-string (car spec)))
                (match? (cdr name) (cdr spec)))
               (else #f))))
           (to-string
            (lambda (name-part)
              (cond
               ((symbol? name-part) (symbol->string name-part))
               ((number? name-part) (number->string name-part))
               (else
                (error 'environment "invalid name" name-part)))))
           (import-symbols
            (lambda (env symbols)
              (if (null? symbols)
                  #t
                  (let ((sym (car symbols)))
                    (display " - import: ") (display sym) (newline)
                    (define-top-level-value sym (top-level-value sym) env)
                    (import-symbols env (cdr symbols))))))
           )
    (make (scheme::environment) specs)))
