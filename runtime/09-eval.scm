;;;
;;; Copyright (c) 2026 Markku Rossi
;;;
;;; All rights reserved.
;;;

;; Evaluates expression in the specified environment and returns its
;; value. Expression must be a syntactically valid Scheme expression
;; represented as a datum value, and environment must be an
;; environment, which can be created using the environment procedure.
;;
;; If the first argument to eval is determined not to be a
;; syntactically correct expression, then eval raises an exception.
(define (eval expr env) ((scheme::eval expr env)))

;; The specs must be datums representing a library ⟨import spec⟩. The
;; environment procedure returns an environment corresponding to
;; specs.
;;
;; The bindings of the environment represented by the specifier are
;; immutable: If eval is applied to an expression that is determined
;; to contain an assignment to one of the variables of the
;; environment, then eval must raise an exception.
(define (environment . specs)
  (letrec ((make
               (lambda (env specs)
                 (if (null? specs)
                     env
                     (make (handle-spec env scheme::libraries (car specs))
                       (cdr specs)))))
           (handle-spec
            (lambda (env libraries spec)
              ;; (display "spec: ") (display spec) (newline)
              (if (null? libraries)
                  env
                  (let ((lib (car libraries)))
                    (cond
                     ;; '(only (rnrs base) number? <)
                     ((symbol=? (car spec) 'only)
                      (if (match? (car lib) (cadr spec))
                          ;; Import symbols (cddr spec) from this library.
                          (let ((syms (cddr spec)))
                            (import-symbols env syms)
                            (scheme::import-builtins env (car lib) syms)
                            )))
                     (else
                      (if (match? (car lib) spec)
                          ;; Import all symbols from this library.
                          (begin
                            (import-symbols env (caddr lib))
                            (scheme::import-builtins env (car lib))
                            ))))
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
                    ;; (display " - import: ") (display sym) (newline)
                    (define-top-level-value sym (top-level-value sym) env)
                    (import-symbols env (cdr symbols))))))
           )
    (make (scheme::environment) specs)))
