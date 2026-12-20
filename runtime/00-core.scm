;;;
;;; Copyright (c) 2023-2026 Markku Rossi
;;;
;;; All rights reserved.
;;;

;; Equivalent to (car (car x)).
(define (caar x) (car (car x)))

;; Equivalent to (car (cdr x)).
(define (cadr x) (car (cdr x)))

;; Equivalent to (cdr (car x)).
(define (cdar x) (cdr (car x)))

;; Equivalent to (cdr (cdr x)).
(define (cddr x) (cdr (cdr x)))

;; Equivalent to (car (car (car x))).
(define (caaar x) (car (car (car x))))

;; Equivalent to (car (car (cdr x))).
(define (caadr x) (car (car (cdr x))))

;; Equivalent to (car (cdr (car x))).
(define (cadar x) (car (cdr (car x))))

;; Equivalent to (car (cdr (cdr x))).
(define (caddr x) (car (cdr (cdr x))))

;; Equivalent to (cdr (car (car x))).
(define (cdaar x) (cdr (car (car x))))

;; Equivalent to (cdr (car (cdr x))).
(define (cdadr x) (cdr (car (cdr x))))

;; Equivalent to (cdr (cdr (car x))).
(define (cddar x) (cdr (cdr (car x))))

;; Equivalent to (cdr (cdr (cdr x))).
(define (cdddr x) (cdr (cdr (cdr x))))

;; Equivalent to (car (car (car (car x)))).
(define (caaaar x) (car (car (car (car x)))))

;; Equivalent to (car (car (car (cdr x)))).
(define (caaadr x) (car (car (car (cdr x)))))

;; Equivalent to (car (car (cdr (car x)))).
(define (caadar x) (car (car (cdr (car x)))))

;; Equivalent to (car (car (cdr (cdr x)))).
(define (caaddr x) (car (car (cdr (cdr x)))))

;; Equivalent to (car (cdr (car (car x)))).
(define (cadaar x) (car (cdr (car (car x)))))

;; Equivalent to (car (cdr (car (cdr x)))).
(define (cadadr x) (car (cdr (car (cdr x)))))

;; Equivalent to (car (cdr (cdr (car x)))).
(define (caddar x) (car (cdr (cdr (car x)))))

;; Equivalent to (car (cdr (cdr (cdr x)))).
(define (cadddr x) (car (cdr (cdr (cdr x)))))

;; Equivalent to (cdr (car (car (car x)))).
(define (cdaaar x) (cdr (car (car (car x)))))

;; Equivalent to (cdr (car (car (cdr x)))).
(define (cdaadr x) (cdr (car (car (cdr x)))))

;; Equivalent to (cdr (car (cdr (car x)))).
(define (cdadar x) (cdr (car (cdr (car x)))))

;; Equivalent to (cdr (car (cdr (cdr x)))).
(define (cdaddr x) (cdr (car (cdr (cdr x)))))

;; Equivalent to (cdr (cdr (car (car x)))).
(define (cddaar x) (cdr (cdr (car (car x)))))

;; Equivalent to (cdr (cdr (car (cdr x)))).
(define (cddadr x) (cdr (cdr (car (cdr x)))))

;; Equivalent to (cdr (cdr (cdr (car x)))).
(define (cdddar x) (cdr (cdr (cdr (car x)))))

;; Equivalent to (cdr (cdr (cdr (cdr x)))).
(define (cddddr x) (cdr (cdr (cdr (cdr x)))))

;; Applies the binary comparison predicate pred to each adjacent pair
;; of operands, starting with x1 and x2 and continuing through the
;; elements of rest. Stops at the first pair for which pred returns
;; #f. Returns #t if all comparisons succeed, or #f otherwise.
(define (scheme::compare pred x1 x2 rest)
  (if (pred x1 x2)
      (if (null? rest)
          #t
          (scheme::compare pred x2 (car rest) (cdr rest)))
      #f))
