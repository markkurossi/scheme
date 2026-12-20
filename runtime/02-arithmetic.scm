;;;
;;; Copyright (c) 2023-2026 Markku Rossi
;;;
;;; All rights reserved.
;;;

;; Returns #t when all supplied numbers are numerically equal;
;; otherwise returns #f.
(define (= z1 z2 . rest)
  (scheme::compare scheme::= z1 z2 rest))

;; Returns #t when its real-number arguments are in strictly
;; increasing order; otherwise returns #f.
(define (< x1 x2 . rest)
  (scheme::compare scheme::< x1 x2 rest))

;; Returns #t when its real-number arguments are in strictly
;; decreasing order; otherwise returns #f.
(define (> x1 x2 . rest)
  (scheme::compare scheme::> x1 x2 rest))

;; Returns #t when its real-number arguments are in strictly
;; nondecreasing order; otherwise returns #f.
(define (<= x1 x2 . rest)
  (scheme::compare (lambda (x y) (not (scheme::> x y))) x1 x2 rest))

;; Returns #t when its real-number arguments are in strictly
;; nonincreasing order; otherwise returns #f.
(define (>= x1 x2 . rest)
  (scheme::compare (lambda (x y) (not (scheme::< x y))) x1 x2 rest))

;; Tests if the numeric argument is greater than zero.
(define (positive? x)
  (> x 0))

;; Tests if the numeric argument is less than zero.
(define (negative? x)
  (< x 0))

;; Return the maximum of the numeric arguments.
(define (max x . args)
  (letrec ((iter
            (lambda (best args)
              (if (null? args)
                  best
                  (let ((next (car args))
                        (rest (cdr args)))
                  (if (> next best)
                      (iter next rest)
                      (iter best rest)))))))
    (iter x args)))

;; Return the minimum of the numeric arguments.
(define (min x . args)
  (letrec ((iter
            (lambda (best args)
              (if (null? args)
                  best
                  (let ((next (car args))
                        (rest (cdr args)))
                  (if (< next best)
                      (iter next rest)
                      (iter best rest)))))))
    (iter x args)))

;; Returns the product of its numeric arguments. With no arguments,
;; returns the multiplicative identity 1.
(define (* . rest)
  (if (null? rest)
      1
      (letrec ((iter
                (lambda (product rest)
                  (if (null? rest)
                      product
                      (iter (scheme::* product (car rest)) (cdr rest))))))
        (iter (car rest) (cdr rest)))))

;; With one argument, returns its reciprocal; with multiple numeric
;; arguments, divides the first argument by each subsequent argument.
(define (/ z . rest)
  (if (null? rest)
      (scheme::/ 1 z)
      (letrec ((iter
                (lambda (quot rest)
                  (if (null? rest)
                      quot
                      (iter (scheme::/ quot (car rest)) (cdr rest))))))
        (iter z rest))))
