;;;
;;; Copyright (c) 2023-2026 Markku Rossi
;;;
;;; All rights reserved.
;;;

;; Returns #t if all supplied characters are equal; otherwise returns
;; #f.
(define (char=? char1 char2 . rest)
  (scheme::compare scheme::char=? char1 char2 rest))

;; Returns #t if the supplied characters are in strictly increasing
;; code-point order; otherwise returns #f.
(define (char<? char1 char2 . rest)
  (scheme::compare scheme::char<? char1 char2 rest))

;; Returns #t if the supplied characters are in strictly decreasing
;; code-point order; otherwise returns #f.
(define (char>? char1 char2 . rest)
  (scheme::compare scheme::char>? char1 char2 rest))

;; Returns #t if the supplied characters are in nondecreasing
;; lexicographic order; otherwise returns #f.
(define (char<=? char1 char2 . rest)
  (scheme::compare (lambda (x y) (not (scheme::char>? x y))) char1 char2 rest))

;; Returns #t if the supplied characters are in nonincreasing
;; lexicographic order; otherwise returns #f.
(define (char>=? char1 char2 . rest)
  (scheme::compare (lambda (x y) (not (scheme::char<? x y))) char1 char2 rest))
