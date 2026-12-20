;;;
;;; Copyright (c) 2023-2026 Markku Rossi
;;;
;;; All rights reserved.
;;;

(library (rnrs unicode (6))
  (export char-ci=? char-ci<? char-ci>? char-ci<=? char-ci>=?)
  (import (rnrs base))

  ;; Returns #t if all supplied characters are equal when compared
  ;; without regard to case; otherwise returns #f.
  (define (char-ci=? char1 char2 . rest)
    (scheme::compare (lambda (x y)
                       (scheme::char=? (char-upcase x) (char-upcase y)))
                     char1 char2 rest))

  ;; Returns #t if the supplied characters are in strictly increasing
  ;; code-point order when compared without regard to case; otherwise
  ;; returns #f.
  (define (char-ci<? char1 char2 . rest)
    (scheme::compare (lambda (x y)
                       (scheme::char<? (char-upcase x) (char-upcase y)))
                     char1 char2 rest))

  ;; Returns #t if the supplied characters are in strictly decreasing
  ;; code-point order when compared without regard to case; otherwise
  ;; returns #f.
  (define (char-ci>? char1 char2 . rest)
    (scheme::compare (lambda (x y)
                       (scheme::char>? (char-upcase x) (char-upcase y)))
                     char1 char2 rest))

  ;; Returns #t if the supplied characters are in nondecreasing
  ;; lexicographic order when compared without regard to case;
  ;; otherwise returns #f.
  (define (char-ci<=? char1 char2 . rest)
    (scheme::compare (lambda (x y)
                       (not (scheme::char>? (char-upcase x) (char-upcase y))))
                     char1 char2 rest))

  ;; Returns #t if the supplied characters are in nonincreasing
  ;; lexicographic order when compared without regard to case;
  ;; otherwise returns #f.
  (define (char-ci>=? char1 char2 . rest)
    (scheme::compare (lambda (x y)
                       (not (scheme::char<? (char-upcase x) (char-upcase y))))
                     char1 char2 rest))

  ;; Returns #t if all supplied strings are equal when compared
  ;; without regard to case; otherwise returns #f.
  (define (string-ci=? string1 string2 . rest)
    (scheme::compare (lambda (x y)
                       (scheme::string=? (string-upcase x) (string-upcase y)))
                     string1 string2 rest))

  ;; Returns #t if supplied strings are in strictly increasing
  ;; lexicographic order when compared without regard to case;
  ;; otherwise returns #f.
  (define (string-ci<? string1 string2 . rest)
    (scheme::compare (lambda (x y)
                       (scheme::string<? (string-upcase x) (string-upcase y)))
                     string1 string2 rest))

  ;; Returns #t if supplied strings are in strictly decreasing
  ;; lexicographic order when compared without regard to case;
  ;; otherwise returns #f.
  (define (string-ci>? string1 string2 . rest)
    (scheme::compare (lambda (x y)
                       (scheme::string>? (string-upcase x) (string-upcase y)))
                     string1 string2 rest))

  ;; Returns #t if the supplied strings are in nondecreasing
  ;; lexicographic order when compared without regard to case;
  ;; otherwise returns #f.
  (define (string-ci<=? string1 string2 . rest)
    (scheme::compare (lambda (x y)
                       (not (scheme::string>? (string-upcase x)
                                              (string-upcase y))))
                     string1 string2 rest))

  ;; Returns #t if the supplied strings are in nonincreasing
  ;; lexicographic order when compared without regard to case;
  ;; otherwise returns #f.
  (define (string-ci>=? string1 string2 . rest)
    (scheme::compare (lambda (x y)
                       (not (scheme::string<? (string-upcase x)
                                              (string-upcase y))))
                     string1 string2 rest))
  )
