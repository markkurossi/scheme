;;; -*- compile-command: "scheme vet"; -*-
;;;
;;; Copyright (c) 2025, 2026 Markku Rossi
;;;
;;; All rights reserved.
;;;
;;; SRFI 13: String Libraries - https://srfi.schemers.org/srfi-13/srfi-13.html
;;;

(library (srfi 13 (2024 9 2))
  (export string-pad string-pad-right string-join)
  (import (rnrs base))

  ;; Build a string of length len comprised of s padded on the left by
  ;; as many occurrences of the character char as needed. If s has
  ;; more than len chars, it is truncated on the left to length
  ;; len. Char defaults to #\space.
  ;;
  ;; If len <= end-start, the returned value is allowed to share
  ;; storage with s, or be exactly s (if len = end-start).
  (define (string-pad s len . args)
    (let ((l (string-length s))
          (ch #\space))
      (if (not (null? args))
          (set! ch (car args)))
      (if (>= l len)
          (substring s (- l len) l)
          (string-append (make-string (- len l) ch) s))))

  ;; Build a string of length len comprised of s padded on the right
  ;; by as many occurrences of the character char as needed. If s has
  ;; more than len chars, it is truncated on the right to length
  ;; len. Char defaults to #\space.
  ;;
  ;; If len <= end-start, the returned value is allowed to share
  ;; storage with s, or be exactly s (if len = end-start).
  (define (string-pad-right s len . args)
    (let ((l (string-length s))
          (ch #\space))
      (if (not (null? args))
          (set! ch (car args)))
      (if (>= l len)
          (substring s 0 len)
          (string-append s (make-string (- len l) ch)))))

  ;; This procedure is a simple unparser --- it pastes strings
  ;; together using the delimiter string.
  ;;
  ;; The grammar argument is a symbol that determines how the
  ;; delimiter is used, and defaults to 'infix.
  ;;
  ;; - 'infix means an infix or separator grammar: insert the
  ;;   delimiter between list elements. An empty list will produce an
  ;;   empty string -- note, however, that parsing an empty string
  ;;   with an infix or separator grammar is ambiguous. Is it an empty
  ;;   list, or a list of one element, the empty string?
  ;; - 'strict-infix means the same as 'infix, but will raise an error
  ;;   if given an empty list.
  ;; - 'suffix means a suffix or terminator grammar: insert the
  ;;   delimiter after every list element. This grammar has no
  ;;   ambiguities.
  ;; - 'prefix means a prefix grammar: insert the delimiter before
  ;;   every list element. This grammar has no ambiguities.
  ;;
  ;; The delimiter is the string used to delimit elements; it defaults
  ;; to a single space " ".
  (define (string-join strings . args)
    (letrec ((iter-infix
              (lambda (strings separator result)
                (if (null? strings)
                    result
                    (if (zero? (string-length result))
                        (iter-infix (cdr strings) separator (car strings))
                        (iter-infix (cdr strings) separator
                                    (string-append result separator
                                                   (car strings)))))))
             (iter-suffix
              (lambda (strings separator result)
                (if (null? strings)
                    (string-append result separator)
                    (if (zero? (string-length result))
                        (iter-suffix (cdr strings) separator (car strings))
                        (iter-suffix (cdr strings) separator
                                     (string-append result separator
                                                    (car strings)))))))

             (iter-prefix
              (lambda (strings separator result)
                (if (null? strings)
                    (string-append separator result)
                    (if (zero? (string-length result))
                        (iter-prefix (cdr strings) separator (car strings))
                        (iter-prefix (cdr strings) separator
                                     (string-append result separator
                                                    (car strings)))))))
             )
      (case (length args)
        ((0) (iter-infix strings " " ""))
        ((1) (iter-infix strings (car args) ""))
        ((2) (case (cadr args)
               ((infix)  (iter-infix  strings (car args) ""))
               ((prefix) (iter-prefix strings (car args) ""))
               ((suffix) (iter-suffix strings (car args) ""))
               (else
                (error 'srfi13 "Invalid grammar" (cadr args)))))
        (else
         (error 'srf113 "Invalid arguments" args)))))
  )
