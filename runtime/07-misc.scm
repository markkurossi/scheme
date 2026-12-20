;;;
;;; Copyright (c) 2023-2026 Markku Rossi
;;;
;;; All rights reserved.
;;;

;; Converts the argument object to its Scheme string representation.
(define (any->scheme obj)
  (format "~s" obj))

;; Converts the argument object to string.
(define (any->string obj)
  (format "~a" obj))
