;;;
;;; Copyright (c) 2023-2026 Markku Rossi
;;;
;;; All rights reserved.
;;;

;; Returns #t if all supplied arguments are booleans with the same
;; value; otherwise returns #f.
(define (boolean=? bool1 bool2 . rest)
  (scheme::compare scheme::boolean=? bool1 bool2 rest))
