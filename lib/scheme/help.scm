;;; -*- compile-command: "scheme vet"; -*-
;;;
;;; Copyright (c) 2026 Markku Rossi
;;;
;;; All rights reserved.
;;;

(library (scheme help (1 0))
  (export help scheme::help::topics)
  (import (rnrs base) (rnrs lists) (srfi 28))

  (define (help . args)
    (apply scheme::help::topics (cons #f (map any->string args))))

  (define (scheme::help::topics verbose . args)
    (for-each scheme::help::topic args))

  (define (scheme::help::topic arg)
    (let* ((sym (string->symbol arg))
           (info (symbol-info sym)))
      (if info
          (scheme::help::print-info info)
          (scheme::help::apropos arg))))

  (define (scheme::help::print-info info)
    (let ((name (cdr (assoc 'name      info)))
          (kind (symbol->string (cdr (assoc 'kind info))))
          (doc  (cdr (assoc 'doc       info)))
          (sig  (cdr (assoc 'signature info))))
      (display "# ") (display (string-titlecase kind)) (display " ")
      (display name) (newline)
      (newline)
      (if sig
          (begin
            (display sig) (newline)
            (newline)))
      (if doc
          (begin
            (display "## Documentation") (newline)
            (newline)
            (display doc)
            (newline)))
      (newline)
      ))

  (define (scheme::help::apropos pattern)
    #f
    )

  )
