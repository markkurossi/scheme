;;; -*- compile-command: "scheme vet"; -*-
;;;
;;; Copyright (c) 2026 Markku Rossi
;;;
;;; All rights reserved.
;;;

(library (scheme eval (1 0))
  (export environment? environment-symbols define-top-level-value
          set-top-level-value! top-level-value symbol-info)
  (import (rnrs base))
  )
