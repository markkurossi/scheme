;;; -*- compile-command: "scheme vet"; -*-
;;;
;;; Copyright (c) 2025-2026 Markku Rossi
;;;
;;; All rights reserved.
;;;
;;; SRFI 98: An interface to access environment variables -
;;; https://srfi.schemers.org/srfi-98/srfi-98.html
;;;

(library (srfi 98 (2009 02 16))
  (export get-environment-variable get-environment-variables)
  (import (rnrs programs))

  ;; Returns the value of the named environment variable as a string,
  ;; or #f if the named environment variable is not found. The name
  ;; argument is expected to be a string. get-environment-variable may
  ;; use locale-setting information to encode the name and decode the
  ;; value of the environment variable. If get-environment-variable
  ;; can't decode the value, get-environment-variable may raise an
  ;; exception.
  ;;
  ;;  (get-environment-variable "PATH")
  ;;  => "/usr/local/sbin:/usr/local/bin:/usr/sbin:/usr/bin"
  (define (get-environment-variable name)
    (getenv name))

  ;; Returns names and values of all the environment variables as an
  ;; a-list. The same decoding considerations as for
  ;; get-environment-variable apply.
  ;;
  ;;  (get-environment-variables)
  ;;  => (("PATH" . "/usr/local/sbin:/usr/local/bin:/usr/sbin:/usr/bin") ("USERNAME" . "taro"))
  (define (get-environment-variables)
    (env->alist))
  )
