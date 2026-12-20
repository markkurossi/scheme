;;;
;;; Copyright (c) 2022-2026 Markku Rossi
;;;
;;; All rights reserved.
;;;

;; Returns #t if obj is a list, #f otherwise. By definition, all lists
;; are chains of pairs that have finite length and are terminated by
;; the empty list.
(define (list? obj) (guard (con (else #f))
                           (for-each null? obj)))

;; Returns a newly allocated list of its arguments.
(define (list . items) items)

;; Returns the length of list.
(define (length list)
  (let ((count 0))
    (for-each (lambda (x) (set! count (+ count 1))) list)
    count))

;; Returns a possibly improper list consisting of the elements of the
;; first list followed by the elements of the other lists, with obj as
;; the cdr of the final pair. An improper list results if the last
;; object is not a list.
(define (append list . rest)
  (if (null? rest)
      list
      (letrec ((head '())
               (tail '())
               (append-list
                (lambda (items)
                  (for-each (lambda (x)
                              (let ((p (cons x '())))
                                (if (null? tail)
                                    (set! head p)
                                    (set-cdr! tail p))
                                (set! tail p)))
                            items)))
               (iter
                (lambda (rest)
                  (if (null? (cdr rest))
                      (if (null? tail)
                          (car rest)
                          (begin
                            (set-cdr! tail (car rest))
                            head))
                      (begin
                        (append-list (car rest))
                        (iter (cdr rest)))))))
        (append-list list)
        (iter rest))))

;; Returns a newly allocated list consisting of the elements of list
;; in reverse order.
(define (reverse list)
  (letrec ((turtle '())
           (iter
            (lambda (even result rest)
              (cond
               ((null? rest) result)
               ((or (not (pair? rest))
                    (eq? turtle rest))
                (error 'reverse "not a list" list))
               (else
                (if even
                    (if (null? turtle)
                        (set! turtle rest)
                        (set! turtle (cdr turtle))))
                (iter (not even)
                      (cons (car rest) result)
                      (cdr rest)))))))
    (iter #t '() list)))

;; List should be a list of size at least k . The list-tail procedure
;; returns the subchain of pairs of list obtained by omitting the
;; first k elements.
(define (list-tail list k)
  (letrec ((turtle '())
           (iter
            (lambda (even lst index)
              (cond
               ((zero? index) lst)
               ((null? lst)
                (error 'list-tail "index out of range" list k))
               ((or (not (pair? lst))
                    (eq? turtle lst))
                (error 'list-tail "not a list" list))
               (else
                (if even
                    (if (null? turtle)
                        (set! turtle lst)
                        (set! turtle (cdr turtle))))
                (iter (not even) (cdr lst) (- index 1)))))))
    (iter #t list k)))

;; List must be a list whose length is at least k + 1. The list-tail
;; procedure returns the k'th element of list.
(define (list-ref list k)
  (letrec ((turtle '())
           (iter
            (lambda (even lst index)
              (cond
               ((null? lst)
                (error 'list-ref "index out of range" list k))
               ((or (not (pair? lst))
                    (eq? turtle lst))
                (error 'list-ref "not a list" list))
               ((zero? index) (car lst))
               (else
                (if even
                    (if (null? turtle)
                        (set! turtle lst)
                        (set! turtle (cdr turtle))))
                (iter (not even) (cdr lst) (- index 1)))))))
    (iter #t list k)))
