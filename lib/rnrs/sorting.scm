;;;
;;; Copyright (c) 2023, 2026 Markku Rossi
;;;
;;; All rights reserved.
;;;

(library (rnrs sorting (6))
  (export list-sort)
  (import (rnrs base))

  ;; Proc should accept any two elements of list, and should not have
  ;; any side eﬀects. Proc should return a true value when its first
  ;; argument is strictly less than its second,and #f otherwise.
  ;;
  ;; The list-sort procedure perform a stable sort of list in
  ;; ascending order according to proc, without changing list in any
  ;; way. The list-sort procedure returns a list. The results may be
  ;; eq? to the argument when the argument is already sorted, and the
  ;; result of list-sort may share structure with a tail of the
  ;; original list. The sorting algorithm performs O(n lg n) calls to
  ;; proc where n is the length of list, and all arguments passed to
  ;; proc are elements of the list being sorted, but the pairing of
  ;; arguments and the sequencing of calls to proc are not
  ;; specified. If multiple returns occur from, the return values
  ;; returned by earlier returns are not mutated.
  (define (list-sort proc lst)
    (if (or (null? lst) (<= (length lst) 1))
        lst
        (let ((pivot (car lst))
              (lt '())
              (lt-tail '())
              (ge '())
              (ge-tail '()))
          (for-each (lambda (item)
                      (let ((p (cons item '())))
                        (if (proc item pivot)
                            (begin
                              (if (null? lt-tail)
                                  (set! lt p)
                                  (set-cdr! lt-tail p))
                              (set! lt-tail p))
                            (begin
                              (if (null? ge-tail)
                                  (set! ge p)
                                  (set-cdr! ge-tail p))
                              (set! ge-tail p)))))
                    (cdr lst))
          (append (list-sort proc lt)
                  (list pivot)
                  (list-sort proc ge)))))

  ;; Proc should accept any two elements of vector, and should not
  ;; have any side eﬀects. Proc should return a true value when its
  ;; first argument is strictly less than its second,and #f otherwise.
  ;;
  ;; The vector-sort procedure perform a stable sort of vector in
  ;; ascending order according to proc, without changing vector in any
  ;; way. The vector-sort procedure returns a vector. The results may
  ;; be eq? to the argument when the argument is already sorted. The
  ;; sorting algorithm performs O(n lg n) calls to proc where n is the
  ;; length of vector, and all arguments passed to proc are elements
  ;; of the vector being sorted, but the pairing of arguments and the
  ;; sequencing of calls to proc are not specified. If multiple
  ;; returns occur from, the return values returned by earlier returns
  ;; are not mutated.
  (define (vector-sort proc vect)
    (if (<= (vector-length vect) 1)
        vect
        (list->vector (list-sort proc (vector->list vect)))))
  )
