;;;
;;; Copyright (c) 2023-2026 Markku Rossi
;;;
;;; All rights reserved.
;;;

(library (rnrs lists (6))
  (export find filter
          remp remove remv remq
          memp member memv memq
          assp assoc assv assq)
  (import (rnrs base))

  ;; Proc should accept one argument and return a single value. Proc
  ;; should not mutate list. The find procedure applies proc to the
  ;; elements of list in order. If proc returns a true value for an
  ;; element, find immediately returns that element. If proc returns
  ;; #f for all elements of the list, find returns #f. Proc is always
  ;; called in the same dynamic environment as find itself.
  (define (find proc list)
    (letrec ((turtle '())
             (iter
              (lambda (even proc list)
                (cond
                 ((null? list) #f)
                 ((or (not (pair? list))
                      (eq? turtle list))
                  (error 'find "not a list" list))
                 (else
                  (if even
                      (if (null? turtle)
                          (set! turtle list)
                          (set! turtle (cdr turtle))))
                  (if (proc (car list))
                      (car list)
                      (iter (not even) proc (cdr list))))))))
      (iter #t proc list)))

  ;; XXX  for-all
  ;; XXX  exists

  ;; Proc should accept one argument and return a single value. Proc
  ;; should not mutate list.
  ;;
  ;; The filter procedure applies proc to each element of list and
  ;; returns a list of the elements of list for which proc returned a
  ;; true value.  Proc is always called in the same dynamic
  ;; environment as filter itself. If multiple returns occur from
  ;; filter, the return values returned by earlier returns are not
  ;; mutated.
  (define (filter proc list)
    (remp (lambda (item) (not (proc item))) list))

  ;; XXX  partition
  ;; XXX  fold-left
  ;; XXX  fold-right

  ;; Proc should accept one argument and return a single value.  Proc
  ;; should not mutate list.
  ;;
  ;; Returns a list of the elements of list that do not satisfy a
  ;; given condition. The remp procedure applies proc to each element
  ;; of list and returns a list of the elements of list for which proc
  ;; returned #f. Proc is always called in the same dynamic
  ;; environment as remp itself. The elements of the result list are
  ;; in the same order as they appear in the input list. If multiple
  ;; returns occur from remp, the return values returned by earlier
  ;; returns are not mutated.
  (define (remp proc list)
    (letrec ((head '())
             (tail '())
             (turtle '())
             (iter
              (lambda (even proc list)
                (cond
                 ((null? list) head)
                 ((or (not (pair? list))
                      (eq? turtle list))
                  (error 'remp "not a list" list))
                 (else
                  (if even
                      (if (null? turtle)
                          (set! turtle list)
                          (set! turtle (cdr turtle))))
                  (if (not (proc (car list)))
                      (let ((p (cons (car list) '())))
                        (if (null? tail)
                            (set! head p)
                            (set-cdr! tail p))
                        (set! tail p)))
                  (iter (not even) proc (cdr list)))))))
      (iter #t proc list)))

  ;; Proc should accept one argument and return a single value.
  ;; Proc should not mutate list.
  ;;
  ;; Returns a list of the elements of list that do not satisfy a
  ;; given condition. The remove procedure returns a list of the
  ;; elements that are not obj. The remove procedure uses equal? to
  ;; compare obj with the elements of list. The elements of the result
  ;; list are in the same order as they appear in the input list. If
  ;; multiple returns occur, the return values returned by earlier
  ;; returns are not mutated.
  (define (remove obj list)
    (remp (lambda (item) (equal? obj item)) list))

  ;; Proc should accept one argument and return a single value.
  ;; Proc should not mutate list.
  ;;
  ;; Returns a list of the elements of list that do not satisfy a
  ;; given condition. The remv procedure returns a list of the
  ;; elements that are not obj. The remv procedure uses eqv? to
  ;; compare obj with the elements of list. The elements of the result
  ;; list are in the same order as they appear in the input list. If
  ;; multiple returns occur, the return values returned by earlier
  ;; returns are not mutated.
  (define (remv obj list)
    (remp (lambda (item) (eqv? obj item)) list))

  ;; Proc should accept one argument and return a single value.
  ;; Proc should not mutate list.
  ;;
  ;; Returns a list of the elements of list that do not satisfy a
  ;; given condition. The remq procedure returns a list of the
  ;; elements that are not obj. The remq procedure uses eq? to compare
  ;; obj with the elements of list. The elements of the result list
  ;; are in the same order as they appear in the input list. If
  ;; multiple returns occur, the return values returned by earlier
  ;; returns are not mutated.
  (define (remq obj list)
    (remp (lambda (item) (eq? obj item)) list))

  ;; Proc should accept one argument and return a single value.
  ;; Proc should not mutate list.
  ;;
  ;; Return the first sublist of list whose car satisfies a given
  ;; condition, where the sublists of lists are the lists returned by
  ;; (list-tail list k ) for k less than the length of list. The memp
  ;; procedure applies proc to the cars of the sublists of list until
  ;; it finds one for which proc returns a true value. Proc is always
  ;; called in the same dynamic environment as memp itself. If list
  ;; does not contain an element satisfying the condition, then #f
  ;; (not the empty list) is returned.
  (define (memp proc list)
    (letrec ((turtle '())
             (iter
              (lambda (even proc list)
                (cond
                 ((null? list) #f)
                 ((or (not (pair? list))
                      (eq? turtle list))
                  (error 'memp "not a list" list))
                 (else
                  (if even
                      (if (null? turtle)
                          (set! turtle list)
                          (set! turtle (cdr turtle))))
                  (if (proc (car list))
                      list
                      (iter (not even) proc (cdr list))))))))
      (iter #t proc list)))

  ;; Proc should accept one argument and return a single value.
  ;; Proc should not mutate list.
  ;;
  ;; Return the first sublist of list whose car satisfies a given
  ;; condition, where the sublists of lists are the lists returned by
  ;; (list-tail list k ) for k less than the length of list. The
  ;; member looks for the first occurrence of obj. If list does not
  ;; contain an element satisfying the condition, then #f (not the
  ;; empty list) is returned. The member procedure uses equal? to
  ;; compare obj with the elements of list.
  (define (member obj list)
    (memp (lambda (item) (equal? obj item)) list))

  ;; Proc should accept one argument and return a single value.
  ;; Proc should not mutate list.
  ;;
  ;; Return the first sublist of list whose car satisfies a given
  ;; condition, where the sublists of lists are the lists returned by
  ;; (list-tail list k ) for k less than the length of list. The memv
  ;; looks for the first occurrence of obj. If list does not contain
  ;; an element satisfying the condition, then #f (not the empty list)
  ;; is returned. The memv procedure uses eqv? to compare obj with the
  ;; elements of list.
  (define (memv obj list)
    (memp (lambda (item) (eqv? obj item)) list))

  ;; Proc should accept one argument and return a single value.
  ;; Proc should not mutate list.
  ;;
  ;; Return the first sublist of list whose car satisfies a given
  ;; condition, where the sublists of lists are the lists returned by
  ;; (list-tail list k ) for k less than the length of list. The memq
  ;; looks for the first occurrence of obj. If list does not contain
  ;; an element satisfying the condition, then #f (not the empty list)
  ;; is returned. The memq procedure uses eq? to compare obj with the
  ;; elements of list.
  (define (memq obj list)
    (memp (lambda (item) (eq? obj item)) list))

  ;; Alist (for “association list”) should be a list of pairs. Proc
  ;; should accept one argument and return a single value. Proc should
  ;; not mutate alist.
  ;;
  ;; Find the first pair in alist whose car field satisfies a given
  ;; condition, and returns that pair without traversing alist
  ;; further. If no pair in alist satisfies the condition, then #f is
  ;; returned. The assp procedure successively applies proc to the car
  ;; fields of alist and looks for a pair for which it returns a true
  ;; value. Proc is always called in the same dynamic environment as
  ;; assp itself.
  (define (assp proc alist)
    (letrec ((turtle '())
             (iter
              (lambda (even proc alist)
                (cond
                 ((null? alist) #f)
                 ((or (not (pair? alist))
                      (eq? turtle alist))
                  (error 'assp "not a list" alist))
                 (else
                  (if even
                      (if (null? turtle)
                          (set! turtle alist)
                          (set! turtle (cdr turtle))))

                  (let ((item (car alist)))
                    (if (proc (car item))
                        item
                        (iter (not even) proc (cdr alist)))))))))
      (iter #t proc alist)))

  ;; Alist (for “association list”) should be a list of pairs. Proc
  ;; should accept one argument and return a single value. Proc should
  ;; not mutate alist.
  ;;
  ;; Find the first pair in alist whose car field satisfies a given
  ;; condition, and returns that pair without traversing alist
  ;; further. If no pair in alist satisfies the condition, then #f is
  ;; returned. The assoc procedure look for a pair that has obj as its
  ;; car. The assoc procedure uses equal? to compare obj with the car
  ;; fields of the pairs in alist.
  (define (assoc obj alist)
    (assp (lambda (item) (equal? obj item)) alist))

  ;; Alist (for “association list”) should be a list of pairs. Proc
  ;; should accept one argument and return a single value. Proc should
  ;; not mutate alist.
  ;;
  ;; Find the first pair in alist whose car field satisfies a given
  ;; condition, and returns that pair without traversing alist
  ;; further. If no pair in alist satisfies the condition, then #f is
  ;; returned. The assv procedure look for a pair that has obj as its
  ;; car. The assv procedure uses eqv? to compare obj with the car
  ;; fields of the pairs in alist.
  (define (assv obj alist)
    (assp (lambda (item) (eqv? obj item)) alist))

  ;; Alist (for “association list”) should be a list of pairs. Proc
  ;; should accept one argument and return a single value. Proc should
  ;; not mutate alist.
  ;;
  ;; Find the first pair in alist whose car field satisfies a given
  ;; condition, and returns that pair without traversing alist
  ;; further. If no pair in alist satisfies the condition, then #f is
  ;; returned. The assq procedure look for a pair that has obj as its
  ;; car. The assq procedure uses eq? to compare obj with the car
  ;; fields of the pairs in alist.
  (define (assq obj alist)
    (assp (lambda (item) (eq? obj item)) alist))

  ;; XXX cons*
  )
