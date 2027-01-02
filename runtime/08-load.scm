;;;
;;; Copyright (c) 2023-2026 Markku Rossi
;;;
;;; All rights reserved.
;;;

;; Defines the Go Scheme library load path.
(define load-path (list "/opt/scheme/share/lib"))

(let ((scheme-home (getenv "SCHEME_HOME"))
      (gohome (getenv "GOHOME"))
      (home (getenv "HOME"))
      (gopath "/src/github.com/markkurossi/scheme/lib"))
  (cond
   ((string? scheme-home)
    (set! load-path (cons scheme-home load-path)))
   ((string? gohome)
    (set! load-path (cons (string-append gohome gopath) load-path)))
   ((string? home)
    (set! load-path (cons (string-append home "/go" gopath) load-path)))))

;; (display "load-path=") (display load-path) (newline)

;; Loads the specified library. The library is searched for in the
;; directories listed in load-path. Before the library is initialized,
;; all its imported libraries are loaded and initialized.
(define (load-library name)
  (letrec ((name-string-list (map (lambda (obj)
                                    (cond
                                     ((symbol? obj) (symbol->string obj))
                                     ((number? obj) (number->string obj))
                                     (else
                                      (error 'load-library
                                             "invalid name" obj))))
                                  name))
           (join
            (lambda (items sep)
              (letrec ((head '())
                       (tail '()))
                (for-each (lambda (item)
                            (let ((p (cons item '())))
                              (if (null? tail)
                                  (set! head p)
                                  (set-cdr! tail (cons sep p)))
                              (set! tail p)))
                          items)
                head)))
           (strings-join
            (lambda (items sep)
              (apply string-append (join items sep))))

           ;; The make-path creates an operating system file path for
           ;; the argument library name.
           (make-path
            (lambda (dir)
              (apply string-append
                     (append (join (append (list dir) name-string-list)
                                   "/")
                             '(".scm")))))
           (iter
            (lambda (path)
              (if (null? path)
                  (error 'load-library
                         "library not found"
                         (string-append "("
                                        (strings-join name-string-list " ")
                                        ")"))
                  (let ((filename (make-path (car path))))
                    (if (file-exists? filename)
                        (load filename)
                        (iter (cdr path)))))))
           )
    (iter load-path)))

;; Loads and evaluates the Scheme expressions in the specified source
;; file. Returns the resulting Scheme library object.
(define (load filename)
  (let* ((stack (scheme::stack-trace))
         (library (scheme::load (caadr stack) filename)))
    (scheme::init-library library #t)
    library))

;; Contains all loaded libraries and their initialization status.
(define scheme::libraries
  '(
    ((rnrs base) (6)
     (caar cadr cdar cddr
           caaar caadr cadar caddr cdaar cdadr cddar cdddr
           caaaar caaadr caadar caaddr cadaar cadadr caddar cadddr
           cdaaar cdaadr cdadar cdaddr cddaar cddadr cdddar cddddr
           scheme::compare

           apply scheme::list-heads scheme::list-tails map for-each
           let when unless do guard

           = < > <= >= positive? negative? max min * /

           boolean=?

           char=? char<? char>? char<=? char=?

           string=? string<? string>? string<=? string>=? string-for-each

           list? list length append reverse list-tail list-ref

           any->scheme any->string

           load-path load-library load scheme::libraries scheme::init-library
           )
     initialized)

    ((rnrs eval) (6)
     (eval environment)
     initialized)

    ((rnrs files) (6)           () initialized)
    ((rnrs io simple) (6)       () initialized)
    ((rnrs io ports) (6)        () initialized)
    ((rnrs programs) (6)        () initialized)
    ((rnrs mutable-pairs) (6)   () initialized)
    ((rnrs mutable-strings) (6) () initialized)
    ((rnrs control) (6)         () initialized)
    ((rnrs exceptions) (6)      () initialized)
    ((srfi 28) (2002 6 25)      () initialized)
    ))

;; Initializes all imported libraries, recursively loading and
;; initializing any dependencies that have not yet been initialized.
;; If init-self is #t, the library itself is also initialized;
;; otherwise, only its imported libraries are initialized.
(define (scheme::init-library library init-self)
  (letrec ((main?
            (lambda (name)
              (equal? name '(main))))

           (parse-lib-name
            (lambda (name)
              (let ((l (length name)))
                (cond
                 ((< l 2) name)
                 ((pair? (list-ref name (- l 1)))
                  (reverse (list-tail (reverse name) 1)))
                 (else name)))))

           (parse-lib-version
            (lambda (name)
              (let ((l (length name)))
                (cond
                 ((< l 2) '())
                 ((pair? (list-ref name (- l 1))) (list-ref name (- l 1)))
                 (else '())))))

           (lib-version (lambda (v) (cadr v)))
           (lib-status  (lambda (v) (cadddr v)))

           (set-lib-status!
            (lambda (lib status)
              (set-car! (cdddr lib) status)))

           (assoc
            (lambda (obj alist)
              (cond
               ((null? alist) #f)
               ((equal? obj (caar alist)) (car alist))
               (else (assoc obj (cdr alist))))))

           ;; The importer imports all library imports. The function
           ;; raises an error if any of the imports fail.
           (importer
            (lambda (imports)
              (if (null? imports)
                  #t
                  (let* ((lib-name (parse-lib-name (car imports)))
                         (lib-version (parse-lib-version (car imports)))
                         (lib (assoc lib-name scheme::libraries)))
                    (cond
                     ((not lib)
                      ;; Load library.
                      (load-library lib-name)

                      ;; Check that the library was initialized.
                      (set! lib (assoc lib-name scheme::libraries))
                      (if (and lib (eq? (lib-status lib) 'initialized))
                          (importer (cdr imports))
                          (error 'importer "dependency not initialized"
                                 lib-name)))
                     ((eq? (lib-status lib) 'initialized)
                      ;; Import initialized.
                      (importer (cdr imports)))
                     (else
                      ;; Dependency error.
                      (error 'importer "dependency error" lib-name))))))))

    (let* ((lib-name (parse-lib-name (cadr library)))
           (lib-version (parse-lib-version (cadr library)))
           (lib-exports (caddr library))
           (lib-imports (cadddr library))
           (lib-library (cadddr (cdr library)))
           (this (assoc lib-name scheme::libraries))
           (result #f))
      (if #f
          (begin
            (display "scheme::init-library: ") (display lib-name)
            (if (not (null? lib-imports))
                (begin
                  (display " import ")
                  (display lib-imports)))
            (if (not (null? lib-exports))
                (begin
                  (display " exports ")
                  (display lib-exports)))
            (newline)))

      (if (pair? this)
          ;; Library seen, check that is has been initialized
          ;; successfully.
          (eq? (lib-status this) 'initialized)

          ;; Library not seen before. Initialize it now.
          (begin
            (set! this (list lib-name lib-version lib-exports 'initializing))
            (if (not (main? lib-name))
                (set! scheme::libraries (cons this scheme::libraries)))

            (guard (con
                    (else
                     (set-lib-status! this 'error)
                     (raise con)))

                   ;; Imports.
                   (importer lib-imports)

                   ;; Imports loaded, now init this module.
                   (let ((init (scheme::compile lib-library #t)))
                     (if init-self
                         (set! result (init))
                         (set! result #t)))
                   (set-lib-status! this 'initialized))

            ;; Return the result value form the init.
            result)))))
