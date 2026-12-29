;;; -*- compile-command: "scheme vet"; -*-
;;;
;;; Copyright (c) 2025-2026 Markku Rossi
;;;
;;; All rights reserved.
;;;

(library (filepath walk (1 0))
  (export walk)
  (import (rnrs base))

  ;; Walk recursively traverses the directory tree rooted at root,
  ;; calling fn with the path of each file found. Directories are
  ;; traversed recursively; directory paths are not passed to fn.
  (define (walk root fn)
    (letrec ((process-dir
              (lambda (directories directory files)
                (if (null? files)
                    (next-dir directories)
                    (let ((path (string-append directory "/" (car files))))
                      (if (file-directory? path)
                          (process-dir (cons path directories) directory
                                       (cdr files))
                          (begin
                            (fn path)
                            (process-dir directories directory
                                         (cdr files))))))))
             (next-dir
              (lambda (directories)
                (if (null? directories)
                    #t
                    (process-dir (cdr directories) (car directories)
                                 (directory-list (car directories)))))))
      (process-dir '() root (directory-list root))))
  )
