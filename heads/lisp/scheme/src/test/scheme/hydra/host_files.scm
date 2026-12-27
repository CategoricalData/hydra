;; Host tests for the Scheme file primitives: recursive removal deletes a symbolic link and never the
;; directory it points to. The failure count is added to the run's total.

(define host-files-failures 0)

(define (host-files-check label actual expected)
  (if (not (equal? actual expected))
      (begin
        (set! host-files-failures (+ host-files-failures 1))
        (display "FAIL: host files: ") (display label)
        (display ": got ") (write actual) (display ", expected ") (write expected) (newline))))

(let* ((tmp (or (get-environment-variable "TMPDIR") "/tmp"))
       (root (string-append tmp "/hydra-host-files-" (number->string (current-jiffy))))
       (outside (string-append root "/outside"))
       (tree (string-append root "/tree")))
  (mkdir root) (mkdir outside) (mkdir tree)
  (call-with-output-file (string-append outside "/keep") (lambda (p) (write-string "x" p)))
  (symlink outside (string-append tree "/link"))
  (host-files-check "recursive removal succeeds"
                    ((hydra_overlay_scheme_lib_files_remove_directory #t) tree)
                    '(right ()))
  (host-files-check "tree is gone" (file-exists? tree) #f)
  (host-files-check "linked directory's contents survive" (file-exists? (string-append outside "/keep")) #t)
  (delete-file (string-append outside "/keep"))
  (rmdir outside)
  (rmdir root))

;; Recursive copy recreates a symbolic link as a link; the linked directory's contents are not copied in.
(let* ((tmp (or (get-environment-variable "TMPDIR") "/tmp"))
       (root (string-append tmp "/hydra-host-copy-" (number->string (current-jiffy))))
       (outside (string-append root "/outside"))
       (tree (string-append root "/tree"))
       (copy (string-append root "/copy")))
  (mkdir root) (mkdir outside) (mkdir tree)
  (call-with-output-file (string-append outside "/secret") (lambda (p) (write-string "x" p)))
  (call-with-output-file (string-append tree "/plain") (lambda (p) (write-string "y" p)))
  (symlink outside (string-append tree "/link"))
  (host-files-check "recursive copy succeeds"
                    (((hydra_overlay_scheme_lib_files_copy #t) tree) copy)
                    '(right ()))
  (host-files-check "regular file copied" (file-exists? (string-append copy "/plain")) #t)
  (host-files-check "link recreated as a link"
                    (eq? (stat:type (lstat (string-append copy "/link"))) 'symlink) #t)
  (delete-file (string-append copy "/link"))
  (delete-file (string-append copy "/plain"))
  (rmdir copy)
  ((hydra_overlay_scheme_lib_files_remove_directory #t) tree)
  (delete-file (string-append outside "/secret"))
  (rmdir outside)
  (rmdir root))
