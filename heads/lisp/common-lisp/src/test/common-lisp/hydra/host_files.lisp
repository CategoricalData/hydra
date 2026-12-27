;; Host tests for the file primitives in the Common Lisp overlay: recursive removal deletes a symbolic
;; link and never the directory it points to. Failures are added to the run's fail count.

(cl:defvar *host-files-failures* 0)

(cl:defun host-files-check (label actual expected)
  (cl:unless (cl:equal actual expected)
    (cl:incf *host-files-failures*)
    (cl:format cl:t "FAIL: host files: ~A: got ~S, expected ~S~%" label actual expected)))

(cl:let* ((root (cl:format cl:nil "~A/hydra-host-files-~A/"
                           (cl:string-right-trim "/" (cl:or (sb-ext:posix-getenv "TMPDIR") "/tmp"))
                           (sb-posix:getpid)))
          (outside (cl:concatenate 'cl:string root "outside"))
          (tree (cl:concatenate 'cl:string root "tree")))
  (sb-posix:mkdir root #o700)
  (sb-posix:mkdir outside #o700)
  (sb-posix:mkdir tree #o700)
  (cl:with-open-file (o (cl:concatenate 'cl:string outside "/keep") :direction :output)
    (cl:write-string "x" o))
  (sb-posix:symlink outside (cl:concatenate 'cl:string tree "/link"))
  (host-files-check "recursive removal succeeds"
                    (cl:funcall (cl:funcall hydra_overlay_common_lisp_lib_files_remove_directory cl:t) tree)
                    '(:right cl:nil))
  (host-files-check "tree is gone" (cl:not (cl:null (cl:probe-file (cl:concatenate 'cl:string tree "/")))) cl:nil)
  (host-files-check "linked directory's contents survive"
                    (cl:not (cl:null (cl:probe-file (cl:concatenate 'cl:string outside "/keep")))) cl:t)
  (sb-posix:unlink (cl:concatenate 'cl:string outside "/keep"))
  (sb-posix:rmdir outside)
  (sb-posix:rmdir root))

;; Recursive copy recreates a symbolic link as a link; the linked directory's contents are not copied in.
(cl:let* ((root (cl:format cl:nil "~A/hydra-host-copy-~A/"
                           (cl:string-right-trim "/" (cl:or (sb-ext:posix-getenv "TMPDIR") "/tmp"))
                           (sb-posix:getpid)))
          (outside (cl:concatenate 'cl:string root "outside"))
          (tree (cl:concatenate 'cl:string root "tree"))
          (copy (cl:concatenate 'cl:string root "copy")))
  (sb-posix:mkdir root #o700)
  (sb-posix:mkdir outside #o700)
  (sb-posix:mkdir tree #o700)
  (cl:with-open-file (o (cl:concatenate 'cl:string outside "/secret") :direction :output)
    (cl:write-string "x" o))
  (cl:with-open-file (o (cl:concatenate 'cl:string tree "/plain") :direction :output)
    (cl:write-string "y" o))
  (sb-posix:symlink outside (cl:concatenate 'cl:string tree "/link"))
  (host-files-check "recursive copy succeeds"
                    (cl:funcall (cl:funcall (cl:funcall hydra_overlay_common_lisp_lib_files_copy cl:t) tree) copy)
                    '(:right cl:nil))
  (host-files-check "regular file copied"
                    (cl:not (cl:null (cl:probe-file (cl:concatenate 'cl:string copy "/plain")))) cl:t)
  (host-files-check "link recreated as a link"
                    (sb-posix:s-islnk (sb-posix:stat-mode (sb-posix:lstat (cl:concatenate 'cl:string copy "/link"))))
                    cl:t)
  (sb-posix:unlink (cl:concatenate 'cl:string copy "/link"))
  (sb-posix:unlink (cl:concatenate 'cl:string copy "/plain"))
  (sb-posix:rmdir copy)
  (cl:funcall (cl:funcall hydra_overlay_common_lisp_lib_files_remove_directory cl:t) tree)
  (sb-posix:unlink (cl:concatenate 'cl:string outside "/secret"))
  (sb-posix:rmdir outside)
  (sb-posix:rmdir root))
