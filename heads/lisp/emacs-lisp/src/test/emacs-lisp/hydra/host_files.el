;;; host_files.el --- Host tests for the Emacs Lisp file primitives -*- lexical-binding: t; -*-

;; File names are opaque: a remote-method prefix or a leading ~ must name an ordinary local file.
;; Failures are reported and make the run exit nonzero.

(defvar hydra-host-files-failures 0)

(defun hydra-host-files-check (label actual expected)
  (unless (equal actual expected)
    (setq hydra-host-files-failures (1+ hydra-host-files-failures))
    (message "FAIL: host files: %s: got %S, expected %S" label actual expected)))

(let* ((dir (file-name-as-directory (make-temp-file "hydra-host-files-" t)))
       (default-directory dir)
       (remote-shaped "/ssh:hydra-host-test.invalid:/tmp/x")
       (home-shaped "~hydra-host-test-entry"))
  (unwind-protect
      (progn
        (hydra-host-files-check "remote-shaped path does not exist"
                                (funcall hydra_overlay_emacs_lisp_lib_files_exists remote-shaped)
                                '(:right nil))
        (hydra-host-files-check "remote-shaped path is not found"
                                (car (funcall hydra_overlay_emacs_lisp_lib_files_read_file remote-shaped))
                                :left)
        (hydra-host-files-check "write to a ~-shaped name"
                                (funcall (funcall hydra_overlay_emacs_lisp_lib_files_write_file home-shaped) "x")
                                '(:right nil))
        (hydra-host-files-check "the file is created in the working directory"
                                (file-exists-p (expand-file-name (concat "./" home-shaped) dir))
                                t)
        (hydra-host-files-check "the ~-shaped name reads back"
                                (funcall hydra_overlay_emacs_lisp_lib_files_exists home-shaped)
                                '(:right t))
        (hydra-host-files-check "listing contains the entry"
                                (funcall hydra_overlay_emacs_lisp_lib_files_list_directory dir)
                                (list :right (list home-shaped))))
    (delete-directory dir t)))

(when (> hydra-host-files-failures 0)
  (kill-emacs 1))

;;; host_files.el ends here
