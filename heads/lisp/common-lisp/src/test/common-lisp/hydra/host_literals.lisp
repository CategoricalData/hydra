;; Host tests for literal parsing in the Common Lisp overlay: text that is not a plain decimal
;; float must yield none, and well-formed text must parse to the nearest value.

(cl:defvar *host-literal-failures* 0)

(cl:defun host-literal-check (label actual expected)
  (cl:unless (cl:equal actual expected)
    (cl:incf *host-literal-failures*)
    (cl:format cl:t "FAIL: host literals: ~A: got ~S, expected ~S~%" label actual expected)))

(cl:dolist (bad '("" "abc" "1/2" "1." ".5" "+1" "1 2" "1e" "--1" "#.1" "#x10" "(1)" "1d0"))
  (cl:dolist (f (cl:list hydra_overlay_common_lisp_lib_literals_parse_float64
                         hydra_overlay_common_lisp_lib_literals_parse_float32
                         hydra_overlay_common_lisp_lib_literals_read_float))
    (host-literal-check (cl:format cl:nil "malformed ~S" bad) (cl:funcall f bad) '(:none))))

(host-literal-check "float64 simple"
                    (cl:funcall hydra_overlay_common_lisp_lib_literals_parse_float64 "-2.5e3")
                    '(:given -2500.0d0))
(host-literal-check "float64 nearest"
                    (cl:funcall hydra_overlay_common_lisp_lib_literals_parse_float64 "0.1")
                    '(:given 0.1d0))
(host-literal-check "float32 rounds to single"
                    (cl:funcall hydra_overlay_common_lisp_lib_literals_parse_float32 "0.1")
                    (cl:list :given (cl:float (cl:float 0.1d0 1.0f0) 1.0d0)))
(host-literal-check "huge exponent does not expand"
                    (cl:funcall hydra_overlay_common_lisp_lib_literals_parse_float64 "1e-99999999999999")
                    '(:given 0.0d0))
