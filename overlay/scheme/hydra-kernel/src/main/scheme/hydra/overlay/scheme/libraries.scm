;; #729: the module-grammar rename reordered kernel module names so the package root
;; ("core") comes before the category segment, e.g. (hydra graph) -> (hydra core graph)
;; and (hydra core) (bare) -> (hydra core model). The (hydra overlay scheme ...) imports
;; are unaffected -- overlay modules keep the hydra.overlay.<lang>.* namespace (#501), not
;; hydra.core.overlay.<lang>.*.
(define-library (hydra overlay scheme libraries)
  (import (scheme base)
          (hydra core model)
          (hydra core graph)
          (hydra core packaging)  ; #473: hydra_core_packaging_primitive_definition-name accessor
          (hydra core prims)
          (hydra core reduction)
          (hydra overlay scheme lib chars)
          (hydra overlay scheme lib effects)
          (hydra overlay scheme lib eithers)
          (hydra overlay scheme lib equality)
          (hydra overlay scheme lib files)
          (hydra overlay scheme lib functions)
          (hydra overlay scheme lib hashing)
          (hydra overlay scheme lib lists)
          (hydra overlay scheme lib literals)
          (hydra overlay scheme lib logic)
          (hydra overlay scheme lib maps)
          (hydra overlay scheme lib math)
          (hydra overlay scheme lib optionals)
          (hydra overlay scheme lib ordering)
          (hydra overlay scheme lib pairs)
          (hydra overlay scheme lib regex)
          (hydra overlay scheme lib sets)
          (hydra overlay scheme lib strings)
          (hydra overlay scheme lib system)
          (hydra overlay scheme lib text)
          ;; #473: import the generated hydra.lib.* PrimitiveDefinition def-modules under a `def:`
          ;; prefix (their exported names collide with the impl libs above) so the registry can derive
          ;; each primitive's canonical name from its definition — the single source of truth.
          (prefix (hydra core lib chars) def:)
          (prefix (hydra core lib effects) def:)
          (prefix (hydra core lib eithers) def:)
          (prefix (hydra core lib equality) def:)
          (prefix (hydra core lib files) def:)
          (prefix (hydra core lib functions) def:)
          (prefix (hydra core lib hashing) def:)
          (prefix (hydra core lib lists) def:)
          (prefix (hydra core lib literals) def:)
          (prefix (hydra core lib logic) def:)
          (prefix (hydra core lib maps) def:)
          (prefix (hydra core lib math) def:)
          (prefix (hydra core lib optionals) def:)
          (prefix (hydra core lib ordering) def:)
          (prefix (hydra core lib pairs) def:)
          (prefix (hydra core lib regex) def:)
          (prefix (hydra core lib sets) def:)
          (prefix (hydra core lib strings) def:)
          (prefix (hydra core lib system) def:)
          (prefix (hydra core lib text) def:))
  (export standard-library)
  (begin

    ;; ============================================================================
    ;; Helpers
    ;; ============================================================================

    (define (prim-name def)
      ;; Derive a primitive's canonical name from its generated PrimitiveDefinition (#473).
      (hydra_core_packaging_primitive_definition-name def))

    (define (fun dom cod)
      (tc-function-with-reduce
        (lambda (cx g t) ((((hydra_core_reduction_reduce_term cx) g) #t) t))
        dom cod))

    ;; Wrap class names into TypeClassConstraint.simple variants (#156).
    (define (constraints . classes)
      (map (lambda (c) (list 'simple c)) classes))

    ;; ============================================================================
    ;; Chars
    ;; ============================================================================

    (define (register-chars)
      (let ()
        (list
          (cons (prim-name def:hydra_core_lib_chars_is_alpha)     (prim1 (prim-name def:hydra_core_lib_chars_is_alpha)     hydra_overlay_scheme_lib_chars_is_alpha     #f (tc-int32) (tc-boolean)))
          (cons (prim-name def:hydra_core_lib_chars_is_alpha_num) (prim1 (prim-name def:hydra_core_lib_chars_is_alpha_num) hydra_overlay_scheme_lib_chars_is_alpha_num #f (tc-int32) (tc-boolean)))
          (cons (prim-name def:hydra_core_lib_chars_is_digit)     (prim1 (prim-name def:hydra_core_lib_chars_is_digit)     hydra_overlay_scheme_lib_chars_is_digit     #f (tc-int32) (tc-boolean)))
          (cons (prim-name def:hydra_core_lib_chars_is_lower)    (prim1 (prim-name def:hydra_core_lib_chars_is_lower)    hydra_overlay_scheme_lib_chars_is_lower    #f (tc-int32) (tc-boolean)))
          (cons (prim-name def:hydra_core_lib_chars_is_space)    (prim1 (prim-name def:hydra_core_lib_chars_is_space)    hydra_overlay_scheme_lib_chars_is_space    #f (tc-int32) (tc-boolean)))
          (cons (prim-name def:hydra_core_lib_chars_is_upper)    (prim1 (prim-name def:hydra_core_lib_chars_is_upper)    hydra_overlay_scheme_lib_chars_is_upper    #f (tc-int32) (tc-boolean)))
          (cons (prim-name def:hydra_core_lib_chars_to_lower)    (prim1 (prim-name def:hydra_core_lib_chars_to_lower)    hydra_overlay_scheme_lib_chars_to_lower    #f (tc-int32) (tc-int32)))
          (cons (prim-name def:hydra_core_lib_chars_to_upper)    (prim1 (prim-name def:hydra_core_lib_chars_to_upper)    hydra_overlay_scheme_lib_chars_to_upper    #f (tc-int32) (tc-int32))))))

    ;; ============================================================================
    ;; Effects (#494)
    ;; ============================================================================
    ;;
    ;; effect<t> is transparent in Scheme (effect<t> = t). These are registered so the inference
    ;; graph can resolve the hydra.core.lib.effects.* names; their type schemes match the kernel
    ;; signatures exactly (note pure is x -> effect<x>, including the function arrow). The real
    ;; evaluation happens through the relocated hydra.scheme.lib.effects runtime, reached via the
    ;; bootstrap redirect; the impls wired here are consistent with that runtime.

    (define (register-effects)
      (let (
            (x (tc-variable "x"))
            (y (tc-variable "y"))
            (z (tc-variable "z")))
        (let ((eff (lambda (c) (tc-effect c))))
          (list
            (cons (prim-name def:hydra_core_lib_effects_apply)   (prim2 (prim-name def:hydra_core_lib_effects_apply)
                                               hydra_overlay_scheme_lib_effects_apply
                                               #f (eff (tc-function x y)) (eff x) (eff y)))
            (cons (prim-name def:hydra_core_lib_effects_bind)    (prim2 (prim-name def:hydra_core_lib_effects_bind)
                                               hydra_overlay_scheme_lib_effects_bind
                                               #f (eff x) (tc-function x (eff y)) (eff y)))
            (cons (prim-name def:hydra_core_lib_effects_compose) (prim3 (prim-name def:hydra_core_lib_effects_compose)
                                               hydra_overlay_scheme_lib_effects_compose
                                               #f (tc-function x (eff y)) (tc-function y (eff z)) x (eff z)))
            (cons (prim-name def:hydra_core_lib_effects_fold_list)   (prim3 (prim-name def:hydra_core_lib_effects_fold_list)
                                               hydra_overlay_scheme_lib_effects_fold_list
                                               #f (tc-function x (tc-function y (eff x))) x (tc-list y) (eff x)))
            (cons (prim-name def:hydra_core_lib_effects_map)     (prim2 (prim-name def:hydra_core_lib_effects_map)
                                               hydra_overlay_scheme_lib_effects_map
                                               #f (tc-function x y) (eff x) (eff y)))
            (cons (prim-name def:hydra_core_lib_effects_map_list) (prim2 (prim-name def:hydra_core_lib_effects_map_list)
                                               hydra_overlay_scheme_lib_effects_map_list
                                               #f (tc-function x (eff y)) (tc-list x) (eff (tc-list y))))
            (cons (prim-name def:hydra_core_lib_effects_map_optional) (prim2 (prim-name def:hydra_core_lib_effects_map_optional)
                                               hydra_overlay_scheme_lib_effects_map_optional
                                               #f (tc-function x (eff y)) (tc-optional x) (eff (tc-optional y))))
            (cons (prim-name def:hydra_core_lib_effects_pure)    (prim1 (prim-name def:hydra_core_lib_effects_pure)
                                               hydra_overlay_scheme_lib_effects_pure
                                               #f x (eff x)))))))

    ;; ============================================================================
    ;; Eithers
    ;; ============================================================================

    (define (register-eithers)
      (let (
            (x (tc-variable "x"))
            (y (tc-variable "y"))
            (z (tc-variable "z"))
            (w (tc-variable "w")))
        (list
          (cons (prim-name def:hydra_core_lib_eithers_bind)    (prim2 (prim-name def:hydra_core_lib_eithers_bind)
                                             hydra_overlay_scheme_lib_eithers_bind
                                             #f (tc-either x y) (fun y (tc-either x z)) (tc-either x z)))
          (cons (prim-name def:hydra_core_lib_eithers_bimap)   (prim3 (prim-name def:hydra_core_lib_eithers_bimap)
                                             hydra_overlay_scheme_lib_eithers_bimap
                                             #f (fun x z) (fun y w) (tc-either x y) (tc-either z w)))
          (cons (prim-name def:hydra_core_lib_eithers_either)  (prim3 (prim-name def:hydra_core_lib_eithers_either)
                                             hydra_overlay_scheme_lib_eithers_either
                                             #f (fun x z) (fun y z) (tc-either x y) z))
          (cons (prim-name def:hydra_core_lib_eithers_fold_list)   (prim3 (prim-name def:hydra_core_lib_eithers_fold_list)
                                             hydra_overlay_scheme_lib_eithers_fold_list
                                             #f (fun x (fun y (tc-either z x))) x (tc-list y) (tc-either z x)))
          (cons (prim-name def:hydra_core_lib_eithers_is_left)  (prim1 (prim-name def:hydra_core_lib_eithers_is_left)  hydra_overlay_scheme_lib_eithers_is_left  #f (tc-either x y) (tc-boolean)))
          (cons (prim-name def:hydra_core_lib_eithers_is_right) (prim1 (prim-name def:hydra_core_lib_eithers_is_right) hydra_overlay_scheme_lib_eithers_is_right #f (tc-either x y) (tc-boolean)))
          (cons (prim-name def:hydra_core_lib_eithers_left)    (prim1 (prim-name def:hydra_core_lib_eithers_left)    hydra_overlay_scheme_lib_eithers_left    #f x (tc-either x y)))
          (cons (prim-name def:hydra_core_lib_eithers_lefts)   (prim1 (prim-name def:hydra_core_lib_eithers_lefts)   hydra_overlay_scheme_lib_eithers_lefts   #f (tc-list (tc-either x y)) (tc-list x)))
          (cons (prim-name def:hydra_core_lib_eithers_map)     (prim2 (prim-name def:hydra_core_lib_eithers_map)
                                             hydra_overlay_scheme_lib_eithers_map
                                             #f (fun x y) (tc-either z x) (tc-either z y)))
          (cons (prim-name def:hydra_core_lib_eithers_map_list) (prim2 (prim-name def:hydra_core_lib_eithers_map_list)
                                             hydra_overlay_scheme_lib_eithers_map_list
                                             #f (fun x (tc-either z y)) (tc-list x) (tc-either z (tc-list y))))
          (cons (prim-name def:hydra_core_lib_eithers_map_optional) (prim2 (prim-name def:hydra_core_lib_eithers_map_optional)
                                              hydra_overlay_scheme_lib_eithers_map_optional
                                              #f (fun x (tc-either z y)) (tc-optional x) (tc-either z (tc-optional y))))
          (cons (prim-name def:hydra_core_lib_eithers_map_set)  (prim2 (prim-name def:hydra_core_lib_eithers_map_set)
                                             hydra_overlay_scheme_lib_eithers_map_set
                                             #f (fun (tc-ordered-key "x") (tc-either z (tc-ordered-key "y"))) (tc-set (tc-ordered-key "x")) (tc-either z (tc-set (tc-ordered-key "y")))))
          (cons (prim-name def:hydra_core_lib_eithers_partition) (prim1 (prim-name def:hydra_core_lib_eithers_partition)
                                                      hydra_overlay_scheme_lib_eithers_partition
                                                      #f (tc-list (tc-either x y)) (tc-pair (tc-list x) (tc-list y))))
          (cons (prim-name def:hydra_core_lib_eithers_right)   (prim1 (prim-name def:hydra_core_lib_eithers_right)   hydra_overlay_scheme_lib_eithers_right   #f y (tc-either x y)))
          (cons (prim-name def:hydra_core_lib_eithers_rights)  (prim1 (prim-name def:hydra_core_lib_eithers_rights)  hydra_overlay_scheme_lib_eithers_rights  #f (tc-list (tc-either x y)) (tc-list y))))))

    ;; ============================================================================
    ;; Equality
    ;; ============================================================================

    (define (register-equality)
      (let (
            ;; compared values carry their order key (#848)
            (x (tc-ordered "x"))
            (eq-x  (list (list "x" (make-hydra_core_model_type_variable_constraints (constraints "equality"))))))
        (list
          (cons (prim-name def:hydra_core_lib_equality_equal)    (prim2 (prim-name def:hydra_core_lib_equality_equal)    hydra_overlay_scheme_lib_equality_equal    #f x x (tc-boolean) eq-x)))))

    ;; #417: identity moved to the hydra.core.lib.functions namespace.
    (define (register-functions)
      (let ((x (tc-variable "x")))
        (list
          (cons (prim-name def:hydra_core_lib_functions_absurd) (prim1 (prim-name def:hydra_core_lib_functions_absurd) hydra_overlay_scheme_lib_functions_absurd #f (tc-void) x))
          (cons (prim-name def:hydra_core_lib_functions_identity) (prim1 (prim-name def:hydra_core_lib_functions_identity) hydra_overlay_scheme_lib_functions_identity #f x x)))))

    ;; #417: comparison primitives moved from hydra.core.lib.equality to hydra.core.lib.ordering.
    (define (register-ordering)
      (let (
            ;; compared values carry their order key (#848)
            (x (tc-ordered "x"))
            (ord-x (list (list "x" (make-hydra_core_model_type_variable_constraints (constraints "ordering"))))))
        (list
          (cons (prim-name def:hydra_core_lib_ordering_compare)  (prim2 (prim-name def:hydra_core_lib_ordering_compare)  hydra_overlay_scheme_lib_ordering_compare  #f x x (tc-comparison) ord-x))
          (cons (prim-name def:hydra_core_lib_ordering_gt)       (prim2 (prim-name def:hydra_core_lib_ordering_gt)       hydra_overlay_scheme_lib_ordering_gt       #f x x (tc-boolean) ord-x))
          (cons (prim-name def:hydra_core_lib_ordering_gte)      (prim2 (prim-name def:hydra_core_lib_ordering_gte)      hydra_overlay_scheme_lib_ordering_gte      #f x x (tc-boolean) ord-x))
          (cons (prim-name def:hydra_core_lib_ordering_lt)       (prim2 (prim-name def:hydra_core_lib_ordering_lt)       hydra_overlay_scheme_lib_ordering_lt       #f x x (tc-boolean) ord-x))
          (cons (prim-name def:hydra_core_lib_ordering_lte)      (prim2 (prim-name def:hydra_core_lib_ordering_lte)      hydra_overlay_scheme_lib_ordering_lte      #f x x (tc-boolean) ord-x))
          (cons (prim-name def:hydra_core_lib_ordering_max)      (prim2 (prim-name def:hydra_core_lib_ordering_max)      hydra_overlay_scheme_lib_ordering_max      #f x x x ord-x))
          (cons (prim-name def:hydra_core_lib_ordering_min)      (prim2 (prim-name def:hydra_core_lib_ordering_min)      hydra_overlay_scheme_lib_ordering_min      #f x x x ord-x)))))

    ;; ============================================================================
    ;; Files (#494)
    ;; ============================================================================
    ;;
    ;; FilePath and FileError are nominal kernel types (referenced by name). unit maps to '(),
    ;; binary to a bytevector, either to the (list 'left/'right) representation. As with effects,
    ;; the type schemes are registered for inference name-resolution; the real I/O happens in
    ;; hydra.scheme.lib.files, reached via the bootstrap redirect.

    (define (register-files)
      (let (
            (bool (tc-boolean))
            (bin (tc-binary))
            (fp (tc-named "hydra.core.file.FilePath"))
            (ferr (tc-named "hydra.core.error.file.FileError"))
            (fstat (tc-named "hydra.core.file.FileStatus"))
            (unit (tc-unit)))
        (let ((eff (lambda (c) (tc-effect c))))
          (list
            (cons (prim-name def:hydra_core_lib_files_append_file) (prim2 (prim-name def:hydra_core_lib_files_append_file)
                                               (lambda (path) (lambda (contents) ((hydra_overlay_scheme_lib_files_append_file path) contents)))
                                               #f fp bin (eff (tc-either ferr unit))))
            (cons (prim-name def:hydra_core_lib_files_copy) (prim3 (prim-name def:hydra_core_lib_files_copy)
                                               (lambda (recursive) (lambda (source) (lambda (destination)
                                                 (((hydra_overlay_scheme_lib_files_copy recursive) source) destination))))
                                               #f bool fp fp (eff (tc-either ferr unit))))
            (cons (prim-name def:hydra_core_lib_files_create_directory) (prim2 (prim-name def:hydra_core_lib_files_create_directory)
                                               (lambda (recursive) (lambda (path) ((hydra_overlay_scheme_lib_files_create_directory recursive) path)))
                                               #f bool fp (eff (tc-either ferr unit))))
            (cons (prim-name def:hydra_core_lib_files_create_symlink) (prim2 (prim-name def:hydra_core_lib_files_create_symlink)
                                               (lambda (target) (lambda (link) ((hydra_overlay_scheme_lib_files_create_symlink target) link)))
                                               #f fp fp (eff (tc-either ferr unit))))
            (cons (prim-name def:hydra_core_lib_files_exists) (prim1 (prim-name def:hydra_core_lib_files_exists)
                                               hydra_overlay_scheme_lib_files_exists
                                               #f fp (eff (tc-either ferr bool))))
            (cons (prim-name def:hydra_core_lib_files_list_directory) (prim1 (prim-name def:hydra_core_lib_files_list_directory)
                                               hydra_overlay_scheme_lib_files_list_directory
                                               #f fp (eff (tc-either ferr (tc-list fp)))))
            (cons (prim-name def:hydra_core_lib_files_read_file) (prim1 (prim-name def:hydra_core_lib_files_read_file)
                                               hydra_overlay_scheme_lib_files_read_file
                                               #f fp (eff (tc-either ferr bin))))
            (cons (prim-name def:hydra_core_lib_files_read_symlink) (prim1 (prim-name def:hydra_core_lib_files_read_symlink)
                                               hydra_overlay_scheme_lib_files_read_symlink
                                               #f fp (eff (tc-either ferr fp))))
            (cons (prim-name def:hydra_core_lib_files_remove_directory) (prim2 (prim-name def:hydra_core_lib_files_remove_directory)
                                               (lambda (recursive) (lambda (path) ((hydra_overlay_scheme_lib_files_remove_directory recursive) path)))
                                               #f bool fp (eff (tc-either ferr unit))))
            (cons (prim-name def:hydra_core_lib_files_remove_file) (prim1 (prim-name def:hydra_core_lib_files_remove_file)
                                               hydra_overlay_scheme_lib_files_remove_file
                                               #f fp (eff (tc-either ferr unit))))
            (cons (prim-name def:hydra_core_lib_files_rename) (prim2 (prim-name def:hydra_core_lib_files_rename)
                                               (lambda (source) (lambda (destination) ((hydra_overlay_scheme_lib_files_rename source) destination)))
                                               #f fp fp (eff (tc-either ferr unit))))
            (cons (prim-name def:hydra_core_lib_files_status) (prim2 (prim-name def:hydra_core_lib_files_status)
                                               (lambda (follow-links) (lambda (path) ((hydra_overlay_scheme_lib_files_status follow-links) path)))
                                               #f bool fp (eff (tc-either ferr fstat))))
            (cons (prim-name def:hydra_core_lib_files_write_file) (prim2 (prim-name def:hydra_core_lib_files_write_file)
                                               (lambda (path) (lambda (contents) ((hydra_overlay_scheme_lib_files_write_file path) contents)))
                                               #f fp bin (eff (tc-either ferr unit))))))))

    ;; ============================================================================
    ;; System (#498)
    ;; ============================================================================

    (define (register-system)
      (let (
            (cmd (tc-named "hydra.core.system.Command"))
            (serr (tc-named "hydra.core.error.system.SystemError"))
            (pres (tc-named "hydra.core.system.ProcessResult"))
            (scode (tc-named "hydra.core.system.StatusCode"))
            (tspec (tc-named "hydra.core.time.Timespec"))
            (envvar (tc-named "hydra.core.system.EnvironmentVariable"))
            (fp (tc-named "hydra.core.file.FilePath"))
            (str (tc-string))
            (bin (tc-binary))
            (unit (tc-unit)))
        (let ((eff (lambda (c) (tc-effect c))))
          (list
            (cons (prim-name def:hydra_core_lib_system_execute) (prim1 (prim-name def:hydra_core_lib_system_execute)
                                               hydra_overlay_scheme_lib_system_execute
                                               #f cmd (eff (tc-either serr pres))))
            (cons (prim-name def:hydra_core_lib_system_exit) (prim1 (prim-name def:hydra_core_lib_system_exit)
                                               hydra_overlay_scheme_lib_system_exit
                                               #f scode (eff unit)))
            (cons (prim-name def:hydra_core_lib_system_get_environment) (prim0 (prim-name def:hydra_core_lib_system_get_environment)
                                               hydra_overlay_scheme_lib_system_get_environment
                                               #f (eff (tc-map envvar str))))
            (cons (prim-name def:hydra_core_lib_system_get_environment_variable) (prim1 (prim-name def:hydra_core_lib_system_get_environment_variable)
                                               hydra_overlay_scheme_lib_system_get_environment_variable
                                               #f envvar (eff (tc-optional str))))
            (cons (prim-name def:hydra_core_lib_system_get_time) (prim0 (prim-name def:hydra_core_lib_system_get_time)
                                               hydra_overlay_scheme_lib_system_get_time
                                               #f (eff tspec)))
            (cons (prim-name def:hydra_core_lib_system_get_working_directory) (prim0 (prim-name def:hydra_core_lib_system_get_working_directory)
                                               hydra_overlay_scheme_lib_system_get_working_directory
                                               #f (eff (tc-either serr fp))))
            (cons (prim-name def:hydra_core_lib_system_read_stdin) (prim0 (prim-name def:hydra_core_lib_system_read_stdin)
                                               hydra_overlay_scheme_lib_system_read_stdin
                                               #f (eff (tc-either serr bin))))
            (cons (prim-name def:hydra_core_lib_system_write_stderr) (prim1 (prim-name def:hydra_core_lib_system_write_stderr)
                                               hydra_overlay_scheme_lib_system_write_stderr
                                               #f bin (eff (tc-either serr unit))))
            (cons (prim-name def:hydra_core_lib_system_write_stdout) (prim1 (prim-name def:hydra_core_lib_system_write_stdout)
                                               hydra_overlay_scheme_lib_system_write_stdout
                                               #f bin (eff (tc-either serr unit))))))))

    ;; ============================================================================
    ;; Lists
    ;; ============================================================================

    (define (register-lists)
      (let (
            (a (tc-variable "a"))
            (b (tc-variable "b"))
            (c (tc-variable "c"))
            ;; compared values carry their order key (#848)
            (ao (tc-ordered "a"))
            (bo (tc-ordered "b"))
            (ord-a (list (list "a" (make-hydra_core_model_type_variable_constraints (constraints "ordering")))))
            (eq-a  (list (list "a" (make-hydra_core_model_type_variable_constraints (constraints "equality"))))))
        (list
          (cons (prim-name def:hydra_core_lib_lists_apply)      (prim2 (prim-name def:hydra_core_lib_lists_apply)
                                                 hydra_overlay_scheme_lib_lists_apply
                                                 #f (tc-list (fun a b)) (tc-list a) (tc-list b)))
          (cons (prim-name def:hydra_core_lib_lists_bind)       (prim2 (prim-name def:hydra_core_lib_lists_bind)
                                                 hydra_overlay_scheme_lib_lists_bind
                                                 #f (tc-list a) (fun a (tc-list b)) (tc-list b)))
          (cons (prim-name def:hydra_core_lib_lists_concat)     (prim1 (prim-name def:hydra_core_lib_lists_concat)     hydra_overlay_scheme_lib_lists_concat     #f (tc-list (tc-list a)) (tc-list a)))
          (cons (prim-name def:hydra_core_lib_lists_concat2)    (prim2 (prim-name def:hydra_core_lib_lists_concat2)
                                                 hydra_overlay_scheme_lib_lists_concat2
                                                 #f (tc-list a) (tc-list a) (tc-list a)))
          (cons (prim-name def:hydra_core_lib_lists_cons)       (prim2 (prim-name def:hydra_core_lib_lists_cons)
                                                 hydra_overlay_scheme_lib_lists_cons
                                                 #f a (tc-list a) (tc-list a)))
          (cons (prim-name def:hydra_core_lib_lists_drop)       (prim2 (prim-name def:hydra_core_lib_lists_drop)
                                                 hydra_overlay_scheme_lib_lists_drop
                                                 #f (tc-int32) (tc-list a) (tc-list a)))
          (cons (prim-name def:hydra_core_lib_lists_drop_while)  (prim2 (prim-name def:hydra_core_lib_lists_drop_while)
                                                 hydra_overlay_scheme_lib_lists_drop_while
                                                 #f (fun a (tc-boolean)) (tc-list a) (tc-list a)))
          (cons (prim-name def:hydra_core_lib_lists_member)       (prim2 (prim-name def:hydra_core_lib_lists_member)
                                                 hydra_overlay_scheme_lib_lists_member
                                                 #f ao (tc-list ao) (tc-boolean) eq-a))
          (cons (prim-name def:hydra_core_lib_lists_filter)     (prim2 (prim-name def:hydra_core_lib_lists_filter)
                                                 hydra_overlay_scheme_lib_lists_filter
                                                 #f (fun a (tc-boolean)) (tc-list a) (tc-list a)))
          (cons (prim-name def:hydra_core_lib_lists_find)       (prim2 (prim-name def:hydra_core_lib_lists_find)
                                                 hydra_overlay_scheme_lib_lists_find
                                                 #f (fun a (tc-boolean)) (tc-list a) (tc-optional a)))
          (cons (prim-name def:hydra_core_lib_lists_foldl)      (prim3 (prim-name def:hydra_core_lib_lists_foldl)
                                                 (lambda (f)
                                                   (lambda (init)
                                                     (lambda (xs)
                                                       (((hydra_overlay_scheme_lib_lists_foldl
                                                           (lambda (acc) (lambda (el) ((f acc) el))))
                                                         init) xs))))
                                                 #f (fun b (fun a b)) b (tc-list a) b))
          (cons (prim-name def:hydra_core_lib_lists_foldr)      (prim3 (prim-name def:hydra_core_lib_lists_foldr)
                                                 (lambda (f)
                                                   (lambda (init)
                                                     (lambda (xs)
                                                       (((hydra_overlay_scheme_lib_lists_foldr
                                                           (lambda (el) (lambda (acc) ((f el) acc))))
                                                         init) xs))))
                                                 #f (fun a (fun b b)) b (tc-list a) b))
          (cons (prim-name def:hydra_core_lib_lists_group)      (prim1 (prim-name def:hydra_core_lib_lists_group)      hydra_overlay_scheme_lib_lists_group      #f (tc-list ao) (tc-list (tc-list ao)) eq-a))
          (cons (prim-name def:hydra_core_lib_lists_join) (prim2 (prim-name def:hydra_core_lib_lists_join)
                                                  hydra_overlay_scheme_lib_lists_join
                                                  #f (tc-list a) (tc-list (tc-list a)) (tc-list a)))
          (cons (prim-name def:hydra_core_lib_lists_intersperse) (prim2 (prim-name def:hydra_core_lib_lists_intersperse)
                                                  hydra_overlay_scheme_lib_lists_intersperse
                                                  #f a (tc-list a) (tc-list a)))
          (cons (prim-name def:hydra_core_lib_lists_length)     (prim1 (prim-name def:hydra_core_lib_lists_length)     hydra_overlay_scheme_lib_lists_length     #f (tc-list a) (tc-int32)))
          (cons (prim-name def:hydra_core_lib_lists_map)        (prim2 (prim-name def:hydra_core_lib_lists_map)
                                                 hydra_overlay_scheme_lib_lists_map
                                                 #f (fun a b) (tc-list a) (tc-list b)))
          (cons (prim-name def:hydra_core_lib_lists_at)    (prim2 (prim-name def:hydra_core_lib_lists_at)    hydra_overlay_scheme_lib_lists_at   #f (tc-int32) (tc-list a) (tc-optional a)))
          (cons (prim-name def:hydra_core_lib_lists_head)  (prim1 (prim-name def:hydra_core_lib_lists_head)  hydra_overlay_scheme_lib_lists_head #f (tc-list a) (tc-optional a)))
          (cons (prim-name def:hydra_core_lib_lists_init)  (prim1 (prim-name def:hydra_core_lib_lists_init)  hydra_overlay_scheme_lib_lists_init #f (tc-list a) (tc-optional (tc-list a))))
          (cons (prim-name def:hydra_core_lib_lists_last)  (prim1 (prim-name def:hydra_core_lib_lists_last)  hydra_overlay_scheme_lib_lists_last #f (tc-list a) (tc-optional a)))
          (cons (prim-name def:hydra_core_lib_lists_tail)  (prim1 (prim-name def:hydra_core_lib_lists_tail)  hydra_overlay_scheme_lib_lists_tail #f (tc-list a) (tc-optional (tc-list a))))
          (cons (prim-name def:hydra_core_lib_lists_distinct)        (prim1 (prim-name def:hydra_core_lib_lists_distinct)        hydra_overlay_scheme_lib_lists_distinct        #f (tc-list ao) (tc-list ao) eq-a))
          (cons (prim-name def:hydra_core_lib_lists_is_empty)       (prim1 (prim-name def:hydra_core_lib_lists_is_empty)       hydra_overlay_scheme_lib_lists_is_empty       #f (tc-list a) (tc-boolean)))
          (cons (prim-name def:hydra_core_lib_lists_partition)   (prim2 (prim-name def:hydra_core_lib_lists_partition)
                                                  hydra_overlay_scheme_lib_lists_partition
                                                  #f (fun a (tc-boolean)) (tc-list a) (tc-pair (tc-list a) (tc-list a))))
          (cons (prim-name def:hydra_core_lib_lists_replicate)  (prim2 (prim-name def:hydra_core_lib_lists_replicate)
                                                 hydra_overlay_scheme_lib_lists_replicate
                                                 #f (tc-int32) a (tc-list a)))
          (cons (prim-name def:hydra_core_lib_lists_reverse)    (prim1 (prim-name def:hydra_core_lib_lists_reverse)    hydra_overlay_scheme_lib_lists_reverse    #f (tc-list a) (tc-list a)))
          (cons (prim-name def:hydra_core_lib_lists_singleton)  (prim1 (prim-name def:hydra_core_lib_lists_singleton)  hydra_overlay_scheme_lib_lists_singleton  #f a (tc-list a)))
          (cons (prim-name def:hydra_core_lib_lists_sort)       (prim1 (prim-name def:hydra_core_lib_lists_sort)       hydra_overlay_scheme_lib_lists_sort       #f (tc-list ao) (tc-list ao) ord-a))
          (cons (prim-name def:hydra_core_lib_lists_sort_by)     (prim2 (prim-name def:hydra_core_lib_lists_sort_by)
                                                 hydra_overlay_scheme_lib_lists_sort_by
                                                 #f (fun a bo) (tc-list a) (tc-list a)))
          (cons (prim-name def:hydra_core_lib_lists_span)       (prim2 (prim-name def:hydra_core_lib_lists_span)
                                                 hydra_overlay_scheme_lib_lists_span
                                                 #f (fun a (tc-boolean)) (tc-list a) (tc-pair (tc-list a) (tc-list a))))
          (cons (prim-name def:hydra_core_lib_lists_take)       (prim2 (prim-name def:hydra_core_lib_lists_take)
                                                 hydra_overlay_scheme_lib_lists_take
                                                 #f (tc-int32) (tc-list a) (tc-list a)))
          (cons (prim-name def:hydra_core_lib_lists_transpose)  (prim1 (prim-name def:hydra_core_lib_lists_transpose)  hydra_overlay_scheme_lib_lists_transpose  #f (tc-list (tc-list a)) (tc-list (tc-list a))))
          (cons (prim-name def:hydra_core_lib_lists_uncons)     (prim1 (prim-name def:hydra_core_lib_lists_uncons)     hydra_overlay_scheme_lib_lists_uncons     #f (tc-list a) (tc-optional (tc-pair a (tc-list a)))))
          (cons (prim-name def:hydra_core_lib_lists_zip)        (prim2 (prim-name def:hydra_core_lib_lists_zip)
                                                 hydra_overlay_scheme_lib_lists_zip
                                                 #f (tc-list a) (tc-list b) (tc-list (tc-pair a b))))
          (cons (prim-name def:hydra_core_lib_lists_zip_with)    (prim3 (prim-name def:hydra_core_lib_lists_zip_with)
                                                 (lambda (f)
                                                   (lambda (xs)
                                                     (lambda (ys)
                                                       (((hydra_overlay_scheme_lib_lists_zip_with
                                                           (lambda (a) (lambda (b) ((f a) b))))
                                                         xs) ys))))
                                                 #f (fun a (fun b c)) (tc-list a) (tc-list b) (tc-list c))))))

    ;; ============================================================================
    ;; Logic
    ;; ============================================================================

    (define (register-logic)
      (let (
            (a (tc-variable "a")))
        (list
          (cons (prim-name def:hydra_core_lib_logic_and)    (with-default-implementation (lazy-args '(1) (prim2 (prim-name def:hydra_core_lib_logic_and)
                                            hydra_overlay_scheme_lib_logic_and
                                            #f (tc-boolean) (tc-boolean) (tc-boolean)))))
          (cons (prim-name def:hydra_core_lib_logic_if_else) (lazy-args '(1 2) (prim3 (prim-name def:hydra_core_lib_logic_if_else)
                                            hydra_overlay_scheme_lib_logic_if_else
                                            #f (tc-boolean) a a a)))
          (cons (prim-name def:hydra_core_lib_logic_not)    (prim1 (prim-name def:hydra_core_lib_logic_not)    hydra_overlay_scheme_lib_logic_not #f (tc-boolean) (tc-boolean)))
          (cons (prim-name def:hydra_core_lib_logic_or)     (with-default-implementation (lazy-args '(1) (prim2 (prim-name def:hydra_core_lib_logic_or)
                                            hydra_overlay_scheme_lib_logic_or
                                            #f (tc-boolean) (tc-boolean) (tc-boolean))))))))

    ;; ============================================================================
    ;; Maps
    ;; ============================================================================

    (define (register-maps)
      (let (
            ;; map keys carry their order key and are stored without annotations (#848)
            (k  (tc-ordered-key "k"))
            (k1 (tc-ordered-key "k1"))
            (k2 (tc-ordered-key "k2"))
            (v  (tc-variable "v"))
            (v1 (tc-variable "v1"))
            (v2 (tc-variable "v2"))
            (ord-k (list (list "k" (make-hydra_core_model_type_variable_constraints (constraints "ordering")))))
            (ord-k1k2 (list (list "k1" (make-hydra_core_model_type_variable_constraints (constraints "ordering")))
                            (list "k2" (make-hydra_core_model_type_variable_constraints (constraints "ordering"))))))
        (let ((map-kv (tc-map k v)))
          (list
            (cons (prim-name def:hydra_core_lib_maps_alter)          (prim3 (prim-name def:hydra_core_lib_maps_alter)
                                                      hydra_overlay_scheme_lib_maps_alter
                                                      #f (fun (tc-optional v) (tc-optional v)) k map-kv map-kv ord-k))
            (cons (prim-name def:hydra_core_lib_maps_bimap)          (prim3 (prim-name def:hydra_core_lib_maps_bimap)
                                                      hydra_overlay_scheme_lib_maps_bimap
                                                      #f (fun k1 k2) (fun v1 v2) (tc-map k1 v1) (tc-map k2 v2) ord-k1k2))
            (cons (prim-name def:hydra_core_lib_maps_delete)         (prim2 (prim-name def:hydra_core_lib_maps_delete)
                                                      hydra_overlay_scheme_lib_maps_delete
                                                      #f k map-kv map-kv ord-k))
            (cons (prim-name def:hydra_core_lib_maps_elems)          (prim1 (prim-name def:hydra_core_lib_maps_elems)  hydra_overlay_scheme_lib_maps_elems  #f map-kv (tc-list v) ord-k))
            (cons (prim-name def:hydra_core_lib_maps_empty)          (prim0 (prim-name def:hydra_core_lib_maps_empty)  (lambda () hydra_overlay_scheme_lib_maps_empty)  #f map-kv ord-k))
            (cons (prim-name def:hydra_core_lib_maps_filter)         (prim2 (prim-name def:hydra_core_lib_maps_filter)
                                                      hydra_overlay_scheme_lib_maps_filter
                                                      #f (fun v (tc-boolean)) map-kv map-kv ord-k))
            (cons (prim-name def:hydra_core_lib_maps_filter_with_key)  (prim2 (prim-name def:hydra_core_lib_maps_filter_with_key)
                                                      hydra_overlay_scheme_lib_maps_filter_with_key
                                                      #f (fun k (fun v (tc-boolean))) map-kv map-kv ord-k))
            (cons (prim-name def:hydra_core_lib_maps_find_with_default) (lazy-args '(0) (prim3 (prim-name def:hydra_core_lib_maps_find_with_default)
                                                       hydra_overlay_scheme_lib_maps_find_with_default
                                                       #f v k map-kv v ord-k)))
            (cons (prim-name def:hydra_core_lib_maps_from_list)       (prim1 (prim-name def:hydra_core_lib_maps_from_list) hydra_overlay_scheme_lib_maps_from_list #f (tc-list (tc-pair k v)) map-kv ord-k))
            (cons (prim-name def:hydra_core_lib_maps_insert)         (prim3 (prim-name def:hydra_core_lib_maps_insert)
                                                      hydra_overlay_scheme_lib_maps_insert
                                                      #f k v map-kv map-kv ord-k))
            (cons (prim-name def:hydra_core_lib_maps_keys)           (prim1 (prim-name def:hydra_core_lib_maps_keys)   hydra_overlay_scheme_lib_maps_keys   #f map-kv (tc-list k) ord-k))
            (cons (prim-name def:hydra_core_lib_maps_lookup)         (prim2 (prim-name def:hydra_core_lib_maps_lookup)
                                                      hydra_overlay_scheme_lib_maps_lookup
                                                      #f k map-kv (tc-optional v) ord-k))
            (cons (prim-name def:hydra_core_lib_maps_map)            (prim2 (prim-name def:hydra_core_lib_maps_map)
                                                      hydra_overlay_scheme_lib_maps_map
                                                      #f (fun v1 v2) (tc-map k v1) (tc-map k v2) ord-k))
            (cons (prim-name def:hydra_core_lib_maps_map_keys)        (prim2 (prim-name def:hydra_core_lib_maps_map_keys)
                                                      hydra_overlay_scheme_lib_maps_map_keys
                                                      #f (fun k1 k2) (tc-map k1 v) (tc-map k2 v) ord-k1k2))
            (cons (prim-name def:hydra_core_lib_maps_member)         (prim2 (prim-name def:hydra_core_lib_maps_member)
                                                      hydra_overlay_scheme_lib_maps_member
                                                      #f k map-kv (tc-boolean) ord-k))
            (cons (prim-name def:hydra_core_lib_maps_is_empty)           (prim1 (prim-name def:hydra_core_lib_maps_is_empty)   hydra_overlay_scheme_lib_maps_is_empty   #f map-kv (tc-boolean) ord-k))
            (cons (prim-name def:hydra_core_lib_maps_singleton)      (prim2 (prim-name def:hydra_core_lib_maps_singleton)
                                                      hydra_overlay_scheme_lib_maps_singleton
                                                      #f k v map-kv ord-k))
            (cons (prim-name def:hydra_core_lib_maps_size)           (prim1 (prim-name def:hydra_core_lib_maps_size)   hydra_overlay_scheme_lib_maps_size   #f map-kv (tc-int32) ord-k))
            (cons (prim-name def:hydra_core_lib_maps_to_list)         (prim1 (prim-name def:hydra_core_lib_maps_to_list) hydra_overlay_scheme_lib_maps_to_list #f map-kv (tc-list (tc-pair k v)) ord-k))
            (cons (prim-name def:hydra_core_lib_maps_union)          (prim2 (prim-name def:hydra_core_lib_maps_union)
                                                      hydra_overlay_scheme_lib_maps_union
                                                      #f map-kv map-kv map-kv ord-k))
            (cons (prim-name def:hydra_core_lib_maps_unions)         (prim1 (prim-name def:hydra_core_lib_maps_unions)
                                                      hydra_overlay_scheme_lib_maps_unions
                                                      #f (tc-list map-kv) map-kv ord-k))
            (cons (prim-name def:hydra_core_lib_maps_intersection)   (prim2 (prim-name def:hydra_core_lib_maps_intersection)
                                                      hydra_overlay_scheme_lib_maps_intersection
                                                      #f map-kv map-kv map-kv ord-k))
            (cons (prim-name def:hydra_core_lib_maps_difference)     (prim2 (prim-name def:hydra_core_lib_maps_difference)
                                                      hydra_overlay_scheme_lib_maps_difference
                                                      #f map-kv map-kv map-kv ord-k))))))

    ;; ============================================================================
    ;; Math
    ;; ============================================================================

    (define (register-math)
      (let (
            (i32 (tc-int32))
            (f32 (tc-float32))
            (f64 (tc-float64))
            (bi  (tc-bigint))
            (b   (tc-boolean))
            (x   (tc-variable "x"))
            (numeric-x (list (list "x" (make-hydra_core_model_type_variable_constraints (constraints "numeric")))))
            (integral-x (list (list "x" (make-hydra_core_model_type_variable_constraints (constraints "integral")))))
            (fractional-x (list (list "x" (make-hydra_core_model_type_variable_constraints (constraints "fractional"))))))
        (append
          ;; Constraint-polymorphic ('numeric') primitives
          (list
            (cons (prim-name def:hydra_core_lib_math_abs)    (prim1 (prim-name def:hydra_core_lib_math_abs)    hydra_overlay_scheme_lib_math_abs    #f x x numeric-x))
            (cons (prim-name def:hydra_core_lib_math_add)    (prim2 (prim-name def:hydra_core_lib_math_add)    hydra_overlay_scheme_lib_math_add    #f x x x numeric-x))
            (cons (prim-name def:hydra_core_lib_math_mul)    (prim2 (prim-name def:hydra_core_lib_math_mul)    hydra_overlay_scheme_lib_math_mul    #f x x x numeric-x))
            (cons (prim-name def:hydra_core_lib_math_negate) (prim1 (prim-name def:hydra_core_lib_math_negate) hydra_overlay_scheme_lib_math_negate #f x x numeric-x))
            (cons (prim-name def:hydra_core_lib_math_signum) (prim1 (prim-name def:hydra_core_lib_math_signum) hydra_overlay_scheme_lib_math_signum #f x x numeric-x))
            (cons (prim-name def:hydra_core_lib_math_sub)    (prim2 (prim-name def:hydra_core_lib_math_sub)    hydra_overlay_scheme_lib_math_sub    #f x x x numeric-x))
            (cons (prim-name def:hydra_core_lib_math_range)  (prim2 (prim-name def:hydra_core_lib_math_range)  hydra_overlay_scheme_lib_math_range  #f i32 i32 (tc-list i32))))
          ;; Constraint-polymorphic ('integral') primitives
          (list
            (cons (prim-name def:hydra_core_lib_math_even)   (prim1 (prim-name def:hydra_core_lib_math_even)   hydra_overlay_scheme_lib_math_even   #f x b integral-x))
            (cons (prim-name def:hydra_core_lib_math_odd)    (prim1 (prim-name def:hydra_core_lib_math_odd)    hydra_overlay_scheme_lib_math_odd    #f x b integral-x))
            (cons (prim-name def:hydra_core_lib_math_div)  (prim2 (prim-name def:hydra_core_lib_math_div)  hydra_overlay_scheme_lib_math_div  #f x x (tc-optional x) integral-x))
            (cons (prim-name def:hydra_core_lib_math_mod)  (prim2 (prim-name def:hydra_core_lib_math_mod)  hydra_overlay_scheme_lib_math_mod  #f x x (tc-optional x) integral-x))
            (cons (prim-name def:hydra_core_lib_math_rem)  (prim2 (prim-name def:hydra_core_lib_math_rem)  hydra_overlay_scheme_lib_math_rem  #f x x (tc-optional x) integral-x)))
          ;; Constraint-polymorphic ('fractional') primitives
          (list
            (cons (prim-name def:hydra_core_lib_math_divide) (prim2 (prim-name def:hydra_core_lib_math_divide) hydra_overlay_scheme_lib_math_divide #f x x x fractional-x)))
          (list
            (cons (prim-name def:hydra_core_lib_math_acos)     (prim1 (prim-name def:hydra_core_lib_math_acos)     hydra_overlay_scheme_lib_math_acos     #f f64 f64))
            (cons (prim-name def:hydra_core_lib_math_acosh)    (prim1 (prim-name def:hydra_core_lib_math_acosh)    hydra_overlay_scheme_lib_math_acosh    #f f64 f64))
            (cons (prim-name def:hydra_core_lib_math_add_float64) (prim2 (prim-name def:hydra_core_lib_math_add_float64) hydra_overlay_scheme_lib_math_add_float64 #f f64 f64 f64))
            (cons (prim-name def:hydra_core_lib_math_asin)     (prim1 (prim-name def:hydra_core_lib_math_asin)     hydra_overlay_scheme_lib_math_asin     #f f64 f64))
            (cons (prim-name def:hydra_core_lib_math_asinh)    (prim1 (prim-name def:hydra_core_lib_math_asinh)    hydra_overlay_scheme_lib_math_asinh    #f f64 f64))
            (cons (prim-name def:hydra_core_lib_math_atan)     (prim1 (prim-name def:hydra_core_lib_math_atan)     hydra_overlay_scheme_lib_math_atan     #f f64 f64))
            (cons (prim-name def:hydra_core_lib_math_atan2)    (prim2 (prim-name def:hydra_core_lib_math_atan2)    hydra_overlay_scheme_lib_math_atan2    #f f64 f64 f64))
            (cons (prim-name def:hydra_core_lib_math_atanh)    (prim1 (prim-name def:hydra_core_lib_math_atanh)    hydra_overlay_scheme_lib_math_atanh    #f f64 f64))
            (cons (prim-name def:hydra_core_lib_math_ceiling)  (prim1 (prim-name def:hydra_core_lib_math_ceiling)  hydra_overlay_scheme_lib_math_ceiling  #f f64 f64))
            (cons (prim-name def:hydra_core_lib_math_cos)      (prim1 (prim-name def:hydra_core_lib_math_cos)      hydra_overlay_scheme_lib_math_cos      #f f64 f64))
            (cons (prim-name def:hydra_core_lib_math_cosh)     (prim1 (prim-name def:hydra_core_lib_math_cosh)     hydra_overlay_scheme_lib_math_cosh     #f f64 f64))
            (cons (prim-name def:hydra_core_lib_math_e)        (prim0 (prim-name def:hydra_core_lib_math_e)        (lambda () hydra_overlay_scheme_lib_math_e)        #f f64))
            (cons (prim-name def:hydra_core_lib_math_exp)      (prim1 (prim-name def:hydra_core_lib_math_exp)      hydra_overlay_scheme_lib_math_exp      #f f64 f64))
            (cons (prim-name def:hydra_core_lib_math_floor)    (prim1 (prim-name def:hydra_core_lib_math_floor)    hydra_overlay_scheme_lib_math_floor    #f f64 f64))
            (cons (prim-name def:hydra_core_lib_math_log)      (prim1 (prim-name def:hydra_core_lib_math_log)      hydra_overlay_scheme_lib_math_log      #f f64 f64))
            (cons (prim-name def:hydra_core_lib_math_log_base)  (prim2 (prim-name def:hydra_core_lib_math_log_base)  hydra_overlay_scheme_lib_math_log_base #f f64 f64 f64))
            (cons (prim-name def:hydra_core_lib_math_mul_float64) (prim2 (prim-name def:hydra_core_lib_math_mul_float64) hydra_overlay_scheme_lib_math_mul_float64 #f f64 f64 f64))
            (cons (prim-name def:hydra_core_lib_math_negate_float64) (prim1 (prim-name def:hydra_core_lib_math_negate_float64) hydra_overlay_scheme_lib_math_negate_float64 #f f64 f64))
            (cons (prim-name def:hydra_core_lib_math_pi)       (prim0 (prim-name def:hydra_core_lib_math_pi)       (lambda () hydra_overlay_scheme_lib_math_pi)       #f f64))
            (cons (prim-name def:hydra_core_lib_math_pow)      (prim2 (prim-name def:hydra_core_lib_math_pow)      hydra_overlay_scheme_lib_math_pow      #f f64 f64 f64))
            (cons (prim-name def:hydra_core_lib_math_round)    (prim1 (prim-name def:hydra_core_lib_math_round)    hydra_overlay_scheme_lib_math_round    #f f64 f64))
            (cons (prim-name def:hydra_core_lib_math_round_float32)  (prim2 (prim-name def:hydra_core_lib_math_round_float32)  hydra_overlay_scheme_lib_math_round_float32  #f i32 f32 f32))
            (cons (prim-name def:hydra_core_lib_math_round_float64)  (prim2 (prim-name def:hydra_core_lib_math_round_float64)  hydra_overlay_scheme_lib_math_round_float64  #f i32 f64 f64))
            (cons (prim-name def:hydra_core_lib_math_sin)      (prim1 (prim-name def:hydra_core_lib_math_sin)      hydra_overlay_scheme_lib_math_sin      #f f64 f64))
            (cons (prim-name def:hydra_core_lib_math_sinh)     (prim1 (prim-name def:hydra_core_lib_math_sinh)     hydra_overlay_scheme_lib_math_sinh     #f f64 f64))
            (cons (prim-name def:hydra_core_lib_math_sqrt)     (prim1 (prim-name def:hydra_core_lib_math_sqrt)     hydra_overlay_scheme_lib_math_sqrt     #f f64 f64))
            (cons (prim-name def:hydra_core_lib_math_sub_float64) (prim2 (prim-name def:hydra_core_lib_math_sub_float64) hydra_overlay_scheme_lib_math_sub_float64 #f f64 f64 f64))
            (cons (prim-name def:hydra_core_lib_math_tan)      (prim1 (prim-name def:hydra_core_lib_math_tan)      hydra_overlay_scheme_lib_math_tan      #f f64 f64))
            (cons (prim-name def:hydra_core_lib_math_tanh)     (prim1 (prim-name def:hydra_core_lib_math_tanh)     hydra_overlay_scheme_lib_math_tanh     #f f64 f64))
            (cons (prim-name def:hydra_core_lib_math_truncate) (prim1 (prim-name def:hydra_core_lib_math_truncate) hydra_overlay_scheme_lib_math_truncate #f f64 f64))))))

    ;; ============================================================================
    ;; Maybes
    ;; ============================================================================

    (define (register-optionals)
      (let (
            (a (tc-variable "a"))
            (b (tc-variable "b"))
            (c (tc-variable "c")))
        (list
          (cons (prim-name def:hydra_core_lib_optionals_apply)    (prim2 (prim-name def:hydra_core_lib_optionals_apply)
                                              hydra_overlay_scheme_lib_optionals_apply
                                              #f (tc-optional (fun a b)) (tc-optional a) (tc-optional b)))
          (cons (prim-name def:hydra_core_lib_optionals_bind)     (prim2 (prim-name def:hydra_core_lib_optionals_bind)
                                              hydra_overlay_scheme_lib_optionals_bind
                                              #f (tc-optional a) (fun a (tc-optional b)) (tc-optional b)))
          (cons (prim-name def:hydra_core_lib_optionals_givens)      (prim1 (prim-name def:hydra_core_lib_optionals_givens)      hydra_overlay_scheme_lib_optionals_givens      #f (tc-list (tc-optional a)) (tc-list a)))
          (cons (prim-name def:hydra_core_lib_optionals_compose)  (prim3 (prim-name def:hydra_core_lib_optionals_compose)
                                              hydra_overlay_scheme_lib_optionals_compose
                                              #f (fun a (tc-optional b)) (fun b (tc-optional c)) a (tc-optional c)))
          (cons (prim-name def:hydra_core_lib_optionals_with_default) (lazy-args '(0) (prim2 (prim-name def:hydra_core_lib_optionals_with_default)
                                               hydra_overlay_scheme_lib_optionals_with_default
                                               #f a (tc-optional a) a)))
          (cons (prim-name def:hydra_core_lib_optionals_is_given)    (prim1 (prim-name def:hydra_core_lib_optionals_is_given)    hydra_overlay_scheme_lib_optionals_is_given    #f (tc-optional a) (tc-boolean)))
          (cons (prim-name def:hydra_core_lib_optionals_is_none) (prim1 (prim-name def:hydra_core_lib_optionals_is_none) hydra_overlay_scheme_lib_optionals_is_none #f (tc-optional a) (tc-boolean)))
          (cons (prim-name def:hydra_core_lib_optionals_map)       (prim2 (prim-name def:hydra_core_lib_optionals_map)
                                               hydra_overlay_scheme_lib_optionals_map
                                               #f (fun a b) (tc-optional a) (tc-optional b)))
          (cons (prim-name def:hydra_core_lib_optionals_map_optional)  (prim2 (prim-name def:hydra_core_lib_optionals_map_optional)
                                               hydra_overlay_scheme_lib_optionals_map_optional
                                               #f (fun a (tc-optional b)) (tc-list a) (tc-list b)))
          (cons (prim-name def:hydra_core_lib_optionals_match)    (lazy-args '(1) (prim3 (prim-name def:hydra_core_lib_optionals_match)
                                              hydra_overlay_scheme_lib_optionals_match
                                              #f (tc-optional a) b (fun a b) b)))
          (cons (prim-name def:hydra_core_lib_optionals_given)     (prim1 (prim-name def:hydra_core_lib_optionals_given)     hydra_overlay_scheme_lib_optionals_given     #f a (tc-optional a)))
          (cons (prim-name def:hydra_core_lib_optionals_to_list)    (prim1 (prim-name def:hydra_core_lib_optionals_to_list)    hydra_overlay_scheme_lib_optionals_to_list   #f (tc-optional a) (tc-list a))))))

    ;; ============================================================================
    ;; Pairs
    ;; ============================================================================

    (define (register-pairs)
      (let (
            (a (tc-variable "a"))
            (b (tc-variable "b"))
            (c (tc-variable "c"))
            (d (tc-variable "d")))
        (list
          (cons (prim-name def:hydra_core_lib_pairs_bimap)  (prim3 (prim-name def:hydra_core_lib_pairs_bimap)
                                            hydra_overlay_scheme_lib_pairs_bimap
                                            #f (fun a c) (fun b d) (tc-pair a b) (tc-pair c d)))
          (cons (prim-name def:hydra_core_lib_pairs_first)  (prim1 (prim-name def:hydra_core_lib_pairs_first)  hydra_overlay_scheme_lib_pairs_first  #f (tc-pair a b) a))
          (cons (prim-name def:hydra_core_lib_pairs_pair)   (prim2 (prim-name def:hydra_core_lib_pairs_pair)
                                            hydra_overlay_scheme_lib_pairs_pair
                                            #f a b (tc-pair a b)))
          (cons (prim-name def:hydra_core_lib_pairs_second) (prim1 (prim-name def:hydra_core_lib_pairs_second) hydra_overlay_scheme_lib_pairs_second #f (tc-pair a b) b)))))

    ;; ============================================================================
    ;; Sets
    ;; ============================================================================

    (define (register-sets)
      (let (
            ;; set elements carry their order key and are stored without annotations (#848)
            (a (tc-ordered-key "a"))
            (b (tc-ordered-key "b"))
            (ord-a (list (list "a" (make-hydra_core_model_type_variable_constraints (constraints "ordering")))))
            (ord-ab (list (list "a" (make-hydra_core_model_type_variable_constraints (constraints "ordering")))
                          (list "b" (make-hydra_core_model_type_variable_constraints (constraints "ordering"))))))
        (list
          (cons (prim-name def:hydra_core_lib_sets_delete)       (prim2 (prim-name def:hydra_core_lib_sets_delete)
                                                  hydra_overlay_scheme_lib_sets_delete
                                                  #f a (tc-set a) (tc-set a) ord-a))
          (cons (prim-name def:hydra_core_lib_sets_difference)   (prim2 (prim-name def:hydra_core_lib_sets_difference)
                                                  hydra_overlay_scheme_lib_sets_difference
                                                  #f (tc-set a) (tc-set a) (tc-set a) ord-a))
          (cons (prim-name def:hydra_core_lib_sets_empty)        (prim0 (prim-name def:hydra_core_lib_sets_empty)   (lambda () hydra_overlay_scheme_lib_sets_empty)   #f (tc-set a) ord-a))
          (cons (prim-name def:hydra_core_lib_sets_from_list)     (prim1 (prim-name def:hydra_core_lib_sets_from_list) hydra_overlay_scheme_lib_sets_from_list #f (tc-list a) (tc-set a) ord-a))
          (cons (prim-name def:hydra_core_lib_sets_insert)       (prim2 (prim-name def:hydra_core_lib_sets_insert)
                                                  hydra_overlay_scheme_lib_sets_insert
                                                  #f a (tc-set a) (tc-set a) ord-a))
          (cons (prim-name def:hydra_core_lib_sets_intersection) (prim2 (prim-name def:hydra_core_lib_sets_intersection)
                                                  hydra_overlay_scheme_lib_sets_intersection
                                                  #f (tc-set a) (tc-set a) (tc-set a) ord-a))
          (cons (prim-name def:hydra_core_lib_sets_map)          (prim2 (prim-name def:hydra_core_lib_sets_map)
                                                  hydra_overlay_scheme_lib_sets_map
                                                  #f (fun a b) (tc-set a) (tc-set b) ord-ab))
          (cons (prim-name def:hydra_core_lib_sets_member)       (prim2 (prim-name def:hydra_core_lib_sets_member)
                                                  hydra_overlay_scheme_lib_sets_member
                                                  #f a (tc-set a) (tc-boolean) ord-a))
          (cons (prim-name def:hydra_core_lib_sets_is_empty)         (prim1 (prim-name def:hydra_core_lib_sets_is_empty)     hydra_overlay_scheme_lib_sets_is_empty     #f (tc-set a) (tc-boolean) ord-a))
          (cons (prim-name def:hydra_core_lib_sets_singleton)    (prim1 (prim-name def:hydra_core_lib_sets_singleton) hydra_overlay_scheme_lib_sets_singleton #f a (tc-set a) ord-a))
          (cons (prim-name def:hydra_core_lib_sets_size)         (prim1 (prim-name def:hydra_core_lib_sets_size)     hydra_overlay_scheme_lib_sets_size     #f (tc-set a) (tc-int32) ord-a))
          (cons (prim-name def:hydra_core_lib_sets_to_list)       (prim1 (prim-name def:hydra_core_lib_sets_to_list)   hydra_overlay_scheme_lib_sets_to_list  #f (tc-set a) (tc-list a) ord-a))
          (cons (prim-name def:hydra_core_lib_sets_union)        (prim2 (prim-name def:hydra_core_lib_sets_union)
                                                  hydra_overlay_scheme_lib_sets_union
                                                  #f (tc-set a) (tc-set a) (tc-set a) ord-a))
          (cons (prim-name def:hydra_core_lib_sets_unions)       (prim1 (prim-name def:hydra_core_lib_sets_unions)   hydra_overlay_scheme_lib_sets_unions   #f (tc-list (tc-set a)) (tc-set a) ord-a)))))

    ;; ============================================================================
    ;; Strings
    ;; ============================================================================

    (define (register-strings)
      (let (
            (s (tc-string))
            (i (tc-int32))
            (b (tc-boolean)))
        (list
          (cons (prim-name def:hydra_core_lib_strings_concat)         (prim1 (prim-name def:hydra_core_lib_strings_concat)         hydra_overlay_scheme_lib_strings_concat         #f (tc-list s) s))
          (cons (prim-name def:hydra_core_lib_strings_concat2)        (prim2 (prim-name def:hydra_core_lib_strings_concat2)
                                                  hydra_overlay_scheme_lib_strings_concat2
                                                  #f s s s))
          (cons (prim-name def:hydra_core_lib_strings_from_list)    (prim1 (prim-name def:hydra_core_lib_strings_from_list)    hydra_overlay_scheme_lib_strings_from_list    #f (tc-list i) s))
          (cons (prim-name def:hydra_core_lib_strings_join) (prim2 (prim-name def:hydra_core_lib_strings_join)
                                                  hydra_overlay_scheme_lib_strings_join
                                                  #f s (tc-list s) s))
          (cons (prim-name def:hydra_core_lib_strings_length)      (prim1 (prim-name def:hydra_core_lib_strings_length)      hydra_overlay_scheme_lib_strings_length      #f s i))
          (cons (prim-name def:hydra_core_lib_strings_char_at) (prim2 (prim-name def:hydra_core_lib_strings_char_at) hydra_overlay_scheme_lib_strings_char_at #f i s (tc-optional i)))
          (cons (prim-name def:hydra_core_lib_strings_is_empty)        (prim1 (prim-name def:hydra_core_lib_strings_is_empty)        hydra_overlay_scheme_lib_strings_is_empty        #f s b))
          (cons (prim-name def:hydra_core_lib_strings_split_on)     (prim2 (prim-name def:hydra_core_lib_strings_split_on)
                                                  hydra_overlay_scheme_lib_strings_split_on
                                                  #f s s (tc-list s)))
          (cons (prim-name def:hydra_core_lib_strings_to_list)      (prim1 (prim-name def:hydra_core_lib_strings_to_list)      hydra_overlay_scheme_lib_strings_to_list     #f s (tc-list i)))
          (cons (prim-name def:hydra_core_lib_strings_to_lower)     (prim1 (prim-name def:hydra_core_lib_strings_to_lower)     hydra_overlay_scheme_lib_strings_to_lower    #f s s))
          (cons (prim-name def:hydra_core_lib_strings_to_upper)     (prim1 (prim-name def:hydra_core_lib_strings_to_upper)     hydra_overlay_scheme_lib_strings_to_upper    #f s s)))))

    ;; ============================================================================
    ;; Text (#494)
    ;; ============================================================================
    ;;
    ;; UTF-8 codecs bridging Hydra strings and raw bytes. decodeUtf8 :: binary -> either<string, string>
    ;; (Left message on invalid UTF-8); encodeUtf8 :: string -> binary (total).

    (define (register-hashing)
      (let (
            (s (tc-string))
            (bin (tc-binary)))
        (list
          (cons (prim-name def:hydra_core_lib_hashing_sha256) (prim1 (prim-name def:hydra_core_lib_hashing_sha256)
                                             hydra_overlay_scheme_lib_hashing_sha256
                                             #f bin bin))
          (cons (prim-name def:hydra_core_lib_hashing_sha256_hex) (prim1 (prim-name def:hydra_core_lib_hashing_sha256_hex)
                                             hydra_overlay_scheme_lib_hashing_sha256_hex
                                             #f bin s)))))

    (define (register-text)
      (let (
            (s (tc-string))
            (bin (tc-binary)))
        (list
          (cons (prim-name def:hydra_core_lib_text_decode_utf8) (prim1 (prim-name def:hydra_core_lib_text_decode_utf8)
                                             hydra_overlay_scheme_lib_text_decode_utf8
                                             #f bin (tc-either s s)))
          (cons (prim-name def:hydra_core_lib_text_encode_utf8) (prim1 (prim-name def:hydra_core_lib_text_encode_utf8)
                                             hydra_overlay_scheme_lib_text_encode_utf8
                                             #f s bin)))))

    ;; ============================================================================
    ;; Literals
    ;; ============================================================================

    (define (register-literals)
      (let (
            (bi  (tc-bigint))
            (dec (tc-decimal))
            (f32 (tc-float32))
            (f64 (tc-float64))
            (i8  (tc-int8))
            (i16 (tc-int16))
            (i32 (tc-int32))
            (i64 (tc-int64))
            (u8  (tc-uint8))
            (u16 (tc-uint16))
            (u32 (tc-uint32))
            (u64 (tc-uint64))
            (s   (tc-string))
            (b   (tc-boolean))
            (bin (tc-binary)))
        (append
          (list
            (cons (prim-name def:hydra_core_lib_literals_bigint_to_decimal)    (prim1 (prim-name def:hydra_core_lib_literals_bigint_to_decimal)    hydra_overlay_scheme_lib_literals_bigint_to_decimal    #f bi dec))
            (cons (prim-name def:hydra_core_lib_literals_bigint_to_int8)       (prim1 (prim-name def:hydra_core_lib_literals_bigint_to_int8)       hydra_overlay_scheme_lib_literals_bigint_to_int8       #f bi i8))
            (cons (prim-name def:hydra_core_lib_literals_bigint_to_int16)      (prim1 (prim-name def:hydra_core_lib_literals_bigint_to_int16)      hydra_overlay_scheme_lib_literals_bigint_to_int16      #f bi i16))
            (cons (prim-name def:hydra_core_lib_literals_bigint_to_int32)      (prim1 (prim-name def:hydra_core_lib_literals_bigint_to_int32)      hydra_overlay_scheme_lib_literals_bigint_to_int32      #f bi i32))
            (cons (prim-name def:hydra_core_lib_literals_bigint_to_int64)      (prim1 (prim-name def:hydra_core_lib_literals_bigint_to_int64)      hydra_overlay_scheme_lib_literals_bigint_to_int64      #f bi i64))
            (cons (prim-name def:hydra_core_lib_literals_bigint_to_uint8)      (prim1 (prim-name def:hydra_core_lib_literals_bigint_to_uint8)      hydra_overlay_scheme_lib_literals_bigint_to_uint8      #f bi u8))
            (cons (prim-name def:hydra_core_lib_literals_bigint_to_uint16)     (prim1 (prim-name def:hydra_core_lib_literals_bigint_to_uint16)     hydra_overlay_scheme_lib_literals_bigint_to_uint16     #f bi u16))
            (cons (prim-name def:hydra_core_lib_literals_bigint_to_uint32)     (prim1 (prim-name def:hydra_core_lib_literals_bigint_to_uint32)     hydra_overlay_scheme_lib_literals_bigint_to_uint32     #f bi u32))
            (cons (prim-name def:hydra_core_lib_literals_bigint_to_uint64)     (prim1 (prim-name def:hydra_core_lib_literals_bigint_to_uint64)     hydra_overlay_scheme_lib_literals_bigint_to_uint64     #f bi u64))
            (cons (prim-name def:hydra_core_lib_literals_binary_to_bytes)      (prim1 (prim-name def:hydra_core_lib_literals_binary_to_bytes)      hydra_overlay_scheme_lib_literals_binary_to_bytes      #f bin (tc-list i32)))
            (cons (prim-name def:hydra_core_lib_literals_binary_to_base64)     (prim1 (prim-name def:hydra_core_lib_literals_binary_to_base64)     hydra_overlay_scheme_lib_literals_binary_to_base64     #f bin s))
            (cons (prim-name def:hydra_core_lib_literals_decimal_to_bigint)    (prim1 (prim-name def:hydra_core_lib_literals_decimal_to_bigint)    hydra_overlay_scheme_lib_literals_decimal_to_bigint    #f dec bi))
            (cons (prim-name def:hydra_core_lib_literals_decimal_to_float32)   (prim1 (prim-name def:hydra_core_lib_literals_decimal_to_float32)   hydra_overlay_scheme_lib_literals_decimal_to_float32   #f dec f32))
            (cons (prim-name def:hydra_core_lib_literals_decimal_to_float64)   (prim1 (prim-name def:hydra_core_lib_literals_decimal_to_float64)   hydra_overlay_scheme_lib_literals_decimal_to_float64   #f dec f64))
            (cons (prim-name def:hydra_core_lib_literals_float32_to_decimal)   (prim1 (prim-name def:hydra_core_lib_literals_float32_to_decimal)   hydra_overlay_scheme_lib_literals_float32_to_decimal   #f f32 dec))
            (cons (prim-name def:hydra_core_lib_literals_float32_to_float64)   (prim1 (prim-name def:hydra_core_lib_literals_float32_to_float64)   hydra_overlay_scheme_lib_literals_float32_to_float64   #f f32 f64))
            (cons (prim-name def:hydra_core_lib_literals_float64_to_decimal)   (prim1 (prim-name def:hydra_core_lib_literals_float64_to_decimal)   hydra_overlay_scheme_lib_literals_float64_to_decimal   #f f64 dec))
            (cons (prim-name def:hydra_core_lib_literals_float64_to_float32)   (prim1 (prim-name def:hydra_core_lib_literals_float64_to_float32)   hydra_overlay_scheme_lib_literals_float64_to_float32   #f f64 f32))
            (cons (prim-name def:hydra_core_lib_literals_int8_to_bigint)       (prim1 (prim-name def:hydra_core_lib_literals_int8_to_bigint)       hydra_overlay_scheme_lib_literals_int8_to_bigint       #f i8 bi))
            (cons (prim-name def:hydra_core_lib_literals_int16_to_bigint)      (prim1 (prim-name def:hydra_core_lib_literals_int16_to_bigint)      hydra_overlay_scheme_lib_literals_int16_to_bigint      #f i16 bi))
            (cons (prim-name def:hydra_core_lib_literals_int32_to_bigint)      (prim1 (prim-name def:hydra_core_lib_literals_int32_to_bigint)      hydra_overlay_scheme_lib_literals_int32_to_bigint      #f i32 bi))
            (cons (prim-name def:hydra_core_lib_literals_int64_to_bigint)      (prim1 (prim-name def:hydra_core_lib_literals_int64_to_bigint)      hydra_overlay_scheme_lib_literals_int64_to_bigint      #f i64 bi))
            (cons (prim-name def:hydra_core_lib_literals_uint8_to_bigint)      (prim1 (prim-name def:hydra_core_lib_literals_uint8_to_bigint)      hydra_overlay_scheme_lib_literals_uint8_to_bigint      #f u8 bi))
            (cons (prim-name def:hydra_core_lib_literals_uint16_to_bigint)     (prim1 (prim-name def:hydra_core_lib_literals_uint16_to_bigint)     hydra_overlay_scheme_lib_literals_uint16_to_bigint     #f u16 bi))
            (cons (prim-name def:hydra_core_lib_literals_uint32_to_bigint)     (prim1 (prim-name def:hydra_core_lib_literals_uint32_to_bigint)     hydra_overlay_scheme_lib_literals_uint32_to_bigint     #f u32 bi))
            (cons (prim-name def:hydra_core_lib_literals_uint64_to_bigint)     (prim1 (prim-name def:hydra_core_lib_literals_uint64_to_bigint)     hydra_overlay_scheme_lib_literals_uint64_to_bigint     #f u64 bi))
            (cons (prim-name def:hydra_core_lib_literals_base64_to_binary)     (prim1 (prim-name def:hydra_core_lib_literals_base64_to_binary)     hydra_overlay_scheme_lib_literals_base64_to_binary     #f s bin)))
          (list
            (cons (prim-name def:hydra_core_lib_literals_parse_bigint)   (prim1 (prim-name def:hydra_core_lib_literals_parse_bigint)   hydra_overlay_scheme_lib_literals_parse_bigint   #f s (tc-optional bi)))
            (cons (prim-name def:hydra_core_lib_literals_parse_boolean)  (prim1 (prim-name def:hydra_core_lib_literals_parse_boolean)  hydra_overlay_scheme_lib_literals_parse_boolean  #f s (tc-optional b)))
            (cons (prim-name def:hydra_core_lib_literals_parse_decimal)  (prim1 (prim-name def:hydra_core_lib_literals_parse_decimal)  hydra_overlay_scheme_lib_literals_parse_decimal  #f s (tc-optional dec)))
            (cons (prim-name def:hydra_core_lib_literals_parse_float32)  (prim1 (prim-name def:hydra_core_lib_literals_parse_float32)  hydra_overlay_scheme_lib_literals_parse_float32  #f s (tc-optional f32)))
            (cons (prim-name def:hydra_core_lib_literals_parse_float64)  (prim1 (prim-name def:hydra_core_lib_literals_parse_float64)  hydra_overlay_scheme_lib_literals_parse_float64  #f s (tc-optional f64)))
            (cons (prim-name def:hydra_core_lib_literals_parse_int8)     (prim1 (prim-name def:hydra_core_lib_literals_parse_int8)     hydra_overlay_scheme_lib_literals_parse_int8     #f s (tc-optional i8)))
            (cons (prim-name def:hydra_core_lib_literals_parse_int16)    (prim1 (prim-name def:hydra_core_lib_literals_parse_int16)    hydra_overlay_scheme_lib_literals_parse_int16    #f s (tc-optional i16)))
            (cons (prim-name def:hydra_core_lib_literals_parse_int32)    (prim1 (prim-name def:hydra_core_lib_literals_parse_int32)    hydra_overlay_scheme_lib_literals_parse_int32    #f s (tc-optional i32)))
            (cons (prim-name def:hydra_core_lib_literals_parse_int64)    (prim1 (prim-name def:hydra_core_lib_literals_parse_int64)    hydra_overlay_scheme_lib_literals_parse_int64    #f s (tc-optional i64)))
            (cons (prim-name def:hydra_core_lib_literals_parse_string)   (prim1 (prim-name def:hydra_core_lib_literals_parse_string)   hydra_overlay_scheme_lib_literals_parse_string   #f s (tc-optional s)))
            (cons (prim-name def:hydra_core_lib_literals_parse_uint8)    (prim1 (prim-name def:hydra_core_lib_literals_parse_uint8)    hydra_overlay_scheme_lib_literals_parse_uint8    #f s (tc-optional u8)))
            (cons (prim-name def:hydra_core_lib_literals_parse_uint16)   (prim1 (prim-name def:hydra_core_lib_literals_parse_uint16)   hydra_overlay_scheme_lib_literals_parse_uint16   #f s (tc-optional u16)))
            (cons (prim-name def:hydra_core_lib_literals_parse_uint32)   (prim1 (prim-name def:hydra_core_lib_literals_parse_uint32)   hydra_overlay_scheme_lib_literals_parse_uint32   #f s (tc-optional u32)))
            (cons (prim-name def:hydra_core_lib_literals_parse_uint64)   (prim1 (prim-name def:hydra_core_lib_literals_parse_uint64)   hydra_overlay_scheme_lib_literals_parse_uint64   #f s (tc-optional u64))))
          (list
            (cons (prim-name def:hydra_core_lib_literals_print_bigint)   (prim1 (prim-name def:hydra_core_lib_literals_print_bigint)   hydra_overlay_scheme_lib_literals_print_bigint   #f bi s))
            (cons (prim-name def:hydra_core_lib_literals_print_boolean)  (prim1 (prim-name def:hydra_core_lib_literals_print_boolean)  hydra_overlay_scheme_lib_literals_print_boolean  #f b s))
            (cons (prim-name def:hydra_core_lib_literals_print_decimal)  (prim1 (prim-name def:hydra_core_lib_literals_print_decimal)  hydra_overlay_scheme_lib_literals_print_decimal  #f dec s))
            (cons (prim-name def:hydra_core_lib_literals_print_float32)  (prim1 (prim-name def:hydra_core_lib_literals_print_float32)  hydra_overlay_scheme_lib_literals_print_float32  #f f32 s))
            (cons (prim-name def:hydra_core_lib_literals_print_float64)  (prim1 (prim-name def:hydra_core_lib_literals_print_float64)  hydra_overlay_scheme_lib_literals_print_float64  #f f64 s))
            (cons (prim-name def:hydra_core_lib_literals_print_int8)     (prim1 (prim-name def:hydra_core_lib_literals_print_int8)     hydra_overlay_scheme_lib_literals_print_int8     #f i8 s))
            (cons (prim-name def:hydra_core_lib_literals_print_int16)    (prim1 (prim-name def:hydra_core_lib_literals_print_int16)    hydra_overlay_scheme_lib_literals_print_int16    #f i16 s))
            (cons (prim-name def:hydra_core_lib_literals_print_int32)    (prim1 (prim-name def:hydra_core_lib_literals_print_int32)    hydra_overlay_scheme_lib_literals_print_int32    #f i32 s))
            (cons (prim-name def:hydra_core_lib_literals_print_int64)    (prim1 (prim-name def:hydra_core_lib_literals_print_int64)    hydra_overlay_scheme_lib_literals_print_int64    #f i64 s))
            (cons (prim-name def:hydra_core_lib_literals_print_uint8)    (prim1 (prim-name def:hydra_core_lib_literals_print_uint8)    hydra_overlay_scheme_lib_literals_print_uint8    #f u8 s))
            (cons (prim-name def:hydra_core_lib_literals_print_uint16)   (prim1 (prim-name def:hydra_core_lib_literals_print_uint16)   hydra_overlay_scheme_lib_literals_print_uint16   #f u16 s))
            (cons (prim-name def:hydra_core_lib_literals_print_uint32)   (prim1 (prim-name def:hydra_core_lib_literals_print_uint32)   hydra_overlay_scheme_lib_literals_print_uint32   #f u32 s))
            (cons (prim-name def:hydra_core_lib_literals_print_uint64)   (prim1 (prim-name def:hydra_core_lib_literals_print_uint64)   hydra_overlay_scheme_lib_literals_print_uint64   #f u64 s))
            (cons (prim-name def:hydra_core_lib_literals_print_string)   (prim1 (prim-name def:hydra_core_lib_literals_print_string)   hydra_overlay_scheme_lib_literals_print_string   #f s s))))))

    ;; ============================================================================
    ;; Regex
    ;; ============================================================================

    (define (register-regex)
      (let (
            (s (tc-string))
            (b (tc-boolean)))
        (list
          (cons (prim-name def:hydra_core_lib_regex_find)       (prim2 (prim-name def:hydra_core_lib_regex_find)
                                                hydra_overlay_scheme_lib_regex_find
                                                #f s s (tc-optional s)))
          (cons (prim-name def:hydra_core_lib_regex_find_all)    (prim2 (prim-name def:hydra_core_lib_regex_find_all)
                                                hydra_overlay_scheme_lib_regex_find_all
                                                #f s s (tc-list s)))
          (cons (prim-name def:hydra_core_lib_regex_matches)    (prim2 (prim-name def:hydra_core_lib_regex_matches)
                                                hydra_overlay_scheme_lib_regex_matches
                                                #f s s b))
          (cons (prim-name def:hydra_core_lib_regex_replace)    (prim3 (prim-name def:hydra_core_lib_regex_replace)
                                                hydra_overlay_scheme_lib_regex_replace
                                                #f s s s s))
          (cons (prim-name def:hydra_core_lib_regex_replace_all) (prim3 (prim-name def:hydra_core_lib_regex_replace_all)
                                                hydra_overlay_scheme_lib_regex_replace_all
                                                #f s s s s))
          (cons (prim-name def:hydra_core_lib_regex_split)      (prim2 (prim-name def:hydra_core_lib_regex_split)
                                                hydra_overlay_scheme_lib_regex_split
                                                #f s s (tc-list s))))))

    ;; ============================================================================
    ;; Default-implementation fallbacks (#609 Stage 4): primitives with no native Scheme
    ;; implementation, but which declare a portable defaultImplementation term. Originally a
    ;; spike with only lists.takeWhile wired, mirroring the Java/Python/Scala/TS/Clojure/
    ;; Common-Lisp/Emacs-Lisp validation case. Under #749, equality.notEqual and
    ;; functions.{const,flip} were added as well. functions.compose and
    ;; lists.{compose,foldList,mapList,mapOptional,mapSet} closed out the remaining Group-A
    ;; names (the kernel now declares default terms for the lists.* versions too, converted
    ;; from plain `define` to `defineWithDefault`). Remaining non-Group-A gaps:
    ;; eithers.{apply,compose,pure}, optionals.{foldList,mapList,mapSet}, sets.filter.
    ;; ============================================================================

    (define (register-default-fallbacks already-native)
      (let* (
             (a (tc-variable "a"))
             (x (tc-variable "x"))
             (y (tc-variable "y"))
             (z (tc-variable "z"))
             (eq-x (list (list "x" (make-hydra_core_model_type_variable_constraints (constraints "equality")))))
             (ord-xy (list (list "x" (make-hydra_core_model_type_variable_constraints (constraints "ordering")))
                           (list "y" (make-hydra_core_model_type_variable_constraints (constraints "ordering")))))
             (t1 (tc-variable "t1"))
             (t2 (tc-variable "t2"))
             (t3 (tc-variable "t3"))
             (candidates
               (list
                 (cons (prim-name def:hydra_core_lib_lists_take_while)
                       (lambda () (default-fallback-primitive (prim-name def:hydra_core_lib_lists_take_while)
                                    #f (list (fun a (tc-boolean)) (tc-list a)) (tc-list a))))
                 (cons (prim-name def:hydra_core_lib_equality_not_equal)
                       (lambda () (default-fallback-primitive (prim-name def:hydra_core_lib_equality_not_equal)
                                    #f (list x x) (tc-boolean) eq-x)))
                 (cons (prim-name def:hydra_core_lib_functions_const)
                       (lambda () (default-fallback-primitive (prim-name def:hydra_core_lib_functions_const)
                                    #f (list t1 t2) t1)))
                 (cons (prim-name def:hydra_core_lib_functions_flip)
                       (lambda () (default-fallback-primitive (prim-name def:hydra_core_lib_functions_flip)
                                    #f (list (fun t1 (fun t2 t3)) t2 t1) t3)))
                 (cons (prim-name def:hydra_core_lib_functions_compose)
                       (lambda () (default-fallback-primitive (prim-name def:hydra_core_lib_functions_compose)
                                    #f (list (fun t2 t3) (fun t1 t2) t1) t3)))
                 (cons (prim-name def:hydra_core_lib_lists_compose)
                       (lambda () (default-fallback-primitive (prim-name def:hydra_core_lib_lists_compose)
                                    #f (list (fun x (tc-list y)) (fun y (tc-list z)) x) (tc-list z))))
                 (cons (prim-name def:hydra_core_lib_lists_fold_list)
                       (lambda () (default-fallback-primitive (prim-name def:hydra_core_lib_lists_fold_list)
                                    #f (list (fun x (fun y (tc-list x))) x (tc-list y)) (tc-list x))))
                 (cons (prim-name def:hydra_core_lib_lists_map_list)
                       (lambda () (default-fallback-primitive (prim-name def:hydra_core_lib_lists_map_list)
                                    #f (list (fun x (tc-list y)) (tc-list x)) (tc-list (tc-list y)))))
                 (cons (prim-name def:hydra_core_lib_lists_map_optional)
                       (lambda () (default-fallback-primitive (prim-name def:hydra_core_lib_lists_map_optional)
                                    #f (list (fun x (tc-list y)) (tc-optional x)) (tc-list (tc-optional y)))))
                 (cons (prim-name def:hydra_core_lib_lists_map_set)
                       (lambda () (default-fallback-primitive (prim-name def:hydra_core_lib_lists_map_set)
                                    #f (list (fun x (tc-list y)) (tc-set x)) (tc-list (tc-set y)) ord-xy))))))
        (let loop ((cs candidates) (acc '()))
          (if (null? cs)
              (reverse acc)
              (let ((entry (car cs)))
                (loop (cdr cs)
                      (if (member (car entry) already-native)
                          acc
                          (cons (cons (car entry) ((cdr entry))) acc))))))))

    ;; ============================================================================
    ;; Standard library: all primitives combined
    ;; ============================================================================

    (define (standard-library)
      (let ((native
              (append
                (register-chars)
                (register-effects)
                (register-eithers)
                (register-equality)
                (register-files)
                (register-functions)
                (register-hashing)
                (register-lists)
                (register-literals)
                (register-logic)
                (register-maps)
                (register-math)
                (register-optionals)
                (register-ordering)
                (register-pairs)
                (register-regex)
                (register-sets)
                (register-strings)
                (register-system)
                (register-text))))
        (append native (register-default-fallbacks (map car native)))))

)
)
