(define-library (hydra overlay scheme lib optionals)
  (import (scheme base))
  (export hydra_overlay_scheme_lib_optionals_apply
          hydra_overlay_scheme_lib_optionals_bind
          hydra_overlay_scheme_lib_optionals_givens
          hydra_overlay_scheme_lib_optionals_compose
          hydra_overlay_scheme_lib_optionals_with_default
          hydra_overlay_scheme_lib_optionals_given
          hydra_overlay_scheme_lib_optionals_is_given
          hydra_overlay_scheme_lib_optionals_is_none
          hydra_overlay_scheme_lib_optionals_map
          hydra_overlay_scheme_lib_optionals_map_optional
          hydra_overlay_scheme_lib_optionals_match
          hydra_overlay_scheme_lib_optionals_to_list
          maybe-nothing?
          maybe-value)
  (begin

    ;; Optional representation: (list 'given val) or (list 'none)
    ;; Also handles: bare value for given, '() for none, (optional val)/(optional '())

    (define (maybe-nothing? m)
      (or (null? m)
          (eq? m #f)
          (and (pair? m) (eq? (car m) 'none))))

    (define (maybe-value m)
      (cond
        ((and (pair? m) (eq? (car m) 'given)) (cadr m))
        (else m)))

    ;; apply :: Maybe (a -> b) -> Maybe a -> Maybe b
    (define hydra_overlay_scheme_lib_optionals_apply
      (lambda (mf)
        (lambda (mx)
          (if (maybe-nothing? mf)
              (list 'none)
              (if (maybe-nothing? mx)
                  (list 'none)
                  (list 'given ((maybe-value mf) (maybe-value mx))))))))

    ;; bind :: Maybe a -> (a -> Maybe b) -> Maybe b
    (define hydra_overlay_scheme_lib_optionals_bind
      (lambda (m)
        (lambda (f)
          (if (maybe-nothing? m)
              (list 'none)
              (f (maybe-value m))))))

    ;; cat :: [Maybe a] -> [a]
    (define hydra_overlay_scheme_lib_optionals_givens
      (lambda (ms)
        (let loop ((rest ms) (acc '()))
          (if (null? rest)
              (reverse acc)
              (if (not (maybe-nothing? (car rest)))
                  (loop (cdr rest) (cons (maybe-value (car rest)) acc))
                  (loop (cdr rest) acc))))))

    ;; compose :: (a -> Maybe b) -> (b -> Maybe c) -> a -> Maybe c
    (define hydra_overlay_scheme_lib_optionals_compose
      (lambda (g)
        (lambda (f)
          (lambda (x)
            (let ((result (g x)))
              (if (maybe-nothing? result)
                  (list 'none)
                  (f (maybe-value result))))))))

    ;; from_optional :: a -> Maybe a -> a
    ;; Thunk-aware: if def is a zero-arg procedure (thunk), only called when the optional is none
    (define hydra_overlay_scheme_lib_optionals_with_default
      (lambda (def)
        (lambda (m)
          (if (maybe-nothing? m)
              (if (procedure? def) (def) def)
              (maybe-value m)))))

    ;; is_given :: Maybe a -> Bool
    (define hydra_overlay_scheme_lib_optionals_is_given
      (lambda (m)
        (not (maybe-nothing? m))))

    ;; is_none :: Maybe a -> Bool
    (define hydra_overlay_scheme_lib_optionals_is_none
      (lambda (m)
        (maybe-nothing? m)))

    ;; map :: (a -> b) -> Maybe a -> Maybe b
    (define hydra_overlay_scheme_lib_optionals_map
      (lambda (f)
        (lambda (m)
          (if (maybe-nothing? m)
              (list 'none)
              (list 'given (f (maybe-value m)))))))

    ;; map_optional :: (a -> Maybe b) -> [a] -> [b]
    (define hydra_overlay_scheme_lib_optionals_map_optional
      (lambda (f)
        (lambda (xs)
          (let loop ((rest xs) (acc '()))
            (if (null? rest)
                (reverse acc)
                (let ((result (f (car rest))))
                  (if (not (maybe-nothing? result))
                      (loop (cdr rest) (cons (maybe-value result) acc))
                      (loop (cdr rest) acc))))))))

    ;; match :: Maybe a -> b -> (a -> b) -> b
    ;; Thunk-aware: if def is a zero-arg procedure (thunk), only called when the optional is none
    (define hydra_overlay_scheme_lib_optionals_match
      (lambda (m)
        (lambda (def)
          (lambda (f)
            (if (maybe-nothing? m)
                (if (procedure? def) (def) def)
                (f (maybe-value m)))))))

    ;; given :: a -> Maybe a
    (define hydra_overlay_scheme_lib_optionals_given
      (lambda (x)
        (list 'given x)))

    ;; to_list :: Maybe a -> [a]
    (define hydra_overlay_scheme_lib_optionals_to_list
      (lambda (m)
        (if (maybe-nothing? m)
            '()
            (list (maybe-value m)))))))
