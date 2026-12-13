;;; Hydra Common Lisp primitive infrastructure
;;;
;;; Provides TermCoder constructors and primitive builders (prim0/prim1/prim2/prim3)
;;; used by libraries.lisp to register primitives for the generated reducer.
;;; Direct translation of Clojure hydra/dsl/prims.clj.

(in-package :cl-user)

;; ============================================================================
;; Primitive InferenceContext placeholder
;; ============================================================================

;; #446 dropped the InferenceContext (cx) parameter from the Primitive
;; implementation carrier (now Graph -> [Term] -> Either Error Term). The
;; TermCoder encode/decode coders still thread a cx value (which Common Lisp
;; never inspects), so we supply a fixed empty-InferenceContext placeholder
;; here, mirroring the Haskell host's `primCx = emptyInferenceContext` and
;; Python's `PRIM_CX`. Positional fields are (:fresh_type_variable_count :trace),
;; matching make-hydra_core_typing_inference_context in struct-compat.lisp.
(defparameter *prim-cx* (make-hydra_core_typing_inference_context 0 nil)
  "Empty InferenceContext passed to TermCoders from primitive implementations (#446).")

;; ============================================================================
;; Type scheme helpers
;; ============================================================================

(defun make-arity-type (n)
  "Build a dummy function type with the given arity."
  (if (<= n 0)
      (list :unit)
      (list :function (make-function_type (list :unit) (make-arity-type (1- n))))))

(defun make-prim-type-scheme (arity)
  "Build a TypeScheme with the correct arity for primitive dispatch."
  (make-type_scheme nil (make-arity-type arity) nil))

(defun collect-type-vars-ordered (typ)
  "Collect type variable names from a Hydra type in order of first appearance."
  (let ((seen (make-hash-table :test 'equal))
        (result nil))
    (labels ((visit (t_)
               (when (consp t_)
                 (let ((tag (first t_)))
                   (cond
                     ((eq tag :variable)
                      (let ((v (second t_)))
                        (unless (gethash v seen)
                          (setf (gethash v seen) t)
                          (push v result))))
                     ((eq tag :function)
                      (let ((ft (second t_)))
                        (visit (function_type-domain ft))
                        (visit (function_type-codomain ft))))
                     ((eq tag :list) (visit (second t_)))
                     ((eq tag :set) (visit (second t_)))
                     ((eq tag :optional) (visit (second t_)))
                     ((eq tag :map)
                      (let ((mt (second t_)))
                        (visit (map_type-keys mt))
                        (visit (map_type-values mt))))
                     ((eq tag :pair)
                      (let ((pt (second t_)))
                        (visit (pair_type-first pt))
                        (visit (pair_type-second pt))))
                     ((eq tag :either)
                      (let ((et (second t_)))
                        (visit (either_type-left et))
                        (visit (either_type-right et)))))))))
      (visit typ)
      (nreverse result))))

(defun wrap-constraints (classes)
  "Convert class-name strings to TypeClassConstraint.simple variants (#156)."
  (mapcar (lambda (c) (list :simple c)) classes))

(defun build-type-scheme (variables inputs output &optional constraints)
  "Build a TypeScheme from TermCoder types. Uses the actual types from
   the TermCoders to construct proper function types for inference.
   Auto-detects type variables from the types.
   Optional constraints: alist of (var-name . list-of-class-names)."
  (let* ((out-type (or (term_coder-type output) (list :unit)))
         (fun-type (reduce (lambda (result-type input-tc)
                             (let ((in-type (or (term_coder-type input-tc) (list :unit))))
                               (list :function (make-function_type in-type result-type))))
                           (reverse inputs) :initial-value out-type))
         ;; Auto-detect type variables in order of first appearance.
         ;; Exclude qualified names (containing dots) — those are nominal type references.
         (all-vars (collect-type-vars-ordered fun-type))
         (detected-vars (remove-if (lambda (v) (find #\. v)) all-vars))
         (vars (if variables variables detected-vars))
         ;; Build constraints map. After #156, TypeVariableConstraints.classes is
         ;; a Seq[TypeClassConstraint], not Set[String]; wrap each class name.
         ;; TypeScheme.constraints is a plain Map (#683); an empty map means "no constraints".
         (constraint-map
          (funcall hydra_overlay_common_lisp_lib_maps_from_list
                   (mapcar (lambda (entry)
                             (list (first entry)
                                   (make-type_variable_constraints
                                    (wrap-constraints (cdr entry)))))
                           constraints))))
    (make-type_scheme vars fun-type constraint-map)))

(defvar *kernel-prim-defs* (make-hash-table :test #'equal)
  "Generated hydra.core.lib.* PrimitiveDefinitions by primitive name, recorded by prim-name (#814).")

(defun kernel-type-variable-order (pname variables inputs output)
  "The kernel's declared type-variable order for PNAME (#814). Type-scheme variable order is
   significant: applyTypeArgumentsToType peels foralls left-to-right, so auto-detected
   first-appearance order (e.g. [x z y] for mapList) swaps type arguments relative to the kernel's
   [x y z]. Returns VARIABLES when given explicitly, else the kernel definition's type parameters when
   they name the same variables as those detected from the coders' types, else NIL (auto-detect)."
  (or variables
      (let ((def (gethash pname *kernel-prim-defs*)))
        (when def
          (let* ((kernel-vars (mapcar #'hydra_core_typing_type_parameter-name
                                      (hydra_core_typing_term_signature-type_parameters
                                       (hydra_core_packaging_primitive_definition-signature def))))
                 (fun-type (reduce (lambda (result-type input-tc)
                                     (list :function (make-function_type
                                                      (or (term_coder-type input-tc) (list :unit))
                                                      result-type)))
                                   (reverse inputs)
                                   :initial-value (or (term_coder-type output) (list :unit))))
                 (detected (remove-if (lambda (v) (find #\. v)) (collect-type-vars-ordered fun-type))))
            (when (and (= (length kernel-vars) (length detected))
                       (null (set-exclusive-or kernel-vars detected :test #'equal)))
              kernel-vars))))))

(defun build-prim-def (pname variables inputs output constraints)
  "Build a PrimitiveDefinition (#156 shape) from name + signature."
  (let* ((ts (build-type-scheme (kernel-type-variable-order pname variables inputs output)
                                inputs output constraints))
         (sig (funcall hydra_core_scoping_type_scheme_to_term_signature ts)))
    (make-hydra_core_packaging_primitive_definition pname (list :none) sig t t (list :none))))

(defun lazy-args (idxs prim)
  "Mirror of Hydra.Core.Dsl.Prims.lazyArgs: mark the given (0-based) parameter
   positions of PRIM's signature as lazy. Used at registration sites to
   record which arguments coders must thunk in hosts that distinguish strict
   from lazy evaluation (#391). Without this, the Lisp coder's
   encodeApplication inlines the default expression eagerly, which
   infinite-recurses for tail-recursive defaults like the primitive_derivative
   lookup in differentiation.lisp's optCases call site (issue #477)."
  (labels ((set-lazy (param)
             ;; Param is an alist (:name :description :type :is_lazy). When
             ;; built positionally via make-parameter (4-arg) the :is_lazy
             ;; entry already exists; when built positionally with fewer
             ;; args (older callers) it is absent. Handle both: replace if
             ;; present, cons on if not.
             (if (assoc :is_lazy param)
                 (mapcar (lambda (entry)
                           (if (eq (car entry) :is_lazy)
                               (cons :is_lazy t)
                               entry))
                         param)
                 (cons (cons :is_lazy t) param))))
    (let* ((def (primitive-definition prim))
           (sig (hydra_core_packaging_primitive_definition-signature def))
           (params (hydra_core_typing_term_signature-parameters sig))
           (type-params (hydra_core_typing_term_signature-type_parameters sig))
           (result (hydra_core_typing_term_signature-result sig))
           (new-params
             (loop for p in params
                   for i from 0
                   collect (if (member i idxs)
                               (set-lazy p)
                               p)))
           (new-sig (make-hydra_core_typing_term_signature type-params new-params result))
           (new-def (make-hydra_core_packaging_primitive_definition
                      (hydra_core_packaging_primitive_definition-name def)
                      (hydra_core_packaging_primitive_definition-metadata def)
                      new-sig
                      (hydra_core_packaging_primitive_definition-is_pure def)
                      (hydra_core_packaging_primitive_definition-is_total def)
                      (hydra_core_packaging_primitive_definition-default_implementation def))))
      (make-primitive new-def (primitive-implementation prim)))))

(defun with-default-implementation (prim)
  "Attach the kernel's portable defaultImplementation (hydra.core.lib.defaults) to PRIM's definition,
   keeping its native implementation. Lets the reducer honor PRIM's lazy parameters by instantiating
   the default term instead of calling the native (#927)."
  (let* ((def (primitive-definition prim))
         (pname (hydra_core_packaging_primitive_definition-name def))
         (default-impl (cdr (assoc pname hydra_core_lib_defaults_default_implementations :test #'equal))))
    (when (null default-impl)
      (error "with-default-implementation: no defaultImplementation for ~A" pname))
    (make-primitive
      (make-hydra_core_packaging_primitive_definition
        pname
        (hydra_core_packaging_primitive_definition-metadata def)
        (hydra_core_packaging_primitive_definition-signature def)
        (hydra_core_packaging_primitive_definition-is_pure def)
        (hydra_core_packaging_primitive_definition-is_total def)
        (list :given default-impl))
      (primitive-implementation prim))))

;; ============================================================================
;; Error helpers
;; ============================================================================

(defun wrap-other-error (cx result)
  "After #368 InContext removal, errors flow through Either Left Error directly.
   Kept as pass-through for callers."
  (declare (ignore cx))
  result)

;; ============================================================================
;; TermCoder constructors
;; ============================================================================

;; Scalar TermCoders — each carries its actual Hydra type

(defun tc-bigint ()
  (make-term_coder (list :literal (list :integer (list :bigint nil)))
    (lambda (cx) (lambda (g) (lambda (t_) (funcall (funcall hydra_core_extract_model_bigint g) t_))))
    (lambda (cx) (declare (ignore cx)) (lambda (v) (list :right (list :literal (list :integer (list :bigint v))))))))

(defun tc-boolean ()
  (make-term_coder (list :literal (list :boolean nil))
    (lambda (cx) (lambda (g) (lambda (t_) (funcall (funcall hydra_core_extract_model_boolean g) t_))))
    (lambda (cx) (declare (ignore cx)) (lambda (v) (list :right (list :literal (list :boolean v)))))))

(defun tc-decimal ()
  ;; #727: v arrives as a (coefficient . scale) cons pair (the real, scale-preserving Decimal
  ;; representation -- see overlay/common_lisp/lib/literals.lisp), so it's passed through
  ;; unchanged, not coerced to a lossy double.
  (make-term_coder (list :literal (list :decimal nil))
    (lambda (cx) (lambda (g) (lambda (t_) (funcall (funcall hydra_core_extract_model_decimal g) t_))))
    (lambda (cx) (declare (ignore cx)) (lambda (v) (list :right (list :literal (list :decimal v)))))))

(defun tc-float32 ()
  (make-term_coder (list :literal (list :float (list :float32 nil)))
    (lambda (cx) (lambda (g) (lambda (t_) (funcall (funcall hydra_core_extract_model_float32 g) t_))))
    (lambda (cx) (declare (ignore cx)) (lambda (v) (list :right (list :literal (list :float (list :float32
      (float (float v 1.0f0) 1.0d0)))))))))

(defun tc-float64 ()
  (make-term_coder (list :literal (list :float (list :float64 nil)))
    (lambda (cx) (lambda (g) (lambda (t_) (funcall (funcall hydra_core_extract_model_float64 g) t_))))
    (lambda (cx) (declare (ignore cx)) (lambda (v) (list :right (list :literal (list :float (list :float64 (float v 1.0d0)))))))))

(defun tc-int8 ()
  (make-term_coder (list :literal (list :integer (list :int8 nil)))
    (lambda (cx) (lambda (g) (lambda (t_) (funcall (funcall hydra_core_extract_model_int8 g) t_))))
    (lambda (cx) (declare (ignore cx)) (lambda (v) (list :right (list :literal (list :integer (list :int8 v))))))))

(defun tc-int16 ()
  (make-term_coder (list :literal (list :integer (list :int16 nil)))
    (lambda (cx) (lambda (g) (lambda (t_) (funcall (funcall hydra_core_extract_model_int16 g) t_))))
    (lambda (cx) (declare (ignore cx)) (lambda (v) (list :right (list :literal (list :integer (list :int16 v))))))))

(defun tc-int32 ()
  (make-term_coder (list :literal (list :integer (list :int32 nil)))
    (lambda (cx) (lambda (g) (lambda (t_) (funcall (funcall hydra_core_extract_model_int32 g) t_))))
    (lambda (cx) (declare (ignore cx)) (lambda (v) (list :right (list :literal (list :integer (list :int32 v))))))))

(defun tc-int64 ()
  (make-term_coder (list :literal (list :integer (list :int64 nil)))
    (lambda (cx) (lambda (g) (lambda (t_) (funcall (funcall hydra_core_extract_model_int64 g) t_))))
    (lambda (cx) (declare (ignore cx)) (lambda (v) (list :right (list :literal (list :integer (list :int64 v))))))))

(defun tc-uint8 ()
  (make-term_coder (list :literal (list :integer (list :uint8 nil)))
    (lambda (cx) (lambda (g) (lambda (t_) (funcall (funcall hydra_core_extract_model_uint8 g) t_))))
    (lambda (cx) (declare (ignore cx)) (lambda (v) (list :right (list :literal (list :integer (list :uint8 v))))))))

(defun tc-uint16 ()
  (make-term_coder (list :literal (list :integer (list :uint16 nil)))
    (lambda (cx) (lambda (g) (lambda (t_) (funcall (funcall hydra_core_extract_model_uint16 g) t_))))
    (lambda (cx) (declare (ignore cx)) (lambda (v) (list :right (list :literal (list :integer (list :uint16 v))))))))

(defun tc-uint32 ()
  (make-term_coder (list :literal (list :integer (list :uint32 nil)))
    (lambda (cx) (lambda (g) (lambda (t_) (funcall (funcall hydra_core_extract_model_uint32 g) t_))))
    (lambda (cx) (declare (ignore cx)) (lambda (v) (list :right (list :literal (list :integer (list :uint32 v))))))))

(defun tc-uint64 ()
  (make-term_coder (list :literal (list :integer (list :uint64 nil)))
    (lambda (cx) (lambda (g) (lambda (t_) (funcall (funcall hydra_core_extract_model_uint64 g) t_))))
    (lambda (cx) (declare (ignore cx)) (lambda (v) (list :right (list :literal (list :integer (list :uint64 v))))))))

(defun tc-string ()
  (make-term_coder (list :literal (list :string nil))
    (lambda (cx) (lambda (g) (lambda (t_) (funcall (funcall hydra_core_extract_model_string g) t_))))
    (lambda (cx) (declare (ignore cx)) (lambda (v) (list :right (list :literal (list :string v)))))))

(defun tc-binary ()
  (make-term_coder (list :literal (list :binary nil))
    (lambda (cx) (lambda (g) (lambda (t_) (funcall (funcall hydra_core_extract_model_binary g) t_))))
    (lambda (cx) (declare (ignore cx)) (lambda (v) (list :right (list :literal (list :binary v)))))))

;; Container TermCoders

(defun tc-list (el-coder)
  (make-term_coder (list :list (term_coder-type el-coder))
    (lambda (cx)
      (lambda (g)
        (lambda (t_)
          (funcall (funcall (funcall hydra_core_extract_model_list_of
                                     (lambda (term) (funcall (funcall (funcall (term_coder-encode el-coder) cx) g) term)))
                            g) t_))))
    (lambda (cx)
      (lambda (lst)
        (block decode
          (let ((result nil))
            (dolist (item lst)
              (let ((r (funcall (funcall (term_coder-decode el-coder) cx) item)))
                (if (eq (first r) :left)
                    (return-from decode r)
                    (push (second r) result))))
            (list :right (list :list (nreverse result)))))))))

(defun tc-set (el-coder)
  (make-term_coder (list :set (term_coder-type el-coder))
    (lambda (cx)
      (lambda (g)
        (lambda (t_)
          (funcall (funcall (funcall hydra_core_extract_model_set_of
                                     (lambda (term) (funcall (funcall (funcall (term_coder-encode el-coder) cx) g) term)))
                            g) t_))))
    (lambda (cx)
      (lambda (s)
        (block decode
          (let ((result nil))
            (dolist (item (funcall hydra_overlay_common_lisp_lib_sets_to_list s))
              (let ((r (funcall (funcall (term_coder-decode el-coder) cx) item)))
                (if (eq (first r) :left)
                    (return-from decode r)
                    (push (second r) result))))
            (list :right (list :set (funcall hydra_overlay_common_lisp_lib_sets_from_list (nreverse result))))))))))

(defun tc-map (key-coder val-coder)
  (make-term_coder (list :map (make-map_type (term_coder-type key-coder) (term_coder-type val-coder)))
    (lambda (cx)
      (lambda (g)
        (lambda (t_)
          (funcall (funcall (funcall (funcall hydra_core_extract_model_map
                                              (lambda (term) (funcall (funcall (funcall (term_coder-encode key-coder) cx) g) term)))
                                     (lambda (term) (funcall (funcall (funcall (term_coder-encode val-coder) cx) g) term)))
                            g) t_))))
    (lambda (cx)
      (lambda (m)
        (block decode
          (let ((result nil))
            (dolist (pair (funcall hydra_overlay_common_lisp_lib_maps_to_list m))
              (let ((kr (funcall (funcall (term_coder-decode key-coder) cx) (funcall hydra_overlay_common_lisp_lib_pairs_first pair))))
                (if (eq (first kr) :left)
                    (return-from decode kr)
                    (let ((vr (funcall (funcall (term_coder-decode val-coder) cx) (funcall hydra_overlay_common_lisp_lib_pairs_second pair))))
                      (if (eq (first vr) :left)
                          (return-from decode vr)
                          (push (list (second kr) (second vr)) result))))))
            (list :right (list :map (funcall hydra_overlay_common_lisp_lib_maps_from_list (nreverse result))))))))))

(defun tc-optional (el-coder)
  (make-term_coder (list :optional (term_coder-type el-coder))
    (lambda (cx)
      (lambda (g)
        (lambda (t_)
          (funcall (funcall (funcall hydra_core_extract_model_optional_term
                                     (lambda (term) (funcall (funcall (funcall (term_coder-encode el-coder) cx) g) term)))
                            g) t_))))
    (lambda (cx)
      (lambda (mv)
        (cond
          ((null mv) (list :right (list :optional nil)))
          ((and (consp mv) (eq (first mv) :none)) (list :right (list :optional nil)))
          ((and (consp mv) (eq (first mv) :given))
           (let ((r (funcall (funcall (term_coder-decode el-coder) cx) (second mv))))
             (if (eq (first r) :left) r (list :right (list :optional (second r))))))
          (t
           (let ((r (funcall (funcall (term_coder-decode el-coder) cx) mv)))
             (if (eq (first r) :left) r (list :right (list :optional (second r)))))))))))

(defun tc-either (left-coder right-coder)
  (make-term_coder (list :either (make-either_type (term_coder-type left-coder) (term_coder-type right-coder)))
    (lambda (cx)
      (lambda (g)
        (lambda (t_)
          (funcall (funcall (funcall (funcall hydra_core_extract_model_either_term
                                              (lambda (term) (funcall (funcall (funcall (term_coder-encode left-coder) cx) g) term)))
                                     (lambda (term) (funcall (funcall (funcall (term_coder-encode right-coder) cx) g) term)))
                            g) t_))))
    (lambda (cx)
      (lambda (ev)
        (if (eq (first ev) :left)
            (let ((r (funcall (funcall (term_coder-decode left-coder) cx) (second ev))))
              (if (eq (first r) :left) r (list :right (list :either (list :left (second r))))))
            (let ((r (funcall (funcall (term_coder-decode right-coder) cx) (second ev))))
              (if (eq (first r) :left) r (list :right (list :either (list :right (second r)))))))))))

(defun tc-pair (first-coder second-coder)
  (make-term_coder (list :pair (make-pair_type (term_coder-type first-coder) (term_coder-type second-coder)))
    (lambda (cx)
      (lambda (g)
        (lambda (t_)
          (funcall (funcall (funcall (funcall hydra_core_extract_model_pair
                                              (lambda (term) (funcall (funcall (funcall (term_coder-encode first-coder) cx) g) term)))
                                     (lambda (term) (funcall (funcall (funcall (term_coder-encode second-coder) cx) g) term)))
                            g) t_))))
    (lambda (cx)
      (lambda (p)
        (let ((fr (funcall (funcall (term_coder-decode first-coder) cx) (funcall hydra_overlay_common_lisp_lib_pairs_first p))))
          (if (eq (first fr) :left) fr
              (let ((sr (funcall (funcall (term_coder-decode second-coder) cx) (funcall hydra_overlay_common_lisp_lib_pairs_second p))))
                (if (eq (first sr) :left) sr
                    (list :right (list :pair (list (second fr) (second sr))))))))))))

;; Effectful / nominal type coders (#494)
;;
;; effect<t> is transparent in the Lisp dialects (effect<t> = t), so tc-effect reuses the inner
;; coder's encode/decode and only changes the reported type. tc-unit and tc-named provide the
;; unit and nominal-by-name (e.g. hydra.core.file.FilePath) types used by the files/text signatures.
;; These coders exist so the standard library can register the effectful primitives' type schemes
;; for inference name-resolution; the real I/O is performed by the relocated hydra.<lang>.lib.*
;; runtimes (reached via the bootstrap redirect), not through these stub primitive impls.

(defun tc-effect (inner-coder)
  (make-term_coder (list :effect (term_coder-type inner-coder))
    (lambda (cx) (lambda (g) (lambda (t_) (funcall (funcall (funcall (term_coder-encode inner-coder) cx) g) t_))))
    (lambda (cx) (lambda (v) (funcall (funcall (term_coder-decode inner-coder) cx) v)))))

(defun tc-unit ()
  (make-term_coder (list :unit nil)
    (lambda (cx) (declare (ignore cx)) (lambda (g) (declare (ignore g)) (lambda (t_) (declare (ignore t_)) (list :right nil))))
    (lambda (cx) (declare (ignore cx)) (lambda (v) (declare (ignore v)) (list :right (list :unit))))))

(defun tc-named (type-name)
  (make-term_coder (list :variable type-name)
    (lambda (cx) (declare (ignore cx)) (lambda (g) (declare (ignore g)) (lambda (t_) (list :right t_))))
    (lambda (cx) (declare (ignore cx)) (lambda (t_) (list :right t_)))))

;; TermCoder for the void type. Never legitimately exercised: void has no inhabitants.
(defun tc-void ()
  (make-term_coder (list :void nil)
    (lambda (cx) (declare (ignore cx)) (lambda (g) (declare (ignore g)) (lambda (t_) (list :right t_))))
    (lambda (cx) (declare (ignore cx)) (lambda (t_) (list :right t_)))))

;; Term/variable passthrough coders

(defun tc-variable (name)
  (make-term_coder (list :variable name)
    (lambda (cx) (declare (ignore cx)) (lambda (g) (declare (ignore g)) (lambda (t_) (list :right t_))))
    (lambda (cx) (declare (ignore cx)) (lambda (t_) (list :right t_)))))

;; Ordered term coders (#848): a compared value becomes an ordered-term carrying its order key, computed
;; by the generated hydra.core.ordering.termOrderKey with the graph in hand. tc-ordered-key also removes
;; annotations from the stored term at every depth, for map keys and set elements.
(defun ordered-term-encoder (strip)
  (lambda (cx)
    (declare (ignore cx))
    (lambda (g)
      (lambda (t_)
        (let ((r (funcall (funcall hydra_core_ordering_term_order_key g) t_)))
          (if (eq (first r) :left)
              r
              (list :right (make-ordered-term (second r)
                                              (if strip
                                                  (funcall hydra_core_strip_remove_term_annotations t_)
                                                  t_)))))))))

(defun tc-ordered (name)
  (make-term_coder (list :variable name)
    (ordered-term-encoder nil)
    (lambda (cx) (declare (ignore cx)) (lambda (v) (list :right (ordered-term-value v))))))

(defun tc-ordered-key (name)
  (make-term_coder (list :variable name)
    (ordered-term-encoder t)
    (lambda (cx) (declare (ignore cx)) (lambda (v) (list :right (ordered-term-value v))))))

(defun tc-term ()
  (make-term_coder (list :variable "hydra.core.model.Term")
    (lambda (cx) (declare (ignore cx)) (lambda (g) (declare (ignore g)) (lambda (t_) (list :right t_))))
    (lambda (cx) (declare (ignore cx)) (lambda (t_) (list :right t_)))))

;; Comparison coder

(defun tc-comparison ()
  (make-term_coder (list :variable "hydra.core.util.Comparison")
    (lambda (cx)
      (lambda (g)
        (lambda (t_)
          (let ((r (funcall (funcall (funcall hydra_core_extract_model_unit_variant "hydra.core.util.Comparison") g) t_)))
            (if (eq (first r) :left) r
                (let ((variant-name (second r)))
                  (cond
                    ((equal variant-name "lessThan")    (list :right :lt))
                    ((equal variant-name "equalTo")     (list :right :eq))
                    ((equal variant-name "greaterThan") (list :right :gt))
                    (t (list :left (list :other (make-hydra_core_errors_other_error (format nil "unknown comparison: ~A" variant-name))))))))))))
    (lambda (cx) (declare (ignore cx))
      (lambda (c)
        (let ((variant-name (cond
                              ;; Comparison union: (list :less_than nil), etc.
                              ((and (consp c) (eq (first c) :less_than)) "lessThan")
                              ((and (consp c) (eq (first c) :equal_to)) "equalTo")
                              ((and (consp c) (eq (first c) :greater_than)) "greaterThan")
                              ;; Legacy: keyword or integer
                              ((or (eq c :lt) (and (numberp c) (< c 0))) "lessThan")
                              ((or (eq c :eq) (and (numberp c) (zerop c))) "equalTo")
                              ((or (eq c :gt) (and (numberp c) (> c 0))) "greaterThan")
                              (t (error "not a comparison: ~A" c)))))
          (list :right (list :inject (make-injection "hydra.core.util.Comparison"
                                      (make-field variant-name (list :unit))))))))))

;; Function coders

(defun tc-function (dom cod)
  (make-term_coder (list :function (make-function_type (term_coder-type dom) (term_coder-type cod)))
    (lambda (cx) (declare (ignore cx)) (lambda (g) (declare (ignore g)) (lambda (t_) (declare (ignore t_)) (list :left (list :other (make-hydra_core_errors_other_error "cannot encode term to a function"))))))
    (lambda (cx) (declare (ignore cx)) (lambda (v) (declare (ignore v)) (list :left (list :other (make-hydra_core_errors_other_error "cannot decode functions to terms")))))))

(defun tc-function-with-reduce (reduce-fn dom cod)
  "TermCoder for function types, using a reducer to bridge term-level to native."
  (make-term_coder (list :function (make-function_type (term_coder-type dom) (term_coder-type cod)))
    (lambda (cx)
      (lambda (g)
        (lambda (fun-term)
          (list :right
                (lambda (x)
                  (let ((arg-result (funcall (funcall (term_coder-decode dom) cx) x)))
                    (when (eq (first arg-result) :left)
                      (error "function_with_reduce: failed to encode argument"))
                    (let* ((arg-term (second arg-result))
                           (app-term (list :application (make-application fun-term arg-term)))
                           (reduce-result (funcall reduce-fn cx g app-term)))
                      (when (eq (first reduce-result) :left)
                        (error "function_with_reduce: failed to reduce application"))
                      (let* ((result-term (second reduce-result))
                             (decode-result (funcall (funcall (funcall (term_coder-encode cod) cx) g) result-term)))
                        (when (eq (first decode-result) :left)
                          (error "function_with_reduce: failed to decode result"))
                        (second decode-result)))))))))
    (lambda (cx) (declare (ignore cx)) (lambda (v) (declare (ignore v)) (list :left (list :other (make-hydra_core_errors_other_error "cannot decode functions to terms")))))))

;; ============================================================================
;; Primitive constructors
;; ============================================================================

(defun default-fallback-primitive (pname variables inputs output &optional constraints)
  "Build a Primitive for a kernel primitive with no native Common Lisp implementation, but which
   declares a portable, cross-compilable defaultImplementation term (see
   hydra.core.lib.defaults/hydra_core_lib_defaults_default_implementations). Its implementation folds call
   args into an Application chain over the term and evaluates via reduceTerm, rather than running
   hand-written Lisp logic. Direct translation of Clojure's default-fallback-primitive (#609 Stage
   4 — NOT YET SLOT-VALIDATED; the defaults symbol name below is inferred from the naming
   convention shared by Java/Python/Scala/TS/Clojure, not confirmed against a real dist/common-lisp
   build).

   Note: the default term is already real and directly reducible, not an encoded/reified
   term-as-data requiring a decode step (mirrors the Java/Python/Scala/Clojure/TS fallback,
   #609 Stage 2/3/4)."
  (let* ((ts (build-type-scheme (kernel-type-variable-order pname variables inputs output)
                                inputs output constraints))
         (sig (funcall hydra_core_scoping_type_scheme_to_term_signature ts))
         (default-impl (cdr (assoc pname hydra_core_lib_defaults_default_implementations :test #'equal)))
         (definition (progn
                       (when (null default-impl)
                         (error "default-fallback-primitive: no defaultImplementation for ~A" pname))
                       (make-hydra_core_packaging_primitive_definition pname (list :none) sig t t (list :given default-impl)))))
    (make-primitive definition
      (lambda (g)
        (lambda (args)
          (let* ((applied (reduce (lambda (fn-term arg) (list :application (make-application fn-term arg)))
                                   args :initial-value default-impl)))
            (funcall (funcall (funcall (funcall hydra_core_reduction_reduce_term *prim-cx*) g) t) applied)))))))

(defun default-fallback-primitive-from-definition (definition)
  "Like default-fallback-primitive, but takes the kernel's generated PrimitiveDefinition (which
   already carries its signature and a :given default implementation) verbatim, so no
   hand-written coder types are needed (#814: kernel primitives with portable defaults, e.g.
   sets.filter, were simply unregistered and the Java coder rejected references to them)."
  (let ((default-impl (second (hydra_core_packaging_primitive_definition-default_implementation definition))))
    (make-primitive definition
      (lambda (g)
        (lambda (args)
          (let* ((applied (reduce (lambda (fn-term arg) (list :application (make-application fn-term arg)))
                                   args :initial-value default-impl)))
            (funcall (funcall (funcall (funcall hydra_core_reduction_reduce_term *prim-cx*) g) t) applied)))))))

(defun prim0 (pname value-fn variables output &optional constraints)
  "Create a 0-argument primitive function."
  (make-primitive (build-prim-def pname variables nil output constraints)
    (lambda (g)
      (declare (ignore g))
      (lambda (args)
        (declare (ignore args))
        (let ((result (funcall (funcall (term_coder-decode output) *prim-cx*) (funcall value-fn))))
          (wrap-other-error *prim-cx* result))))))

(defun prim1 (pname compute variables input1 output &optional constraints)
  "Create a 1-argument primitive function."
  (make-primitive (build-prim-def pname variables (list input1) output constraints)
    (lambda (g)
      (lambda (args)
        (let ((check (funcall (funcall (funcall hydra_core_extract_model_n_args pname) 1) args)))
          (if (eq (first check) :left) check
              (let ((r1 (funcall (funcall (funcall (term_coder-encode input1) *prim-cx*) g) (first args))))
                (if (eq (first r1) :left) (wrap-other-error *prim-cx* r1)
                    (let ((result (funcall (funcall (term_coder-decode output) *prim-cx*) (funcall compute (second r1)))))
                      (wrap-other-error *prim-cx* result))))))))))

(defun prim2 (pname compute variables input1 input2 output &optional constraints)
  "Create a 2-argument primitive function."
  (make-primitive (build-prim-def pname variables (list input1 input2) output constraints)
    (lambda (g)
      (lambda (args)
        (let ((check (funcall (funcall (funcall hydra_core_extract_model_n_args pname) 2) args)))
          (if (eq (first check) :left) check
              (let ((r1 (funcall (funcall (funcall (term_coder-encode input1) *prim-cx*) g) (first args))))
                (if (eq (first r1) :left) (wrap-other-error *prim-cx* r1)
                    (let ((r2 (funcall (funcall (funcall (term_coder-encode input2) *prim-cx*) g) (second args))))
                      (if (eq (first r2) :left) (wrap-other-error *prim-cx* r2)
                          (let ((result (funcall (funcall (term_coder-decode output) *prim-cx*) (funcall (funcall compute (second r1)) (second r2)))))
                            (wrap-other-error *prim-cx* result))))))))))))

(defun prim3 (pname compute variables input1 input2 input3 output &optional constraints)
  "Create a 3-argument primitive function."
  (make-primitive (build-prim-def pname variables (list input1 input2 input3) output constraints)
    (lambda (g)
      (lambda (args)
        (let ((check (funcall (funcall (funcall hydra_core_extract_model_n_args pname) 3) args)))
          (if (eq (first check) :left) check
              (let ((r1 (funcall (funcall (funcall (term_coder-encode input1) *prim-cx*) g) (first args))))
                (if (eq (first r1) :left) (wrap-other-error *prim-cx* r1)
                    (let ((r2 (funcall (funcall (funcall (term_coder-encode input2) *prim-cx*) g) (second args))))
                      (if (eq (first r2) :left) (wrap-other-error *prim-cx* r2)
                          (let ((r3 (funcall (funcall (funcall (term_coder-encode input3) *prim-cx*) g) (third args))))
                            (if (eq (first r3) :left) (wrap-other-error *prim-cx* r3)
                                (let ((result (funcall (funcall (term_coder-decode output) *prim-cx*) (funcall (funcall (funcall compute (second r1)) (second r2)) (second r3)))))
                                  (wrap-other-error *prim-cx* result))))))))))))))
