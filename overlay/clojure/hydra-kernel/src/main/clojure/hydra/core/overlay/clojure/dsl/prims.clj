(ns hydra.core.overlay.clojure.dsl.prims
  (:require [hydra.core.model :refer :all]
            [hydra.core.graph :refer :all]
            [hydra.core.typing :refer :all]
            [hydra.core.errors :refer :all]
            [hydra.core.packaging :refer :all]
            [hydra.core.scoping :refer [hydra_core_scoping_type_scheme_to_term_signature]]
            [hydra.core.lib.defaults]
            [hydra.core.reduction]
            [hydra.core.overlay.clojure.lib.ordering])
  (:import [hydra.core.model hydra_core_model_function_type hydra_core_model_type_scheme
                       hydra_core_model_application hydra_core_model_injection hydra_core_model_field
                       hydra_core_model_either_type hydra_core_model_map_type hydra_core_model_pair_type
                       hydra_core_model_type_variable_constraints]
           [hydra.core.graph hydra_core_graph_primitive hydra_core_graph_term_coder]
           [hydra.core.packaging hydra_core_packaging_primitive_definition]
           [hydra.core.errors hydra_core_errors_other_error]
           [hydra.core.overlay.clojure.lib.ordering OrderedTerm]))

;; Empty InferenceContext placeholder. After #446 the primitive implementation
;; carrier no longer receives an InferenceContext, but the coder encode/decode
;; functions still take one as their first argument. Mirror the Haskell host's
;; `primCx = emptyInferenceContext` and the Python host's
;; `PRIM_CX = InferenceContext(fresh_type_variable_count=0, trace=())`.
(def ^:private prim-cx (->hydra_core_typing_inference_context 0 (list)))

;; Type scheme helpers -- the reducer uses primitive arity (from TypeScheme)
;; to decide how many args to collect before calling the implementation.

(defn- make-arity-type
  "Build a dummy function type with the given arity.
   Arity 0 → :unit, arity 1 → :unit → :unit, arity 2 → :unit → :unit → :unit, etc."
  [n]
  (if (<= n 0)
    (list :unit)
    (list :function (->hydra_core_model_function_type (list :unit) (make-arity-type (dec n))))))

(defn- make-type-scheme
  "Build a TypeScheme with the correct arity for primitive dispatch."
  [arity]
  (->hydra_core_model_type_scheme [] (make-arity-type arity) {}))

(defn- collect-type-vars-ordered
  "Collect type variable names from a Hydra type in order of first appearance."
  [typ]
  (let [seen (atom #{})
        result (atom [])
        visit (fn visit [t]
                (when (and (sequential? t) (seq t))
                  (case (first t)
                    :variable (let [v (second t)]
                                (when-not (@seen v)
                                  (swap! seen conj v)
                                  (swap! result conj v)))
                    :function (let [ft (second t)]
                                (visit (:domain ft))
                                (visit (:codomain ft)))
                    :list (visit (second t))
                    :set (visit (second t))
                    :optional (visit (second t))
                    :map (let [mt (second t)]
                           (visit (:keys mt))
                           (visit (:values mt)))
                    :pair (let [pt (second t)]
                            (visit (:first pt))
                            (visit (:second pt)))
                    :either (let [et (second t)]
                              (visit (:left et))
                              (visit (:right et)))
                    nil)))]
    (visit typ)
    @result))

(defn- wrap-constraints
  "Convert class-name strings to TypeClassConstraint.simple variants (#156)."
  [classes]
  (mapv (fn [c] (list :simple c)) classes))

(defn- build-type-scheme
  "Build a TypeScheme from TermCoder types. Uses the actual types from
   the TermCoders to construct proper function types for inference.
   Auto-detects type variables from the types.
   Optional constraints: map of var-name -> seq of class names."
  ([variables inputs output] (build-type-scheme variables inputs output nil))
  ([variables inputs output constraints]
   (let [out-type (or (:type output) (list :unit))
         fun-type (reduce (fn [result-type input-tc]
                            (let [in-type (or (:type input-tc) (list :unit))]
                              (list :function (->hydra_core_model_function_type in-type result-type))))
                          out-type
                          (reverse inputs))
         ;; Auto-detect type variables in order of first appearance.
         ;; Exclude qualified names (containing dots) — those are nominal type references, not parameters.
         detected-vars (filterv #(not (.contains ^String % ".")) (collect-type-vars-ordered fun-type))
         vars (if (seq variables) (vec variables) (vec detected-vars))
         ;; Build constraints map: {name -> TypeVariableConstraints}. Wrap each class name
         ;; into a TypeClassConstraint.simple variant per #156. TypeScheme.constraints is a
         ;; plain Map (#683); an empty map means "no constraints".
         constraint-map (into {} (map (fn [[k v]]
                                        [k (->hydra_core_model_type_variable_constraints (wrap-constraints v))])
                                      constraints))]
     (->hydra_core_model_type_scheme vars fun-type constraint-map))))

(defonce kernel-prim-defs
  ;; Generated hydra.core.lib.* PrimitiveDefinitions by primitive name, recorded by libraries/prim-name (#814).
  (atom {}))

(defn- kernel-type-variable-order
  "The kernel's declared type-variable order for `pname` (#814). Type-scheme variable order is
   significant: applyTypeArgumentsToType peels foralls left-to-right, so auto-detected
   first-appearance order (e.g. [x z y] for mapList) swaps type arguments relative to the kernel's
   [x y z]. Returns `variables` when given explicitly, else the kernel definition's type parameters when
   they name the same variables as those detected from the coders' types, else nil (auto-detect)."
  [pname variables inputs output]
  (if (seq variables)
    variables
    (when-let [d (get @kernel-prim-defs pname)]
      (let [kernel-vars (mapv :name (:type_parameters (:signature d)))
            fun-type (reduce (fn [result-type input-tc]
                               (list :function (->hydra_core_model_function_type
                                                (or (:type input-tc) (list :unit)) result-type)))
                             (or (:type output) (list :unit))
                             (reverse inputs))
            detected (filterv #(not (.contains ^String % ".")) (collect-type-vars-ordered fun-type))]
        (when (= (set kernel-vars) (set detected))
          kernel-vars)))))

(defn- build-prim-def
  "Build a PrimitiveDefinition (#156 shape) from name + signature."
  [pname variables inputs output constraints]
  (let [ts (build-type-scheme (kernel-type-variable-order pname variables inputs output)
                              inputs output constraints)
        sig (hydra_core_scoping_type_scheme_to_term_signature ts)]
    (->hydra_core_packaging_primitive_definition pname (list :none) sig true true (list :none))))

(defn lazy-args
  "Mirror of Hydra.Core.Dsl.Prims.lazyArgs: mark the given (0-based) parameter
   positions of `prim`'s signature as lazy. Used at registration sites to
   record which arguments coders must thunk in hosts that distinguish strict
   from lazy evaluation (#391). Without this, Lisp-coder emission for
   optionals_match / eithers_fromLeft / etc. inlines the default expression
   eagerly, which infinite-recurses for tail-recursive defaults (e.g. the
   primitive_derivative lookup in differentiation.clj)."
  [idxs prim]
  (let [idx-set (set idxs)
        def_ (:definition prim)
        sig (:signature def_)
        params (:parameters sig)
        new-params (vec (map-indexed
                          (fn [i p]
                            (if (idx-set i) (assoc p :is_lazy true) p))
                          params))
        new-sig (assoc sig :parameters new-params)
        new-def (assoc def_ :signature new-sig)]
    (assoc prim :definition new-def)))

(defn lazy-args
  "Mirror of Hydra.Core.Dsl.Prims.lazyArgs: mark the given (0-based) parameter
   positions of `prim`'s signature as lazy. Used at registration sites to
   record which arguments coders must thunk in hosts that distinguish strict
   from lazy evaluation (#391). Without this, Lisp-coder emission for
   optionals_match / eithers_fromLeft / etc. inlines the default expression
   eagerly, which infinite-recurses for tail-recursive defaults (e.g. the
   primitive_derivative lookup in differentiation.clj)."
  [idxs prim]
  (let [idx-set (set idxs)
        def_ (:definition prim)
        sig (:signature def_)
        params (:parameters sig)
        new-params (vec (map-indexed
                          (fn [i p]
                            (if (idx-set i) (assoc p :is_lazy true) p))
                          params))
        new-sig (assoc sig :parameters new-params)
        new-def (assoc def_ :signature new-sig)]
    (assoc prim :definition new-def)))

(defn with-default-implementation
  "Attach the kernel's portable defaultImplementation (hydra.core.lib.defaults) to `prim`'s definition,
   keeping its native implementation. Lets the reducer honor `prim`'s lazy parameters by instantiating
   the default term instead of calling the native (#927)."
  [prim]
  (let [def_ (:definition prim)
        pname (:name def_)
        default-impl (get @(ns-resolve 'hydra.core.lib.defaults 'hydra_core_lib_defaults_default_implementations) pname)]
    (when (nil? default-impl)
      (throw (ex-info (str "with-default-implementation: no defaultImplementation for " pname) {})))
    (assoc prim :definition (assoc def_ :default_implementation (list :given default-impl)))))

;; Error helpers

(defn- other-err [msg]
  (list :other (->hydra_core_errors_other_error msg)))

(defn- wrap-other
  "Pass through Either Error results (no wrapping needed after InContext removal)."
  [result]
  result)

;; TermCoder constructors -- each returns a TermCoder record with :type, :encode, :decode

(defn tc-bigint []
  (->hydra_core_graph_term_coder
   (list :literal (list :integer (list :bigint nil)))
   (fn [cx g t] ((@(ns-resolve 'hydra.core.extract.model 'hydra_core_extract_model_bigint) g) t))
   (fn [cx v] (list :right (list :literal (list :integer (list :bigint v)))))))

(defn tc-decimal []
  (->hydra_core_graph_term_coder
   (list :literal (list :decimal nil))
   (fn [cx g t] ((@(ns-resolve 'hydra.core.extract.model 'hydra_core_extract_model_decimal) g) t))
   (fn [cx v] (list :right (list :literal (list :decimal (bigdec v)))))))

(defn tc-boolean []
  (->hydra_core_graph_term_coder
   (list :literal (list :boolean nil))
   (fn [cx g t] ((@(ns-resolve 'hydra.core.extract.model 'hydra_core_extract_model_boolean) g) t))
   (fn [cx v] (list :right (list :literal (list :boolean v))))))

(defn tc-float32 []
  (->hydra_core_graph_term_coder
   (list :literal (list :float (list :float32 nil)))
   (fn [cx g t] ((@(ns-resolve 'hydra.core.extract.model 'hydra_core_extract_model_float32) g) t))
   (fn [cx v] (list :right (list :literal (list :float (list :float32 v)))))))

(defn tc-float64 []
  (->hydra_core_graph_term_coder
   (list :literal (list :float (list :float64 nil)))
   (fn [cx g t] ((@(ns-resolve 'hydra.core.extract.model 'hydra_core_extract_model_float64) g) t))
   (fn [cx v] (list :right (list :literal (list :float (list :float64 (double v))))))))

(defn tc-int8 []
  (->hydra_core_graph_term_coder
   (list :literal (list :integer (list :int8 nil)))
   (fn [cx g t] ((@(ns-resolve 'hydra.core.extract.model 'hydra_core_extract_model_int8) g) t))
   (fn [cx v] (list :right (list :literal (list :integer (list :int8 v)))))))

(defn tc-int16 []
  (->hydra_core_graph_term_coder
   (list :literal (list :integer (list :int16 nil)))
   (fn [cx g t] ((@(ns-resolve 'hydra.core.extract.model 'hydra_core_extract_model_int16) g) t))
   (fn [cx v] (list :right (list :literal (list :integer (list :int16 v)))))))

(defn tc-int32 []
  (->hydra_core_graph_term_coder
   (list :literal (list :integer (list :int32 nil)))
   (fn [cx g t] ((@(ns-resolve 'hydra.core.extract.model 'hydra_core_extract_model_int32) g) t))
   (fn [cx v] (list :right (list :literal (list :integer (list :int32 v)))))))

(defn tc-int64 []
  (->hydra_core_graph_term_coder
   (list :literal (list :integer (list :int64 nil)))
   (fn [cx g t] ((@(ns-resolve 'hydra.core.extract.model 'hydra_core_extract_model_int64) g) t))
   (fn [cx v] (list :right (list :literal (list :integer (list :int64 v)))))))

(defn tc-uint8 []
  (->hydra_core_graph_term_coder
   (list :literal (list :integer (list :uint8 nil)))
   (fn [cx g t] ((@(ns-resolve 'hydra.core.extract.model 'hydra_core_extract_model_uint8) g) t))
   (fn [cx v] (list :right (list :literal (list :integer (list :uint8 v)))))))

(defn tc-uint16 []
  (->hydra_core_graph_term_coder
   (list :literal (list :integer (list :uint16 nil)))
   (fn [cx g t] ((@(ns-resolve 'hydra.core.extract.model 'hydra_core_extract_model_uint16) g) t))
   (fn [cx v] (list :right (list :literal (list :integer (list :uint16 v)))))))

(defn tc-uint32 []
  (->hydra_core_graph_term_coder
   (list :literal (list :integer (list :uint32 nil)))
   (fn [cx g t] ((@(ns-resolve 'hydra.core.extract.model 'hydra_core_extract_model_uint32) g) t))
   (fn [cx v] (list :right (list :literal (list :integer (list :uint32 v)))))))

(defn tc-uint64 []
  (->hydra_core_graph_term_coder
   (list :literal (list :integer (list :uint64 nil)))
   (fn [cx g t] ((@(ns-resolve 'hydra.core.extract.model 'hydra_core_extract_model_uint64) g) t))
   (fn [cx v] (list :right (list :literal (list :integer (list :uint64 v)))))))

(defn tc-string []
  (->hydra_core_graph_term_coder
   (list :literal (list :string nil))
   (fn [cx g t] ((@(ns-resolve 'hydra.core.extract.model 'hydra_core_extract_model_string) g) t))
   (fn [cx v] (list :right (list :literal (list :string v))))))

(defn tc-binary []
  (->hydra_core_graph_term_coder
   (list :literal (list :binary nil))
   (fn [cx g t] ((@(ns-resolve 'hydra.core.extract.model 'hydra_core_extract_model_binary) g) t))
   (fn [cx v] (list :right (list :literal (list :binary v))))))

;; Container TermCoders

(defn tc-list [el-coder]
  (->hydra_core_graph_term_coder
   (list :list (:type el-coder))
   (fn [cx g t]
     (((@(ns-resolve 'hydra.core.extract.model 'hydra_core_extract_model_list_of) (fn [term] ((.encode el-coder) cx g term))) g) t))
   (fn [cx lst]
     (loop [items lst result []]
       (if (empty? items)
         (list :right (list :list (apply list (map #(second %) result))))
         (let [r ((.decode el-coder) cx (first items))]
           (if (= (first r) :left)
             r
             (recur (rest items) (conj result r)))))))))

(defn tc-set [el-coder]
  (->hydra_core_graph_term_coder
   (list :set (:type el-coder))
   (fn [cx g t]
     (((@(ns-resolve 'hydra.core.extract.model 'hydra_core_extract_model_set_of) (fn [term] ((.encode el-coder) cx g term))) g) t))
   (fn [cx s]
     (loop [items (seq s) result []]
       (if (empty? items)
         (list :right (list :set (into #{} (map #(second %) result))))
         (let [r ((.decode el-coder) cx (first items))]
           (if (= (first r) :left)
             r
             (recur (rest items) (conj result r)))))))))

(defn tc-map [key-coder val-coder]
  (->hydra_core_graph_term_coder
   (list :map (->hydra_core_model_map_type (:type key-coder) (:type val-coder)))
   (fn [cx g t]
     ((((@(ns-resolve 'hydra.core.extract.model 'hydra_core_extract_model_map)
         (fn [term] ((.encode key-coder) cx g term)))
        (fn [term] ((.encode val-coder) cx g term)))
       g) t))
   (fn [cx m]
     (loop [pairs (seq m) result {}]
       (if (empty? pairs)
         (list :right (list :map result))
         (let [[k v] (first pairs)
               kr ((.decode key-coder) cx k)]
           (if (= (first kr) :left)
             kr
             (let [vr ((.decode val-coder) cx v)]
               (if (= (first vr) :left)
                 vr
                 (recur (rest pairs) (assoc result (second kr) (second vr))))))))))))

(defn tc-optional [el-coder]
  (->hydra_core_graph_term_coder
   (list :optional (:type el-coder))
   (fn [cx g t]
     (((@(ns-resolve 'hydra.core.extract.model 'hydra_core_extract_model_optional_term)
        (fn [term] ((.encode el-coder) cx g term)))
       g) t))
   (fn [cx mv]
     (cond
       ;; nil or empty list → none
       (or (nil? mv) (and (sequential? mv) (empty? mv))) (list :right (list :optional nil))
       ;; (:none) → none
       (and (sequential? mv) (= (first mv) :none)) (list :right (list :optional nil))
       ;; (:given val) → given val
       (and (sequential? mv) (= (first mv) :given))
       (let [r ((.decode el-coder) cx (second mv))]
         (if (= (first r) :left) r (list :right (list :optional (second r)))))
       ;; bare value → given val
       :else
       (let [r ((.decode el-coder) cx mv)]
         (if (= (first r) :left) r (list :right (list :optional (second r)))))))))

(defn tc-either [left-coder right-coder]
  (->hydra_core_graph_term_coder
   (list :either (->hydra_core_model_either_type (:type left-coder) (:type right-coder)))
   (fn [cx g t]
     ((((@(ns-resolve 'hydra.core.extract.model 'hydra_core_extract_model_either_term)
         (fn [term] ((.encode left-coder) cx g term)))
        (fn [term] ((.encode right-coder) cx g term)))
       g) t))
   (fn [cx ev]
     (if (= (first ev) :left)
       (let [r ((.decode left-coder) cx (second ev))]
         (if (= (first r) :left) r
             (list :right (list :either (list :left (second r))))))
       (let [r ((.decode right-coder) cx (second ev))]
         (if (= (first r) :left) r
             (list :right (list :either (list :right (second r))))))))))

(defn tc-pair [first-coder second-coder]
  (->hydra_core_graph_term_coder
   (list :pair (->hydra_core_model_pair_type (:type first-coder) (:type second-coder)))
   (fn [cx g t]
     ((((@(ns-resolve 'hydra.core.extract.model 'hydra_core_extract_model_pair)
         (fn [term] ((.encode first-coder) cx g term)))
        (fn [term] ((.encode second-coder) cx g term)))
       g) t))
   (fn [cx p]
     (let [fr ((.decode first-coder) cx (first p))]
       (if (= (first fr) :left) fr
           (let [sr ((.decode second-coder) cx (second p))]
             (if (= (first sr) :left) sr
                 (list :right (list :pair (list (second fr) (second sr)))))))))))

;; Effectful / nominal type coders (#494)
;;
;; effect<t> is transparent in the Lisp dialects (effect<t> = t), so tc-effect reuses the inner
;; coder's encode/decode and only changes the reported :type. tc-unit and tc-named provide the
;; unit and nominal-by-name (e.g. hydra.core.file.FilePath) types used by the files/text signatures.
;; These coders exist so the standard library can register the effectful primitives' type schemes
;; for inference name-resolution; the real I/O is performed by the relocated hydra.core.overlay.clojure.lib.*
;; runtimes (reached via the bootstrap redirect), not through these stub primitive impls.

(defn tc-effect
  "TermCoder for effect<t>. Transparent: encode/decode pass through the inner coder."
  [inner-coder]
  (->hydra_core_graph_term_coder
   (list :effect (:type inner-coder))
   (fn [cx g t] ((.encode inner-coder) cx g t))
   (fn [cx v] ((.decode inner-coder) cx v))))

(defn tc-unit
  "TermCoder for the unit type. Represents the unit value as nil at the native level."
  []
  (->hydra_core_graph_term_coder
   (list :unit nil)
   (fn [cx g t] (list :right nil))
   (fn [cx v] (list :right (list :unit)))))

(defn tc-named
  "TermCoder for a nominal type referenced by name (e.g. hydra.core.file.FilePath). Passes terms
   through unchanged; used only for the type-scheme of registered effectful primitives."
  [type-name]
  (->hydra_core_graph_term_coder
   (list :variable type-name)
   (fn [cx g t] (list :right t))
   (fn [cx t] (list :right t))))

(defn tc-void
  "TermCoder for the void type. Never legitimately exercised: void has no inhabitants."
  []
  (->hydra_core_graph_term_coder
   (list :void nil)
   (fn [cx g t] (list :right t))
   (fn [cx t] (list :right t))))

;; Term/variable passthrough coders

(defn tc-variable
  "TermCoder for type variables -- just passes terms through unchanged."
  [_name]
  (->hydra_core_graph_term_coder
   (list :variable _name)
   (fn [cx g t] (list :right t))
   (fn [cx t] (list :right t))))

;; Ordered term coders (#848): a compared value becomes an OrderedTerm carrying its order key, computed by
;; the generated hydra.core.ordering.termOrderKey with the graph in hand. tc-ordered-key also removes
;; annotations from the stored term at every depth, for map keys and set elements.
(defn- generated-fn [ns-sym var-sym]
  (deref (or (resolve var-sym) (ns-resolve ns-sym var-sym))))

(defn- ordered-encoder [strip?]
  (fn [cx g t]
    (let [r (((generated-fn 'hydra.core.ordering 'hydra_core_ordering_term_order_key) g) t)]
      (if (= (first r) :left)
        r
        (list :right (hydra.core.overlay.clojure.lib.ordering.OrderedTerm.
                       (second r)
                       (if strip?
                         ((generated-fn 'hydra.core.strip 'hydra_core_strip_remove_term_annotations) t)
                         t)))))))

(defn tc-ordered
  "TermCoder for a type variable whose values are compared by their order key."
  [_name]
  (->hydra_core_graph_term_coder
   (list :variable _name)
   (ordered-encoder false)
   (fn [cx v] (list :right (.-value ^hydra.core.overlay.clojure.lib.ordering.OrderedTerm v)))))

(defn tc-ordered-key
  "TermCoder for a map key or set element: compared by its order key, stored without annotations."
  [_name]
  (->hydra_core_graph_term_coder
   (list :variable _name)
   (ordered-encoder true)
   (fn [cx v] (list :right (.-value ^hydra.core.overlay.clojure.lib.ordering.OrderedTerm v)))))

(defn tc-term []
  (->hydra_core_graph_term_coder
   (list :variable "hydra.core.model.Term")
   (fn [cx g t] (list :right t))
   (fn [cx t] (list :right t))))

;; Comparison coder
(defn tc-comparison []
  (->hydra_core_graph_term_coder
   (list :variable "hydra.core.util.Comparison")
   (fn [cx g t]
     ;; Extract a comparison union variant
     (let [r ((@(ns-resolve 'hydra.core.extract.model 'hydra_core_extract_model_unit_variant) "hydra.core.util.Comparison") g t)]
       (if (= (first r) :left)
         r
         (let [variant-name (second r)]
           (cond
             (= variant-name "lessThan")    (list :right :lt)
             (= variant-name "equalTo")     (list :right :eq)
             (= variant-name "greaterThan") (list :right :gt)
             :else (list :left (other-err (str "unknown comparison: " variant-name))))))))
   (fn [cx c]
     (let [variant-name (cond
                          ;; Comparison union: (list :less_than nil), etc.
                          (and (sequential? c) (= (first c) :less_than)) "lessThan"
                          (and (sequential? c) (= (first c) :equal_to)) "equalTo"
                          (and (sequential? c) (= (first c) :greater_than)) "greaterThan"
                          ;; Legacy: keyword or integer
                          (or (= c :lt) (and (number? c) (neg? c))) "lessThan"
                          (or (= c :eq) (and (number? c) (zero? c))) "equalTo"
                          (or (= c :gt) (and (number? c) (pos? c))) "greaterThan"
                          :else (throw (IllegalArgumentException. (str "not a comparison: " c))))]
       (list :right (list :inject (->hydra_core_model_injection "hydra.core.util.Comparison"
                                   (->hydra_core_model_field variant-name (list :unit)))))))))

;; Function coders

(defn tc-function
  "TermCoder for function types -- not actually encodable/decodable."
  [_dom _cod]
  (->hydra_core_graph_term_coder
   (list :function (->hydra_core_model_function_type (:type _dom) (:type _cod)))
   (fn [cx g t] (list :left (other-err "cannot encode term to a function")))
   (fn [cx v] (list :left (other-err "cannot decode functions to terms")))))

(defn tc-function-with-reduce
  "TermCoder for function types, using a reducer to bridge term-level functions
   to native functions. The reduce parameter should be (fn [cx g term] -> Either)."
  [reduce-fn dom cod]
  (->hydra_core_graph_term_coder
   (list :function (->hydra_core_model_function_type (:type dom) (:type cod)))
   (fn [cx g fun-term]
     (list :right
           (fn [x]
             (let [arg-result ((.decode dom) cx x)]
               (when (= (first arg-result) :left)
                 (throw (RuntimeException. "function_with_reduce: failed to encode argument")))
               (let [arg-term (second arg-result)
                     app-term (list :application (->hydra_core_model_application fun-term arg-term))
                     reduce-result (reduce-fn cx g app-term)]
                 (when (= (first reduce-result) :left)
                   (throw (RuntimeException. "function_with_reduce: failed to reduce application")))
                 (let [result-term (second reduce-result)
                       decode-result ((.encode cod) cx g result-term)]
                   (when (= (first decode-result) :left)
                     (throw (RuntimeException. "function_with_reduce: failed to decode result")))
                   (second decode-result)))))))
   (fn [cx v] (list :left (other-err "cannot decode functions to terms")))))

;; Primitive constructors

(defn default-fallback-primitive
  "Build a Primitive for a kernel primitive with no native Clojure implementation, but which
   declares a portable, cross-compilable defaultImplementation term (see
   hydra.core.lib.defaults/hydra_core_lib_defaults_default_implementations). Its implementation folds call
   args into an Application chain over the term and evaluates via reduceTerm, rather than running
   hand-written Clojure logic.

   Note: the default term is already real and directly reducible (a `(list :lambda ...)` value),
   not an encoded/reified term-as-data requiring a decode step — confirmed by comparing
   defaults.clj's entries against encode/core.clj's real Lambda case (which produces
   `(list :inject (->hydra_core_model_injection ...))`). Mirrors the Java/Python/Scala fallback
   (#609 Stage 2/3). `variables`/`inputs`/`output` mirror prim1/prim2's build-type-scheme args
   (TermCoder-shaped) — used only to build the PrimitiveDefinition's signature; the runtime
   implementation ignores the coders entirely (no encode/decode round-trip through native types —
   the default term already speaks in Term-space)."
  ([pname variables inputs output] (default-fallback-primitive pname variables inputs output nil))
  ([pname variables inputs output constraints]
   (let [ts (build-type-scheme (kernel-type-variable-order pname variables inputs output)
                               inputs output constraints)
         sig (hydra_core_scoping_type_scheme_to_term_signature ts)
         default-impl (get @(ns-resolve 'hydra.core.lib.defaults 'hydra_core_lib_defaults_default_implementations) pname)
         _ (when (nil? default-impl)
             (throw (ex-info (str "default-fallback-primitive: no defaultImplementation for " pname) {})))
         definition (->hydra_core_packaging_primitive_definition pname (list :none) sig true true (list :given default-impl))]
     (->hydra_core_graph_primitive
      definition
      (fn [g] (fn [args]
        (let [applied (reduce (fn [fn-term arg] (list :application (->hydra_core_model_application fn-term arg)))
                               default-impl args)
              reduce-fn @(ns-resolve 'hydra.core.reduction 'hydra_core_reduction_reduce_term)]
          ((((reduce-fn prim-cx) g) true) applied))))))))

(defn default-fallback-primitive-from-definition
  "Like default-fallback-primitive, but takes the kernel's generated PrimitiveDefinition (which
   already carries its signature and a :given default implementation) verbatim, so no
   hand-written coder types are needed (#814: kernel primitives with portable defaults, e.g.
   sets.filter, were simply unregistered and the Java coder rejected references to them)."
  [definition]
  (let [default-impl (second (:default_implementation definition))]
    (->hydra_core_graph_primitive
     definition
     (fn [g] (fn [args]
       (let [applied (reduce (fn [fn-term arg] (list :application (->hydra_core_model_application fn-term arg)))
                              default-impl args)
             reduce-fn @(ns-resolve 'hydra.core.reduction 'hydra_core_reduction_reduce_term)]
         ((((reduce-fn prim-cx) g) true) applied)))))))

(defn prim0
  "Create a 0-argument primitive function."
  ([pname value-fn _variables output]
   (prim0 pname value-fn _variables output nil))
  ([pname value-fn _variables output constraints]
   (->hydra_core_graph_primitive
    (build-prim-def pname _variables [] output constraints)
    (fn [g] (fn [args]
      (let [result ((.decode output) prim-cx (value-fn))]
        (wrap-other result)))))))

(defn prim1
  "Create a 1-argument primitive function."
  ([pname compute _variables input1 output]
   (prim1 pname compute _variables input1 output nil))
  ([pname compute _variables input1 output constraints]
   (->hydra_core_graph_primitive
    (build-prim-def pname _variables [input1] output constraints)
    (fn [g] (fn [args]
      (let [check (((@(ns-resolve 'hydra.core.extract.model 'hydra_core_extract_model_n_args) pname) 1) args)]
        (if (= (first check) :left)
          check
          (let [r1 ((.encode input1) prim-cx g (first args))]
            (if (= (first r1) :left)
              (wrap-other r1)
              (let [result ((.decode output) prim-cx (compute (second r1)))]
                (wrap-other result)))))))))))

(defn prim2
  "Create a 2-argument primitive function."
  ([pname compute _variables input1 input2 output]
   (prim2 pname compute _variables input1 input2 output nil))
  ([pname compute _variables input1 input2 output constraints]
  (->hydra_core_graph_primitive
   (build-prim-def pname _variables [input1 input2] output constraints)
   (fn [g] (fn [args]
     (let [check (((@(ns-resolve 'hydra.core.extract.model 'hydra_core_extract_model_n_args) pname) 2) args)]
       (if (= (first check) :left)
         check
         (let [r1 ((.encode input1) prim-cx g (first args))]
           (if (= (first r1) :left)
             (wrap-other r1)
             (let [r2 ((.encode input2) prim-cx g (second args))]
               (if (= (first r2) :left)
                 (wrap-other r2)
                 (let [result ((.decode output) prim-cx (compute (second r1) (second r2)))]
                   (wrap-other result)))))))))))))

(defn prim3
  "Create a 3-argument primitive function."
  ([pname compute _variables input1 input2 input3 output]
   (prim3 pname compute _variables input1 input2 input3 output nil))
  ([pname compute _variables input1 input2 input3 output constraints]
  (->hydra_core_graph_primitive
   (build-prim-def pname _variables [input1 input2 input3] output constraints)
   (fn [g] (fn [args]
     (let [check (((@(ns-resolve 'hydra.core.extract.model 'hydra_core_extract_model_n_args) pname) 3) args)]
       (if (= (first check) :left)
         check
         (let [r1 ((.encode input1) prim-cx g (first args))]
           (if (= (first r1) :left)
             (wrap-other r1)
             (let [r2 ((.encode input2) prim-cx g (second args))]
               (if (= (first r2) :left)
                 (wrap-other r2)
                 (let [r3 ((.encode input3) prim-cx g (nth args 2))]
                   (if (= (first r3) :left)
                     (wrap-other r3)
                     (let [result ((.decode output) prim-cx (compute (second r1) (second r2) (second r3)))]
                       (wrap-other result)))))))))))))))
