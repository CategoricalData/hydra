;;; Hydra Common Lisp test entry point
;;;
;;; Usage: cd hydra-common-lisp && sbcl --load src/test/common-lisp/run-tests.lisp

(in-package :cl-user)

;; Ensure floats are read as double-precision by default.
;; Generated test data contains decimal literals like 3.141592653589793 without
;; a d0 suffix. Without this setting, SBCL reads them as single-float, losing precision.
(setf *read-default-float-format* 'double-float)

;; Disable IEEE-754 floating-point traps. macOS SBCL leaves these disabled by
;; default, so NaN- and overflow-producing operations return quiet NaN/Inf.
;; Linux SBCL leaves them enabled, so the same operations raise
;; FLOATING-POINT-INVALID-OPERATION at load time when generated test data
;; contains expressions like (sqrt -1) or (log 0). Hydra's IEEE-754 semantics
;; require quiet NaN/Inf, so we explicitly disable the traps here.
#+sbcl
(sb-int:set-floating-point-modes :traps nil)

;; Load cl-ppcre for regex support. Required by the regex test suite —
;; fail loudly if it cannot be loaded, since silently skipping would let
;; regex tests run with broken primitives.
;;
;; Search path priority:
;;   1. ~/quicklisp/dists/quicklisp/software/  (developer/local installs)
;;   2. /usr/share/common-lisp/source/         (Debian/Ubuntu apt package)
(require :asdf)
(let ((trees nil)
      (ql-software (merge-pathnames "quicklisp/dists/quicklisp/software/"
                                    (user-homedir-pathname)))
      (system-cl  #P"/usr/share/common-lisp/source/"))
  (when (probe-file ql-software) (push ql-software trees))
  (when (probe-file system-cl)   (push system-cl trees))
  (when trees
    (funcall (intern "INITIALIZE-SOURCE-REGISTRY" :asdf)
             `(:source-registry
                ,@(mapcar (lambda (d) `(:tree ,d)) trees)
                :inherit-configuration))))
(funcall (intern "LOAD-SYSTEM" :asdf) :cl-ppcre :verbose nil)

;; Determine the base directory (hydra-common-lisp/)
;; *hydra-cl-head* = heads/lisp/common-lisp/ (hand-written sources)
(defvar *hydra-cl-head*
  (make-pathname :directory (butlast (pathname-directory *load-truename*) 3)
                 :defaults *load-truename*))

;; *hydra-cl-pkg* = packages/hydra-lisp/hydra-common-lisp/ (generated content)
;; This is the cwd when invoked from the shared run-tests.sh runner.
(defvar *hydra-cl-pkg* *default-pathname-defaults*)

(defun hydra-path (relative)
  "Resolve a path relative to the package directory (generated content)."
  (merge-pathnames relative *hydra-cl-pkg*))

(defun hydra-head-path (relative)
  "Resolve a path relative to the head directory (hand-written content)."
  (merge-pathnames relative *hydra-cl-head*))

;; #434: the hand-written Common Lisp runtime (prelude, prims, loader, lib/*,
;; …) now lives in overlay/common-lisp/ and is COPIED into the dist tree by the
;; assembler. The head loads it from dist/, never from heads/ or overlay/. The
;; dist main hydra dir is dist/common-lisp/hydra-kernel/src/main/common-lisp/hydra/core/,
;; or — in the bootstrap demo's flat layout — <HYDRA_LISP_DIST_BASE>/src/main/
;; common-lisp/hydra/core/. (Computed here so the runtime loads below can use it,
;; before *hydra-gen-main-dir* is set by the loader.)
;; #729: the module-grammar rename moved the hydra.core.* kernel (incl. the
;; hand-written overlay runtime, which is copied under the hydra.core.overlay.*
;; namespace) down one level into a hydra/core/ subdirectory.
(defvar *hydra-cl-dist-base-env*
  (let ((v (sb-ext:posix-getenv "HYDRA_LISP_DIST_BASE")))
    (when (and v (> (length v) 0))
      (if (eql (char v (1- (length v))) #\/) v (concatenate 'string v "/")))))
(defvar *hydra-cl-dist-main*
  (if *hydra-cl-dist-base-env*
      (merge-pathnames "src/main/common-lisp/hydra/core/" *hydra-cl-dist-base-env*)
      (merge-pathnames "../../../dist/common-lisp/hydra-kernel/src/main/common-lisp/hydra/core/"
                       *hydra-cl-head*)))
(defun hydra-dist-main-path (relative)
  "Resolve a runtime file relative to the dist main hydra/core/ dir (the overlay copy)."
  (merge-pathnames relative *hydra-cl-dist-main*))

;; ============================================================================
;; 1. Load prelude (alist-based struct system)
;; ============================================================================
(format t "~%Loading prelude...~%")
(load (hydra-dist-main-path "prelude.lisp"))

;; ============================================================================
;; 2. Load native primitive libraries
;; ============================================================================
;; #434/#473: the hand-written runtime lives under the dialect tier
;; hydra/common_lisp/lib/ (sibling of the generated hydra/lib/ def-modules), so
;; plain cl:load it here. The generated hydra.lib.* PrimitiveDefinition modules
;; (which own hydra/lib/) are loaded later by hydra-load-gen-main via the
;; rewriting loader.
(format t "Loading native libraries...~%")
;; #501: the native CL runtime lib impls moved from hydra/common_lisp/lib/ to the
;; renamed overlay namespace hydra/overlay/common_lisp/lib/. Load from there.
(dolist (f '("overlay/common_lisp/lib/equality.lisp"
             "overlay/common_lisp/lib/maps.lisp"
             "overlay/common_lisp/lib/sets.lisp"
             "overlay/common_lisp/lib/lists.lisp"
             "overlay/common_lisp/lib/strings.lisp"
             "overlay/common_lisp/lib/logic.lisp"
             "overlay/common_lisp/lib/math.lisp"
             "overlay/common_lisp/lib/chars.lisp"
             "overlay/common_lisp/lib/eithers.lisp"
             "overlay/common_lisp/lib/literals.lisp"
             "overlay/common_lisp/lib/optionals.lisp"
             "overlay/common_lisp/lib/pairs.lisp"
             "overlay/common_lisp/lib/regex.lisp"
             "overlay/common_lisp/lib/effects.lisp"
             "overlay/common_lisp/lib/files.lisp"
             "overlay/common_lisp/lib/functions.lisp"
             "overlay/common_lisp/lib/hashing.lisp"
             "overlay/common_lisp/lib/ordering.lisp"
             "overlay/common_lisp/lib/text.lisp"))
  (load (hydra-dist-main-path f)))

;; ============================================================================
;; 3. Load the loader + generated main modules
;; ============================================================================
(format t "Loading generated main modules...~%")
(load (hydra-dist-main-path "loader.lisp"))

;; Override *hydra-gen-main-dir* to point at the generated content.
;; Two layouts are supported:
;;   - Repo default: *hydra-cl-head* = heads/lisp/common-lisp/, generated
;;     content lives under <repo>/dist/common-lisp/hydra-kernel/src/main/common-lisp/hydra/core/.
;;   - Bootstrap demo: hand-written and generated content share the same
;;     <demo>/src/main/common-lisp/hydra/ tree. The demo runner sets
;;     HYDRA_LISP_DIST_BASE to point at the demo's generated kernel root
;;     (e.g. <demo>) so we can target <demo>/src/main/common-lisp/hydra/core/.
;; #729: hydra.core.* kernel modules (main + overlay copy) live one level
;; deeper, under hydra/core/, since the module-grammar rename.
(defvar *hydra-dist-base-env*
  (let ((v (sb-ext:posix-getenv "HYDRA_LISP_DIST_BASE")))
    (when (and v (> (length v) 0))
      ;; Ensure trailing slash so merge-pathnames treats it as a directory.
      (if (eql (char v (1- (length v))) #\/) v (concatenate 'string v "/")))))
(setf *hydra-gen-main-dir*
      (if *hydra-dist-base-env*
          (merge-pathnames "src/main/common-lisp/hydra/core/" *hydra-dist-base-env*)
          (merge-pathnames "../../../dist/common-lisp/hydra-kernel/src/main/common-lisp/hydra/core/"
                           *hydra-cl-head*)))

;; #546: the hydra.build.* main modules moved from hydra-kernel to the
;; hydra-build package, so they live under dist/common-lisp/hydra-build/... —
;; a separate tree the kernel gen-main walk above does not cover. Loaded via a
;; second hydra-load-gen-main call below. In the bootstrap-demo flat layout
;; (HYDRA_LISP_DIST_BASE set) all packages share one tree, so no second dir is
;; needed there.
(defvar *hydra-build-gen-main-dir*
  (if *hydra-dist-base-env*
      nil
      (merge-pathnames "../../../dist/common-lisp/hydra-build/src/main/common-lisp/hydra/"
                       *hydra-cl-head*)))

;; In the bootstrap demo, hand-written files (loader.lisp, prelude.lisp,
;; prims.lisp, lib/*.lisp, ...) live alongside generated files under the
;; same hydra/ tree (the demo uses a flat layout). They were already
;; loaded above via cl:load and must not be re-loaded by
;; (hydra-load-gen-main) — hydra-load-file rewrites cl:defstruct to the
;; alist-based hydra-defstruct, which can't represent rich features
;; (`:constructor`, `:type`, etc.) used by the hand-written primitives.
;; The hand-written runtime under common_lisp/lib/ is excluded from the
;; gen-main walk unconditionally by the loader itself (the common_lisp/ prefix
;; filter in hydra-load-gen-main); these entries cover the remaining top-level
;; hand-written files that only need skipping in the demo's flat layout.
(when *hydra-dist-base-env*
  (setf *hydra-skip-gen-main-files*
        '("loader.lisp" "prelude.lisp" "prims.lisp" "lazy.lisp"
          "struct-compat.lisp" "json-reader.lisp")))

;; Set function bindings for native library defvars (e.g. hydra_overlay_common_lisp_lib_maps_singleton)
;; so they can be called in function position in generated code.
(hydra-set-function-bindings)

(hydra-load-gen-main)

;; #546: load the hydra-build main modules (hydra.build.*) from their own
;; dist tree. Skipped in the bootstrap-demo flat layout (single shared tree).
(when *hydra-build-gen-main-dir*
  (hydra-load-gen-main *hydra-build-gen-main-dir*))

;; Set function bindings again for generated kernel defvars
(hydra-set-function-bindings)

;; #498: the system overlay impl evaluates its effect values at load time (each
;; effectful primitive is a defvar holding the computed value), and get_time
;; constructs a Timespec via make-hydra_core_time_timespec. That defstruct is defined
;; by the generated hydra/time.lisp loaded in (hydra-load-gen-main) above, so
;; system.lisp must load AFTER it (not in the early overlay lib dolist).
(load (hydra-dist-main-path "overlay/common_lisp/lib/system.lisp"))

;; ============================================================================
;; 3b. #533: validate the native runtime library set against the emitted
;;     expected-libraries.json (Option-A bridge, like languages.json).
;; ============================================================================
;; The canonical hydra.lib.<sub> set every self-hosting host must register lives
;; once in hydra.build.libraries and is emitted (bare names) to
;; dist/json/hydra-build/src/main/json/expected-libraries.json by update-json-manifest.
;; Here we fail LOUDLY, with the named culprit, if this host's native runtime is
;; missing any expected library — the #533 payoff. "Registered" is probed at the
;; RUNTIME level (is there a bound hydra_overlay_common_lisp_lib_<name>_* symbol?)
;; rather than by inspecting any hardcoded load list, so the check is immune to
;; drift between the loader's and this harness's native-lib dolists.
;;
;; The artifact lives in the hydra-build json dist tree, resolved as a sibling of
;; the head dir (repo layout) — the same ../../../dist/... idiom the test-data
;; base uses. In the bootstrap-demo flat layout (HYDRA_LISP_DIST_BASE set) the
;; hydra-build json tree is not assembled, so the check is skipped there.
(defvar *hydra-expected-libraries-json*
  (unless *hydra-cl-dist-base-env*
    (merge-pathnames
      "../../../dist/json/hydra-build/src/main/json/expected-libraries.json"
      *hydra-cl-head*)))

(defun hydra-native-library-registered-p (name)
  "True if this host's native runtime defines at least one symbol for the
   hydra.lib.<name> library, i.e. a bound HYDRA_OVERLAY_COMMON_LISP_LIB_<NAME>_*."
  (let ((prefix (string-upcase
                  (concatenate 'string "HYDRA_OVERLAY_COMMON_LISP_LIB_" name "_"))))
    (do-symbols (sym (find-package :cl-user))
      (let ((sname (symbol-name sym)))
        (when (and (>= (length sname) (length prefix))
                   (string= prefix (subseq sname 0 (length prefix)))
                   (boundp sym))
          (return-from hydra-native-library-registered-p t))))
    nil))

(defun hydra-validate-expected-libraries ()
  "Read expected-libraries.json and fail loudly if any expected hydra.lib.<sub>
   is not registered by this host's native runtime (#533)."
  (when (and *hydra-expected-libraries-json*
             (probe-file *hydra-expected-libraries-json*))
    (let* ((obj (json-read-file *hydra-expected-libraries-json*))
           (expected (cdr (assoc "expectedLibraries" obj :test #'string=)))
           (missing (remove-if #'hydra-native-library-registered-p expected)))
      (when missing
        (error "#533: Common Lisp host missing native runtime for hydra.lib: ~{~A~^, ~}~%~
                (expected-libraries.json declares ~A libraries; ~A not registered)"
               missing (length expected) (length missing)))
      (format t "#533: all ~A expected hydra.lib.* libraries registered.~%"
              (length expected)))))

;; json-read-file lives in json-reader.lisp; ensure it is available before use.
(let ((jr (hydra-dist-main-path "json-reader.lisp")))
  (when (probe-file jr) (load jr)))
(hydra-validate-expected-libraries)

;; ============================================================================
;; 4. Load primitive infrastructure and test runner
;; ============================================================================
(format t "Loading primitive infrastructure...~%")
(load (hydra-dist-main-path "prims.lisp"))
(load (hydra-dist-main-path "overlay/common_lisp/lib/libraries.lisp"))

(format t "Loading test runner...~%")
(load (hydra-head-path "src/test/common-lisp/hydra/test_runner.lisp"))

;; ============================================================================
;; 5. Load generated test data files in dependency order
;; ============================================================================
(format t "Loading generated test data...~%")

;; #729: hydra.core.test.* generated test data lives one level deeper, under
;; hydra/core/test/, since the module-grammar rename.
(defvar *test-data-base*
  (if *hydra-dist-base-env*
      (merge-pathnames "src/test/common-lisp/hydra/core/test/" *hydra-dist-base-env*)
      (merge-pathnames "../../../dist/common-lisp/hydra-kernel/src/test/common-lisp/hydra/core/test/"
                       *hydra-cl-head*)))

(defun load-test-file (relative)
  (let ((path (merge-pathnames relative *test-data-base*)))
    (when (probe-file path)
      (hydra-load-file path))))

;; #546: the hydra.core.test.build.* test data moved to the hydra-build package, so
;; it lives under dist/common-lisp/hydra-build/... rather than the kernel test
;; tree above. In the bootstrap-demo flat layout (HYDRA_LISP_DIST_BASE set) all
;; packages share one tree, so *test-data-base* already covers it.
(defvar *build-test-data-base*
  (if *hydra-dist-base-env*
      *test-data-base*
      (merge-pathnames "../../../dist/common-lisp/hydra-build/src/test/common-lisp/hydra/test/"
                       *hydra-cl-head*)))

(defun load-build-test-file (relative)
  (let ((path (merge-pathnames relative *build-test-data-base*)))
    (when (probe-file path)
      (hydra-load-file path))))

;; Load test dependency modules (needed by serialization, sorting tests)
(let ((ext-path (merge-pathnames "haskell/operators.lisp" *hydra-gen-main-dir*)))
  (when (probe-file ext-path)
    (hydra-load-file ext-path)))

;; Base test types/terms (dependencies first)
(load-test-file "test_types.lisp")
(load-test-file "test_terms.lisp")
(load (hydra-head-path "src/test/common-lisp/hydra/annotation_bindings.lisp"))
(load (hydra-head-path "src/test/common-lisp/hydra/host_literals.lisp"))
(load (hydra-head-path "src/test/common-lisp/hydra/host_files.lisp"))
;; Load the hand-written test_env.lisp BEFORE test_graph.lisp.
;; The kernel filters hydra.core.test.testEnv from generated output (per the
;; testSkipEmit set in each host bootstrap), so we provide
;; hydra_core_test_test_env_test_context and hydra_core_test_test_env_test_graph
;; here. test_graph.lisp's defpackage references :hydra.core.test.testEnv.
;; #434/#501: test_env.lisp now lives in overlay/common-lisp/ under the renamed
;; hydra.core.overlay.common_lisp.test namespace and is copied into the dist MAIN tree
;; at overlay/common_lisp/test/test_env.lisp, so it loads from the dist main hydra
;; dir (hydra-dist-main-path) rather than the generated test tree (*test-data-base*).
;; It is HAND-WRITTEN (uses cl:defpackage :hydra.core.test.testEnv + cl:import), so it
;; must be plain cl:load'd — hydra-load-file skips defpackage forms (see
;; hydra-skip-form-p), which would leave the package uncreated and the import
;; failing.
(load (hydra-dist-main-path "overlay/common_lisp/test/test_env.lisp"))
;; Ensure the lambda value bound to hydra_core_test_test_env_test_graph
;; gets a symbol-function cell so it's callable in function position.
(hydra-set-function-bindings)
(load-test-file "test_graph.lisp")

;; Library tests
(dolist (f '("lib/chars.lisp"
             "lib/effects.lisp"
             "lib/eithers.lisp"
             "lib/equality.lisp"
             "lib/files.lisp"
             "lib/functions.lisp"
             "lib/hashing.lisp"
             "lib/lists.lisp"
             "lib/literals.lisp"
             "lib/logic.lisp"
             "lib/maps.lisp"
             "lib/math.lisp"
             "lib/optionals.lisp"
             "lib/ordering.lisp"
             "lib/pairs.lisp"
             "lib/regex.lisp"
             "lib/sets.lisp"
             "lib/strings.lisp"
             "lib/system.lisp"
             "lib/text.lisp"))
  (load-test-file f))

;; Annotation tests
(load-test-file "annotations.lisp")

;; Checking tests
(dolist (f '("checking/fundamentals.lisp"
             "checking/collections.lisp"
             "checking/algebraic_types.lisp"
             "checking/nominal_types.lisp"
             "checking/advanced.lisp"
             "checking/failures.lisp"
             "checking/all.lisp"))
  (load-test-file f))

;; Other test categories
(load-test-file "eta_expansion.lisp")
(load-test-file "formatting.lisp")

;; Hoisting tests
(dolist (f '("hoisting/cases.lisp"
             "hoisting/let.lisp"
             "hoisting/all.lisp"))
  (load-test-file f))

;; Inference tests
(dolist (f '("inference/fundamentals.lisp"
             "inference/algebraic_types.lisp"
             "inference/nominal_types.lisp"
             "inference/algorithm_w.lisp"
             "inference/annotations.lisp"
             "inference/classes.lisp"
             "inference/failures.lisp"
             "inference/kernel_examples.lisp"
             "inference/idempotence.lisp"
             "inference/all.lisp"))
  (load-test-file f))

;; JSON tests
(dolist (f '("json/coder.lisp"
             "json/parser.lisp"
             "json/roundtrip.lisp"
             "json/writer.lisp"
             "json/yaml.lisp"))
  (load-test-file f))

;; Build tests (#546: now under the hydra-build package's dist tree)
(dolist (f '("build/libraries.lisp"
             "build/modules.lisp"
             "build/profiles.lisp"
             "build/reconcile.lisp"
             "build/routing.lisp"))
  (load-build-test-file f))

;; Remaining test categories
(load-test-file "dependencies.lisp")
(load-test-file "differentiation.lisp")
(load-test-file "generation.lisp")
(load-test-file "names.lisp")
(load-test-file "ordering.lisp")
(load-test-file "query.lisp")
(load-test-file "reduction.lisp")
(load-test-file "rewriting.lisp")
(load-test-file "serialization.lisp")
(load-test-file "sorting.lisp")
(load-test-file "strip.lisp")
(load-test-file "subterms.lisp")
(load-test-file "substitution.lisp")
(load-test-file "syntax.lisp")
(load-test-file "unification.lisp")

;; Validate tests
;; #729: hydra.core.test.validate.core -> hydra.core.test.validate.model (the "core"
;; submodule of validate was itself renamed to "model", matching hydra.core ->
;; hydra.core.model).
(dolist (f '("validate/model.lisp"
             "validate/packaging.lisp"
             "validate/all.lisp"))
  (load-test-file f))

;; Variables tests
(load-test-file "variables.lisp")

;; Top-level test suite (must be last)
(load-test-file "test_suite.lisp")

;; ============================================================================
;; 6. Run tests
;; ============================================================================
(format t "~%Running tests...~%~%")

(defvar *test-t0* (get-internal-real-time))
(defvar *results* (run-test-group "" hydra_core_test_test_suite_all_tests))
(defvar *total-ms* (* 1000.0 (/ (- (get-internal-real-time) *test-t0*) internal-time-units-per-second)))

(let* ((pass (first *results*))
       (fail (+ (second *results*) *host-literal-failures* *host-files-failures*))
       (skip (third *results*))
       (benchmark (fourth *results*)))
  (format t "~%========================================~%")
  (format t "Pass: ~A~%" pass)
  (format t "Fail: ~A~%" fail)
  (format t "Skip: ~A~%" skip)
  (when benchmark
    (write-benchmark-json
      (list (cons :path (cdr (assoc :path benchmark)))
            (cons :passed pass)
            (cons :failed fail)
            (cons :skipped skip)
            (cons :total-time-ms (cdr (assoc :total-time-ms benchmark)))
            (cons :subgroups (cdr (assoc :subgroups benchmark))))
      *total-ms*))
  (let ((exit-code (if (> fail 0) 1 0)))
    #+sbcl (sb-ext:exit :code exit-code)
    #+ccl (ccl:quit exit-code)
    #+ecl (ext:quit exit-code)
    #+clisp (ext:exit exit-code)
    #-(or sbcl ccl ecl clisp) (cl-user::quit exit-code)))
