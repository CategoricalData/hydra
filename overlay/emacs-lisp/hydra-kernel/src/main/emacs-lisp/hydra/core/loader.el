;;; hydra-loader.el --- Hydra Emacs Lisp loader -*- lexical-binding: t -*-
;;; Loads generated files with Lisp-1 → Lisp-2 compatibility transformations.

(require 'cl-lib)

;; Load lazy thunk primitives (make-lazy, lazy-force) used by the
;; lazy-let loader transformation below.
(let ((this-dir (file-name-directory (or load-file-name buffer-file-name))))
  (load (expand-file-name "lazy.el" this-dir) nil t))

;; ============================================================================
;; Path setup
;; ============================================================================

(defvar hydra-loader-dir
  (file-name-directory (or load-file-name buffer-file-name))
  "Directory containing the loader.")

(defvar hydra-gen-main-dir
  (expand-file-name "../../../gen-main/emacs-lisp/hydra/" hydra-loader-dir)
  "Directory containing generated main modules.")

(defvar hydra-gen-test-dir
  (expand-file-name "../../../gen-test/emacs-lisp/hydra/" hydra-loader-dir)
  "Directory containing generated test modules.")

;; #546: the hydra-build package's generated main + test trees. Set by
;; run-tests.el (repo layout points them at dist/emacs-lisp/hydra-build/...;
;; the bootstrap-demo flat layout reuses the shared kernel tree). Declared here
;; so the loader and run-tests share the binding under lexical scoping.
(defvar hydra-build-gen-main-dir nil
  "Directory containing hydra-build's generated main modules (hydra.build.*).")

(defvar hydra-build-gen-test-dir nil
  "Directory containing hydra-build's generated test modules (hydra.core.test.build.*).")

;; ============================================================================
;; cl-defstruct compatibility — override to use alist-based constructors
;; ============================================================================

;; The generated code uses (cl-defstruct name field1 field2 ...).
;; We redefine to create alist-based records with keyword keys,
;; matching the convention used by the coder.

(defvar hydra--defined-structs (make-hash-table :test 'equal)
  "Set of struct names already defined by hydra-defstruct.")

(defmacro hydra-defstruct (name &rest fields)
  "Define an alist-based struct with constructor and field accessors."
  (let ((constructor (intern (format "make-%s" name)))
        (field-keywords (mapcar (lambda (f) (intern (format ":%s" f) obarray)) fields)))
    `(unless (gethash ',name hydra--defined-structs)
       (puthash ',name t hydra--defined-structs)
       (defun ,constructor (&rest args)
         (if (and args (keywordp (car args)))
             (cl-loop for (k v) on args by #'cddr collect (cons k v))
           (cl-mapcar #'cons ',field-keywords args)))
       ,@(cl-mapcar
          (lambda (field kw)
            `(defun ,(intern (format "%s-%s" name field)) (rec)
               (cdr (assq ,kw rec))))
          fields field-keywords))))

;; ============================================================================
;; Lazy-let loader transformation helpers
;; ============================================================================
;;
;; Hydra DSL `let` semantics are lazy (RHS evaluated at most once, on
;; first use). The Emacs Lisp coder emits eager native lets, so deeply
;; nested kernel inference code re-evaluates sub-expressions
;; exponentially. The CL fix (#360) wraps each non-trivial RHS in a
;; lazy thunk and uses cl-symbol-macrolet so references force the thunk;
;; we port that here.

(defun hydra-let-rhs-trivial-p (rhs)
  "True if a let binding's RHS is so cheap that lazy-wrapping would only
   add overhead. Trivial: atoms, quotes, already-lazy, bare lambdas,
   and single-level calls with all-atom args."
  (cond
   ((atom rhs) t)
   ((eq (car rhs) 'quote) t)
   ((eq (car rhs) 'make-lazy) t)
   ((eq (car rhs) 'lambda) t)
   ((and (symbolp (car rhs))
         (cl-every (lambda (a) (or (atom a)
                                   (and (consp a) (eq (car a) 'quote))))
                   (cdr rhs)))
    t)
   (t nil)))

(defun hydra-let-binding-already-lazy-p (b)
  "True if the binding looks like an already-wrapped lazy thunk binding
   (so the let transformer should not re-wrap it)."
  (and (consp b)
       (symbolp (car b))
       (let ((name (symbol-name (car b))))
         (string-match-p "-lazy-thunk\\'" name))))

(defun hydra-body-has-conditional-or-lambda-p (body)
  "True if BODY contains any branching form (cond/if/case/when/unless)
   OR any lambda form. The exponential blowup we are guarding against
   arises when a binding is referenced from inside multiple conditional
   branches or lambda bodies that can be re-entered. If the body has
   neither, lazy-wrapping is pure overhead."
  (cl-labels ((scan (f)
                (cond
                 ((atom f) nil)
                 ((eq (car f) 'quote) nil)
                 ((memq (car f) '(if cond case pcase when unless lambda)) t)
                 (t (or (scan (car f)) (scan (cdr f)))))))
    (cl-some #'scan body)))

(defun hydra-wrap-let-lazy (let-form bindings body)
  "Rewrite (LET-FORM BINDINGS BODY...) so that each non-trivial binding
   RHS is wrapped in (make-lazy (lambda () RHS)) and the body sees the
   names through a cl-symbol-macrolet that calls lazy-force.
   Trivial bindings flow through unchanged.

   For correctness with parallel `let`, each thunk is given its own
   scope: the parallel let is sequenced into nested lets. This is safe
   because the thunks defer evaluation and never observe each other's
   in-scope name (the cl-symbol-macrolet only kicks in for the body)."
  (cond
   ;; No bindings, all-trivial, or all-already-lazy: emit unchanged.
   ((or (null bindings)
        (cl-every (lambda (b) (or (not (consp b))
                                  (hydra-let-rhs-trivial-p (cadr b))
                                  (hydra-let-binding-already-lazy-p b)))
                  bindings))
    (cons let-form (cons bindings body)))
   ;; Body has no conditional/lambda: lazy-wrap adds pure overhead.
   ((not (hydra-body-has-conditional-or-lambda-p body))
    (cons let-form (cons bindings body)))
   (t
    (cl-labels
        ((wrap (remaining)
           (if (null remaining)
               (cons 'progn body)
             (let* ((b (car remaining))
                    (rest (cdr remaining)))
               (cond
                ((not (consp b))
                 (list 'let (list b) (wrap rest)))
                ((or (hydra-let-rhs-trivial-p (cadr b))
                     (hydra-let-binding-already-lazy-p b))
                 (list 'let (list b) (wrap rest)))
                (t
                 (let* ((name (car b))
                        (rhs (cadr b))
                        (thunk-sym (intern (concat (symbol-name name) "-lazy-thunk"))))
                   `(let ((,thunk-sym (make-lazy (lambda () ,rhs))))
                      (cl-symbol-macrolet
                          ((,name (if (eq (car ,thunk-sym) :lazy-value)
                                      (cdr ,thunk-sym)
                                    (lazy-force ,thunk-sym))))
                        ,(wrap rest))))))))))
      (wrap bindings)))))

;; ============================================================================
;; Lisp-1 → Lisp-2 transformation
;; ============================================================================

(defun hydra-fix-curried-calls (form &optional lambda-vars)
  "Transform Lisp-1 calling conventions to Emacs Lisp Lisp-2 conventions."
  (cond
   ((atom form) form)
   ;; Quote: unquote alists that contain forms needing evaluation
   ((eq (car form) 'quote)
    (let ((data (cadr form)))
      (if (and (consp data) (consp (car data))
               (cl-some (lambda (entry)
                          (and (consp entry)
                               (or (and (consp (car entry)) (symbolp (caar entry)))
                                   (and (consp (cdr entry)) (symbolp (cadr entry))
                                        (not (keywordp (cadr entry)))))))
                        data))
          (cons 'list
                (mapcar (lambda (entry)
                          (if (consp entry)
                              (list 'cons
                                    (hydra-fix-curried-calls (car entry) lambda-vars)
                                    (hydra-fix-curried-calls (cdr entry) lambda-vars))
                            entry))
                        data))
        form)))
   ;; cl-symbol-macrolet: binding list contains (symbol expansion) pairs,
   ;; NOT function calls. Without this clause, the binding list looks
   ;; like a compound form and the fallthrough wraps it in funcall,
   ;; mangling the form. The lazy-let transform introduces these.
   ((eq (car form) 'cl-symbol-macrolet)
    (let ((bindings (cadr form))
          (body (cddr form)))
      (cons 'cl-symbol-macrolet
            (cons bindings
                  (mapcar (lambda (f) (hydra-fix-curried-calls f lambda-vars)) body)))))
   ;; cond: clauses are not function calls
   ((eq (car form) 'cond)
    (cons 'cond
          (mapcar (lambda (clause)
                    (if (consp clause)
                        (mapcar (lambda (f) (hydra-fix-curried-calls f lambda-vars)) clause)
                      clause))
                  (cdr form))))
   ;; Lambda forms: track bound parameters
   ((eq (car form) 'lambda)
    (let* ((params (cadr form))
           (new-vars (append (if (listp params) params nil) lambda-vars)))
      (cons 'lambda (cons params
                         (mapcar (lambda (f) (hydra-fix-curried-calls f new-vars))
                                 (cddr form))))))
   ;; let/let*: track bound names.
   ;;
   ;; *** Lazy-let transformation ***
   ;; After fixing curried calls inside the bindings and body, wrap each
   ;; non-trivial binding's RHS in (make-lazy (lambda () RHS)) and
   ;; introduce a cl-symbol-macrolet around the body so references to
   ;; the bound name expand to (lazy-force NAME-thunk). This gives the
   ;; kernel the lazy let semantics Hydra DSL expects, preventing
   ;; exponential re-evaluation of deeply nested sub-expressions during
   ;; inference. See docs/history/python-host-perf-investigation.md and
   ;; the CL analog in heads/lisp/common-lisp/.../loader.lisp.
   ((memq (car form) '(let let*))
    (let* ((bindings (cadr form))
           (body (cddr form))
           (names (mapcar (lambda (b) (if (consp b) (car b) b)) bindings))
           (new-vars (append names lambda-vars))
           (transformed-bindings
            (if (eq (car form) 'let)
                (mapcar (lambda (b)
                          (if (consp b)
                              (list (car b) (hydra-fix-curried-calls (cadr b) lambda-vars))
                            b))
                        bindings)
              ;; let*: accumulate bindings
              (let ((acc-vars lambda-vars)
                    (result nil))
                (dolist (b bindings (nreverse result))
                  (if (consp b)
                      (progn
                        (push (list (car b) (hydra-fix-curried-calls (cadr b) acc-vars)) result)
                        (push (car b) acc-vars))
                    (push b result))))))
           (transformed-body
            (mapcar (lambda (f) (hydra-fix-curried-calls f new-vars)) body)))
      (hydra-wrap-let-lazy (car form) transformed-bindings transformed-body)))
   ;; Letrec pattern: ((lambda (X) BODY) INIT) where INIT references X
   ((and (consp (car form))
         (eq (caar form) 'lambda)
         (= (length (cdr form)) 1)
         (let ((params (cadar form)))
           (and (listp params) (= (length params) 1)))
         (let* ((params (cadar form))
                (param (car params))
                (init (cadr form)))
           (let ((body-forms (cddar form)))
             (or
              ;; Pattern 1: init is a lambda with free reference to param
              (and (consp init) (eq (car init) 'lambda)
                   (cl-labels ((has-free-ref (f sym)
                                 (cond
                                  ((eq f sym) t)
                                  ((atom f) nil)
                                  ((eq (car f) 'quote) nil)
                                  ((and (eq (car f) 'lambda) (listp (cadr f)))
                                   (if (memq sym (cadr f)) nil
                                     (cl-some (lambda (sub) (has-free-ref sub sym)) (cddr f))))
                                  (t (or (has-free-ref (car f) sym)
                                         (has-free-ref (cdr f) sym))))))
                     (has-free-ref init param)))
              ;; Pattern 2: body is (param ...) — Y-combinator
              (and (= (length body-forms) 1)
                   (consp (car body-forms))
                   (eq (caar body-forms) param))))))
    (let* ((param (car (cadar form)))
           (body-forms (cddar form))
           (init (cadr form))
           (cell-sym (intern (format "%s-cell" param)))
           (new-vars (cons param lambda-vars)))
      `(let ((,cell-sym (list nil)))
         (let ((,param (lambda (&rest args) (apply (car ,cell-sym) args))))
           (setcar ,cell-sym
                   ,(hydra-fix-curried-calls init new-vars))
           ,@(mapcar (lambda (f) (hydra-fix-curried-calls f new-vars))
                     body-forms)))))
   ;; Immediately-invoked lambda
   ((and (consp (car form)) (eq (caar form) 'lambda) (cdr form))
    (let* ((lam (car form))
           (params (cadr lam))
           (new-vars (append (if (listp params) params nil) lambda-vars))
           (transformed-body (mapcar (lambda (f) (hydra-fix-curried-calls f new-vars))
                                     (cddr lam)))
           (transformed-args (mapcar (lambda (f) (hydra-fix-curried-calls f lambda-vars))
                                     (cdr form))))
      (cons (cons 'lambda (cons params transformed-body)) transformed-args)))
   ;; if_else optimization: eager → short-circuit
   ((and (consp (car form)) (consp (caar form))
         (= (length (cdr form)) 1)
         (= (length (cdar form)) 1)
         (consp (caar form))
         (let ((innermost (caaar form)))
           (and (symbolp innermost)
                (eq innermost 'hydra_overlay_emacs_lisp_lib_logic_if_else))))
    (let ((cond-form (hydra-fix-curried-calls (cadar (car form)) lambda-vars))
          (then-form (hydra-fix-curried-calls (cadr (car form)) lambda-vars))
          (else-form (hydra-fix-curried-calls (cadr form) lambda-vars)))
      (list 'if cond-form then-form else-form)))
   ;; Compound expression in function position → funcall
   ((and (consp (car form)) (not (eq (caar form) 'lambda)))
    (let ((inner (hydra-fix-curried-calls (car form) lambda-vars))
          (args (mapcar (lambda (f) (hydra-fix-curried-calls f lambda-vars)) (cdr form))))
      (cons 'funcall (cons inner args))))
   ;; Lambda-bound symbol in function position → funcall
   ((and (symbolp (car form))
         (memq (car form) lambda-vars)
         (cdr form))
    (cons 'funcall
          (cons (car form)
                (mapcar (lambda (f) (hydra-fix-curried-calls f lambda-vars)) (cdr form)))))
   ;; labels: recurse into bindings and body
   ((eq (car form) 'cl-labels)
    (let* ((bindings (cadr form))
           (body (cddr form))
           (transformed-bindings
            (mapcar (lambda (b)
                      (let* ((params (cadr b))
                             (fn-body (cddr b))
                             (inner-vars (append params lambda-vars)))
                        (cons (car b) (cons params
                                           (mapcar (lambda (f) (hydra-fix-curried-calls f inner-vars))
                                                   fn-body)))))
                    bindings))
           (transformed-body
            (mapcar (lambda (f) (hydra-fix-curried-calls f lambda-vars)) body)))
      (cons 'cl-labels (cons transformed-bindings transformed-body))))
   ;; letrec → mutable cell transform
   ((eq (car form) 'letrec)
    (let ((transformed (hydra-transform-letrec form)))
      (if transformed
          (hydra-fix-curried-calls transformed lambda-vars)
        (cons 'letrec
              (mapcar (lambda (f) (hydra-fix-curried-calls f lambda-vars)) (cdr form))))))
   ;; Default: recurse into subforms
   (t (cons (if (consp (car form))
                (hydra-fix-curried-calls (car form) lambda-vars)
              (car form))
            (mapcar (lambda (f) (hydra-fix-curried-calls f lambda-vars)) (cdr form))))))

(defun hydra--name-used-as-value-p (name form)
  "Check if NAME appears as a value (not in function position) in FORM."
  (cond
   ((eq form name) t)  ;; bare reference
   ((atom form) nil)
   ((eq (car form) 'quote) nil)
   ((eq (car form) 'lambda)
    (if (memq name (cadr form)) nil  ;; shadowed by lambda param
      (cl-some (lambda (f) (hydra--name-used-as-value-p name f)) (cddr form))))
   ;; (name args...) is a function call, not a value use — check args only
   ((eq (car form) name)
    (cl-some (lambda (f) (hydra--name-used-as-value-p name f)) (cdr form)))
   (t (or (hydra--name-used-as-value-p name (car form))
          (cl-some (lambda (f) (hydra--name-used-as-value-p name f)) (cdr form))))))

(defun hydra-transform-letrec (form)
  "Transform (letrec ((name init) ...) body...) to EL-compatible form.
   Uses cl-labels when safe (name only used in function position),
   otherwise falls back to mutable cells."
  (when (and (consp form) (eq (car form) 'letrec))
    (let* ((bindings (cadr form))
           (body (cddr form))
           (names (mapcar #'car bindings))
           (all-lambdas (cl-every (lambda (b) (and (consp (cadr b)) (eq (car (cadr b)) 'lambda))) bindings))
           ;; Check if any name is used as a value (not just called)
           (any-value-use
            (when all-lambdas
              (cl-some (lambda (name)
                         (or (cl-some (lambda (b) (hydra--name-used-as-value-p name (cadr b))) bindings)
                             (cl-some (lambda (f) (hydra--name-used-as-value-p name f)) body)))
                       names))))
      (if (and all-lambdas (not any-value-use))
          ;; Safe to use cl-labels (much faster)
          `(cl-labels ,(mapcar (lambda (b)
                                 (let* ((name (car b))
                                        (lam (cadr b))
                                        (params (cadr lam))
                                        (lbody (cddr lam)))
                                   `(,name ,params ,@lbody)))
                               bindings)
             ,@body)
        ;; Fall back to mutable cells
        (let ((cell-names (mapcar (lambda (b) (intern (format "%s-cell" (car b)))) bindings)))
          `(let ,(mapcar (lambda (cn) `(,cn (list nil))) cell-names)
             (let ,(cl-mapcar (lambda (b cn)
                                `(,(car b) (lambda (&rest args) (apply (car ,cn) args))))
                              bindings cell-names)
               ,@(cl-mapcar (lambda (b cn)
                              `(setcar ,cn ,(hydra-fix-curried-calls (cadr b) names)))
                            bindings cell-names)
               ,@(mapcar (lambda (f) (hydra-fix-curried-calls f names))
                         body))))))))

;; ============================================================================
;; Form transformation and loading
;; ============================================================================

(defun hydra-skip-form-p (form)
  "Return t if this form should be skipped during loading."
  (and (consp form)
       (or (memq (car form) '(require provide))
           (keywordp (car form)))))

(defun hydra-transform-form (form)
  "Transform a form before evaluation."
  (cond
   ;; cl-defstruct → hydra-defstruct
   ((and (consp form) (eq (car form) 'cl-defstruct))
    (cons 'hydra-defstruct (cdr form)))
   ;; letrec at top level
   ((and (consp form) (eq (car form) 'letrec))
    (hydra-transform-letrec (hydra-fix-curried-calls form)))
   ;; Default: apply curried call fixes
   (t (let ((fixed (hydra-fix-curried-calls form)))
        (if (and (consp fixed) (eq (car fixed) 'letrec))
            (hydra-transform-letrec fixed)
          fixed)))))

(defun hydra-set-function-bindings ()
  "For every hydra_* variable that holds a function, set the function cell.
Also proxies generated HYDRA_CORE_LIB_* symbols whose value is a
PrimitiveDefinition (not a function) to the native
HYDRA_OVERLAY_EMACS_LISP_LIB_* implementation when available (mirrors the
Common Lisp loader's equivalent proxy). The Lisp coder redirects most
hydra.core.lib.<sub> call sites directly to hydra.overlay.emacs_lisp.lib.<sub>
at code-generation time (#630), but some generated packages -- e.g.
hydra-build, loaded via a separate --include-coders code path -- can still
emit the canonical (un-redirected) hydra_core_lib_<sub>_<fn> call-site form;
this proxy is the safety net for those."
  (mapatoms
   (lambda (sym)
     (let ((name (symbol-name sym)))
       (when (and (> (length name) 6)
                  (string-prefix-p "hydra_" name)
                  (boundp sym)
                  (functionp (symbol-value sym))
                  (not (fboundp sym)))
         (fset sym (symbol-value sym))))))
  (mapatoms
   (lambda (sym)
     (let ((name (symbol-name sym)))
       (when (and (> (length name) 15)
                  (string-prefix-p "hydra_core_lib_" name)
                  (boundp sym)
                  (not (functionp (symbol-value sym)))
                  (not (fboundp sym)))
         (let* ((native-name (concat "hydra_overlay_emacs_lisp_lib_" (substring name 15)))
                (native-sym (intern-soft native-name)))
           (when (and native-sym
                      (boundp native-sym)
                      (functionp (symbol-value native-sym)))
             (fset sym (symbol-value native-sym)))))))))

(defun hydra-byte-compile-all ()
  "Byte-compile all hydra_* function values for ~20-90x speedup.
   For further performance, pre-compile .el files with native-compile
   (see README).
"
  (let ((compiled 0) (skipped 0))
    (mapatoms
     (lambda (sym)
       (let ((name (symbol-name sym)))
         (when (and (> (length name) 6)
                    (string-prefix-p "hydra_" name)
                    (boundp sym)
                    (functionp (symbol-value sym))
                    (not (byte-code-function-p (symbol-value sym))))
           (condition-case nil
               (progn
                 (set sym (byte-compile (symbol-value sym)))
                 (when (fboundp sym)
                   (fset sym (symbol-value sym)))
                 (setq compiled (1+ compiled)))
             (error (setq skipped (1+ skipped))))))))
    (message "Byte-compiled %d hydra functions (%d skipped)" compiled skipped)))

(defun hydra-load-file (path &optional pre-transformed)
  "Load a generated Emacs Lisp file with transformations.
If PRE-TRANSFORMED is non-nil, skip the Lisp-1→Lisp-2 transformation
\(forms are already transformed, e.g. from a cache file).
Signals an error if any form remains unresolved after 10 retry passes."
  (with-temp-buffer
    (set-buffer-multibyte t)
    (let ((coding-system-for-read 'utf-8-unix))
      (insert-file-contents path))
    (goto-char (point-min))
    (let ((pending nil)  ; list of (form . last-error) pairs
          (last-error nil))
      ;; Read and eval all forms; defer failures.
      (condition-case nil
          (while t
            (let ((form (read (current-buffer))))
              (unless (hydra-skip-form-p form)
                (let ((evform (if pre-transformed form (hydra-transform-form form))))
                  (condition-case err
                      (eval evform t)
                    (error
                     (push (cons evform err) pending)))))))
        (end-of-file nil))
      ;; Retry deferred forms up to 10 times.
      (setq pending (nreverse pending))
      (let ((pass 0))
        (while (and pending (< pass 10))
          (let ((still-pending nil))
            (dolist (entry pending)
              (condition-case err
                  (eval (car entry) t)
                (error
                 (setq last-error err)
                 (push (cons (car entry) err) still-pending))))
            (setq pending (nreverse still-pending))
            (hydra-set-function-bindings))
          (setq pass (1+ pass))))
      ;; Fail loudly if anything remains unresolved.
      (when pending
        (error "hydra-load-file: %s: %d unresolved form(s) after 10 retries. First failure: %s"
               path (length pending) (error-message-string last-error))))))

;; ============================================================================
;; Module loading
;; ============================================================================

(defun hydra-collect-el-files (dir &optional prefix)
  "Collect all .el files from DIR recursively."
  (let ((result nil))
    (dolist (entry (directory-files dir t "\\.el$"))
      (let ((rel (if prefix
                     (format "%s/%s" prefix (file-name-nondirectory entry))
                   (file-name-nondirectory entry))))
        (push rel result)))
    (dolist (subdir (directory-files dir t "^[^.]" t))
      (when (file-directory-p subdir)
        (let ((subdir-name (file-name-nondirectory subdir)))
          (setq result (append result
                               (hydra-collect-el-files subdir
                                                       (if prefix
                                                           (format "%s/%s" prefix subdir-name)
                                                         subdir-name)))))))
    result))

;; #729: the module-grammar rename reordered kernel module names so the package root
;; ("core") comes before the category segment (e.g. hydra.graph -> hydra.core.graph),
;; moving every one of these paths down into hydra/core/ (the directory this priority
;; list is already relative to). It ALSO separately renamed each subsystem's own "core"
;; submodule to "model" (hydra.core -> hydra.core.model, hydra.core.extract.core ->
;; hydra.core.extract.model, etc.), so every bare "core.el" / "X/core.el" entry below is
;; renamed to "model.el" / "X/model.el" to match. A stale entry here isn't a load
;; failure -- the file-exists check just silently skips it -- so the affected module
;; falls through to the alphabetically-sorted "remaining" bucket instead of its intended
;; dependency-ordered slot, which can break genuine forward references. Also folds in
;; the pre-existing #497 hydra.show.* -> hydra.print.* rename, which this list never
;; picked up either.
(defvar hydra-gen-main-file-order
  '("model.el" "error/model.el" "error/checking.el" "error/packaging.el"
    "graph.el"
    "packaging.el" "ast.el" "coders.el"
    "parsing.el" "query.el" "relational.el" "tabular.el" "testing.el"
    "topology.el" "typing.el" "util.el" "variants.el"
    "json/model.el" "classes.el" "constants.el" "paths.el"
    "formatting.el" "rewriting.el" "sorting.el"
    "names.el" "arity.el" "lexical.el"
    "literals.el" "reflect.el" "languages.el" "parsers.el"
    "templates.el"
    "strip.el" "variables.el" "scoping.el" "dependencies.el"
    "predicates.el" "resolution.el" "analysis.el" "environment.el"
    "encoding.el" "decoding.el" "codegen.el"
    "hoisting.el" "print/model.el" "print/error/model.el" "print/errors.el"
    "print/error/packaging.el"
    "validation.el" "validate/model.el" "validate/packaging.el"
    "encode/model.el" "encode/error/model.el" "encode/error/checking.el" "encode/errors.el"
    "encode/packaging.el"
    "decode/model.el" "decode/error/model.el" "decode/error/checking.el" "decode/errors.el"
    "decode/packaging.el"
    "extract/model.el" "extract/json.el"
    "substitution.el" "annotations.el" "unification.el"
    "inference.el" "checking.el" "subterms.el" "serialization.el" "reduction.el"
    "json/parser.el" "json/writer.el"
    "json/encode.el" "json/decode.el" "bootstrap.el"
    "yaml/model.el" "dsl/yaml/model.el"
    "json/yaml/encode.el" "json/yaml/decode.el"
    ;; Language-specific modules: load utils/syntax/language/serde before coders
    "haskell/syntax.el" "haskell/language.el"
    "haskell/operators.el" "haskell/environment.el" "haskell/utils.el"
    "haskell/serde.el" "haskell/coder.el"
    "java/syntax.el" "java/language.el" "java/names.el"
    "java/environment.el" "java/utils.el"
    "java/serde.el" "java/coder.el"
    "lisp/syntax.el" "lisp/language.el"
    "lisp/serde.el" "lisp/coder.el"
    "python/syntax.el" "python/language.el" "python/names.el"
    "python/environment.el" "python/utils.el"
    "python/serde.el" "python/coder.el"
    "scala/syntax.el" "scala/language.el"
    "scala/utils.el" "scala/serde.el" "scala/coder.el"
    ;; #416: hydra.build.registry is a leaf that hydra.build.langexpansion and
    ;; hydra.build.syncmatrix consume via cross-module refs. The flat loader
    ;; otherwise loads the build/ modules alphabetically, putting the consumer
    ;; (langexpansion) before the dependency (registry) and leaving REGISTRY_*
    ;; unbound. Pin registry to load first.
    ;; #559: hydra.build.registry now references the LanguageProfile constructor from
    ;; hydra.build.format (languageProfiles-as-records). A missing constructor is NOT
    ;; resolvable by the forward-reference retry loop (which only rebinds values), so
    ;; format MUST load before registry. Pin format ahead of registry.
    "build/format.el"
    "build/registry.el")
  "Priority ordering for gen-main module loading.")

(defvar hydra-skip-gen-main-files nil
  "List of relative paths (e.g. \"lib/maps.el\") to skip when
(hydra-load-gen-main) walks the gen-main tree. Used by the
bootstrap demo, where hand-written files live alongside generated
ones under the same hydra/ directory: the hand-written ones are
loaded explicitly by run-tests.el via `load' and must not be
re-loaded by hydra-load-file (which only understands the rewriting
style used by generated code).")

(defvar hydra-handwritten-top-level-files
  '("loader.el" "lazy.el" "prims.el")
  "#434: hand-written top-level files copied into the dist hydra/ tree by the
overlay assembler. They are plain `load'ed (by the loader/runner), never through
the rewriting hydra-load-file, so (hydra-load-gen-main) must always skip them.
Skipped unconditionally (the per-caller `hydra-skip-gen-main-files' set is
bootstrap-demo-only).")

(defun hydra-load-gen-main (&optional main-dir)
  "Load all generated main modules from MAIN-DIR (default `hydra-gen-main-dir',
the hydra-kernel main tree), then byte-compile for performance. Pass a
different tree — e.g. the hydra-build main dir (#546) — to load an additional
package's generated modules with the same ordering/exclusion rules."
  (let* ((base (or main-dir hydra-gen-main-dir))
         (all-files (hydra-collect-el-files base))
         (remaining (cl-remove-if (lambda (f) (or (member f hydra-gen-main-file-order)
                                                   (member f hydra-handwritten-top-level-files)
                                                   (string-prefix-p "eval/lib/" f)
                                                   ;; #434/#473: the hand-written
                                                   ;; runtime lives under the
                                                   ;; dialect tier and is plain-
                                                   ;; loaded; never feed it through
                                                   ;; the rewriting loader.
                                                   (string-prefix-p "overlay/emacs_lisp/lib/" f)
                                                   ;; #501: the hand-written test_env
                                                   ;; (hydra.core.test.testEnv) lives at
                                                   ;; overlay/emacs_lisp/test/ and is
                                                   ;; loaded explicitly by run-tests.el;
                                                   ;; exclude it from the gen-main walk.
                                                   (string-prefix-p "overlay/emacs_lisp/test/" f)))
                                  all-files))
         (ordered (cl-remove-if
                   (lambda (f) (member f hydra-skip-gen-main-files))
                   (append hydra-gen-main-file-order
                           (sort (copy-sequence remaining) #'string<)))))
    (dolist (f ordered)
      (let ((path (expand-file-name f base)))
        (when (file-exists-p path)
          (message "Loading %s..." f)
          (hydra-load-file path))))
    (hydra-set-function-bindings)
    (hydra-byte-compile-all)))

(defun hydra-load-gen-test ()
  "Load all generated test modules."
  (let* ((base hydra-gen-test-dir)
         (files '("test/test_types.el"
                  "test/test_terms.el"
                  "test/test_graph.el"
                  "test/lib/chars.el"
                  "test/lib/effects.el"
                  "test/lib/eithers.el"
                  "test/lib/equality.el"
                  "test/lib/files.el"
                  "test/lib/functions.el"
                  "test/lib/hashing.el"
                  "test/lib/lists.el"
                  "test/lib/literals.el"
                  "test/lib/logic.el"
                  "test/lib/maps.el"
                  "test/lib/math.el"
                  "test/lib/optionals.el"
                  "test/lib/ordering.el"
                  "test/lib/pairs.el"
                  "test/lib/regex.el"
                  "test/lib/sets.el"
                  "test/lib/strings.el"
                  "test/lib/system.el"
                  "test/lib/text.el"
                  "test/annotations.el"
                  ;; #546: test/build/*.el moved to the hydra-build package's
                  ;; test tree; they are loaded separately by run-tests.el via
                  ;; hydra-load-gen-build-test (from hydra-build-gen-test-dir),
                  ;; not from the kernel test tree here.
                  "test/checking/advanced.el"
                  "test/checking/algebraic_types.el"
                  "test/checking/collections.el"
                  "test/checking/failures.el"
                  "test/checking/fundamentals.el"
                  "test/checking/nominal_types.el"
                  "test/checking/all.el"
                  "test/dependencies.el"
                  "test/differentiation.el"
                  "test/eta_expansion.el"
                  "test/formatting.el"
                  "test/generation.el"
                  "test/hoisting/cases.el"
                  "test/hoisting/let.el"
                  "test/hoisting/all.el"
                  "test/inference/algebraic_types.el"
                  "test/inference/algorithm_w.el"
                  "test/inference/annotations.el"
                  "test/inference/classes.el"
                  "test/inference/failures.el"
                  "test/inference/fundamentals.el"
                  "test/inference/idempotence.el"
                  "test/inference/kernel_examples.el"
                  "test/inference/nominal_types.el"
                  "test/inference/all.el"
                  "test/json/parser.el"
                  "test/json/roundtrip.el"
                  "test/json/writer.el"
                  "test/json/yaml.el"
                  "test/names.el"
                  "test/ordering.el"
                  "test/query.el"
                  "test/reduction.el"
                  "test/rewriting.el"
                  "test/serialization.el"
                  "test/sorting.el"
                  "test/strip.el"
                  "test/subterms.el"
                  "test/substitution.el"
                  "test/syntax.el"
                  "test/unification.el"
                  ;; #729: hydra.core.test.validate.core -> hydra.core.test.validate.model
                  ;; (the "core" submodule of validate was itself renamed to "model").
                  "test/validate/model.el"
                  "test/validate/packaging.el"
                  "test/validate/all.el"
                  "test/variables.el"
                  "test/test_suite.el")))
    (dolist (f files)
      (let ((path (expand-file-name f base)))
        (when (file-exists-p path)
          (hydra-load-file path))))
))

;; ============================================================================
;; Load hand-written native libraries
;; ============================================================================

;; #498: the system overlay impl (overlay/emacs_lisp/lib/system.el) evaluates its
;; effect values at load time (each effectful primitive is a defvar holding the
;; computed value), so the generated type modules it constructs — Timespec
;; (hydra/time.el), and the hydra.core.system / hydra.core.error.system types — must be
;; loaded BEFORE the overlay lib dolist below. They normally load later via
;; (hydra-load-gen-main); preload them here so make-hydra_core_time_timespec et al.
;; are defined when system.el's get_time defvar runs.
(dolist (tf '("time.el" "system.el" "error/system.el"))
  (let ((tp (expand-file-name tf hydra-loader-dir)))
    (when (file-exists-p tp) (hydra-load-file tp))))

;; #434/#473: the hand-written runtime lives under the dialect tier
;; hydra/overlay/emacs_lisp/lib/ (a sibling of the generated hydra/lib/ def-modules),
;; mirroring scheme's hydra/scheme/lib/ and clojure's hydra/clojure/lib/, so it
;; does NOT collide with the generated hydra.lib.* PrimitiveDefinition modules at
;; hydra/lib/. Plain-load it here; the generated def-modules are loaded via the
;; rewriting hydra-load-file by hydra-load-gen-main.
(dolist (f '("overlay/emacs_lisp/lib/chars.el" "overlay/emacs_lisp/lib/effects.el"
             "overlay/emacs_lisp/lib/eithers.el"
             "overlay/emacs_lisp/lib/equality.el" "overlay/emacs_lisp/lib/files.el"
             "overlay/emacs_lisp/lib/functions.el"
             "overlay/emacs_lisp/lib/hashing.el"
             "overlay/emacs_lisp/lib/lists.el"
             "overlay/emacs_lisp/lib/literals.el" "overlay/emacs_lisp/lib/logic.el"
             "overlay/emacs_lisp/lib/maps.el" "overlay/emacs_lisp/lib/math.el"
             "overlay/emacs_lisp/lib/optionals.el" "overlay/emacs_lisp/lib/ordering.el"
             "overlay/emacs_lisp/lib/pairs.el"
             "overlay/emacs_lisp/lib/regex.el" "overlay/emacs_lisp/lib/sets.el"
             "overlay/emacs_lisp/lib/strings.el" "overlay/emacs_lisp/lib/system.el"
             "overlay/emacs_lisp/lib/text.el"))
  (load (expand-file-name f hydra-loader-dir) nil t))

(defun hydra-load-prims-and-libraries ()
  "Load prims and libraries (must be called after gen-main)."
  (load (expand-file-name "prims.el" hydra-loader-dir) nil t)
  (load (expand-file-name "overlay/emacs_lisp/lib/libraries.el" hydra-loader-dir) nil t))

(provide 'hydra-loader)
