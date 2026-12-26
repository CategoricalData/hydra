(in-package :cl-user)

;; A scale-preserving arbitrary-precision decimal: the numeric value is
;; (coefficient * 10^-scale), represented as a (coefficient . scale) cons pair of native CL
;; bignums. Mirrors java.math.BigDecimal's (unscaledValue, scale) convention, so "1.10" is
;; (110 . 2) and "1.1" is (11 . 1) -- distinct values per the kernel spec
;; (docs/specification/ordering-and-equality.md: 1.1 != 1.10). scale is always >= 0.
(defun hydra-make-decimal (coefficient scale)
  (cons coefficient scale))

(defun hydra-decimal-coefficient (d) (car d))
(defun hydra-decimal-scale (d) (cdr d))

;; bigint_to_decimal :: BigInteger -> Decimal
;; Exact: a bigint is a decimal with scale 0.
(defvar hydra_overlay_common_lisp_lib_literals_bigint_to_decimal
  (lambda (x)
    (hydra-make-decimal x 0)))

;; bigint_to_int :: BigInteger -> Int  (identity)
;; Convert a bigint (Integer) to an int.
(defvar hydra_overlay_common_lisp_lib_literals_bigint_to_int
  (lambda (x) x))

;; bigint_to_int8 :: BigInteger -> Int8
;; Convert a bigint (Integer) to an int8, with two's-complement narrowing (hydra-wrap-int,
;; overlay/common_lisp/lib/math.lisp, loaded before this file).
(defvar hydra_overlay_common_lisp_lib_literals_bigint_to_int8
  (lambda (x) (hydra-wrap-int :int8 x)))

;; bigint_to_int16 :: BigInteger -> Int16
;; Convert a bigint (Integer) to an int16, with two's-complement narrowing.
(defvar hydra_overlay_common_lisp_lib_literals_bigint_to_int16
  (lambda (x) (hydra-wrap-int :int16 x)))

;; bigint_to_int32 :: BigInteger -> Int32
;; Convert a bigint (Integer) to an int32, with two's-complement narrowing.
(defvar hydra_overlay_common_lisp_lib_literals_bigint_to_int32
  (lambda (x) (hydra-wrap-int :int32 x)))

;; bigint_to_int64 :: BigInteger -> Int64
;; Convert a bigint (Integer) to an int64, with two's-complement narrowing.
(defvar hydra_overlay_common_lisp_lib_literals_bigint_to_int64
  (lambda (x) (hydra-wrap-int :int64 x)))

;; bigint_to_uint :: BigInteger -> Uint
;; Convert a bigint (Integer) to a uint.
(defvar hydra_overlay_common_lisp_lib_literals_bigint_to_uint
  (lambda (x) x))

;; bigint_to_uint8 :: BigInteger -> Uint8
;; Convert a bigint (Integer) to a uint8.
(defvar hydra_overlay_common_lisp_lib_literals_bigint_to_uint8
  (lambda (x) (mod x 256)))

;; bigint_to_uint16 :: BigInteger -> Uint16
;; Convert a bigint (Integer) to a uint16.
(defvar hydra_overlay_common_lisp_lib_literals_bigint_to_uint16
  (lambda (x) (mod x 65536)))

;; bigint_to_uint32 :: BigInteger -> Uint32
;; Convert a bigint (Integer) to a uint32.
(defvar hydra_overlay_common_lisp_lib_literals_bigint_to_uint32
  (lambda (x) (mod x 4294967296)))

;; bigint_to_uint64 :: BigInteger -> Uint64
;; Convert a bigint (Integer) to a uint64.
(defvar hydra_overlay_common_lisp_lib_literals_bigint_to_uint64
  (lambda (x) (mod x 18446744073709551616)))

;; binary_to_bytes :: Binary -> [Int8]
;; Convert binary to a list of byte values (0-255).
(defvar hydra_overlay_common_lisp_lib_literals_binary_to_bytes
  (lambda (bs)
    (map 'list (lambda (b) (logand b #xFF)) bs)))

;; decimal_to_bigint :: Decimal -> BigInteger
;; Rounds to the nearest integer, ties to even (banker's rounding) -- matches the
;; Python/Java reference hosts' behavior (e.g. 42.7 rounds to 43, 2.5 rounds to 2).
;; CL's own ROUND already implements round-half-to-even on exact rationals.
(defvar hydra_overlay_common_lisp_lib_literals_decimal_to_bigint
  (lambda (x)
    (let ((coefficient (hydra-decimal-coefficient x))
          (scale (hydra-decimal-scale x)))
      (if (<= scale 0)
          (* coefficient (expt 10 (- scale)))
          (round coefficient (expt 10 scale))))))

;; decimal_to_float32 :: Decimal -> Float
;; Exact rational -> single-float, rounding to the nearest representable value.
(defvar hydra_overlay_common_lisp_lib_literals_decimal_to_float32
  (lambda (x)
    (float (float (hydra-decimal-rational x) 1.0f0) 1.0d0)))

;; decimal_to_float64 :: Decimal -> Double
;; Exact rational -> double-float, rounding to the nearest representable value.
(defvar hydra_overlay_common_lisp_lib_literals_decimal_to_float64
  (lambda (x)
    (float (hydra-decimal-rational x) 1.0d0)))

;; Convert a Decimal to an exact CL RATIONAL (coefficient / 10^scale), for use as an
;; intermediate in float conversions (CL's FLOAT coerces any RATIONAL exactly-then-rounds).
(defun hydra-decimal-rational (x)
  (let ((coefficient (hydra-decimal-coefficient x))
        (scale (hydra-decimal-scale x)))
    (if (<= scale 0)
        (* coefficient (expt 10 (- scale)))
        (/ coefficient (expt 10 scale)))))

;; binary_to_base64 :: ByteString -> String (base64 encoding)
;; Convert binary to string by base64 encoding.
(defvar hydra_overlay_common_lisp_lib_literals_binary_to_base64
  (let ((b64-chars "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"))
    (lambda (bv)
      (let* ((bytes (coerce bv 'vector))
             (len (length bytes))
             (result (make-array 0 :element-type 'character :adjustable t :fill-pointer 0)))
        (loop for i from 0 below len by 3
              do (let* ((b0 (aref bytes i))
                        (b1 (if (< (1+ i) len) (aref bytes (1+ i)) 0))
                        (b2 (if (< (+ i 2) len) (aref bytes (+ i 2)) 0))
                        (remaining (- len i)))
                   (vector-push-extend (char b64-chars (ash b0 -2)) result)
                   (vector-push-extend (char b64-chars (logior (ash (logand b0 3) 4) (ash b1 -4))) result)
                   (if (>= remaining 2)
                       (vector-push-extend (char b64-chars (logior (ash (logand b1 #xF) 2) (ash b2 -6))) result)
                       (vector-push-extend #\= result))
                   (if (>= remaining 3)
                       (vector-push-extend (char b64-chars (logand b2 #x3F)) result)
                       (vector-push-extend #\= result))))
        (coerce result 'string)))))

;; float :: FloatPrecision -> Double -> Double
;; Convert a float to a given precision.
(defvar hydra_overlay_common_lisp_lib_literals_float
  (lambda (precision)
    (declare (ignore precision))
    (lambda (x)
      (float x 1.0d0))))

;; Does the exact rational CAND round to the positive float TARGET (round-half-even)? Decided with
;; exact arithmetic on the rounding interval around TARGET rather than (float cand ...), which
;; overflows past the largest float and flushes single-float subnormals to zero on SBCL.
(defun hydra--rounds-to-float-p (cand target single-p)
  (multiple-value-bind (m ex) (integer-decode-float target)
    (let* ((min-ex (if single-p -149 -1074))
           (min-m (if single-p 8388608 4503599627370496))
           (half-up (expt 2 (1- ex)))
           ;; Below a power of two the gap to the predecessor halves (except at the
           ;; subnormal boundary, where the spacing is constant).
           (half-down (if (and (= m min-m) (> ex min-ex)) (expt 2 (- ex 2)) half-up))
           (r (rational target))
           (lo (- r half-down))
           (hi (+ r half-up)))
      (or (and (> cand lo) (< cand hi))
          (and (evenp m) (or (= cand lo) (= cand hi)))))))

;; Shortest round-tripping decimal digits of a non-zero finite float, as (coefficient . scale) at
;; minimal scale (no trailing fractional zeros; 1e16 is (1 . -16)). Uses exact rational arithmetic
;; rather than write-to-string: SBCL's printer is not shortest for subnormals (5d-324 prints as
;; 4.9406564584124654d-324). SINGLE-P selects single-float round-tripping.
(defun hydra--shortest-decimal-digits (x single-p)
  (let* ((neg (minusp x))
         (target (abs x))
         (r (rational target))
         ;; e = floor(log10 r), by correcting an estimate with exact comparisons.
         (e (let ((est (floor (log (float r 1.0d0) 10))))
              (loop while (> (expt 10 est) r) do (decf est))
              (loop while (<= (expt 10 (1+ est)) r) do (incf est))
              est)))
    (loop for k from 1 to 17
          do (let* ((unit (expt 10 (- e (1- k))))
                    (scaled (round r unit))
                    (cand (* scaled unit)))
               (when (hydra--rounds-to-float-p cand target single-p)
                 ;; scaled can still end in zeros when r is just under a power of ten
                 ;; (e.g. 1d-6), so normalize to minimal scale.
                 (let ((scale (- (1- k) e)))
                   (loop while (zerop (mod scaled 10))
                         do (setf scaled (/ scaled 10)) (decf scale))
                   (return-from hydra--shortest-decimal-digits
                     (cons (if neg (- scaled) scaled) scale))))))
    (error "float to decimal: no round-tripping digit string for ~A" x)))

(defun hydra-decimal-from-float (x &optional single-p)
  (cond
    ((hydra--float-nan-p x) (hydra-make-decimal 0 0))
    ((hydra--float-inf-p x) (hydra-make-decimal 0 0))
    ((= x 0) (hydra-make-decimal 0 0))
    (t (let ((cs (hydra--shortest-decimal-digits x single-p)))
         (hydra-make-decimal (car cs) (cdr cs))))))

;; float32_to_decimal :: Float -> Decimal
;; Exact: every IEEE 754 float has a finite decimal expansion. Derived from the shortest
;; round-tripping digit string, matching printFloat32's own shortest-round-trip convention.
;; Crucially, this must run on the single-float value itself (not widened to double first) --
;; write-to-string on a double-float expansion of a single-float exposes the imprecise binary
;; representation as ~15-17 spurious decimal digits instead of the ~7 that actually round-trip.
(defvar hydra_overlay_common_lisp_lib_literals_float32_to_decimal
  (lambda (x)
    (hydra-decimal-from-float (float x 1.0f0) t)))

;; float32_to_float64 :: Float -> Double
;; Lossless widening from single-float to double-float.
(defvar hydra_overlay_common_lisp_lib_literals_float32_to_float64
  (lambda (x)
    (float x 1.0d0)))

;; float64_to_decimal :: Double -> Decimal
;; Exact: every IEEE 754 float has a finite decimal expansion. Derived from the shortest
;; round-tripping digit string, matching printFloat64's own shortest-round-trip convention.
(defvar hydra_overlay_common_lisp_lib_literals_float64_to_decimal
  (lambda (x)
    (hydra-decimal-from-float x)))

;; float64_to_float32 :: Double -> Float
;; Lossy narrowing from double-float to single-float.
(defvar hydra_overlay_common_lisp_lib_literals_float64_to_float32
  (lambda (x)
    (float x 1.0f0)))

;; int :: IntPrecision -> Int -> Int
;; Convert an int to a given precision.
(defvar hydra_overlay_common_lisp_lib_literals_int
  (lambda (precision)
    (declare (ignore precision))
    (lambda (x) x)))

;; int8_to_bigint :: Int8 -> BigInteger
;; Convert an int8 to a bigint (Integer).
(defvar hydra_overlay_common_lisp_lib_literals_int8_to_bigint
  (lambda (x) x))

;; int16_to_bigint :: Int16 -> BigInteger
;; Convert an int16 to a bigint (Integer).
(defvar hydra_overlay_common_lisp_lib_literals_int16_to_bigint
  (lambda (x) x))

;; int32_to_bigint :: Int32 -> BigInteger
;; Convert an int32 to a bigint (Integer).
(defvar hydra_overlay_common_lisp_lib_literals_int32_to_bigint
  (lambda (x) x))

;; int64_to_bigint :: Int64 -> BigInteger
;; Convert an int64 to a bigint (Integer).
(defvar hydra_overlay_common_lisp_lib_literals_int64_to_bigint
  (lambda (x) x))

;; Parse the JSON number grammar (docs/specification/syntax.md #2.6) into a scale-preserving
;; Decimal: an optional sign, integer digits, an optional fraction part, and an optional
;; exponent part. Scale-preserving means "1.10" and "1.1" parse to distinct values (scale 2
;; vs scale 1). Returns NIL on parse failure.
(defun hydra-parse-decimal-1 (s)
  (let* ((len (length s))
         (i 0)
         (neg nil))
    (when (and (< i len) (char= (char s i) #\-))
      (setf neg t)
      (incf i))
    (let ((int-start i))
      (loop while (and (< i len) (digit-char-p (char s i))) do (incf i))
      (when (= i int-start) (return-from hydra-parse-decimal-1 nil))
      (let* ((int-digits (subseq s int-start i))
             (frac-digits ""))
        (when (and (< i len) (char= (char s i) #\.))
          (incf i)
          (let ((frac-start i))
            (loop while (and (< i len) (digit-char-p (char s i))) do (incf i))
            (when (= i frac-start) (return-from hydra-parse-decimal-1 nil))
            (setf frac-digits (subseq s frac-start i))))
        (let ((exp-value 0))
          (when (and (< i len) (member (char s i) '(#\e #\E)))
            (incf i)
            (let ((exp-neg nil) (exp-start i))
              (when (and (< i len) (member (char s i) '(#\+ #\-)))
                (setf exp-neg (char= (char s i) #\-))
                (incf i)
                (setf exp-start i))
              (loop while (and (< i len) (digit-char-p (char s i))) do (incf i))
              (when (= i exp-start) (return-from hydra-parse-decimal-1 nil))
              (setf exp-value (let ((v (parse-integer s :start exp-start :end i)))
                                 (if exp-neg (- v) v)))))
          (unless (= i len) (return-from hydra-parse-decimal-1 nil))
          (let* ((digits (concatenate 'string int-digits frac-digits))
                 (coefficient (if (string= digits "") 0 (parse-integer digits)))
                 (coefficient (if neg (- coefficient) coefficient))
                 (scale (- (length frac-digits) exp-value)))
            (if (< scale 0)
                (hydra-make-decimal (* coefficient (expt 10 (- scale))) 0)
                (hydra-make-decimal coefficient scale))))))))

;; parse_decimal :: String -> Maybe Decimal
(defvar hydra_overlay_common_lisp_lib_literals_parse_decimal
  (lambda (s)
    (let ((d (hydra-parse-decimal-1 s)))
      (if d (list :given d) (list :none)))))

;; parse_bigint :: String -> Maybe BigInteger
;; Parse a string to a bigint (Integer).
(defvar hydra_overlay_common_lisp_lib_literals_parse_bigint
  (lambda (s)
    (let ((n (ignore-errors (parse-integer s :junk-allowed nil))))
      (if n
          (list :given n)
          (list :none)))))

;; parse_boolean :: String -> Maybe Bool
;; Parse a string to a boolean.
(defvar hydra_overlay_common_lisp_lib_literals_parse_boolean
  (lambda (s)
    (cond
      ((string= s "true") (list :given t))
      ((string= s "false") (list :given nil))
      (t (list :none)))))

;; Parse decimal floating-point text with a strict lexer: an optional minus sign, integer digits, an optional
;; fraction and an optional exponent. Returns a rational (NIL on malformed text), or :ZERO-NEG for negative zero.
;; Exponents that cannot affect a binary64 or binary32 result are clamped before any power of ten is formed.
(defun hydra-lex-float-text (s)
  (let* ((len (length s))
         (i 0)
         (neg nil))
    (when (and (< i len) (char= (char s i) #\-))
      (setf neg t)
      (incf i))
    (flet ((scan-digits ()
             (let ((start i))
               (loop while (and (< i len) (char<= #\0 (char s i) #\9)) do (incf i))
               (when (= i start) (return-from hydra-lex-float-text nil))
               (subseq s start i))))
      (let* ((int-digits (scan-digits))
             (frac-digits "")
             (exp-value 0))
        (when (and (< i len) (char= (char s i) #\.))
          (incf i)
          (setf frac-digits (scan-digits)))
        (when (and (< i len) (member (char s i) '(#\e #\E)))
          (incf i)
          (let ((exp-neg nil))
            (when (and (< i len) (member (char s i) '(#\+ #\-)))
              (setf exp-neg (char= (char s i) #\-))
              (incf i))
            (let ((v (parse-integer (scan-digits))))
              (setf exp-value (if exp-neg (- v) v)))))
        (unless (= i len) (return-from hydra-lex-float-text nil))
        (let* ((coefficient (parse-integer (concatenate 'string int-digits frac-digits)))
               (scale (- exp-value (length frac-digits))))
          (cond
            ((zerop coefficient) (if neg :zero-neg 0))
            (t
             (let ((magnitude (+ (integer-length coefficient) (* 3.33 scale))))
               (cond
                 ((> magnitude 2000) (if neg :overflow-neg :overflow))
                 ((< magnitude -2000) (if neg :zero-neg 0))
                 (t (let ((r (* coefficient (expt 10 scale))))
                      (if neg (- r) r))))))))))))

;; Convert the result of hydra-lex-float-text to a double holding a value of the given float format.
(defun hydra-float-from-lexed (lexed single)
  (flet ((to-format (r)
           (handler-case
               (if single (float (float r 1.0f0) 1.0d0) (float r 1.0d0))
             (floating-point-overflow () (if (minusp r) +hydra-neg-inf+ +hydra-pos-inf+))
             (error () (if (minusp r) +hydra-neg-inf+ +hydra-pos-inf+)))))
    (case lexed
      (:zero-neg -0.0d0)
      (:overflow +hydra-pos-inf+)
      (:overflow-neg +hydra-neg-inf+)
      (t (if (zerop lexed) 0.0d0 (to-format lexed))))))

;; Lex, then convert, returning a Maybe.
(defun hydra-parse-float-maybe (s single)
  (let ((lexed (and (stringp s) (hydra-lex-float-text s))))
    (if lexed
        (list :given (hydra-float-from-lexed lexed single))
        (list :none))))

;; read_float :: String -> Maybe Double
;; Parse a string to a float (Double).
(defvar hydra_overlay_common_lisp_lib_literals_read_float
  (lambda (s) (hydra-parse-float-maybe s nil)))

;; parse_float32 :: String -> Maybe Float
;; Parse a string to a float32 (Float). Handles NaN/Infinity sentinels.
(defvar hydra_overlay_common_lisp_lib_literals_parse_float32
  (lambda (s)
    (cond
      ((string= s "NaN") (list :given +hydra-nan+))
      ((string= s "Infinity") (list :given +hydra-pos-inf+))
      ((string= s "-Infinity") (list :given +hydra-neg-inf+))
      (t (hydra-parse-float-maybe s t)))))

;; parse_float64 :: String -> Maybe Float64
;; Parse a string to a float64 (Double). Handles NaN/Infinity sentinels.
(defvar hydra_overlay_common_lisp_lib_literals_parse_float64
  (lambda (s)
    (cond
      ((string= s "NaN") (list :given +hydra-nan+))
      ((string= s "Infinity") (list :given +hydra-pos-inf+))
      ((string= s "-Infinity") (list :given +hydra-neg-inf+))
      (t (hydra-parse-float-maybe s nil)))))

;; read_int :: String -> Maybe Int
;; Parse a string to an int.
(defvar hydra_overlay_common_lisp_lib_literals_read_int
  (lambda (s)
    (let ((n (ignore-errors (parse-integer s :junk-allowed nil))))
      (if n
          (list :given n)
          (list :none)))))

;; parse_int8 :: String -> Maybe Int8
;; Parse a string to an int8 (-128 to 127).
(defvar hydra_overlay_common_lisp_lib_literals_parse_int8
  (lambda (s)
    (handler-case
        (let ((n (parse-integer s)))
          (if (and (>= n -128) (<= n 127)) (list :given n) (list :none)))
      (error () (list :none)))))

;; parse_int16 :: String -> Maybe Int16
;; Parse a string to an int16 (-32768 to 32767).
(defvar hydra_overlay_common_lisp_lib_literals_parse_int16
  (lambda (s)
    (handler-case
        (let ((n (parse-integer s)))
          (if (and (>= n -32768) (<= n 32767)) (list :given n) (list :none)))
      (error () (list :none)))))

;; parse_int32 :: String -> Maybe Int32
;; Parse a string to an int32.
(defvar hydra_overlay_common_lisp_lib_literals_parse_int32
  (lambda (s)
    (handler-case (list :given (parse-integer s))
      (error () (list :none)))))

;; parse_int64 :: String -> Maybe Int64
;; Parse a string to an int64.
(defvar hydra_overlay_common_lisp_lib_literals_parse_int64
  (lambda (s)
    (let ((n (ignore-errors (parse-integer s :junk-allowed nil))))
      (if n
          (list :given n)
          (list :none)))))

;; parse_string :: String -> Maybe String
;; Parse a string literal.
;; Haskell semantics: reads a quoted string literal, returns Nothing for unquoted.
(defvar hydra_overlay_common_lisp_lib_literals_parse_string
  (lambda (s)
    (if (and (>= (length s) 2)
             (char= (char s 0) #\")
             (char= (char s (1- (length s))) #\"))
        (let* ((inner (subseq s 1 (1- (length s))))
               (result (make-array 0 :element-type 'character :adjustable t :fill-pointer 0))
               (i 0)
               (len (length inner)))
          (loop while (< i len)
                do (if (and (char= (char inner i) #\\) (< (1+ i) len))
                       (let ((c (char inner (1+ i))))
                         (cond
                           ((char= c #\\) (vector-push-extend #\\ result))
                           ((char= c #\") (vector-push-extend #\" result))
                           ((char= c #\n) (vector-push-extend #\Newline result))
                           ((char= c #\t) (vector-push-extend #\Tab result))
                           ((char= c #\r) (vector-push-extend #\Return result))
                           (t (vector-push-extend #\\ result)
                              (vector-push-extend c result)))
                         (incf i 2))
                       (progn
                         (vector-push-extend (char inner i) result)
                         (incf i))))
          (list :given (coerce result 'string)))
        (list :none))))

;; read_uint :: String -> Maybe Uint
;; Parse a string to a uint (non-negative integer).
(defvar hydra_overlay_common_lisp_lib_literals_read_uint
  (lambda (s)
    (let ((n (ignore-errors (parse-integer s :junk-allowed nil))))
      (if (and n (>= n 0))
          (list :given n)
          (list :none)))))

;; parse_uint8 :: String -> Maybe Uint8
;; Parse a string to a uint8 (0 to 255).
(defvar hydra_overlay_common_lisp_lib_literals_parse_uint8
  (lambda (s)
    (handler-case
        (let ((n (parse-integer s)))
          (if (and (>= n 0) (<= n 255)) (list :given n) (list :none)))
      (error () (list :none)))))

;; parse_uint16 :: String -> Maybe Uint16
;; Parse a string to a uint16 (0 to 65535).
(defvar hydra_overlay_common_lisp_lib_literals_parse_uint16
  (lambda (s)
    (handler-case
        (let ((n (parse-integer s)))
          (if (and (>= n 0) (<= n 65535)) (list :given n) (list :none)))
      (error () (list :none)))))

;; parse_uint32 :: String -> Maybe Uint32
;; Parse a string to a uint32 (0 to 4294967295).
(defvar hydra_overlay_common_lisp_lib_literals_parse_uint32
  (lambda (s)
    (let ((n (ignore-errors (parse-integer s :junk-allowed nil))))
      (if (and n (>= n 0) (<= n 4294967295))
          (list :given n)
          (list :none)))))

;; parse_uint64 :: String -> Maybe Uint64
;; Parse a string to a uint64 (0 to 18446744073709551615).
(defvar hydra_overlay_common_lisp_lib_literals_parse_uint64
  (lambda (s)
    (let ((n (ignore-errors (parse-integer s :junk-allowed nil))))
      (if (and n (>= n 0) (<= n 18446744073709551615))
          (list :given n)
          (list :none)))))

;; Helper to strip CL float type suffixes (d0, f0, etc.) from write-to-string output
(defun strip-float-suffix (s)
  "Remove CL float type suffix (d0, f0, s0, l0) from a string."
  (let ((len (length s)))
    (cond
      ((and (>= len 2)
            (member (char s (- len 2)) '(#\d #\f #\s #\l #\D #\F #\S #\L))
            (char= (char s (- len 1)) #\0))
       (subseq s 0 (- len 2)))
      (t s))))

;; Helper for Haskell-compatible float show
(defun hydra--float-nan-p (x)
  (not (= x x)))

(defun hydra--float-inf-p (x)
  (and (not (hydra--float-nan-p x))
       (or (> x most-positive-double-float)
           (< x most-negative-double-float))))

(defun hydra--round-trips-p (cand x r)
  "True if the rational CAND lies within the rounding interval of the positive
float X (exact value R), so it reads back as X. Done in exact arithmetic
because SBCL's rational-to-float conversion is unreliable for subnormals
(it yields 0.0 for single-float denormals) and overflows near the maximum."
  (multiple-value-bind (m ex) (integer-decode-float x)
    (let* ((ulp (expt 2 ex))
           (diff (- cand r))
           ;; Below a power of two the gap to the lower neighbour is half as wide.
           (lower-narrow (and (= m (expt 2 (1- (float-digits x))))
                              (> ex (- (nth-value 1 (integer-decode-float
                                                     (if (typep x 'single-float)
                                                         least-positive-normalized-single-float
                                                         least-positive-normalized-double-float)))))))
           (bound (if (and (minusp diff) lower-narrow) (/ ulp 4) (/ ulp 2)))
           (adiff (abs diff)))
      (or (< adiff bound) (and (= adiff bound) (evenp m))))))

(defun hydra--shortest-sig-and-exp (x e)
  "Shortest (significant-digit-string . exponent) that round-trips to the
positive float X, where E is the exponent of X's leading digit. Searches
increasing digit counts, rounding the exact rational value of X and checking
that the candidate lies in X's rounding interval (SBCL's native printer
prints the full exact expansion for subnormals, e.g. 4.9406564584124654d-324)."
  (let ((r (rational x)))
    (loop for n from 1 to 17
          do (let* ((scale (expt 10 (- e (1- n))))
                    (m (round r scale))
                    (cand (* m scale)))
               (when (or (= n 17) (hydra--round-trips-p cand x r))
                 (let* ((str (format nil "~D" m))
                        (e2 (if (> (length str) n) (1+ e) e))
                        (sig (string-right-trim "0" str)))
                   (return (cons (if (string= sig "") "0" sig) e2))))))))

(defun hydra--sci-from-native (x)
  "Render a non-zero float in Haskell's scientific style, exactly.

Locates the leading digit's exponent from the implementation's own printer,
then finds the shortest digit string that round-trips by exact rational
rounding (the native printer is not shortest-round-tripping for subnormals).
Rescaling by (expt 10 exp) instead loses precision and, for a subnormal such
as least-positive-double-float, overflows to infinity -- which write-to-string
renders as the reader macro #.DOUBLE-FLOAT-POSITIVE-INFINITY, corrupting any
generated source the value lands in."
  (let* ((s (write-to-string (abs x)))
         (epos (position-if (lambda (c) (member c '(#\d #\D #\e #\E #\f #\F #\s #\S #\l #\L))) s))
         (mant (if epos (subseq s 0 epos) s))
         (ex   (if epos (parse-integer (subseq s (1+ epos))) 0))
         (dot  (or (position #\. mant) (length mant)))
         (intpart (subseq mant 0 dot))
         (frac    (if (< dot (length mant)) (subseq mant (1+ dot)) ""))
         (digits  (concatenate 'string intpart frac))
         (lead    (or (position-if (lambda (c) (char/= c #\0)) digits) 0))
         (pt      (+ (length intpart) ex))
         (e       (- pt lead 1))
         (se      (hydra--shortest-sig-and-exp (abs x) e))
         (sig     (car se))
         (e       (cdr se))
         (out     (if (= (length sig) 1)
                      (format nil "~A.0" sig)
                      (format nil "~A.~A" (subseq sig 0 1) (subseq sig 1)))))
    (format nil "~A~Ae~A" (if (minusp x) "-" "") out e)))

(defun haskell-show-float (x)
  "Format a double-float in Haskell's show style."
  (cond
    ((hydra--float-nan-p x) "NaN")
    ((hydra--float-inf-p x) (if (> x 0) "Infinity" "-Infinity"))
    ((= x 0.0d0) (if (minusp (float-sign x)) "-0.0" "0.0"))
    ((and (/= x 0.0d0)
          (or (< (abs x) 0.1d0) (>= (abs x) 1.0d7)))
     (hydra--sci-from-native x))
    (t (strip-float-suffix (write-to-string x)))))

(defun haskell-show-float-single (x)
  "Format a single-float in Haskell's show style."
  (cond
    ((hydra--float-nan-p x) "NaN")
    ((hydra--float-inf-p x) (if (> x 0) "Infinity" "-Infinity"))
    ((= x 0.0f0) (if (minusp (float-sign x)) "-0.0" "0.0"))
    ((and (/= x 0.0f0)
          (or (< (abs x) 0.1f0) (>= (abs x) 1.0f7)))
     ;; Same native-printer derivation as the double case: rescaling by
     ;; (expt 10 exp) loses precision and overflows on subnormals.
     (hydra--sci-from-native x))
    (t (strip-float-suffix (write-to-string x)))))

(defun hydra--decimal-digits-and-exponent (x)
  "Derive (significant-digit-string . adjusted-exponent) for a non-zero
double X, using the implementation's own correctly-rounded printer (see
hydra--sci-from-native for the rationale). The adjusted exponent is the
power of 10 of the leading significant digit -- e.g. 3 for 1234.0, -2 for
0.01 -- matching printDecimal's own 'a' (Literals.hs)."
  (let* ((s (write-to-string (abs x)))
         (epos (position-if (lambda (c) (member c '(#\d #\D #\e #\E #\f #\F #\s #\S #\l #\L))) s))
         (mant (if epos (subseq s 0 epos) s))
         (ex   (if epos (parse-integer (subseq s (1+ epos))) 0))
         (dot  (or (position #\. mant) (length mant)))
         (intpart (subseq mant 0 dot))
         (frac    (if (< dot (length mant)) (subseq mant (1+ dot)) ""))
         (digits  (concatenate 'string intpart frac))
         (lead    (or (position-if (lambda (c) (char/= c #\0)) digits) 0))
         (pt      (+ (length intpart) ex))
         (e       (- pt lead 1))
         (sig     (string-right-trim "0" (subseq digits lead)))
         (sig     (if (string= sig "") "0" sig)))
    (cons sig e)))

;; print_decimal :: Decimal -> String
;; Representation-faithful decimal rendering: per docs/specification/syntax.md #2.6, prints
;; in positional form when the adjusted exponent is in [-6, 21) and in exponent form
;; otherwise, with NO mandatory trailing ".0" on whole positional values ("42" not "42.0",
;; "0" not "0.0", printed per scale for zero: "0", "0.0", "0.00"), coefficient digits
;; (including trailing zeros) preserved exactly, and exponent form always has one digit
;; before the point PLUS a fractional part (a single-digit coefficient prints "1.0e-20", not
;; "1e-20" -- the point is a structural part of exponent form, not a coefficient digit).
(defvar hydra_overlay_common_lisp_lib_literals_print_decimal
  (lambda (x)
    (let* ((coefficient (hydra-decimal-coefficient x))
           (scale (hydra-decimal-scale x))
           (neg (minusp coefficient))
           (digits (write-to-string (abs coefficient)))
           (sign (if neg "-" ""))
           (adjusted-exp (- (+ (length digits) -1) scale)))
      (if (and (>= adjusted-exp -6) (< adjusted-exp 21))
          ;; Positional form.
          (cond
            ((<= scale 0)
             ;; Whole value: pad with trailing zeros (no fraction, no ".0").
             (concatenate 'string sign digits (make-string (- scale) :initial-element #\0)))
            ((< scale (length digits))
             (format nil "~A~A.~A" sign (subseq digits 0 (- (length digits) scale)) (subseq digits (- (length digits) scale))))
            (t (format nil "~A0.~A~A" sign (make-string (- scale (length digits)) :initial-element #\0) digits)))
          ;; Exponent form: always one digit before the point AND a fractional part.
          (let* ((lead-digit (char digits 0))
                 (rest (subseq digits 1))
                 (mantissa (if (> (length rest) 0)
                               (format nil "~A.~A" lead-digit rest)
                               (format nil "~A.0" lead-digit)))
                 (exp-sign (if (< adjusted-exp 0) "-" "+")))
            (format nil "~A~Ae~A~A" sign mantissa exp-sign (abs adjusted-exp)))))))

;; print_bigint :: BigInteger -> String
;; Convert a bigint (Integer) to string.
(defvar hydra_overlay_common_lisp_lib_literals_print_bigint
  (lambda (x)
    (write-to-string x)))

;; print_boolean :: Bool -> String
;; Convert a boolean to string.
(defvar hydra_overlay_common_lisp_lib_literals_print_boolean
  (lambda (x)
    (if x "true" "false")))

;; show_float :: Double -> String
;; Convert a float (Double) to string.
(defvar hydra_overlay_common_lisp_lib_literals_show_float
  (lambda (x)
    (haskell-show-float (float x 1.0d0))))

;; print_float32 :: Float -> String
;; Convert a float32 (Float) to string.
;; The input is a double representing a single-float value.
;; Convert to single-float first for correct precision display.
(defvar hydra_overlay_common_lisp_lib_literals_print_float32
  (lambda (x)
    (haskell-show-float-single (float x 1.0f0))))

;; print_float64 :: Double -> String
;; Convert a float64 (Double) to string.
(defvar hydra_overlay_common_lisp_lib_literals_print_float64
  (lambda (x)
    (haskell-show-float (float x 1.0d0))))

;; show_int :: Int -> String
;; Convert an int to string.
(defvar hydra_overlay_common_lisp_lib_literals_show_int
  (lambda (x)
    (write-to-string x)))

;; print_int8 :: Int8 -> String
;; Convert an int8 to string.
(defvar hydra_overlay_common_lisp_lib_literals_print_int8
  (lambda (x)
    (write-to-string x)))

;; print_int16 :: Int16 -> String
;; Convert an int16 to string.
(defvar hydra_overlay_common_lisp_lib_literals_print_int16
  (lambda (x)
    (write-to-string x)))

;; print_int32 :: Int32 -> String
;; Convert an int32 to string.
(defvar hydra_overlay_common_lisp_lib_literals_print_int32
  (lambda (x)
    (write-to-string x)))

;; print_int64 :: Int64 -> String
;; Convert an int64 to string.
(defvar hydra_overlay_common_lisp_lib_literals_print_int64
  (lambda (x)
    (write-to-string x)))

;; print_string :: String -> String
;; Convert a string to a quoted string representation.
;; Haskell-compatible quoted representation.
(defvar hydra_overlay_common_lisp_lib_literals_print_string
  (lambda (s)
    (let ((acc (make-array 0 :element-type 'character :adjustable t :fill-pointer 0)))
      (vector-push-extend #\" acc)
      (loop for c across s
            do (let ((code (char-code c)))
                 (cond
                   ((char= c #\\) (vector-push-extend #\\ acc) (vector-push-extend #\\ acc))
                   ((char= c #\") (vector-push-extend #\\ acc) (vector-push-extend #\" acc))
                   ((char= c #\Newline) (vector-push-extend #\\ acc) (vector-push-extend #\n acc))
                   ((char= c #\Return) (vector-push-extend #\\ acc) (vector-push-extend #\r acc))
                   ((char= c #\Tab) (vector-push-extend #\\ acc) (vector-push-extend #\t acc))
                   ;; Haskell control char names
                   ((= code 0) (dolist (ch (coerce "\\NUL" 'list)) (vector-push-extend ch acc)))
                   ((= code 7) (dolist (ch (coerce "\\a" 'list)) (vector-push-extend ch acc)))
                   ((= code 8) (dolist (ch (coerce "\\b" 'list)) (vector-push-extend ch acc)))
                   ((= code 11) (dolist (ch (coerce "\\v" 'list)) (vector-push-extend ch acc)))
                   ((= code 12) (dolist (ch (coerce "\\f" 'list)) (vector-push-extend ch acc)))
                   ((= code 127) (dolist (ch (coerce "\\DEL" 'list)) (vector-push-extend ch acc)))
                   ;; Non-ASCII: use Haskell decimal escape
                   ((> code 127)
                    (vector-push-extend #\\ acc)
                    (dolist (ch (coerce (write-to-string code) 'list))
                      (vector-push-extend ch acc)))
                   ;; Other control chars (1-6, 14-31): use decimal escape
                   ((< code 32)
                    (vector-push-extend #\\ acc)
                    (dolist (ch (coerce (write-to-string code) 'list))
                      (vector-push-extend ch acc)))
                   (t (vector-push-extend c acc)))))
      (vector-push-extend #\" acc)
      (coerce acc 'string))))

;; show_uint :: Uint -> String
;; Convert a uint to string.
(defvar hydra_overlay_common_lisp_lib_literals_show_uint
  (lambda (x)
    (write-to-string x)))

;; print_uint8 :: Uint8 -> String
;; Convert a uint8 to string.
(defvar hydra_overlay_common_lisp_lib_literals_print_uint8
  (lambda (x)
    (write-to-string x)))

;; print_uint16 :: Uint16 -> String
;; Convert a uint16 to string.
(defvar hydra_overlay_common_lisp_lib_literals_print_uint16
  (lambda (x)
    (write-to-string x)))

;; print_uint32 :: Uint32 -> String
;; Convert a uint32 to string.
(defvar hydra_overlay_common_lisp_lib_literals_print_uint32
  (lambda (x)
    (write-to-string x)))

;; print_uint64 :: Uint64 -> String
;; Convert a uint64 to string.
(defvar hydra_overlay_common_lisp_lib_literals_print_uint64
  (lambda (x)
    (write-to-string x)))

;; base64_to_binary :: String -> ByteString (base64 decoding)
;; Convert string to binary by base64 decoding.
(defvar hydra_overlay_common_lisp_lib_literals_base64_to_binary
  (let ((b64-decode (make-array 128 :initial-element -1)))
    (loop for c across "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"
          for i from 0 do (setf (aref b64-decode (char-code c)) i))
    (lambda (s)
      ;; Strip padding
      (let* ((len (length s))
             (pad (cond ((and (> len 0) (char= (char s (1- len)) #\=))
                         (if (and (> len 1) (char= (char s (- len 2)) #\=)) 2 1))
                        (t 0)))
             (in-len (- len pad))
             (result nil))
        (loop for i from 0 below in-len by 4
              do (let* ((a (aref b64-decode (char-code (char s i))))
                        (b (if (< (1+ i) in-len) (aref b64-decode (char-code (char s (1+ i)))) 0))
                        (c (if (< (+ i 2) in-len) (aref b64-decode (char-code (char s (+ i 2)))) 0))
                        (d (if (< (+ i 3) in-len) (aref b64-decode (char-code (char s (+ i 3)))) 0)))
                   (push (logior (ash a 2) (ash b -4)) result)
                   (when (< (+ i 2) in-len)
                     (push (logand (logior (ash b 4) (ash c -2)) #xFF) result))
                   (when (< (+ i 3) in-len)
                     (push (logand (logior (ash c 6) d) #xFF) result))))
        (nreverse result)))))

;; uint :: UintPrecision -> Uint -> Uint
;; Convert a uint to a given precision.
(defvar hydra_overlay_common_lisp_lib_literals_uint
  (lambda (precision)
    (declare (ignore precision))
    (lambda (x) x)))

;; uint8_to_bigint :: Uint8 -> BigInteger
;; Convert a uint8 to a bigint (Integer).
(defvar hydra_overlay_common_lisp_lib_literals_uint8_to_bigint
  (lambda (x) x))

;; uint16_to_bigint :: Uint16 -> BigInteger
;; Convert a uint16 to a bigint (Integer).
(defvar hydra_overlay_common_lisp_lib_literals_uint16_to_bigint
  (lambda (x) x))

;; uint32_to_bigint :: Uint32 -> BigInteger
;; Convert a uint32 to a bigint (Integer).
(defvar hydra_overlay_common_lisp_lib_literals_uint32_to_bigint
  (lambda (x) x))

;; uint64_to_bigint :: Uint64 -> BigInteger
;; Convert a uint64 to a bigint (Integer).
(defvar hydra_overlay_common_lisp_lib_literals_uint64_to_bigint
  (lambda (x) x))
