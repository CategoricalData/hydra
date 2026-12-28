
-- | Implementations of the Hydra standard libraries in Haskell
module Hydra.Core.Overlay.Haskell.Libraries (
  module Hydra.Core.Overlay.Haskell.Libraries,
) where

import Hydra.Kernel
import Hydra.Core.Overlay.Haskell.Dsl.Prims as Prims
import qualified Hydra.Core.Overlay.Haskell.Dsl.Terms as Terms
import qualified Hydra.Core.Overlay.Haskell.Dsl.Types as Types
import qualified Hydra.Core.Ordering as KernelOrdering
import qualified Hydra.Core.Strip as Strip

import qualified Hydra.Core.Overlay.Haskell.Lib.Chars as Chars
import qualified Hydra.Core.Overlay.Haskell.Lib.Eithers as Eithers
import qualified Hydra.Core.Overlay.Haskell.Lib.Functions as Functions
import qualified Hydra.Core.Overlay.Haskell.Lib.Hashing as Hashing
import qualified Hydra.Core.Overlay.Haskell.Lib.Lists as Lists
import qualified Hydra.Core.Overlay.Haskell.Lib.Literals as Literals
import qualified Hydra.Core.Overlay.Haskell.Lib.Logic as Logic
import qualified Hydra.Core.Overlay.Haskell.Lib.Maps as Maps
import qualified Hydra.Core.Overlay.Haskell.Lib.Math as Math
import qualified Hydra.Core.Overlay.Haskell.Lib.Optionals as Optionals
import qualified Hydra.Core.Overlay.Haskell.Lib.Pairs as Pairs
import qualified Hydra.Core.Overlay.Haskell.Lib.Regex as Regex
import qualified Hydra.Core.Overlay.Haskell.Lib.Sets as Sets
import qualified Hydra.Core.Overlay.Haskell.Lib.Strings as Strings
import qualified Hydra.Core.Overlay.Haskell.Lib.Text as Text
import qualified Hydra.Core.Lib.Chars as DefChars
import qualified Hydra.Core.Lib.Effects as DefEffects
import qualified Hydra.Core.Lib.Eithers as DefEithers
import qualified Hydra.Core.Lib.Equality as DefEquality
import qualified Hydra.Core.Lib.Files as DefFiles
import qualified Hydra.Core.Lib.Functions as DefFunctions
import qualified Hydra.Core.Lib.Hashing as DefHashing
import qualified Hydra.Core.Lib.Lists as DefLists
import qualified Hydra.Core.Lib.Literals as DefLiterals
import qualified Hydra.Core.Lib.Logic as DefLogic
import qualified Hydra.Core.Lib.Maps as DefMaps
import qualified Hydra.Core.Lib.Math as DefMath
import qualified Hydra.Core.Lib.Optionals as DefOptionals
import qualified Hydra.Core.Lib.Ordering as DefOrdering
import qualified Hydra.Core.Lib.Pairs as DefPairs
import qualified Hydra.Core.Lib.Regex as DefRegex
import qualified Hydra.Core.Lib.Sets as DefSets
import qualified Hydra.Core.Lib.Strings as DefStrings
import qualified Hydra.Core.Lib.System as DefSystem
import qualified Hydra.Core.Lib.Text as DefText

import qualified Data.List as L
import qualified Data.Map as M
import qualified Data.Scientific as Sci
import qualified Data.Set as S


-- Term coders for type variables (used in primitive implementations)
a_, b_, c_, d_, k_, k1_, k2_, s_, v_, v1_, v2_, w_, x_, y_, z_ :: TermCoder Term
a_ = variable "a"
b_ = variable "b"
c_ = variable "c"
d_ = variable "d"
k_ = variable "k"
k1_ = variable "k1"
k2_ = variable "k2"
s_ = variable "s"
v_ = variable "v"
v1_ = variable "v1"
v2_ = variable "v2"
w_ = variable "w"
x_ = variable "x"
y_ = variable "y"
z_ = variable "z"

-- | A term paired with its order key (#848). Equality and ordering compare the keys, so union variants compare in
--   declared order and annotations are ignored at every depth.
data OrderedTerm = OrderedTerm {orderedTermKey :: Term, orderedTermValue :: Term}

instance Eq OrderedTerm where
  a == b = compare a b == EQ

instance Ord OrderedTerm where
  compare a b = termCompareOrdering (orderedTermKey a) (orderedTermKey b)

-- | A term coder for a value compared by its order key
ordered :: String -> TermCoder OrderedTerm
ordered v = TermCoder (Types.var v) encode decode
  where
    encode _cx g t = (\k -> OrderedTerm k t) <$> KernelOrdering.termOrderKey g t
    decode _cx = Right . orderedTermValue

-- | A term coder for a map key or set element. Like 'ordered', but the stored term also has its annotations removed
--   at every depth, so keys which differ only in annotations are the same key.
orderedKey :: String -> TermCoder OrderedTerm
orderedKey v = TermCoder (Types.var v) encode decode
  where
    encode _cx g t = (\k -> OrderedTerm k (Strip.removeTermAnnotations t)) <$> KernelOrdering.termOrderKey g t
    decode _cx = Right . orderedTermValue

-- Ordered term coders for type variables: "o" for compared values, "s" for map keys and set elements
k1s_, k2s_, ks_, xo_, xs_, yo_, ys_ :: TermCoder OrderedTerm
k1s_ = orderedKey "k1"
k2s_ = orderedKey "k2"
ks_ = orderedKey "k"
xo_ = ordered "x"
xs_ = orderedKey "x"
yo_ = ordered "y"
ys_ = orderedKey "y"

-- | A TermCoder for function types which uses beta reduction to bridge term-level
--   functions to native functions. This allows higher-order primitives like map,
--   filter, foldl, etc. to use native implementations rather than eval-level ones.
--   Used by the DYNAMIC higher-order primitives (those that must inspect a reduced
--   per-element application result), pending their migration to term-level
--   defaultImplementations under issue #446.
fun :: TermCoder x -> TermCoder y -> TermCoder (x -> y)
fun = Prims.functionWithReduce (\cx g t -> reduceTerm cx g True t)

-- | A graph-free TermCoder for function types (issue #446): the bridged native function builds an
--   unreduced @apply funTerm argTerm@ term and lets the outer reducer fold it, rather than calling
--   the reducer here. Used by the STATIC higher-order primitives — those whose result shape is fixed
--   by the (already-reduced) data argument's spine, so they never inspect a reduced per-element
--   application. This is the form that requires no InferenceContext/Graph, enabling the carrier drop.
funT :: TermCoder x -> TermCoder y -> TermCoder (x -> y)
funT = Prims.functionDeferred

hydraLibChars :: Library
hydraLibChars = standardLibrary [
  prim1 DefChars.isAlpha    Chars.isAlpha    int32 boolean,
  prim1 DefChars.isAlphaNum Chars.isAlphaNum int32 boolean,
  prim1 DefChars.isDigit    Chars.isDigit    int32 boolean,
  prim1 DefChars.isLower    Chars.isLower    int32 boolean,
  prim1 DefChars.isSpace    Chars.isSpace    int32 boolean,
  prim1 DefChars.isUpper    Chars.isUpper    int32 boolean,
  prim1 DefChars.toLower    Chars.toLower    int32 int32,
  prim1 DefChars.toUpper    Chars.toUpper    int32 int32]

hydraLibEffects :: Library
hydraLibEffects = standardLibrary [
    -- effects.mapSet is NOT registered here: it is not declared as a kernel primitive at all
    -- right now (see Hydra.Sources.Kernel.Lib.Effects's definitions list, #775) because its
    -- signature trips a pre-existing Java-generator gap. Re-add once the generator is fixed.
    unsupportedEffectPrimitive DefEffects.apply,
    unsupportedEffectPrimitive DefEffects.bind,
    unsupportedEffectPrimitive DefEffects.compose,
    unsupportedEffectPrimitive DefEffects.foldList,
    unsupportedEffectPrimitive DefEffects.map,
    unsupportedEffectPrimitive DefEffects.mapList,
    unsupportedEffectPrimitive DefEffects.mapOptional,
    unsupportedEffectPrimitive DefEffects.pure]

hydraLibFiles :: Library
hydraLibFiles = standardLibrary [
    unsupportedEffectPrimitive DefFiles.appendFile,
    unsupportedEffectPrimitive DefFiles.copy,
    unsupportedEffectPrimitive DefFiles.createDirectory,
    unsupportedEffectPrimitive DefFiles.createSymlink,
    unsupportedEffectPrimitive DefFiles.exists,
    unsupportedEffectPrimitive DefFiles.listDirectory,
    unsupportedEffectPrimitive DefFiles.readFile,
    unsupportedEffectPrimitive DefFiles.readSymlink,
    unsupportedEffectPrimitive DefFiles.removeDirectory,
    unsupportedEffectPrimitive DefFiles.removeFile,
    unsupportedEffectPrimitive DefFiles.rename,
    unsupportedEffectPrimitive DefFiles.status,
    unsupportedEffectPrimitive DefFiles.writeFile]

hydraLibEithers :: Library
hydraLibEithers = standardLibrary [
    prim2       DefEithers.apply            Eithers.apply            (Prims.either_ x_ (funT y_ z_)) (Prims.either_ x_ y_) (Prims.either_ x_ z_),
    prim3       DefEithers.bimap            Eithers.bimap            (funT x_ z_) (funT y_ w_) (Prims.either_ x_ y_) (Prims.either_ z_ w_),
    prim2       DefEithers.bind             Eithers.bind             (Prims.either_ x_ y_) (fun y_ (Prims.either_ x_ z_)) (Prims.either_ x_ z_),
    prim3       DefEithers.compose          Eithers.compose          (fun x_ (Prims.either_ w_ y_)) (fun y_ (Prims.either_ w_ z_)) x_ (Prims.either_ w_ z_),
    prim3       DefEithers.either           Eithers.either           (funT x_ z_) (funT y_ z_) (Prims.either_ x_ y_) z_,
    prim3       DefEithers.foldList         Eithers.foldList         (fun x_ (fun y_ (Prims.either_ z_ x_))) x_ (list y_) (Prims.either_ z_ x_),
    prim3       DefEithers.foldList            Eithers.foldList            (fun x_ (fun y_ (Prims.either_ z_ x_))) x_ (list y_) (Prims.either_ z_ x_),
    prim1       DefEithers.isLeft           Eithers.isLeft           (Prims.either_ x_ y_) boolean,
    prim1       DefEithers.isRight          Eithers.isRight          (Prims.either_ x_ y_) boolean,
    prim1       DefEithers.left             Eithers.left             x_ (Prims.either_ x_ y_),
    prim1       DefEithers.lefts            Eithers.lefts            (list $ Prims.either_ x_ y_) (list x_),
    prim2       DefEithers.map              Eithers.map              (funT x_ y_) (Prims.either_ z_ x_) (Prims.either_ z_ y_),
    prim2       DefEithers.mapList          Eithers.mapList          (fun x_ (Prims.either_ z_ y_)) (list x_) (Prims.either_ z_ (list y_)),
    prim2       DefEithers.mapOptional         Eithers.mapOptional         (fun x_ (Prims.either_ z_ y_)) (optional x_) (Prims.either_ z_ (optional y_)),
    prim2       DefEithers.mapSet           Eithers.mapSet           (fun xs_ (Prims.either_ z_ ys_)) (set xs_) (Prims.either_ z_ (set ys_)),
    prim1       DefEithers.partition        Eithers.partition        (list $ Prims.either_ x_ y_) (pair (list x_) (list y_)),
    prim1       DefEithers.partition Eithers.partition (list $ Prims.either_ x_ y_) (pair (list x_) (list y_)),
    prim1       DefEithers.right            Eithers.right            y_ (Prims.either_ x_ y_),
    prim1       DefEithers.rights           Eithers.rights           (list $ Prims.either_ x_ y_) (list y_)]

-- hydra.core.lib.equality.equal / hydra.core.lib.ordering.compare (+gt/gte/lt/lte/max/min) are
-- registered below at OrderedTerm (xo_), whose Ord instance uses termCompareOrdering on the order key, so they
-- special-case Literal.Decimal for scale-aware comparison per docs/specification/
-- ordering-and-equality.md, instead of using the generic Equality.equal/Ordering.compare
-- (which stay polymorphic Eq/Ord-constrained -- they're also called directly, at
-- non-Term types, by Haskell-generated-Haskell code elsewhere in the kernel, so they
-- must not be narrowed to Term).
--
-- Kernel-type DSL constructors (Hydra.Core.Dsl.Model / Hydra.Core.Overlay.Haskell.Dsl.Meta.Terms)
-- build hydra.core.model.Term/Literal values via the generic, reflective TermInject/Injection
-- encoding rather than the native Term/Literal ADT constructors directly -- e.g. a
-- decimal literal built via the DSL is
-- TermInject(Injection{"hydra.core.model.Term", Field{"literal",
--   TermInject(Injection{"hydra.core.model.Literal", Field{"decimal", <native TermLiteral
--     (LiteralDecimal sci)>}})}}).
-- No reduction/normalization step collapses this to the native shape before a primitive
-- runs (confirmed: Reduction.hs only beta-reduces/deannotates), so decimalPayload below
-- unwraps nested injections to find it.
decimalPayload :: Term -> Maybe Sci.Scientific
decimalPayload (TermLiteral (LiteralDecimal a)) = Just a
decimalPayload (TermInject (Injection _ (Field _ t))) = decimalPayload t
decimalPayload _ = Nothing

-- | Scale-aware comparison of two decimal payloads.
compareDecimals :: Sci.Scientific -> Sci.Scientific -> Ordering
compareDecimals a b
  | a < b = LT
  | a > b = GT
  -- Equal value; scale is -base10Exponent, so smaller scale is the larger
  -- (less negative) exponent.
  | ea > eb = LT
  | ea < eb = GT
  | otherwise = EQ
  where
    ea = Sci.base10Exponent a
    eb = Sci.base10Exponent b

-- | Extract a float payload as a Double, unwrapping the same DSL-injection shape
-- decimalPayload handles. Both Float32 and Float64 widen to Double for comparison,
-- matching the other hosts' float overlay comparators.
floatPayload :: Term -> Maybe Double
floatPayload (TermLiteral (LiteralFloat (FloatValueFloat32 f))) = Just (realToFrac f)
floatPayload (TermLiteral (LiteralFloat (FloatValueFloat64 d))) = Just d
floatPayload (TermInject (Injection _ (Field _ t))) = floatPayload t
floatPayload _ = Nothing

-- | IEEE 754 extended totalOrder comparison (docs/specification/ordering-and-equality.md):
-- NaN is greatest and equal to itself; -0.0 < +0.0. Native Haskell compare/== on
-- Double/Float disagree on both (NaN is unordered; -0.0 == 0.0).
compareFloats :: Double -> Double -> Ordering
compareFloats a b
  | aNaN || bNaN = if aNaN && bNaN then EQ else if aNaN then GT else LT
  | a < b = LT
  | a > b = GT
  | a == 0 && b == 0 = compare (isNegativeZero b) (isNegativeZero a)
  | otherwise = EQ
  where
    aNaN = isNaN a
    bNaN = isNaN b

-- | Structural comparison of two terms, per docs/specification/ordering-and-equality.md:
-- records compare field-by-field in declaration order, unions by declared-variant order
-- then payload (the derived Ord on Term/Literal/etc. already implements this via
-- constructor declaration order -- see Hydra.Core.Model), decimals by numeric value then scale.
--
-- This is a full recursive walk (NOT a check of the top level only): decimalPayload above
-- only recognizes a decimal at the term's own top level (or one Injection layer above it,
-- for DSL-constructed literals) -- a decimal nested inside a Map/List/Set/Record/etc. is
-- invisible to it, so termCompareOrdering must recurse through every container-shaped Term
-- constructor and apply the decimal special-case at each leaf, falling back to the derived
-- Ord only for genuinely decimal-free subtrees (an optimization: once neither side contains
-- a decimal, derived Ord already agrees with structural comparison, since Scientific's Eq/Ord
-- is the only actual divergence point from the spec).
termCompareOrdering :: Term -> Term -> Ordering
termCompareOrdering x y
  | Just a <- decimalPayload x, Just b <- decimalPayload y = compareDecimals a b
  | Just a <- floatPayload x, Just b <- floatPayload y = compareFloats a b
  | otherwise = case (x, y) of
    (TermAnnotated (AnnotatedTerm bx ax), TermAnnotated (AnnotatedTerm by ay)) ->
      termCompareOrdering bx by <> termCompareOrdering ax ay
    (TermApplication (Application fx ax), TermApplication (Application fy ay)) ->
      termCompareOrdering fx fy <> termCompareOrdering ax ay
    (TermCases (CaseStatement tnx dx csx), TermCases (CaseStatement tny dy csy)) ->
      compare tnx tny <> compareMaybeTerm dx dy <> compareCaseAlternatives csx csy
    (TermEither ex, TermEither ey) -> case (ex, ey) of
      (Left lx, Left ly) -> termCompareOrdering lx ly
      (Right rx, Right ry) -> termCompareOrdering rx ry
      (Left _, Right _) -> LT
      (Right _, Left _) -> GT
    (TermInject (Injection tnx (Field fnx fvx)), TermInject (Injection tny (Field fny fvy))) ->
      compare tnx tny <> compare fnx fny <> termCompareOrdering fvx fvy
    (TermLambda (Lambda px dx bx), TermLambda (Lambda py dy by)) ->
      compare px py <> compare dx dy <> termCompareOrdering bx by
    (TermLet (Let bsx bx), TermLet (Let bsy by)) ->
      compareBindings bsx bsy <> termCompareOrdering bx by
    (TermList xs, TermList ys) -> compareTermLists xs ys
    (TermLiteral lx, TermLiteral ly) -> compare lx ly
    (TermMap mx, TermMap my) -> compareTermPairLists (M.toAscList mx) (M.toAscList my)
    (TermOptional mx, TermOptional my) -> case (mx, my) of
      (Nothing, Nothing) -> EQ
      (Nothing, Just _) -> LT
      (Just _, Nothing) -> GT
      (Just tx, Just ty) -> termCompareOrdering tx ty
    (TermPair (x1, x2), TermPair (y1, y2)) -> termCompareOrdering x1 y1 <> termCompareOrdering x2 y2
    (TermProject px, TermProject py) -> compare px py
    (TermRecord (Record tnx fsx), TermRecord (Record tny fsy)) ->
      compare tnx tny <> compareFields fsx fsy
    (TermSet sx, TermSet sy) -> compareTermLists (S.toAscList sx) (S.toAscList sy)
    (TermTypeApplication (TypeApplicationTerm bx tx), TermTypeApplication (TypeApplicationTerm by ty)) ->
      termCompareOrdering bx by <> compare tx ty
    (TermTypeLambda (TypeLambda px bx), TermTypeLambda (TypeLambda py by)) ->
      compare px py <> termCompareOrdering bx by
    (TermUnwrap nx, TermUnwrap ny) -> compare nx ny
    (TermVariable nx, TermVariable ny) -> compare nx ny
    -- Different variants, or a variant with no decimal-bearing substructure (TermUnit, or
    -- a mismatched-variant pair): the derived Ord already agrees with the spec's
    -- declared-variant-order-then-payload rule (constructor declaration order in
    -- Hydra.Core.Model mirrors the DSL, and the payload itself was checked above for the
    -- same-variant cases that can carry a Term).
    _ -> compare x y
  where
    compareMaybeTerm Nothing Nothing = EQ
    compareMaybeTerm Nothing (Just _) = LT
    compareMaybeTerm (Just _) Nothing = GT
    compareMaybeTerm (Just a) (Just b) = termCompareOrdering a b
    compareTermLists [] [] = EQ
    compareTermLists [] (_:_) = LT
    compareTermLists (_:_) [] = GT
    compareTermLists (a:as) (b:bs) = termCompareOrdering a b <> compareTermLists as bs
    compareTermPairLists [] [] = EQ
    compareTermPairLists [] (_:_) = LT
    compareTermPairLists (_:_) [] = GT
    compareTermPairLists ((ka,va):as) ((kb,vb):bs) =
      termCompareOrdering ka kb <> termCompareOrdering va vb <> compareTermPairLists as bs
    compareFields [] [] = EQ
    compareFields [] (_:_) = LT
    compareFields (_:_) [] = GT
    compareFields (Field nax tax : as) (Field nbx tbx : bs) =
      compare nax nbx <> termCompareOrdering tax tbx <> compareFields as bs
    compareCaseAlternatives [] [] = EQ
    compareCaseAlternatives [] (_:_) = LT
    compareCaseAlternatives (_:_) [] = GT
    compareCaseAlternatives (CaseAlternative nax hax : as) (CaseAlternative nbx hbx : bs) =
      compare nax nbx <> termCompareOrdering hax hbx <> compareCaseAlternatives as bs
    compareBindings [] [] = EQ
    compareBindings [] (_:_) = LT
    compareBindings (_:_) [] = GT
    compareBindings (Binding nax tax tsax : as) (Binding nbx tbx tsbx : bs) =
      compare nax nbx <> termCompareOrdering tax tbx <> compare tsax tsbx <> compareBindings as bs

orderedCompare :: OrderedTerm -> OrderedTerm -> Comparison
orderedCompare x y = case compare x y of
  LT -> ComparisonLessThan
  GT -> ComparisonGreaterThan
  EQ -> ComparisonEqualTo

-- | The greater of two values, or the first if they are equal
orderedMax :: OrderedTerm -> OrderedTerm -> OrderedTerm
orderedMax x y = if x >= y then x else y

-- | The lesser of two values, or the first if they are equal
orderedMin :: OrderedTerm -> OrderedTerm -> OrderedTerm
orderedMin x y = if x <= y then x else y

hydraLibEquality :: Library
hydraLibEquality = standardLibrary [
    prim2 DefEquality.equal    (==) xo_ xo_ boolean,
    prim2 DefEquality.notEqual (/=) xo_ xo_ boolean]

hydraLibOrdering :: Library
hydraLibOrdering = standardLibrary [
    prim2 DefOrdering.compare  orderedCompare xo_ xo_ comparison,
    prim2 DefOrdering.gt       (>)            xo_ xo_ boolean,
    prim2 DefOrdering.gte      (>=)           xo_ xo_ boolean,
    prim2 DefOrdering.lt       (<)            xo_ xo_ boolean,
    prim2 DefOrdering.lte      (<=)           xo_ xo_ boolean,
    prim2 DefOrdering.max      orderedMax     xo_ xo_ xo_,
    prim2 DefOrdering.min      orderedMin     xo_ xo_ xo_]

hydraLibFunctions :: Library
hydraLibFunctions = standardLibrary [
    prim1 DefFunctions.absurd   Functions.absurd   x_ y_,
    prim3 DefFunctions.compose  Functions.compose  (funT y_ z_) (funT x_ y_) x_ z_,
    prim2 DefFunctions.const    Functions.const    x_ y_ x_,
    prim3 DefFunctions.flip     Functions.flip     (funT x_ (funT y_ z_)) y_ x_ z_,
    prim1 DefFunctions.identity Functions.identity x_ x_]

hydraLibLists :: Library
hydraLibLists = standardLibrary [
    prim2     DefLists.apply        Lists.apply         (list $ funT x_ y_) (list x_) (list y_),
    prim2     DefLists.at          Lists.at            int32 (list x_) (optional x_),
    prim2     DefLists.bind        Lists.bind          (list x_) (fun x_ (list y_)) (list y_),
    prim3     DefLists.compose     Lists.compose       (fun x_ (list y_)) (fun y_ (list z_)) x_ (list z_),
    prim1     DefLists.concat      Lists.concat        (list (list x_)) (list x_),
    prim2     DefLists.concat2     Lists.concat2       (list x_) (list x_) (list x_),
    prim2     DefLists.cons        Lists.cons          x_ (list x_) (list x_),
    prim1     DefLists.distinct    Lists.distinct      (list xo_) (list xo_),
    prim2     DefLists.drop        Lists.drop          int32 (list x_) (list x_),
    prim2     DefLists.dropWhile   Lists.dropWhile     (fun x_ boolean) (list x_) (list x_),
    prim2     DefLists.member        Lists.member          xo_ (list xo_) boolean,
    prim2     DefLists.filter      Lists.filter        (fun x_ boolean) (list x_) (list x_),
    prim2     DefLists.find        Lists.find          (fun x_ boolean) (list x_) (optional x_),
    prim3     DefLists.foldList    Lists.foldList      (fun x_ (fun y_ (list x_))) x_ (list y_) (list x_),
    prim3     DefLists.foldl       Lists.foldl         (funT y_ (funT x_ y_)) y_ (list x_) y_,
    prim3     DefLists.foldr       Lists.foldr         (funT x_ (funT y_ y_)) y_ (list x_) y_,
    prim1     DefLists.group       Lists.group         (list xo_) (list (list xo_)),
    prim1     DefLists.head        Lists.head          (list x_) (optional x_),
    prim1     DefLists.init        Lists.init          (list x_) (optional (list x_)),
    prim2     DefLists.join Lists.join   (list x_) (list (list x_)) (list x_),
    prim2     DefLists.join        Lists.join          (list x_) (list (list x_)) (list x_),
    prim2     DefLists.intersperse Lists.intersperse   x_ (list x_) (list x_),
    prim1     DefLists.last        Lists.last          (list x_) (optional x_),
    prim1     DefLists.length      Lists.length        (list x_) int32,
    prim2     DefLists.map         Lists.map           (funT x_ y_) (list x_) (list y_),
    prim2     DefLists.mapGivens   Lists.mapGivens     (fun x_ (optional y_)) (list x_) (list y_),
    prim2     DefLists.mapList     Lists.mapList       (fun x_ (list y_)) (list x_) (list (list y_)),
    prim2     DefLists.mapOptional Lists.mapOptional   (fun x_ (list y_)) (optional x_) (list (optional y_)),
    prim2     DefLists.mapSet      Lists.mapSet        (fun xs_ (list ys_)) (set xs_) (list (set ys_)),
    prim2     DefLists.member      Lists.member        xo_ (list xo_) boolean,
    prim2     DefLists.at     Lists.at       int32 (list x_) (optional x_),
    prim1     DefLists.head   Lists.head     (list x_) (optional x_),
    prim1     DefLists.init   Lists.init     (list x_) (optional (list x_)),
    prim1     DefLists.last   Lists.last     (list x_) (optional x_),
    prim1     DefLists.tail   Lists.tail     (list x_) (optional (list x_)),
    prim1     DefLists.distinct         Lists.distinct           (list xo_) (list xo_),
    prim1     DefLists.isEmpty     Lists.isEmpty       (list x_) boolean,
    prim2     DefLists.partition   Lists.partition     (fun x_ boolean) (list x_) (pair (list x_) (list x_)),
    prim2     DefLists.replicate   Lists.replicate     int32 x_ (list x_),
    prim1     DefLists.reverse     Lists.reverse       (list x_) (list x_),
    prim1     DefLists.singleton   Lists.singleton     x_ (list x_),
    prim1     DefLists.sort        Lists.sort          (list xo_) (list xo_),
    prim2     DefLists.sortBy      Lists.sortBy        (fun x_ yo_) (list x_) (list x_),
    prim2     DefLists.sortBy      Lists.sortBy        (fun x_ yo_) (list x_) (list x_),
    prim2     DefLists.span        Lists.span          (fun x_ boolean) (list x_) (pair (list x_) (list x_)),
    prim1     DefLists.tail        Lists.tail          (list x_) (optional (list x_)),
    prim2     DefLists.take        Lists.take          int32 (list x_) (list x_),
    prim2     DefLists.takeWhile   Lists.takeWhile     (fun x_ boolean) (list x_) (list x_),
    prim1     DefLists.transpose   Lists.transpose     (list (list x_)) (list (list x_)),
    prim1     DefLists.uncons      Lists.uncons        (list x_) (optional (pair x_ (list x_))),
    prim2     DefLists.zip         Lists.zip           (list x_) (list y_) (list (pair x_ y_)),
    prim3     DefLists.zipWith     Lists.zipWith       (funT x_ $ funT y_ z_) (list x_) (list y_) (list z_)]

hydraLibLiterals :: Library
hydraLibLiterals = standardLibrary [
  prim1 DefLiterals.bigintToDecimal   Literals.bigintToDecimal   bigint decimal,
  prim1 DefLiterals.bigintToInt8      Literals.bigintToInt8      bigint int8,
  prim1 DefLiterals.bigintToInt16     Literals.bigintToInt16     bigint int16,
  prim1 DefLiterals.bigintToInt32     Literals.bigintToInt32     bigint int32,
  prim1 DefLiterals.bigintToInt64     Literals.bigintToInt64     bigint int64,
  prim1 DefLiterals.bigintToUint8     Literals.bigintToUint8     bigint uint8,
  prim1 DefLiterals.bigintToUint16    Literals.bigintToUint16    bigint uint16,
  prim1 DefLiterals.bigintToUint32    Literals.bigintToUint32    bigint uint32,
  prim1 DefLiterals.bigintToUint64    Literals.bigintToUint64    bigint uint64,
  prim1 DefLiterals.binaryToBytes     Literals.binaryToBytes     binary (list int32),
  prim1 DefLiterals.binaryToBase64    Literals.binaryToBase64    binary string,
  prim1 DefLiterals.decimalToBigint   Literals.decimalToBigint   decimal bigint,
  prim1 DefLiterals.decimalToFloat32  Literals.decimalToFloat32  decimal float32,
  prim1 DefLiterals.decimalToFloat64  Literals.decimalToFloat64  decimal float64,
  prim1 DefLiterals.float32ToDecimal  Literals.float32ToDecimal  float32 decimal,
  prim1 DefLiterals.float32ToFloat64  Literals.float32ToFloat64  float32 float64,
  prim1 DefLiterals.float64ToDecimal  Literals.float64ToDecimal  float64 decimal,
  prim1 DefLiterals.float64ToFloat32  Literals.float64ToFloat32  float64 float32,
  prim1 DefLiterals.int8ToBigint      Literals.int8ToBigint      int8 bigint,
  prim1 DefLiterals.int16ToBigint     Literals.int16ToBigint     int16 bigint,
  prim1 DefLiterals.int32ToBigint     Literals.int32ToBigint     int32 bigint,
  prim1 DefLiterals.int64ToBigint     Literals.int64ToBigint     int64 bigint,
  prim1 DefLiterals.parseBigint       Literals.parseBigint       string (optional bigint),
  prim1 DefLiterals.parseBoolean       Literals.parseBoolean       string (optional boolean),
  prim1 DefLiterals.parseDecimal      Literals.parseDecimal      string (optional decimal),
  prim1 DefLiterals.parseFloat32      Literals.parseFloat32      string (optional float32),
  prim1 DefLiterals.parseFloat64      Literals.parseFloat64      string (optional float64),
  prim1 DefLiterals.parseInt8         Literals.parseInt8         string (optional int8),
  prim1 DefLiterals.parseInt16        Literals.parseInt16        string (optional int16),
  prim1 DefLiterals.parseInt32        Literals.parseInt32        string (optional int32),
  prim1 DefLiterals.parseInt64        Literals.parseInt64        string (optional int64),
  prim1 DefLiterals.parseString        Literals.parseString        string (optional string),
  prim1 DefLiterals.parseUint8        Literals.parseUint8        string (optional uint8),
  prim1 DefLiterals.parseUint16       Literals.parseUint16       string (optional uint16),
  prim1 DefLiterals.parseUint32       Literals.parseUint32       string (optional uint32),
  prim1 DefLiterals.parseUint64       Literals.parseUint64       string (optional uint64),
  prim1 DefLiterals.printBigint       Literals.printBigint       bigint string,
  prim1 DefLiterals.printBoolean       Literals.printBoolean       boolean string,
  prim1 DefLiterals.printDecimal      Literals.printDecimal      decimal string,
  prim1 DefLiterals.printFloat32      Literals.printFloat32      float32 string,
  prim1 DefLiterals.printFloat64      Literals.printFloat64      float64 string,
  prim1 DefLiterals.printInt8         Literals.printInt8         int8 string,
  prim1 DefLiterals.printInt16        Literals.printInt16        int16 string,
  prim1 DefLiterals.printInt32        Literals.printInt32        int32 string,
  prim1 DefLiterals.printInt64        Literals.printInt64        int64 string,
  prim1 DefLiterals.printString        Literals.printString        string string,
  prim1 DefLiterals.printUint8        Literals.printUint8        uint8 string,
  prim1 DefLiterals.printUint16       Literals.printUint16       uint16 string,
  prim1 DefLiterals.printUint32       Literals.printUint32       uint32 string,
  prim1 DefLiterals.printUint64       Literals.printUint64       uint64 string,
  prim1 DefLiterals.base64ToBinary    Literals.base64ToBinary    string binary,
  prim1 DefLiterals.uint8ToBigint     Literals.uint8ToBigint     uint8 bigint,
  prim1 DefLiterals.uint16ToBigint    Literals.uint16ToBigint    uint16 bigint,
  prim1 DefLiterals.uint32ToBigint    Literals.uint32ToBigint    uint32 bigint,
  prim1 DefLiterals.uint64ToBigint    Literals.uint64ToBigint    uint64 bigint]

hydraLibLogic :: Library
hydraLibLogic = standardLibrary [
    prim2 DefLogic.and    Logic.and    boolean boolean boolean,
    prim3 DefLogic.ifElse Logic.ifElse boolean x_ x_ x_,
    prim1 DefLogic.not    Logic.not    boolean boolean,
    prim2 DefLogic.or     Logic.or     boolean boolean boolean]

hydraLibMaps :: Library
hydraLibMaps = standardLibrary [
    prim3     DefMaps.alter           Maps.alter             (fun (optional v_) (optional v_)) ks_ mapKv mapKv,
    prim3     DefMaps.bimap           Maps.bimap             (fun k1s_ k2s_) (fun v1_ v2_) (Prims.map k1s_ v1_) (Prims.map k2s_ v2_),
    prim2     DefMaps.delete          Maps.delete            ks_ mapKv mapKv,
    prim2     DefMaps.difference      Maps.difference        mapKv mapKv mapKv,
    prim1     DefMaps.elems           Maps.elems             mapKv (list v_),
    prim0     DefMaps.empty           Maps.empty             mapKv,
    prim2     DefMaps.filter          Maps.filter            (fun v_ boolean) mapKv mapKv,
    prim2     DefMaps.filterWithKey   Maps.filterWithKey     (fun ks_ (fun v_ boolean)) mapKv mapKv,
    prim3 DefMaps.findWithDefault Maps.findWithDefault   v_ ks_ mapKv v_,
    prim1     DefMaps.fromList        Maps.fromList          (list $ pair ks_ v_) mapKv,
    prim3     DefMaps.insert          Maps.insert            ks_ v_ mapKv mapKv,
    prim2     DefMaps.intersection    Maps.intersection      mapKv mapKv mapKv,
    prim1     DefMaps.keys            Maps.keys              mapKv (list ks_),
    prim2     DefMaps.lookup          Maps.lookup            ks_ mapKv (optional v_),
    prim2     DefMaps.map             Maps.map               (funT v1_ v2_) (Prims.map ks_ v1_) (Prims.map ks_ v2_),
    prim2     DefMaps.mapKeys         Maps.mapKeys           (fun k1s_ k2s_) (Prims.map k1s_ v_) (Prims.map k2s_ v_),
    prim2     DefMaps.member          Maps.member            ks_ mapKv boolean,
    prim1     DefMaps.isEmpty         Maps.isEmpty           mapKv boolean,
    prim2     DefMaps.singleton       Maps.singleton         ks_ v_ mapKv,
    prim1     DefMaps.size            Maps.size              mapKv int32,
    prim1     DefMaps.toList          Maps.toList            mapKv (list $ pair ks_ v_),
    prim2     DefMaps.union           Maps.union             mapKv mapKv mapKv,
    prim1     DefMaps.unions          Maps.unions            (list mapKv) mapKv]
  where
    mapKv = Prims.map ks_ v_

hydraLibMathFloat64 :: Library
hydraLibMathFloat64 = standardLibrary [
  prim1 DefMath.acos     Math.acos     float64 float64,
  prim1 DefMath.acosh    Math.acosh    float64 float64,
  prim2 DefMath.addFloat64 Math.addFloat64 float64 float64 float64,
  prim1 DefMath.asin     Math.asin     float64 float64,
  prim1 DefMath.asinh    Math.asinh    float64 float64,
  prim1 DefMath.atan     Math.atan     float64 float64,
  prim2 DefMath.atan2    Math.atan2    float64 float64 float64,
  prim1 DefMath.atanh    Math.atanh    float64 float64,
  prim1 DefMath.ceiling  Math.ceiling  float64 float64,
  prim1 DefMath.cos      Math.cos      float64 float64,
  prim1 DefMath.cosh     Math.cosh     float64 float64,
  -- Constraint-polymorphic ('fractional') division: registered once with identity (Term)
  -- coders so the implementation dispatches on the argument's runtime float type (float32
  -- or float64; see Math.divideTerm). Mirrors #566's numeric-class registration pattern.
  prim2 DefMath.divide   Math.divideTerm x_ x_ x_,
  prim0 DefMath.e        Math.e        float64,
  prim1 DefMath.exp      Math.exp      float64 float64,
  prim1 DefMath.floor    Math.floor    float64 float64,
  prim1 DefMath.log      Math.log      float64 float64,
  prim2 DefMath.logBase  Math.logBase  float64 float64 float64,
  prim2 DefMath.mulFloat64 Math.mulFloat64 float64 float64 float64,
  prim1 DefMath.negateFloat64 Math.negateFloat64 float64 float64,
  prim0 DefMath.pi       Math.pi       float64,
  prim2 DefMath.pow      Math.pow      float64 float64 float64,
  prim1 DefMath.round         Math.round         float64 float64,
  prim2 DefMath.roundFloat32  Math.roundFloat32  int32 float32 float32,
  prim2 DefMath.roundFloat64  Math.roundFloat64  int32 float64 float64,
  prim1 DefMath.sin            Math.sin           float64 float64,
  prim1 DefMath.sinh     Math.sinh     float64 float64,
  prim1 DefMath.sqrt     Math.sqrt     float64 float64,
  prim2 DefMath.subFloat64 Math.subFloat64 float64 float64 float64,
  prim1 DefMath.tan      Math.tan      float64 float64,
  prim1 DefMath.tanh     Math.tanh     float64 float64,
  prim1 DefMath.truncate Math.truncate float64 float64]

hydraLibMathInt32 :: Library
hydraLibMathInt32 = standardLibrary [
  -- Constraint-polymorphic ('numeric'/'integral') primitives: registered once with identity
  -- (Term) coders so the implementation dispatches on the argument's runtime type (see
  -- Math.*Term). Mirrors #566's numeric-class registration pattern.
  prim1 DefMath.abs    Math.absTerm    x_ x_,
  prim2 DefMath.add    Math.addTerm    x_ x_ x_,
  prim1 DefMath.even   Math.evenTerm   x_ boolean,
  prim2 DefMath.div Math.divTerm x_ x_ (optional x_),
  prim2 DefMath.mod Math.modTerm x_ x_ (optional x_),
  prim2 DefMath.mul    Math.mulTerm    x_ x_ x_,
  prim1 DefMath.negate Math.negateTerm x_ x_,
  prim1 DefMath.odd    Math.oddTerm x_ boolean,
  prim2 DefMath.range  Math.range  int32 int32 (list int32),
  prim2 DefMath.rem Math.remTerm x_ x_ (optional x_),
  prim1 DefMath.signum Math.signumTerm x_ x_,
  prim2 DefMath.sub    Math.subTerm    x_ x_ x_]

hydraLibOptionals :: Library
hydraLibOptionals = standardLibrary [
    prim2     DefOptionals.apply     Optionals.apply        (optional $ funT x_ y_) (optional x_) (optional y_),
    prim2     DefOptionals.bind      Optionals.bind         (optional x_) (fun x_ (optional y_)) (optional y_),
    prim3 DefOptionals.match     Optionals.match        (optional x_) y_ (funT x_ y_) y_,
    prim1     DefOptionals.givens       Optionals.givens          (list $ optional x_) (list x_),
    prim3     DefOptionals.compose   Optionals.compose      (fun x_ $ optional y_) (fun y_ $ optional z_) x_ (optional z_),
    prim3     DefOptionals.foldList  Optionals.foldList     (fun x_ (fun y_ (optional x_))) x_ (list y_) (optional x_),
    prim2 DefOptionals.withDefault Optionals.withDefault    x_ (optional x_) x_,
    prim1     DefOptionals.givens    Optionals.givens       (list $ optional x_) (list x_),
    prim1     DefOptionals.isGiven    Optionals.isGiven       (optional x_) boolean,
    prim1     DefOptionals.isNone Optionals.isNone    (optional x_) boolean,
    prim2     DefOptionals.map       Optionals.map          (funT x_ y_) (optional x_) (optional y_),
    prim2     DefOptionals.mapList   Optionals.mapList      (fun x_ (optional y_)) (list x_) (optional (list y_)),
    prim2     DefOptionals.mapOptional  Optionals.mapOptional     (fun x_ $ optional y_) (list x_) (list y_),
    prim2     DefOptionals.mapSet    Optionals.mapSet       (fun xs_ (optional ys_)) (set xs_) (optional (set ys_)),
    prim1     DefOptionals.given     Optionals.given        x_ (optional x_),
    prim1     DefOptionals.toList    Optionals.toList       (optional x_) (list x_),
    prim2 DefOptionals.withDefault Optionals.withDefault    x_ (optional x_) x_]

hydraLibPairs :: Library
hydraLibPairs = standardLibrary [
    prim3     DefPairs.bimap  Pairs.bimap      (funT a_ c_) (funT b_ d_) (pair a_ b_) (pair c_ d_),
    prim1     DefPairs.first  Pairs.first      (pair a_ b_) a_,
    prim2     DefPairs.pair   Pairs.pair       a_ b_ (pair a_ b_),
    prim1     DefPairs.second Pairs.second     (pair a_ b_) b_]

hydraLibRegex :: Library
hydraLibRegex = standardLibrary [
  prim2 DefRegex.find       Regex.find       string string (optional string),
  prim2 DefRegex.findAll    Regex.findAll    string string (list string),
  prim2 DefRegex.matches    Regex.matches    string string boolean,
  prim3 DefRegex.replace    Regex.replace    string string string string,
  prim3 DefRegex.replaceAll Regex.replaceAll string string string string,
  prim2 DefRegex.split      Regex.split      string string (list string)]

hydraLibSets :: Library
hydraLibSets = standardLibrary [
    prim2     DefSets.delete       Sets.delete       xs_ (set xs_) (set xs_),
    prim2     DefSets.difference   Sets.difference   (set xs_) (set xs_) (set xs_),
    prim0     DefSets.empty        Sets.empty        (set xs_),
    prim2     DefSets.filter       Sets.filter       (fun xs_ boolean) (set xs_) (set xs_),
    prim1     DefSets.fromList     Sets.fromList     (list xs_) (set xs_),
    prim2     DefSets.insert       Sets.insert       xs_ (set xs_) (set xs_),
    prim2     DefSets.intersection Sets.intersection (set xs_) (set xs_) (set xs_),
    prim2     DefSets.map          Sets.map          (fun xs_ ys_) (set xs_) (set ys_),
    prim2     DefSets.member       Sets.member       xs_ (set xs_) boolean,
    prim1     DefSets.isEmpty      Sets.isEmpty      (set xs_) boolean,
    prim1     DefSets.singleton    Sets.singleton    xs_ (set xs_),
    prim1     DefSets.size         Sets.size         (set xs_) int32,
    prim1     DefSets.toList       Sets.toList       (set xs_) (list xs_),
    prim2     DefSets.union        Sets.union        (set xs_) (set xs_) (set xs_),
    prim1     DefSets.unions       Sets.unions       (list $ set xs_) (set xs_)]

hydraLibStrings :: Library
hydraLibStrings = standardLibrary [
  prim1 DefStrings.concat         Strings.concat         (list string) string,
  prim2 DefStrings.concat2        Strings.concat2        string string string,
  prim2 DefStrings.charAt      Strings.charAt      int32 string (optional int32),
  prim1 DefStrings.concat      Strings.concat      (list string) string,
  prim2 DefStrings.concat2     Strings.concat2     string string string,
  prim1 DefStrings.fromList    Strings.fromList    (list int32) string,
  prim2 DefStrings.join Strings.join string (list string) string,
  prim2 DefStrings.join        Strings.join        string (list string) string,
  prim1 DefStrings.length      Strings.length      string int32,
  prim2 DefStrings.charAt Strings.charAt int32 string (optional int32),
  prim1 DefStrings.isEmpty     Strings.isEmpty     string boolean,
  prim2 DefStrings.splitOn     Strings.splitOn     string string (list string),
  prim1 DefStrings.toList      Strings.toList      string (list int32),
  prim1 DefStrings.toLower     Strings.toLower     string string,
  prim1 DefStrings.toUpper     Strings.toUpper     string string]

hydraLibSystem :: Library
hydraLibSystem = standardLibrary [
    unsupportedEffectPrimitive DefSystem.execute,
    unsupportedEffectPrimitive DefSystem.exit,
    unsupportedEffectPrimitive DefSystem.getEnvironment,
    unsupportedEffectPrimitive DefSystem.getEnvironmentVariable,
    unsupportedEffectPrimitive DefSystem.getTime,
    unsupportedEffectPrimitive DefSystem.getWorkingDirectory,
    unsupportedEffectPrimitive DefSystem.readStdin,
    unsupportedEffectPrimitive DefSystem.writeStderr,
    unsupportedEffectPrimitive DefSystem.writeStdout]

hydraLibHashing :: Library
hydraLibHashing = standardLibrary [
  prim1 DefHashing.sha256 Hashing.sha256 binary binary,
  prim1 DefHashing.sha256Hex Hashing.sha256Hex binary string]

hydraLibText :: Library
hydraLibText = standardLibrary [
  prim1 DefText.decodeUtf8 Text.decodeUtf8 binary (Prims.either_ string string),
  prim1 DefText.encodeUtf8 Text.encodeUtf8 string binary]

standardLibraries :: [Library]
standardLibraries = [
  hydraLibChars,
  hydraLibEffects,
  hydraLibEithers,
  hydraLibEquality,
  hydraLibFiles,
  hydraLibFunctions,
  hydraLibHashing,
  hydraLibLists,
  hydraLibLiterals,
  hydraLibLogic,
  hydraLibMaps,
  hydraLibMathFloat64,
  hydraLibMathInt32,
  hydraLibOptionals,
  hydraLibOrdering,
  hydraLibPairs,
  hydraLibRegex,
  hydraLibSets,
  hydraLibStrings,
  hydraLibSystem,
  hydraLibText]

-- | Assemble a library from its primitives. The library's module name (e.g. "hydra.core.lib.chars")
-- is *derived* from the primitives' shared namespace rather than passed as a literal string (#473):
-- every primitive in a library shares the namespace, so it is read off the first one's
-- PrimitiveDefinition name. Fails loudly on an empty list.
standardLibrary :: [Primitive] -> Library
standardLibrary [] = error "standardLibrary: empty primitive list (cannot derive module name)"
standardLibrary prims = Library {
  libraryName = ns,
  libraryPrefix = L.drop (L.length ("hydra.core.lib." :: String)) $ unModuleName ns,
  libraryPrimitives = prims}
  where
    -- namespace = the primitive name with its final ".<local>" segment dropped
    firstName = unName $ primitiveDefinitionName $ primitiveDefinition $ head prims
    ns = ModuleName $ reverse $ L.drop 1 $ L.dropWhile (/= '.') $ reverse firstName

-- | Register effect primitives for name resolution and inference, while keeping
-- Hydra's pure reducer from interpreting host effects as ordinary terms.
unsupportedEffectPrimitive :: PrimitiveDefinition -> Primitive
unsupportedEffectPrimitive def = Primitive def implementation
  where
    implementation _ _ = Left $ ErrorOther $ OtherError $
      "effect primitive cannot be reduced by Hydra's pure Haskell reducer: "
      ++ unName (primitiveDefinitionName def)
