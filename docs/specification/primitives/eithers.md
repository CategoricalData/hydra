<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.lib.eithers

The either type is Hydra's error/alternative type: a value of either<t1, t2> is either left(x), conventionally carrying an error or alternative of type t1, or right(y), carrying a success value of type t2.

The either type is a right-biased monad: right (the unit), map, apply, and bind operate on the right side, and the left type is held fixed through a computation, so a chain of steps shares a common error type.

This module provides the full monad row -- right, map, apply, bind, and compose -- together with the dual constructor left, elimination (cases), predicates, and traversal.

The fundamental eliminator is cases; every other primitive in this module can be derived from it.

## apply

Applicative apply for either: combine a function under either and an argument under either.

`primitive apply : ∀x, y, z. (ef: either x (y → z)) → (ex: either x y) → either x z`

**Parameters**

- `ef` (`either x (y → z)`): the either containing the function to apply
- `ex` (`either x y`): the either containing the argument

**Returns** `either x z`

*Since: 0.17.6.*

apply(ef, ex) returns right(f(x)) when ef is right(f) and ex is right(x).

If either argument is a left, the result is that left; when both arguments are left, the first (function-side) left is returned — first error wins, and ex is not consulted once ef is known to be a left.

apply(ef, ex) is bind(ef, \f -> map(f, ex)); this defining equation is the specification, and the default implementation.

Total. Corresponds to Haskell's (<*>) :: Either a (b -> c) -> Either a b -> Either a c.

## bimap

Map over both sides of an either value.

`primitive bimap : ∀x, y, z, w. (f: (x → z)) → (g: (y → w)) → (e: either x y) → either z w`

**Parameters**

- `f` (`x → z`): the function to apply to a Left value
- `g` (`y → w`): the function to apply to a Right value
- `e` (`either x y`): the either value to map over

**Returns** `either z w`

*Since: 0.15.*

bimap(f, g, e) applies f to the contained value if e is a Left, or g if e is a Right; the result retains the same Left/Right variant.

Total. Corresponds to Haskell's Data.Bifunctor.bimap :: (a -> c) -> (b -> d) -> Either a b -> Either c d.

**[HYDRA-CORE-LIB-EITHERS-BIMAP-MAPS-BOTH-SIDES-INDEPENDENTLY] (requirement)** bimap applies the first function if the either is a left and the second function if it is a right, preserving the left/right variant of the result.

## bind

Bind (flatMap) for either: if Right, apply the function; if Left, return unchanged.

`primitive bind : ∀x, y, z. (e: either x y) → (f: (y → either x z)) → either x z`

**Parameters**

- `e` (`either x y`): the either value to bind
- `f` (`y → either x z`): the function to apply to a Right value

**Returns** `either x z`

*Since: 0.15.*

bind(e, f) is the monadic bind for either with a fixed Left type: if e is Right v, the result is f(v); if e is Left x, the result is Left x with the Left type preserved.

Used to chain computations that may fail with a common error type.

Total. Corresponds to Haskell's (>>=) :: Either a b -> (b -> Either a c) -> Either a c.

**[HYDRA-CORE-LIB-EITHERS-BIND-CHAINS-ON-RIGHT-SHORT-CIRCUITS-ON-LEFT] (requirement)** bind applies the continuation function when the either is a right, propagating the continuation's own result (which may itself be a left or right); when the either is a left, bind returns that left unchanged without invoking the continuation.

## compose

Kleisli composition for either.

`primitive compose : ∀x, y, z, w. (f: (x → either w y)) → (g: (y → either w z)) → (x: x) → either w z`

**Parameters**

- `f` (`x → either w y`): the first Kleisli arrow to apply
- `g` (`y → either w z`): the second Kleisli arrow to apply
- `x` (`x`): the input value

**Returns** `either w z`

*Since: 0.17.6.*

compose(f, g, x) is bind(f(x), g); this defining equation is the specification, and the default implementation.

If either f(x) or the second stage produces a left, the result is that left.

Total. Corresponds to Kleisli composition (>=>) specialised to Either with a fixed Left type.

## either

Eliminate an either value by applying one of two functions.

`primitive either : ∀x, y, z. (f: (x → z)) → (g: (y → z)) → (e: either x y) → z`

**Parameters**

- `f` (`x → z`): the function to apply to a Left value
- `g` (`y → z`): the function to apply to a Right value
- `e` (`either x y`): the either value to eliminate

**Returns** `z`

*Deprecated since: 0.18.*

either(f, g, e) returns f(x) if e is Left x and g(y) if e is Right y.

The fundamental eliminator for the either type; every other primitive in this namespace can be derived from it.

Total. Corresponds to Haskell's either :: (a -> c) -> (b -> c) -> Either a b -> c.

Deprecated since 0.18. Use: cases.

Note that the argument order also changed in the replacement: cases takes the scrutinee first.

**[HYDRA-CORE-LIB-EITHERS-EITHER-ELIMINATES-BY-VARIANT] (requirement)** either applies the first function if given a left value and the second function if given a right value, returning that function's result directly.

## foldList

Left-fold over a list with an Either-returning function, short-circuiting on Left.

`primitive foldList : ∀x, y, z. (f: (x → y → either z x)) → (acc0: x) → (xs: list y) → either z x`

**Parameters**

- `f` (`x → y → either z x`): the Either-returning folding function
- `acc0` (`x`): the initial accumulator value
- `xs` (`list y`): the list to fold over

**Returns** `either z x`

*Since: 0.17.6.*

foldList(f, acc0, xs) folds f over xs from the left, threading an accumulator of type a, where each application may fail with Left e: it iterates while f returns Right, propagates Left on the first failure, and returns Right (final accumulator) if all elements were processed.

Corresponds to a short-circuiting variant of Haskell's foldM specialised to Either.

Renamed from hydra.lib.eithers.foldl, to distinguish the monadic fold from the plain list fold hydra.lib.lists.foldl.

**[HYDRA-CORE-LIB-EITHERS-FOLD-LIST-FOLDS-LEFT-SHORT-CIRCUITING-ON-LEFT] (requirement)** foldList folds the given function over the list from the left, threading an accumulator through successive right results; the first left result returned by the step function short-circuits the whole fold to that left, and folding the empty list returns right of the initial accumulator unchanged.

## isLeft

Check whether an either is a Left value.

`primitive isLeft : ∀x, y. (e: either x y) → boolean`

**Parameters**

- `e` (`either x y`): the either value to test

**Returns** `boolean`

*Since: 0.15.*

True if the argument is a Left variant, false if a Right.

Total. Corresponds to Haskell's Data.Either.isLeft :: Either a b -> Bool.

**[HYDRA-CORE-LIB-EITHERS-IS-LEFT-TESTS-LEFT-VARIANT] (requirement)** isLeft returns true exactly when the either is a left value, and false for a right value.

## isRight

Check whether an either is a Right value.

`primitive isRight : ∀x, y. (e: either x y) → boolean`

**Parameters**

- `e` (`either x y`): the either value to test

**Returns** `boolean`

*Since: 0.15.*

True if the argument is a Right variant, false if a Left.

Total. Corresponds to Haskell's Data.Either.isRight :: Either a b -> Bool.

**[HYDRA-CORE-LIB-EITHERS-IS-RIGHT-TESTS-RIGHT-VARIANT] (requirement)** isRight returns true exactly when the either is a right value, and false for a left value.

## left

Construct a left (error/exceptional) either value.

`primitive left : ∀x, y. (x: x) → either x y`

**Parameters**

- `x` (`x`): the value to wrap as a Left

**Returns** `either x y`

*Since: 0.17.6.*

left(x) is Left x. The dual constructor to right, injecting into the Left (error/exceptional) side of an either.

Total. Corresponds to Haskell's Left :: a -> Either a b.

**[HYDRA-CORE-LIB-EITHERS-LEFT-CONSTRUCTS-LEFT-VARIANT] (requirement)** left wraps a value as the left (error/exceptional) variant of an either.

## lefts

Extract all Left values from a list of either values.

`primitive lefts : ∀x, y. (xs: list (either x y)) → list x`

**Parameters**

- `xs` (`list (either x y)`): the list of either values to extract Lefts from

**Returns** `list x`

*Since: 0.15.*

lefts(xs) returns a list containing every Left value in xs, in original order, with Right values discarded.

Total. Corresponds to Haskell's Data.Either.lefts :: [Either a b] -> [a].

**[HYDRA-CORE-LIB-EITHERS-LEFTS-EXTRACTS-LEFT-VALUES-PRESERVING-ORDER] (requirement)** lefts returns the list of every left value in the input list, in original order, discarding right values; given a list of only right values, or an empty list, the result is the empty list.

## map

Map a function over the Right side of an either (standard functor map).

`primitive map : ∀x, y, z. (f: (x → y)) → (e: either z x) → either z y`

**Parameters**

- `f` (`x → y`): the function to apply to a Right value
- `e` (`either z x`): the either value to map over

**Returns** `either z y`

*Since: 0.15.*

map(f, e) returns Right (f y) if e is Right y, or Left x unchanged if e is Left x.

The functor instance for either; treats the Right variant as the focus and leaves the Left variant alone.

Total. Corresponds to Haskell's fmap :: (a -> b) -> Either e a -> Either e b.

**[HYDRA-CORE-LIB-EITHERS-MAP-MAPS-RIGHT-PRESERVES-LEFT] (requirement)** map applies the given function to the contained value when the either is a right, and leaves a left value completely unchanged.

## mapList

Map a function returning either over a list, collecting results or short-circuiting on Left.

`primitive mapList : ∀x, y, z. (f: (x → either z y)) → (xs: list x) → either z (list y)`

**Parameters**

- `f` (`x → either z y`): the either-returning function to apply to each element
- `xs` (`list x`): the list to map over

**Returns** `either z (list y)`

*Since: 0.15.*

mapList(f, xs) applies f to each element of xs. If every application returns Right, the result is Right of the list of contained values, in original order. The first application that returns Left short-circuits the whole result to that Left.

Total. Corresponds to Haskell's traverse :: (a -> Either e b) -> [a] -> Either e [b].

**[HYDRA-CORE-LIB-EITHERS-MAP-LIST-TRAVERSES-COLLECTING-OR-SHORT-CIRCUITING] (requirement)** mapList applies the given either-returning function to each element of the list; if every application returns a right, the result is a right of the list of contained values in original order, and the first application returning a left short-circuits the whole result to that left; folding the empty list returns a right of the empty list.

## mapOptional

Map a function returning either over an optional, or return Right none if none.

`primitive mapOptional : ∀x, y, z. (f: (x → either z y)) → (m: optional x) → either z (optional y)`

**Parameters**

- `f` (`x → either z y`): the either-returning function to apply to the contained value
- `m` (`optional x`): the optional to map over

**Returns** `either z (optional y)`

*Since: 0.15.*

mapOptional(f, m) returns Right none if m is none; otherwise applies f to the contained value and returns the result with Right wrapped around given.

Total. Corresponds to Haskell's traverse :: (a -> Either e b) -> Maybe a -> Either e (Maybe b).

**[HYDRA-CORE-LIB-EITHERS-MAP-OPTIONAL-TRAVERSES-OPTIONAL-COLLECTING-OR-SHORT-CIRCUITING] (requirement)** mapOptional returns a right of none when the input optional is none; when the input is given a value, it applies the given function to that value and lifts a right result back into right of given, or propagates a left result unchanged.

## mapSet

Map a function returning either over a set, collecting results or short-circuiting on Left.

`primitive mapSet : ∀x, y, z. (f: (x → either z y)) → (s: set x) → either z (set y) where ordering x, ordering y`

**Parameters**

- `f` (`x → either z y`): the either-returning function to apply to each element
- `s` (`set x`): the set to map over

**Returns** `either z (set y)`

*Since: 0.15.*

mapSet(f, s) applies f to each element of s in unspecified order. If every application returns Right, the result is Right of the set of contained values (deduplicated by the result type's ordering); the first application returning Left short-circuits the whole result to that Left.

Requires an 'ordering' constraint on the input and output element types.

Total. Corresponds to Haskell's traverse-style operation specialised to Set.

**[HYDRA-CORE-LIB-EITHERS-MAP-SET-TRAVERSES-SET-COLLECTING-OR-SHORT-CIRCUITING] (requirement)** mapSet applies the given either-returning function to each element of the set; if every application returns a right, the result is a right of the set of contained values (deduplicated by the result type's ordering), and the first application returning a left short-circuits the whole result to that left; mapping the empty set returns a right of the empty set.

## partition

Partition a list of either values into lefts and rights.

`primitive partition : ∀x, y. (xs: list (either x y)) → (list x, list y)`

**Parameters**

- `xs` (`list (either x y)`): the list of either values to partition

**Returns** `(list x, list y)`

*Since: 0.17.6.*

partition(xs) returns a pair (lefts, rights) where lefts contains every Left value from xs in original order and rights contains every Right value from xs in original order.

Total. Corresponds to Haskell's Data.Either.partitionEithers :: [Either a b] -> ([a], [b]).

Renamed from hydra.lib.eithers.partitionEithers.

**[HYDRA-CORE-LIB-EITHERS-PARTITION-SPLITS-INTO-LEFTS-AND-RIGHTS] (requirement)** partition returns a pair of (every left value in the input, every right value in the input), each preserving original relative order; an all-left, all-right, or empty input list degrades to the corresponding (full, empty) / (empty, full) / (empty, empty) pairing.

## right

Construct a right (success/normal) either value.

`primitive right : ∀x, y. (x: y) → either x y`

**Parameters**

- `x` (`y`): the value to wrap as a Right

**Returns** `either x y`

*Since: 0.17.6.*

right(x) is Right x. The dual constructor to left, injecting into the Right (success/normal) side of an either.

Total. Corresponds to Haskell's Right :: b -> Either a b.

**[HYDRA-CORE-LIB-EITHERS-RIGHT-CONSTRUCTS-RIGHT-VARIANT] (requirement)** right wraps a value as the right (success/normal) variant of an either.

## rights

Extract all Right values from a list of either values.

`primitive rights : ∀x, y. (xs: list (either x y)) → list y`

**Parameters**

- `xs` (`list (either x y)`): the list of either values to extract Rights from

**Returns** `list y`

*Since: 0.15.*

rights(xs) returns a list containing every Right value in xs, in original order, with Left values discarded.

Total. Corresponds to Haskell's Data.Either.rights :: [Either a b] -> [b].

**[HYDRA-CORE-LIB-EITHERS-RIGHTS-EXTRACTS-RIGHT-VALUES-PRESERVING-ORDER] (requirement)** rights returns the list of every right value in the input list, in original order, discarding left values; given a list of only left values, or an empty list, the result is the empty list.
