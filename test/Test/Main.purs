module Test.Main where

import Prelude

import Control.Comonad (extract)
import Control.Extend (duplicate, extend)
import Control.Lazy as CL
import Data.Eq (eq1)
import Data.Foldable (foldMap, foldl, foldr)
import Data.FoldableWithIndex (foldMapWithIndex, foldlWithIndex, foldrWithIndex)
import Data.Functor.Invariant (imap)
import Data.FunctorWithIndex (mapWithIndex)
import Data.HeytingAlgebra (ff, implies, tt)
import Data.Lazy (Lazy, defer, force)
import Data.Maybe (Maybe(..))
import Data.Ord (compare1)
import Data.Semigroup.Foldable (foldMap1, foldl1, foldr1)
import Data.Semigroup.Traversable (sequence1, traverse1)
import Data.Traversable (sequence, traverse)
import Data.TraversableWithIndex (traverseWithIndex)
import Effect (Effect)
import Effect.Console (log)
import Effect.Ref as Ref
import Effect.Unsafe (unsafePerformEffect)
import Test.Assert (assert, assertEqual)

testDeferForceAndTypes :: Effect Unit
testDeferForceAndTypes = do
  let lInt = defer \_ -> 42
  assertEqual { expected: 42, actual: force lInt }

  let lStr = defer \_ -> "hello"
  assertEqual { expected: "hello", actual: force lStr }

  let lRec = defer \_ -> { x: 1, y: "ok" }
  assertEqual { expected: { x: 1, y: "ok" }, actual: force lRec }

  let lArr = defer \_ -> [ 1, 2, 3 ]
  assertEqual { expected: [ 1, 2, 3 ], actual: force lArr }

  -- Control.Lazy instance
  let lCL :: Lazy Int
      lCL = CL.defer \_ -> defer \_ -> 99
  assertEqual { expected: 99, actual: force lCL }

  -- Show instance
  assertEqual { expected: "(defer \\_ -> 42)", actual: show lInt }

assertRef :: forall a. Eq a => Show a => a -> Ref.Ref a -> Effect Unit
assertRef expected ref = do
  actual <- Ref.read ref
  assertEqual { expected, actual }

testMemoization :: Effect Unit
testMemoization = do
  counter <- Ref.new 0
  let
    tracked = defer \_ -> unsafePerformEffect do
      Ref.modify_ (_ + 1) counter
      pure 100

  -- Not evaluated before force
  assertRef 0 counter

  -- First force evaluates thunk once
  let v1 = force tracked
  assertEqual { expected: 100, actual: v1 }
  assertRef 1 counter

  -- Subsequent forces return cached value without re-running thunk
  let v2 = force tracked
  let v3 = force tracked
  assertEqual { expected: 100, actual: v2 }
  assertEqual { expected: 100, actual: v3 }
  assertRef 1 counter

  -- Mapped and bound lazy values defer evaluation until forced and memoize too
  derivedCounter <- Ref.new 0
  let
    base = defer \_ -> unsafePerformEffect do
      Ref.modify_ (_ + 1) derivedCounter
      pure 10
    mapped = map (\x -> x * 2) base
    bound = bind mapped (\x -> defer \_ -> x + 5)

  assertRef 0 derivedCounter
  assertEqual { expected: 25, actual: force bound }
  assertRef 1 derivedCounter
  assertEqual { expected: 25, actual: force bound }
  assertEqual { expected: 20, actual: force mapped }
  assertRef 1 derivedCounter

testEqAndOrd :: Effect Unit
testEqAndOrd = do
  let
    a = defer \_ -> 10
    b = defer \_ -> 10
    c = defer \_ -> 20

  assert $ a == b
  assert $ a /= c
  assert $ eq1 a b
  assert $ not (eq1 a c)

  assertEqual { expected: EQ, actual: compare a b }
  assertEqual { expected: LT, actual: compare a c }
  assertEqual { expected: GT, actual: compare c a }
  assert $ a < c
  assert $ c > a
  assert $ a <= b
  assert $ c >= b
  assertEqual { expected: LT, actual: compare1 a c }

testAlgebraInstances :: Effect Unit
testAlgebraInstances = do
  -- Semiring, Ring, EuclideanRing
  let
    x = defer \_ -> 12
    y = defer \_ -> 5

  assertEqual { expected: 0, actual: force (zero :: Lazy Int) }
  assertEqual { expected: 1, actual: force (one :: Lazy Int) }
  assertEqual { expected: 17, actual: force (x + y) }
  assertEqual { expected: 60, actual: force (x * y) }
  assertEqual { expected: 7, actual: force (x - y) }
  assertEqual { expected: -12, actual: force (negate x) }
  assertEqual { expected: 2, actual: force (x / y) }
  assertEqual { expected: 2, actual: force (x `mod` y) }
  assertEqual { expected: 12, actual: degree x }

  -- Verify Semiring operations remain lazy before force
  hits <- Ref.new 0
  let
    lazyOperand = defer \_ -> unsafePerformEffect do
      Ref.modify_ (_ + 1) hits
      pure 7
    sumLazy = lazyOperand + one
  assertRef 0 hits
  assertEqual { expected: 8, actual: force sumLazy }
  assertRef 1 hits

  -- Semigroup and Monoid
  let
    s1 = defer \_ -> "go"
    s2 = defer \_ -> "purs"
  assertEqual { expected: "gopurs", actual: force (s1 <> s2) }
  assertEqual { expected: "", actual: force (mempty :: Lazy String) }

  -- Bounded & HeytingAlgebra
  assertEqual { expected: true, actual: force (top :: Lazy Boolean) }
  assertEqual { expected: false, actual: force (bottom :: Lazy Boolean) }
  assertEqual { expected: false, actual: force (ff :: Lazy Boolean) }
  assertEqual { expected: true, actual: force (tt :: Lazy Boolean) }
  assertEqual { expected: false, actual: force (conj (pure true) (pure false)) }
  assertEqual { expected: true, actual: force (disj (pure false) (pure true)) }
  assertEqual { expected: false, actual: force (not (pure true)) }
  assertEqual { expected: true, actual: force (implies (pure false) (pure false)) }

testFunctorMonadComonad :: Effect Unit
testFunctorMonadComonad = do
  let l1 = defer \_ -> 42

  -- Functor, FunctorWithIndex, Invariant
  assertEqual { expected: 43, actual: force (map (_ + 1) l1) }
  assertEqual { expected: 44, actual: force (mapWithIndex (\_ x -> x + 2) l1) }
  assertEqual { expected: 84, actual: force (imap (_ * 2) (_ / 2) l1) }

  -- Apply & Applicative
  assertEqual { expected: 7, actual: force (pure 7) }
  assertEqual { expected: 84, actual: force (apply (defer \_ -> \x -> x * 2) l1) }
  assertEqual { expected: 49, actual: force ((+) <$> pure 7 <*> l1) }

  -- Bind & Monad
  assertEqual { expected: 52, actual: force (bind l1 (\x -> defer \_ -> x + 10)) }
  let
    monadic = do
      a <- pure 3
      b <- defer \_ -> 4
      pure (a * b)
  assertEqual { expected: 12, actual: force monadic }

  -- Extend & Comonad
  assertEqual { expected: 42, actual: extract l1 }
  let extended = extend (\lx -> extract lx + 8) l1
  assertEqual { expected: 50, actual: force extended }
  let dup = duplicate l1
  assertEqual { expected: 42, actual: force (force dup) }

testFoldableAndTraversable :: Effect Unit
testFoldableAndTraversable = do
  let l = defer \_ -> 10

  -- Foldable
  assertEqual { expected: 15, actual: foldr (+) 5 l }
  assertEqual { expected: 2, actual: foldl (-) 12 l }
  assertEqual { expected: "10", actual: foldMap show l }

  -- FoldableWithIndex
  assertEqual { expected: 15, actual: foldrWithIndex (\_ a b -> a + b) 5 l }
  assertEqual { expected: 2, actual: foldlWithIndex (\_ b a -> b - a) 12 l }
  assertEqual { expected: "10", actual: foldMapWithIndex (\_ a -> show a) l }

  -- Foldable1
  assertEqual { expected: "10", actual: foldMap1 show l }
  assertEqual { expected: 10, actual: foldr1 (+) l }
  assertEqual { expected: 10, actual: foldl1 (+) l }

  -- Traversable (Maybe and Array)
  assertEqual { expected: Just 20, actual: map force (traverse (\x -> Just (x * 2)) l) }
  assertEqual { expected: (Nothing :: Maybe Int), actual: map force (traverse (\_ -> (Nothing :: Maybe Int)) l) }
  assertEqual { expected: Just 10, actual: map force (sequence (defer \_ -> Just 10)) }
  assertEqual { expected: (Nothing :: Maybe Int), actual: map force (sequence (defer \_ -> (Nothing :: Maybe Int))) }
  assertEqual { expected: [ 11, 20 ], actual: map force (traverse (\x -> [ x + 1, x * 2 ]) l) }

  -- TraversableWithIndex & Traversable1
  assertEqual { expected: Just 13, actual: map force (traverseWithIndex (\_ x -> Just (x + 3)) l) }
  assertEqual { expected: [ 10, 20 ], actual: map force (traverse1 (\x -> [ x, x * 2 ]) l) }
  assertEqual { expected: [ 1, 2 ], actual: map force (sequence1 (defer \_ -> [ 1, 2 ])) }

main :: Effect Unit
main = do
  log "Testing Data.Lazy defer/force and types..."
  testDeferForceAndTypes
  log "Testing Data.Lazy memoization..."
  testMemoization
  log "Testing Data.Lazy Eq and Ord..."
  testEqAndOrd
  log "Testing Data.Lazy algebra instances..."
  testAlgebraInstances
  log "Testing Data.Lazy Functor/Monad/Comonad..."
  testFunctorMonadComonad
  log "Testing Data.Lazy Foldable and Traversable..."
  testFoldableAndTraversable
  log "All tests passed!"
