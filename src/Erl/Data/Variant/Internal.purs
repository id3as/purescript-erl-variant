module Erl.Data.Variant.Internal
  ( VariantRep(..)
  , mkVariantRep
  , variantRepType
  , variantRepValue
  , VariantCase
  , VariantFCase
  , class VariantTags
  , variantTags
  , class Contractable
  , contractWith
  , class VariantMatchCases
  , class VariantFMatchCases
  , lookup
  , lookupTag
  , lookupEq
  , lookupOrd
  , lookupLast
  , lookupFirst
  , lookupPred
  , lookupSucc
  , lookupCardinality
  , lookupFromEnum
  , lookupToEnum
  , BoundedDict
  , BoundedEnumDict
  , impossible
  , matchImpl
  , unsafeGet
  , unsafeHas
  ) where

import Prelude
import Control.Alternative (class Alternative, empty)
import Data.List as L
import Data.Maybe (Maybe(..))
import Data.Maybe as M
import Data.Symbol (class IsSymbol)
import Erl.Atom.Symbol (Atom, atom, toAtom)
import Erl.Atom as ErlAtom
import Erl.Data.Tuple (Tuple2, fst, snd, tuple2)
import Partial.Unsafe (unsafeCrashWith)
import Prim.Row as R
import Prim.RowList as RL
import Type.Equality (class TypeEquals)
import Type.Proxy (Proxy(..))

-- | A variant at run time: the Erlang tuple {Tag, Value}, Tag an atom.
newtype VariantRep a = VariantRep (Tuple2 ErlAtom.Atom a)

mkVariantRep ∷ ∀ a. ErlAtom.Atom → a → VariantRep a
mkVariantRep t v = VariantRep (tuple2 t v)

variantRepType ∷ ∀ a. VariantRep a → ErlAtom.Atom
variantRepType (VariantRep t) = fst t

variantRepValue ∷ ∀ a. VariantRep a → a
variantRepValue (VariantRep t) = snd t

class VariantMatchCases :: RL.RowList Type -> Row Type -> Type -> Constraint
class VariantMatchCases rl vo b | rl → vo b

instance variantMatchCons ∷
  ( VariantMatchCases rl vo' b
  , R.Cons sym a vo' vo
  , TypeEquals k (a → b)
  ) ⇒
  VariantMatchCases (RL.Cons sym k rl) vo b

instance variantMatchNil ∷
  VariantMatchCases RL.Nil () b

class VariantFMatchCases :: RL.RowList Type -> Row (Type -> Type) -> Type -> Type -> Constraint
class VariantFMatchCases rl vo a b | rl → vo a b

instance variantFMatchCons ∷
  ( VariantFMatchCases rl vo' a b
  , R.Cons sym f vo' vo
  , TypeEquals k (f a → b)
  ) ⇒
  VariantFMatchCases (RL.Cons sym k rl) vo a b

instance variantFMatchNil ∷
  VariantFMatchCases RL.Nil () a b

foreign import data VariantCase ∷ Type

foreign import data VariantFCase ∷ Type → Type

class VariantTags :: forall k. RL.RowList k -> Constraint
class VariantTags rl where
  variantTags ∷ forall proxy. proxy rl → L.List ErlAtom.Atom

instance variantTagsNil ∷ VariantTags RL.Nil where
  variantTags _ = L.Nil

instance variantTagsCons ∷ (VariantTags rs, IsSymbol sym) ⇒ VariantTags (RL.Cons sym a rs) where
  variantTags _ = L.Cons (toAtom $ (atom ∷ Atom sym)) (variantTags (Proxy ∷ Proxy rs))

-- | A specialized lookup function which bails early. Foldable's `elem`
-- | is always worst-case.
lookupTag ∷ ErlAtom.Atom → L.List ErlAtom.Atom → Boolean
lookupTag tag = go
  where
  go = case _ of
    t L.: ts
      | t == tag → true
      | otherwise → go ts
    L.Nil → false

lookupEq
  ∷ L.List ErlAtom.Atom
  → L.List (VariantCase → VariantCase → Boolean)
  → VariantRep VariantCase
  → VariantRep VariantCase
  → Boolean
lookupEq tags eqs v1 v2
  | variantRepType v1 == variantRepType v2 = lookup (ErlAtom.atom "eq") (variantRepType v1) tags eqs (variantRepValue v1) (variantRepValue v2)
  | otherwise = false

lookupOrd
  ∷ L.List ErlAtom.Atom
  → L.List (VariantCase → VariantCase → Ordering)
  → VariantRep VariantCase
  → VariantRep VariantCase
  → Ordering
lookupOrd tags ords v1 v2 =
  case compare (variantRepType v1) (variantRepType v2) of
    EQ → lookup (ErlAtom.atom "compare") (variantRepType v1) tags ords (variantRepValue v1) (variantRepValue v2)
    cp → cp

lookup
  ∷ ∀ a
  . ErlAtom.Atom
  → ErlAtom.Atom
  → L.List ErlAtom.Atom
  → L.List a
  → a
lookup name tag = go
  where
  go = case _, _ of
    L.Cons t ts, L.Cons f fs
      | t == tag → f
      | otherwise → go ts fs
    _, _ → impossible name

lookupLast
  ∷ ∀ a b
  . ErlAtom.Atom
  → (a → b)
  → L.List ErlAtom.Atom
  → L.List a
  → VariantRep b
lookupLast name f = go
  where
  go = case _, _ of
    L.Cons t L.Nil, L.Cons x L.Nil → mkVariantRep t (f x)
    L.Cons _ ts, L.Cons _ xs → go ts xs
    _, _ → impossible name

lookupFirst
  ∷ ∀ a b
  . ErlAtom.Atom
  → (a → b)
  → L.List ErlAtom.Atom
  → L.List a
  → VariantRep b
lookupFirst name f = go
  where
  go = case _, _ of
    L.Cons t _, L.Cons x _ → mkVariantRep t (f x)
    _, _ → impossible name

lookupPred
  ∷ ∀ a
  . VariantRep a
  → L.List ErlAtom.Atom
  → L.List (BoundedDict a)
  → L.List (BoundedEnumDict a)
  → Maybe (VariantRep a)
lookupPred rep = go1
  where
  go1 = case _, _, _ of
    L.Cons t1 ts1, L.Cons b1 bs1, L.Cons d1 ds1
      | t1 == (variantRepType rep) →
          case d1.pred (variantRepValue rep) of
            Nothing → Nothing
            Just z → Just $ mkVariantRep (variantRepType rep) z
      | otherwise → go2 t1 b1 d1 ts1 bs1 ds1
    _, _, _ → impossible (ErlAtom.atom "pred")

  go2 t1 b1 _ = case _, _, _ of
    L.Cons t2 ts2, L.Cons b2 bs2, L.Cons d2 ds2
      | t2 == (variantRepType rep) →
          case d2.pred (variantRepValue rep) of
            Nothing → Just $ mkVariantRep t1 b1.top
            Just z → Just $ mkVariantRep (variantRepType rep) z
      | otherwise → go2 t2 b2 d2 ts2 bs2 ds2
    _, _, _ → impossible (ErlAtom.atom "pred")

lookupSucc
  ∷ ∀ a
  . VariantRep a
  → L.List ErlAtom.Atom
  → L.List (BoundedDict a)
  → L.List (BoundedEnumDict a)
  → Maybe (VariantRep a)
lookupSucc rep = go
  where
  go = case _, _, _ of
    L.Cons t1 ts1, L.Cons _ bs1, L.Cons d1 ds1
      | t1 == (variantRepType rep) →
          case d1.succ (variantRepValue rep) of
            Just z → Just $ mkVariantRep t1 z
            Nothing → case ts1, bs1 of
              L.Cons t2 _, L.Cons b2 _ → Just $ mkVariantRep t2 b2.bottom
              _, _ → Nothing
      | otherwise → go ts1 bs1 ds1
    _, _, _ → impossible (ErlAtom.atom "succ")

lookupCardinality
  ∷ ∀ a
  . L.List (BoundedEnumDict a)
  → Int
lookupCardinality = go 0
  where
  go acc = case _ of
    L.Cons d ds → go (acc + d.cardinality) ds
    L.Nil → acc

lookupFromEnum
  ∷ ∀ a
  . VariantRep a
  → L.List ErlAtom.Atom
  → L.List (BoundedEnumDict a)
  → Int
lookupFromEnum rep = go 0
  where
  go acc = case _, _ of
    L.Cons t ts, L.Cons d ds
      | t == (variantRepType rep) → acc + d.fromEnum (variantRepValue rep)
      | otherwise → go (acc + d.cardinality) ts ds
    _, _ → impossible (ErlAtom.atom "fromEnum")

lookupToEnum
  ∷ ∀ a
  . Int
  → L.List ErlAtom.Atom
  → L.List (BoundedEnumDict a)
  → Maybe (VariantRep a)
lookupToEnum = go
  where
  go ix = case _, _ of
    L.Cons t ts, L.Cons d ds
      | d.cardinality > ix →
          case d.toEnum ix of
            Just a → Just $ mkVariantRep t a
            _ → Nothing
      | otherwise → go (ix - d.cardinality) ts ds
    _, _ → Nothing

class Contractable :: forall k. Row k -> Row k -> Constraint
class Contractable gt lt where
  contractWith ∷ ∀ proxy1 proxy2 f a. Alternative f ⇒ proxy1 gt → proxy2 lt → ErlAtom.Atom → a → f a

instance contractWithInstance ∷
  ( RL.RowToList lt ltl
  , R.Union lt a gt
  , VariantTags ltl
  ) ⇒
  Contractable gt lt where
  contractWith _ _ tag a
    | lookupTag tag (variantTags (Proxy ∷ Proxy ltl)) = pure a
    | otherwise = empty

type BoundedDict a =
  { top ∷ a
  , bottom ∷ a
  }

type BoundedEnumDict a =
  { pred ∷ a → M.Maybe a
  , succ ∷ a → M.Maybe a
  , fromEnum ∷ a → Int
  , toEnum ∷ Int → M.Maybe a
  , cardinality ∷ Int
  }

impossible ∷ ∀ a. ErlAtom.Atom → a
impossible a = unsafeCrashWith $ "Data.Variant: impossible `" <> (show a) <> "`"

foreign import matchImpl :: forall r a b. Record r -> VariantRep a -> b

foreign import unsafeHas :: forall r1. ErlAtom.Atom -> Record r1 -> Boolean

foreign import unsafeGet :: forall r a. ErlAtom.Atom -> Record r -> a
